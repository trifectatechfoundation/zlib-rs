//! CRC-32 of long inputs for targets without CRC instructions, using XORs instead of table lookups.

use super::braid::crc32_braid;

// Adding a multiple of the CRC polynomial to a message doesn't change the message's CRC. One such
// multiple is `x^2400 + x^1240 + x^936 + x^712 + 1`. Adding it at a byte clears that byte and XORs
// it into the bytes 145, 183, 211, and 300 positions later. After this is done for each byte in
// turn, byte `i` holds the following value:
//
//     t[i] = message[i] ^ t[i - 145] ^ t[i - 183] ^ t[i - 211] ^ t[i - 300]
//
// Only the last `LAP` bytes are left for the braid. Each value depends only on values at least 145
// bytes earlier, so the fold processes 32 bytes per step. The method is from Sam Russell, "Chorba:
// A novel CRC32 implementation" (<https://arxiv.org/abs/2412.16398>).

/// The distances, in bytes, from a byte to the bytes that it's XORed into.
const TAPS: [usize; 4] = [145, 183, 211, 300];
/// The length of the ring buffer: the largest tap, rounded up to a multiple of the 32-byte step.
const LAP: usize = 320;
/// The minimum input length to fold. For shorter inputs, the braid is as fast or faster. On 32-bit
/// targets other than wasm32, each 64-bit XOR takes two instructions, so the braid is faster for
/// longer.
pub const MIN_LEN: usize = if cfg!(any(target_pointer_width = "64", target_arch = "wasm32")) {
    640
} else {
    1280
};
const _: () = assert!(MIN_LEN >= LAP);

/// Folds `msg` into the ring buffer `t`, 32 bytes per step, starting at position `at`.
///
/// If `mirror` is `true`, each value is stored twice, `LAP` bytes apart, so that each tap reads
/// position `LAP + at - tap` without wrapping. The four words in a step are independent, so the
/// compiler can vectorize them.
#[inline(never)]
fn fold(t: &mut [u8; 2 * LAP], msg: &[u8], mut at: usize, mirror: bool) {
    let word = |bytes: &[u8], i: usize| u64::from_ne_bytes(bytes[i..i + 8].try_into().unwrap());
    for step in msg.chunks_exact(32) {
        if at > LAP - 32 {
            at = 0;
        }
        let t = &mut t[at..][..LAP + 32];
        for i in [0, 8, 16, 24] {
            let mut x = word(step, i);
            for tap in TAPS {
                x ^= word(t, LAP + i - tap);
            }
            // Storing the second copy first makes the loop about 10% faster on Apple CPUs.
            if mirror {
                t[LAP + i..LAP + i + 8].copy_from_slice(&x.to_ne_bytes());
            }
            t[i..i + 8].copy_from_slice(&x.to_ne_bytes());
        }
        at += 32;
    }
}

/// A ring buffer aligned to 64 bytes, so that no store crosses a cache line or page boundary.
/// Crossing a page boundary makes the fold up to 30% slower.
#[repr(align(64))]
struct Ring([u8; 2 * LAP]);

/// Returns the CRC-32 of `buf`, which must be at least `LAP` bytes long, continuing from `start`.
///
/// This function isn't inlined, so that callers with shorter inputs don't reserve stack space for
/// the ring buffer.
#[inline(never)]
pub fn crc32_chorba(start: u32, buf: &[u8]) -> u32 {
    let (buf, tail) = buf.split_at(buf.len() & !31);
    let (folded, rest) = buf.split_at(buf.len() - LAP);
    // Start partway into the ring buffer so that the fold ends at the end of the buffer. The CRC
    // state belongs in the first 4 bytes of the message: stored where their farthest tap reads,
    // it's XORed into them in the first step.
    let t = &mut Ring([0; 2 * LAP]).0;
    let at = (LAP - folded.len() % LAP) % LAP;
    t[LAP + at - TAPS[3]..][..4].copy_from_slice(&(!start).to_le_bytes());
    fold(t, folded, at, true);
    // The values of the last lap aren't folded any further, so the taps that would read them must
    // read zeros. Those taps read the second copy, so clear it and don't write to it.
    t[LAP..].fill(0);
    fold(t, rest, 0, false);
    // From a zero state, the ring buffer now has the same CRC as `buf` has from `start`.
    let crc = crc32_braid::<5>(!0, &t[..LAP]);
    crc32_braid::<5>(crc, tail)
}

#[cfg(test)]
mod test {
    use super::*;

    // Every length from `LAP` to `4 * LAP`, which covers each start position and tail length, then
    // three longer lengths. Under Miri, only every 61st of the shorter lengths.
    #[test]
    fn chorba_is_crc32fast() {
        let data: Vec<u8> = (0..70_016u32).map(|i| ((i * 0x9E37) >> 11) as u8).collect();
        let step = if cfg!(miri) { 61 } else { 1 };
        let long = [4096, 65_536, 70_001].into_iter().filter(|_| !cfg!(miri));
        for len in (LAP..4 * LAP).step_by(step).chain(long) {
            let start = (len as u32).wrapping_mul(0x9E37_79B9);
            let bytes = &data[len % 8..][..len];
            let mut h = crc32fast::Hasher::new_with_initial(start);
            h.update(bytes);
            assert_eq!(crc32_chorba(start, bytes), h.finalize(), "{len}");
        }
    }
}
