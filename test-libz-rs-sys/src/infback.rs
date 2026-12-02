use core::ffi::{c_int, c_uchar, c_uint, c_void};
use core::mem::MaybeUninit;
use libz_sys as libz_ng_sys;

use crate::assert_eq_rs_ng;

#[test]
fn edge_cases() {
    let mut tiny_window = [0u8; 16];

    assert_eq!(
        assert_eq_rs_ng! {
            {
                let mut stream = MaybeUninit::zeroed();
                inflateBackInit_(
                    stream.as_mut_ptr(),
                    20,
                    tiny_window.as_mut_ptr(),
                    zlibVersion(),
                    core::mem::size_of::<z_stream>() as _ ,
                )
            }
        },
        libz_ng_sys::Z_STREAM_ERROR
    );

    assert_eq!(
        assert_eq_rs_ng! {
            {
                let mut stream = MaybeUninit::zeroed();
                inflateBackInit_(
                    stream.as_mut_ptr(),
                    15,
                    core::ptr::null_mut(),
                    zlibVersion(),
                    core::mem::size_of::<z_stream>() as _ ,
                )
            }
        },
        libz_ng_sys::Z_STREAM_ERROR
    );
}

#[test]
fn blow_up_the_stack_1() {
    const INPUT: &[u8] = include_bytes!("test-data/blow_up_the_stack_1.gz");
    entry(INPUT);
}

#[test]
fn blow_up_the_stack_2() {
    const INPUT: &[u8] = include_bytes!("test-data/blow_up_the_stack_2.gz");
    entry(INPUT);
}

#[test]
fn various() {
    let inputs = &[
        include_bytes!("test-data/compression-corpus/The fastest WASM zlib.md.gzip-0.gz")
            .as_slice(),
        include_bytes!("test-data/compression-corpus/The fastest WASM zlib.md.gzip-9.gz")
            .as_slice(),
        include_bytes!("test-data/compression-corpus/The fastest WASM zlib.md.gzip-filtered-9.gz")
            .as_slice(),
        include_bytes!("test-data/compression-corpus/The fastest WASM zlib.md.gzip-fixed-9.gz")
            .as_slice(),
        include_bytes!("test-data/compression-corpus/The fastest WASM zlib.md.gzip-huffman-9.gz")
            .as_slice(),
        include_bytes!("test-data/compression-corpus/The fastest WASM zlib.md.gzip-rle-9.gz")
            .as_slice(),
    ];

    for input in inputs {
        entry(input);
    }
}

#[test]
fn distance_too_far_back_slow_path() {
    // Final fixed-Huffman block: length 3 at distance 32768 before any output, followed by EOB.
    const INPUT: &[u8] = &[0x03, 0xde, 0xff, 0x0f, 0x00];

    for window_bits in 8..=15 {
        for (ret, out) in [
            run_inflate_back_rs_uninit::<1>(INPUT, window_bits),
            run_inflate_back_rs_uninit::<512>(INPUT, window_bits),
        ] {
            assert_eq!(
                ret,
                libz_rs_sys::Z_DATA_ERROR,
                "expected Z_DATA_ERROR for window_bits={window_bits}",
            );
            assert!(
                out.is_empty(),
                "expected no output for window_bits={window_bits}, got {} bytes",
                out.len(),
            );
        }
    }

    // Also exercise the differential helper: zlib-ng's inflateBack accepts this input without
    // INFLATE_STRICT (leaking the 0xAA window fill), while the raw inflate(-15) tie-breaker
    // confirms it is an invalid-distance-too-far-back error.
    #[cfg(not(miri))]
    {
        assert_eq!(run_inflate_back_ng::<1>(INPUT, 15), Ok(vec![0xAA; 3]));
        assert!(is_invalid_distance_too_far_back_ng(INPUT, 15));
    }
    entry(INPUT);

    // After wrapping a 256-byte window (window_bits = 8), distance 257 exceeds window_size.
    let mut wrapped_too_far = vec![0x00, 0x04, 0x01, 0xfb, 0xfe];
    wrapped_too_far.extend_from_slice(&[b'Z'; 260]);
    wrapped_too_far.extend_from_slice(&[0x03, 0x06, 0x00, 0x00]);

    for (ret, out) in [
        run_inflate_back_rs_uninit::<1>(&wrapped_too_far, 8),
        run_inflate_back_rs_uninit::<512>(&wrapped_too_far, 8),
    ] {
        assert_eq!(ret, libz_rs_sys::Z_DATA_ERROR);
        assert_eq!(out, vec![b'Z'; 260]);
    }
}

#[test]
fn distance_too_far_back_fast_path() {
    // Non-final stored block of 10 bytes followed by a final fixed-Huffman block
    // requesting length 3 at distance 15 (before the window has wrapped), padded
    // so inflateBack enters inflate_fast_back.
    let mut pre_wrap_input = vec![0x00, 0x0a, 0x00, 0xf5, 0xff];
    pre_wrap_input.extend_from_slice(&[b'A'; 10]);
    pre_wrap_input.extend_from_slice(&[0x03, 0x72, 0x01]);
    pre_wrap_input.extend_from_slice(&[0x00; 16]);

    for window_bits in 8..=15 {
        for (ret, out) in [
            run_inflate_back_rs_uninit::<1>(&pre_wrap_input, window_bits),
            run_inflate_back_rs_uninit::<512>(&pre_wrap_input, window_bits),
        ] {
            assert_eq!(
                ret,
                libz_rs_sys::Z_DATA_ERROR,
                "expected Z_DATA_ERROR on pre-wrap input for window_bits={window_bits}",
            );
            assert_eq!(out, vec![b'A'; 10]);
        }
    }

    // Also exercise the differential helper on the pre-wrap fast-path input: zlib-ng's
    // inflateBack double-counts whave and leaks 0xAA window bytes, while raw inflate(-15)
    // confirms it is an invalid-distance-too-far-back error.
    #[cfg(not(miri))]
    {
        let mut expected_ng_leak = vec![b'A'; 10];
        expected_ng_leak.extend_from_slice(&[0xAA; 3]);
        assert_eq!(
            run_inflate_back_ng::<512>(&pre_wrap_input, 15),
            Ok(expected_ng_leak),
        );
        assert!(is_invalid_distance_too_far_back_ng(&pre_wrap_input, 15));
    }
    entry(&pre_wrap_input);

    // Non-final stored block of 522 bytes (wraps a 512-byte window once, then writes 10 bytes)
    // followed by a final fixed-Huffman block requesting length 3 at distance 520 (> window_size),
    // padded so inflateBack enters inflate_fast_back.
    let mut post_wrap_input = vec![0x00, 0x0a, 0x02, 0xf5, 0xfd];
    post_wrap_input.extend_from_slice(&[b'B'; 522]);
    post_wrap_input.extend_from_slice(&[0x03, 0xa6, 0x03, 0x00]);
    post_wrap_input.extend_from_slice(&[0x00; 16]);

    for (ret, out) in [
        run_inflate_back_rs_uninit::<1>(&post_wrap_input, 9),
        run_inflate_back_rs_uninit::<1024>(&post_wrap_input, 9),
    ] {
        assert_eq!(
            ret,
            libz_rs_sys::Z_DATA_ERROR,
            "expected Z_DATA_ERROR on post-wrap input when dist > window_size",
        );
        assert_eq!(out, vec![b'B'; 522]);
    }
}

#[test]
fn valid_boundary_distances() {
    // Pre-wrap boundary: 10-byte stored block followed by length 3 at distance 10 (exact available history).
    let prefix: Vec<u8> = (0u8..10).collect();
    let mut pre_wrap_valid = vec![0x00, 0x0a, 0x00, 0xf5, 0xff];
    pre_wrap_valid.extend_from_slice(&prefix);
    pre_wrap_valid.extend_from_slice(&[0x03, 0xb2, 0x00]);
    pre_wrap_valid.extend_from_slice(&[0x00; 16]);

    let mut expected_pre = prefix;
    expected_pre.extend_from_slice(&[0, 1, 2]);

    for window_bits in 8..=15 {
        assert_eq!(
            run_inflate_back_rs_uninit::<1>(&pre_wrap_valid, window_bits),
            (libz_rs_sys::Z_STREAM_END, expected_pre.clone()),
        );
        assert_eq!(
            run_inflate_back_rs_uninit::<512>(&pre_wrap_valid, window_bits),
            (libz_rs_sys::Z_STREAM_END, expected_pre.clone()),
        );
    }

    #[cfg(not(miri))]
    assert!(!is_invalid_distance_too_far_back_ng(&pre_wrap_valid, 15));
    entry(&pre_wrap_valid);

    // Post-wrap boundary for window_bits = 8 (256-byte window): distance 256 after 260 bytes.
    let prefix_260: Vec<u8> = (0..260).map(|i| (i % 251) as u8).collect();
    let mut post_wrap_256 = vec![0x00, 0x04, 0x01, 0xfb, 0xfe];
    post_wrap_256.extend_from_slice(&prefix_260);
    post_wrap_256.extend_from_slice(&[0x03, 0xfa, 0x1f, 0x00]);

    let mut expected_256 = prefix_260.clone();
    expected_256.extend_from_slice(&prefix_260[4..7]);

    assert_eq!(
        run_inflate_back_rs_uninit::<1>(&post_wrap_256, 8),
        (libz_rs_sys::Z_STREAM_END, expected_256.clone()),
    );
    assert_eq!(
        run_inflate_back_rs_uninit::<512>(&post_wrap_256, 8),
        (libz_rs_sys::Z_STREAM_END, expected_256),
    );

    // Post-wrap boundary for window_bits = 9 (512-byte window): distance 512 after 522 bytes
    // (exercises both slow path and inflate_fast_back).
    let prefix_522: Vec<u8> = (0..522).map(|i| (i % 251) as u8).collect();
    let mut post_wrap_512 = vec![0x00, 0x0a, 0x02, 0xf5, 0xfd];
    post_wrap_512.extend_from_slice(&prefix_522);
    post_wrap_512.extend_from_slice(&[0x03, 0xc6, 0x3f, 0x00]);
    post_wrap_512.extend_from_slice(&[0x00; 16]);

    let mut expected_512 = prefix_522.clone();
    expected_512.extend_from_slice(&prefix_522[10..13]);

    assert_eq!(
        run_inflate_back_rs_uninit::<1>(&post_wrap_512, 9),
        (libz_rs_sys::Z_STREAM_END, expected_512.clone()),
    );
    assert_eq!(
        run_inflate_back_rs_uninit::<1024>(&post_wrap_512, 9),
        (libz_rs_sys::Z_STREAM_END, expected_512),
    );
}

#[test]
fn differential_valid_raw_deflate_and_tiebreaker_negatives() {
    use zlib_rs::deflate::{compress_slice, DeflateConfig, Strategy};
    use zlib_rs::ReturnCode;

    // Build a >96 KiB payload with both long-distance (>32 KiB wrap) and short-distance
    // repetitions so inflateBack exercises room!(), wrapped window copies, and inflate_fast_back.
    let mut payload = Vec::with_capacity(100_000);
    for block in 0u32..400 {
        for j in 0u32..250 {
            let b = if j < 64 {
                ((j * 7 + (block % 3)) & 0xff) as u8
            } else {
                ((block.wrapping_mul(31) ^ j.wrapping_mul(17)) & 0xff) as u8
            };
            payload.push(b);
        }
    }

    let configs = [
        DeflateConfig {
            level: 0,
            window_bits: -15,
            ..DeflateConfig::default()
        },
        DeflateConfig {
            level: 6,
            window_bits: -15,
            strategy: Strategy::Fixed,
            ..DeflateConfig::default()
        },
        DeflateConfig {
            level: 6,
            window_bits: -15,
            strategy: Strategy::Rle,
            ..DeflateConfig::default()
        },
        DeflateConfig {
            level: 6,
            window_bits: -15,
            strategy: Strategy::HuffmanOnly,
            ..DeflateConfig::default()
        },
        DeflateConfig {
            level: 9,
            window_bits: -15,
            strategy: Strategy::Default,
            ..DeflateConfig::default()
        },
    ];

    let mut compressed_buf = vec![0u8; payload.len() + 1024];
    for config in configs {
        let (compressed, err) = compress_slice(&mut compressed_buf, &payload, config);
        assert_eq!(err, ReturnCode::Ok);

        assert_eq!(
            run_inflate_back_rs::<512>(compressed, 15).as_deref(),
            Ok(payload.as_slice()),
        );
        #[cfg(not(miri))]
        assert!(!is_invalid_distance_too_far_back_ng(compressed, 15));
        entry(compressed);
    }

    // Verify the tie-breaker returns false for non-distance Z_DATA_ERROR and truncated streams
    // so genuine mismatches on other error paths cannot be masked.
    #[cfg(not(miri))]
    {
        // Invalid block type (0b11).
        assert!(!is_invalid_distance_too_far_back_ng(&[0x07], 15));
        // Invalid stored block length complement.
        assert!(!is_invalid_distance_too_far_back_ng(
            &[0x01, 0x05, 0x00, 0x00, 0x00],
            15
        ));
        // Truncated stream (Z_BUF_ERROR).
        assert!(!is_invalid_distance_too_far_back_ng(&[0x03], 15));
    }
}

fn entry(input: &[u8]) {
    differential_inflate_back::<1>(input);
    differential_inflate_back::<15>(input);
    differential_inflate_back::<512>(input);
}

fn differential_inflate_back<const CHUNK: usize>(input: &[u8]) {
    // Per the documentation, only window_bits 15 is supported.
    let window_bits = 15;

    let rs_out = run_inflate_back_rs::<CHUNK>(input, window_bits);

    if cfg!(miri) {
        return;
    }

    let ng_out = run_inflate_back_ng::<CHUNK>(input, window_bits);

    // `zlib-ng`'s `inflateBack` accepts some distances past available history (on the slow path
    // without `INFLATE_STRICT`, and on the pre-wrap fast path due to double-counted `whave`).
    // When `zlib-rs` rejects with `Z_DATA_ERROR`, use `zlib-ng`'s regular raw `inflate(-15)` as
    // an oracle to confirm the stream truly has an invalid distance too far back.
    if rs_out == Err(libz_rs_sys::Z_DATA_ERROR)
        && ng_out != rs_out
        && is_invalid_distance_too_far_back_ng(input, window_bits)
    {
        return;
    }

    if let (Ok(ng_out), Ok(rs_out)) = (&ng_out, &rs_out) {
        assert_eq!(ng_out.len(), rs_out.len());

        for (i, (a, b)) in ng_out.iter().zip(rs_out).enumerate() {
            if a != b {
                println!("{:?}", &ng_out[i..]);
                println!("{:?}", &rs_out[i..]);
            }

            assert_eq!(a, b, "failed at position {} of {}", i, ng_out.len());
        }
    }

    assert_eq!(
        ng_out, rs_out,
        "inflateBack mismatch for window_bits = {window_bits}, CHUNK = {CHUNK}",
    );
}

/// Shared input context for the inflateBack `in` callback.
struct InputCtx<'a> {
    data: &'a [u8],
    pos: usize,
}

/// Shared output context for the inflateBack `out` callback.
struct OutputCtx {
    buf: Vec<u8>,
}

/// `in` callback: supplies more compressed data to inflateBack.
unsafe extern "C" fn pull_cb<const CHUNK: usize>(
    desc: *mut c_void,
    buf: *mut *const c_uchar,
) -> c_uint {
    let Some(ctx) = desc.cast::<InputCtx>().as_mut() else {
        return 0;
    };

    if ctx.pos >= ctx.data.len() {
        // No more data
        *buf = core::ptr::null();
        return 0;
    }

    // Feed one byte at a time (stress the state machine a bit)
    let remaining = ctx.data.len() - ctx.pos;
    let chunk = Ord::min(CHUNK, remaining);

    let ptr = ctx.data[ctx.pos..].as_ptr();
    *buf = ptr;

    ctx.pos += chunk;
    chunk as c_uint
}

/// `out` callback: collects decompressed bytes from inflateBack.
///
/// C signature:
///   int out_func(void *desc, unsigned char *buf, unsigned len);
unsafe extern "C" fn push_cb(desc: *mut c_void, buf: *mut c_uchar, len: c_uint) -> c_int {
    let Some(ctx) = desc.cast::<OutputCtx>().as_mut() else {
        // Signal error; inflateBack will return Z_BUF_ERROR.
        return 1;
    };

    let slice = core::slice::from_raw_parts(buf as *const u8, len as usize);
    ctx.buf.extend_from_slice(slice);

    // 0 means "ok, continue"
    0
}

fn run_inflate_back_ng<const CHUNK: usize>(
    input: &[u8],
    window_bits: c_int,
) -> Result<Vec<u8>, c_int> {
    let mut strm = MaybeUninit::zeroed();
    let mut window = vec![0xAA; 1 << window_bits];

    let mut in_ctx = InputCtx {
        data: input,
        pos: 0,
    };
    let mut out_ctx = OutputCtx { buf: Vec::new() };

    let in_desc: *mut c_void = &mut in_ctx as *mut _ as *mut c_void;
    let out_desc: *mut c_void = &mut out_ctx as *mut _ as *mut c_void;

    unsafe {
        let ret = libz_ng_sys::inflateBackInit_(
            strm.as_mut_ptr(),
            window_bits,
            window.as_mut_ptr(),
            libz_ng_sys::zlibVersion(),
            core::mem::size_of::<libz_ng_sys::z_stream>() as c_int,
        );

        if ret != libz_ng_sys::Z_OK {
            return Err(ret);
        }

        let ret = libz_ng_sys::inflateBack(
            strm.as_mut_ptr(),
            pull_cb::<CHUNK>,
            in_desc,
            push_cb,
            out_desc,
        );

        let _ = libz_ng_sys::inflateBackEnd(strm.as_mut_ptr());

        match ret {
            libz_ng_sys::Z_STREAM_END => Ok(out_ctx.buf),
            _ => Err(ret),
        }
    }
}

fn is_invalid_distance_too_far_back_ng(input: &[u8], window_bits: c_int) -> bool {
    let mut strm = MaybeUninit::<libz_ng_sys::z_stream>::zeroed();
    let mut out = [0u8; 4096];

    unsafe {
        let ret = libz_ng_sys::inflateInit2_(
            strm.as_mut_ptr(),
            -window_bits,
            libz_ng_sys::zlibVersion(),
            core::mem::size_of::<libz_ng_sys::z_stream>() as c_int,
        );
        if ret != libz_ng_sys::Z_OK {
            return false;
        }

        let strm = strm.assume_init_mut();
        let mut remaining = input;

        let is_too_far_back = loop {
            if strm.avail_in == 0 && !remaining.is_empty() {
                let chunk_len = Ord::min(remaining.len(), c_uint::MAX as usize);
                strm.next_in = remaining.as_ptr().cast_mut();
                strm.avail_in = chunk_len as c_uint;
                remaining = &remaining[chunk_len..];
            }

            strm.next_out = out.as_mut_ptr();
            strm.avail_out = out.len() as c_uint;

            let ret = libz_ng_sys::inflate(strm, libz_ng_sys::Z_NO_FLUSH);
            if ret == libz_ng_sys::Z_DATA_ERROR {
                break !strm.msg.is_null()
                    && core::ffi::CStr::from_ptr(strm.msg).to_bytes()
                        == b"invalid distance too far back";
            }
            if ret != libz_ng_sys::Z_OK {
                break false;
            }
        };

        let _ = libz_ng_sys::inflateEnd(strm);
        is_too_far_back
    }
}

fn run_inflate_back_rs<const CHUNK: usize>(
    input: &[u8],
    window_bits: c_int,
) -> Result<Vec<u8>, c_int> {
    let mut strm = MaybeUninit::zeroed();
    let mut window = vec![0xAA; 1 << window_bits];

    let mut in_ctx = InputCtx {
        data: input,
        pos: 0,
    };
    let mut out_ctx = OutputCtx { buf: Vec::new() };

    let in_desc: *mut c_void = &mut in_ctx as *mut _ as *mut c_void;
    let out_desc: *mut c_void = &mut out_ctx as *mut _ as *mut c_void;

    unsafe {
        let ret = libz_rs_sys::inflateBackInit_(
            strm.as_mut_ptr(),
            window_bits,
            window.as_mut_ptr(),
            libz_rs_sys::zlibVersion(),
            core::mem::size_of::<libz_rs_sys::z_stream>() as c_int,
        );

        if ret != libz_rs_sys::Z_OK {
            return Err(ret);
        }

        let ret = libz_rs_sys::inflateBack(
            strm.as_mut_ptr(),
            Some(pull_cb::<CHUNK>),
            in_desc,
            Some(push_cb),
            out_desc,
        );

        let _ = libz_rs_sys::inflateBackEnd(strm.as_mut_ptr());

        match ret {
            libz_rs_sys::Z_STREAM_END => Ok(out_ctx.buf),
            _ => Err(ret),
        }
    }
}

fn run_inflate_back_rs_uninit<const CHUNK: usize>(
    input: &[u8],
    window_bits: c_int,
) -> (c_int, Vec<u8>) {
    let mut strm = MaybeUninit::zeroed();
    let mut window = vec![MaybeUninit::<u8>::uninit(); 1 << window_bits];

    let mut in_ctx = InputCtx {
        data: input,
        pos: 0,
    };
    let mut out_ctx = OutputCtx { buf: Vec::new() };

    let in_desc: *mut c_void = &mut in_ctx as *mut _ as *mut c_void;
    let out_desc: *mut c_void = &mut out_ctx as *mut _ as *mut c_void;

    unsafe {
        let ret = libz_rs_sys::inflateBackInit_(
            strm.as_mut_ptr(),
            window_bits,
            window.as_mut_ptr().cast(),
            libz_rs_sys::zlibVersion(),
            core::mem::size_of::<libz_rs_sys::z_stream>() as c_int,
        );

        if ret != libz_rs_sys::Z_OK {
            return (ret, out_ctx.buf);
        }

        let ret = libz_rs_sys::inflateBack(
            strm.as_mut_ptr(),
            Some(pull_cb::<CHUNK>),
            in_desc,
            Some(push_cb),
            out_desc,
        );

        let _ = libz_rs_sys::inflateBackEnd(strm.as_mut_ptr());

        (ret, out_ctx.buf)
    }
}
