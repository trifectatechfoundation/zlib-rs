#![cfg(all(feature = "gz", feature = "rust-allocator"))]

use std::alloc::{GlobalAlloc, Layout, System};
use std::ffi::{c_int, CStr, CString};
use std::path::Path;
use std::ptr;
use std::sync::atomic::{AtomicBool, AtomicUsize, Ordering};

use libz_rs_sys::{
    gzbuffer, gzclearerr, gzclose, gzerror, gzgetc, gzopen, gzungetc, Z_MEM_ERROR, Z_OK,
};

struct FailingAllocator;

static FAIL_ARMED: AtomicBool = AtomicBool::new(false);
static FAIL_AT_ALLOC: AtomicUsize = AtomicUsize::new(0);
static SEEN_ALLOCS: AtomicUsize = AtomicUsize::new(0);
static FAILED: AtomicBool = AtomicBool::new(false);

#[global_allocator]
static ALLOCATOR: FailingAllocator = FailingAllocator;

unsafe impl GlobalAlloc for FailingAllocator {
    unsafe fn alloc(&self, layout: Layout) -> *mut u8 {
        // zlib-rs's rust allocator aligns all allocations to 64 bytes.
        if layout.align() == 64 && FAIL_ARMED.load(Ordering::Relaxed) {
            let nth = SEEN_ALLOCS.fetch_add(1, Ordering::Relaxed) + 1;
            if nth == FAIL_AT_ALLOC.load(Ordering::Relaxed) {
                FAILED.store(true, Ordering::Relaxed);
                return ptr::null_mut();
            }
        }
        unsafe { System.alloc(layout) }
    }

    unsafe fn alloc_zeroed(&self, layout: Layout) -> *mut u8 {
        if layout.align() == 64 && FAIL_ARMED.load(Ordering::Relaxed) {
            let nth = SEEN_ALLOCS.fetch_add(1, Ordering::Relaxed) + 1;
            if nth == FAIL_AT_ALLOC.load(Ordering::Relaxed) {
                FAILED.store(true, Ordering::Relaxed);
                return ptr::null_mut();
            }
        }
        unsafe { System.alloc_zeroed(layout) }
    }

    unsafe fn dealloc(&self, ptr: *mut u8, layout: Layout) {
        unsafe { System.dealloc(ptr, layout) }
    }
}

struct FailGuard;

impl FailGuard {
    fn arm(fail_at: usize) -> Self {
        SEEN_ALLOCS.store(0, Ordering::SeqCst);
        FAILED.store(false, Ordering::SeqCst);
        FAIL_AT_ALLOC.store(fail_at, Ordering::SeqCst);
        FAIL_ARMED.store(true, Ordering::SeqCst);
        Self
    }
}

impl Drop for FailGuard {
    fn drop(&mut self) {
        FAIL_ARMED.store(false, Ordering::SeqCst);
    }
}

#[test]
#[cfg_attr(
    not(any(target_os = "linux", target_os = "macos")),
    ignore = "lseek is not implemented"
)]
fn gzungetc_oom_during_gz_look() {
    let path = Path::new(env!("CARGO_MANIFEST_DIR")).join("src/test-data/example.txt");
    let cpath = CString::new(path.to_str().unwrap()).unwrap();
    let cmode = CString::new("r").unwrap();

    // gz_look performs three allocations on a freshly opened read stream:
    // 1. state.input
    // 2. state.output
    // 3. inflateInit2_ internal state
    for fail_at in 1..=3 {
        let file = unsafe { gzopen(cpath.as_ptr(), cmode.as_ptr()) };
        assert!(!file.is_null());
        assert_eq!(unsafe { gzbuffer(file, 8) }, 0);

        let ret = {
            let _guard = FailGuard::arm(fail_at);
            unsafe { gzungetc(b'x' as c_int, file) }
        };

        assert!(
            FAILED.load(Ordering::SeqCst),
            "expected allocation #{fail_at} in gz_look to fail"
        );
        assert_eq!(
            ret, -1,
            "gzungetc must return -1 when gz_look allocation #{fail_at} fails"
        );

        let mut err = Z_OK;
        let msg = unsafe { gzerror(file, &mut err) };
        assert_eq!(err, Z_MEM_ERROR);
        assert_eq!(unsafe { CStr::from_ptr(msg) }.to_bytes(), b"out of memory");

        // After clearing the error, buffers must still be unallocated (so gzbuffer
        // succeeds) and gzungetc should work once allocations succeed again.
        unsafe { gzclearerr(file) };
        assert_eq!(unsafe { gzbuffer(file, 16) }, 0);
        assert_eq!(unsafe { gzungetc(b'x' as c_int, file) }, b'x' as c_int);
        assert_eq!(unsafe { gzgetc(file) }, b'x' as c_int);

        assert_eq!(unsafe { gzclose(file) }, Z_OK);
    }
}
