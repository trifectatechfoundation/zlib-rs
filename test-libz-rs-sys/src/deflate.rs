use core::ffi::{c_char, c_int, c_uint, c_ulong, CStr};
use std::{ffi::CString, mem::MaybeUninit};

// we use the libz_sys but configure zlib-ng in zlib compat mode
use libz_sys as libz_ng_sys;

use libz_rs_sys::{
    deflate, deflateEnd, deflateInit2_, inflate, inflateEnd, inflateInit2_, Z_DEFLATED, Z_FILTERED,
    Z_NO_FLUSH, Z_OK,
};
use zlib_rs::{
    c_api::Z_BEST_COMPRESSION,
    deflate::{DeflateConfig, Method, Strategy},
    inflate::InflateConfig,
    DeflateFlush, ReturnCode,
};

use crate::assert_eq_rs_ng;

const VERSION: *const c_char = libz_rs_sys::zlibVersion();
const STREAM_SIZE: c_int = core::mem::size_of::<libz_rs_sys::z_stream>() as c_int;

const PAPER_100K: &[u8] = include_bytes!("test-data/paper-100k.pdf");
const FIREWORKS: &[u8] = include_bytes!("test-data/fireworks.jpg");
const LCET10: &str = include_str!("test-data/lcet10.txt");

pub mod quick {
    use super::*;

    #[rustfmt::skip]
    const BI_VALID_INPUT: [u8; 554] = [
        0x8d, 0xff, 0xff, 0xff, 0xa2, 0x00, 0x00, 0xff, 0x00, 0x15, 0x1b, 0x1b, 0xa2, 0xa2, 0xaf, 0xa2,
        0xa2, 0x00, 0x00, 0x00, 0x02, 0x00, 0x1b, 0x3f, 0x00, 0x00, 0x01, 0x00, 0x00, 0x00, 0x00, 0x0b,
        0x00, 0xab, 0x00, 0x00, 0x00, 0x00, 0x01, 0x00, 0x01, 0x2b, 0x01, 0x00, 0x00, 0x00, 0x00, 0x00,
        0x00, 0x01, 0x1e, 0x00, 0x00, 0x01, 0x40, 0x00, 0x00, 0x00, 0x07, 0x01, 0x18, 0x00, 0x22, 0x00,
        0x00, 0x00, 0xfd, 0x39, 0xff, 0x00, 0x00, 0x00, 0x1b, 0xfd, 0x3b, 0x00, 0x68, 0x00, 0x00, 0x01,
        0xff, 0xff, 0xff, 0x57, 0xf8, 0x1e, 0x00, 0x00, 0xf2, 0xf2, 0xf2, 0xf2, 0xfa, 0xff, 0xff, 0xff,
        0xff, 0x7e, 0x00, 0x00, 0x4a, 0x00, 0xc5, 0x00, 0x41, 0x00, 0x00, 0x00, 0x01, 0x01, 0x00, 0x00,
        0x00, 0x02, 0x01, 0x01, 0x00, 0xa2, 0x08, 0x00, 0x00, 0x00, 0x00, 0x27, 0x4a, 0x4a, 0x4a, 0x32,
        0x00, 0xf9, 0xff, 0x00, 0x02, 0x9a, 0xff, 0x00, 0x00, 0x3f, 0x50, 0x00, 0x03, 0x00, 0x00, 0x00,
        0x3d, 0x00, 0x08, 0x2f, 0x20, 0x00, 0x23, 0x00, 0x00, 0x00, 0x00, 0x23, 0x00, 0xff, 0xff, 0xff,
        0xff, 0xff, 0xff, 0xff, 0x7a, 0x7a, 0x9e, 0xff, 0xff, 0x00, 0x1b, 0x1b, 0x04, 0x00, 0x1b, 0x1b,
        0x1b, 0x1b, 0x00, 0x00, 0x00, 0xaf, 0xad, 0xaf, 0x00, 0x00, 0xa8, 0x00, 0x00, 0x00, 0x2e, 0xff,
        0xff, 0x2e, 0xc1, 0x00, 0x10, 0x00, 0x00, 0x00, 0x06, 0x70, 0x00, 0x00, 0x00, 0xda, 0x67, 0x01,
        0x47, 0x00, 0x00, 0x00, 0x0c, 0x02, 0x00, 0x00, 0x00, 0x00, 0x00, 0xff, 0x00, 0x01, 0x00, 0x3f,
        0x54, 0x00, 0x00, 0x00, 0x1b, 0x00, 0x00, 0x00, 0x5c, 0x00, 0x00, 0x34, 0x3e, 0xc5, 0x00, 0x00,
        0x00, 0x00, 0x00, 0x04, 0x00, 0x00, 0x7a, 0x00, 0x00, 0x00, 0x0a, 0x01, 0x00, 0x00, 0x00, 0x00,
        0x00, 0x00, 0x7a, 0x7a, 0x7a, 0x7a, 0x7a, 0x00, 0x00, 0x00, 0x40, 0x1b, 0x1b, 0x88, 0x1b, 0x1b,
        0x1b, 0x1b, 0x1b, 0x1b, 0x1b, 0x1f, 0x1b, 0x00, 0x00, 0x00, 0x00, 0x00, 0x0b, 0x00, 0x00, 0x00,
        0x00, 0x04, 0x00, 0x00, 0x50, 0x3e, 0x7a, 0x7a, 0x00, 0x00, 0x40, 0x00, 0x40, 0x00, 0x00, 0x00,
        0x00, 0x00, 0x00, 0x08, 0x87, 0x00, 0x00, 0xff, 0xff, 0xff, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00,
        0x01, 0x00, 0xff, 0x3d, 0x00, 0x11, 0x4d, 0x00, 0x00, 0x01, 0xd4, 0xd4, 0xd4, 0xd4, 0x2d, 0xd4,
        0xd4, 0xff, 0xff, 0xff, 0xfa, 0x01, 0xd4, 0x00, 0xd4, 0x00, 0x00, 0xd4, 0xd4, 0xd4, 0xd4, 0xd4,
        0xd4, 0x1e, 0x1e, 0x1e, 0x1e, 0x00, 0x00, 0xfe, 0xf9, 0x1e, 0x1e, 0x1e, 0x1e, 0x1e, 0x1e, 0x00,
        0x16, 0xd4, 0xd4, 0xd4, 0xd4, 0xd4, 0xd4, 0xd4, 0xd4, 0xd4, 0x00, 0x00, 0x80, 0x20, 0x00, 0x00,
        0xff, 0x2b, 0x2b, 0x2b, 0x2b, 0x35, 0xd4, 0xd4, 0x47, 0x3f, 0xd4, 0xd4, 0xd6, 0xd4, 0xd4, 0x00,
        0x00, 0x00, 0x00, 0x00, 0x32, 0x4a, 0x4a, 0x4a, 0x4a, 0x71, 0x00, 0x1b, 0x1b, 0x1b, 0x1b, 0x1b,
        0x1f, 0x1b, 0x1b, 0x1b, 0x57, 0x57, 0x57, 0x57, 0x00, 0x00, 0x1b, 0x08, 0x2b, 0x16, 0xc3, 0x00,
        0x00, 0x00, 0x29, 0x30, 0x03, 0xff, 0x03, 0x03, 0x03, 0x03, 0x07, 0x00, 0x00, 0x01, 0x0b, 0xff,
        0xff, 0xf5, 0xf5, 0xf5, 0x00, 0x00, 0xfe, 0xfa, 0x0f, 0x0f, 0x08, 0x00, 0xff, 0x00, 0x53, 0x3f,
        0x00, 0x04, 0x5d, 0xa8, 0x2e, 0xff, 0xff, 0x00, 0x2f, 0x2f, 0x05, 0xff, 0xff, 0xff, 0x2f, 0x2f,
        0x2f, 0x0a, 0x0a, 0x0a, 0x0a, 0x30, 0xff, 0xff, 0xff, 0xf0, 0x0a, 0x0a, 0x0a, 0x00, 0xff, 0x3f,
        0x4f, 0x00, 0x00, 0x00, 0x00, 0x08, 0x00, 0x00, 0x71, 0x00, 0x2e, 0x00, 0x00, 0x00, 0x00, 0x00,
        0x71, 0x71, 0x00, 0x71, 0x71, 0x71, 0xf5, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0xf8, 0xff,
        0xff, 0xff, 0x00, 0x00, 0x00, 0x00, 0x00, 0xdb, 0x3f, 0x00, 0xfa, 0x71, 0x71, 0x71, 0x00, 0x00,
        0x00, 0x01, 0x00, 0x00, 0x00, 0x71, 0x71, 0x71, 0x71, 0x71
    ];

    #[test]
    fn bi_valid() {
        let mut stream = libz_rs_sys::z_stream {
            next_in: std::ptr::null_mut(),
            avail_in: 0,
            total_in: 0,
            next_out: std::ptr::null_mut(),
            avail_out: 0,
            total_out: 0,
            msg: std::ptr::null_mut(),
            state: std::ptr::null_mut(),
            zalloc: None,
            zfree: None,
            opaque: std::ptr::null_mut(),
            data_type: 0,
            adler: 0,
            reserved: 0,
        };

        let err = unsafe {
            deflateInit2_(
                &mut stream,
                1,
                Z_DEFLATED,
                31,
                1,
                Z_FILTERED,
                VERSION,
                STREAM_SIZE,
            )
        };

        assert_eq!(ReturnCode::from(err), ReturnCode::Ok);

        stream.next_in = &BI_VALID_INPUT as *const u8 as *mut u8;
        let mut next_out = [0u8; 1236];
        stream.next_out = next_out.as_mut_ptr();

        stream.avail_in = 554;
        stream.avail_out = 31;

        let err = unsafe { deflate(&mut stream, DeflateFlush::Finish as i32) };
        assert_eq!(ReturnCode::from(err), ReturnCode::Ok);

        stream.avail_in = 0;
        stream.avail_out = 498;
        let err = unsafe { deflate(&mut stream, DeflateFlush::Finish as i32) };
        assert_eq!(ReturnCode::from(err), ReturnCode::StreamEnd);

        let err = unsafe { deflateEnd(&mut stream) };
        assert_eq!(ReturnCode::from(err), ReturnCode::Ok);
    }

    #[rustfmt::skip]
    const BLOCK_OPEN_INPUT: [u8; 495] = [
        0x1d, 0x1d, 0x00, 0x00, 0x00, 0x4a, 0x4a, 0x4a, 0xaf, 0xaf, 0xaf, 0xaf, 0x4a, 0x4a, 0x4a, 0x4a,
        0x3f, 0x3e, 0xaf, 0xff, 0xff, 0xff, 0x11, 0xff, 0xff, 0xff, 0xff, 0xdf, 0x00, 0x00, 0x00, 0x01,
        0x3f, 0x7d, 0x00, 0x50, 0x00, 0x00, 0xc8, 0x01, 0x2b, 0x60, 0xc8, 0x00, 0x24, 0x06, 0xff, 0xff,
        0x4a, 0x4e, 0x4a, 0x7d, 0xc8, 0x01, 0xf1, 0x2b, 0x28, 0xb2, 0xb2, 0x60, 0x25, 0xc8, 0x06, 0x00,
        0x00, 0x00, 0x31, 0x00, 0x01, 0xb2, 0xb2, 0xb2, 0xff, 0xff, 0xfd, 0xb2, 0xb2, 0x40, 0xff, 0x7d,
        0x3b, 0x34, 0x3e, 0xff, 0xff, 0x4a, 0x4a, 0x01, 0xf1, 0xff, 0x02, 0xff, 0x3f, 0xff, 0x02, 0xff,
        0xff, 0xff, 0xbf, 0x0a, 0xff, 0x00, 0x01, 0x3f, 0xb3, 0xff, 0x26, 0x00, 0x00, 0x13, 0x00, 0xc8,
        0x3e, 0x3e, 0x3e, 0x4a, 0x76, 0x4a, 0x4a, 0x2e, 0x7d, 0x3e, 0x3e, 0x3e, 0x3e, 0x1d, 0x1d, 0x1d,
        0xfe, 0xea, 0xef, 0x80, 0x01, 0x00, 0x00, 0x40, 0x00, 0x00, 0xba, 0x00, 0x06, 0xfa, 0xb9, 0x11,
        0xbf, 0x98, 0xee, 0x45, 0x7e, 0x04, 0x00, 0xff, 0xff, 0xff, 0x67, 0xc3, 0xc3, 0xc3, 0xc3, 0x00,
        0x1d, 0x1d, 0xe1, 0xe3, 0x00, 0xc3, 0x1d, 0x98, 0x1d, 0x1d, 0x1d, 0x1d, 0x1d, 0x00, 0x00, 0x00,
        0x02, 0x00, 0x00, 0x00, 0xe8, 0x00, 0x00, 0x1d, 0x1d, 0x1d, 0xfa, 0x1e, 0x12, 0xff, 0xff, 0xff,
        0x00, 0x01, 0xa7, 0xff, 0xff, 0xff, 0x1d, 0x1d, 0x1d, 0x63, 0xff, 0xff, 0xff, 0x1f, 0x00, 0x00,
        0x10, 0x40, 0x00, 0x00, 0xad, 0xff, 0xff, 0x3f, 0x51, 0x00, 0xf8, 0xff, 0xff, 0x8a, 0x01, 0x05,
        0x00, 0x00, 0x03, 0x00, 0x00, 0xff, 0x00, 0x00, 0x00, 0x05, 0x40, 0x1f, 0x08, 0x0a, 0x00, 0xff,
        0xff, 0x01, 0x00, 0x12, 0x00, 0x00, 0x01, 0x00, 0x3f, 0x40, 0x1d, 0x1d, 0x1d, 0x1d, 0x1d, 0x1d,
        0x21, 0x00, 0x1d, 0x00, 0x00, 0x00, 0xe4, 0x00, 0x00, 0x00, 0x07, 0x00, 0x00, 0xe6, 0xe6, 0x34,
        0xe6, 0xe6, 0xe6, 0xe6, 0xff, 0x2b, 0xee, 0x1d, 0x1d, 0x1d, 0x93, 0x1d, 0x1d, 0x1d, 0xee, 0x2b,
        0xee, 0x01, 0x81, 0x1d, 0x00, 0x00, 0x58, 0x00, 0x00, 0x01, 0x14, 0x00, 0x1b, 0x00, 0x00, 0x2c,
        0x00, 0x00, 0x00, 0xdb, 0x00, 0x45, 0x7e, 0x00, 0x00, 0x00, 0xfb, 0xbd, 0x00, 0x06, 0x21, 0xd3,
        0x00, 0xff, 0xff, 0xff, 0xff, 0xff, 0x00, 0x49, 0x49, 0xc9, 0x49, 0x3d, 0x00, 0x34, 0x01, 0x00,
        0x00, 0x6a, 0x2b, 0x00, 0x00, 0x50, 0x40, 0xf0, 0xf0, 0xf0, 0xf0, 0xa3, 0xa3, 0xa3, 0xa3, 0xf0,
        0xf0, 0x06, 0xfa, 0xa9, 0x01, 0x10, 0xbf, 0x98, 0x9d, 0x2b, 0xee, 0x2d, 0x21, 0x01, 0xdb, 0x00,
        0x45, 0x10, 0x00, 0x00, 0x7e, 0x00, 0x00, 0xe7, 0x00, 0xff, 0xff, 0x00, 0xf6, 0x00, 0x00, 0x00,
        0xf9, 0x00, 0x00, 0x00, 0x11, 0x00, 0x00, 0x00, 0xe2, 0x00, 0x00, 0x00, 0x2d, 0x00, 0x00, 0x00,
        0x2f, 0x00, 0x3f, 0x54, 0x1d, 0x1d, 0x1d, 0x4c, 0x4c, 0x4c, 0x4c, 0x2a, 0x4c, 0x4c, 0x10, 0xff,
        0xff, 0x1a, 0x00, 0x00, 0x01, 0xff, 0x00, 0xff, 0xf9, 0x00, 0x3f, 0x53, 0xcc, 0xcc, 0xcc, 0xcc,
        0x6e, 0x00, 0x00, 0x01, 0xf8, 0xff, 0xff, 0xff, 0x49, 0x04, 0x2c, 0x01, 0x00, 0x1d, 0x00, 0x07,
        0x01, 0xff, 0x00, 0x00, 0x00, 0xf8, 0xff, 0x09, 0x00, 0x27, 0x00, 0x08, 0x21, 0x1c, 0x00, 0x00,
        0x00, 0x00, 0x1d, 0x05, 0x00, 0x00, 0x00, 0x2c, 0x53, 0x3f, 0x00, 0x01, 0x00, 0x00, 0xe6, 0xff,
        0xff, 0xff, 0x6a, 0x2b, 0xee, 0xe6, 0x6a, 0x2b, 0xee, 0x2b, 0xee, 0xee, 0x2b, 0xee, 0x00
    ];

    #[test]
    fn block_open_quick() {
        let mut stream = libz_rs_sys::z_stream {
            next_in: std::ptr::null_mut(),
            avail_in: 0,
            total_in: 0,
            next_out: std::ptr::null_mut(),
            avail_out: 0,
            total_out: 0,
            msg: std::ptr::null_mut(),
            state: std::ptr::null_mut(),
            zalloc: None,
            zfree: None,
            opaque: std::ptr::null_mut(),
            data_type: 0,
            adler: 0,
            reserved: 0,
        };

        const MAX_WBITS: i32 = 15; // 32kb LZ77 window

        let err = unsafe {
            deflateInit2_(
                &mut stream,
                1,
                Z_DEFLATED,
                -MAX_WBITS,
                1,
                Z_FILTERED,
                VERSION,
                STREAM_SIZE,
            )
        };

        assert_eq!(ReturnCode::from(err), ReturnCode::Ok);

        stream.next_in = &BLOCK_OPEN_INPUT as *const u8 as *mut u8;
        let mut next_out = [0u8; 1116];
        let next_out_start = next_out.as_ptr() as usize;
        stream.next_out = next_out.as_mut_ptr();

        stream.avail_in = BLOCK_OPEN_INPUT.len() as _;
        loop {
            let written = stream.next_out as usize - next_out_start;
            stream.avail_out = (next_out.len() - written) as _;

            if stream.avail_out > 38 {
                stream.avail_out = 38;
            }

            let err = unsafe { deflate(&mut stream, DeflateFlush::Finish as i32) };
            if ReturnCode::from(err) == ReturnCode::StreamEnd {
                break;
            }

            assert_eq!(ReturnCode::from(err), ReturnCode::Ok);
        }

        let compressed_size = stream.next_out as usize - next_out.as_mut_ptr() as usize;

        let err = unsafe { deflateEnd(&mut stream) };
        assert_eq!(ReturnCode::from(err), ReturnCode::Ok);

        let mut stream = libz_rs_sys::z_stream {
            next_in: std::ptr::null_mut(),
            avail_in: 0,
            total_in: 0,
            next_out: std::ptr::null_mut(),
            avail_out: 0,
            total_out: 0,
            msg: std::ptr::null_mut(),
            state: std::ptr::null_mut(),
            zalloc: None,
            zfree: None,
            opaque: std::ptr::null_mut(),
            data_type: 0,
            adler: 0,
            reserved: 0,
        };

        let err = unsafe { inflateInit2_(&mut stream, -MAX_WBITS, VERSION, STREAM_SIZE) };
        assert_eq!(ReturnCode::from(err), ReturnCode::Ok);

        stream.next_in = next_out.as_mut_ptr();
        stream.avail_in = compressed_size as _;

        let mut uncompressed = [0u8; BLOCK_OPEN_INPUT.len()];
        stream.next_out = uncompressed.as_mut_ptr();
        stream.avail_out = uncompressed.len() as _;

        let err = unsafe { inflate(&mut stream, Z_NO_FLUSH) };
        assert_eq!(ReturnCode::from(err), ReturnCode::StreamEnd);

        let err = unsafe { inflateEnd(&mut stream) };
        assert_eq!(ReturnCode::from(err), ReturnCode::Ok);

        assert_eq!(uncompressed, BLOCK_OPEN_INPUT);
    }

    #[test]
    fn block_open_fast() {
        let mut stream = libz_rs_sys::z_stream {
            next_in: std::ptr::null_mut(),
            avail_in: 0,
            total_in: 0,
            next_out: std::ptr::null_mut(),
            avail_out: 0,
            total_out: 0,
            msg: std::ptr::null_mut(),
            state: std::ptr::null_mut(),
            zalloc: None,
            zfree: None,
            opaque: std::ptr::null_mut(),
            data_type: 0,
            adler: 0,
            reserved: 0,
        };

        const MAX_WBITS: i32 = 15; // 32kb LZ77 window

        let err = unsafe {
            deflateInit2_(
                &mut stream,
                2, // fast
                Z_DEFLATED,
                -MAX_WBITS,
                1,
                Z_FILTERED,
                VERSION,
                STREAM_SIZE,
            )
        };

        assert_eq!(ReturnCode::from(err), ReturnCode::Ok);

        stream.next_in = &BLOCK_OPEN_INPUT as *const u8 as *mut u8;
        let mut next_out = [0u8; 1116];
        let next_out_start = next_out.as_ptr() as usize;
        stream.next_out = next_out.as_mut_ptr();

        stream.avail_in = BLOCK_OPEN_INPUT.len() as _;
        loop {
            let written = stream.next_out as usize - next_out_start;
            stream.avail_out = (next_out.len() - written) as _;

            if stream.avail_out > 38 {
                stream.avail_out = 38;
            }

            let err = unsafe { deflate(&mut stream, DeflateFlush::Finish as i32) };
            if ReturnCode::from(err) == ReturnCode::StreamEnd {
                break;
            }

            assert_eq!(ReturnCode::from(err), ReturnCode::Ok);
        }

        let compressed_size = stream.next_out as usize - next_out_start;

        let err = unsafe { deflateEnd(&mut stream) };
        assert_eq!(ReturnCode::from(err), ReturnCode::Ok);

        let mut stream = libz_rs_sys::z_stream {
            next_in: std::ptr::null_mut(),
            avail_in: 0,
            total_in: 0,
            next_out: std::ptr::null_mut(),
            avail_out: 0,
            total_out: 0,
            msg: std::ptr::null_mut(),
            state: std::ptr::null_mut(),
            zalloc: None,
            zfree: None,
            opaque: std::ptr::null_mut(),
            data_type: 0,
            adler: 0,
            reserved: 0,
        };

        let err = unsafe { inflateInit2_(&mut stream, -MAX_WBITS, VERSION, STREAM_SIZE) };
        assert_eq!(ReturnCode::from(err), ReturnCode::Ok);

        stream.next_in = next_out.as_mut_ptr();
        stream.avail_in = compressed_size as _;

        let mut uncompressed = [0u8; BLOCK_OPEN_INPUT.len()];
        stream.next_out = uncompressed.as_mut_ptr();
        stream.avail_out = uncompressed.len() as _;

        let err = unsafe { inflate(&mut stream, Z_NO_FLUSH) };
        assert_eq!(ReturnCode::from(err), ReturnCode::StreamEnd);

        let err = unsafe { inflateEnd(&mut stream) };
        assert_eq!(ReturnCode::from(err), ReturnCode::Ok);

        assert_eq!(uncompressed, BLOCK_OPEN_INPUT);
    }

    #[test]
    fn block_open_slow() {
        let mut stream = libz_rs_sys::z_stream {
            next_in: std::ptr::null_mut(),
            avail_in: 0,
            total_in: 0,
            next_out: std::ptr::null_mut(),
            avail_out: 0,
            total_out: 0,
            msg: std::ptr::null_mut(),
            state: std::ptr::null_mut(),
            zalloc: None,
            zfree: None,
            opaque: std::ptr::null_mut(),
            data_type: 0,
            adler: 0,
            reserved: 0,
        };

        const MAX_WBITS: i32 = 15; // 32kb LZ77 window

        let err = unsafe {
            deflateInit2_(
                &mut stream,
                9, // fast
                Z_DEFLATED,
                -MAX_WBITS,
                1,
                Z_FILTERED,
                VERSION,
                STREAM_SIZE,
            )
        };

        assert_eq!(ReturnCode::from(err), ReturnCode::Ok);

        stream.next_in = &BLOCK_OPEN_INPUT as *const u8 as *mut u8;
        let mut next_out = [0u8; 1116];
        let next_out_start = next_out.as_ptr() as usize;
        stream.next_out = next_out.as_mut_ptr();

        stream.avail_in = BLOCK_OPEN_INPUT.len() as _;
        loop {
            let written = stream.next_out as usize - next_out_start;
            stream.avail_out = (next_out.len() - written) as _;

            if stream.avail_out > 38 {
                stream.avail_out = 38;
            }

            let err = unsafe { deflate(&mut stream, DeflateFlush::Finish as i32) };
            if ReturnCode::from(err) == ReturnCode::StreamEnd {
                break;
            }

            assert_eq!(ReturnCode::from(err), ReturnCode::Ok);
        }

        let compressed_size = stream.next_out as usize - next_out_start;

        let err = unsafe { deflateEnd(&mut stream) };
        assert_eq!(ReturnCode::from(err), ReturnCode::Ok);

        let mut stream = libz_rs_sys::z_stream {
            next_in: std::ptr::null_mut(),
            avail_in: 0,
            total_in: 0,
            next_out: std::ptr::null_mut(),
            avail_out: 0,
            total_out: 0,
            msg: std::ptr::null_mut(),
            state: std::ptr::null_mut(),
            zalloc: None,
            zfree: None,
            opaque: std::ptr::null_mut(),
            data_type: 0,
            adler: 0,
            reserved: 0,
        };

        let err = unsafe { inflateInit2_(&mut stream, -MAX_WBITS, VERSION, STREAM_SIZE) };
        assert_eq!(ReturnCode::from(err), ReturnCode::Ok);

        stream.next_in = next_out.as_mut_ptr();
        stream.avail_in = compressed_size as _;

        let mut uncompressed = [0u8; BLOCK_OPEN_INPUT.len()];
        stream.next_out = uncompressed.as_mut_ptr();
        stream.avail_out = uncompressed.len() as _;

        let err = unsafe { inflate(&mut stream, Z_NO_FLUSH) };
        assert_eq!(ReturnCode::from(err), ReturnCode::StreamEnd);

        let err = unsafe { inflateEnd(&mut stream) };
        assert_eq!(ReturnCode::from(err), ReturnCode::Ok);

        assert_eq!(uncompressed, BLOCK_OPEN_INPUT);
    }
}

#[test]
fn test_deflate_tune() {
    let mut compr = [0; 128];

    let good_length = 3;
    let max_lazy = 5;
    let nice_length = 18;
    let max_chain = 6;

    let mut c_stream = MaybeUninit::zeroed();

    let err = unsafe {
        libz_rs_sys::deflateTune(
            c_stream.as_mut_ptr(),
            good_length,
            max_lazy,
            nice_length,
            max_chain,
        )
    };
    assert_eq!(err, libz_rs_sys::Z_STREAM_ERROR);

    let err = unsafe {
        libz_rs_sys::deflateInit_(
            c_stream.as_mut_ptr(),
            libz_rs_sys::Z_BEST_COMPRESSION,
            VERSION,
            core::mem::size_of::<libz_rs_sys::z_stream>() as _,
        )
    };
    assert_eq!(err, libz_rs_sys::Z_OK);

    let c_stream = unsafe { c_stream.assume_init_mut() };

    let err = unsafe {
        libz_rs_sys::deflateTune(c_stream, good_length, max_lazy, nice_length, max_chain)
    };
    assert_eq!(err, libz_rs_sys::Z_OK);

    let input = "Hello, World!\n";

    c_stream.next_in = input.as_ptr() as *mut u8;
    c_stream.next_out = compr.as_mut_ptr();

    while c_stream.total_in as usize != input.len() && (c_stream.total_out as usize) < compr.len() {
        c_stream.avail_in = 1;
        c_stream.avail_out = 1; /* force small buffers */

        let err = unsafe { libz_rs_sys::deflate(c_stream, Z_NO_FLUSH) };
        assert_eq!(err, libz_rs_sys::Z_OK);
    }

    /* Finish the stream, still forcing small buffers: */
    loop {
        c_stream.avail_out = 1;
        let err = unsafe { libz_rs_sys::deflate(c_stream, libz_ng_sys::Z_FINISH) };
        if err == libz_ng_sys::Z_STREAM_END {
            break;
        };
        assert_eq!(err, libz_rs_sys::Z_OK);
    }

    let err = unsafe { libz_rs_sys::deflateEnd(c_stream) };
    assert_eq!(err, libz_rs_sys::Z_OK);
}

#[test]
fn deflate_medium_fizzle_bug() {
    const EXPECTED: &[u8] = &[
        120, 156, 99, 96, 128, 3, 73, 6, 26, 3, 71, 218, 2, 28, 182, 214, 17, 225, 50, 85, 100, 14,
        0, 132, 7, 24, 220,
    ];

    const INPUT: &str = "\0\0\0\0\0\0\0\0\0\0\0\u{19}\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0~\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0%\0\0\0\0\0\0\0\0\0\0\0\0";

    let mut output = [0; EXPECTED.len()];

    let config = DeflateConfig::new(6);
    let (output, err) = zlib_rs::deflate::compress_slice(&mut output, INPUT.as_bytes(), config);
    assert_eq!(err, ReturnCode::Ok);

    assert_eq!(output, EXPECTED);
}

fn assert_deflate_bound_correct((config, source_len): (DeflateConfig, c_ulong)) {
    assert_eq_rs_ng!({
        let mut strm = MaybeUninit::zeroed();

        // first validate the config
        let err = deflateInit2_(
            strm.as_mut_ptr(),
            config.level,
            config.method as i32,
            config.window_bits,
            config.mem_level,
            config.strategy as i32,
            VERSION,
            STREAM_SIZE,
        );

        assert_eq!(ReturnCode::from(err), ReturnCode::Ok);

        let bound = deflateBound(strm.as_mut_ptr(), source_len);

        let ret = unsafe { deflateEnd(strm.as_mut_ptr()) };
        assert_eq!(ret, Z_OK);

        bound
    });
}

#[test]
#[cfg_attr(miri, ignore = "slow")]
fn deflate_bound_correct() {
    ::quickcheck::quickcheck(test as fn(_) -> _);

    fn test(input: (DeflateConfig, c_ulong)) -> bool {
        assert_deflate_bound_correct(input);

        true
    }
}

#[test]
fn deflate_bound_correct_basic() {
    let config = DeflateConfig::default();

    assert_deflate_bound_correct((config, 42));
    assert_deflate_bound_correct((config, 123456));
    assert_deflate_bound_correct((config, 1 << 24));
}

#[test]
fn deflate_bound_correct_windows() {
    // on windows, c_ulong is just 32 bits wide. That leads to rounding that is different to what
    // we'd get when using usize in rust

    let config = DeflateConfig {
        level: 9,
        method: Method::Deflated,
        window_bits: -13,
        mem_level: 5,
        strategy: Strategy::Filtered,
    };

    // this value is dangerously close to u32::MAX, and the calculation will run into overflow
    //    u32::MAX = 4294967296
    let source_len = 4294967233;

    assert_deflate_bound_correct((config, source_len));

    let config = DeflateConfig {
        level: 0,
        method: Method::Deflated,
        window_bits: 15,
        mem_level: 5,
        strategy: Strategy::HuffmanOnly,
    };
    // this value is dangerously close to u32::MAX, and the calculation will run into overflow
    //    u32::MAX = 4294967296
    let source_len = 4294967289;

    assert_deflate_bound_correct((config, source_len));
}

fn deflate_bound_gzip_header_help(
    (config, source_len, extra, name, comment): (DeflateConfig, c_ulong, CString, CString, CString),
) -> bool {
    let extra_len = extra.as_bytes().len();

    let extra = extra.as_ptr().cast_mut().cast::<u8>();
    let name = name.as_ptr().cast_mut().cast::<u8>();
    let comment = comment.as_ptr().cast_mut().cast::<u8>();

    assert_eq_rs_ng!({
        let mut strm = MaybeUninit::zeroed();

        // first validate the config
        let err = deflateInit2_(
            strm.as_mut_ptr(),
            config.level,
            config.method as i32,
            config.window_bits,
            config.mem_level,
            config.strategy as i32,
            zlibVersion(),
            core::mem::size_of::<z_stream>() as _,
        );

        if err != 0 {
            return true;
        }

        let mut header = gz_header {
            text: 0,
            time: 0,
            xflags: 0,
            os: 0,
            extra_len: extra_len as _,
            extra,
            extra_max: 0,
            name,
            name_max: 0,
            comment,
            comm_max: 0,
            hcrc: 1,
            done: 0,
        };

        // this may fail if the config is not set up for gzip
        let _ = deflateSetHeader(strm.as_mut_ptr(), &mut header);

        let bound = deflateBound(strm.as_mut_ptr(), source_len);

        deflateEnd(strm.as_mut_ptr());

        bound
    });

    true
}

#[test]
fn gz_header_text_and_hcrc_check() {
    // when constructing the gz header flags, zlib-rs performed a check
    // for `text > 0` that should have been `text != 0`, similarly for hcrc.
    let config = DeflateConfig {
        level: 9,
        method: Method::Deflated,
        window_bits: 31,
        mem_level: 3,
        strategy: Strategy::Fixed,
    };

    assert_eq_rs_ng!({
        let mut strm = MaybeUninit::zeroed();

        // first validate the config
        let err = deflateInit2_(
            strm.as_mut_ptr(),
            config.level,
            config.method as i32,
            config.window_bits,
            config.mem_level,
            config.strategy as i32,
            zlibVersion(),
            core::mem::size_of::<z_stream>() as _,
        );

        assert_eq!(err, 0);

        let strm = strm.assume_init_mut();
        let empty_c_string = [0u8];

        let mut header = gz_header {
            text: -42,
            time: 0,
            os: 0,
            extra: core::ptr::null_mut(),
            extra_len: 0,
            name: empty_c_string.as_ptr() as *mut _,
            comment: empty_c_string.as_ptr() as *mut _,
            hcrc: -42,
            //
            xflags: 0,
            extra_max: 0,
            name_max: 0,
            comm_max: 0,
            done: 0,
        };

        // this may fail if the config is not set up for gzip
        let _ = deflateSetHeader(strm, &mut header);

        let input = "\0\u{2}\0\0\0\0\0\0\0\u{10}";
        let mut output = [0u8; 32];

        strm.avail_in = input.len() as _;
        strm.avail_out = output.len() as _;

        strm.next_in = input.as_ptr().cast_mut();
        strm.next_out = output.as_mut_ptr();

        let err = deflate(strm, DeflateFlush::NoFlush as i32);
        assert_eq!(err, 0);

        deflateEnd(strm);

        output
    });
}

#[test]
fn gzip_header_long_name_and_comment() {
    // A name or comment that does not fit in the pending buffer (512 bytes at memLevel 1)
    // is written across several calls.
    for (name_len, comment_len) in [(600, 0), (0, 511), (0, 512), (0, 639)] {
        assert_eq_rs_ng!({
            let mut name = vec![b'n'; name_len];
            name.push(0);
            let mut comment = vec![b'c'; comment_len];
            comment.push(0);

            let mut strm = MaybeUninit::<z_stream>::zeroed();
            let err = deflateInit2_(
                strm.as_mut_ptr(),
                6,
                8,
                31,
                1,
                0,
                zlibVersion(),
                core::mem::size_of::<z_stream>() as _,
            );
            assert_eq!(err, 0);
            let strm = strm.assume_init_mut();

            let mut header = gz_header {
                text: 0,
                time: 0,
                os: 0,
                extra: core::ptr::null_mut(),
                extra_len: 0,
                name: name.as_mut_ptr(),
                comment: comment.as_mut_ptr(),
                hcrc: 1,
                xflags: 0,
                extra_max: 0,
                name_max: 0,
                comm_max: 0,
                done: 0,
            };
            assert_eq!(deflateSetHeader(strm, &mut header), 0);

            let input = b"hello";
            strm.next_in = input.as_ptr().cast_mut();
            strm.avail_in = input.len() as _;

            let mut output = Vec::new();
            let mut chunk = [0u8; 509];
            let mut err = 0;
            for _ in 0..64 {
                strm.next_out = chunk.as_mut_ptr();
                strm.avail_out = chunk.len() as _;
                err = deflate(strm, DeflateFlush::Finish as i32);
                output.extend_from_slice(&chunk[..chunk.len() - strm.avail_out as usize]);
                if err != 0 {
                    break;
                }
            }

            deflateEnd(strm);

            (err, output)
        });
    }
}

#[test]
#[cfg_attr(miri, ignore = "slow")]
fn deflate_bound_gzip_header() {
    ::quickcheck::quickcheck(deflate_bound_gzip_header_help as fn(_) -> _);
}

#[test]
fn deflate_bound_gzip_header_basic() {
    deflate_bound_gzip_header_help((
        DeflateConfig::default(),
        1234,
        CString::from_vec_with_nul("extra\0".as_bytes().to_vec()).unwrap(),
        CString::from_vec_with_nul("name\0".as_bytes().to_vec()).unwrap(),
        CString::from_vec_with_nul("comment\0".as_bytes().to_vec()).unwrap(),
    ));
}

#[test]
#[cfg_attr(
    target_endian = "big",
    ignore = "we don't support DFLTCC, which changes the bounds in zlib-ng"
)]
fn test_compress_bound_windows() {
    let source_len = (u32::MAX - 6) as core::ffi::c_ulong;

    assert_eq_rs_ng!({ compressBound(source_len as _) });

    assert_eq!(
        libz_rs_sys::compressBound(source_len as _),
        libz_rs_sys::compressBound_z(source_len as _) as c_ulong,
    );
}

#[test]
#[cfg_attr(
    target_endian = "big",
    ignore = "we don't support DFLTCC, which changes the bounds in zlib-ng"
)]
fn test_compress_bound() {
    ::quickcheck::quickcheck(test as fn(_) -> _);

    fn test(source_len: core::ffi::c_ulong) -> bool {
        assert_eq_rs_ng!({ compressBound(source_len as _) });

        assert_eq!(
            libz_rs_sys::compressBound(source_len as _),
            libz_rs_sys::compressBound_z(source_len as _) as c_ulong,
        );

        true
    }
}

#[test]
fn test_compress_param() {
    let config = DeflateConfig::new(2);

    let input =
        "Scheduling and executing async tasks is a job handled by an async runtime, such as\0";

    assert_eq_rs_ng!({
        let mut output = [0; 1024];

        let mut strm = MaybeUninit::zeroed();

        // first validate the config
        let err = deflateInit2_(
            strm.as_mut_ptr(),
            config.level,
            config.method as i32,
            config.window_bits,
            config.mem_level,
            config.strategy as i32,
            VERSION,
            STREAM_SIZE,
        );
        assert_eq!(err, 0);

        let stream = strm.assume_init_mut();

        stream.next_out = output.as_mut_ptr();
        stream.avail_out = output.len() as _;

        let offset = input.len() / 2;

        stream.next_in = input.as_ptr() as *mut u8;
        stream.avail_in = offset as _;

        let err = deflate(stream, DeflateFlush::NoFlush as i32);
        assert_eq!(err, 0);

        let err = deflateParams(stream, 8, Strategy::Rle as i32);
        assert_eq!(err, 0);

        assert_eq!(stream.next_in as usize - input.as_ptr() as usize, offset);

        stream.avail_in = (input.len() - offset) as _;

        let err = deflate(stream, DeflateFlush::Finish as i32);
        assert_eq!(err, ReturnCode::StreamEnd as i32);

        let err = deflateEnd(stream);
        assert_eq!(err, 0);

        output[..stream.total_out as usize].to_vec()
    });
}

#[test]
fn test_dict_deflate() {
    let config = DeflateConfig {
        level: Z_BEST_COMPRESSION,
        ..Default::default()
    };

    const DICTIONARY: &str = "hello";
    const HELLO: &str = "hello, hello!\0";

    assert_eq_rs_ng!({
        let mut strm = MaybeUninit::zeroed();

        // first validate the config
        let err = deflateInit2_(
            strm.as_mut_ptr(),
            config.level,
            config.method as i32,
            config.window_bits,
            config.mem_level,
            config.strategy as i32,
            zlibVersion(),
            core::mem::size_of::<z_stream>() as _,
        );

        assert_eq!(ReturnCode::from(err), ReturnCode::Ok);

        let strm = strm.assume_init_mut();

        let err = deflateSetDictionary(strm, DICTIONARY.as_ptr(), DICTIONARY.len() as _);

        assert_eq!(ReturnCode::from(err), ReturnCode::Ok);

        let dict_id = strm.adler;
        let mut compr = [0; 32];
        strm.next_out = compr.as_mut_ptr();
        strm.avail_out = compr.len() as _;

        strm.next_in = HELLO.as_ptr() as *mut u8;
        strm.avail_in = HELLO.len() as _;

        let err = deflate(strm, DeflateFlush::Finish as i32);
        assert_eq!(ReturnCode::from(err), ReturnCode::StreamEnd);

        let err = deflateEnd(strm);
        assert_eq!(ReturnCode::from(err), ReturnCode::Ok);

        (dict_id as c_ulong, compr)
    });
}

#[test]
fn test_deflate_prime() {
    unsafe fn deflate_prime_32(stream: &mut libz_rs_sys::z_stream, value: i32) -> i32 {
        // zlib's deflatePrime() takes at most 16 bits
        let err = libz_rs_sys::deflatePrime(stream, 16, value & 0xffff);
        if err != libz_rs_sys::Z_OK {
            return err;
        }

        libz_rs_sys::deflatePrime(stream, 16, value >> 16)
    }

    let config = DeflateConfig {
        level: -1,
        method: Method::Deflated,
        window_bits: -15, // deflate as raw bytes
        mem_level: 8,
        strategy: Strategy::Default,
    };

    unsafe {
        let mut strm = MaybeUninit::zeroed();

        // first validate the config
        let err = libz_rs_sys::deflateInit2_(
            strm.as_mut_ptr(),
            config.level,
            config.method as i32,
            config.window_bits,
            config.mem_level,
            config.strategy as i32,
            VERSION,
            STREAM_SIZE,
        );
        assert_eq!(err, 0);

        let strm = strm.assume_init_mut();

        /* Gzip magic number */
        use libz_rs_sys::deflatePrime;
        let mut err;
        err = deflatePrime(strm, 16, 0x8b1f);
        assert_eq!(ReturnCode::from(err), ReturnCode::Ok);
        /* Gzip compression method (deflate) */
        err = deflatePrime(strm, 8, 0x08);
        assert_eq!(ReturnCode::from(err), ReturnCode::Ok);
        /* Gzip flags (one byte, using two odd bit calls) */
        err = deflatePrime(strm, 3, 0x0);
        assert_eq!(ReturnCode::from(err), ReturnCode::Ok);
        err = deflatePrime(strm, 5, 0x0);
        assert_eq!(ReturnCode::from(err), ReturnCode::Ok);
        /* Gzip modified time */
        err = deflate_prime_32(strm, 0);
        assert_eq!(ReturnCode::from(err), ReturnCode::Ok);
        /* Gzip extra flags */
        err = deflatePrime(strm, 8, 0x0);
        assert_eq!(ReturnCode::from(err), ReturnCode::Ok);
        /* Gzip operating system */
        err = deflatePrime(strm, 8, 255);
        assert_eq!(ReturnCode::from(err), ReturnCode::Ok);

        const HELLO: &str = "hello, hello!\0";

        strm.next_in = HELLO.as_ptr() as *mut u8;
        strm.avail_in = HELLO.len() as _;

        let mut compr = [0xAA; 64];
        strm.next_out = compr.as_mut_ptr();
        strm.avail_out = compr.len() as _;

        err = libz_rs_sys::deflate(strm, DeflateFlush::Finish as i32);
        assert_eq!(err, ReturnCode::StreamEnd as i32);

        /* Gzip uncompressed data crc32 */
        let crc = libz_rs_sys::crc32(0, HELLO.as_ptr(), HELLO.len() as _);
        err = deflate_prime_32(strm, crc as _);
        assert_eq!(err, 0);
        /* Gzip uncompressed data length */
        err = deflate_prime_32(strm, HELLO.len() as _);
        assert_eq!(err, 0);

        let total_out = strm.total_out;

        err = libz_rs_sys::deflateEnd(strm);
        assert_eq!(err, 0); // inflate with gzip header

        // now inflate it again
        let inflate_config = InflateConfig {
            window_bits: 15 + 32,
        };

        let mut strm = MaybeUninit::zeroed();

        let err = libz_rs_sys::inflateInit2_(
            strm.as_mut_ptr(),
            inflate_config.window_bits,
            VERSION,
            STREAM_SIZE,
        );
        assert_eq!(ReturnCode::from(err), ReturnCode::Ok);

        let strm = strm.assume_init_mut();

        strm.next_in = compr.as_mut_ptr();
        strm.avail_in = total_out as _;

        let mut uncompr = vec![0; 32];
        strm.next_out = uncompr.as_mut_ptr();
        strm.avail_out = uncompr.len() as _;

        // the crc checksum is not actually in the buffer, so the check of the checksum will error
        // out with a BufError because there is insufficient input.
        let err = libz_rs_sys::inflate(strm, DeflateFlush::Finish as i32);
        assert_eq!(ReturnCode::from(err), ReturnCode::BufError);
        assert_eq!(&uncompr[..strm.total_out as usize], HELLO.as_bytes());

        inflateEnd(strm);
    }
}

#[test]
fn small_window() {
    let deflate_config = DeflateConfig {
        level: Z_BEST_COMPRESSION,
        method: Method::Deflated,
        window_bits: -9,
        mem_level: 8,
        strategy: Strategy::Default,
    };

    let inflate_config = InflateConfig {
        window_bits: deflate_config.window_bits,
    };

    let plain: [u8; 128] = std::array::from_fn(|i| i as u8);
    let dictionary1 = vec![b'a'; (1 << 9) - plain.len() / 2];

    assert_eq_rs_ng!({
        let mut strm = MaybeUninit::zeroed();

        // first validate the config
        let err = deflateInit2_(
            strm.as_mut_ptr(),
            deflate_config.level,
            deflate_config.method as i32,
            deflate_config.window_bits,
            deflate_config.mem_level,
            deflate_config.strategy as i32,
            VERSION,
            STREAM_SIZE,
        );
        assert_eq!(ReturnCode::from(err), ReturnCode::Ok);

        let strm = strm.assume_init_mut();

        let err = deflateSetDictionary(strm, dictionary1.as_ptr(), dictionary1.len() as _);
        assert_eq!(ReturnCode::from(err), ReturnCode::Ok);

        let err = deflateSetDictionary(strm, plain.as_ptr(), plain.len() as _);
        assert_eq!(ReturnCode::from(err), ReturnCode::Ok);

        strm.next_in = plain.as_ptr() as *mut u8;
        strm.avail_in = plain.len() as _;

        let mut compr = [0; 32];
        strm.next_out = compr.as_mut_ptr();
        strm.avail_out = compr.len() as _;

        let err = deflate(strm, DeflateFlush::Finish as i32);
        assert_eq!(ReturnCode::from(err), ReturnCode::StreamEnd);

        let err = deflateEnd(strm);
        assert_eq!(ReturnCode::from(err), ReturnCode::Ok);

        // now inflate it again
        let mut strm = MaybeUninit::zeroed();

        let err = inflateInit2_(
            strm.as_mut_ptr(),
            inflate_config.window_bits,
            VERSION,
            STREAM_SIZE,
        );
        assert_eq!(ReturnCode::from(err), ReturnCode::Ok);

        let strm = strm.assume_init_mut();

        let err = inflateSetDictionary(strm, dictionary1.as_ptr(), dictionary1.len() as _);
        assert_eq!(ReturnCode::from(err), ReturnCode::Ok);

        let err = inflateSetDictionary(strm, plain.as_ptr(), plain.len() as _);
        assert_eq!(ReturnCode::from(err), ReturnCode::Ok);

        strm.next_in = compr.as_mut_ptr();
        strm.avail_in = compr.len() as _;

        let mut plain_again = vec![0; plain.len()];
        strm.next_out = plain_again.as_mut_ptr();
        strm.avail_out = plain_again.len() as _;

        let err = inflate(strm, DeflateFlush::NoFlush as i32);
        assert_eq!(ReturnCode::from(err), ReturnCode::StreamEnd);

        let err = inflateEnd(strm);
        assert_eq!(ReturnCode::from(err), ReturnCode::Ok);

        compr
    });
}

#[test]
fn test_deflate_pending() {
    const HELLO: &str = "hello, hello!\0";

    let config = DeflateConfig::default();

    let mut strm = MaybeUninit::zeroed();

    unsafe {
        // first validate the config
        let err = libz_rs_sys::deflateInit2_(
            strm.as_mut_ptr(),
            config.level,
            config.method as i32,
            config.window_bits,
            config.mem_level,
            config.strategy as i32,
            VERSION,
            STREAM_SIZE,
        );
        assert_eq!(err, 0);

        let strm = strm.assume_init_mut();

        let mut compr = [0; 32];
        strm.next_in = HELLO.as_ptr() as *mut u8;
        strm.next_out = compr.as_mut_ptr();

        let it_in = HELLO.as_bytes().chunks(1);
        let mut it_out = compr.chunks(1);

        for (_, _) in it_in.zip(&mut it_out) {
            strm.avail_in = 1;
            strm.avail_out = 1;
            let err = deflate(strm, DeflateFlush::NoFlush as i32);
            assert_eq!(err, 0);
        }

        let mut ped = 0;
        let mut bits = 0;

        let err = libz_rs_sys::deflatePending(strm, std::ptr::null_mut(), std::ptr::null_mut());
        assert_eq!(err, 0);

        let err = libz_rs_sys::deflatePending(strm, &mut ped, std::ptr::null_mut());
        assert_eq!(err, 0);

        let err = libz_rs_sys::deflatePending(strm, std::ptr::null_mut(), &mut bits);
        assert_eq!(err, 0);

        let err = libz_rs_sys::deflatePending(strm, &mut ped, &mut bits);
        assert_eq!(err, 0);

        assert!(bits >= 0);
        assert!(bits <= 7);

        /* Finish the stream, still forcing small buffers: */
        for _ in it_out {
            strm.avail_out = 1;
            let err = deflate(strm, libz_rs_sys::Z_FINISH);
            if err == libz_rs_sys::Z_STREAM_END {
                break;
            };
            assert_eq!(err, 0);
        }

        let err = deflateEnd(strm);
        assert_eq!(err, 0);
    }
}

#[test]
fn test_deflate_used() {
    const HELLO: &str = "hello, hello!\0";

    let config = DeflateConfig::default();

    let mut strm = MaybeUninit::zeroed();

    unsafe {
        // a NULL stream is a stream error
        assert_eq!(
            libz_rs_sys::deflateUsed(core::ptr::null_mut(), &mut 0),
            ReturnCode::StreamError as i32,
        );

        let err = libz_rs_sys::deflateInit2_(
            strm.as_mut_ptr(),
            config.level,
            config.method as i32,
            config.window_bits,
            config.mem_level,
            config.strategy as i32,
            VERSION,
            STREAM_SIZE,
        );
        assert_eq!(err, 0);

        let strm = strm.assume_init_mut();

        // A NULL `bits` pointer is tolerated (and just ignored), still Z_OK
        let err = libz_rs_sys::deflateUsed(strm, std::ptr::null_mut());
        assert_eq!(err, 0);

        // Before any flush to a byte boundary, the value is 0
        let mut bits = -1;
        let err = libz_rs_sys::deflateUsed(strm, &mut bits);
        assert_eq!(err, 0);
        assert_eq!(bits, 0);

        let mut compr = [0; 32];
        strm.next_in = HELLO.as_ptr() as *mut u8;
        strm.next_out = compr.as_mut_ptr();
        strm.avail_in = HELLO.len() as _;
        strm.avail_out = compr.len() as _;

        let err = deflate(strm, libz_rs_sys::Z_FINISH);
        assert_eq!(err, libz_rs_sys::Z_STREAM_END);

        // after flushing the final block to a byte boundary, the number of bits
        // used in the last byte is in 1..=8.
        let mut bits = -1;
        let err = libz_rs_sys::deflateUsed(strm, &mut bits);
        assert_eq!(err, 0);

        // 7 bits is what stock zlib reports.
        assert_eq!(bits, 7);

        let err = deflateEnd(strm);
        assert_eq!(err, 0);
    }
}

/// The stored (level 0) implementation has some custom logic for `bits_used`.
#[test]
fn test_deflate_used_stored() {
    let config = DeflateConfig {
        level: 0,
        ..DeflateConfig::default()
    };

    let mut strm = MaybeUninit::zeroed();

    unsafe {
        let err = libz_rs_sys::deflateInit2_(
            strm.as_mut_ptr(),
            config.level,
            config.method as i32,
            config.window_bits,
            config.mem_level,
            config.strategy as i32,
            VERSION,
            STREAM_SIZE,
        );
        assert_eq!(err, 0);

        let strm = strm.assume_init_mut();

        let input = b"a stored block carries raw bytes\0";
        let mut compr = [0; 128];
        strm.next_in = input.as_ptr() as *mut u8;
        strm.next_out = compr.as_mut_ptr();
        strm.avail_in = input.len() as _;
        strm.avail_out = compr.len() as _;

        let err = deflate(strm, libz_rs_sys::Z_FINISH);
        assert_eq!(err, libz_rs_sys::Z_STREAM_END);

        let mut bits = -1;
        let err = libz_rs_sys::deflateUsed(strm, &mut bits);
        assert_eq!(err, 0);

        // Always a full byte.
        assert_eq!(bits, 8);

        let err = deflateEnd(strm);
        assert_eq!(err, 0);
    }
}

#[test]
fn test_deflate_used_copy() {
    let config = DeflateConfig::default();

    let mut source = MaybeUninit::zeroed();

    unsafe {
        let err = libz_rs_sys::deflateInit2_(
            source.as_mut_ptr(),
            config.level,
            config.method as i32,
            config.window_bits,
            config.mem_level,
            config.strategy as i32,
            VERSION,
            STREAM_SIZE,
        );
        assert_eq!(err, 0);

        let source = source.assume_init_mut();

        let input = b"just some string...\0";
        let mut compr = [0; 128];
        source.next_in = input.as_ptr() as *mut u8;
        source.next_out = compr.as_mut_ptr();
        source.avail_in = input.len() as _;
        source.avail_out = compr.len() as _;

        let err = deflate(source, libz_rs_sys::Z_FINISH);
        assert_eq!(err, libz_rs_sys::Z_STREAM_END);

        let mut src_bits = -1;
        assert_eq!(libz_rs_sys::deflateUsed(source, &mut src_bits), Z_OK);
        assert!((1..=8).contains(&src_bits));

        let mut dest = MaybeUninit::zeroed();
        let err = libz_rs_sys::deflateCopy(dest.as_mut_ptr(), source);
        assert_eq!(err, Z_OK);
        let dest = dest.assume_init_mut();

        let mut dst_bits = -1;
        assert_eq!(libz_rs_sys::deflateUsed(dest, &mut dst_bits), Z_OK);
        assert_eq!(dst_bits, src_bits);

        assert_eq!(deflateEnd(source), 0);
        assert_eq!(deflateEnd(dest), 0);
    }
}

/// test deflate() with DeflateFlush::Full
#[test]
fn test_flush() {
    let config = DeflateConfig::default();

    const HELLO: &str = "hello, hello!\0";
    let mut compr = [0; 32];

    unsafe {
        let mut strm = MaybeUninit::zeroed();

        // first validate the config
        let err = libz_rs_sys::deflateInit2_(
            strm.as_mut_ptr(),
            config.level,
            config.method as i32,
            config.window_bits,
            config.mem_level,
            config.strategy as i32,
            VERSION,
            STREAM_SIZE,
        );
        assert_eq!(ReturnCode::from(err), ReturnCode::Ok);

        let stream = strm.assume_init_mut();

        stream.next_in = HELLO.as_ptr() as *mut u8;
        stream.next_out = compr.as_mut_ptr();

        stream.avail_in = 3;
        stream.avail_out = compr.len() as _;

        let err = libz_rs_sys::deflate(stream, DeflateFlush::FullFlush as i32);
        assert_eq!(ReturnCode::from(err), ReturnCode::Ok);

        // force an error in the first compressed block
        compr[3] += 1;
        stream.avail_in = (HELLO.len() - 3) as _;

        let err = libz_rs_sys::deflate(stream, DeflateFlush::Finish as i32);
        assert_eq!(ReturnCode::from(err), ReturnCode::StreamEnd);

        let err = libz_rs_sys::deflateEnd(stream);
        assert_eq!(ReturnCode::from(err), ReturnCode::Ok);
    }

    test_sync(&compr)
}

// test inflateSync()
fn test_sync(compr: &[u8]) {
    let mut uncompr = [0xAA; 32];

    let mut stream = MaybeUninit::zeroed();

    let config = InflateConfig::default();

    unsafe {
        let err = libz_rs_sys::inflateInit2_(
            stream.as_mut_ptr(),
            config.window_bits,
            VERSION,
            STREAM_SIZE,
        );
        assert_eq!(ReturnCode::from(err), ReturnCode::Ok);

        let stream = stream.assume_init_mut();

        stream.next_in = compr.as_ptr() as *mut u8;
        stream.avail_in = 2; // read just the zlib header

        stream.next_out = uncompr.as_mut_ptr();
        stream.avail_out = uncompr.len() as _;

        let err = libz_rs_sys::inflate(stream, DeflateFlush::NoFlush as i32);
        assert_eq!(ReturnCode::from(err), ReturnCode::Ok);

        stream.avail_in = (compr.len() - 2) as _; // read all compressed data
        let err = libz_rs_sys::inflateSync(stream); // but skip the damaged part (at index 3)
        assert_eq!(ReturnCode::from(err), ReturnCode::Ok);

        let err = libz_rs_sys::inflate(stream, DeflateFlush::Finish as i32);
        assert_eq!(ReturnCode::from(err), ReturnCode::StreamEnd);

        let err = libz_rs_sys::inflateEnd(stream);
        assert_eq!(ReturnCode::from(err), ReturnCode::Ok);
    }
}

#[test]
fn test_deflate_hash_head_0() {
    use libz_rs_sys::{
        deflate, deflateEnd, deflateInit2_, deflateParams, Z_DEFLATED, Z_FINISH, Z_FULL_FLUSH,
        Z_HUFFMAN_ONLY, Z_SYNC_FLUSH,
    };

    const MAX_WBITS: i32 = 15;

    let mut strm = MaybeUninit::zeroed();
    let mut err;

    err = unsafe {
        deflateInit2_(
            strm.as_mut_ptr(),
            1,
            Z_DEFLATED,
            -15,
            4,
            Z_HUFFMAN_ONLY,
            VERSION,
            STREAM_SIZE,
        )
    };
    assert_eq!(ReturnCode::from(err), ReturnCode::Ok);

    let strm = unsafe { strm.assume_init_mut() };

    let mut next_in = [0x30; 9698];

    next_in[8193] = 0x00;
    next_in[8194] = 0x00;
    next_in[8195] = 0x00;
    next_in[8199] = 0x8a;

    strm.next_in = next_in.as_mut_ptr();
    let mut next_out = [0u8; 21572];
    strm.next_out = next_out.as_mut_ptr();

    strm.avail_in = 0;
    strm.avail_out = 1348;
    err = unsafe { deflateParams(strm, 3, Z_FILTERED) };
    assert_eq!(ReturnCode::from(err), ReturnCode::Ok);

    strm.avail_in = 6728;
    strm.avail_out = 2696;
    err = unsafe { deflate(strm, Z_SYNC_FLUSH) };
    assert_eq!(ReturnCode::from(err), ReturnCode::Ok);

    strm.avail_in = 15;
    strm.avail_out = 1348;
    err = unsafe { deflateParams(strm, 9, Z_FILTERED) };
    assert_eq!(ReturnCode::from(err), ReturnCode::Ok);

    strm.avail_in = 1453;
    strm.avail_out = 1348;
    err = unsafe { deflate(strm, Z_FULL_FLUSH) };

    assert_eq!(ReturnCode::from(err), ReturnCode::Ok);

    strm.avail_in = (next_in.as_mut_ptr() as usize + next_in.len() - strm.next_in as usize) as _;
    strm.avail_out = (next_out.as_ptr() as usize + next_out.len() - strm.next_out as usize) as _;
    err = unsafe { deflate(strm, Z_FINISH) };
    assert_eq!(ReturnCode::from(err), ReturnCode::StreamEnd);

    let compressed_size = strm.next_out as usize - next_out.as_ptr() as usize;

    err = unsafe { deflateEnd(strm) };

    assert_eq!(ReturnCode::from(err), ReturnCode::Ok);

    let mut strm = MaybeUninit::zeroed();

    err = unsafe { inflateInit2_(strm.as_mut_ptr(), -MAX_WBITS, VERSION, STREAM_SIZE) };
    assert_eq!(ReturnCode::from(err), ReturnCode::Ok);

    let strm = unsafe { strm.assume_init_mut() };

    strm.next_in = next_out.as_mut_ptr();
    strm.avail_in = compressed_size as _;
    let mut uncompressed = [0; 9698];
    assert_eq!(next_in.len(), uncompressed.len());

    strm.next_out = uncompressed.as_mut_ptr();
    strm.avail_out = uncompressed.len() as _;

    err = unsafe { inflate(strm, Z_NO_FLUSH) };
    assert_eq!(ReturnCode::from(err), ReturnCode::StreamEnd);

    err = unsafe { inflateEnd(strm) };
    assert_eq!(ReturnCode::from(err), ReturnCode::Ok);

    assert_eq!(uncompressed, next_in);
}

#[test]
fn test_deflate_copy_small() {
    test_deflate_copy_help("hello, hello!\0".as_bytes())
}

#[test]
#[cfg_attr(miri, ignore = "too slow")]
fn test_deflate_copy_large() {
    test_deflate_copy_help(LCET10.as_bytes())
}

/// This test
///
/// - compresses half of the input, flushes, then compresses the remainder
/// - compresses half of the input, flushes, copies the state, then compresses
///   the remainder using the copy
///
/// It then asserts that the output is the same, testing that the copy was succesful.
fn test_deflate_copy_help(input: &[u8]) {
    let config = DeflateConfig::default();

    let _ = assert_eq_rs_ng!({
        let mut strm_full = MaybeUninit::zeroed();

        let err = deflateInit2_(
            strm_full.as_mut_ptr(),
            config.level,
            config.method as i32,
            config.window_bits,
            config.mem_level,
            config.strategy as i32,
            VERSION,
            STREAM_SIZE,
        );
        assert_eq!(err, 0);

        let strm_full = strm_full.assume_init_mut();

        let mut full_out = vec![0u8; input.len() * 2 + 64];

        strm_full.next_out = full_out.as_mut_ptr();
        strm_full.avail_out = full_out.len() as u32;

        let half_full = input.len() / 2;
        let mut pos_full = 0;

        while pos_full < half_full {
            strm_full.next_in = input.as_ptr().add(pos_full) as *mut u8;
            let before_in = strm_full.total_in;
            strm_full.avail_in = (half_full - pos_full) as u32;

            let err = deflate(strm_full, DeflateFlush::NoFlush as i32);
            assert_eq!(err, 0);
            assert_ne!(strm_full.avail_out, 0);

            let used = (strm_full.total_in - before_in) as usize;
            assert!(used > 0);
            pos_full += used;
        }

        strm_full.next_in = core::ptr::null_mut();
        strm_full.avail_in = 0;
        let err = deflate(strm_full, DeflateFlush::SyncFlush as i32);
        assert_eq!(err, 0);
        assert_ne!(strm_full.avail_out, 0);

        while pos_full < input.len() {
            strm_full.next_in = input.as_ptr().add(pos_full) as *mut u8;
            let before_in = strm_full.total_in;
            strm_full.avail_in = (input.len() - pos_full) as u32;

            let err = deflate(strm_full, DeflateFlush::NoFlush as i32);
            assert_eq!(err, 0);
            assert_ne!(strm_full.avail_out, 0);

            let used = (strm_full.total_in - before_in) as usize;
            assert!(used > 0);
            pos_full += used;
        }

        strm_full.next_in = core::ptr::null_mut();
        strm_full.avail_in = 0;
        let err = deflate(strm_full, DeflateFlush::SyncFlush as i32);
        assert_eq!(err, 0);
        assert_ne!(strm_full.avail_out, 0);

        loop {
            let err = deflate(strm_full, DeflateFlush::Finish as i32);
            if ReturnCode::from(err) == ReturnCode::StreamEnd {
                break;
            }
            assert_eq!(err, 0);
            assert_ne!(strm_full.avail_out, 0);
        }

        let full_total_out = strm_full.total_out as usize;
        let err = deflateEnd(strm_full);
        assert_eq!(err, 0);

        full_out.truncate(full_total_out);

        let mut strm_half = MaybeUninit::zeroed();

        let err = deflateInit2_(
            strm_half.as_mut_ptr(),
            config.level,
            config.method as i32,
            config.window_bits,
            config.mem_level,
            config.strategy as i32,
            VERSION,
            STREAM_SIZE,
        );
        assert_eq!(err, 0);

        let strm_half = strm_half.assume_init_mut();

        let mut copy_out = vec![0u8; input.len() * 2 + 64];

        strm_half.next_out = copy_out.as_mut_ptr();
        strm_half.avail_out = copy_out.len() as u32;

        let half = input.len() / 2;
        let mut pos = 0;

        while pos < half {
            strm_half.next_in = input.as_ptr().add(pos) as *mut u8;
            let before_in = strm_half.total_in;
            strm_half.avail_in = (half - pos) as u32;

            let err = deflate(strm_half, DeflateFlush::NoFlush as i32);
            assert_eq!(err, 0);
            assert_ne!(strm_half.avail_out, 0);

            let used = (strm_half.total_in - before_in) as usize;
            assert!(used > 0);
            pos += used;
        }

        strm_half.next_in = core::ptr::null_mut();
        strm_half.avail_in = 0;
        let err = deflate(strm_half, DeflateFlush::SyncFlush as i32);
        assert_eq!(err, 0);
        assert_ne!(strm_half.avail_out, 0);

        let mut copy = MaybeUninit::uninit();
        let err = deflateCopy(copy.as_mut_ptr(), strm_half);
        assert_eq!(err, 0);

        let err = deflateEnd(strm_half);
        assert_eq!(err, -3); // still partway through according to your original expectation

        let copy = copy.assume_init_mut();

        while pos < input.len() {
            copy.next_in = input.as_ptr().add(pos) as *mut u8;
            let before_in = copy.total_in;
            copy.avail_in = (input.len() - pos) as u32;

            let err = deflate(copy, DeflateFlush::NoFlush as i32);
            assert_eq!(err, 0);
            assert_ne!(copy.avail_out, 0);

            let used = (copy.total_in - before_in) as usize;
            assert!(used > 0);
            pos += used;
        }

        copy.next_in = core::ptr::null_mut();
        copy.avail_in = 0;
        let err = deflate(copy, DeflateFlush::SyncFlush as i32);
        assert_eq!(err, 0);
        assert_ne!(copy.avail_out, 0);

        loop {
            let err = deflate(copy, DeflateFlush::Finish as i32);
            if ReturnCode::from(err) == ReturnCode::StreamEnd {
                break;
            }
            assert_eq!(err, 0);
            assert_ne!(copy.avail_out, 0);
        }

        let copy_total_out = copy.total_out as usize;
        let err = deflateEnd(copy);
        assert_eq!(err, 0);

        copy_out.truncate(copy_total_out);

        assert_eq!(full_out, copy_out);

        full_out
    });
}

#[test]
fn version_error() {
    use libz_rs_sys::{deflateInit_, z_stream, zlibVersion, Z_OK, Z_VERSION_ERROR};

    let mut stream = core::mem::MaybeUninit::zeroed();

    let ret = unsafe {
        deflateInit_(
            stream.as_mut_ptr(),
            1,
            zlibVersion(),
            core::mem::size_of::<z_stream>() as i32,
        )
    };
    assert_eq!(ret, Z_OK);

    let ret = unsafe { deflateEnd(stream.as_mut_ptr()) };
    assert_eq!(ret, Z_OK);

    // invalid stream size
    let ret = unsafe { deflateInit_(stream.as_mut_ptr(), 1, zlibVersion(), 1) };
    assert_eq!(ret, Z_VERSION_ERROR);

    // version is null
    let ret = unsafe {
        deflateInit_(
            stream.as_mut_ptr(),
            1,
            core::ptr::null(),
            core::mem::size_of::<z_stream>() as i32,
        )
    };
    assert_eq!(ret, Z_VERSION_ERROR);

    // version is invalid
    let ret = unsafe {
        deflateInit_(
            stream.as_mut_ptr(),
            1,
            b"!\0".as_ptr() as *const c_char,
            core::mem::size_of::<z_stream>() as i32,
        )
    };
    assert_eq!(ret, Z_VERSION_ERROR);

    // version is invalid, deflateInit2_
    let ret = unsafe {
        deflateInit2_(
            stream.as_mut_ptr(),
            1,
            0,
            0,
            0,
            0,
            b"!\0".as_ptr() as *const c_char,
            core::mem::size_of::<z_stream>() as i32,
        )
    };
    assert_eq!(ret, Z_VERSION_ERROR);
}

#[test]
fn gzip_with_header() {
    let extra = "some extra stuff\0";
    let name = "nomen est omen\0";
    let comment = "such comment\0";

    let config = DeflateConfig {
        window_bits: 31,
        ..Default::default()
    };

    let output = assert_eq_rs_ng!({
        let mut stream = MaybeUninit::<z_stream>::zeroed();

        let err = unsafe {
            deflateInit2_(
                stream.as_mut_ptr(),
                config.level,
                config.method as i32,
                config.window_bits,
                config.mem_level,
                config.strategy as i32,
                zlibVersion(),
                core::mem::size_of::<z_stream>() as c_int,
            )
        };
        assert_eq!(err, 0);

        let stream = unsafe { stream.assume_init_mut() };

        let mut header = gz_header {
            text: 0,
            time: 0,
            xflags: 0,
            os: 0,
            extra: extra.as_ptr() as *mut _,
            extra_len: extra.len() as _,
            extra_max: 0,
            name: name.as_ptr() as *mut _,
            name_max: 0,
            comment: comment.as_ptr() as *mut _,
            comm_max: 0,
            hcrc: 1,
            done: 0,
        };

        let err = unsafe { deflateSetHeader(stream, &mut header) };
        assert_eq!(err, 0);

        let input = b"Hello World\n";
        stream.next_in = input.as_ptr() as *mut _;
        stream.avail_in = input.len() as _;

        let mut output = [0u8; 256];
        stream.next_out = output.as_mut_ptr();
        stream.avail_out = output.len() as _;

        let err = unsafe { deflate(stream, DeflateFlush::Finish as _) };
        assert_eq!(err, ReturnCode::StreamEnd as i32);

        let n = stream.total_out as usize;

        let err = unsafe { deflateEnd(stream) };
        assert_eq!(err, 0);

        let output = output[..n].to_vec();

        assert_eq!(output.len(), 81);

        output
    });

    assert_eq_rs_ng!({
        let mut stream = MaybeUninit::<z_stream>::zeroed();

        let err = unsafe {
            inflateInit2_(
                stream.as_mut_ptr(),
                config.window_bits,
                zlibVersion(),
                core::mem::size_of::<z_stream>() as c_int,
            )
        };
        assert_eq!(err, 0);

        let stream = unsafe { stream.assume_init_mut() };

        let mut input = output.clone();
        stream.next_in = input.as_mut_ptr() as _;
        stream.avail_in = input.len() as _;

        let mut output = [0u8; 12];
        stream.next_out = output.as_mut_ptr();
        stream.avail_out = output.len() as _;

        let mut extra_buf = [0u8; 64];
        let mut name_buf = [0u8; 64];
        let mut comment_buf = [0u8; 64];

        let mut header = gz_header {
            text: 0,
            time: 0,
            xflags: 0,
            os: 0,
            extra: extra_buf.as_mut_ptr(),
            extra_len: 0,
            extra_max: extra_buf.len() as _,
            name: name_buf.as_mut_ptr(),
            name_max: name_buf.len() as _,
            comment: comment_buf.as_mut_ptr(),
            comm_max: comment_buf.len() as _,
            hcrc: 0,
            done: 0,
        };

        let err = unsafe { inflateGetHeader(stream, &mut header) };
        assert_eq!(err, 0);

        let err = unsafe { inflate(stream, DeflateFlush::NoFlush as _) };
        assert_eq!(
            err,
            ReturnCode::StreamEnd as i32,
            "{:?}",
            if stream.msg.is_null() {
                None
            } else {
                Some(unsafe { CStr::from_ptr(stream.msg) })
            }
        );

        let err = inflateEnd(stream);
        assert_eq!(ReturnCode::from(err), ReturnCode::Ok);

        assert!(!header.comment.is_null());
        assert_eq!(
            unsafe { CStr::from_ptr(header.comment.cast()) }
                .to_str()
                .unwrap(),
            comment.trim_end_matches('\0')
        );

        assert!(!header.name.is_null());
        assert_eq!(
            unsafe { CStr::from_ptr(header.name.cast()) }
                .to_str()
                .unwrap(),
            name.trim_end_matches('\0')
        );

        assert!(!header.extra.is_null());
        assert_eq!(
            unsafe { CStr::from_ptr(header.extra.cast()) }
                .to_str()
                .unwrap(),
            extra.trim_end_matches('\0')
        );
    });
}

mod fuzz_based_tests {
    use super::{FIREWORKS, LCET10, PAPER_100K};
    use crate::helpers::compress_slice_ng;
    use libz_rs_sys::gz_header;
    use zlib_rs::{
        deflate::{compress_slice, DeflateConfig, Method, Strategy},
        ReturnCode,
    };

    fn fuzz_based_test(input: &[u8], config: DeflateConfig, expected: &[u8]) {
        let mut output_rs = vec![0; 1 << 19];
        let (output_rs, err) = compress_slice(&mut output_rs, input, config);
        assert_eq!(err, ReturnCode::Ok);

        if !cfg!(miri) {
            let mut output_ng = vec![0; 1 << 19];
            let (output_ng, err) = compress_slice_ng(&mut output_ng, input, config);
            assert_eq!(err, ReturnCode::Ok);

            assert_eq!(output_rs, output_ng);
        }

        if !expected.is_empty() {
            assert_eq!(output_rs, expected);
        }
    }

    #[cfg(not(miri))]
    quickcheck::quickcheck! {
        fn rs_is_ng(bytes: Vec<u8>) -> bool {
            fuzz_based_test(&bytes, DeflateConfig::default(), &[]);

            true
        }
    }

    #[test]
    #[cfg_attr(miri, ignore = "too slow")]
    fn compress_lcet10() {
        fuzz_based_test(LCET10.as_bytes(), DeflateConfig::default(), &[])
    }

    #[test]
    #[cfg_attr(miri, ignore = "too slow")]
    #[cfg_attr(
        target_family = "wasm",
        ignore = "zlib-ng compresses differently on wasm"
    )]
    fn compress_paper_100k() {
        let mut config = DeflateConfig::default();

        for n in 0..=9 {
            config.level = n;
            fuzz_based_test(PAPER_100K, config, &[])
        }
    }

    #[test]
    #[cfg_attr(miri, ignore = "too slow")]
    fn compress_fireworks() {
        let mut config = DeflateConfig::default();

        for n in 0..=9 {
            config.level = n;
            fuzz_based_test(FIREWORKS, config, &[])
        }
    }

    #[test]
    fn simple_rle() {
        fuzz_based_test(
            "\0\0\0\0\u{6}".as_bytes(),
            DeflateConfig {
                level: -1,
                method: Method::Deflated,
                window_bits: 11,
                mem_level: 4,
                strategy: Strategy::Rle,
            },
            &[56, 17, 99, 0, 2, 54, 0, 0, 11, 0, 7],
        )
    }

    #[test]
    fn fill_window_out_of_bounds() {
        const INPUT: &[u8] = &[
            0x71, 0x71, 0x71, 0x71, 0x71, 0x6a, 0x71, 0x71, 0x71, 0x71, 0x71, 0x71, 0x71, 0x71,
            0x71, 0x71, 0x71, 0x71, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x1d, 0x1d, 0x1d, 0x1d, 0x63,
            0x63, 0x63, 0x63, 0x63, 0x1d, 0x1d, 0x1d, 0x1d, 0x1d, 0x1d, 0x1d, 0x1d, 0x1d, 0x1d,
            0x1d, 0x27, 0x0, 0x0, 0x0, 0x1d, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x71, 0x71, 0x71,
            0x71, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x31, 0x0, 0x0,
            0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0,
            0x0, 0x0, 0x0, 0x0, 0x1d, 0x1d, 0x0, 0x0, 0x0, 0x0, 0x50, 0x50, 0x50, 0x50, 0x50, 0x50,
            0x50, 0x50, 0x50, 0x50, 0x50, 0x50, 0x50, 0x50, 0x50, 0x50, 0x50, 0x50, 0x48, 0x50,
            0x50, 0x50, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x2c, 0x0, 0x0, 0x0, 0x0, 0x4a,
            0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x71, 0x71, 0x71, 0x71, 0x71, 0x71,
            0x71, 0x71, 0x71, 0x71, 0x71, 0x71, 0x71, 0x71, 0x71, 0x71, 0x70, 0x71, 0x71, 0x0, 0x0,
            0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x71, 0x71, 0x71, 0x71, 0x6a, 0x0, 0x0, 0x0, 0x0,
            0x71, 0x0, 0x71, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0,
            0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0,
            0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0,
            0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x31, 0x0, 0x0, 0x0, 0x0,
            0x0, 0x0, 0x0, 0x0, 0x71, 0x71, 0x71, 0x71, 0x71, 0x71, 0x71, 0x71, 0x71, 0x71, 0x71,
            0x71, 0x71, 0x0, 0x4a, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x71, 0x71,
            0x71, 0x71, 0x71, 0x71, 0x71, 0x71, 0x71, 0x71, 0x71, 0x71, 0x71, 0x71, 0x71, 0x71,
            0x70, 0x71, 0x71, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x71, 0x71, 0x71, 0x71,
            0x6a, 0x0, 0x0, 0x0, 0x0, 0x71, 0x0, 0x71, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0,
            0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0,
            0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0,
            0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0,
            0x31, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x1d, 0x1d, 0x0, 0x0, 0x0, 0x0,
            0x50, 0x50, 0x50, 0x50, 0x50, 0x50, 0x50, 0x50, 0x50, 0x50, 0x50, 0x50, 0x50, 0x50,
            0x50, 0x50, 0x50, 0x50, 0x48, 0x50, 0x0, 0x0, 0x71, 0x71, 0x71, 0x71, 0x3b, 0x3f, 0x71,
            0x71, 0x71, 0x71, 0x71, 0x71, 0x71, 0x50, 0x50, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0,
            0x2c, 0x0, 0x0, 0x0, 0x0, 0x4a, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x71,
            0x71, 0x71, 0x71, 0x71, 0x71, 0x71, 0x71, 0x71, 0x71, 0x71, 0x71, 0x71, 0x71, 0x71,
            0x71, 0x70, 0x71, 0x71, 0x0, 0x0, 0x0, 0x6, 0x0, 0x0, 0x0, 0x0, 0x0, 0x71, 0x71, 0x71,
            0x71, 0x71, 0x71, 0x70, 0x71, 0x71, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0,
            0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x71, 0x71, 0x71, 0x71, 0x3b, 0x3f, 0x71, 0x71, 0x71,
            0x71, 0x71, 0x71, 0x71, 0x71, 0x71, 0x71, 0x71, 0x71, 0x71, 0x71, 0x71, 0x71, 0x71,
            0x71, 0x3b, 0x3f, 0x71, 0x71, 0x71, 0x71, 0x71, 0x71, 0x71, 0x20, 0x0, 0x0, 0x0, 0x0,
            0x0, 0x0, 0x0, 0x71, 0x75, 0x71, 0x71, 0x71, 0x71, 0x71, 0x71, 0x71, 0x71, 0x71, 0x71,
            0x71, 0x71, 0x71, 0x71, 0x71, 0x71, 0x71, 0x71, 0x71, 0x71, 0x10, 0x0, 0x71, 0x71,
            0x71, 0x71, 0x71, 0x71, 0x71, 0x71, 0x71, 0x71, 0x3b, 0x71, 0x71, 0x71, 0x71, 0x71,
            0x71, 0x76, 0x71, 0x34, 0x34, 0x34, 0x34, 0x34, 0x34, 0x71, 0x71, 0x71, 0x71, 0x71,
            0x71, 0x71, 0x71, 0x10, 0x0, 0x71, 0x71, 0x71, 0x71, 0x71, 0x71, 0x71, 0x71, 0x71,
            0x71, 0x3b, 0x71, 0x71, 0x71, 0x71, 0x71, 0x71, 0x76, 0x71, 0x34, 0x34, 0x34, 0x34,
            0x34, 0x34, 0x34, 0x34, 0x34, 0x34, 0x34, 0x34, 0x34, 0x34, 0x34, 0x34, 0x34, 0x34,
            0x34, 0x34, 0x34, 0x34, 0x34, 0x34, 0x0, 0x0, 0x0, 0x0, 0x0, 0x34, 0x34, 0x34, 0x34,
            0x34, 0x34, 0x34, 0x34, 0x34, 0x34, 0x34, 0x34, 0x34, 0x34, 0x34, 0x34, 0x34, 0x34,
            0x34, 0x34, 0x34, 0x34, 0x34, 0x34, 0x34, 0x34, 0x34, 0x34, 0x34, 0x34, 0x34, 0x34,
            0x34, 0x34, 0x34, 0x34, 0x34, 0x34, 0x34, 0x34, 0x34, 0x34, 0x34, 0x34, 0x34, 0x34,
            0x34, 0x34, 0x30, 0x34, 0x34, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0,
            0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0,
            0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0,
            0x0, 0x0, 0x71, 0x0, 0x0, 0x0, 0x0, 0x6,
        ];

        fuzz_based_test(
            INPUT,
            DeflateConfig {
                level: -1,
                method: Method::Deflated,
                window_bits: 9,
                mem_level: 1,
                strategy: Strategy::HuffmanOnly,
            },
            &[
                0x18, 0x19, 0x4, 0xc1, 0x21, 0x1, 0xc4, 0x0, 0x10, 0x3, 0xb0, 0x18, 0x29, 0x1e,
                0x7e, 0x17, 0x83, 0xf5, 0x70, 0x6c, 0xac, 0xfe, 0xc9, 0x27, 0xdb, 0xb6, 0x6f, 0xdb,
                0xb6, 0x6d, 0xdb, 0x80, 0x24, 0xb9, 0xbb, 0xbb, 0x24, 0x49, 0x92, 0x24, 0xf, 0x2,
                0xd8, 0x36, 0x0, 0xf0, 0x3, 0x0, 0x0, 0x24, 0xd0, 0xb6, 0x6d, 0xdb, 0xb6, 0x6d,
                0xdb, 0xbe, 0x6d, 0xf9, 0x13, 0x4, 0xc7, 0x4, 0x0, 0x80, 0x30, 0x0, 0xc3, 0x22,
                0x68, 0xf, 0x36, 0x90, 0xc2, 0xb5, 0xfa, 0x7f, 0x48, 0x80, 0x81, 0xb, 0x40, 0x55,
                0x55, 0x55, 0xd5, 0x16, 0x80, 0xaa, 0x7, 0x9, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0,
                0xe, 0x7c, 0x82, 0xe0, 0x98, 0x0, 0x0, 0x0, 0x4, 0x60, 0x10, 0xf9, 0x8c, 0xe2,
                0xe5, 0xfa, 0x3f, 0x2, 0x54, 0x55, 0x55, 0x65, 0x0, 0xa8, 0xaa, 0xaa, 0xaa, 0xba,
                0x2, 0x50, 0xb5, 0x90, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x78, 0x82, 0xe0, 0xd0,
                0x8a, 0x41, 0x0, 0x0, 0xa2, 0x58, 0x54, 0xb7, 0x60, 0x83, 0x9a, 0x6a, 0x4, 0x96,
                0x87, 0xba, 0x51, 0xf8, 0xfb, 0x9b, 0x26, 0xfc, 0x0, 0x1c, 0x7, 0x6c, 0xdb, 0xb6,
                0x6d, 0xdb, 0xb6, 0x6d, 0xf7, 0xa8, 0x3a, 0xaf, 0xaa, 0x6a, 0x3, 0xf8, 0xc2, 0x3,
                0x40, 0x55, 0x55, 0x55, 0xd5, 0x5b, 0xf8, 0x80, 0xaa, 0x7a, 0xb, 0x0, 0x7f, 0x82,
                0xe0, 0x98, 0x0, 0x40, 0x18, 0x0, 0x82, 0xd8, 0x49, 0x40, 0x2, 0x22, 0x7e, 0xeb,
                0x80, 0xa6, 0xc, 0xa0, 0x9f, 0xa4, 0x2a, 0x38, 0xf, 0x0, 0x0, 0xe7, 0x1, 0xdc,
                0x55, 0x95, 0x17, 0x0, 0x0, 0xae, 0x0, 0x38, 0xc0, 0x67, 0xdb, 0x36, 0x80, 0x2b,
                0x0, 0xe, 0xf0, 0xd9, 0xf6, 0x13, 0x4, 0xc7, 0x4, 0x0, 0x0, 0x30, 0xc, 0x83, 0x22,
                0x69, 0x7, 0xc6, 0xea, 0xff, 0x19, 0x0, 0x0, 0x80, 0xaa, 0x0, 0x0, 0x0, 0x0, 0x0,
                0x0, 0x8e, 0xaa, 0xaa, 0xaa, 0xaa, 0xaa, 0xaa, 0xaa, 0xaa, 0xaa, 0xaa, 0xaa, 0x6a,
                0xf5, 0x63, 0x60, 0x60, 0x3, 0x0, 0xee, 0x8a, 0x88, 0x67,
            ],
        )
    }

    #[test]
    fn read_buf_window_uninitialized() {
        // copies more in `read_buf_window` than is initialized at that point
        const INPUT: &str = include_str!("test-data/read_buf_window_uninitialized.txt");

        fuzz_based_test(
            INPUT.as_bytes(),
            DeflateConfig {
                level: 0,
                method: Method::Deflated,
                window_bits: 10,
                mem_level: 6,
                strategy: Strategy::Default,
            },
            &[],
        )
    }

    #[test]
    fn gzip_no_header() {
        let config = DeflateConfig {
            level: 9,
            method: Method::Deflated,
            window_bits: 31, // gzip
            ..Default::default()
        };

        let input = b"Hello World!";
        let os = gz_header::OS_CODE;

        fuzz_based_test(
            input,
            config,
            &[
                31, 139, 8, 0, 0, 0, 0, 0, 2, os, 243, 72, 205, 201, 201, 87, 8, 207, 47, 202, 73,
                81, 4, 0, 163, 28, 41, 28, 12, 0, 0, 0,
            ],
        )
    }

    #[test]
    #[rustfmt::skip]
    fn gzip_stored_block_checksum() {
        fuzz_based_test(
            &[
                27, 27, 27, 27, 27, 27, 27, 27, 27, 27, 27, 27, 27, 27, 27, 27, 9, 0,
            ],
            DeflateConfig {
                level: 0,
                method: Method::Deflated,
                window_bits: 26,
                mem_level: 6,
                strategy: Strategy::Default,
            },
            &[
                31, 139, 8, 0, 0, 0, 0, 0, 4, gz_header::OS_CODE, 1, 18, 0, 237, 255, 27, 27, 27, 27, 27, 27, 27,
                27, 27, 27, 27, 27, 27, 27, 27, 27, 9, 0, 60, 101, 156, 55, 18, 0, 0, 0,
            ],
        )
    }

    #[test]
    fn hash_calc_difference() {
        // exposed an issue in the crc32 acle hash calc where the incorrect instruction was used.
        // a different hash function changes which match is found first in the hash map, and
        // depending on the algorithm that can give different results. Note that in this case, the
        // output of aarch64 and x86_64 do line up with the current aarch64 hashing approach.

        // historical note: previously we used the crc32 hardware instructions, but later versions
        // of zlib-ng stopped doing that (the dispatch cost was too high), and we followed suit.
        let output = &[
            24, 149, 99, 96, 102, 24, 104, 160, 7, 38, 57, 96, 92, 117, 6, 14, 6, 38, 60, 202, 65,
            14, 86, 99, 208, 3, 3, 6, 67, 6, 38, 22, 58, 56, 17, 10, 40, 119, 41, 84, 175, 26, 0,
            172, 56, 3, 232,
        ];

        fuzz_based_test(
            &[
                0, 3, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
                0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
                0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
                0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
                0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 46, 0, 0, 0, 0, 0, 8, 0,
                0, 0, 0, 0, 0, 0, 0, 39, 0, 8, 0, 2, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
                0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 3, 0, 0, 0, 38, 0, 46, 46, 46, 46, 46, 46, 0,
                49, 0, 2, 4, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
                0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
                0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
                0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
                46, 0, 0, 0, 0, 0, 8, 0, 0, 0, 0, 0, 0, 0, 0, 39, 0, 8, 0, 2, 0, 0, 0, 0, 0, 0, 0,
                0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 3, 0, 0, 0, 38, 0, 46,
                46, 46, 46, 46, 46, 0, 49, 0, 2, 4, 0, 0, 8, 0, 0, 0, 0, 0, 0, 38,
            ],
            DeflateConfig {
                level: -1,
                method: Method::Deflated,
                window_bits: 8,
                mem_level: 2,
                strategy: Strategy::Default,
            },
            output,
        )
    }

    #[test]
    fn longest_match_difference() {
        let output = &[
            24, 87, 83, 81, 97, 100, 96, 96, 228, 98, 0, 3, 123, 6, 6, 77, 21, 16, 67, 5, 36, 10,
            102, 73, 139, 67, 164, 24, 194, 64, 32, 144, 75, 55, 16, 5, 248, 65, 65, 52, 152, 116,
            99, 100, 96, 96, 16, 98, 96, 151, 241, 243, 243, 11, 12, 52, 128, 41, 2, 153, 206, 6,
            50, 21, 106, 20, 20, 56, 66, 40, 5, 48, 169, 98, 13, 166, 4, 24, 98, 25, 20, 192, 138,
            173, 37, 24, 184, 32, 64, 65, 26, 68, 50, 112, 128, 57, 26, 32, 83, 224, 134, 73, 162,
            154, 8, 7, 14, 40, 60, 78, 12, 121, 38, 12, 17, 6, 6, 176, 15, 144, 248, 0, 125, 74,
            22, 82,
        ];

        fuzz_based_test(
            &[
                36, 36, 1, 0, 0, 1, 10, 0, 0, 0, 0, 0, 0, 63, 0, 0, 41, 36, 0, 0, 0, 0, 36, 36, 1,
                0, 0, 36, 0, 0, 0, 0, 27, 23, 0, 0, 0, 0, 0, 0, 0, 86, 86, 86, 86, 86, 81, 10, 45,
                81, 81, 81, 81, 81, 81, 81, 81, 81, 81, 81, 81, 81, 81, 78, 78, 78, 78, 78, 78, 78,
                78, 91, 78, 78, 78, 78, 78, 70, 1, 0, 0, 0, 18, 0, 7, 28, 78, 78, 78, 81, 81, 48,
                81, 81, 81, 81, 81, 81, 81, 81, 10, 0, 0, 0, 6, 0, 0, 0, 36, 0, 0, 0, 0, 0, 0, 0,
                0, 0, 0, 0, 0, 0, 0, 65, 0, 0, 0, 0, 0, 0, 32, 0, 0, 0, 0, 0, 36, 59, 0, 0, 0, 0,
                0, 16, 0, 93, 0, 32, 0, 6, 0, 0, 0, 59, 24, 0, 10, 10, 10, 10, 10, 10, 10, 32, 27,
                10, 10, 10, 10, 0, 8, 10, 10, 10, 10, 10, 40, 0, 36, 0, 0, 6, 0, 0, 0, 36, 0, 0, 0,
                0, 25, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 64, 0,
                0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 9, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
                0, 0, 2, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 78, 78, 78, 78,
                78, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
            ],
            DeflateConfig {
                level: 4,
                method: Method::Deflated,
                window_bits: 8,
                mem_level: 6,
                strategy: Strategy::Default,
            },
            output,
        )
    }

    // a change introduced in [commit].
    // make sure we match the new behavior, and throw an error if the test suite runs with older
    // versions
    //
    // [commit]: https://github.com/zlib-ng/zlib-ng/commit/322753f36e833343ae030e499564691da15eef32
    #[test]
    fn deflate_medium_bypass() {
        let mut input = [0u8; 268];
        input[0] = 0x16;
        input[263] = 0x5;

        fuzz_based_test(
            &input,
            DeflateConfig::default(),
            &[
                120, 156, 19, 99, 24, 5, 12, 12, 12, 172, 32, 2, 0, 24, 45, 0, 28,
            ],
        )
    }

    // Found an arithmetic bug in `fill_window` when using small window_bits.
    #[test]
    fn fill_window_bug() {
        let input = &[
            10, 1, 16, 0, 0, 0, 0, 0, 0, 0, 0, 4, 58, 5, 0, 0, 0, 8, 0, 8, 0, 0, 0, 5, 0, 0, 0, 0,
            0, 0, 0, 5, 4, 0, 0, 0, 0, 1, 0, 0, 0, 0, 0, 0, 0, 0, 0, 8, 0, 0, 0, 0, 0, 0, 0, 8, 0,
            8, 0, 0, 0, 1, 0, 0, 0, 0, 90, 90, 77, 77, 109, 77, 77, 77, 77, 77, 77, 77, 77, 77, 77,
            77, 77, 0, 0, 0, 0, 0, 0, 4, 58, 77, 77, 77, 77, 77, 77, 77, 77, 77, 77, 77, 77, 77,
            77, 77, 77, 77, 77, 77, 77, 77, 77, 77, 77, 77, 77, 77, 77, 77, 77, 77, 77, 77, 77, 77,
            77, 77, 77, 77, 77, 77, 77, 77, 77, 77, 52, 5, 0, 0, 0, 0, 0, 0, 77, 77, 77, 77, 77,
            77, 77, 90, 113, 90, 90, 90, 90, 90, 90, 90, 90, 90, 90, 90, 90, 90, 90, 0, 0, 0, 0, 0,
            0, 8, 0, 0, 0, 0, 0, 0, 35, 0, 0, 0, 1, 24, 2, 0, 0, 56, 0, 0, 0, 9, 0, 0, 0, 0, 0, 0,
            0, 8, 0, 0, 0, 1, 0, 0, 0, 0, 56, 0, 0, 0, 93, 0, 0, 0, 0, 0, 97, 97, 97, 97, 97, 12,
            12, 12, 12, 12, 12, 12, 12, 12, 12, 0, 0, 0, 0, 0, 0, 55, 55, 55, 55, 55, 55, 55, 55,
            55, 55, 55, 55, 55, 55, 55, 55, 55, 55, 55, 55, 55, 55, 55, 55, 12, 12, 12, 12, 12, 12,
            12, 12, 12, 12, 12, 12, 12, 12, 12, 12, 12, 12, 12, 12, 12, 12, 12, 12, 12, 12, 12, 12,
            12, 12, 12, 12, 12, 12, 12, 12, 12, 44, 12, 12, 12, 12, 12, 12, 12, 12, 12, 12, 12, 12,
            12, 12, 12, 12, 12, 12, 12, 12, 12, 1, 0, 110, 110, 110, 110, 110, 1, 0, 110, 110, 110,
            110, 110, 110, 30, 110, 110, 110, 110, 110, 110, 110, 110, 110, 110, 110, 110, 110,
            110, 110, 110, 110, 0, 91, 110, 110, 1, 0, 0, 0, 0, 44, 110, 110, 0, 0, 110, 110, 110,
            110, 110, 110, 110, 110, 110, 0, 0, 0, 16, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
            91, 0, 0, 0, 0, 0, 77, 77, 77, 77, 77, 77, 77, 77, 77, 77, 77, 77, 77, 77, 77, 77, 77,
            77, 77, 77, 77, 77, 3, 0, 0, 0, 77, 77, 77, 77, 77, 77, 77, 77, 77, 77, 77, 77, 77, 77,
            77, 77, 77, 77, 43, 77, 77, 77, 77, 77, 77, 77, 77, 77, 77, 90, 113, 90, 90, 90, 90,
            90, 90, 90, 90, 90, 90, 90, 90, 90, 90, 39, 0, 0, 0, 0, 0, 8, 0, 8, 0, 12, 12, 12, 65,
            12, 1, 0, 110, 110, 110, 110, 110, 1, 0, 110, 110, 110, 110, 110, 110, 110, 110, 110,
            110, 110, 110, 110, 110, 110, 110, 110, 110, 110, 110, 110, 110, 110, 0, 91, 110, 110,
            1, 0, 0, 0, 0, 0, 0, 44, 110, 110, 110, 110, 110, 110, 110, 110, 110, 110, 110, 0, 0,
            0, 16, 10, 0, 2, 0, 74, 0, 0, 0, 56, 0, 0, 0, 9, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
            0, 0, 0, 0, 91, 0, 0, 0, 0, 0, 77, 77, 77, 77, 77, 77, 77, 77, 77, 77, 77, 77, 77, 77,
            77, 77, 77, 77, 77, 77, 77, 77, 3, 0, 0, 0, 77, 77, 77, 77, 77, 77, 77, 77, 77, 77, 77,
            77, 77, 77, 77, 77, 77, 77, 77, 77, 77, 77, 77, 77, 77, 77, 77, 77, 77, 90, 113, 90,
            90, 90, 90, 90, 90, 90, 90, 90, 90, 90, 90, 90, 90, 0, 0, 0, 0, 0, 0, 8, 0, 8, 0, 0, 5,
            0, 0, 0, 0, 0, 0, 0, 0, 5, 4, 0, 0, 0, 0, 1, 46, 46, 46, 46, 46, 46, 46, 46, 46, 46,
            46, 46, 55, 55, 55, 55, 55, 55, 91, 55, 55, 55, 55, 55, 55, 55, 55, 55, 55, 55, 55, 55,
            55, 55, 55, 55, 55, 55, 55, 55, 55, 55, 55, 55, 55, 55, 55, 55, 12, 12, 0, 0, 0, 0, 0,
            60, 0, 0, 0, 8, 0, 0, 12, 12, 12, 12, 12, 12, 12, 12, 12, 12, 44, 12, 12, 12, 12, 12,
            12, 12, 12, 12, 12, 12, 12, 12, 12, 12, 12, 12, 12, 12, 12, 12, 1, 0, 110, 110, 110,
            110, 110, 1, 0, 110, 110, 110, 110, 110, 110, 30, 110, 110, 110, 110, 110, 110, 110,
            110, 110, 110, 110, 110, 110, 110, 110, 110, 110, 0, 91, 110, 110, 1, 0, 0, 0, 0, 44,
            110, 110, 0, 0, 110, 110, 110, 110, 110, 110, 110, 110, 110, 0, 0, 0, 16, 0, 0, 0, 0,
            0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 91, 0, 0, 0, 0, 0, 77, 77, 77, 77, 77, 77, 77, 77, 77,
            77, 77, 77, 77, 77, 77, 77, 77, 77, 77, 77, 77, 77, 3, 0, 0, 0, 77, 77, 77, 77, 77, 77,
            77, 77, 77, 77, 77, 77, 77, 77, 77, 77, 77, 77, 43, 77, 77, 77, 77, 77, 77, 77, 77, 77,
            77, 90, 113, 90, 90, 90, 90, 90, 90, 90, 90, 90, 90, 90, 90, 90, 90, 39, 0, 0, 0, 0, 0,
            8, 0, 8, 0, 12, 12, 12, 65, 12, 1, 0, 110, 110, 110, 110, 110, 1, 0, 110, 110, 110,
            110, 110, 110, 110, 110, 110, 110, 110, 110, 110, 110, 110, 110, 110, 110, 110, 110,
            110, 110, 110, 0, 91, 110, 110, 1, 0, 0, 0, 0, 0, 0, 44, 110, 110, 110, 110, 110, 110,
            110, 110, 110, 110, 110, 0, 0, 0, 16, 10, 0, 2, 0, 74, 0, 0, 0, 56, 0, 0, 0, 9, 0, 0,
            0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 91, 0, 0, 0, 0, 0, 77, 77, 77, 77, 77, 77,
            77, 77, 77, 77, 77, 77, 77, 77, 77, 77, 77, 77, 77, 77, 77, 77, 3, 0, 0, 0, 77, 77, 77,
            77, 77, 77, 77, 77, 77, 77, 77, 77, 77, 77, 77, 77, 77, 77, 77, 77, 77, 77, 77, 77, 77,
            77, 77, 77, 77, 90, 113, 90, 90, 90, 90, 90, 90, 90, 90, 90, 90, 90, 90, 90, 90, 0, 0,
            0, 0, 0, 0, 8, 0, 8, 0, 0, 5, 0, 0, 0, 0, 0, 0, 0, 0, 5, 4, 0, 77, 77, 77, 3, 0, 0, 0,
            77, 77, 77, 77, 77, 77, 77, 77, 77, 77, 77, 77, 77, 77, 77, 77, 77, 77, 43, 77, 77, 77,
            77, 77, 77, 77, 77, 77, 77, 90, 113, 90, 90, 90, 90, 90, 90, 90, 90, 90, 90, 90, 90,
            90, 90, 0, 0, 0, 0, 0, 0, 8, 0, 8, 0, 12, 12, 12, 65, 12, 1, 0, 110, 110, 110, 110,
            110, 1, 0, 110, 110, 110, 110, 110, 110, 110, 110, 110, 110, 110, 110, 110, 110, 110,
            110, 110, 110, 110, 110, 110, 110, 110, 0, 91, 110, 110, 1, 0, 0, 0, 0, 0, 0, 44, 110,
            110, 110, 110, 110, 110, 110, 110, 110, 110, 110, 0, 0, 0, 16, 10, 0, 2, 0, 74, 0, 0,
            0, 56, 0, 0, 0, 9, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 74, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
            0, 74, 0, 0, 0, 0, 0, 0, 35, 0, 0, 0, 1, 24, 2, 0, 0, 56, 0, 0, 0,
        ];

        let config = DeflateConfig {
            level: 9,
            window_bits: 8,
            ..DeflateConfig::default()
        };

        fuzz_based_test(input, config, &[]);
    }
}

#[test]
fn issue_169() {
    const INPUT: &str = include_str!("test-data/issue-169.js");
    let buf = INPUT;

    crate::assert_eq_rs_ng!({
        let mut out = [0u8; 4096];
        let mut ret;

        let mut strm = MaybeUninit::zeroed();

        // first validate the config
        ret = deflateInit2_(
            strm.as_mut_ptr(),
            Z_BEST_SPEED,
            Z_DEFLATED,
            -15,
            8,
            Z_DEFAULT_STRATEGY,
            VERSION,
            STREAM_SIZE,
        );
        assert_eq!(ret, Z_OK);

        let strm = strm.assume_init_mut();

        strm.avail_in = 2048;
        strm.avail_out = 1053;
        strm.next_in = buf.as_ptr() as *mut u8;
        strm.next_out = out.as_mut_ptr();
        ret = deflate(strm, Z_NO_FLUSH);
        assert_eq!(ret, Z_OK);

        assert_eq!(strm.avail_in, 0);
        assert_eq!(strm.avail_out, 1053);
        assert_eq!(strm.total_in, 2048);
        assert_eq!(strm.total_out, 0);

        strm.avail_in = 67;
        ret = deflate(strm, Z_FINISH);
        assert_eq!(ret, Z_OK);

        // libz-sys behavior is sligtly different on CI windows
        #[cfg(not(windows))]
        {
            assert_eq!(strm.avail_in, 67);
            assert_eq!(strm.avail_out, 0);
            assert_eq!(strm.total_in, 2048);
            assert_eq!(strm.total_out, 1053);
        }

        strm.avail_out = (out.len() as core::ffi::c_ulong - strm.total_out) as uInt;
        ret = deflate(strm, Z_FINISH);

        // libz-sys behavior is sligtly different on CI windows
        #[cfg(not(windows))]
        {
            assert_eq!(strm.avail_in, 0);
            assert_eq!(strm.avail_out, 2854);
            assert_eq!(strm.total_in, 2115);
            assert_eq!(strm.total_out, 1242);
        }

        assert_eq!(ret, Z_STREAM_END);
        assert_eq!(strm.avail_in, 0);

        deflateEnd(strm);

        out
    });
}

#[test]
fn flood_pending_buffer() {
    // this test configures a very small mem_level, resulting in a small `Pending` buffer. In
    // combination with large chunks of gzip header data, this exposed a logic error in the
    // `Pending` implementation, that resulted in out-of-bounds writes.

    const NAME_BYTES: [u8; 510] = [
        0x8b, 0x8b, 0x8b, 0x8b, 0x8b, 0x8b, 0x8b, 0x8b, 0x8b, 0x8b, 0x8b, 0x8b, 0x8b, 0x8b, 0x8b,
        0x8b, 0x8b, 0x8b, 0x8b, 0x8b, 0x8b, 0x8b, 0x8b, 0x8b, 0x97, 0x97, 0x97, 0x97, 0x97, 0x97,
        0x97, 0x97, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff,
        0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff,
        0x8b, 0x8b, 0x8b, 0x8b, 0x8b, 0x8b, 0x8b, 0x8b, 0x8b, 0x8b, 0x8b, 0x8b, 0x8b, 0x8b, 0x8b,
        0x8b, 0x8b, 0x8b, 0x8b, 0x8b, 0x8b, 0x8b, 0x97, 0x97, 0x97, 0x97, 0x97, 0xff, 0xff, 0xff,
        0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff,
        0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0x8b, 0x8b, 0x8b, 0x8b, 0x8b, 0x8b, 0x8b, 0x8b, 0x8b,
        0x8b, 0x8b, 0x8b, 0x8b, 0x8b, 0x8b, 0x8b, 0x8b, 0x8b, 0x8b, 0x8b, 0x8b, 0x8b, 0x8b, 0x8b,
        0x8b, 0x97, 0x97, 0x97, 0x97, 0x97, 0x97, 0x97, 0x97, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff,
        0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff,
        0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff,
        0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff,
        0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0x97, 0x97, 0x97, 0x97, 0x97,
        0x97, 0x8b, 0x8b, 0x8b, 0x8b, 0x8b, 0x8b, 0x8b, 0x8b, 0x8b, 0x8b, 0x8b, 0x8b, 0x8b, 0x8b,
        0x8b, 0x8b, 0x8b, 0x8b, 0x8b, 0x8b, 0x8b, 0x8b, 0x8b, 0x8b, 0x8b, 0x97, 0x97, 0x97, 0x97,
        0x97, 0x97, 0x97, 0x97, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff,
        0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff,
        0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff,
        0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff,
        0xff, 0xff, 0xff, 0xff, 0xff, 0x97, 0x97, 0x97, 0x97, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff,
        0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0x99, 0xff, 0xff, 0xff,
        0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff,
        0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xbf, 0xff, 0xff, 0xff, 0xff, 0xff,
        0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0x97, 0x97, 0x97, 0x8b, 0x8b,
        0x8b, 0x8b, 0x8b, 0x97, 0x97, 0x97, 0x97, 0x97, 0x97, 0x97, 0x97, 0xff, 0xff, 0xff, 0xff,
        0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff,
        0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff,
        0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff,
        0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0x97, 0x97, 0x97,
        0x97, 0x97, 0x97, 0x8b, 0x8b, 0x8b, 0x8b, 0x8b, 0x8b, 0x8b, 0x8b, 0x8b, 0x8b, 0x8b, 0x8b,
        0x8b, 0x8b, 0x8b, 0x8b, 0x8b, 0x8b, 0x8b, 0x8b, 0x8b, 0x8b, 0x8b, 0x8b, 0x8b, 0x97, 0x97,
        0x97, 0x97, 0x97, 0x97, 0x97, 0x97, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff,
        0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff,
    ];

    let name = CString::new(NAME_BYTES).unwrap();

    let comment = CString::new("").unwrap();

    let mut extra = [
        139, 139, 139, 139, 139, 139, 139, 139, 139, 139, 139, 139, 151, 151, 151, 151, 151, 255,
        255, 255, 255, 255, 255, 255, 255, 255, 255, 255, 255, 255, 255, 255, 255, 255, 255, 255,
        255, 255, 255, 255, 255, 139, 0, 139, 139, 139, 139, 139, 139, 139, 139, 139, 139, 139,
        139, 139, 139, 139, 139, 223, 223, 223, 223, 223, 139, 139, 139, 255, 255, 255, 255, 255,
        193, 193, 193, 193, 193, 193, 193, 193, 193, 193, 193, 193, 193, 193, 193, 193, 193, 193,
        193, 193, 193, 193, 193, 193, 193, 193, 193, 193, 193, 255, 255, 255, 255, 255, 255, 255,
        255, 255, 255, 255, 255, 255, 255, 255, 255, 255, 255, 255, 255, 255, 255, 255, 255, 255,
        255, 255, 255, 255, 255, 255, 255, 255, 255, 255, 255, 255, 255, 255, 255, 255, 255, 255,
        255, 255, 255, 151, 151, 151, 151, 151, 151, 151, 39,
    ]
    .to_vec();

    assert_eq_rs_ng!({
        let config = DeflateConfig {
            level: Z_DEFAULT_COMPRESSION,
            method: Method::Deflated,
            window_bits: 31,
            mem_level: 1, // NOTE: this is extremely small
            strategy: Strategy::HuffmanOnly,
        };

        let mut stream = MaybeUninit::zeroed();

        let err = unsafe {
            deflateInit2_(
                stream.as_mut_ptr(),
                config.level,
                config.method as i32,
                config.window_bits,
                config.mem_level,
                config.strategy as i32,
                libz_rs_sys::zlibVersion(),
                core::mem::size_of::<z_stream>() as c_int,
            )
        };
        assert_eq!(ReturnCode::from(err), ReturnCode::Ok);

        let stream = unsafe { stream.assume_init_mut() };

        let mut header = gz_header {
            text: 0,
            time: 0,
            xflags: 0,
            os: -1953789045,
            extra: extra.as_mut_ptr(),
            extra_len: extra.len().try_into().unwrap(),
            extra_max: 0,                         // doesn't matter for writing.
            name: name.as_ptr() as *mut u8, // hack: UB if written to, but we shouldn't write during deflate.
            name_max: 0,                    // doesn't matter for writing.
            comment: comment.as_ptr() as *mut u8, // hack: UB if written to, but we shouldn't write during deflate.
            comm_max: 0,                          // doesn't matter for wr+iting.
            hcrc: 222,
            done: 0, // doesn't matter for writing.
        };

        let err = unsafe { deflateSetHeader(stream, &mut header as gz_headerp) };
        assert_eq!(ReturnCode::from(err), ReturnCode::Ok);

        let mut source: [u8; 0] = [];

        let bound = unsafe { deflateBound(stream, source.len() as _) };
        let mut dest = vec![0; bound as usize];

        stream.next_in = source.as_mut_ptr().cast();
        stream.avail_in = source.len() as _;
        stream.next_out = dest.as_mut_ptr().cast();
        stream.avail_out = dest.len() as _;

        let err = unsafe { deflate(stream, DeflateFlush::NoFlush as _) };
        assert_eq!(ReturnCode::from(err), ReturnCode::Ok);

        let err = unsafe { deflateEnd(stream) };
        assert_eq!(ReturnCode::from(err), ReturnCode::DataError);
    });
}

#[test]
fn copy_uninitialized_window_section() {
    // caused a panic because an attempt was made to copy uninitialized bytes within the window.
    // see also https://github.com/trifectatechfoundation/zlib-rs/issues/218
    const INPUT: [u8; 2067] = [
        0, 0, 16, 0, 0, 0, 0, 0, 0, 0, 0, 0, 45, 0, 1, 1, 0, 0, 0, 9, 0, 0, 0, 39, 39, 39, 39, 39,
        45, 45, 54, 0, 54, 38, 39, 39, 0, 0, 0, 0, 0, 78, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
        0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
        64, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
        0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 98, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
        0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
        0, 0, 0, 1, 0, 0, 0, 0, 0, 0, 5, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 97, 97, 39,
        97, 97, 97, 15, 0, 0, 0, 0, 0, 5, 0, 0, 113, 0, 0, 0, 0, 25, 26, 26, 0, 0, 0, 0, 5, 0, 0,
        40, 0, 0, 0, 3, 0, 0, 0, 32, 59, 0, 0, 0, 0, 0, 0, 31, 0, 0, 0, 2, 0, 0, 39, 39, 39, 39,
        39, 39, 39, 61, 64, 61, 61, 61, 61, 61, 61, 61, 61, 61, 61, 61, 61, 61, 61, 39, 39, 39, 97,
        113, 24, 113, 113, 113, 113, 113, 121, 113, 97, 97, 97, 97, 39, 97, 97, 97, 113, 113, 113,
        113, 113, 113, 113, 113, 121, 113, 44, 44, 44, 0, 0, 0, 10, 0, 0, 1, 4, 0, 0, 0, 0, 0, 0,
        0, 0, 0, 0, 25, 26, 65, 0, 0, 0, 0, 5, 0, 0, 40, 0, 0, 0, 3, 0, 0, 0, 32, 0, 0, 0, 0, 0, 0,
        0, 0, 0, 0, 0, 0, 64, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
        0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
        0, 0, 35, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 40, 0, 0, 0, 0, 0,
        0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
        0, 0, 0, 0, 0, 39, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 58, 0, 0, 0, 0, 0,
        0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 108, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
        0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 121, 31, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
        0, 1, 0, 0, 39, 121, 31, 2, 0, 0, 0, 0, 0, 3, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
        0, 0, 0, 0, 0, 121, 0, 0, 0, 0, 123, 121, 0, 121, 121, 121, 0, 0, 0, 0, 0, 0, 110, 1, 8, 0,
        0, 1, 0, 0, 0, 0, 0, 0, 4, 0, 0, 0, 0, 0, 2, 16, 122, 0, 0, 0, 0, 8, 8, 0, 31, 0, 2, 16, 9,
        0, 0, 0, 0, 0, 8, 0, 31, 0, 0, 0, 3, 0, 0, 0, 0, 0, 0, 0, 0, 0, 43, 0, 0, 0, 0, 0, 0, 0,
        58, 0, 0, 0, 0, 31, 39, 97, 97, 97, 97, 39, 97, 97, 97, 15, 0, 0, 0, 0, 0, 5, 0, 0, 113, 0,
        1, 39, 26, 26, 25, 48, 0, 0, 0, 0, 5, 0, 0, 40, 0, 0, 0, 3, 0, 0, 0, 32, 59, 0, 0, 0, 0, 0,
        91, 31, 0, 0, 0, 2, 0, 0, 39, 39, 39, 39, 39, 39, 39, 61, 64, 61, 61, 61, 61, 61, 61, 61,
        61, 61, 61, 61, 61, 41, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 97, 39, 97, 97, 97, 15, 0,
        0, 0, 0, 0, 5, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 37, 0, 0,
        0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
        0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
        0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
        0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 121, 31, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 121,
        31, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
        0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
        0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
        0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
        0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
        0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
        0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 121, 31, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
        0, 0, 0, 0, 121, 31, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
        0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
        0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
        0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
        0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
        0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 121, 31, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
        121, 31, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
        0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
        0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
        0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
        0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
        0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 61, 61, 61, 61, 61, 61, 61, 61, 61, 61, 61,
        61, 39, 39, 39, 97, 113, 24, 113, 113, 113, 113, 113, 121, 113, 97, 97, 97, 97, 39, 97, 97,
        97, 113, 113, 113, 113, 113, 113, 113, 113, 121, 113, 44, 44, 44, 0, 0, 0, 10, 0, 0, 1, 4,
        0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 25, 26, 65, 0, 0, 0, 0, 5, 0, 0, 40, 0, 0, 0, 3, 0, 0, 0, 32,
        0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 64, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
        0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
        0, 0, 0, 0, 0, 0, 0, 0, 35, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
        40, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
        0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 39, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
        58, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 108, 0, 0, 0, 0, 0,
        0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 121, 31, 0, 0, 0, 0, 0, 0, 0,
        0, 0, 0, 0, 0, 0, 0, 0, 1, 0, 0, 39, 121, 31, 2, 0, 0, 0, 0, 39, 49, 39, 49, 39, 39, 39, 0,
        0, 0, 0, 0, 48, 1, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
        0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 32, 0, 0, 0, 0, 0, 0, 0, 0, 0,
        32, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
        0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
        0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 1, 0, 0, 0, 0, 0, 0, 1, 0, 0,
        0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 40, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
        7, 0, 46, 6, 0, 0, 0, 0, 0, 0, 31, 0, 0, 0, 0, 0, 64, 0, 0, 0, 4, 0, 0, 9, 0, 0, 0, 0, 3,
        0, 2, 61, 0, 0, 0, 0, 0, 1, 0, 0, 52, 56, 53, 53, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 5, 0, 0,
        40, 0, 10, 4, 0, 0, 0, 0, 0, 0, 46, 121, 121, 121, 121, 121, 121, 121, 121, 0, 40, 0, 0, 0,
        0, 16, 0, 0, 0, 0,
    ];

    let config = DeflateConfig {
        level: 0,
        method: Method::Deflated,
        window_bits: 25,
        mem_level: 3,
        strategy: Strategy::Default,
    };

    assert_eq_rs_ng!({
        let mut header = gz_header {
            text: 825307441,
            time: 14641,
            xflags: 0,
            os: 0,
            extra: core::ptr::null_mut(),
            extra_len: 0,
            extra_max: 0,
            name: core::ptr::null_mut(),
            name_max: 0,
            comment: core::ptr::null_mut(),
            comm_max: 0,
            hcrc: 0,
            done: 0,
        };

        let mut stream = MaybeUninit::zeroed();

        let err = unsafe {
            deflateInit2_(
                stream.as_mut_ptr(),
                config.level,
                config.method as i32,
                config.window_bits,
                config.mem_level,
                config.strategy as i32,
                zlibVersion(),
                core::mem::size_of::<z_stream>() as c_int,
            )
        };
        assert_eq!(ReturnCode::from(err), ReturnCode::Ok);

        let stream = unsafe { stream.assume_init_mut() };

        let err = unsafe { deflateSetHeader(stream, &mut header as gz_headerp) };
        assert_eq!(ReturnCode::from(err), ReturnCode::Ok);

        let mut source = INPUT;
        let buf_size = unsafe { deflateBound(stream, source.len() as _) };

        let mut dest = vec![0; buf_size as usize];
        let chunk = 47u32;
        let flush = DeflateFlush::PartialFlush;

        stream.next_in = source.as_mut_ptr().cast();
        stream.next_out = dest.as_mut_ptr().cast();

        // Break input into chunks.
        let mut left: u32 = source.len().try_into().unwrap();
        stream.avail_out = dest.len().try_into().unwrap();
        while left > 0 {
            let avail = Ord::min(chunk, left);
            stream.avail_in = avail;
            let err = unsafe { deflate(stream, flush as i32) };
            match ReturnCode::from(err) {
                ReturnCode::Ok => {
                    left -= avail;
                }
                ReturnCode::BufError => {
                    // Ran out of space, reallocate the buffer. Worst case double the buffer size.
                    let add_space = Ord::min(chunk, buf_size as u32);
                    dest.resize(dest.len() + add_space as usize, 0);

                    // If extend() reallocates, it may have moved in memory.
                    stream.next_out = dest.as_mut_ptr();
                    stream.avail_out += add_space;

                    left -= avail - stream.avail_in;
                }
                err => panic!("fatal {err:?}"),
            }
        }

        assert_eq!(left, 0);

        // Finish the stream.
        let err = unsafe { deflate(stream, DeflateFlush::Finish as _) };
        match ReturnCode::from(err) {
            ReturnCode::Ok | ReturnCode::BufError => {
                // We might have run out of input, but still need more space to write the header.
                loop {
                    // Worst case double the buffer size.
                    let add_space = Ord::min(chunk, buf_size as u32);
                    dest.resize(dest.len() + add_space as usize, 0);

                    // If extend() reallocates, it may have moved in memory.
                    stream.next_out = dest.as_mut_ptr();
                    stream.avail_out += add_space;

                    let err = unsafe { deflate(stream, DeflateFlush::Finish as _) };
                    match ReturnCode::from(err) {
                        ReturnCode::Ok => continue,
                        ReturnCode::BufError => continue,
                        ReturnCode::StreamEnd => break,
                        _ => unreachable!(),
                    }
                }
            }
            ReturnCode::StreamEnd => { /* do nothing, we're done */ }
            err => panic!("fatal {err:?}"),
        }

        dest.truncate(stream.total_out as usize);

        let err = unsafe { deflateEnd(stream) };
        assert_eq!(ReturnCode::from(err), ReturnCode::Ok);

        dest
    });
}

#[test]
fn crc32_hash_calc_uninitialized_memory() {
    // by default the `Crc32HashCalc::insert_string` function tries to read some uninitialized
    // bytes in this case. That panicked before, and we now handle it properly.
    //
    // see https://github.com/trifectatechfoundation/zlib-rs/issues/219

    let mut source = [
        96, 48, 113, 0, 25, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 71, 0, 0, 0, 0, 0, 0, 7,
        0, 0, 0, 64, 0, 0, 0, 38, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 86, 86, 86, 86, 86, 86, 86, 86,
        86, 86, 86, 86, 86, 86, 86, 86, 86, 86, 86, 86, 86, 86, 86, 86, 86, 86, 86, 86, 86, 86, 86,
        86, 86, 86, 86, 86, 86, 86, 86, 86, 86, 86, 86, 86, 86, 86, 86, 86, 86, 86, 86, 86, 86, 86,
        86, 86, 86, 86, 86, 86, 86, 86, 86, 86, 86, 86, 86, 86, 86, 86, 86, 86, 86, 86, 86, 86, 86,
        86, 86, 86, 86, 86, 86, 86, 86, 86, 86, 86, 86, 86, 86, 86, 86, 86, 86, 86, 86, 86, 86, 86,
        86, 86, 0, 0, 0, 0, 121, 31, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 121, 31, 0, 0, 0,
        0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
        0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 8, 0, 0, 0, 0, 0, 1, 0, 0, 0, 121, 31, 0, 0, 0, 0,
        0, 0, 0, 0, 0, 0, 0, 0, 64, 0, 0, 121, 31, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
        0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 121, 31, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
        0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
    ];

    let config = DeflateConfig {
        level: 0,
        method: Method::Deflated,
        window_bits: 31,
        mem_level: 3,
        strategy: Strategy::Default,
    };

    assert_eq_rs_ng!({
        let mut stream = MaybeUninit::zeroed();

        let err = unsafe {
            deflateInit2_(
                stream.as_mut_ptr(),
                config.level,
                config.method as i32,
                config.window_bits,
                config.mem_level,
                config.strategy as i32,
                zlibVersion(),
                core::mem::size_of::<z_stream>() as c_int,
            )
        };
        assert_eq!(ReturnCode::from(err), ReturnCode::Ok);

        let stream = unsafe { stream.assume_init_mut() };

        let buf_size = unsafe { deflateBound(stream, source.len() as _) };

        let mut dest = vec![0; buf_size as usize];
        let chunk = 2u32;
        let flush = DeflateFlush::NoFlush;

        stream.next_in = source.as_mut_ptr().cast();
        stream.avail_in = chunk; // First chunk.
        stream.next_out = dest.as_mut_ptr().cast();
        stream.avail_out = dest.len().try_into().unwrap();

        // Deflate first chunk.
        let err = unsafe { deflate(stream, flush as i32) };
        assert_eq!(ReturnCode::from(err), ReturnCode::Ok);

        // Change the parameters.
        let new_level = 4;
        let err = unsafe { deflateParams(stream, new_level, config.strategy as _) };
        match ReturnCode::from(err) {
            ReturnCode::Ok => {}
            ReturnCode::BufError => {
                // Flushing the current pending data may run us out of buffer space.
                // Worst case double the buffer size.
                let add_space = Ord::min(chunk, buf_size as u32);
                dest.resize(dest.len() + add_space as usize, 0);

                // If extend() reallocates, it may have moved in memory.
                stream.next_out = dest.as_mut_ptr();
                stream.avail_out += add_space;

                let err = unsafe { deflateParams(stream, new_level, config.strategy as _) };
                assert_eq!(ReturnCode::from(err), ReturnCode::Ok);
            }
            err => panic!("fatal {err:?}"),
        }

        // Deflate the rest in chunks.
        let mut left: u32 = source.len() as u32 - chunk;
        while left > 0 {
            // Write the chunk.
            let avail = Ord::min(chunk, left);
            stream.avail_in = avail;
            let err = unsafe { deflate(stream, flush as i32) };
            match ReturnCode::from(err) {
                ReturnCode::Ok => {
                    left -= avail;
                }
                ReturnCode::BufError => {
                    // Worst case double the buffer size.
                    let add_space = Ord::min(chunk, buf_size as u32);
                    dest.resize(dest.len() + add_space as usize, 0);

                    // If extend() reallocates, it may have moved in memory.
                    stream.next_out = dest.as_mut_ptr();
                    stream.avail_out += add_space;

                    left -= avail - stream.avail_in;
                }
                err => panic!("fatal {err:?}"),
            }
        }

        assert_eq!(left, 0);

        deflateEnd(stream);

        dest
    });
}

#[test]
fn test_deflate_get_dict() {
    assert_eq_rs_ng!({
        let mut compr = [0u8; 1024];

        let mut strm = MaybeUninit::zeroed();

        let ret = unsafe {
            deflateInit_(
                strm.as_mut_ptr(),
                Z_BEST_COMPRESSION,
                zlibVersion(),
                core::mem::size_of::<z_stream>() as _,
            )
        };

        let c_stream = unsafe { strm.assume_init_mut() };

        assert_eq!(ReturnCode::from(ret), ReturnCode::Ok);

        c_stream.avail_out = compr.len() as _;
        c_stream.next_out = compr.as_mut_ptr();

        let mut hello = *b"hello, hello!\0";

        c_stream.avail_in = hello.len() as _;
        c_stream.next_in = hello.as_mut_ptr();

        let ret = unsafe { deflate(c_stream, Z_FINISH) };
        assert_eq!(ReturnCode::from(ret), ReturnCode::StreamEnd);

        let mut dict_new = vec![0; 256];
        let mut dict_len = dict_new.len() as c_uint;

        let ret = unsafe { deflateGetDictionary(c_stream, dict_new.as_mut_ptr(), &mut dict_len) };
        assert_eq!(ReturnCode::from(ret), ReturnCode::Ok);

        let dictionary = unsafe { CStr::from_ptr(dict_new.as_ptr().cast()) }.to_owned();

        let ret = unsafe { deflateEnd(c_stream) };
        assert_eq!(ReturnCode::from(ret), ReturnCode::Ok);

        dictionary
    });
}

#[derive(Debug, Clone)]
struct GzHeaderData {
    text: i32,
    time: core::ffi::c_ulong,
    os: i32,
    extra: Vec<u8>,
    name: CString,
    comment: CString,
    hcrc: i32,
}

impl GzHeaderData {
    fn as_gz_header(&mut self) -> libz_rs_sys::gz_header {
        libz_rs_sys::gz_header {
            text: self.text,
            time: self.time,
            xflags: 0,
            os: self.os,
            extra: self.extra.as_mut_ptr(),
            extra_len: self.extra.len().try_into().unwrap(),
            extra_max: 0,                              // doesn't matter for writing.
            name: self.name.as_ptr() as *mut u8, // hack: UB if written to, but we shouldn't write during deflate.
            name_max: 0,                         // doesn't matter for writing.
            comment: self.comment.as_ptr() as *mut u8, // hack: UB if written to, but we shouldn't write during deflate.
            comm_max: 0,                               // doesn't matter for writing.
            hcrc: self.hcrc,
            done: 0, // doesn't matter for writing.
        }
    }
}

#[derive(Debug)]
struct Input {
    source: String,
    config: DeflateConfig,
    flush: DeflateFlush,
    header: GzHeaderData,
}

#[test]
fn test_gzip_deflate_config() {
    let input = 	Input {
	    source: "\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0~\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0_\0\0\0\0%\0\0\0\0\0\0\0\0\0\u{13}\0\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}i\\\\\\\\\\\\\\\\\\\\\\\\\\b\\\\\\\\\\\\\\\\\\\\\\\\\0\0\0\0\0\0\\\\\0\0\0\0\0\0\0\0\0\0\0\0\0\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}nnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnn\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{1a}\u{1b}\u{1b}&\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\0\u{3}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\\\\\\\0\0\0\0\0\0\0_\0\0\0\0%\0\0\0\0\0\0\0\0\0\u{13}\0\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}i\\\\\\\\\\\\\\\\\\\\\\\\\\b\\\\\\\\\\\\\\\\\\\\\\\\\0\0\0\0\0\0\\\\\0\0\0\0\0\0\0\0\0\0\0\0\0\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}nnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnn\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{1a}\u{1b}\u{1b}&\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\0\u{3}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\\\\\\\\\\\\L\\\\L\\\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\0\u{3}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\\\\\\\\\\\\L\\\\L\\*".to_owned(),
	    config: DeflateConfig {
	        level: -1,
	        method: Method::Deflated,
	        window_bits: 31,
	        mem_level: 1,
	        strategy: Strategy::Fixed,
	    },
	    flush: DeflateFlush::Block,
	    header: GzHeaderData {
	        text: -120653576,
	        time: 17940362863843014904u64 as _, // may truncate, that's fine.
	        os: -1,
	        extra: vec![
	            0,
	        ],
	        name: CString::default(),
	        comment: CString::new(b"\xff\xff\xff\xff\xff\xff\xff\xff\xff\xff").unwrap(),
	        hcrc: 1548508252,
	    },
	};

    assert_eq_rs_ng!({
        let Input {
            ref source,
            config,
            flush,
            ref header,
        } = input;

        let mut header = header.clone();

        // Initialize stream.
        let mut stream = core::mem::MaybeUninit::zeroed();
        let err = unsafe {
            deflateInit2_(
                stream.as_mut_ptr(),
                config.level,
                config.method as i32,
                config.window_bits,
                config.mem_level,
                config.strategy as i32,
                zlibVersion(),
                core::mem::size_of::<z_stream>() as c_int,
            )
        };

        assert_eq!(err, ReturnCode::Ok as i32);

        let streamp = unsafe { stream.assume_init_mut() };

        // Create header.
        let mut header = unsafe {
            #[allow(clippy::useless_transmute)]
            core::mem::transmute::<libz_rs_sys::gz_header, gz_header>(header.as_gz_header())
        };
        let err = unsafe { deflateSetHeader(streamp, &mut header as gz_headerp) };
        if err != ReturnCode::Ok as i32 {
            // Deallocate, so that we don't trigger ASAN leak detector.
            let err = unsafe { deflateEnd(streamp) };
            assert_eq!(err, ReturnCode::Ok as i32);
            return;
        }

        let bound = unsafe { deflateBound(streamp, source.len() as _) };
        let buf_size = match flush {
            DeflateFlush::NoFlush | DeflateFlush::Finish => bound,
            // Other flush options might require more than `bound` bytes, so add a safety margin. We
            // _could_ catch Z_BUF_ERROR to allocate more memory, but that's not interesting right now.
            // (In fact, it's more interesting if NoFlush/Finish triggers UB write if we're
            // miscalculating)
            DeflateFlush::PartialFlush
            | DeflateFlush::SyncFlush
            | DeflateFlush::FullFlush
            | DeflateFlush::Block => bound * 2,
        };

        // We deliberately use uninitialized memory as the input buffer here, to simulate how these
        // functions will likely be used from C, and to catch us ever reading uninitialized memory.
        let mut dest: Vec<u8> = Vec::with_capacity(buf_size as usize);

        let max = c_uint::MAX as usize;

        let mut left = dest.capacity();
        let mut source_len = source.len();

        streamp.next_in = source.as_ptr().cast_mut().cast();
        streamp.next_out = dest.as_mut_ptr().cast();

        loop {
            if streamp.avail_out == 0 {
                streamp.avail_out = Ord::min(left, max) as _;
                left -= streamp.avail_out as usize;
            }

            if streamp.avail_in == 0 {
                streamp.avail_in = Ord::min(source_len, max) as _;
                source_len -= streamp.avail_in as usize;
            }

            let flush = if source_len > 0 {
                flush
            } else {
                DeflateFlush::Finish
            };

            let err = unsafe { deflate(streamp, flush as i32) };
            if ReturnCode::from(err) != ReturnCode::Ok {
                break;
            }
        }

        unsafe { dest.set_len(streamp.total_out as usize) }

        let err = unsafe { deflateEnd(streamp) };
        assert_eq!(ReturnCode::from(err), ReturnCode::Ok);

        Some(dest)
    });
}

#[test]
fn test_issue_455() {
    // Compressing this with default settings results in a 33-byte deflate
    // stream but we only supply a 32-byte buffer. This should fail.
    let data = &[
        0, 0, 0, 0, 252, 0, 0, 62, 255, 255, 255, 42, 255, 255, 247, 255, 247, 255, 255, 255, 156,
        70, 255, 255,
    ];

    assert_eq!(
        assert_eq_rs_ng!({
            let mut output = [0u8; 32];
            let mut length = 32;
            compress(
                output.as_mut_ptr(),
                &mut length,
                data.as_ptr(),
                data.len() as _,
            )
        }),
        ReturnCode::BufError as _
    );
}

#[test]
fn total_out_wraps() {
    let input = b"hello, hello! hello, hello! hello, hello!";

    assert_eq_rs_ng!({
        let mut strm = MaybeUninit::zeroed();
        let err = deflateInit2_(
            strm.as_mut_ptr(),
            libz_rs_sys::Z_DEFAULT_COMPRESSION,
            Z_DEFLATED,
            15,
            8,
            Strategy::Default as i32,
            VERSION,
            STREAM_SIZE,
        );
        assert_eq!(ReturnCode::from(err), ReturnCode::Ok);

        let strm = strm.assume_init_mut();
        let start = c_ulong::MAX - 10;
        strm.total_out = start;

        let mut output = [0u8; 128];
        strm.next_in = input.as_ptr() as *mut u8;
        strm.avail_in = input.len() as _;
        strm.next_out = output.as_mut_ptr();
        strm.avail_out = output.len() as _;

        let err = deflate(strm, DeflateFlush::Finish as i32);
        assert_eq!(ReturnCode::from(err), ReturnCode::StreamEnd);

        let written = output.len() - strm.avail_out as usize;
        assert_eq!(strm.total_out, start.wrapping_add(written as c_ulong));

        let err = deflateEnd(strm);
        assert_eq!(ReturnCode::from(err), ReturnCode::Ok);
    });
}

#[test]
fn stored_total_in_wraps() {
    let input = b"hello, hello! hello, hello!";

    assert_eq_rs_ng!({
        let mut strm = MaybeUninit::zeroed();
        let err = deflateInit2_(
            strm.as_mut_ptr(),
            0,
            Z_DEFLATED,
            15,
            8,
            Strategy::Default as i32,
            VERSION,
            STREAM_SIZE,
        );
        assert_eq!(ReturnCode::from(err), ReturnCode::Ok);

        let strm = strm.assume_init_mut();
        let start = c_ulong::MAX - 3;
        strm.total_in = start;

        let mut output = [0u8; 128];
        strm.next_in = input.as_ptr() as *mut u8;
        strm.avail_in = input.len() as _;
        strm.next_out = output.as_mut_ptr();
        strm.avail_out = output.len() as _;

        let err = deflate(strm, DeflateFlush::Finish as i32);
        assert_eq!(ReturnCode::from(err), ReturnCode::StreamEnd);
        assert_eq!(strm.total_in, start.wrapping_add(input.len() as c_ulong));

        let err = deflateEnd(strm);
        assert_eq!(ReturnCode::from(err), ReturnCode::Ok);
    });
}

/// See https://github.com/trifectatechfoundation/zlib-rs/issues/459.
mod deflate_reset_deterministic {
    use core::mem::MaybeUninit;
    use libz_rs_sys::{
        deflate, deflateEnd, deflateInit2_, deflateReset, z_stream, Bytef, Z_DEFAULT_STRATEGY,
        Z_DEFLATED, Z_FINISH, Z_OK, Z_STREAM_END,
    };

    const DATA_A: &[u8] = b"\0AAAA\0AAAAAAAA";
    const DATA_B: &[u8] = &[1u8; DATA_A.len() + 1];

    pub unsafe fn compress_data(src: &[u8], zs: &mut z_stream) -> Vec<u8> {
        const BUFFER_SIZE: usize = 1024;
        let mut buffer = [0u8; BUFFER_SIZE];

        zs.next_in = src.as_ptr() as *mut Bytef;
        zs.avail_in = src.len() as _;
        zs.next_out = buffer.as_mut_ptr() as *mut Bytef;
        zs.avail_out = BUFFER_SIZE as _;

        let err = deflate(zs, Z_FINISH);

        assert_eq!(err, Z_STREAM_END, "deflate() failed: {}", err);

        buffer[..zs.total_out as usize].to_vec()
    }

    #[test]
    fn reset_deterministic() {
        unsafe {
            let compression_level: i32 = 6;
            let window_bits: i32 = 15;

            // ---- Compress a with newly created z_stream. ----
            let mut a_stream = MaybeUninit::<z_stream>::zeroed().assume_init();

            let err = deflateInit2_(
                &mut a_stream,
                compression_level,
                Z_DEFLATED,
                window_bits,
                8,
                Z_DEFAULT_STRATEGY,
                libz_rs_sys::zlibVersion(),
                core::mem::size_of::<z_stream>() as i32,
            );
            assert_eq!(err, Z_OK);

            let a_compressed = compress_data(DATA_A, &mut a_stream);

            let err = deflateEnd(&mut a_stream);
            assert_eq!(err, Z_OK);

            // ---- Compress b with newly created z_stream. ----
            let mut b_stream = MaybeUninit::<z_stream>::zeroed().assume_init();

            let err = deflateInit2_(
                &mut b_stream,
                compression_level,
                Z_DEFLATED,
                window_bits,
                8,
                Z_DEFAULT_STRATEGY,
                libz_rs_sys::zlibVersion(),
                core::mem::size_of::<z_stream>() as i32,
            );
            assert_eq!(err, Z_OK);

            let _b_compressed = compress_data(DATA_B, &mut b_stream);

            // ---- Reset the stream. ----
            let err = deflateReset(&mut b_stream);
            assert_eq!(err, Z_OK);

            let a_compressed2 = compress_data(DATA_A, &mut b_stream);

            let err = deflateEnd(&mut b_stream);
            assert_eq!(err, Z_OK);

            assert_eq!(a_compressed, a_compressed2);
        }
    }
}

/// See https://github.com/trifectatechfoundation/zlib-rs/issues/599.
fn reset_after_partial_gzip_header(keep: bool) {
    assert_eq_rs_ng!({
        let mut stream = MaybeUninit::zeroed();
        let mut extra = [0x5au8; 600];
        let mut input = *b"ABCABC";
        let mut partial = [0u8; 511];
        let mut compressed = [0u8; 2048];
        let mut pending = 0;
        let mut bits = 0;

        assert_eq!(
            deflateInit2_(
                stream.as_mut_ptr(),
                6,
                Z_DEFLATED,
                31,
                1,
                Z_DEFAULT_STRATEGY,
                zlibVersion(),
                core::mem::size_of::<z_stream>() as i32,
            ),
            Z_OK
        );

        let stream = stream.assume_init_mut();

        let mut header = MaybeUninit::<gz_header>::zeroed().assume_init();
        header.extra = extra.as_mut_ptr();
        header.extra_len = extra.len() as u32;
        assert_eq!(deflateSetHeader(stream, &mut header), Z_OK);

        stream.next_in = input.as_mut_ptr();
        stream.avail_in = 0;
        stream.next_out = partial.as_mut_ptr();
        stream.avail_out = partial.len() as u32;
        assert_eq!(deflate(stream, Z_NO_FLUSH), Z_OK);
        assert_eq!((stream.total_in, stream.total_out), (0, 511));
        assert_eq!(deflatePending(stream, &mut pending, &mut bits), Z_OK);
        assert_eq!((pending, bits), (1, 0));

        let result = if keep {
            deflateResetKeep(stream)
        } else {
            deflateReset(stream)
        };
        assert_eq!(result, Z_OK);
        assert_eq!((stream.total_in, stream.total_out), (0, 0));
        assert_eq!(deflatePending(stream, &mut pending, &mut bits), Z_OK);
        assert_eq!((pending, bits), (0, 0));
        // Isolate pending capacity from retention of the custom gzip header.
        assert_eq!(deflateSetHeader(stream, core::ptr::null_mut()), Z_OK);

        stream.next_in = input.as_mut_ptr();
        stream.avail_in = input.len() as u32;
        stream.next_out = compressed.as_mut_ptr();
        stream.avail_out = compressed.len() as u32;
        let result = deflate(stream, Z_FINISH);
        let compressed_len = stream.total_out as usize;
        assert_eq!(deflateEnd(stream), Z_OK);
        assert_eq!(result, Z_STREAM_END);
        assert_eq!(stream.avail_in, 0);
        assert_eq!(stream.total_in, input.len() as _);

        let mut decoder = MaybeUninit::<z_stream>::zeroed();
        let mut decoded = [0u8; 32];
        assert_eq!(
            inflateInit2_(
                decoder.as_mut_ptr(),
                31,
                zlibVersion(),
                core::mem::size_of::<z_stream>() as i32,
            ),
            Z_OK
        );

        let decoder = decoder.assume_init_mut();
        decoder.next_in = compressed.as_mut_ptr();
        decoder.avail_in = compressed_len as u32;
        decoder.next_out = decoded.as_mut_ptr();
        decoder.avail_out = decoded.len() as u32;
        let result = inflate(decoder, Z_FINISH);
        assert_eq!(inflateEnd(decoder), Z_OK);
        assert_eq!(result, Z_STREAM_END);
        assert_eq!(decoder.avail_in, 0);
        assert_eq!(&decoded[..decoder.total_out as usize], &input);
    })
}

#[test]
fn reset_reclaims_pending_capacity_after_partial_gzip_header() {
    reset_after_partial_gzip_header(false);
}

#[test]
fn reset_keep_reclaims_pending_capacity_after_partial_gzip_header() {
    reset_after_partial_gzip_header(true);
}

mod deflate_prime {
    use super::*;

    fn compress_with_primes(primes: &[(i32, i32)]) -> Vec<u8> {
        // FIXME: use assert_eq_rs_ng when upgrading zlib-ng from 2.3.3.
        unsafe {
            use libz_rs_sys::*;

            let mut stream = MaybeUninit::<z_stream>::zeroed();
            let mut input = *b"ABCABC";
            let mut output = [0u8; 128];

            assert_eq!(
                deflateInit2_(
                    stream.as_mut_ptr(),
                    6,
                    Z_DEFLATED,
                    -15,
                    8,
                    Z_DEFAULT_STRATEGY,
                    zlibVersion(),
                    core::mem::size_of::<z_stream>() as i32,
                ),
                Z_OK
            );

            let stream = stream.assume_init_mut();

            for &(bits, value) in primes {
                assert_eq!(deflatePrime(stream, bits, value), Z_OK);
            }
            stream.next_in = input.as_mut_ptr();
            stream.avail_in = input.len() as u32;
            stream.next_out = output.as_mut_ptr();
            stream.avail_out = output.len() as u32;
            let result = deflate(stream, Z_FINISH);
            assert_eq!(deflateEnd(stream), Z_OK);
            assert_eq!(result, Z_STREAM_END);
            assert_eq!(stream.avail_in, 0);

            output[..stream.total_out as usize].to_vec()
        }
    }

    #[test]
    fn zero_width_prime_preserves_compressed_output() {
        let mut expected = compress_with_primes(&[]);

        assert_eq_rs_ng!({
            let mut stream = MaybeUninit::<z_stream>::zeroed();
            let mut decoded = [0u8; 32];

            assert_eq!(
                inflateInit2_(
                    stream.as_mut_ptr(),
                    -15,
                    zlibVersion(),
                    core::mem::size_of::<z_stream>() as i32,
                ),
                Z_OK
            );

            let stream = stream.assume_init_mut();
            stream.next_in = expected.as_mut_ptr();
            stream.avail_in = expected.len() as u32;
            stream.next_out = decoded.as_mut_ptr();
            stream.avail_out = decoded.len() as u32;
            let result = inflate(stream, Z_FINISH);
            assert_eq!(inflateEnd(stream), Z_OK);
            assert_eq!(result, Z_STREAM_END);
            assert_eq!(&decoded[..stream.total_out as usize], b"ABCABC");

            for value in [-1, i32::MIN, i32::MAX, 0, 1] {
                assert_eq!(
                    compress_with_primes(&[(0, value)]),
                    expected,
                    "zero-width value: {value}"
                );
            }
        })
    }

    #[test]
    fn prime_ignores_bits_above_requested_width() {
        for prefix in [None, Some((3, 5)), Some((8, 0xa5))] {
            for bits in [1, 7, 8, 15, 16] {
                for value in [-1, i32::MIN, i32::MAX, 0x1234_5678] {
                    let mut actual = Vec::new();
                    if let Some(prefix) = prefix {
                        actual.push(prefix);
                    }
                    let mut expected = actual.clone();
                    actual.push((bits, value));
                    expected.push((bits, value & ((1 << bits) - 1)));
                    assert_eq!(
                        compress_with_primes(&actual),
                        compress_with_primes(&expected),
                        "prefix: {prefix:?}, bits: {bits}, value: {value}"
                    );
                }
            }
        }
    }
}

#[test]
fn deflate_initializes_symbol_storage() {
    use libz_rs_sys::*;
    let mut stream = z_stream::default();
    unsafe {
        assert_eq!(
            deflateInit2_(
                &mut stream,
                6,
                Z_DEFLATED,
                -15,
                1,
                Z_DEFAULT_STRATEGY,
                zlibVersion(),
                core::mem::size_of::<z_stream>() as i32,
            ),
            Z_OK
        );
        assert_eq!(deflateEnd(&mut stream), Z_OK);
    }
}

mod stable_api {
    use core::mem::MaybeUninit;

    use zlib_rs::{
        inflate::{decompress_slice, InflateConfig},
        DeflateFlush, ReturnCode, Status,
    };

    #[test]
    #[should_panic = "StreamError"]
    fn invalid_config() {
        zlib_rs::Deflate::new(9000, true, 15);
    }

    fn with_window_bits(window_bits: i32) {
        let input = "Hello World!";

        let mut deflate =
            zlib_rs::Deflate::new(9, window_bits >= 0, window_bits.unsigned_abs() as u8);
        let mut compressed = [0u8; 64];
        let ret = deflate.compress(input.as_bytes(), &mut compressed, DeflateFlush::Finish);
        assert_eq!(ret, Ok(Status::StreamEnd));

        assert_eq!(deflate.total_in() as usize, input.len());

        let compressed = &compressed[..deflate.total_out() as usize];
        let mut decompressed = [0u8; 64];
        let (decompressed, ret) =
            decompress_slice(&mut decompressed, compressed, InflateConfig { window_bits });
        assert_eq!(ret, ReturnCode::Ok);

        assert_eq!(decompressed, input.as_bytes());
    }

    #[test]
    fn raw() {
        with_window_bits(-15);
    }

    #[test]
    fn zlib_header() {
        with_window_bits(15);
    }

    #[test]
    fn gz_header() {
        with_window_bits(16 + 15);
    }

    #[test]
    fn reset_reuse_stream() {
        let input1 = "Hello World!";
        let input2 = "Goodbye World!";

        let mut deflate = zlib_rs::Deflate::new(9, true, 15);

        let mut compressed1 = [0u8; 64];
        let ret = deflate.compress(input1.as_bytes(), &mut compressed1, DeflateFlush::Finish);
        assert_eq!(ret, Ok(Status::StreamEnd));
        assert_eq!(deflate.total_in() as usize, input1.len());

        let compressed1 = &compressed1[..deflate.total_out() as usize];

        deflate.reset();

        let mut compressed2 = [0u8; 64];
        let ret = deflate.compress(input2.as_bytes(), &mut compressed2, DeflateFlush::Finish);
        assert_eq!(ret, Ok(Status::StreamEnd));
        // After reset, total_in should reflect only the second input
        assert_eq!(deflate.total_in() as usize, input2.len());

        let compressed2 = &compressed2[..deflate.total_out() as usize];

        let mut decompressed1 = [0u8; 64];
        let (decompressed1, ret) = decompress_slice(
            &mut decompressed1,
            compressed1,
            InflateConfig { window_bits: 15 },
        );
        assert_eq!(ret, ReturnCode::Ok);
        assert_eq!(decompressed1, input1.as_bytes());

        let mut decompressed2 = [0u8; 64];
        let (decompressed2, ret) = decompress_slice(
            &mut decompressed2,
            compressed2,
            InflateConfig { window_bits: 15 },
        );
        assert_eq!(ret, ReturnCode::Ok);
        assert_eq!(decompressed2, input2.as_bytes());
    }

    #[test]
    fn set_level_no_flush() {
        let mut d = zlib_rs::Deflate::new(1, true, 15);

        let input = vec![b'a'; 128];

        {
            let mut output = vec![MaybeUninit::<u8>::uninit(); 512];
            d.compress_uninit(&input, &mut output, DeflateFlush::NoFlush)
                .unwrap();
        }

        // Due to NoFlush there is data to write, but no buffer to write it into.
        assert_eq!(d.set_level(9), Ok(zlib_rs::Status::BufError));
    }

    /// Test that the Deflate state does not retain the dictionary.
    #[test]
    fn set_dictionary_drop_dictionary() {
        let mut d = zlib_rs::Deflate::new(1, true, 15);

        {
            let dict = vec![b'a'; 128];
            d.set_dictionary(&dict).unwrap();
        }

        let input = vec![b'a'; 128];
        let mut output = vec![MaybeUninit::<u8>::uninit(); 512];
        d.compress_uninit(&input, &mut output, DeflateFlush::NoFlush)
            .unwrap();
    }
}
