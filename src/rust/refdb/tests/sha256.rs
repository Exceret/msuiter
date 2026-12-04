//! SHA-256 kernel integration tests (pure Rust, no FFI).
//!
//! These pin the PUBLIC contract of `refdb::sha256` from outside the crate
//! (`refdb::{ms_fit_sha256_rust, sha256_file}`), following the same
//! `tests/` layout as the `catalog` and `engine` crates. Golden values come
//! from `sha256sum`, i.e. independent of this implementation. The R-side
//! oracle (`tests/testthat/test-refdb-sha256.R`, the frozen pure-R FIPS 180-4
//! loop) covers the same padding boundaries through the extendr face
//! `ms_fit_sha256_rust()`.

use std::fs;
use std::path::PathBuf;

use sha2::{Digest, Sha256};

use refdb::{ms_fit_sha256_rust, sha256_file};

/// Mirrors the kernel's internal 1 MiB chunk (`sha256.rs::BUF_SIZE`, private).
/// The chunk loop must never change the digest.
const CHUNK: usize = 1 << 20;

/// Unique scratch path under the system temp dir (MSRV 1.71-safe: no
/// `std::fs::create_temp`, which is newer than the declared floor).
fn scratch_path(tag: &str) -> PathBuf {
    std::env::temp_dir().join(format!("refdb-sha256-{tag}-{}.bin", std::process::id()))
}

#[test]
fn known_vectors() {
    assert_eq!(
        ms_fit_sha256_rust(b""),
        "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855"
    );
    assert_eq!(
        ms_fit_sha256_rust(b"abc"),
        "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"
    );
}

#[test]
fn padding_boundaries() {
    // Values from `sha256sum`, i.e. independent of this implementation.
    let cases = [
        (
            55usize,
            "9f4390f8d30c2dd92ec9f095b65e2b9ae9b0a925a5258e241c9f1e910f734318",
        ),
        (
            56usize,
            "b35439a4ac6f0948b6d6f9e3c6af0f5f590ce20f1bde7090ef7970686ec6738a",
        ),
        (
            63usize,
            "7d3e74a05d7db15bce4ad9ec0658ea98e3f06eeecf16b4c6fff2da457ddc2f34",
        ),
        (
            64usize,
            "ffe054fe7ae0cb6dc65c3af9b61d5209f439851db43d0ba5997337df154668eb",
        ),
        (
            65usize,
            "635361c48bb9eab14198e76ea8ab7f1a41685d6ad62aa9146d301d4f17eb0ae0",
        ),
    ];
    for (n, want) in cases {
        let bytes = vec![b'a'; n];
        assert_eq!(ms_fit_sha256_rust(&bytes), want, "length {n}");
    }
}

#[test]
fn chunked_matches_oneshot() {
    // Crosses the 1 MiB update boundary; `chunks` must not change bytes.
    let bytes = vec![0x5au8; CHUNK + 1];
    assert_eq!(
        ms_fit_sha256_rust(&bytes),
        format!("{:x}", Sha256::digest(&bytes))
    );
}

#[test]
fn file_twin_matches_byte_kernel() {
    // Small payload and a payload crossing the 1 MiB read-loop boundary:
    // the streaming helper must agree with the byte-slice kernel.
    let small = b"abc".to_vec();
    let large = vec![0xa5u8; CHUNK + 7];
    for (tag, bytes) in [("small", small), ("large", large)] {
        let path = scratch_path(tag);
        fs::write(&path, &bytes).expect("scratch file writable");
        let got = sha256_file(path.to_str().expect("utf-8 temp path"))
            .expect("digest over an existing file");
        let _ = fs::remove_file(&path);
        assert_eq!(got, ms_fit_sha256_rust(&bytes), "file twin, {tag}");
    }
    // The missing-file branch is pinned by `missing_file_is_an_io_error`.
}

#[test]
fn missing_file_is_an_io_error() {
    let missing = scratch_path("does-not-exist");
    let _ = fs::remove_file(&missing);
    assert!(sha256_file(missing.to_str().expect("utf-8 temp path")).is_err());
}
