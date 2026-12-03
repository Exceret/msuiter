//! SHA-256 for the provenance-governed reference database.
//!
//! This crate is the Rust home of the pure-R `.ms_fit_sha256` kernel
//! (`R/fit.R`). The R function stays the public face; it delegates to
//! `ms_fit_sha256_rust` through the stateless extendr wrapper
//! (`ms_fit_sha256_rust()` in `src/rust/src/lib.rs`). Byte law: the digest is
//! taken over the EXACT bytes handed to the function, with no serialization,
//! no normalization and no path-dependent behavior -- the same law the
//! manifest pins (`R/refdb.R`) and the same one `.ms_cc_sha256_raw` uses for
//! catalog-currency governance.
//!
//! `sha2` is an optional accelerator in R (`Suggests`), but here it is a
//! compile-time dependency of the frozen Rust budget. Version 0.10.x is
//! pinned because 0.11.x requires rustc >= 1.88 while msuiter's declared
//! floor is rustc >= 1.71 (DESCRIPTION / CI MSRV job).
//!
//! Contract tests live in the crate's integration target `tests/sha256.rs`
//! (same layout as the `catalog` / `engine` crates); this module holds the
//! kernel only.

use sha2::{Digest, Sha256};
use std::fs::File;
use std::io::{self, Read};

/// 1 MiB chunks: amortizes the hasher's per-update overhead on the bundled
/// COSMIC matrices (up to ~177 KB each; the full bundle is ~376 KB).
const BUF_SIZE: usize = 1 << 20;

/// SHA-256 over exact bytes, returned as a lowercase 64-hex string.
///
/// Semantics are byte-identical to the pure-R `.ms_fit_sha256` (`R/fit.R`):
/// empty input, the 55/56/64/65-byte padding boundaries and arbitrary binary
/// bytes all produce the same digest.
pub fn ms_fit_sha256_rust(bytes: &[u8]) -> String {
    let mut hasher = Sha256::new();
    for chunk in bytes.chunks(BUF_SIZE) {
        hasher.update(chunk);
    }
    format!("{:x}", hasher.finalize())
}

/// SHA-256 of a file streamed with a 1 MiB buffer.
///
/// Kept as the file-oriented twin of the byte-slice kernel (the reference
/// implementation reads files in 1 MiB chunks rather than slurping them).
/// The current R loader passes raw bytes already read with `readBin`, so the
/// FFI surface uses `ms_fit_sha256_rust`; this helper is for callers that own
/// a path and want to avoid materializing the whole file.
pub fn sha256_file(path: &str) -> io::Result<String> {
    let mut f = File::open(path)?;
    let mut hasher = Sha256::new();
    let mut buf = vec![0u8; BUF_SIZE];
    loop {
        let n = f.read(&mut buf)?;
        if n == 0 {
            break;
        }
        hasher.update(&buf[..n]);
    }
    Ok(format!("{:x}", hasher.finalize()))
}
