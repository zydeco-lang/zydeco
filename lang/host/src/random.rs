//! OS/WASI random entropy source for the Zydeco runtime without `rand` crate overhead.

use std::io;
use zydeco_machine::word::RuntimeWord;

/// Read 8 uniform random bytes from the host OS or WASI environment.
pub fn random_bytes() -> io::Result<[u8; 8]> {
    let mut bytes = [0_u8; 8];
    fill_random_bytes(&mut bytes)?;
    Ok(bytes)
}

/// Produce a random signed immediate in [`RuntimeWord::SIGNED_MIN`..=`RuntimeWord::SIGNED_MAX`].
pub fn random_signed_int() -> io::Result<i64> {
    let bytes = random_bytes()?;
    Ok(RuntimeWord::wrap_signed(i64::from_ne_bytes(bytes)))
}

/// A reproducible sequence of random numbers (SplitMix64), as the seed of its rest.
#[derive(Debug)]
pub struct RandomSequence(pub u64);

impl RandomSequence {
    pub fn next_signed_int(&mut self) -> i64 {
        self.0 = self.0.wrapping_add(0x9e37_79b9_7f4a_7c15);
        let mut bits = self.0;
        bits = (bits ^ (bits >> 30)).wrapping_mul(0xbf58_476d_1ce4_e5b9);
        bits = (bits ^ (bits >> 27)).wrapping_mul(0x94d0_49bb_1331_11eb);
        RuntimeWord::wrap_signed((bits ^ (bits >> 31)) as i64)
    }
}

#[cfg(target_os = "wasi")]
fn fill_random_bytes(bytes: &mut [u8]) -> io::Result<()> {
    #[link(wasm_import_module = "wasi_snapshot_preview1")]
    unsafe extern "C" {
        fn random_get(buf: *mut u8, buf_len: usize) -> u32;
    }
    let errno = unsafe { random_get(bytes.as_mut_ptr(), bytes.len()) };
    if errno == 0 { Ok(()) } else { Err(io::Error::from_raw_os_error(errno as i32)) }
}

#[cfg(not(target_os = "wasi"))]
fn fill_random_bytes(bytes: &mut [u8]) -> io::Result<()> {
    use std::io::Read;
    let mut urandom = std::fs::File::open("/dev/urandom")?;
    urandom.read_exact(bytes)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn generated_integers_fit_tagged_signed_word_range() {
        for _ in 0..32 {
            let value = random_signed_int().unwrap();
            assert!((RuntimeWord::SIGNED_MIN..=RuntimeWord::SIGNED_MAX).contains(&value));
            assert!(RuntimeWord::signed(value).is_some());
        }
    }
}
