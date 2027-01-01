//! Dependency-free faithful 1-bit batched sieve for the Primes software drag race.
//!
//! Representation:
//! - Odds-only candidate mapping: bit `i` represents odd integer `2*i + 1`.
//! - Storage: 1 bit per candidate flag in packed 64-bit words (`u64`).
//! - A cleared bit (`0`) indicates a prime candidate; a set bit (`1`) indicates a composite.
//! - The bitmap has a canonical byte order: logical bit `i` lives at memory byte
//!   `i / 8`, bit `i % 8`. On little-endian targets this matches the native
//!   `u64` layout. On big-endian targets the byte order within each word is
//!   reversed, and `logical_bit_mask` maps logical bits onto native word bits at
//!   compile time.
//!
//! All factors are discovered sequentially from live flags. Small factors
//! share a streaming pass over the suffix, and large ones mark in regions.

use core::fmt::{self, Display, Formatter};
use std::error::Error;

/// Precomputed bitmap dimensions for an inclusive upper limit.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub struct SieveSize {
    limit: usize,
    total_bits: usize,
    num_words: usize,
    root: usize,
    tail_padding_mask: u64,
}

/// The requested limit cannot be represented natively.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub struct SizeError;

impl SieveSize {
    /// Validate limit and compute buffer dimensions.
    pub fn new(limit: usize) -> Result<Self, SizeError> {
        if limit < 2 {
            return Err(SizeError);
        }
        let total_bits = limit.checked_add(1).ok_or(SizeError)? / 2;
        let num_words = total_bits.div_ceil(64);
        let root = limit.isqrt();

        let rem_bits = total_bits % 64;
        let tail_padding_mask = tail_padding_mask(rem_bits);

        Ok(Self {
            limit,
            total_bits,
            num_words,
            root,
            tail_padding_mask,
        })
    }

    /// The largest represented integer.
    pub const fn limit(self) -> usize {
        self.limit
    }

    /// Total bytes allocated for the bitmap.
    pub const fn bytes(self) -> usize {
        self.num_words * 8
    }

    /// Total candidate bits represented.
    pub const fn total_bits(self) -> usize {
        self.total_bits
    }
}

impl Display for SizeError {
    fn fmt(&self, formatter: &mut Formatter<'_>) -> fmt::Result {
        formatter.write_str("limit is invalid or leaves insufficient address space")
    }
}

impl Error for SizeError {}

/// Complete faithful 1-bit batched sieve.
#[derive(Debug)]
pub struct PrimeSieve {
    size: SieveSize,
    raw_words: Vec<u64>,
}

impl PrimeSieve {
    /// Allocate and execute the sieve up to the validated inclusive limit.
    pub fn new(size: SieveSize) -> Self {
        let mut sieve = Self {
            size,
            raw_words: vec![0u64; size.num_words],
        };
        sieve.run();
        sieve
    }

    fn run(&mut self) {
        let words = &mut self.raw_words;
        let dense_limit = self.size.root.min(DENSE_LIMIT);
        // Finish the words containing the dense factors as we discover them.
        // This lets us defer writes to the rest of the bitmap until a batch
        // is full, without deferring any bit needed for the next lookup.
        let prefix = dense_limit / 128 + 1;
        let mut factors = [1; LANES];
        let mut used = 0;
        for p in (3..=dense_limit).step_by(2) {
            if words[p / 128] & logical_bit_mask(p / 2) != 0 {
                continue;
            }
            for bit in (p * p / 2..prefix * 64).step_by(p) {
                words[bit / 64] |= logical_bit_mask(bit);
            }
            factors[used] = p;
            used += 1;
            if used == LANES {
                mark_dense(&mut words[prefix..], prefix, factors);
                factors = [1; LANES];
                used = 0;
            }
        }
        if used != 0 {
            mark_dense(&mut words[prefix..], prefix, factors);
        }

        // Keep the scattered byte writes in a cache-sized region. Each
        // group of eight belongs to the region containing its first hit,
        // even when its last hits fall just over the boundary.
        let bits = self.size.total_bits;
        for lo in (0..bits).step_by(REGION_BITS) {
            let end = (lo + REGION_BITS).min(bits);
            for p in (DENSE_LIMIT + 2..=self.size.root).step_by(2) {
                let square = p * p / 2;
                if square >= end {
                    break;
                }
                if words[p / 128] & logical_bit_mask(p / 2) == 0 {
                    let stride = 8 * p;
                    let start = square + lo.saturating_sub(square).div_ceil(stride) * stride;
                    mark_sparse(words, p, start, end, bits);
                }
            }
        }

        if let Some(last) = words.last_mut() {
            *last |= self.size.tail_padding_mask;
        }
    }

    /// Test primality of a number within the sieve limit.
    pub fn is_prime(&self, number: usize) -> bool {
        if number > self.size.limit || number < 2 {
            return false;
        }
        if number == 2 {
            return true;
        }
        if number & 1 == 0 {
            return false;
        }
        let bit = (number - 1) >> 1;
        let w = self.raw_words[bit / 64];
        (w & logical_bit_mask(bit)) == 0
    }

    /// Count all primes found by the sieve.
    pub fn count_primes(&self) -> usize {
        let mut count = if self.size.limit >= 2 { 1 } else { 0 }; // prime 2
        for (i, &w) in self.raw_words.iter().enumerate() {
            let mut inv = !w;
            if i == 0 {
                inv &= !logical_bit_mask(0); // odd number 1 is not prime
            }
            count += inv.count_ones() as usize;
        }
        count
    }

    /// Sieve size metadata.
    pub const fn size(&self) -> SieveSize {
        self.size
    }
}

// On Apple Silicon the 62,504-byte race bitmap fits in one region,
// so the sparse factors only need to be scanned once.
const APPLE_SILICON: bool = cfg!(all(target_os = "macos", target_arch = "aarch64"));
const DENSE_LIMIT: usize = if APPLE_SILICON { 127 } else { 181 };
const REGION_KIB: usize = if APPLE_SILICON { 64 } else { 16 };
const REGION_BITS: usize = REGION_KIB * 1024 * 8;
const LANES: usize = 4;
const CHUNK: usize = 128;

// Each odd stride, including composite strides, gets a row. Row zero
// (stride 1) is all zeros, for unused lanes of the last batch.
type Pattern = [u64; DENSE_LIMIT + CHUNK];
static MASKS: [Pattern; DENSE_LIMIT / 2 + 1] = {
    let mut table = [[0; DENSE_LIMIT + CHUNK]; DENSE_LIMIT / 2 + 1];
    let mut p = 3;
    while p <= DENSE_LIMIT {
        // One full cycle is p words (64 hits). Repeat enough of it
        // to read a whole chunk from any starting phase without wrapping.
        let mut bit = p / 2;
        while bit < (p + CHUNK) * 64 {
            table[p / 2][bit / 64] |= logical_bit_mask(bit);
            bit += p;
        }
        p += 2;
    }
    table
};

// The prefix already contains p itself. All hits here are odd multiples
// >= 3*p. As with a scalar sieve, overlapping strikes are harmless.
fn mark_dense(words: &mut [u64], offset: usize, factors: [usize; LANES]) {
    let rows = factors.map(|p| &MASKS[p / 2]);
    let mut phase = factors.map(|p| offset % p);
    let advance = factors.map(|p| CHUNK % p);
    let (chunks, tail) = words.as_chunks_mut::<CHUNK>();
    for chunk in chunks {
        let masks: [_; LANES] = std::array::from_fn(|j| &rows[j][phase[j]..phase[j] + CHUNK]);
        // Unit-stride reads allow LLVM to vectorize the combined update.
        for i in 0..CHUNK {
            let mut word = chunk[i];
            for mask in masks {
                word |= mask[i];
            }
            chunk[i] = word;
        }
        for j in 0..LANES {
            phase[j] += advance[j];
            if phase[j] >= factors[j] {
                phase[j] -= factors[j];
            }
        }
    }
    for j in 0..LANES {
        for (word, mask) in tail.iter_mut().zip(&rows[j][phase[j]..]) {
            *word |= mask;
        }
    }
}

#[inline]
fn mark_sparse(words: &mut [u64], p: usize, start: usize, end: usize, bits: usize) {
    // A group starts at p²/2 + k*8*p, so p mod 8 determines all eight
    // bit positions. Specializing just four cases gives immediate masks.
    match p & 7 {
        1 => mark_groups::<1>(words, p, start, end, bits),
        3 => mark_groups::<3>(words, p, start, end, bits),
        5 => mark_groups::<5>(words, p, start, end, bits),
        _ => mark_groups::<7>(words, p, start, end, bits),
    }
}

#[allow(
    unsafe_code,
    reason = "byte updates within a checked group of eight consecutive hits"
)]
#[inline(always)]
fn mark_groups<const R: usize>(
    words: &mut [u64],
    p: usize,
    mut pos: usize,
    end: usize,
    bits: usize,
) {
    let bytes = words.as_mut_ptr().cast::<u8>();
    let full_end = end.min(bits.saturating_sub(7 * p));
    assert!(bits <= words.len() * 64);
    let first_shift = (R * R / 2) & 7;
    while pos < full_end {
        for i in 0..8 {
            let shift = (first_shift + i * R) & 7;
            let offset = ((pos & 7) + i * p) / 8;
            // SAFETY: pos/8 + offset addresses the byte
            // of pos + i*p <= pos + 7*p < bits. The pointer comes from
            // the exclusive slice, with no overlapping word accesses.
            unsafe {
                *bytes.add(pos / 8 + offset) |= 1 << shift;
            }
        }
        pos += 8 * p;
    }
    // Only the final group in the whole allocation can be incomplete.
    if pos < end {
        while pos < bits {
            words[pos / 64] |= logical_bit_mask(pos);
            pos += p;
        }
    }
}

// =========================================================================
// Bit Layout and Padding Helpers
// =========================================================================

/// Padding bits beyond the represented candidates in the final word.
const fn tail_padding_mask(rem_bits: usize) -> u64 {
    if rem_bits == 0 {
        return 0;
    }
    let mut mask = 0u64;
    let mut bit = rem_bits;
    while bit < 64 {
        mask |= logical_bit_mask(bit);
        bit += 1;
    }
    mask
}

/// Native word mask for a logical bit index within a word.
///
/// Little-endian words map logical bit `i` to native bit `i`. Big-endian words
/// reverse the byte order within each word, so logical bit `i` maps to native
/// bit `8 * (7 - i / 8) + i % 8`. Both targets therefore share the same
/// canonical memory-byte order.
#[inline(always)]
const fn logical_bit_mask(bit: usize) -> u64 {
    #[cfg(target_endian = "little")]
    {
        1u64 << (bit & 63)
    }
    #[cfg(target_endian = "big")]
    {
        let bit = bit & 63;
        1u64 << (8 * (7 - (bit >> 3)) + (bit & 7))
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn matches_reference_at_boundaries() {
        // Independent, uncompressed Eratosthenes, including even numbers.
        let mut expected = vec![true; (4 * REGION_BITS).max(1_000_000) + 2];
        expected[..2].fill(false);
        for p in 2..=expected.len().isqrt() {
            if expected[p] {
                for multiple in (p * p..expected.len()).step_by(p) {
                    expected[multiple] = false;
                }
            }
        }

        // Include partially filled batches, vector tails, the transition
        // to sparse marking, and groups crossing region boundaries.
        let boundaries = [
            128 * (CHUNK + 1),
            DENSE_LIMIT * DENSE_LIMIT,
            131 * 131,
            191 * 191,
            2 * REGION_BITS,
            4 * REGION_BITS,
            1_000_000,
        ];
        let limits = (2..=512).chain(boundaries.into_iter().flat_map(|n| n - 1..=n + 1));
        for limit in limits {
            let sieve = PrimeSieve::new(SieveSize::new(limit).unwrap());
            let mut count = 0;
            for (n, &prime) in expected[..=limit].iter().enumerate() {
                assert_eq!(sieve.is_prime(n), prime, "limit={limit}, n={n}");
                count += usize::from(prime);
            }
            assert_eq!(sieve.count_primes(), count, "limit={limit}");
            assert!(!sieve.is_prime(limit + 1));
        }
    }

    #[test]
    fn test_standard_historical_sizes() {
        let cases = [
            (10, 4),
            (100, 25),
            (1_000, 168),
            (10_000, 1_229),
            (18_769, 2_141),
            (100_000, 9_592),
            (1_000_000, 78_498),
            (2_000_000, 148_933),
            (10_000_000, 664_579),
        ];
        for (limit, expected) in cases {
            let size = SieveSize::new(limit).unwrap();
            let sieve = PrimeSieve::new(size);
            assert_eq!(
                sieve.count_primes(),
                expected,
                "Failed count for limit {limit}"
            );
        }
    }

    #[test]
    fn test_logical_bit_layout() {
        for bit in 0..64 {
            let word = logical_bit_mask(bit);
            let bytes = word.to_ne_bytes();
            let byte = bit / 8;
            let mask = 1u8 << (bit % 8);
            for (index, &value) in bytes.iter().enumerate() {
                let expected = if index == byte { mask } else { 0 };
                assert_eq!(value, expected, "logical bit {bit}, byte {index}");
            }
        }
    }

    #[test]
    fn test_tail_padding_layout() {
        for rem_bits in 0..64 {
            let padding = tail_padding_mask(rem_bits);
            for bit in 0..64 {
                let is_padding = rem_bits != 0 && bit >= rem_bits;
                let is_set = padding & logical_bit_mask(bit) != 0;
                assert_eq!(is_set, is_padding, "rem_bits {rem_bits}, bit {bit}");
            }
        }
    }

    #[test]
    fn test_small_primes() {
        let size = SieveSize::new(100).unwrap();
        let sieve = PrimeSieve::new(size);
        let expected = [
            2, 3, 5, 7, 11, 13, 17, 19, 23, 29, 31, 37, 41, 43, 47, 53, 59, 61, 67, 71, 73, 79, 83,
            89, 97,
        ];
        for n in 0..=100 {
            assert_eq!(
                sieve.is_prime(n),
                expected.contains(&n),
                "is_prime mismatch at {n}"
            );
        }
    }
}
