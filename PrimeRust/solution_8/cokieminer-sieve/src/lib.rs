//! Dependency-free Eratosthenes sieve with compiler-generated wheel patterns.
//!
//! Byte `q`, bit `r`, represents `30*q + RESIDUES[r]`. A set bit denotes a
//! composite. Multiples of 2, 3, and 5 have no flags. For each remaining prime
//! `p`, fixing the multiplier modulo 30 fixes the bit mask; adding 30 to that
//! multiplier advances the byte index by exactly `p`.

use core::fmt;

/// Increasing residues coprime to 30; position is the bit number in a byte.
const RESIDUES: [usize; 8] = [1, 7, 11, 13, 17, 19, 23, 29];
/// Bit corresponding to a residue; noncandidate residues map to zero.
const MASKS: [u8; 30] = [
    0, 1, 0, 0, 0, 0, 0, 2, 0, 0, 0, 4, 0, 8, 0, 0, 0, 16, 0, 32, 0, 0, 0, 64, 0, 0, 0, 0, 0, 128,
];
// A period is the product of its primes. Group the smallest primes
// in triples and pair the rest from opposite ends to keep periods short.
const GROUPS: [&[usize]; 10] = [
    &[7, 13, 23],
    &[11, 17, 19],
    &[29, 97],
    &[31, 89],
    &[37, 83],
    &[41, 79],
    &[43, 73],
    &[47, 71],
    &[53, 67],
    &[59, 61],
];
const LAST_SEED: usize = 97;

// Repeating a divisibility mask also marks the prime itself. Derive
// the bits to clear in the first four bytes from the same prime groups.
const RESTORE_MASKS: [u8; LAST_SEED / 30 + 1] = {
    let mut flags = [0; LAST_SEED / 30 + 1];
    let mut i = 0;
    while i < GROUPS.len() {
        let mut j = 0;
        while j < GROUPS[i].len() {
            let prime = GROUPS[i][j];
            flags[prime / 30] |= MASKS[prime % 30];
            j += 1;
        }
        i += 1;
    }
    flags
};

/// Runtime dimensions for an inclusive upper limit.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub struct SieveSize {
    limit: usize,
    bytes: usize,
    root: usize,
    factor_mask: u8,
    padding_mask: u8,
}

/// The requested limit leaves insufficient address space for wheel offsets.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub struct SizeError;

/// Complete prime bitmap computed from freshly allocated storage.
#[derive(Debug)]
pub struct PrimeSieve {
    size: SieveSize,
    composite: Vec<u8>,
}

impl SieveSize {
    /// Validate the limit and derive bitmap dimensions without allocation.
    ///
    /// # Errors
    /// Returns [`SizeError`] when `limit + 30 * floor(sqrt(limit))` overflows.
    /// This guard bounds the eight starting multiples of every sieving prime.
    pub fn new(limit: usize) -> Result<Self, SizeError> {
        let root = limit.isqrt();
        let guard = root.checked_mul(30).ok_or(SizeError)?;
        limit.checked_add(guard).ok_or(SizeError)?;
        let bytes = (limit / 30).checked_add(1).ok_or(SizeError)?;
        let mut factor_mask = 0;
        let mut padding_mask = 0;
        for (bit, &residue) in RESIDUES.iter().enumerate() {
            if residue <= root % 30 {
                factor_mask |= 1 << bit;
            }
            if residue > limit % 30 {
                padding_mask |= 1 << bit;
            }
        }
        Ok(Self {
            limit,
            bytes,
            root,
            factor_mask,
            padding_mask,
        })
    }

    /// The largest integer represented by the sieve.
    pub const fn limit(self) -> usize {
        self.limit
    }

    /// Bytes allocated for the candidate flags, including the masked final byte.
    pub const fn bytes(self) -> usize {
        self.bytes
    }

    /// Largest possible prime factor needed to eliminate all composites.
    pub const fn root(self) -> usize {
        self.root
    }
}

impl fmt::Display for SizeError {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        formatter.write_str("limit is too large for native wheel offsets")
    }
}

impl std::error::Error for SizeError {}

impl PrimeSieve {
    /// Allocate and compute every prime up to the validated inclusive limit.
    ///
    /// Each sieve gets a fresh bitmap. Only periodic divisibility masks
    /// for small wheel primes are shared across passes.
    pub fn new(size: SieveSize) -> Self {
        let mut sieve = Self {
            size,
            composite: initialize(size),
        };
        sieve.mark_composites();
        sieve
    }

    fn mark_composites(&mut self) {
        let first_group = LAST_SEED / 30;
        let last_group = self.size.root() / 30;
        for group in first_group..=last_group {
            let mut candidates = !self.composite[group];
            // p^2 exceeds every value in p's own 30-integer group, so marking
            // cannot change this byte while its candidates are being consumed.
            if group == first_group {
                // The first group's lower factors are covered by the seed.
                candidates &= !RESTORE_MASKS[first_group];
            }
            if group == last_group {
                candidates &= self.size.factor_mask;
            }
            while candidates != 0 {
                // trailing_zeros is at most 7 for a nonzero byte, on every
                // pointer width. Each group is at most root/30.
                let bit = candidates.trailing_zeros() as usize;
                mark_prime(&mut self.composite, group, bit);
                candidates &= candidates - 1;
            }
        }
    }

    /// Return whether `number` is prime; values above the limit return false.
    pub fn is_prime(&self, number: usize) -> bool {
        if number > self.size.limit() || number < 2 {
            return false;
        }
        if number == 2 || number == 3 || number == 5 {
            return true;
        }
        let mask = MASKS[number % 30];
        mask != 0 && self.composite[number / 30] & mask == 0
    }

    /// Count the primes, using word population counts over the packed flags.
    pub fn count_primes(&self) -> usize {
        let (words, tail) = self.composite.as_chunks::<8>();
        let mut count = [2, 3, 5]
            .into_iter()
            .filter(|&prime| prime <= self.size.limit())
            .count();
        for &bytes in words {
            // A word contributes at most 64 bits, so this cast is exact on
            // 16-, 32-, and 64-bit pointers. The sum cannot exceed the limit.
            count += (!u64::from_ne_bytes(bytes)).count_ones() as usize;
        }
        for &byte in tail {
            // A byte contributes at most eight bits on every pointer width.
            count += (!byte).count_ones() as usize;
        }
        count
    }

    /// The largest represented integer and the bitmap's checked dimensions.
    pub const fn size(&self) -> SieveSize {
        self.size
    }
}

const BLOCK: usize = 256;

const fn period(primes: &[usize]) -> usize {
    let mut i = 0;
    let mut product = 1;
    while i < primes.len() {
        product *= primes[i];
        i += 1;
    }
    product
}

/// Extend each period by a block, so a vector load crossing the end
/// sees the start of the next period without splitting the loop.
const fn padded<const N: usize>(primes: &[usize]) -> [u8; N] {
    assert!(N == period(primes) + BLOCK);
    let mut mask = [0; N];
    let mut i = 0;
    while i < primes.len() {
        let prime = primes[i];
        let mut j = 0;
        while j < RESIDUES.len() {
            let multiple = prime * RESIDUES[j];
            let bit = MASKS[multiple % 30];
            let mut pos = multiple / 30;
            while pos < N {
                mask[pos] |= bit;
                pos += prime;
            }
            j += 1;
        }
        i += 1;
    }
    mask
}

#[inline(always)]
fn window<const N: usize>(mask: &'static [u8; N], offset: usize) -> &'static [u8; BLOCK] {
    let start = offset % (N - BLOCK);
    mask[start..].first_chunk().unwrap()
}

/// Combine the masks before writing the bitmap. Each input has its own
/// short period and each output byte is written once during initialization.
#[inline(always)]
fn merged(offset: usize) -> [u8; BLOCK] {
    macro_rules! pattern {
        ($index:literal) => {{
            const PRIMES: &[usize] = GROUPS[$index];
            const N: usize = period(PRIMES) + BLOCK;
            static MASK: [u8; N] = padded(PRIMES);
            window(&MASK, offset)
        }};
    }
    let a = pattern!(0);
    let b = pattern!(1);
    let c = pattern!(2);
    let d = pattern!(3);
    let e = pattern!(4);
    let f = pattern!(5);
    let g = pattern!(6);
    let h = pattern!(7);
    let j = pattern!(8);
    let k = pattern!(9);
    let mut block = [0; BLOCK];
    for i in 0..BLOCK {
        block[i] = a[i] | b[i] | c[i] | d[i] | e[i] | f[i] | g[i] | h[i] | j[i] | k[i];
    }
    block
}

fn initialize(size: SieveSize) -> Vec<u8> {
    let bytes = size.bytes();
    let mut composite = Vec::with_capacity(bytes);
    while bytes - composite.len() >= BLOCK {
        composite.extend_from_slice(&merged(composite.len()));
    }
    if composite.len() < bytes {
        let tail = merged(composite.len());
        composite.extend_from_slice(&tail[..bytes - composite.len()]);
    }

    // Restore only the selected seed-prime flags. Final-byte padding below
    // masks flags beyond the limit, so only the available prefix is touched.
    for (byte, mask) in composite.iter_mut().zip(RESTORE_MASKS) {
        *byte &= !mask;
    }
    composite[0] |= 1;
    composite[bytes - 1] |= size.padding_mask;
    composite
}

// Inspired by the seven-turn loops in PlummersSoftwareLLC/Primes
// PRs #1135 and #1136 and CokieMiner's original skip-by-seven streams.
/// One turn visits multipliers 30*t + q in ascending order. For an
/// odd prime p above 97 coprime to 30, the byte address is t*p + p*q/30
/// and only p mod 30 and q determine the bit. The first turn includes
/// p squared. Smaller multipliers in that turn are already composite
/// when multiplied by p, so setting those bits again is harmless.
fn mark_prime(composite: &mut [u8], group: usize, bit: usize) {
    match bit {
        0 => mark_class::<1>(composite, group),
        1 => mark_class::<7>(composite, group),
        2 => mark_class::<11>(composite, group),
        3 => mark_class::<13>(composite, group),
        4 => mark_class::<17>(composite, group),
        5 => mark_class::<19>(composite, group),
        6 => mark_class::<23>(composite, group),
        _ => mark_class::<29>(composite, group),
    }
}

#[allow(
    unsafe_code,
    reason = "a single range check covers a complete wheel turn"
)]
fn mark_class<const R: usize>(composite: &mut [u8], group: usize) {
    let p = 30 * group + R;
    // group*p <= p*p/30. The last turn adds at most p and each
    // offset is smaller than p. SieveSize bounds all these sums.
    let mut pos = group * p;
    // floor(p*q/30) = group*q + floor(R*q/30). Keep this calculation
    // outside the marking loop even when LLVM would rematerialize it.
    let offsets = std::hint::black_box(RESIDUES.map(|q| group * q + R * q / 30));
    let stop = composite.len().saturating_sub(offsets[7]);
    let data = composite.as_mut_ptr();
    // Seven turns contain 56 candidates, eight already handled by the
    // presieve. A constant phase lets the compiler omit those writes.
    macro_rules! turn {
        ($phase:expr) => {{
            for (lane, &q) in RESIDUES.iter().enumerate() {
                if (30 * $phase + q) % 7 != 0 {
                    // SAFETY: pos < stop and offsets are ascending, so
                    // pos + offsets[lane] is strictly below composite.len().
                    unsafe { *data.add(pos + offsets[lane]) |= MASKS[R * q % 30] };
                }
            }
            pos += p;
        }};
    }
    // Enter the first seven-turn cycle at the group containing p*p.
    // All later cycles start at phase zero.
    let mut phase = group % 7;
    while pos < stop {
        if phase == 0 {
            turn!(0);
            if pos >= stop {
                break;
            }
        }
        if phase <= 1 {
            turn!(1);
            if pos >= stop {
                break;
            }
        }
        if phase <= 2 {
            turn!(2);
            if pos >= stop {
                break;
            }
        }
        if phase <= 3 {
            turn!(3);
            if pos >= stop {
                break;
            }
        }
        if phase <= 4 {
            turn!(4);
            if pos >= stop {
                break;
            }
        }
        if phase <= 5 {
            turn!(5);
            if pos >= stop {
                break;
            }
        }
        turn!(6);
        phase = 0;
    }
    // The partial turn marks every in-range lane, even if already
    // presieved. The final byte's padding bits are already set.
    for (lane, &q) in RESIDUES.iter().enumerate() {
        let Some(byte) = composite.get_mut(pos + offsets[lane]) else {
            break;
        };
        *byte |= MASKS[R * q % 30];
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn test_standard_historical_sizes() {
        let cases = [
            (10, 4),
            (100, 25),
            (1_000, 168),
            (10_000, 1_229),
            (100_000, 9_592),
            (1_000_000, 78_498),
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
