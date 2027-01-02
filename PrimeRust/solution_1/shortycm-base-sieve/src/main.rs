//! A faithful odd-only base sieve. Logical bit i belongs to 2*i+1.
use std::{
    hint::black_box,
    thread,
    time::{Duration, Instant},
};

struct Sieve {
    limit: usize,
    composite: Vec<u64>,
}

// For any odd stride p, the same bit positions recur every p words.
// No primality information is embedded in the choice of stride.
const fn pattern<const N: usize>(p: usize) -> [u64; N] {
    let mut mask = [0u64; N];
    let mut bit = p / 2;
    while bit < N * 64 {
        mask[bit / 64] |= 1u64 << (bit % 64);
        bit += p;
    }
    mask
}

#[inline(never)]
fn dense<const P: usize>(words: &mut [u64], back: bool) {
    let mask = const { pattern::<P>(P) };
    let lead = const {
        let mut arr = [0u64; P];
        let mut b = P * P / 2;
        while b < P * 64 {
            arr[b / 64] |= 1 << (b % 64);
            b += P;
        }
        arr
    };
    let split = words.len().min(P);
    let (head, rest) = words.split_at_mut(split);
    for (x, m) in head.iter_mut().zip(lead.iter()) {
        *x |= *m;
    }
    let (chunks, tail) = rest.as_chunks_mut::<P>();
    let mark = |chunk: &mut [u64; P]| {
        for i in 0..P {
            chunk[i] |= mask[i];
        }
    };
    if back {
        chunks.iter_mut().rev().for_each(mark);
    } else {
        chunks.iter_mut().for_each(mark);
    }
    for (dst, m) in tail.iter_mut().zip(mask.iter()) {
        *dst |= *m;
    }
}

// The square of an odd p modulo 16 depends only on p modulo 8.
// Eight successive strikes advance by exactly p bytes and the masks repeat.
#[inline(always)]
fn sparse<const R: usize>(bytes: &mut [u8], p: usize, back: bool) {
    let first = p * p / 2;
    let mut pos = first / 8;
    let last = (first + 7 * p) / 8;
    let step = p / 8;
    let mut offset = [0usize; 8];
    let mut mask = [0u8; 8];
    for j in 0..8 {
        let b = (R * R / 2) % 8 + j * R;
        offset[j] = j * step + b / 8;
        mask[j] = 1 << (b % 8);
    }
    let data = bytes.as_mut_ptr();
    let mark = |at: usize| {
        // SAFETY: offset[7] is the greatest offset. The last byte of
        // each full group is strictly inside bytes, including in reverse.
        for j in 0..8 {
            unsafe {
                *data.add(at + offset[j]) |= mask[j];
            }
        }
    };
    // The partial group starts at the same bit phase as the first group.
    // Visit it first on backward scans and last on forward scans.
    let finish = |at: usize| {
        let mut i = at * 8 + first % 8;
        while i < bytes.len() * 8 {
            // SAFETY: i / 8 is inside the bitmap while the loop condition holds.
            unsafe { *data.add(i / 8) |= 1 << (i % 8) };
            i += p;
        }
    };
    if last < bytes.len() {
        let end = bytes.len() - (last - pos);
        let groups = 1 + (end - 1 - pos) / p;
        let stride = if back { p.wrapping_neg() } else { p };
        let mut cur = if back { pos + (groups - 1) * p } else { pos };
        pos += groups * p;
        if back {
            finish(pos);
        }
        for _ in 0..groups {
            mark(cur);
            cur = cur.wrapping_add(stride);
        }
    } else if back {
        finish(pos);
    }
    if !back {
        finish(pos);
    }
}

impl Sieve {
    fn new(limit: usize) -> Self {
        assert!(limit <= isize::MAX as usize);
        let bits = limit.div_ceil(2);
        let mut composite = vec![0u64; bits.div_ceil(64)];
        let root = limit.isqrt();
        // Start the next factor near the cache lines touched most recently.
        // Only the order of marking changes, never factor discovery.
        let mut back = true;
        for p in (3..=root).step_by(2) {
            if composite[p / 128] & (1u64 << ((p / 2) % 64)) != 0 {
                continue;
            }
            // Specialize every odd stride in range, including composite
            // strides. Only a candidate found in this pass can enter a kernel.
            const DENSE: [fn(&mut [u64], bool); 55] = [
                dense::<3>,
                dense::<5>,
                dense::<7>,
                dense::<9>,
                dense::<11>,
                dense::<13>,
                dense::<15>,
                dense::<17>,
                dense::<19>,
                dense::<21>,
                dense::<23>,
                dense::<25>,
                dense::<27>,
                dense::<29>,
                dense::<31>,
                dense::<33>,
                dense::<35>,
                dense::<37>,
                dense::<39>,
                dense::<41>,
                dense::<43>,
                dense::<45>,
                dense::<47>,
                dense::<49>,
                dense::<51>,
                dense::<53>,
                dense::<55>,
                dense::<57>,
                dense::<59>,
                dense::<61>,
                dense::<63>,
                dense::<65>,
                dense::<67>,
                dense::<69>,
                dense::<71>,
                dense::<73>,
                dense::<75>,
                dense::<77>,
                dense::<79>,
                dense::<81>,
                dense::<83>,
                dense::<85>,
                dense::<87>,
                dense::<89>,
                dense::<91>,
                dense::<93>,
                dense::<95>,
                dense::<97>,
                dense::<99>,
                dense::<101>,
                dense::<103>,
                dense::<105>,
                dense::<107>,
                dense::<109>,
                dense::<111>,
            ];
            if p <= 111 {
                DENSE[p / 2 - 1](&mut composite, back);
            } else {
                {
                    // Bit numbering is little endian in each u64. On other
                    // byte orders use the equivalent direct word strikes.
                    if cfg!(target_endian = "little") {
                        let n = composite.len() * 8;
                        // SAFETY: all bytes of the exclusive u64 slice are initialized,
                        // and all byte patterns are valid u64 values.
                        let bytes = unsafe {
                            std::slice::from_raw_parts_mut(composite.as_mut_ptr().cast::<u8>(), n)
                        };
                        match p % 8 {
                            1 => sparse::<1>(bytes, p, back),
                            3 => sparse::<3>(bytes, p, back),
                            5 => sparse::<5>(bytes, p, back),
                            _ => sparse::<7>(bytes, p, back),
                        }
                    } else {
                        for i in (p * p / 2..bits).step_by(p) {
                            composite[i / 64] |= 1u64 << (i % 64);
                        }
                    }
                }
            }
            back = !back;
        }
        if !composite.is_empty() {
            composite[0] |= 1;
            if bits % 64 != 0 {
                *composite.last_mut().unwrap() |= u64::MAX << (bits % 64);
            }
        }
        Self { limit, composite }
    }

    fn count(&self) -> usize {
        usize::from(self.limit >= 2)
            + self
                .composite
                .iter()
                .map(|&w| w.count_zeros() as usize)
                .sum::<usize>()
    }
}

fn race(limit: usize, workers: usize) {
    let start = Instant::now();
    let mut jobs = Vec::with_capacity(workers);
    for _ in 0..workers {
        jobs.push(thread::spawn(move || {
            let mut passes = 0u64;
            loop {
                let sieve = black_box(Sieve::new(limit));
                passes += 1;
                if start.elapsed() >= Duration::from_secs(5) {
                    return (passes, sieve);
                }
            }
        }));
    }
    let done: Vec<_> = jobs.into_iter().map(|j| j.join().unwrap()).collect();
    let elapsed = start.elapsed().as_secs_f64();
    let count = done[0].1.count();
    if limit == 1_000_000 {
        assert_eq!(count, 78_498);
    }
    let mut total = 0;
    for (passes, sieve) in done {
        assert_eq!(sieve.count(), count);
        total += passes;
    }
    eprintln!("limit={limit}, primes={count}, workers={workers}");
    println!(
        "ShortyCM_rust_base;{total};{elapsed:.9};{workers};algorithm=base,faithful=yes,bits=1"
    );
}

fn main() {
    let mut args = std::env::args()
        .skip(1)
        .map(|s| s.parse::<usize>().expect("expected an integer"));
    let limit = args.next().unwrap_or(1_000_000);
    if let Some(n) = args.next() {
        assert!(n > 0);
        race(limit, n);
    } else {
        race(limit, 1);
        let n = thread::available_parallelism().unwrap().get();
        if n > 1 {
            race(limit, n);
        }
    }
}
