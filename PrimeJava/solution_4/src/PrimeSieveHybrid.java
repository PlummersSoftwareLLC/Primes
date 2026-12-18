import java.util.Arrays;
import java.util.Locale;

import jdk.incubator.vector.ByteVector;
import jdk.incubator.vector.LongVector;
import jdk.incubator.vector.VectorOperators;
import jdk.incubator.vector.VectorSpecies;

// The pbednarcik-hybrid entries. One bit per odd number in a byte[]: bit i is the number
// 2i+1 and a set bit means composite, so a new buffer starts with everything prime.
//
// Without -segmented it is the base algorithm: every factor marks the whole buffer before
// the next one is searched. With -segmented the same marking is done one L1-sized segment
// at a time, which makes it a segmented sieve and "other". The segmented run also lets the
// first factors it finds mark only a seed and copies their combined pattern over the rest.
// With -unsafe the "extreme" loop goes through sun.misc.Unsafe (PrimeSieveHybridUnsafe).
public class PrimeSieveHybrid extends PrimeSieveBase {
	// The widest vectors the hardware has: 64 bytes with AVX-512, 32 with AVX2, 16 with NEON.
	private static final VectorSpecies<Byte> SPECIES = ByteVector.SPECIES_PREFERRED;
	private static final int VECTOR_BYTES = SPECIES.length();
	private static final int VECTOR_BITS = 8 * VECTOR_BYTES;
	private static final int VECTOR_SHIFT = Integer.numberOfTrailingZeros(VECTOR_BITS);
	private static final int SEGMENT_BYTES = 32 * 1024;
	// Segmented only: the largest period of the group pattern, and the seed it is built in.
	private static final int PATTERN_BITS = 1 << 14;
	private static final int SEED_BITS = PATTERN_BITS + 1024;

	private final int halfLimit; // how many odd numbers: 1, 3, 5, ... up to sieveSize
	private final int vectorMax; // largest factor on the vector path
	private final int maskBytes; // room for the vector patterns
	private final boolean segmented;
	private final boolean unchecked;
	private final byte[] data;

	public PrimeSieveHybrid(int size, boolean segmented, boolean unchecked) {
		super(size);
		this.type = segmented ? "other" : "base";
		this.segmented = segmented;
		this.unchecked = unchecked;
		this.halfLimit = (size + 1) / 2;
		// With a bounds check on every byte the "extreme" loop costs more, so more factors
		// are worth a vector pattern.
		this.vectorMax = unchecked ? 95 : 191;
		// Room for one pattern, `factor` vectors long. Both runs build a factor's pattern when
		// they need it (the segmented run once per segment) instead of keeping them all: with
		// 512-bit vectors all the patterns would take 240 KB, allocated and zeroed every pass.
		this.maskBytes = VECTOR_BYTES * vectorMax;
		// Rounded up to whole vectors.
		this.data = new byte[((halfLimit + VECTOR_BITS - 1) >> VECTOR_SHIFT) * VECTOR_BYTES];
	}

	public void runSieve() {
		if (halfLimit < 2) {
			return; // no odd number above 1
		}
		if (segmented) {
			runSegmented(SEGMENT_BYTES);
		} else {
			runWhole();
		}
	}

	private void runWhole() {
		final byte[] data = this.data;
		final int limit = halfLimit;
		byte[] masks = new byte[maskBytes];

		for (int h = 1;; h++) {
			// Next factor: the first bit that is still clear.
			while ((data[h >> 3] & (1 << (h & 7))) != 0) {
				h++;
			}
			int factor = 2 * h + 1;
			int start = 2 * h * (h + 1); // index of factor * factor
			if (start >= limit) {
				break;
			}
			if (factor <= vectorMax) {
				Arrays.fill(masks, 0, 8 * factor, (byte) 0);
				buildMasks(masks, 0, factor);
				markVector(data, factor, start, limit, masks, 0);
			} else {
				markLarge(data, factor, start, limit);
			}
		}
	}

	// In each segment the factors found so far carry on from where they stopped, then the
	// search for new ones goes on. By then every smaller factor has marked the segment.
	void runSegmented(int segmentBytes) {
		final byte[] data = this.data;
		final int limit = halfLimit;

		// Room for every prime up to sqrt(size): pi(x) < 1.26 x / ln x.
		double root = Math.sqrt(sieveSize);
		int maxFactors = (int) (1.26 * root / Math.log(root + 2)) + 8;
		int[] factors = new int[maxFactors];
		int[] next = new int[maxFactors];

		// One pattern at a time, rebuilt in every segment. The vector factors come first.
		byte[] masks = new byte[maskBytes];
		int vectorCount = 0;

		int found = 0;
		int h = 1; // next candidate to check
		boolean searching = true;
		int segmentBits = segmentBytes * 8;

		// The first factors found form a group while the product of their periods stays
		// within PATTERN_BITS: each marks only the seed, and when the group closes their
		// combined pattern is copied over the rest of the buffer. While the group is open the
		// search stays inside the seed, the only range its members have marked.
		int seedEnd = Math.min(SEED_BITS, limit);
		boolean open = true;
		int period = 1;

		for (int segmentStart = 0; segmentStart < limit; segmentStart += segmentBits) {
			int end = Math.min(segmentStart + segmentBits, limit);

			for (int f = 0; f < vectorCount; f++) {
				int factor = factors[f];
				Arrays.fill(masks, 0, 8 * factor, (byte) 0);
				buildMasks(masks, 0, factor);
				next[f] = markVector(data, factor, next[f], end, masks, 0);
			}
			for (int f = vectorCount; f < found; f++) {
				next[f] = markLarge(data, factors[f], next[f], end);
			}

			while (searching) {
				int searchEnd = open ? seedEnd : end;
				while (h < searchEnd && (data[h >> 3] & (1 << (h & 7))) != 0) {
					h++;
				}
				if (h >= searchEnd) {
					if (open) {
						open = false;
						copyPattern(data, seedEnd, limit, period);
						continue;
					}
					break; // the search continues in the next segment
				}
				int factor = 2 * h + 1;
				int start = 2 * h * (h + 1); // index of factor * factor
				if (start >= limit) {
					if (open) {
						open = false;
						copyPattern(data, seedEnd, limit, period);
					}
					searching = false;
					break;
				}
				if (open) {
					if (period * factor <= PATTERN_BITS && start + period * factor <= seedEnd) {
						// A member: marks the seed only, and is not carried into later segments.
						period *= factor;
						if (factor <= vectorMax) {
							Arrays.fill(masks, 0, 8 * factor, (byte) 0);
							buildMasks(masks, 0, factor);
							markVector(data, factor, start, seedEnd, masks, 0);
						} else {
							markLarge(data, factor, start, seedEnd);
						}
						h++;
						continue;
					}
					// The first factor that does not fit closes the group before it marks.
					open = false;
					copyPattern(data, seedEnd, limit, period);
				}
				factors[found] = factor;
				if (factor <= vectorMax) {
					Arrays.fill(masks, 0, 8 * factor, (byte) 0);
					buildMasks(masks, 0, factor);
					vectorCount++;
					next[found] = markVector(data, factor, start, end, masks, 0);
				} else {
					next[found] = markLarge(data, factor, start, end);
				}
				found++;
				h++;
			}
		}
	}

	// Writes the pattern of factor, `factor` vectors long, the first 8 * factor bytes of it
	// zeroed: 64 marks, then copies that double it up to the full length.
	static void buildMasks(byte[] masks, int at, int factor) {
		for (int j = factor >> 1; j < 64 * factor; j += factor) {
			masks[at + (j >> 3)] |= (byte) (1 << (j & 7));
		}
		for (int n = 8 * factor; n < VECTOR_BYTES * factor; n *= 2) {
			System.arraycopy(masks, at, masks, at + n, n);
		}
	}

	// Small factors, one vector at a time. The pattern repeats after `factor` vectors.
	static int markVector(byte[] data, int factor, int idx, int limit, byte[] masks, int maskAt) {
		int v0 = (idx + VECTOR_BITS - 1) >> VECTOR_SHIFT; // first whole vector at or after idx
		int v1 = limit >> VECTOR_SHIFT;                   // end of the whole vectors below limit
		if (v0 >= v1) {
			return markEach(data, factor, idx, limit);
		}
		idx = markEach(data, factor, idx, v0 << VECTOR_SHIFT);

		// Runs of vectors up to the end of the pattern, then start over.
		int period = factor * VECTOR_BYTES;
		int at = v0 % factor * VECTOR_BYTES;
		for (int offset = v0 * VECTOR_BYTES, stop = v1 * VECTOR_BYTES; offset < stop; at = 0) {
			int n = Math.min(period - at, stop - offset);
			int mask = maskAt + at;
			for (int i = 0; i < n; i += VECTOR_BYTES) {
				ByteVector.fromArray(SPECIES, data, offset + i)
						.or(ByteVector.fromArray(SPECIES, masks, mask + i))
						.intoArray(data, offset + i);
			}
			offset += n;
		}

		// Skip to the first multiple after the vectors and finish bit by bit.
		int gap = (v1 << VECTOR_SHIFT) - idx;
		idx += (gap + factor - 1) / factor * factor;
		return markEach(data, factor, idx, limit);
	}

	// Sets every bit from `from` (a multiple of 8) up to `to` to the bit `period` places
	// earlier, in order, so the pattern of the seed repeats. Whole bytes: the bits past `to`
	// in the last byte are past the sieve's end and never read.
	static void copyPattern(byte[] data, int from, int to, int period) {
		if (period <= 1 || from >= to) {
			return;
		}
		int b = from >> 3;
		int bEnd = (to + 7) >> 3;
		int back = (period + 7) >> 3; // source byte = b - back, shifted right by `shift`
		int shift = -period & 7;
		if (back < 2) {
			for (int i = from; i < to; i++) {
				if ((data[(i - period) >> 3] & (1 << ((i - period) & 7))) != 0) {
					data[i >> 3] |= (byte) (1 << (i & 7));
				}
			}
			return;
		}
		if (back > VECTOR_BYTES) {
			// Each 64-bit lane: the long at the source byte shifted right, with the long one
			// byte later shifted left filling the top. Both read bits already final.
			for (int vEnd = bEnd - VECTOR_BYTES; b <= vEnd; b += VECTOR_BYTES) {
				LongVector lo = ByteVector.fromArray(SPECIES, data, b - back).reinterpretAsLongs();
				LongVector hi = ByteVector.fromArray(SPECIES, data, b - back + 1).reinterpretAsLongs();
				lo.lanewise(VectorOperators.LSHR, shift)
						.or(hi.lanewise(VectorOperators.LSHL, 8 - shift))
						.reinterpretAsBytes()
						.intoArray(data, b);
			}
		}
		for (; b < bEnd; b++) {
			data[b] = (byte) (((data[b - back] & 0xFF) >>> shift) | (data[b - back + 1] << (8 - shift)));
		}
	}

	// Large factors: the "extreme" loop, then the rest one at a time.
	private int markLarge(byte[] data, int factor, int idx, int limit) {
		idx = unchecked
				? PrimeSieveHybridUnsafe.markEights(data, factor, idx, limit)
				: markEights(data, factor, idx, limit);
		return markEach(data, factor, idx, limit);
	}

	// Eight multiples of p in a row span exactly p bytes, so one round sets one bit in
	// each of eight bytes at fixed offsets. Runs while all eight fall below limit and
	// returns the next index.
	static int markEights(byte[] data, int p, int idx, int limit) {
		int r = idx & 7;
		int o1 = (r + p) >> 3;
		int o2 = (r + 2 * p) >> 3;
		int o3 = (r + 3 * p) >> 3;
		int o4 = (r + 4 * p) >> 3;
		int o5 = (r + 5 * p) >> 3;
		int o6 = (r + 6 * p) >> 3;
		int o7 = (r + 7 * p) >> 3;
		byte m0 = (byte) (1 << r);
		byte m1 = (byte) (1 << ((r + p) & 7));
		byte m2 = (byte) (1 << ((r + 2 * p) & 7));
		byte m3 = (byte) (1 << ((r + 3 * p) & 7));
		byte m4 = (byte) (1 << ((r + 4 * p) & 7));
		byte m5 = (byte) (1 << ((r + 5 * p) & 7));
		byte m6 = (byte) (1 << ((r + 6 * p) & 7));
		byte m7 = (byte) (1 << ((r + 7 * p) & 7));
		int i = idx >> 3;
		int end = (limit >> 3) - o7;
		// Sixteen marks per round: the next eight sit p bytes further with the same bits.
		for (; i < end - p; i += 2 * p) {
			data[i] |= m0;
			data[i + o1] |= m1;
			data[i + o2] |= m2;
			data[i + o3] |= m3;
			data[i + o4] |= m4;
			data[i + o5] |= m5;
			data[i + o6] |= m6;
			data[i + o7] |= m7;
			int j = i + p;
			data[j] |= m0;
			data[j + o1] |= m1;
			data[j + o2] |= m2;
			data[j + o3] |= m3;
			data[j + o4] |= m4;
			data[j + o5] |= m5;
			data[j + o6] |= m6;
			data[j + o7] |= m7;
		}
		if (i < end) {
			data[i] |= m0;
			data[i + o1] |= m1;
			data[i + o2] |= m2;
			data[i + o3] |= m3;
			data[i + o4] |= m4;
			data[i + o5] |= m5;
			data[i + o6] |= m6;
			data[i + o7] |= m7;
			i += p;
		}
		return i << 3 | r;
	}

	static int markEach(byte[] data, int factor, int idx, int limit) {
		for (; idx < limit; idx += factor) {
			data[idx >> 3] |= (byte) (1 << (idx & 7));
		}
		return idx;
	}

	// For odd numbers only, like the other sieves here. 1 reads as prime and stands in for 2.
	public boolean getBit(int index) {
		int i = index >> 1;
		return (data[i >> 3] & (1 << (i & 7))) == 0;
	}

	public void clearBits(int factor) {
		markEach(data, factor, factor * factor >> 1, halfLimit);
	}

	public int countPrimes() {
		if (sieveSize < 2) {
			return 0;
		}
		int composites = 0;
		int full = halfLimit >> 3;
		for (int i = 0; i < full; i++) {
			composites += Integer.bitCount(data[i] & 0xFF);
		}
		int rest = halfLimit & 7;
		if (rest != 0) {
			composites += Integer.bitCount(data[full] & ((1 << rest) - 1));
		}
		// 1 is counted but is not prime, 2 is prime but not counted. They cancel out.
		return halfLimit - composites;
	}

	public void printResults(double duration, int passes, SieveArgs args) {
		if (!args.isWarmup) {
			validateResults();
			System.out.printf(Locale.ROOT, "pbednarcik-%s%s;%d;%f;%d;algorithm=%s,faithful=yes,bits=%d\n",
					toString(), args.postfix, passes, duration, args.getThreads(), type, bits);
		}
	}

	public String toString() {
		return "hybrid" + (unchecked ? "-unsafe" : "") + (segmented ? "-segmented" : "");
	}

	public static void main(String[] args) throws InterruptedException {
		boolean segmented = Arrays.asList(args).contains("-segmented");
		boolean unchecked = Arrays.asList(args).contains("-unsafe");
		PrimeSieveBase.run(() -> new PrimeSieveHybrid(1000000, segmented, unchecked), args);
	}
}
