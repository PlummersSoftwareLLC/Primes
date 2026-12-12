import java.util.Arrays;
import java.util.Locale;

import jdk.incubator.vector.ByteVector;
import jdk.incubator.vector.VectorSpecies;

// The pbednarcik-hybrid entries. One bit per odd number in a byte[]: bit i is the number
// 2i+1 and a set bit means composite, so a new buffer starts with everything prime.
//
// Without -segmented it is the base algorithm: every factor marks the whole buffer before
// the next one is searched. With -segmented the same marking is done one L1-sized segment
// at a time, which makes it a segmented sieve and "other".
// With -unsafe the "extreme" loop goes through sun.misc.Unsafe (PrimeSieveHybridUnsafe).
public class PrimeSieveHybrid extends PrimeSieveBase {
	private static final VectorSpecies<Byte> SPECIES = ByteVector.SPECIES_256;
	private static final int SEGMENT_BYTES = 32 * 1024;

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
		// The segmented run keeps the patterns of all its vector factors, 32 * factor bytes
		// each. A factor gets one only while there is room left, so nothing here depends on
		// which factors turn up. The whole-buffer run needs one pattern at a time.
		this.maskBytes = !segmented ? 32 * vectorMax : unchecked ? 32 * 1024 : 120 * 1024;
		// Rounded up to whole 256-bit vectors.
		this.data = new byte[((halfLimit + 255) >> 8) << 5];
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

		// The vector patterns are built once per pass. The factors with a pattern come first.
		byte[] masks = new byte[maskBytes];
		int[] maskAt = new int[maxFactors];
		int vectorCount = 0;
		int maskUsed = 0;

		int found = 0;
		int h = 1; // next candidate to check
		boolean searching = true;
		int segmentBits = segmentBytes * 8;

		for (int segmentStart = 0; segmentStart < limit; segmentStart += segmentBits) {
			int end = Math.min(segmentStart + segmentBits, limit);

			for (int f = 0; f < vectorCount; f++) {
				next[f] = markVector(data, factors[f], next[f], end, masks, maskAt[f]);
			}
			for (int f = vectorCount; f < found; f++) {
				next[f] = markLarge(data, factors[f], next[f], end);
			}

			while (searching) {
				while (h < end && (data[h >> 3] & (1 << (h & 7))) != 0) {
					h++;
				}
				if (h >= end) {
					break; // the search continues in the next segment
				}
				int factor = 2 * h + 1;
				int start = 2 * h * (h + 1); // index of factor * factor
				if (start >= limit) {
					searching = false;
					break;
				}
				factors[found] = factor;
				if (factor <= vectorMax && maskUsed + 32 * factor <= masks.length) {
					buildMasks(masks, maskUsed, factor);
					maskAt[vectorCount++] = maskUsed;
					next[found] = markVector(data, factor, start, end, masks, maskUsed);
					maskUsed += 32 * factor;
				} else {
					next[found] = markLarge(data, factor, start, end);
				}
				found++;
				h++;
			}
		}
	}

	// Writes the pattern of factor into 32 * factor bytes, the first 8 * factor of them
	// zeroed: 64 marks, then two copies.
	static void buildMasks(byte[] masks, int at, int factor) {
		for (int j = factor >> 1; j < 64 * factor; j += factor) {
			masks[at + (j >> 3)] |= (byte) (1 << (j & 7));
		}
		System.arraycopy(masks, at, masks, at + 8 * factor, 8 * factor);
		System.arraycopy(masks, at, masks, at + 16 * factor, 16 * factor);
	}

	// Small factors, 256 bits at a time. The pattern repeats after `factor` vectors.
	static int markVector(byte[] data, int factor, int idx, int limit, byte[] masks, int maskAt) {
		int v0 = (idx + 255) >> 8; // first whole vector at or after idx
		int v1 = limit >> 8;       // end of the whole vectors below limit
		if (v0 >= v1) {
			return markEach(data, factor, idx, limit);
		}
		idx = markEach(data, factor, idx, v0 << 8);

		// Runs of vectors up to the end of the pattern, then start over.
		int period = factor * 32;
		int at = v0 % factor * 32;
		for (int offset = v0 * 32, stop = v1 * 32; offset < stop; at = 0) {
			int n = Math.min(period - at, stop - offset);
			int mask = maskAt + at;
			for (int i = 0; i < n; i += 32) {
				ByteVector.fromArray(SPECIES, data, offset + i)
						.or(ByteVector.fromArray(SPECIES, masks, mask + i))
						.intoArray(data, offset + i);
			}
			offset += n;
		}

		// Skip to the first multiple after the vectors and finish bit by bit.
		int gap = (v1 << 8) - idx;
		idx += (gap + factor - 1) / factor * factor;
		return markEach(data, factor, idx, limit);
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
		for (; i < end; i += p) {
			data[i] |= m0;
			data[i + o1] |= m1;
			data[i + o2] |= m2;
			data[i + o3] |= m3;
			data[i + o4] |= m4;
			data[i + o5] |= m5;
			data[i + o6] |= m6;
			data[i + o7] |= m7;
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
