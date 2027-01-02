using System;
using System.Collections.Generic;
using System.Numerics;
using System.Runtime.CompilerServices;
using System.Runtime.InteropServices;
using System.Runtime.Intrinsics;

namespace PrimeSieveCS;

readonly struct SieveHybridRunner : ISieveRunner
{
    public ISieve RunSieve(uint sieveSize) => new SieveHybrid((int)sieveSize).RunSieve();
}

readonly struct SieveHybridSegmentedRunner : ISieveRunner
{
    public ISieve RunSieve(uint sieveSize) => new SieveHybrid((int)sieveSize).RunSieveSegmented(32 * 1024);
}

// Sieve of Eratosthenes over the odd numbers. Bit i is the number 2i+1 and a set bit
// means composite, so a new buffer starts with everything prime.
//
// RunSieve is the base algorithm: every factor marks the whole buffer before the next
// one is searched. RunSieveSegmented does the same marking one L1-sized segment at a
// time, which makes it a segmented sieve and "other".
//
// SkipLocalsInit: the stack buffers below are written before they are read, so the
// runtime need not zero them; the segmented run's mask store alone is 64 KB.
[SkipLocalsInit]
public sealed class SieveHybrid : ISieve
{
    static SieveHybrid()
    {
        // The same buffer is read as bytes, 64-bit words and vectors.
        if (!BitConverter.IsLittleEndian)
            throw new PlatformNotSupportedException("The sieve assumes a little-endian machine.");
    }

    // Factors up to this are marked with vectors. A vector sweep costs about the same for
    // every factor, and the other loops get cheaper as the factor grows. With 512-bit
    // vectors they met near 199 on a Ryzen 9 9950X, and a pass took the same time with
    // this anywhere from 151 to 199. With 256-bit vectors 151 was no faster than 95.
    public static int DefaultVectorDenseMax => Vector512.IsHardwareAccelerated ? 173 : 95;

    // Room for the vector masks of the segmented run, in words. A factor gets a mask
    // only while there is room left, so nothing here depends on which factors turn up.
    // 512-bit masks are twice as long, so they get twice the room.
    static int MaskWords => Vector512.IsHardwareAccelerated ? 8192 : 4096;

    // The masks of one factor are `factor` vectors of the widest accelerated size.
    static int MaskLength(int factor) => Vector512.IsHardwareAccelerated ? 8 * factor : 4 * factor;

    private readonly int _sieveSize;
    private readonly int _halfLimit; // how many odd numbers: 1, 3, 5, ... up to sieveSize
    private readonly int _vectorMax; // 0 = no vectors
    private readonly byte[] _bits;
    private readonly int _offset; // the sieve is the _length bytes of _bits from here
    private readonly int _length;
    private bool _segmented;

    public SieveHybrid(int size) : this(size, DefaultVectorDenseMax)
    {
    }

    public SieveHybrid(int size, int vectorDenseMax)
    {
        ArgumentOutOfRangeException.ThrowIfNegative(size);
        ArgumentOutOfRangeException.ThrowIfNegative(vectorDenseMax);
        _sieveSize = size;
        _vectorMax = Vector128.IsHardwareAccelerated ? vectorDenseMax : 0;
        _halfLimit = (int)(((long)size + 1) / 2);
        // Rounded up to whole 512-bit vectors, so the last one can be OR-ed whole. The bits above
        // the limit are never read as numbers.
        _length = (int)(((long)_halfLimit + 511) >> 9 << 6);
        // An array can start at any multiple of 8 bytes, and off a cache line every 512-bit
        // store of the marking is split over two. With 63 bytes to spare the sieve can start on
        // a line. If the GC moves the array later, only the speed is lost.
        _bits = new byte[_length + 63];
        nint address = Unsafe.ByteOffset(ref Unsafe.NullRef<byte>(), ref MemoryMarshal.GetArrayDataReference(_bits));
        _offset = (int)(-address & 63);
    }

    public uint SieveSize => (uint)_sieveSize;

    public string Name => _segmented ? "pbednarcik-hybrid-segmented" : "pbednarcik-hybrid";

    public string Algorithm => _segmented ? "other" : "base";

    public SieveHybrid RunSieve()
    {
        Span<byte> bytes = _bits.AsSpan(_offset, _length);
        var words = MemoryMarshal.Cast<byte, ulong>(bytes);
        int limit = _halfLimit;
        if (limit < 2)
            return this; // no odd candidate above 1

        for (int h = 1; ; h++)
        {
            // Next factor: the first bit that is still clear.
            while ((bytes[h >> 3] & (1 << (h & 7))) != 0)
                h++;

            int factor = 2 * h + 1;
            int start = 2 * h * (h + 1); // index of factor * factor
            if (start >= limit)
                break;

            if (factor > _vectorMax)
                MarkScalar(bytes, words, factor, start, limit);
            else if (factor > 64 && HasComputedMasks)
                MarkDenseComputed512(bytes, words, factor, start, _length * 8);
            else
                MarkDenseVector(bytes, words, factor, start, _length * 8);
        }
        return this;
    }

    // The same marking, one segment at a time so it stays in L1. In each segment the
    // factors found so far carry on from where they stopped, then the search goes on.
    // A candidate is only tested after every smaller factor has marked its segment.
    public SieveHybrid RunSieveSegmented(int segmentBytes)
    {
        ArgumentOutOfRangeException.ThrowIfLessThan(segmentBytes, 1);
        _segmented = true;
        Span<byte> bytes = _bits.AsSpan(_offset, _length);
        var words = MemoryMarshal.Cast<byte, ulong>(bytes);
        int limit = _halfLimit;
        if (limit < 2)
            return this;

        // Factors are odd and at most sqrt(size).
        int maxFactors = (int)(Math.Sqrt(_sieveSize) / 2) + 2;
        var factors = maxFactors <= 1024 ? stackalloc int[maxFactors] : new int[maxFactors];
        var next = maxFactors <= 1024 ? stackalloc int[maxFactors] : new int[maxFactors];
        int found = 0;
        int h = 1; // next candidate to check
        bool searching = true;
        int segmentBits = (int)Math.Min((long)segmentBytes * 8, int.MaxValue);

        // The vector masks are built once per pass, when the factor is found, and kept
        // here for the later segments. The factors with a mask come first.
        Span<ulong> maskBuffer = _vectorMax > 0 ? stackalloc ulong[MaskWords + 7] : Span<ulong>.Empty;
        Span<ulong> maskStore = AlignToCacheLine(maskBuffer);
        Span<int> maskAt = maxFactors <= 1024 ? stackalloc int[maxFactors] : new int[maxFactors];
        int maskUsed = 0;
        int vectorCount = 0;
        // Then the factors the computed masks take, then the rest.
        int computedEnd = 0;

        // The first factors found share one pattern. Each marks only the seed, the first
        // SeedBits bits, while the product of their periods stays within PatternBits;
        // the first factor that would break either bound closes the group, and the seed's
        // last `period` bits are then copied over the rest of the buffer before any other
        // factor marks. Which factors join depends only on the order they are found in.
        int seedEnd = (int)Math.Min(SeedBits, limit);
        int period = 1;
        bool grouping = true;

        for (long segmentStart = 0; segmentStart < limit; segmentStart += segmentBits)
        {
            int end = (int)Math.Min(segmentStart + segmentBits, limit);
            int vectorEnd = end == limit ? _length * 8 : end; // whole vectors at the end of the buffer

            for (int f = 0; f < vectorCount; f++)
                next[f] = MarkDenseVector(bytes, words, factors[f], next[f], vectorEnd, maskStore.Slice(maskAt[f], MaskLength(factors[f])));
            for (int f = vectorCount; f < computedEnd; f++)
                next[f] = MarkDenseComputed512(bytes, words, factors[f], next[f], vectorEnd);
            for (int f = Math.Max(vectorCount, computedEnd); f < found; f++)
                next[f] = MarkScalar(bytes, words, factors[f], next[f], end);

            while (searching)
            {
                // While the group is open only the seed is marked, so the search stops there.
                int stop = grouping && seedEnd < end ? seedEnd : end;
                while (h < stop && (bytes[h >> 3] & (1 << (h & 7))) != 0)
                    h++;
                if (h >= stop)
                {
                    if (stop < end)
                    {
                        grouping = CloseGroup(words, period, seedEnd, limit);
                        continue;
                    }
                    break; // the search continues in the next segment
                }

                int factor = 2 * h + 1;
                int start = 2 * h * (h + 1);
                if (start >= limit)
                {
                    searching = false;
                    if (grouping)
                        grouping = CloseGroup(words, period, seedEnd, limit);
                    break;
                }
                if (grouping)
                {
                    long joined = (long)period * factor;
                    if (joined <= PatternBits && start + joined <= seedEnd)
                    {
                        // A member: it marks the seed only, the copy does the rest.
                        if (factor <= _vectorMax)
                            MarkDenseVector(bytes, words, factor, start, seedEnd);
                        else
                            MarkScalar(bytes, words, factor, start, seedEnd);
                        period = (int)joined;
                        h++;
                        continue;
                    }
                    grouping = CloseGroup(words, period, seedEnd, limit);
                }
                factors[found] = factor;
                if (factor <= _vectorMax && maskUsed + MaskLength(factor) <= maskStore.Length)
                {
                    Span<ulong> masks = maskStore.Slice(maskUsed, MaskLength(factor));
                    BuildMasks(masks, factor);
                    maskAt[vectorCount++] = maskUsed;
                    maskUsed += MaskLength(factor);
                    next[found] = MarkDenseVector(bytes, words, factor, start, vectorEnd, masks);
                }
                else if (factor <= _vectorMax && factor > 64 && HasComputedMasks)
                {
                    next[found] = MarkDenseComputed512(bytes, words, factor, start, vectorEnd);
                    computedEnd = found + 1;
                }
                else
                {
                    next[found] = MarkScalar(bytes, words, factor, start, end);
                }
                found++;
                h++;
            }
        }
        return this;
    }

    // The group pattern of the segmented run: its period at most PatternBits, built in the
    // first SeedBits bits (a multiple of 64, at least twice PatternBits).
    const int PatternBits = 1 << 14;
    const int SeedBits = (1 << 14) + 1024;

    // Copies the group's pattern from the seed over the rest of the buffer: bit i becomes
    // bit i - period, for every i from seedEnd to the limit. Every member started marking
    // at or before seedEnd - period, so the seed's last period bits are the full pattern.
    // Returns false: the group is closed.
    static bool CloseGroup(Span<ulong> words, int period, int seedEnd, int limit)
    {
        if (period == 1 || seedEnd >= limit)
            return false;
        int w = seedEnd >> 6;                  // seedEnd is a multiple of 64 here
        int wEnd = (int)(((long)limit + 63) >> 6);
        int back = period >> 6;                 // whole words back
        int s = period & 63;                    // and bits
        if (s == 0)
        {
            for (; w < wEnd; w++)
                words[w] = words[w - back];
            return false;
        }
        // word w = bits 64w - period ..: the high part of word w - back - 1, the low of w - back
        int rs = 64 - s;
        if (Vector512.IsHardwareAccelerated && back >= 9)
        {
            // Sources lie at least 9 words back, so a vector never reads what it writes.
            Span<ulong> span = words.Slice(0, wEnd);
            ref ulong at = ref MemoryMarshal.GetReference(span);
            for (; w + 8 <= wEnd; w += 8)
            {
                var lo = Vector512.LoadUnsafe(ref at, (nuint)(w - back - 1));
                var hi = Vector512.LoadUnsafe(ref at, (nuint)(w - back));
                (Vector512.ShiftRightLogical(lo, rs) | Vector512.ShiftLeft(hi, s)).StoreUnsafe(ref at, (nuint)w);
            }
        }
        for (; w < wEnd; w++)
            words[w] = (words[w - back - 1] >> rs) | (words[w - back] << s);
        return false;
    }

    // The stack buffer can start at any multiple of 8 bytes. Skipping to a cache line
    // keeps every vector of a mask in one line.
    static Span<ulong> AlignToCacheLine(Span<ulong> buffer)
    {
        if (buffer.Length < 8)
            return buffer;
        nint address = Unsafe.ByteOffset(ref Unsafe.NullRef<ulong>(), ref MemoryMarshal.GetReference(buffer));
        return buffer.Slice((int)(-address >> 3) & 7);
    }

    static int MarkScalar(Span<byte> bytes, Span<ulong> words, int factor, int idx, int limit)
    {
        if (factor <= Markers.DenseMax)
            return MarkDense(bytes, words, factor, idx, limit);
        return MarkSparse(bytes, factor, idx, limit);
    }

    // The masks of one factor: `factor` vectors, MaskLength(factor) words. The pattern
    // repeats every `factor` words, so mark the first `factor` words bit by bit and copy
    // them, doubling. Marking all of it bit by bit was three times slower.
    internal static void BuildMasks(Span<ulong> maskWords, int factor)
    {
        maskWords.Slice(0, factor).Clear();
        for (int j = factor >> 1; j < 64 * factor; j += factor)
            maskWords[j >> 6] |= 1UL << (j & 63);
        for (int have = factor; have < maskWords.Length; have *= 2)
            maskWords.Slice(0, Math.Min(have, maskWords.Length - have)).CopyTo(maskWords.Slice(have));
    }

    // The masks of the factor are built here, on the stack, each time it is marked.
    internal static int MarkDenseVector(Span<byte> bytes, Span<ulong> words, int factor, int idx, int limit)
    {
        Span<ulong> maskWords = AlignToCacheLine(stackalloc ulong[MaskLength(factor) + 7]).Slice(0, MaskLength(factor));
        BuildMasks(maskWords, factor);
        return MarkDenseVector(bytes, words, factor, idx, limit, maskWords);
    }

    // 512-bit vectors where the CPU has them (AVX-512), else 256-bit (AVX2), else 128-bit
    // (arm64). On a Ryzen 9 9950X the 512-bit loop OR-ed 32 KB in L1 at 1.6 to 2.1 times
    // the bytes per second of the 256-bit one.
    static int MarkDenseVector(Span<byte> bytes, Span<ulong> words, int factor, int idx, int limit, Span<ulong> maskWords)
    {
        if (Vector512.IsHardwareAccelerated)
            return MarkDenseVector512(bytes, words, factor, idx, limit, maskWords);
        return Vector256.IsHardwareAccelerated
            ? MarkDenseVector256(bytes, words, factor, idx, limit, maskWords)
            : MarkDenseVector128(bytes, words, factor, idx, limit, maskWords);
    }

    // The same as the 256-bit loop below, with vectors half as wide. The masks are the
    // same words, so the pattern simply repeats after `factor` of these vectors too.
    internal static int MarkDenseVector128(Span<byte> bytes, Span<ulong> words, int factor, int idx, int limit, Span<ulong> maskWords)
    {
        int v0 = idx >> 7;
        int v1 = limit >> 7;
        if (v0 >= v1)
            return MarkEach(bytes, factor, idx, limit);
        if ((idx & 127) >= factor)
        {
            MarkFirst(words, factor, idx, 2, maskWords);
            v0++;
        }

        var masks = MemoryMarshal.Cast<ulong, Vector128<ulong>>(maskWords.Slice(0, 2 * factor));
        var vectors = MemoryMarshal.Cast<ulong, Vector128<ulong>>(words);

        int v = v0;
        int r = v0 % factor;
        if (r != 0)
        {
            int stop = Math.Min(v1, v + factor - r);
            for (; v < stop; v++, r++)
                vectors[v] |= masks[r];
        }
        for (; v + factor <= v1; v += factor)
        {
            Span<Vector128<ulong>> run = vectors.Slice(v, masks.Length);
            for (int i = 0; i < masks.Length; i++)
                run[i] |= masks[i];
        }
        for (r = 0; v < v1; v++, r++)
            vectors[v] |= masks[r];

        int gap = (v1 << 7) - idx;
        idx += (gap + factor - 1) / factor * factor;
        return MarkEach(bytes, factor, idx, limit);
    }

    // Small factors, 256 bits per store. The multiples repeat every `factor` vectors,
    // so vector v gets mask number v % factor.
    internal static int MarkDenseVector256(Span<byte> bytes, Span<ulong> words, int factor, int idx, int limit, Span<ulong> maskWords)
    {
        int v0 = idx >> 8;         // the vector that holds idx
        int v1 = limit >> 8;       // end of the whole vectors below limit
        if (v0 >= v1)
            return MarkEach(bytes, factor, idx, limit);
        if ((idx & 255) >= factor)
        {
            MarkFirst(words, factor, idx, 4, maskWords);
            v0++;
        }

        var masks = MemoryMarshal.Cast<ulong, Vector256<ulong>>(maskWords);
        var vectors = MemoryMarshal.Cast<ulong, Vector256<ulong>>(words);

        int v = v0;
        int r = v0 % factor;
        if (r != 0)
        {
            int stop = Math.Min(v1, v + factor - r);
            for (; v < stop; v++, r++)
                vectors[v] |= masks[r];
        }
        for (; v + factor <= v1; v += factor)
        {
            Span<Vector256<ulong>> run = vectors.Slice(v, masks.Length);
            for (int i = 0; i < masks.Length; i++)
                run[i] |= masks[i];
        }
        for (r = 0; v < v1; v++, r++)
            vectors[v] |= masks[r];

        // Skip to the first multiple after the vectors and finish bit by bit.
        int gap = (v1 << 8) - idx;
        idx += (gap + factor - 1) / factor * factor;
        return MarkEach(bytes, factor, idx, limit);
    }

    // The 256-bit loop with 512-bit vectors, two to an iteration (the JIT does not unroll).
    // Where no multiple lies below idx in its vector, as at the start of every later
    // segment, that vector is OR-ed whole and needs no MarkFirst.
    internal static int MarkDenseVector512(Span<byte> bytes, Span<ulong> words, int factor, int idx, int limit, Span<ulong> maskWords)
    {
        int v0 = idx >> 9;
        int v1 = limit >> 9;
        if (v0 >= v1)
            return MarkEach(bytes, factor, idx, limit);
        if ((idx & 511) >= factor)
        {
            MarkFirst(words, factor, idx, 8, maskWords);
            v0++;
        }

        var masks = MemoryMarshal.Cast<ulong, Vector512<ulong>>(maskWords);
        var vectors = MemoryMarshal.Cast<ulong, Vector512<ulong>>(words);

        int v = v0;
        int r = v0 % factor;
        if (r != 0)
        {
            int stop = Math.Min(v1, v + factor - r);
            for (; v < stop; v++, r++)
                vectors[v] |= masks[r];
        }
        ref Vector512<ulong> m = ref MemoryMarshal.GetReference(masks);
        nint pairs = masks.Length & ~1;
        for (; v + factor <= v1; v += factor)
        {
            // One range check per run; the loop below stays inside it.
            ref Vector512<ulong> d = ref MemoryMarshal.GetReference(vectors.Slice(v, masks.Length));
            nint i = 0;
            for (; i < pairs; i += 2)
            {
                Unsafe.Add(ref d, i) |= Unsafe.Add(ref m, i);
                Unsafe.Add(ref d, i + 1) |= Unsafe.Add(ref m, i + 1);
            }
            if (i < masks.Length)
                Unsafe.Add(ref d, i) |= Unsafe.Add(ref m, i);
        }
        for (r = 0; v < v1; v++, r++)
            vectors[v] |= masks[r];

        int gap = (v1 << 9) - idx;
        idx += (gap + factor - 1) / factor * factor;
        return MarkEach(bytes, factor, idx, limit);
    }

    static bool HasComputedMasks => System.Runtime.Intrinsics.X86.Avx512F.IsSupported && Vector512.IsHardwareAccelerated;

    // Factors above 64 with AVX-512, without a table of masks. A 64-bit lane then holds at
    // most one multiple, so the mask of a vector is 1 shifted left, in each lane, by the
    // distance from the lane's first bit to its next multiple; a distance of 64 or more
    // shifts the bit out and leaves the lane empty. From one vector to the next every
    // distance drops by 512, modulo the factor. Four chains of distances, one for every
    // fourth vector each, so that a step does not wait for the step before it.
    internal static int MarkDenseComputed512(Span<byte> bytes, Span<ulong> words, int factor, int idx, int limit)
    {
        int v0 = idx >> 9;
        int v1 = limit >> 9;
        if (v0 >= v1)
            return MarkEach(bytes, factor, idx, limit);

        // idx is a multiple, so the distances of vector v0 follow from it.
        Span<ulong> lanes = stackalloc ulong[8];
        for (int i = 0; i < 8; i++)
        {
            int distance = (idx - (v0 << 9) - 64 * i) % factor;
            lanes[i] = (ulong)(distance < 0 ? distance + factor : distance);
        }
        uint p = (uint)factor;
        Vector512<ulong> one = Vector512<ulong>.One;
        // A step: the distance minus the step, or plus the factor where that went below zero.
        // Of the two candidates the wrapped one is huge, so the unsigned minimum is the right one.
        Vector512<ulong> down1 = Vector512.Create((ulong)(512 % p));
        Vector512<ulong> up1 = Vector512.Create((ulong)(p - 512 % p));
        Vector512<ulong> down = Vector512.Create((ulong)(2048 % p));
        Vector512<ulong> up = Vector512.Create((ulong)(p - 2048 % p));
        Vector512<ulong> a = Vector512.Create<ulong>(lanes);

        int v = v0;
        if ((idx & 511) >= factor)
        {
            // Multiples lie below idx in the first vector: its words from idx on, without
            // the bits below idx.
            Span<ulong> m = stackalloc ulong[8];
            System.Runtime.Intrinsics.X86.Avx512F.ShiftLeftLogicalVariable(one, a).CopyTo(m);
            int w = idx >> 6;
            words[w] |= m[w & 7] & (ulong.MaxValue << (idx & 63));
            while ((++w & 7) != 0)
                words[w] |= m[w & 7];
            v++;
            a = Vector512.Min(a - down1, a + up1);
        }
        Vector512<ulong> b = Vector512.Min(a - down1, a + up1);
        Vector512<ulong> c = Vector512.Min(b - down1, b + up1);
        Vector512<ulong> e = Vector512.Min(c - down1, c + up1);

        // One range check for the run; the loop below stays inside it.
        Span<Vector512<ulong>> run = MemoryMarshal.Cast<ulong, Vector512<ulong>>(words).Slice(v, v1 - v);
        ref Vector512<ulong> d = ref MemoryMarshal.GetReference(run);
        nint fours = run.Length & ~3;
        nint k = 0;
        for (; k < fours; k += 4)
        {
            Unsafe.Add(ref d, k) |= System.Runtime.Intrinsics.X86.Avx512F.ShiftLeftLogicalVariable(one, a);
            Unsafe.Add(ref d, k + 1) |= System.Runtime.Intrinsics.X86.Avx512F.ShiftLeftLogicalVariable(one, b);
            Unsafe.Add(ref d, k + 2) |= System.Runtime.Intrinsics.X86.Avx512F.ShiftLeftLogicalVariable(one, c);
            Unsafe.Add(ref d, k + 3) |= System.Runtime.Intrinsics.X86.Avx512F.ShiftLeftLogicalVariable(one, e);
            a = Vector512.Min(a - down, a + up);
            b = Vector512.Min(b - down, b + up);
            c = Vector512.Min(c - down, c + up);
            e = Vector512.Min(e - down, e + up);
        }
        if (k < run.Length)
            Unsafe.Add(ref d, k) |= System.Runtime.Intrinsics.X86.Avx512F.ShiftLeftLogicalVariable(one, a);
        if (k + 1 < run.Length)
            Unsafe.Add(ref d, k + 1) |= System.Runtime.Intrinsics.X86.Avx512F.ShiftLeftLogicalVariable(one, b);
        if (k + 2 < run.Length)
            Unsafe.Add(ref d, k + 2) |= System.Runtime.Intrinsics.X86.Avx512F.ShiftLeftLogicalVariable(one, c);

        int gap = (v1 << 9) - idx;
        idx += (gap + factor - 1) / factor * factor;
        return MarkEach(bytes, factor, idx, limit);
    }

    // Medium factors: whole blocks of `factor` words, 64 multiples each. Like all the
    // Mark methods it returns the index of the next multiple.
    static int MarkDense(Span<byte> bytes, Span<ulong> words, int factor, int idx, int limit)
    {
        int blockBits = factor << 6;
        int k0 = (idx + blockBits - 1) / blockBits;
        int k1 = limit / blockBits;
        if (k0 < k1)
        {
            idx = MarkEach(bytes, factor, idx, k0 * blockBits);
            Markers.DenseBlocks(factor, words, k0, k1);
            idx = k1 * blockBits + (factor >> 1); // first multiple of the next block
        }
        return MarkEach(bytes, factor, idx, limit);
    }

    static int MarkSparse(Span<byte> bytes, int factor, int idx, int limit)
    {
        idx = Markers.Sparse(factor, bytes, idx, limit);
        return MarkEach(bytes, factor, idx, limit);
    }

    // The first vector of a marking loop, when multiples lie below idx in it: its words from
    // idx on, without the bits below idx. The pattern repeats every `factor` words.
    static void MarkFirst(Span<ulong> words, int factor, int idx, int vectorWords, Span<ulong> maskWords)
    {
        int w = idx >> 6;
        int m = w % factor;
        words[w] |= maskWords[m] & (ulong.MaxValue << (idx & 63));
        while ((++w & (vectorWords - 1)) != 0)
            words[w] |= maskWords[++m];
    }

    static int MarkEach(Span<byte> bytes, int factor, int idx, int limit)
    {
        for (; idx < limit; idx += factor)
            bytes[idx >> 3] |= (byte)(1 << (idx & 7));
        return idx;
    }

    public bool IsPrime(int n)
    {
        if (n < 2 || n > _sieveSize)
            return false;
        if ((n & 1) == 0)
            return n == 2;
        int i = n >> 1;
        return (_bits[_offset + (i >> 3)] & (1 << (i & 7))) == 0;
    }

    public IEnumerable<uint> EnumeratePrimes()
    {
        if (_sieveSize >= 2)
            yield return 2;
        for (int i = 1; i < _halfLimit; i++)
            if ((_bits[_offset + (i >> 3)] & (1 << (i & 7))) == 0)
                yield return (uint)(2 * i + 1);
    }

    public int CountPrimes()
    {
        if (_sieveSize < 2)
            return 0;

        ReadOnlySpan<ulong> words = MemoryMarshal.Cast<byte, ulong>(_bits.AsSpan(_offset, _length));
        int composites = 0;
        int full = _halfLimit >> 6;

        for (int w = 0; w < full; w++)
            composites += BitOperations.PopCount(words[w]);

        int rest = _halfLimit & 63;
        if (rest != 0)
            composites += BitOperations.PopCount(words[full] & ((1UL << rest) - 1));

        // 1 is counted but is not prime, 2 is prime but not counted. They cancel out.
        return _halfLimit - composites;
    }
}
