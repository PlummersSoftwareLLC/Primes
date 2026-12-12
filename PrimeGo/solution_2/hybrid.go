package main

//go:generate go run ./tools/hybridgen hybrid_gen.go

import (
	"math"
	"math/bits"
	"unsafe"
)

// The pbednarcik-go-hybrid entries. They bring their own buffer, so the storage of a
// config entry is not used.
func init() {
	// The same buffer is read as bytes and as 64-bit words.
	one := uint16(1)
	if *(*byte)(unsafe.Pointer(&one)) != 1 {
		panic("the hybrid sieve assumes a little-endian machine")
	}
	sieves["hybrid"] = func(FactoryProps) SieveFunc {
		return func(size uint64, _ StorageFunc) Sieve {
			return newHybridSieve(int(size), hybridVectorMax, 0)
		}
	}
	sieves["hybrid-seg"] = func(FactoryProps) SieveFunc {
		return func(size uint64, _ StorageFunc) Sieve {
			return newHybridSieve(int(size), hybridVectorMax, hybridSegment)
		}
	}
}

// hybridSieve is a sieve of Eratosthenes over the odd numbers. Bit i is the number
// 2i+1 and a set bit means composite, so a new buffer starts with everything prime.
type hybridSieve struct {
	size      int
	halfLimit int // how many odd numbers: 1, 3, 5, ... up to size
	vectorMax int // largest factor on the vector path, 0 where the build has none
	segment   int // segment size in bytes, 0 = every factor marks the whole buffer
	words     []uint64
	bytes     []byte // the same memory as words
}

const (
	hybridVectorMax = 127
	hybridSegment   = 32 * 1024

	// Room on the stack for the vector patterns of the segmented run, in words. A
	// factor gets a pattern only while there is room left, so nothing here depends on
	// which factors turn up.
	hybridMaskWords = 7168
)

// newHybridSieve allocates the buffer for the numbers up to size. Factors up to
// vectorMax are marked with vectors.
func newHybridSieve(size, vectorMax, segmentBytes int) *hybridSieve {
	if size < 0 || segmentBytes < 0 {
		panic("negative sieve or segment size")
	}
	if !hybridVectors {
		vectorMax = 0
	}
	if vectorMax > hybridVectorMax {
		vectorMax = hybridVectorMax
	}
	half := (size + 1) / 2
	// Rounded up to whole 256-bit vectors.
	words := make([]uint64, (half+255)>>8<<2)
	s := &hybridSieve{size: size, halfLimit: half, vectorMax: vectorMax, segment: segmentBytes, words: words}
	if len(words) > 0 {
		s.bytes = unsafe.Slice((*byte)(unsafe.Pointer(&words[0])), len(words)*8)
	}
	return s
}

func (s *hybridSieve) RunSieve() {
	if s.segment == 0 {
		s.run()
	} else {
		s.runSegmented(s.segment)
	}
}

func (s *hybridSieve) CountPrimes() uint64 {
	return uint64(s.countPrimes())
}

func (s *hybridSieve) Size() uint64 {
	return uint64(s.size)
}

// hybridAlign skips to a cache line, so no vector of a pattern is split over two.
func hybridAlign(buffer []uint64) []uint64 {
	return buffer[(-uintptr(unsafe.Pointer(&buffer[0]))>>3)&7:]
}

// run is the base algorithm: every factor marks the whole buffer before the next one
// is searched.
func (s *hybridSieve) run() {
	bytes, words, limit := s.bytes, s.words, s.halfLimit
	if limit < 2 {
		return // no odd number above 1
	}
	var maskBuf [4*hybridVectorMax + 7]uint64
	masks := hybridAlign(maskBuf[:])
	for h := 1; ; h++ {
		// Next factor: the first bit that is still clear.
		for bytes[h>>3]&(1<<(h&7)) != 0 {
			h++
		}
		factor := 2*h + 1
		start := 2 * h * (h + 1) // index of factor * factor
		if start >= limit {
			break
		}
		if factor <= s.vectorMax {
			for i := 0; i < factor; i++ {
				masks[i] = 0
			}
			hybridBuildMasks(masks, factor)
			hybridMarkVector(bytes, words, factor, start, limit, masks)
		} else {
			hybridMark(bytes, words, factor, start, limit)
		}
	}
}

// runSegmented does the same marking one segment at a time so it stays in L1. In each
// segment the factors found so far carry on from where they stopped, then the search
// for new ones goes on. By then every smaller factor has marked the segment.
func (s *hybridSieve) runSegmented(segmentBytes int) {
	bytes, words, limit := s.bytes, s.words, s.halfLimit
	if limit < 2 {
		return
	}

	// Room for every prime up to sqrt(size): pi(x) < 1.26 x / ln x.
	root := math.Sqrt(float64(s.size))
	maxFactors := int(1.26*root/math.Log(root+2)) + 8
	var factorBuf, nextBuf [256]int
	factors, next := factorBuf[:], nextBuf[:]
	if maxFactors > len(factorBuf) {
		factors, next = make([]int, maxFactors), make([]int, maxFactors)
	}
	// The vector patterns are built once per pass, 4 * factor words each. The factors
	// with a pattern come first.
	cutoff := s.vectorMax
	var maskBuf [hybridMaskWords + 7]uint64
	var maskAt [64]int
	masks := hybridAlign(maskBuf[:])
	vectorCount, maskUsed := 0, 0

	found := 0
	h := 1 // next candidate to check
	searching := true
	segmentBits := segmentBytes * 8

	for segmentStart := 0; segmentStart < limit; segmentStart += segmentBits {
		end := segmentStart + segmentBits
		if end > limit {
			end = limit
		}

		for f := 0; f < vectorCount; f++ {
			next[f] = hybridMarkVector(bytes, words, factors[f], next[f], end, masks[maskAt[f]:])
		}
		for f := vectorCount; f < found; f++ {
			next[f] = hybridMark(bytes, words, factors[f], next[f], end)
		}

		for searching {
			for h < end && bytes[h>>3]&(1<<(h&7)) != 0 {
				h++
			}
			if h >= end {
				break // the search continues in the next segment
			}
			factor := 2*h + 1
			start := 2 * h * (h + 1)
			if start >= limit {
				searching = false
				break
			}
			factors[found] = factor
			if factor <= cutoff && vectorCount < len(maskAt) && maskUsed+4*factor <= len(masks) {
				maskAt[vectorCount] = maskUsed
				hybridBuildMasks(masks[maskUsed:], factor)
				maskUsed += 4 * factor
				next[found] = hybridMarkVector(bytes, words, factor, start, end, masks[maskAt[vectorCount]:])
				vectorCount++
			} else {
				next[found] = hybridMark(bytes, words, factor, start, end)
			}
			found++
			h++
		}
	}
}

// hybridBuildMasks writes the pattern of factor into 4 * factor words, the first
// `factor` of them zeroed: 64 marks, then two copies.
func hybridBuildMasks(masks []uint64, factor int) {
	for j := factor >> 1; j < 64*factor; j += factor {
		masks[j>>6] |= 1 << (j & 63)
	}
	copy(masks[factor:], masks[:factor])
	copy(masks[2*factor:], masks[:2*factor])
}

// hybridMark sets the multiples of factor from idx up to limit and returns the index
// of the next multiple.
func hybridMark(bytes []byte, words []uint64, factor, idx, limit int) int {
	if factor <= hybridDenseMax {
		return hybridMarkDense(bytes, words, factor, idx, limit)
	}
	idx = hybridSparse(factor, bytes, idx, limit)
	return hybridMarkEach(bytes, factor, idx, limit)
}

// hybridMarkDense is the word loop for small factors: whole blocks of `factor` words
// with 64 multiples each, and the rest bit by bit.
func hybridMarkDense(bytes []byte, words []uint64, factor, idx, limit int) int {
	blockBits := factor << 6
	k0 := (idx + blockBits - 1) / blockBits
	k1 := limit / blockBits
	if k0 < k1 {
		hybridMarkEach(bytes, factor, idx, k0*blockBits)
		hybridDenseBlocks(factor, words, k0, k1)
		idx = k1*blockBits + factor>>1 // first multiple of the next block
	}
	return hybridMarkEach(bytes, factor, idx, limit)
}

// hybridMarkEach marks one multiple at a time.
func hybridMarkEach(bytes []byte, factor, idx, limit int) int {
	for ; idx < limit; idx += factor {
		bytes[idx>>3] |= 1 << (idx & 7)
	}
	return idx
}

// isPrime is only valid after the sieve has run.
func (s *hybridSieve) isPrime(n int) bool {
	if n < 2 || n > s.size {
		return false
	}
	if n&1 == 0 {
		return n == 2
	}
	i := n >> 1
	return s.bytes[i>>3]&(1<<(i&7)) == 0
}

// countPrimes counts the primes up to size.
func (s *hybridSieve) countPrimes() int {
	if s.size < 2 {
		return 0
	}
	composites := 0
	full := s.halfLimit >> 6
	for _, word := range s.words[:full] {
		composites += bits.OnesCount64(word)
	}
	if rest := s.halfLimit & 63; rest != 0 {
		composites += bits.OnesCount64(s.words[full] & (1<<rest - 1))
	}
	// 1 is counted but is not prime, 2 is prime but not counted. They cancel out.
	return s.halfLimit - composites
}
