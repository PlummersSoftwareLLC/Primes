#lang racket/base

;; Sieve of Eratosthenes: base algorithm, single-threaded, one bit per odd number.
;; Candidates are packed into 32-bit words. Factors below 32 are cleared with
;; repeating word masks; larger factors use an unrolled marking loop.

(require racket/fixnum
         racket/format
         racket/unsafe/ops)

(provide make-sieve
         run-sieve!
         sieve-prime?
         sieve-count
         sieve-buffer-length
         benchmark
         result-line)

;; CONTRIBUTING.md asks for the label to contain the author's user name.
(define label "tboy1337")

(define limit-to-sieve 1000000)
(define primes-below-limit 78498)
(define run-seconds 5)

(define bits-per-word 32)
(define word-shift 5)
(define word-mask #xFFFFFFFF)

(unless (fixnum? word-mask)
  (error 'primes "32-bit sieve words require a 64-bit Racket fixnum"))

;; limit: the largest number to test.
;; odds:  how many odd numbers lie in [1, limit].
;; words: bit k stands for the number 2k+1; a set bit marks a composite.
(struct sieve (limit odds words))

(define log-sieve? (make-parameter #f))

(define (log-sieve fmt . args)
  (when (log-sieve?)
    (apply eprintf (string-append "sieve: " fmt "~n") args)))

(define patterns
  (let ([table (make-fxvector bits-per-word 0)])
    (let factor-loop ([factor 1])
      (when (unsafe-fx< factor bits-per-word)
        (let bit-loop ([bit 0]
                       [mask 0])
          (if (unsafe-fx>= bit bits-per-word)
              (unsafe-fxvector-set! table factor mask)
              (bit-loop (unsafe-fx+ bit factor) (unsafe-fxior mask (unsafe-fxlshift 1 bit)))))
        (factor-loop (unsafe-fx+ factor 1))))
    table))

;; The unsafe operations below are in bounds because the limit is a checked
;; fixnum and every bit index is less than the number of odds.
(define (make-sieve limit)
  (unless (and (fixnum? limit) (>= limit 0))
    (raise-argument-error 'make-sieve "(and/c fixnum? (>=/c 0))" limit))
  (define odds (unsafe-fxrshift (unsafe-fx+ limit 1) 1))
  (define word-count (unsafe-fxquotient (unsafe-fx+ odds (unsafe-fx- bits-per-word 1)) bits-per-word))
  (log-sieve "make-sieve limit=~a odds=~a words=~a" limit odds word-count)
  (sieve limit odds (make-fxvector word-count 0)))

(define (sieve-buffer-length s)
  (unsafe-fxvector-length (sieve-words s)))

(define (marked? words k)
  (not (unsafe-fx= 0
                   (unsafe-fxand (unsafe-fxvector-ref words (unsafe-fxrshift k word-shift))
                                 (unsafe-fxlshift 1 (unsafe-fxand k 31))))))

(define (mark! words k)
  (define i (unsafe-fxrshift k word-shift))
  (unsafe-fxvector-set! words
                        i
                        (unsafe-fxior (unsafe-fxvector-ref words i)
                                      (unsafe-fxlshift 1 (unsafe-fxand k 31)))))

(define (next-unmarked words start odds)
  (let loop ([k start])
    (cond
      [(unsafe-fx>= k odds) odds]
      [else
       (define wi (unsafe-fxrshift k word-shift))
       (define w (unsafe-fxvector-ref words wi))
       (define bi (unsafe-fxand k 31))
       (define masked (unsafe-fxior w (unsafe-fx- (unsafe-fxlshift 1 bi) 1)))
       (cond
         [(unsafe-fx= (unsafe-fxand masked word-mask) word-mask)
          (loop (unsafe-fxlshift (unsafe-fx+ wi 1) word-shift))]
         [else
          (let bit-loop ([b bi])
            (cond
              [(unsafe-fx= b bits-per-word) (loop (unsafe-fxlshift (unsafe-fx+ wi 1) word-shift))]
              [(unsafe-fx= 0 (unsafe-fxand w (unsafe-fxlshift 1 b)))
               (unsafe-fx+ (unsafe-fxlshift wi word-shift) b)]
              [else (bit-loop (unsafe-fx+ b 1))]))])])))

(define (clear-dense! words start factor odds)
  (define pattern (unsafe-fxvector-ref patterns factor))
  (define nwords (unsafe-fxvector-length words))
  (define q (unsafe-fxrshift start word-shift))
  (define r (unsafe-fxand start 31))
  (when (unsafe-fx< q nwords)
    (unsafe-fxvector-set! words
                          q
                          (unsafe-fxior (unsafe-fxvector-ref words q)
                                        (unsafe-fxand word-mask (unsafe-fxlshift pattern r))))
    (define shift (unsafe-fx- factor (unsafe-fxmodulo bits-per-word factor)))
    (let loop ([wi (unsafe-fx+ q 1)]
               [phase (unsafe-fxmodulo r factor)])
      (when (unsafe-fx< wi nwords)
        (define phase2 (unsafe-fx+ phase shift))
        (define phase3
          (if (unsafe-fx>= phase2 factor)
              (unsafe-fx- phase2 factor)
              phase2))
        (define mask (unsafe-fxand word-mask (unsafe-fxlshift pattern phase3)))
        (define mask2
          (cond
            [(not (unsafe-fx= wi (unsafe-fx- nwords 1))) mask]
            [else
             (define last-bits (unsafe-fxand odds 31))
             (if (unsafe-fx= last-bits 0)
                 mask
                 (unsafe-fxand mask (unsafe-fx- (unsafe-fxlshift 1 last-bits) 1)))]))
        (unsafe-fxvector-set! words wi (unsafe-fxior (unsafe-fxvector-ref words wi) mask2))
        (loop (unsafe-fx+ wi 1) phase3)))))

(define (clear-sparse! words start factor odds)
  (define step8 (unsafe-fx* factor 8))
  (let clear ([k start])
    (cond
      [(unsafe-fx< (unsafe-fx+ k step8) odds)
       (mark! words k)
       (mark! words (unsafe-fx+ k factor))
       (mark! words (unsafe-fx+ k (unsafe-fx* factor 2)))
       (mark! words (unsafe-fx+ k (unsafe-fx* factor 3)))
       (mark! words (unsafe-fx+ k (unsafe-fx* factor 4)))
       (mark! words (unsafe-fx+ k (unsafe-fx* factor 5)))
       (mark! words (unsafe-fx+ k (unsafe-fx* factor 6)))
       (mark! words (unsafe-fx+ k (unsafe-fx* factor 7)))
       (clear (unsafe-fx+ k step8))]
      [(unsafe-fx< k odds)
       (mark! words k)
       (clear (unsafe-fx+ k factor))]
      [else (void)])))

(define (run-sieve! s)
  (define limit (sieve-limit s))
  (define odds (sieve-odds s))
  (define words (sieve-words s))
  (log-sieve "run-sieve! limit=~a odds=~a" limit odds)
  (let next ([k 1])
    (define k2 (next-unmarked words k odds))
    (when (unsafe-fx< k2 odds)
      (define factor (unsafe-fx+ (unsafe-fxlshift k2 1) 1))
      ;; Checked arithmetic: this runs only about 500 times per pass.
      (define square (fx* factor factor))
      (when (fx<= square limit)
        (define start (unsafe-fxrshift square 1))
        (if (unsafe-fx< factor bits-per-word)
            (clear-dense! words start factor odds)
            (clear-sparse! words start factor odds))
        (next (unsafe-fx+ k2 1)))))
  (log-sieve "run-sieve! complete limit=~a" limit)
  s)

(define (sieve-prime? s n)
  (unless (exact-integer? n)
    (raise-argument-error 'sieve-prime? "exact-integer?" n))
  (cond
    [(or (< n 2) (> n (sieve-limit s))) #f]
    [(= n 2) #t]
    [(even? n) #f]
    [else (not (marked? (sieve-words s) (unsafe-fxrshift n 1)))]))

(define (popcount32 w)
  (let loop ([x (unsafe-fxand w word-mask)]
             [count 0])
    (if (unsafe-fx= x 0)
        count
        (loop (unsafe-fxand x (unsafe-fx- x 1)) (unsafe-fx+ count 1)))))

(define (sieve-count s)
  (define limit (sieve-limit s))
  (define odds (sieve-odds s))
  (define words (sieve-words s))
  (cond
    [(fx< limit 2) 0]
    [(fx= odds 0) 1]
    [else
     (define nwords (unsafe-fxvector-length words))
     (define last-bits (unsafe-fxand odds 31))
     (for/fold ([count 1]) ([i (in-range nwords)])
       (define valid
         (if (and (unsafe-fx= i (unsafe-fx- nwords 1)) (not (unsafe-fx= last-bits 0)))
             (unsafe-fx- (unsafe-fxlshift 1 last-bits) 1)
             word-mask))
       (define marked-bits (unsafe-fxand valid (unsafe-fxvector-ref words i)))
       (define unmarked (unsafe-fx- (popcount32 valid) (popcount32 marked-bits)))
       ;; Bit 0 stands for 1, which is not prime.
       (unsafe-fx+ count
                   (if (unsafe-fx= i 0)
                       (unsafe-fx- unmarked 1)
                       unmarked)))]))

;; Builds and runs a new sieve until `seconds` have passed. Returns the number
;; of passes, the time they took and the last sieve.
(define (benchmark limit seconds)
  (log-sieve "benchmark limit=~a seconds=~a" limit seconds)
  (define start (current-inexact-monotonic-milliseconds))
  (let pass ([passes 1])
    (define s (make-sieve limit))
    (run-sieve! s)
    (define elapsed (/ (- (current-inexact-monotonic-milliseconds) start) 1000.0))
    (if (< elapsed seconds)
        (pass (add1 passes))
        (values passes elapsed s))))

(define (result-line passes seconds)
  (format "~a;~a;~a;1;algorithm=base,faithful=yes,bits=1"
          label
          passes
          (~r seconds #:precision '(= 6))))

(module+ main
  ;; Keep per-sieve logging off during the timed loop; thousands of passes
  ;; would otherwise spend the benchmark writing diagnostics.
  (eprintf "sieve: starting benchmark limit=~a seconds=~a~n" limit-to-sieve run-seconds)
  (define-values (passes seconds last-sieve) (benchmark limit-to-sieve run-seconds))
  (define count (sieve-count last-sieve))
  (eprintf "sieve: finished passes=~a seconds=~a count=~a~n" passes seconds count)
  (unless (= count primes-below-limit)
    (eprintf "Invalid sieve: ~a primes\n" count)
    (exit 1))
  (eprintf "Primes up to ~a: ~a (valid)\n" limit-to-sieve count)
  (printf "~a\n" (result-line passes seconds)))
