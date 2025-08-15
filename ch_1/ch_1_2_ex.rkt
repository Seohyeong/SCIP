#lang sicp
;#lang racket/base ; for tracing


;exercise 1.9
;(define (+ a b)
;  (if (= a 0) b (inc (+ (dec a) b))))

; a = 3, b = 5
; inc (+ 2 5)
; inc (inc (+ 1 5))
; inc (inc (inc (+ 0 5)))
; inc (inc (inc (5)))
; inc (inc (6))
; inc (7)
; 8
; recursive process

;(define (+ a b)
;  (if (= a 0) b (+ (dec a) (inc b))))

; a = 3, b = 5
; (+ 2 6)
; (+ 1 7)
; (+ 0 8)
; 8
; iterative process


;exercise 1.10
(define (A x y)
  (cond ((= y 0) 0)
        ((= x 0) (* 2 y))
        ((= y 1) 2)
        (else (A (- x 1) (A x (- y 1))))))

(A 1 10)
; A (0) (A 1 (9))
; A (0) (A (0) (A 1 (8)))
; A (0) (A (0) (A (0) (A 1 (7))))
; A (0) (A (0) (A (0) (A (0) (A 1 (6)))))
; A (0) (A (0) (A (0) (A (0) ..... (A 1 (1)))))
; A (0) (A (0) (A (0) (A (0) ..... 2)))
; [pattern] A 1 n = 2^n
; [answer] 2 * 2 ^ 9 = 1024

(A 2 4)
; A 2 1
; A 1 (A 2 0)
; A 1 0
; 0

; A 2 2 = A 1 2^1
; A 1 (A 2 1)
; A 1 2
; A 0 (A 1 1)
; A 0 2
; 4

; A 2 3 = A 1 2^2
; A 1 (A 2 2)
; A 1 (A 1 (A 2 1))
; A 1 (A 1 2)
; A 1 (A 0 (A 1 1))
; A 1 (A 0 2)
; A 1 4
; A 0 (A 1 3)
; A 0 8
; 16

; A 2 4 = A 1 2^4
; A 1 (A 2 3)
; A 1 (A 1 (A 2 2))
; A 1 (A 1 (A 1 (A 2 1)))
; A 1 (A 1 (A 1 2))
; A 1 (A 1 (A 0 (A 1 1)))
; A 1 (A 1 (A 0 2))
; A 1 (A 1 4)
; A 1 2^4
; A 1 16
; A 0 (A 1 15)

; A 2 5 = A 1 2^16
; A 1 (A 2 4)
; A 1 (A 1 2^4)
; A 1 2^(2^4)

; A 2 6
; A 1 (A 2 5)
; A 1 (A 1 2^(2^4))
; A 1 2^(2^(2^(2^(2))))

; [pattern] A 2 n = A 1 2^2^2^... (n-1 times)
; [answer] A 2 4 = A 1 2^2^2 = A 1 16 = 2^16 = 65536

(A 3 3)
; A 3 0 = 0
; A 3 1 = 2
; A 3 2 = A 2 (A 3 1) = A 2 2
; A 3 3 = A 2 (A 3 2) = A 2 (A 2 2) = A 2 4 = A 1 2^2^2 = 2^2^2^2
; [answer] 2^2^2^2 = 65536

;(define (f n) (A 0 n)) ; 2n
;(define (f n) (A 1 n)) ; 2^n
;(define (f n) (A 2 n)) ; 2^2^... (n-1 times) = 2^(h(n-1))


; exercise 1.11
; recursive
(define (f n)
  (if (< n 3)
      n
      (+ (f (- n 1))
         (* 2 (f (- n 2)))
            (* 3 (f (- n 3))))
      ))

#|
(f 1)
(f 2)
(f 3) ;= f 2 + 2 * f 1 + 3 * f 0   = 2 + 2 + 0 = 4
(f 4) ;= f 3 + 2 * f 2 + 3 * f 1   = f 3 + 4 + 3 = 4 + 4 + 3 = 11
(f 5) ;= f 4 + 2 * f 3 + 3 * f 2
(f 6) ;= f 5 + 2 * f 4 + 3 * f 3
|#

;iterative
; start: a = f2 = 2, b = f1 = 1, c = f0 = 0
; (f 3) a <- f3 = f2 + 2f1 + 3f0 = a + 2b + 3c // b <- a // c <- b
; (f 4) a <- f4 = f3 + 2f2 + 3f1 = a + 2b + 3c // b <- a // c <- b

(define (f-iter n)
  (define (f-loop a b c count)
    (if (= n count)
        a
        (f-loop (+ a (* 2 b) (* 3 c)) a b (+ count 1))))
  (if (< n 3)
      n
      (f-loop 2 1 0 2)))

#|
(f-iter 1)
(f-iter 2)
(f-iter 3) ;= f 2 + 2 * f 1 + 3 * f 0   = 2 + 2 + 0 = 4
(f-iter 4) ;= f 3 + 2 * f 2 + 3 * f 1   = f 3 + 4 + 3 = 4 + 4 + 3 = 11
(f-iter 5) ;= f 4 + 2 * f 3 + 3 * f 2
(f-iter 6) ;= f 5 + 2 * f 4 + 3 * f 3
|#

; exercise 1.12
(define (pascal row col)
  (cond ((= col 0) 1)
        ((= col row) 1)
        (else (+ (pascal (- row 1) (- col 1)) (pascal (- row 1) col)))
        ))

#|
(pascal 0 0)
(pascal 1 0)
(pascal 1 1)
(pascal 2 0)
(pascal 2 1)
(pascal 2 2)
(pascal 3 0)
(pascal 3 1)
(pascal 3 2)
(pascal 3 3)
(pascal 4 0)
(pascal 4 1)
(pascal 4 2)
(pascal 4 3)
|#

; exercise 1.15

; a
; sine 12.15
; p (sine 4.05)
; p (p (sine 1.35))
; p (p (p (sine 0.45)))
; p (p (p (p (sine 0.15))))
; p (p (p (p (p (sine 0.05)))))
; [answer] 5 times

; b
; n such that a / 3^n < 0.1
; a/0.1 < 3^n
; log(a) - log(0.1) < nlog3
; (log(a) - log(0.1)) / (log3) < n


; exercise 1.16
; a*b^(n)
; if b is even: a <- a, b <- b^2, n <- n/2
; else: a <- a*b, b <- b, n <- n-1
;(require racket/trace)

(define (fast-expt-iter a b n)
  (cond ((= n 0) a)
        ((even? n) (fast-expt-iter a (* b b) (/ n 2)))
        (else (fast-expt-iter (* a b) b (- n 1)))))

;(trace fast-expt-iter)
(fast-expt-iter 1 9 7)


; exercise 1.17
; double
(define (double x) (* x 2))
; halve
(define (halve x) (/ x 2))
; fast-mul
(define (fast-mul a b)
  (cond ((= b 0) 0)
        ((even? b) (fast-mul (double a) (halve b)))
        (else (+ a (fast-mul a (- b 1))))))
; test cases
;(require racket/trace)
;(trace fast-mul)
(fast-mul 2 3)


; exercise 1.18
; s + a * b
(define (fast-mul-iter a b)
  (define (fast-mul-loop a b s)
    (cond ((= b 0) s)
          ((even? b) (fast-mul-loop (double a) (halve b) s))
          (else (fast-mul-loop a (- b 1) (+ a s)))))
  (fast-mul-loop a b 0))

(fast-mul-iter 2 5)


; exercise 1.19
; [answer] p' = p^2 + q^2, q' = q^2 + 2pq
(define (fib n)
  (fib-iter 1 0 0 1 n))
(define (fib-iter a b p q count)
  (cond ((= count 0) b)
        ((even? count)
         (fib-iter a
                   b
                   (+ (* p p) (* q q))
                   (+ (* q q) (* 2 p q))
                   (/ count 2)))
        (else (fib-iter (+ (* b q) (* a q) (* a p))
                        (+ (* b p) (* a q))
                        p
                        q
                        (- count 1)))))

;(fib 0)
;(fib 1)
;(fib 2)
;(fib 3)
;(fib 4)
;(fib 5)
;(fib 6)


; exercise 1.20
(define (gcd a b)
  (if (= b 0)
      a
      (gcd b (remainder a b))))

; applicative-order (evaluate and apply)
; (gcd 206 40)
; (gcd 40 6)
; (gcd 6 4)
; (gcd 4 2)
; (gcd 2 0)
; [answer] 4 times

; normal-order (substitute untill needs to be evaluated)
; (gcd 206 40)
; (gcd 40 (remainder 206 40))
; (gcd (remainder 206 40) (remainder 40 (remainder 206 40))) [needs to be evaluated]
;                                        -----------------
; (gcd (remainder 206 40) (remainder 40 6))
; (gcd (remainder 40 6) (remainder (remainder 206 40) (remainder 40 6))) [needs to be evaluated]
;                                  ------------------  ----------------
; (gcd (remainder 40 6) (remainder 6 4))
; (gcd (remainder 6 4) (remainder (remainder 40 6) (remainder 6 4))) [needs to be evaluated]
;                                  --------------   --------------
; (gcd (remainder 6 4) (remainder 4 2))
; (gcd (remainder 4 2) (remainder (remainder 6 4) (remainder 4 2))) [needs to be evaluated]
;                                 --------------   --------------
;( gcd (remainder 4 2) (remainder 2 2)) [needs to be evaluated]
;                       --------------
; (gcd (remainder 4 2) 0)
; (remainder 4 2) [needs to be evaluated]
; ---------------
; 2
; [answer] 9 * 2 (if b = 0 condition) = 18 times


; exercise 1.21
; smallest-divisor of 199, 1999, 19999

; from exercise 1.23 (use next instead of (+ test-divisor 1))

; ---- improving searching for divisors ----
(define (next n)
  (if (= n 2)
      3
      (+ n 2)))

; ---- vanilla prime ----
(define (smallest-divisor n) (find-divisor n 2))
(define (find-divisor n test-divisor)
  (cond ((> (square test-divisor) n) n)
        ((divides? test-divisor n) test-divisor)
        ;(else (find-divisor n (+ test-divisor 1)))))   ; original
        ;(else (find-divisor n (next test-divisor)))))  ; next (function call)
        (else (find-divisor n                           ; improved next (inline)
                            (if (= test-divisor 2)
                                3
                                (+ test-divisor 2))))))
(define (divides? a b) (= (remainder b a) 0))
(define (square n) (* n n))

(define (prime? n)
  (= n (smallest-divisor n)))

; ---- fast prime (fermat test) ----
; computes the exponential of a number modulo another number
(define (expmod base exp m)
  (cond ((= exp 0) 1)
        ((even? exp)
         (remainder
          (square (expmod base (/ exp 2) m))
          m))
        (else
         (remainder
          (* base (expmod base (- exp 1) m))
          m))))

(define (fermat-test n)
  (define (try-it a)
    (= (expmod a n n) a))
  (try-it (+ 1 (random (- n 1)))))

(define (fast-prime? n times)
  (cond ((= times 0) true)
        ((fermat-test n) (fast-prime? n (- times 1)))
        (else false)))


;(smallest-divisor 199) ; 199
;(smallest-divisor 1999) ; 1999
;(smallest-divisor 19999) ; 7


; exercise 1.22
; 3 smallest primes larger than 1000 and 10,000 and 100,000 and 1,000,000

(define (timed-prime-test n)
  (start-prime-test n (runtime)))
(define (start-prime-test n start-time)
  ; (if (prime? n)
  (if (fast-prime? n 100)       ; using fermat-test
      (report-prime (- (runtime) start-time) n)))
(define (report-prime elapsed-time n)
  (newline)
  (display n)
  (display " *** ")
  (display elapsed-time))

(define (fn s e)
    (timed-prime-test s)
    (search-for-prime (+ s 2) e))
  
(define (search-for-prime s e) ; assume s and e are always odd numbers
  (if (< s e)
      (fn s e)
      (display "\ndone")))

#|
(search-for-prime 10000001 10000111) ; ~ 104mus (10000019, 10000079, 10000103)
(search-for-prime 100000001 100000041) ; ~ 330mus (100000007, 100000037, 100000039)
(search-for-prime 1000000001 1000000023) ; ~ 1500mus (1000000007, 1000000009, 1000000021)
|#
; sqrt(10)=3.16xxx


; exercise 1.23
; does not improve the test by 200% (next has another function call and a predicate)
; replacing next function call with inline call gives ~200% speedup


; exercise 1.24
; log(10^6) - log(10^3) = 3 (constant)


; exercise 1.25
; [answer] Alyssa's code computes full exponential before the remainder operation
; whereas the original code doesn't


; exercise 1.26
; [answer] original code resembles the binary tree which has depth ~ log(n)
; and the number of terminal nodes ~ n.
; since each node requires double the amount of calculation,
; the complexity becomes O(n).


; exercise 1.27
; Carmichael numbers: 561, 1105, 1729, 2465, 2821, 6601
(define (new-fermat-test n a)
  (= (expmod a n n) a))

(define (pass-prime-test? n guess) ; guess needs to be n-1 .... 1
  (cond ((= guess 0) true)
        ((new-fermat-test n guess) (pass-prime-test? n (- guess 1)))
        (else false)))

#|
(pass-prime-test? 561 560)
(pass-prime-test? 1105 1104)
(pass-prime-test? 1729 1728)
|#
; carmichael numbers pass the prime test even though they're not prime numbers


; exercise 1.28 (unfinished)
; ---- Miller-Rabin test ----
(define (expmod-mr base exp m)
  (cond ((= exp 0) 1)
        ((even? exp)
         (remainder
          (square (expmod-mr base (/ exp 2) m))
          m))
        (else
         (remainder
          (* base (expmod-mr base (- exp 1) m))
          m))))

; 1 mod n
(define (special-mod n)
  (if (= n 1)
      0
      1))

(define (mr-test n)
  (define (try-it a)
    (= (expmod a (- n 1) n) (special-mod n)))
  (try-it (+ 1 (random (- n 1)))))

(define (prime-mr? n times)
  (cond ((= times 0) true)
        ((mr-test n) (prime-mr? n (- times 1)))
        (else false)))