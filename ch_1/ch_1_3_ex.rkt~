#lang sicp

; template
(define (sum term a next b)
  (if (> a b)
  0
  (+ (term a)
     (sum term (next a) next b))))

(define (sum2 term a next b)
  (define (sum2_helper a)
    (if (> a b)
        0
        (+ (term a)
           (sum2_helper (next a)))))
  (sum2_helper a))


; 1) sum of the integers from a through b
; vanila sum-integers
(define (sum-integers a b)
  (if (> a b)
      0
      (+ a (sum-integers (+ a 1) b))))

; with template
(define (identity x) x)
(define (inc n) (+ n 1))
(define (tem-sum-integers a b)
  (sum identity a inc b))


; 2) sum of the cubes of the integers in the given range
; vanila sum-cubes
(define (cube x) (* x x x))
(define (sum-cubes a b)
  (if (> a b)
      0
      (+ (cube a)
         (sum-cubes (+ a 1) b))))

; with template
(define (tem-sum-cubes a b)
  (sum cube a inc b))


; 3) 1/(1*3) + 1/(5*7) + 1/(9*11) + ...
; vanila pi-sum
(define (pi-sum a b)
  (if (> a b)
      0
      (+ (/ 1.0 (* a (+ a 2)))
         (pi-sum (+ a 4) b))))

; with template
(define (tem-pi-sum a b)
  (define (pi-term x) (/ 1.0 (* x (+ x 2))))
  (define (pi-next x) (+ x 4))
  (sum pi-term a pi-next b))

; with lambda
(define (lambda-pi-sum a b)
  (sum (lambda (x) (/ 1.0 (* x (+ x 2))))
       a
       (lambda (x) (+ x 4))
       b))


; 4) integral of f between a and b
(define (integral f a b dx)
  (define (add-dx x) (+ x dx))
  (* (sum f (+ a (/ dx 2.0)) add-dx b)
     dx))

; with lambda
(define (lambda-integral f a b dx)
  (* (sum f
          (+ a (/ dx 2.0))
          (lambda (x) (+ x dx))
          b)
     dx))
      

;(integral cube 0 1 0.01) ;0.24998750000000042

; -------------- exercises --------------
; exercise 1.29
(define (simpson-integral f a b n)
  (define (h) (/ (- b a) n)) ; h = (b-a)/n
  (define (multiplier k)
    (cond ((= k 0) 1)
           ((= k n) 1)
           ((= (remainder k 2) 1) 4)
           (else 2))) ; multiplier of y_k
  (define (simpson-term k) (* (multiplier k) (f (+ a (* k (h)))))) ; perform f(a + kh)
  (define (simpson-next k) (+ k 1)) ; increment k
  (* (/ (h) 3.0)
     (sum-iter simpson-term 0 simpson-next n))) ; 0 <= k <= n

;(simpson-integral cube 0 1 100)
;(simpson-integral cube 0 1 1000)


; exercise 1.30
; recursive -> iterative

#|
(define (sum term a next b)
  (if (> a b)
  0
  (+ (term a)
     (sum term (next a) next b))))
|#

(define (sum-iter term a next b)
  (define (iter a result)
    (if (> a b)
        result
        (iter (next a) (+ result (term a)))))
  (iter a 0)) ; + (term a) has been integrated into the iter function

;(simpson-integral cube 0 1 100)
;(simpson-integral cube 0 1 1000)


; exercise 1.31
; PRODUCT RECURSIVE
(define (product term a next b)
  (if (> a b)
      1
      (* (term a)
         (product term (next a) next b))))

; PRODUCT ITERATIVE
(define (product-iter term a next b)
  (define (iter a result)
    (if (> a b)
        result
        (iter (next a) (* result (term a)))))
  (iter a 1))

; FACTORIAL
(define (factorial n)
  (product identity 1 inc n))
;(factorial 2)
;(factorial 3)
;(factorial 4)
;(factorial 5)

; PI APPROXIMATION
(define (pi-approx n) ; n is the precision level
  (define (square x) (* x x))
  (define (jump x) (+ x 2))
  (*
   (/ (/
      (product square 2 jump (* 2 n)) ; even endpoint: 2*n
      2) ; remove additional 2 at the beginning 
     (/
      (product square 3 jump (+ (* 2 n) 1)) ; odd endpoint: 2*n + 1
      (+ (* 2 n) 1))) ; remove additional 2*n + 1 at the end
   4.0)) ; multiply by 4
;(pi-approx 10) ; 3.067703806643499
;(pi-approx 100) ; 3.1337874906281624
;(pi-approx 1000) ; 3.1408077460303945
;(pi-approx 10000) ; 3.141514118681922
;(pi-approx 40000) ; 3.1415730189425


; exercise 1.32
(define (accumulate combiner null-value term a next b)
  (if (> a b)
      null-value
      (combiner (term a)
                (accumulate combiner null-value term (next a) next b))))

(define (accumulate-iter combiner null-value term a next b)
  (define (iter a result)
    (if (> a b)
        result
        (iter (next a) (combiner result (term a)))))
  (iter a null-value))

;(accumulate + 0 identity 1 inc 5) ; 1+2+3+4+5
;(accumulate * 1 identity 1 inc 5); 1*2*3*4*5
;(accumulate-iter + 0 identity 1 inc 5) ; 1+2+3+4+5
;(accumulate-iter * 1 identity 1 inc 5); 1*2*3*4*5


; exercise 1.33
(define (filtered-accumulate filter combiner null-value term a next b)
  (if (> a b)
      null-value
      (combiner (if (filter a) (term a) null-value)
                (filtered-accumulate filter combiner null-value term (next a) next b))))

; a) sum of the squares of the prime numbers in the interval a to b
; ---- vanilla prime ----
(define (divides? a b) (= (remainder b a) 0))
(define (square n) (* n n))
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
(define (prime? n)
  (= n (smallest-divisor n)))
; ---- vanilla prime ----
; (filtered-accumulate prime? + 0 square 1 inc 10) ; 1, 2, 3, 5, 7 -> 1+4+9+25+49 = 88

; b) product of all the positive integers less than n that are relatively prime to n
(define (gcd a b)
  (if (= b 0)
      a
      (gcd b (remainder a b))))

(define (prod-rel-primes n)
  (define (rel-prime? i)
    (= 1 (gcd i n)))
  (filtered-accumulate rel-prime? * 1 identity 1 inc n))

;(prod-rel-primes 10) ; 3*7*9


; let
(define (let-f x y)
  (let ((a (+ 1 (* x y)))
        (b (- 1 y)))
    (+ (* x (square a))
       (* y b)
       (* a b))))

(define (lambda-f x y)
  ((lambda (a b)
     (+ (* x (square a))
        (* y b)
        (* a b)))
   (+ 1 (* x y))
   (- 1 y)))


; exercise 1.34
(define (f g) (g 2))
; (f f)
; (f 2)
; (2 2)
; fail


; half-interval method
(define (close-enough? x y) (< (abs (- x y)) 0.001))
(define (average x y) (/ (+ x y) 2))

(define (search f neg-point pos-point)
  (let ((midpoint (average neg-point pos-point)))
    (if (close-enough? neg-point pos-point)
        midpoint
        (let ((test-value (f midpoint)))
          (cond ((positive? test-value)
                 (search f neg-point midpoint))
                ((negative? test-value)
                 (search f midpoint pos-point))
                (else midpoint))))))

(define (half-interval-method f a b)
  (let ((a-value (f a))
        (b-value (f b)))
    (cond ((and (negative? a-value) (positive? b-value))
           (search f a b))
          ((and (negative? b-value) (positive? a-value))
           (search f b a))
          (else
           (error "Values are not of opposite sign" a b)))))

;(half-interval-method sin 2.0 4.0)
;(half-interval-method (lambda (x) (- (* x x x) (* 2 x) 3))
;                      1.0
;                      2.0)

; finding fixed points of functions
; x is called a fixed point of a function f is f(x) = x
(define tolerance 0.00001)
(define (fixed-point f first-guess)
  (define (close-enough? v1 v2)
    (< (abs (- v1 v2))
       tolerance))
  (define (try guess)
    (newline)
    (display guess)
    (let ((next (f guess)))
      (if (close-enough? guess next)
          next
          (try next))))
  (try first-guess))

;(fixed-point cos 1.0)


; exercise 1.35
; phi^2 = phi + 1
; phi = 1 + 1/phi
;(fixed-point (lambda (x) (+ 1 (/ 1 x))) 1.0)


; exercise 1.36
; without average damping
;(fixed-point (lambda (x) (/ (log 1000) (log x))) 1.1)

; with average damping (converges faster)
;(fixed-point (lambda (x) (average x (/ (log 1000) (log x)))) 1.1)


; exercise 1.37
; a) iterative procedure
(define (cont-frac-iter n d k)
  (define (iter i result)
    (if (= 1 i)
        result
        (iter (- i 1) (/ (n i) (+ (d i) result)))))
  (iter k (/ (n k) (d k))))

;(cont-frac-iter (lambda (i) 1.0)
;           (lambda (i) 1.0)
;           11)

; b) recursive procedure
(define (cont-frac-recur n d k)
  (define (recur i)
    (if (= k i)
        (/ (n i) (d i))
        (/ (n i) (+ (d i) (recur (+ i 1))))))
  (recur 1))

;(cont-frac-recur (lambda (i) 1.0)
;           (lambda (i) 1.0)
;           11)


; exercise 1.38
; 2, 5, 8, 11, 14, ...
(define (euler i)
  (if (= 2 (modulo i 3))
      (* 2 (/ (+ i 1) 3))
      1))

;(cont-frac-recur (lambda (i) 1.0)
;                    euler
;                    10)


; exercies 1.39
(define (tan-cf x k)
  (cont-frac-recur (lambda (i) (if (= 1 i) x (* x x -1)))
                   (lambda (i) (- (* i 2.0) 1))
                   k))
;(define x 1)
;(display (tan-cf x 8)) (newline)
;(display (tan x)) (newline)


(define (average-damp f)
  (lambda (x) (average x (f x))))

(define (new-sqrt x)
  (fixed-point (average-damp (lambda (y) (/ x y)))
               1.0))

(define (new-cube-root x)
  (fixed-point (average-damp (lambda (y) (/ x (square y))))
               1.0))


; Newton's method
(define dx 0.00001)
(define (deriv g)
  (lambda (x) (/ (- (g (+ x dx)) (g x)) dx)))

(define (newton-transform g)
  (lambda (x) (- x (/ (g x) ((deriv g) x)))))
(define (newtons-method g guess)
  (fixed-point (newton-transform g) guess))

; first class procedure
(define (fixed-point-of-transform g transform guess)
  (fixed-point (transform g) guess))


; exercise 1.40
(define (cubic a b c)
  (lambda (x) (+ (* x x x) (* a x x) (* b x) c)))

;(define a 1)
;(define b 1)
;(define c 1)
;(newtons-method (cubic a b c) 1)


; exercise 1.41
;(((double (double double)) inc) 5)
; increase 5 by 16 = 21


; exercise 1.42
(define (compose f g)
  (lambda (x) (f (g x))))
;((compose square inc) 6)


; exercise 1.43
; (5*5) * (5*5) = 625
(define (repeated f n)
  (if (= n 1)
      f
      (compose f (repeated f (- n 1)))))

;((repeated square 2) 5)


; exercise 1.44
(define (smooth f)
  (lambda (x) (/ (+ (f (- x dx)) (f x) (f (+ x dx))) 3)))

(define (smooth-nth f n)
  (repeated smooth n) f)


; exercies 1.45
; n: nth root, m: the number of average-dampling applied
(define (nth-root x n m)
  (fixed-point ((repeated average-damp m) (lambda (y) (/ x (exp y (- n 1)))))
               1.0))


; exercise 1.46
(define (iterative-improve good-enough? improve)
  (define (iter guess)
    (if (good-enough? guess)
        guess
        (iter (improve guess))))
  (lambda (guess) (iter guess)))

