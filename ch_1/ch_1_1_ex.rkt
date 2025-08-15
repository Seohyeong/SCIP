#lang sicp

; exercise 1.1
(define a 3)
(define b (+ a 1)) ; 4
(+ a b (* a b)); 3+4+12=19
(= a b) ;false
(if (and (> b a) (< b (* a b))) ; t and t
    b
    a) ; 4
(cond ((= a 4) 6)
      ((= b 4) (+ 6 7 a))
      (else 25)) ; 16
(+ 2 (if (> b a) b a)) ; 6
(* (cond ((> a b) a)
         ((< a b) b)
         (else -1))
   (+ a 1)) ; (* 4 (+ a 1)) ; 4*4=16


; exercise 1.2
(/ (+ 5 4 (- 2 (- 3 (+ 6 (/ 4 5)))))
   (* 3 (- 6 2) (- 2 7)))


; exercise 1.3
(define (ss-two x y z)
  (if (< x y)
      (if (< x z)
          (+ (* y y) (* z z))
          (+ (* x x) (* y y)))
      (if (< y z)
          (+ (* x x) (* z z))
          (+ (* x x) (* y y)))
      ))


; exercise 1.5
;(define (p) (p))
;(define (test x y)
;  (if (= x 0) 0 y))
;(test 0 (p))


; exercise 1.6
; new-if is a procedure and Scheme interprets it in an applicative-order,
; which means all the arguments of new-if has to be evaluated beforehand.
; (sqrt-iter (improve guess x) x) is recursive


; exercise 1.7
; (Q) why would large numbers would fail the test?
(define (sqrt-iter guess x)
  (if (good-enough? guess x)
      guess
      (sqrt-iter (improve guess x) x)))

(define (improve guess x)
  (average guess (/ x guess)))

(define (average x y)
  (/ (+ x y) 2))

(define (square x)
  (* x x))

(define (good-enough? guess x)
  (< (abs (- (square guess) x)) 0.001))

(define (sqrt x)
  (sqrt-iter 1.0 x))

;new-good-enough?
(define (new-good-enough? last-guess guess)
  (< (abs (/ (- guess last-guess) guess)) 0.00001))

(define (new-sqrt-iter guess x)
  (if (new-good-enough? guess (improve guess x))
      guess
      (new-sqrt-iter (improve guess x) x)))

(define (new-sqrt x)
  (new-sqrt-iter 1.0 x))

;cases
(sqrt (+ 100 37))
(new-sqrt (+ 100 37))

;(sqrt 1234567890123456)
(new-sqrt 1234567890123456)

(define (cube-improve guess x)
  (/ (+ (/ x (square guess)) (* 2 guess)) 3))

;exercise 1.8
(define (cube-root-iter guess x)
  (if (new-good-enough? guess (cube-improve guess x))
      guess
      (cube-root-iter (cube-improve guess x) x)))

(define (cube-root x)
  (cube-root-iter 1.0 x))

(cube-root 9)


