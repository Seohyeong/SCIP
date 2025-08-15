;#lang sicp
#lang racket/base

; constructor: construct a data type and returns an instance of it (make-rat)
; selector: selects a feature of the instance (numer, dedom)

#|
(define (make-rat n d) (cons n d))
(define (numer x) (car x))
(define (denom x) (cdr x))

(define (gcd a b)
  (if (= b 0)
      a
      (gcd b (remainder a b))))

(define (make-rat n d)
  (let ((g (gcd n d)))
    (cons (/ n g) (/ d g))))
|#

(define (numer x) (car x))
(define (denom x) (cdr x))

(define (gcd a b)
  (if (= b 0)
      a
      (gcd b (remainder a b))))


; exercise 2.1
(define (make-rat n d)
  (define (make-it-pos x)
    (if (< x 0)
        (* -1 x)
        x))
  (let ((g (gcd (make-it-pos n) (make-it-pos d))))
    (if (< d 0)
        (cons (* -1 (/ n g)) (* -1 (/ d g)))
        (cons (/ n g) (/ d g)))))

(define (print-rat x)
  (newline)
  (display (numer x))
  (display "/")
  (display (denom x)))

#|
(print-rat (make-rat 2 4))
(print-rat (make-rat -2 -4))
(print-rat (make-rat -2 4))
(print-rat (make-rat 2 -4))
|#


; exercise 2.2
(define (make-point x y) (cons x y))
(define (x-point coor) (car coor))
(define (y-point coor) (cdr coor))

(define (make-segment start end)
  (cons
   (make-point (x-point start) (y-point start))
   (make-point (x-point end) (y-point end))))
(define (start-segment line) (car line))
(define (end-segment line) (cdr line))

(define (midpoint-segment line)
  (cons (/
         (+
          (x-point (start-segment line))
          (x-point (end-segment line)))
         2)
        (/
         (+
          (y-point (start-segment line))
          (y-point (end-segment line)))
         2)))

(define (print-point p)
  (newline)
  (display "(")
  (display (x-point p))
  (display ",")
  (display (y-point p))
  (display ")"))

(define line-1 (make-segment (make-point 1 6) (make-point 9 7)))
;(print-point (midpoint-segment line-1))

(define line-2 (make-segment (make-point -1 0) (make-point 2 0)))
;(print-point (midpoint-segment line-2))


; exercise 2.3
(define (make-rect lu-point rd-point)
  (cons
   (make-point (x-point lu-point) (y-point lu-point))
   (make-point (x-point rd-point) (y-point rd-point))))
(define (lu-point rect) (car rect))
(define (rd-point rect) (cdr rect))

(define (w rect) (- (x-point (rd-point rect)) (x-point (lu-point rect))))
(define (height rect) (- (y-point (rd-point rect)) (y-point (lu-point rect))))
(define (get-perimeter rect)
  (* 2 (+ (w rect) (height rect))))
(define (get-area rect)
  (* (w rect) (height rect)))

(define rect-1 (make-rect (make-point -1 -1) (make-point 1 3)))
;(get-perimeter rect-1)
;(get-area rect-1)


; exercise 2.4

#|
(define (cons x y)
  (lambda (m) (m x y)))
(define (car z)
  (z (lambda (p q) p)))
(define (cdr z)
  (z (lambda (p q) q)))

; (car (cons x y))
; (car (lambda (m) (m x y)))
; ((lambda (m) (m x y)) (lambda (p q) p))
; ((lambda (p q) p) x y)
; x
|#

; exercise 2.5
; get the maximum power-count of an interger y out of an integer x
(define (max-pow-cnt x pow)
  (define (iter x cnt)
    (if (not (= 0 (remainder x pow)))
        cnt
        (iter (/ x pow) (+ cnt 1))))
  (iter x 0))

(define (my-cons a b) (* (expt 2 a) (expt 3 b)))
(define (my-car c) (max-pow-cnt c 2))
(define (my-cdr c) (max-pow-cnt c 3))

#|
(require racket/trace)
(trace my-car)
(trace my-cdr)

(my-cons 1 1)
(my-car (my-cons 1 1))
(my-cdr (my-cons 1 1))

(my-cons 2 4)
(my-car (my-cons 2 4))
(my-cdr (my-cons 2 4))
|#


; exercise 2.6
(define zero (lambda (f) (lambda (x) x)))
(define (add-1 n)
  (lambda (f) (lambda (x) (f ((n f) x)))))

; one
;(add-1 zero)
;(add-1 (lambda (f) (lambda (x) x)))
;(lambda (f) (lambda (x) (f (((lambda (f) (lambda (x) x)) f) x))))
;(lambda (f) (lambda (x) (f ((lambda (x) x) x))))
;(lambda (f) (lambda (x) (f (x))))

; two
;(add-1 (lambda (f) (lambda (x) (f (x)))))
;(lambda (f) (lambda (x) (f (((lambda (f) (lambda (x) (f (x)))) f) x))))
;(lambda (f) (lambda (x) (f ((lambda (x) (f (x))) x))))
;(lambda (f) (lambda (x) (f (f (x)))))

(define one
  (lambda (f) (lambda (x) (f x))))

(define two
  (lambda (f) (lambda (x) (f (f x)))))

(define (inc x) (+ x 1))
(define (print-hello x)
  (newline)
  (display "hello")
  (display x)
  (newline)
  (+ x 1))

;(((add-1 zero) inc) 0)
;(((add-1 one) inc) 0)
;(((add-1 one) inc) 1)
;(((add-1 two) inc) 1)
; (((add-1 one) print-hello) 0)


; exercise 2.7
; (6.12, 7.48)
; (4.47, 4.94)
(define (add-interval x y)
  (make-interval (+ (lower-bound x) (lower-bound y))
                 (+ (upper-bound x) (upper-bound y))))

(define (mul-interval x y)
  (let ((p1 (* (lower-bound x) (lower-bound y)))
        (p2 (* (lower-bound x) (upper-bound y)))
        (p3 (* (upper-bound x) (lower-bound y)))
        (p4 (* (upper-bound x) (upper-bound y))))
    (make-interval (min p1 p2 p3 p4)
                   (max p1 p2 p3 p4))))

(define (div-interval x y)
  (mul-interval
   x
   (make-interval (/ 1.0 (upper-bound y))
                  (/ 1.0 (lower-bound y)))))

(define (make-interval a b) (cons a b))
(define (upper-bound itvl) (cdr itvl))
(define (lower-bound itvl) (car itvl))


; exercise 2.8
(define (sub-interval x y)
  (make-interval (- (lower-bound x) (upper-bound y))
                 (- (upper-bound x) (lower-bound y))))


; exercise 2.9
; [for addition]
; width itvl = ub itvl - lb itvl
; width (sum x y) = width ((lb x + lb y) (ub x + ub y))
;                 = (ub x + ub y) - (lb x + lb y)
;                 = ub x + ub y - lb x - lb y
;                 = width x + width y

; [for multiplication]
; if > 1
; width (x * y) = width ((lb x * lb y) (ub x * ub y))
;               = (ub x * ub y) - (lb x * lb y)
;               != (ub x - lb x) * (ub y - lb y)


; exercise 2.10
(define (modified-div-interval x y)
  (let ((len-y (- (upper-bound y) (lower-bound y))))
    (if (= len-y 0)
        (display "ERROR\n")
        (mul-interval
         x
         (make-interval (/ 1.0 (upper-bound y))
                        (/ 1.0 (lower-bound y)))))))

(define (test-with x y a b)
  (let ((itvl-1 (make-interval x y))
        (itvl-2 (make-interval a b)))
    (modified-div-interval itvl-1 itvl-2)))

;(test-with 1 1 2 3)
;(test-with 1 1 2 2)
;(test-with 1 5 2 3)


; exercise 2.11
;       -1           0           1
;          () []                          -> min: ) * ] & max: ( * [
;          ( [ ) ]                       
;          ( [ ] )
; ( ) [ ]                                
;          (  ) [       ]                 -> min: ( * ] & max: ( * [
;          (          ) [  ]              -> min: ( * ] & max: ) * ]
;                    ( ) [ ]              -> min: ( * [ & max: ) * ]
; ( [  ]        )                         -> min: ) * [ & max: ( * [
; ( [           ]          )      
; ( [                      )          ]   -> min: ( * ] & max: max("( * [", ") * ]")
;        
; lb(x) ub(x) lb(y) ub(y) min max
; - - - - -> ub(x)*ub(y), lb(x)*lb(y)
; - - - + -> lb(x)*ub(y), lb(x)*lb(y)
; - - + + -> lb(x)*ub(y), ub(x)*lb(y)

; - + - - -> ub(x)*lb(y), lb(x)*ub(y)
; - + - + -> min(lb(x)*ub(y), ub(x)*lb(y)), max(lb(x)*lb(y), ub(x)*ub(y))
; - + + + -> lb(x)*ub(y), ub(x)*ub(y)

; + + - - -> ub(x)*lb(y), lb(x)*ub(y)
; + + - + -> ub(x)*lb(y), ub(x)*ub(y)
; + + + + -> lb(x)*lb(y), ub(x)*ub(y)

(define (new-mul-interval x y)
  (if (< (lower-bound x) 0)
      (if (< (upper-bound x) 0)
          (if (< (lower-bound y) 0)
              (if (< (upper-bound y) 0)
                  (make-interval (* (upper-bound x) (upper-bound y)) (* (lower-bound x) (lower-bound x)))        ; - - - -
                  (make-interval (* (lower-bound x) (upper-bound y)) (* (lower-bound x) (lower-bound y))))       ; - - - +
              (make-interval (* (lower-bound x) (upper-bound y)) (* (upper-bound x) (lower-bound y))))           ; - - + +
          (if (< (lower-bound y) 0)
              (if (< (upper-bound y) 0)
                  (make-interval (* (upper-bound x) (lower-bound y)) (* (lower-bound x) (upper-bound y)))        ; - + - -
                  (make-interval (min (* (lower-bound x) (upper-bound y)) (* (upper-bound x) (lower-bound y)))
                                 (max (* (lower-bound x) (lower-bound y)) (* (upper-bound x) (upper-bound y))))) ; - + - +
              (make-interval (* (lower-bound x) (upper-bound y)) (* (upper-bound x) (upper-bound y)))))          ; - + + + 
      (if (< (lower-bound y) 0)
          (if (< (upper-bound y) 0)
              (make-interval (* (upper-bound x) (lower-bound y)) (* (lower-bound x) (upper-bound y)))            ; + + - -
              (make-interval (* (upper-bound x) (lower-bound y)) (* (upper-bound x) (upper-bound y))))           ; + + - + 
          (make-interval (* (lower-bound x) (lower-bound y)) (* (upper-bound x) (upper-bound y))))))             ; + + + +


; exercise 2.12
(define (make-center-width c w)
  (make-interval (- c w) (+ c w)))
(define (center i)
  (/ (+ (lower-bound i) (upper-bound i)) 2))
(define (width i)
  (/ (- (upper-bound i) (lower-bound i)) 2))

(define (make-center-percent c p)
  (let ((margin (* c (/ p 100))))
    (make-interval (- c margin) (+ c margin))))

(define (percent i)
  (* 100 (width i) (/ 1 (center i))))

; lower = c - c * (p / 100)
; upper = c + c * (p / 100)
; w = (upper - lower) / 2
;   = c * (p / 100)
; 100 * w = c * p
; -> p = 100 * w * (1 / c)


; exercise 2.13
; c_x, w_x, p_x -> (c_x - w_x, c_x + w_x), p_x = (100 * w_x) / c_x (very small)
; c_y, w_y, p_y -> (c_y - w_y, c_y + w_y)

; percentage tolerance of product or x and y
; (assuming all numbers are positive, ++++ -> lb(x)*lb(y), ub(x)*ub(y))
; percentage tolerance of ((Cx-Wx)(Cy-Wy), (Cx+Wx)(Cy+Wy)), let this new interval be z
; Pz = (100 * Wz) / Cz
; 2Wz = (Cx+Wx)(Cy+Wy)-(Cx-Wx)(Cy-Wy) = (CxCy+CxWy+WxCy+WxWy)-(CxCy-CxWy-WxCy+WxWy) = 2CxWy+2WxCy
;     -> Wz = CxWy+WxCy
; 2Cz = (Cx+Wx)(Cy+Wy)+(Cx-Wx)(Cy-Wy) = 2CxCy + 2WxWy
;     -> Cz = CxCy + WxWy
; Reformulating Pz,
; Pz = 100(CxWy+WxCy) / CxCy + WxWy
;    = 100*CxWy / (CxCy + WxWy) + 100*WxCy / (CxCy + WxWy)
;    = (assuming Wx ~ 0, Wy ~ 0)
;    ~ 100*Wy / Cy + 100*Wx / Cx
;    = Py + Px
; Thus, Pz ~ Px + Py given that Wx, Wy are in the neighborhood of 0


; exercise 2.14
(define (par1 r1 r2)
  (div-interval (mul-interval r1 r2)
                (add-interval r1 r2)))

(define (par2 r1 r2)
  (let ((one (make-interval 1 1)))
    (div-interval
     one (add-interval (div-interval one r1)
                       (div-interval one r2)))))


#|
(define r1 (make-center-percent 10.0 10))
(define r2 (make-center-percent 1.0 10))

(display r1)
(newline)
(display r2)
(newline)
(display (par1 r1 r2))
(newline)
(display (par2 r1 r2))
(newline)
(display (div-interval r1 r1))
|#