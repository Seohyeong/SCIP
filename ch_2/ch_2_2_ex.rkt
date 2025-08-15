#lang sicp
;#lang racket/base

(define my-list (list 1 2 3 4))

(define (list-ref items n)
  (if (= n 0)
      (car items)
      (list-ref (cdr items) (- n 1))))

; length in recursive way
(define (length items)
  (if (null? items)
      0
      (+ 1 (length (cdr items)))))

; length in iterative way
(define (length-iter items)
  (define (iter a count)
    (if (null? a)
        count
        (iter (cdr a) (+1 count))))
  (iter items 0))

; append
(define (append list1 list2)
  (if (null? list1)
      list2
      (cons (car list1) (append (cdr list1) list2))))


; exercise 2.17
(define (last-pair a)
  (if (null? (cdr a))
      (list (car a))
      (last-pair (cdr a))))

;(last-pair (list 23 72 149 34))


; exercise 2.18
;(car (list 23 72 149 34)) -> element
;(cdr (list 23 72 149 34)) -> list
(define (reverse a)
  (define (iter a b)
    (if (null? a)
        b
        (iter (cdr a) (cons (car a) b))))
  (iter (cdr a) (list (car a))))

;(reverse (list 1 4 9 16 25))

; exercies 2.19
(define us-coins (list 50 25 10 5 1))
(define uk-coins (list 100 50 20 10 5 2 1 0.5))

(define (cc amount coin-values)
  (cond ((= amount 0) 1)
        ((or (< amount 0) (no-more? coin-values)) 0)
        (else
         (+ (cc amount
                (except-first-denomination
                 coin-values)) ; using all but the first denomination -> amount
            (cc (- amount
                   (first-denomination
                    coin-values)) ; using all -> amount - first denomination
                coin-values)))))

; first-denomination, except-first-denomination, no-more?
(define (first-denomination coin-values)
  (car coin-values)) ; returns a value

(define (except-first-denomination coin-values)
  (cdr coin-values)) ; returns a list

(define (no-more? coin-values)
  (null? coin-values))

;(cc 100 us-coins)
;(cc 100 (reverse us-coins))


; exercise 2.20
(define (same-parity x . y)
  (define rmd (remainder x 2))
  (define (iter seq res)
    (if (null? seq)
        res
        (if (= rmd (remainder (car seq) 2))
            (iter (cdr seq) (append res (list (car seq))))
            (iter (cdr seq) res))))
  (iter y (list x)))

;(same-parity 1 2 3 4 5 6 7)
;(same-parity 2 3 4 5 6 7)

#|
; map
(define (map proc items)
  (if (null? items)
      nil
      (cons (proc (car items))
            (map proc (cdr items)))))

(define (scale-list items factor)
  (map (lambda (x) (* x factor))
       items))
|#

; exercise 2.21
(define (square-list items)
  (if (null? items)
      nil
      (cons (* (car items) (car items)) (square-list (cdr items)))))

(define (square-list-map items)
  (map (lambda (x) (* x x)) items))

;(square-list (list 1 2 3 4))
;(square-list-map (list 1 2 3 4))


; exercies 2.22
; (cons (square (car things)) is reversing the order
; it will give a list of two elements where the first one is a list of list of ...
; and the second one being a number e.g. (((a) b) c).... z)


; exercise 2.23
#|
(define (for-each proc items)
  (define (next-step seq)
    (proc (car seq))
    (iter (cdr seq)))
  (define (iter seq)
    (if (not (null? seq))
        (next-step seq)))
  (iter items))
|#

(define (for-each proc items)
  (if (not (null? items))
      (begin (proc (car items))
             (for-each proc (cdr items)))))

#|
(for-each (lambda (x)
            (newline)
            (display x))
          (list 57 321 88))
|#


; tree
(define (count-leaves x)
  (cond ((null? x) 0)
        ((not (pair? x)) 1)
        (else (+ (count-leaves (car x))
                 (count-leaves (cdr x))))))

; exercise 2.24
;(list 1 (list 2 (list 3 4)))
;(1 (2 (3 4)))
;     /   \
;    1  (2 (3 4))
;          /   \
;         2   (3 4)
;              / \
;             3  4


; exercise 2.25
#|
(define a '(1 3 (5 7) 9))
(car (cdr (car (cdr (cdr a)))))

(define b '((7)))
(car (car b))

(define c '(1 (2 (3 (4 (5 (6 7)))))))
(car (cdr (car (cdr (car (cdr (car (cdr (car (cdr (car (cdr c))))))))))))
|#


; exercise 2.26
;(define x (list 1 2 3))
;(define y (list 4 5 6))

;(append x y) ; (1 2 3 4 5 6)
;(cons x y) ; ((1 2 3) 4 5 6)
;(list x y) ; ((1 2 3) (4 5 6))


; exercise 2.27
(define (deep-reverse lst)
  (cond ((null? lst) nil)
        ((pair? (car lst))
         (append (deep-reverse (cdr lst)) (list (deep-reverse (car lst)))))
        (else
         (append (deep-reverse (cdr lst)) (list (car lst))))))

;(define x (list (list 1 2) (list 3 4)))
;(reverse x)
;(deep-reverse x)


; exercise 2.28
(define (fringe lst)
  (cond ((null? lst) nil)
        ((pair? (car lst))
         (append (fringe (car lst)) (fringe (cdr lst))))
        (else
         (append (list (car lst)) (fringe (cdr lst))))))

;(define x (list (list 1 2) (list 3 4)))
;(fringe x)
;(fringe (list x x))

;(define y (list 1 (list 2 (list 3 4))))
;(fringe y)


; exercise 2.29
(define (make-mobile left right)
  (list left right))

(define (make-branch length structure)
  (list length structure))

; a)
;         mobile
;        /     \
;   left-b     right-b
;    /  \        /  \
; len  struct  len  struct
(define (left-branch mobile) (car mobile))
(define (right-branch mobile) (car (cdr mobile)))

(define (branch-length branch) (car branch))
(define (branch-structure branch) (car (cdr branch)))

; b)
; take branch as an input
(define (total-weight mobile)
  (cond ((null? mobile) 0)
        ((not (pair? mobile)) mobile)
        (else (+ (total-weight (branch-structure (left-branch mobile)))
                 (total-weight (branch-structure (right-branch mobile)))))))

;(define a (make-mobile (make-branch 2 3) (make-branch 2 3))) 
;(total-weight a)

; c)
(define (torque branch)
  (* (branch-length branch)
     (total-weight (branch-structure branch))))

(define (is-balanced? mobile)
  (if (not (pair? mobile))
      true
      (and (= (torque (left-branch mobile)) (torque (right-branch mobile)))
           (is-balanced? (branch-structure (left-branch mobile)))
           (is-balanced? (branch-structure (right-branch mobile))))))

; d)
; (define (right-branch mobile) (car (cdr mobile))) -> (cdr mobile)
; (define (branch-structure branch) (car (cdr branch))) -> (cdr branch)


;  mapping over trees
(define (scale-tree tree factor)
  (cond ((null? tree) nil)
        ((not (pair? tree)) (* tree factor))
        (else (cons (scale-tree (car tree) factor)
                    (scale-tree (cdr tree) factor)))))

(define (scale-tree-map tree factor)
  (map (lambda (sub-tree)
         (if (pair? sub-tree)
             (scale-tree-map sub-tree factor)
             (* sub-tree factor)))
       tree))


; exercise 2.30
(define (square-tree tree)
  (cond ((null? tree) nil)
        ((not (pair? tree)) (* tree tree))
        (else (cons (square-tree (car tree))
                    (square-tree (cdr tree))))))

(define (square-tree-map tree)
  (map (lambda (sub-tree)
         (if (pair? sub-tree)
             (square-tree-map sub-tree)
             (* sub-tree sub-tree)))
       tree))

;(square-tree-map (list 1 (list 2 (list 3 4) 5) (list 6 7)))


; exercise 2.31
(define (tree-map proc tree)
  (map (lambda (sub-tree)
         (if (pair? sub-tree)
             (tree-map proc sub-tree)
             (proc sub-tree)))
       tree))

(define (scale-tree-improv tree)
  (define (scale x)
    (* x 2)) ; factor = 2
  (tree-map scale tree))

(define (square-tree-improv tree) (tree-map (lambda (x) (* x x)) tree))

;(square-tree-improv (list 1 (list 2 (list 3 4) 5) (list 6 7)))
;(scale-tree-improv (list 1 (list 2 (list 3 4) 5) (list 6 7)))


; exercise 2.32
; appending (car s) to rest
(define (subsets s)
  (if (null? s)
      (list nil)
      (let ((rest (subsets (cdr s))))
        (append rest (map (lambda (lst)
                            (cons (car s) lst))
                          rest)))))

;(subsets (list 1 2 3))


; filter
(define (filter predicate sequence)
  (cond ((null? sequence) nil)
        ((predicate (car sequence))
         (cons (car sequence)
               (filter predicate (cdr sequence))))
        (else (filter predicate (cdr sequence)))))

(define (odd? x)
  (= (remainder x 2) 1))
;(filter odd? (list 1 2 3 4 5))

; accumulate (fold-right)
(define (accumulate op initial sequence)
  (if (null? sequence)
      initial
      (op (car sequence)
          (accumulate op initial (cdr sequence)))))

;(accumulate + 0 (list 1 2 3 4 5))

(define (enumerate-interval low high)
  (if (> low high)
      nil
      (cons low (enumerate-interval (+ low 1) high))))

(define (enumerate-tree tree)
  (cond ((null? tree) nil)
        ((not (pair? tree)) (list tree))
        (else (append (enumerate-tree (car tree))
                      (enumerate-tree (cdr tree))))))


; exercise 2.33
(define (mapp p sequence)
  (accumulate (lambda (x y) (cons (p x) y)) nil sequence))
(define (appendd seq1 seq2)
  (accumulate cons seq2 seq1))
(define (lengthh sequence)
  (accumulate (lambda (x y) (+ y 1)) 0 sequence))


; exercise 2.34
(define (horner-eval x coefficient-sequence)
  (accumulate (lambda (this-coeff higher-terms) (+ (* higher-terms x) this-coeff))
              0
              coefficient-sequence))

; 1+3x+5x^3+x^5 -> (1 3 0 5 0 1)
; ((((1x + 0)x + 5)x + 0)x + 3)x + 1

;(horner-eval 2 (list 1 3 0 5 0 1))
;(horner-eval 2 (list 2 3 0 5 0 1))
;(horner-eval 2 (list 1 3 0 5 0 2))


; exercise 2.35

#|
(define (count-leaves x)
  (cond ((null? x) 0)
        ((not (pair? x)) 1)
        (else (+ (count-leaves (car x))
                 (count-leaves (cdr x))))))
|#

(define (count-leaves-acc t)
  (accumulate + 0 (map (lambda (node)
                         (if (pair? node)
                             (count-leaves-acc node)
                             1))
                       t)))

;(count-leaves-acc (list 1 (list 2 (list 3 4))))


; exercise 2.36
(define (accumulate-n op init seqs)
  (if (null? (car seqs))
      nil
      (cons (accumulate op init (map car seqs))
            (accumulate-n op init (map cdr seqs)))))

;(define s (list (list 1 2 3) (list 4 5 6) (list 7 8 9) (list 10 11 12)))
;(accumulate-n + 0 s)


; exercise 2.37
;dot-product
(define (dot-product v w)
  (accumulate + 0 (map * v w)))

;matrix X vector
(define (matrix-*-vector m v)
  (map (lambda (w) (dot-product v w)) m))

(define m (list (list 1 2) (list 3 4)))
(define v (list 1 1))
;   (1 2) (1)
;   (3 4) (1)
;(matrix-*-vector m v)

;transpose
(define (transpose mat)
  (accumulate-n cons nil mat))


;matrix X matrix
(define (matrix-*-matrix m n)
  (let ((cols (transpose n)))
    (map (lambda (w) (matrix-*-vector cols w)) m)))

; (1 2) (1 2)    (1 2) (1 2)         (1 2)    (1 3) (1)    (1 3) (3)
; (3 4) (3 4)  =       (3 4) + (3 4) (3 4) =  (2 4) (2) +  (2 4) (4)
;                 (1 2) (1)   (1 2) (3)
;              =  (3 4) (2) + (3 4) (4)


; exercise 2.38
; fold-right
(define (fold-right op initial sequence)
  (if (null? sequence)
      initial
      (op (car sequence)
          (accumulate op initial (cdr sequence)))))

; fold-left
(define (fold-left op initial sequence)
  (define (iter result rest)
    (if (null? rest)
        result
        (iter (op result (car rest))
              (cdr rest))))
  (iter initial sequence))

;(fold-right / 1.0 (list 1 2 3)) ; 1 -> 3/1 -> 2/3 -> 3/2
;(fold-left / 1.0 (list 1 2 3)) ; 1/1 -> 1/2 -> 1/6
;(fold-right list nil (list 1 2 3)) ; (list (list (list 3 ()) 2) 1)
;(fold-left list nil (list 1 2 3)) ; (list (list (() list 1) 2) 3)

; (op x y) == (op y x) should be met


; exercise 2.39
(define (reverse-r sequence)
  (fold-right (lambda (x y) (append y (list x))) nil sequence)) ; x: car seq, y: result

(define (reverse-l sequence)
  (fold-left (lambda (x y) (cons y x)) nil sequence)) ; x: result, y: car seq

;(reverse-r (list 1 2 3 4 5))
;(reverse-l (list 1 2 3 4 5))


; exercise 2.40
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

(define (flatmap proc seq)
  (accumulate append nil (map proc seq)))

(define (prime-sum? pair)
  (prime? (+ (car pair) (cadr pair))))

(define (make-pair-sum pair)
  (list (car pair) (cadr pair) (+ (car pair) (cadr pair))))

#|
(define (prime-sum-pairs n)
  (map make-pair-sum
       (filter prime-sum? (flatmap
                           (lambda (i)
                             (map (lambda (j) (list i j))
                                  (enumerate-interval 1 (- i 1))))
                           (enumerate-interval 1 n)))))

(prime-sum-pairs 5)
|#

(define (unique-pairs n)
  (flatmap (lambda (i)
             (map (lambda (j) (list i j))
                  (enumerate-interval 1 (- i 1))))
           (enumerate-interval 1 n)))

(define (prime-sum-pairs n)
  (map make-pair-sum
       (filter prime-sum? (unique-pairs n))))

;(prime-sum-pairs 5) ; ((2 1 3) (3 2 5) (4 1 5) (4 3 7) (5 2 7))


; exercise 2.41
; procedure of expanding triplets
(define (unique-triples n)
  (flatmap
   (lambda (i)
     (flatmap ; need flatmap because it's getting a list of lists
      (lambda (j)
        (map
         (lambda (k) (list i j k))
         (enumerate-interval 1 (- j 1))))
      (enumerate-interval 1 (- i 1))))
   (enumerate-interval 1 n)))

; main function
(define (s-sum-triples n s)
  (filter
   (lambda (seq) (= s (accumulate + 0 seq))) ; s-sum? inline
   (unique-triples n)))

;(s-sum-triples 3 5)


; exercise 2.42

; (row, column)
; ((3 1) (7 2) (2 3) (8 4) (5 5) (1 6) (4 7) (6 8))

(define (queens board-size)
  (define (queen-cols k)
    (if (= k 0)
        (list empty-board)
        (filter
         (lambda (positions) (safe? k positions))
         (flatmap
          (lambda (rest-of-queens)
            (map (lambda (new-row)
                   (adjoin-position
                    new-row k rest-of-queens))
                 (enumerate-interval 1 board-size)))
          (queen-cols (- k 1))))))
  (queen-cols board-size))

(define empty-board nil)

; rest-of-queens: a single board position
(define (adjoin-position new-row k rest-of-queens)
  (cons (list new-row k) rest-of-queens))

; positions: a single board position (queen in ther kth column is safe or not)
; always (car positions) that has to be checked
(define (safe? k positions)
  ; (r, k) is the one being tested
  (define r
    (car (car positions)))
  ; check if r is already taken or not
  (define (same-row?)
    ;(display "same-row?")
    (accumulate (lambda (x y) ; x: (row, col), y: result
                  (or y (= r (car x))))
                false
                (cdr positions)))
  (define (same-diag?)
    (accumulate (lambda (x y)
                  (or y (= (abs (- (car x) r)) (abs (- (cadr x) k)))))
                false
                (cdr positions)))
  (and (not (same-row?)) (not (same-diag?))))


; exercise 2.44
; below a b: a is below b
(define (right-split painter n)
  (if (= n 0)
      painter
      (let ((smaller (right-split painter (- n 1))))
        (beside painter (below smaller smaller)))))

(define (up-split painter n)
  (if (= n 0)
      painter
      (let ((smaller (up-split painter (- n 1))))
        (below painter (beside smaller smaller)))))

(#%require sicp-pict)
;(paint (up-split einstein 4))


; exercise 2.45
(define (split op1 op2)
  (lambda (painter n)
    (if (= n 0)
        painter
        (let ((smaller ((split op1 op2) painter (- n 1))))
          (op1 painter (op2 smaller smaller))))))

(define new-right-split (split beside below))
(define new-up-split (split below beside))

;(paint (new-right-split einstein 4))
;(paint (new-up-split einstein 4))


; exercise 2.46
(define (make-vect xcor ycor) (cons xcor ycor))
(define (xcor-vect v) (car v))
(define (ycor-vect v) (cadr v))
(define (add-vect v w)
  (make-vect (+ (xcor-vect v) (xcor-vect w))
             (+ (ycor-vect v) (ycor-vect w))))
(define (sub-vect v w)
  (make-vect (- (xcor-vect v) (xcor-vect w))
             (- (ycor-vect v) (ycor-vect w))))
(define (scale-vect v s)
  (make-vect (* s (xcor-vect v))
             (* s (ycor-vect v))))


; exercies 2.47
; first one
;(define (org-f frame) (car frame))
;(define (edge1-f frame) (cadr frame))
;(define (edge2-f frame) (cadr (cdr frame)))
;((org) (edg1) (edg2))
; (a . (b . (c . nil)))

; second one
;(define (make-frame origin edge1 edge2)
;  (cons origin (cons edge1 edge2)))
;(define (origin-frame frame) (car frame))
;(define (edge1-frame frame) (car (cdr frame)))
;(define (edge2-frame frame) (cdr (cdr frame)))
;((org) ((edg1) (edg2)))
; (a . (b . c))


; exercise 2.48
(define (make-segment s e) (cons s e))
(define (start-segment seg) (car seg))
(define (end-segment seg) (cdr seg))


; exercise 2.49
; a)
(define outline
  (segments->painter
   (list (segment (vect 0.0 0.0) (vect 1.0 0.0))
         (segment (vect 0.0 0.0) (vect 0.0 1.0))
         (segment (vect 1.0 0.0) (vect 1.0 1.0))
         (segment (vect 0.0 1.0) (vect 1.0 1.0)))))

; b)
(define X
  (segments->painter
   (list (segment (vect 0.0 0.0) (vect 1.0 1.0))
         (segment (vect 0.0 1.0) (vect 1.0 0.0)))))