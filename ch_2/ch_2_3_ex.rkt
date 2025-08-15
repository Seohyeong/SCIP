#lang sicp

; exercise 2.53
#|
(list 'a 'b 'c) ; (a b c)
(list (list 'george)) ; ((george))
(cdr '((x1 x2) (y1 y2))) ; ((y1 y2))
(cadr '((x1 x2) (y1 y2))) ; (y1 y2)
(pair? (car '(a short list))) ; #f
(memq 'red '((red shoes) (blue socks))) ; #f
(memq 'red '(red shoes blue socks)) ; (red shoes blue socks)
|#


; exercise 2.54
(define (equal? list1 list2)
  (cond ((and (not (pair? list1)) (not (pair? list2))) (eq? list1 list2))
        ((and (pair? list1) (pair? list2))
         (and (equal? (car list1) (car list2)) (equal? (cdr list1) (cdr list2))))
        (else false)))


; exercise 2.55
;(car ''abracadabra)
;(car (quote (quote abracadabra)))


; exercise 2.56
(define (variable? x) (symbol? x))
(define (same-variable? v1 v2)
  (and (variable? v1) (variable? v2) (eq? v1 v2)))

(define (=number? exp num) (and (number? exp) (= exp num)))

(define (make-sum a1 a2)
  (cond ((=number? a1 0) a2)
        ((=number? a2 0) a1)
        ((and (number? a1) (number? a2)) (+ a1 a2))
        (else (list '+ a1 a2))))
(define (make-product m1 m2)
  (cond ((or (=number? m1 0) (=number? m2 0)) 0)
        ((=number? m1 1) m2)
        ((=number? m2 1) m1)
        ((and (number? m1) (number? m2)) (* m1 m2))
        (else (list '* m1 m2))))
(define (make-exponentiation b e)
  (cond ((=number? e 0) 1)
        ((=number? e 1) b)
        ((=number? b 0) 0)
        ((=number? b 1) 1)
        (else (list '** b e))))

#|
(define (sum? x) (and (pair? x) (eq? (car x) '+)))
(define (addend s) (cadr s))
; (define (augend s) (caddr s))
(define (augend s)
  (if (null? (cdddr s))
      (caddr s)
      (cons '+ (cddr s))))

(define (product? x) (and (pair? x) (eq? (car x) '*)))
(define (multiplier p) (cadr p))
; (define (multiplicand p) (caddr p))
(define (multiplicand p)
  (if (null? (cdddr p))
      (caddr p)
      (cons '* (cddr p))))
|#

(define (exponentiation? x) (and (pair? x) (eq? (car x) '**)))
(define (base e) (cadr e))
(define (exponent e) (caddr e))

; deriv
(define (deriv exp var)
  (cond ((number? exp) 0)
        ((variable? exp) (if (same-variable? exp var) 1 0))
        ((sum? exp) (make-sum (deriv (addend exp) var)
                              (deriv (augend exp) var)))
        ((product? exp)
         (make-sum (make-product (multiplier exp)
                                 (deriv (multiplicand exp) var))
                   (make-product (deriv (multiplier exp) var)
                                 (multiplicand exp))))
        ((exponentiation? exp)
         (make-product (make-product (exponent exp)
                                     (make-exponentiation (base exp)
                                                       (- (exponent exp) 1)))
                       (deriv (base exp) var)))
        (else (error "unknown expression type: DERIV" exp))))
; (x+3)xy = x^2y + 3xy
; dx: 2xy + 3y
; dy: x^2 + 3x


; exercise 2.58
; a) (x + (3 * (x + (y + 2)))) = 4x + 3y + 6 -> dx: 4, dy: 3
#|
(define (sum? x) (and (pair? x) (eq? (cadr x) '+)))
(define (addend s) (car s))
(define (augend s) (caddr s))

(define (product? x) (and (pair? x) (eq? (cadr x) '*)))
(define (multiplier p) (car p))
(define (multiplicand p) (caddr p))
|#

; b) (x + (3 * (x + (y + 2)))) = (x + 3 * (x + y + 2))
; (x + 3 * (x + y + 2))
; (x * 3 + x + y + 2)
(define (sum? x) (and (pair? x) (eq? (cadr x) '+)))
(define (addend s) (car s))
(define (augend s)
  (if (and (pair? (cddr s)) (null? (cdddr s))) ; nested list
      (caddr s) ; get rid of the outer ()
      (cddr s)))

(define (product? x) (and (pair? x) (eq? (cadr x) '*)))
(define (multiplier p) (car p))
(define (multiplicand p)
    (if (and (pair? (cddr p)) (null? (cdddr p))) ; nested list
      (caddr p) ; get rid of the outer ()
      (cddr p)))


; exercise 2.59
(define (element-of-set? x set)
  (cond ((null? set) false)
        ((equal? x (car set)) true)
        (else (element-of-set? x (cdr set)))))

; adjoin-set
(define (adjoin-set x set)
  (if (element-of-set? x set)
      set
      (cons x set)))

; intersection
(define (intersection-set set1 set2)
  (cond ((or (null? set1) (null? set2)) '())
        ((element-of-set? (car set1) set2)
         (cons (car set1) (intersection-set (cdr set1) set2)))
        (else (intersection-set (cdr set1) set2))))

; union
(define (union-set set1 set2)
  (define (join s1 s2) ; assume s1 < s2
    (cond ((null? s1) s2)
          ((element-of-set? (car s1) s2)
           (join (cdr s1) s2))
          (else (join (cdr s1) (cons (car s1) s2)))))
  (if (<= (length set1) (length set2))
      (join set1 set2)
      (join set2 set1)))


; exercise 2.60
; element-of-set?: ~O(n) (same complexity, same implementation)
; adjoin-set: ~O(n) (O(n^2) -> O(n), no more element-of-set?)
(define (new-adjoin-set x set) (cons x set))
; union-set: ~O(n) (O(n^2) -> O(n), no more element-of-set?)
(define (new-union-set set1 set2) (append set1 set2))
; intersection-set: ~O(n^3) (O(n^2) -> O(n^3), additional step of removing)
(define (remove x set)
  (define (iter seq result)
    (if (= x (car seq))
        (append result (cdr seq))
        (iter (cdr seq) (cons (car seq) result))))
  (iter set '()))

(define (new-intersection-set set1 set2)
  (cond ((or (null? set1) (null? set2)) '())
        ((element-of-set? (car set1) set2)
         (cons (car set1) (intersection-set (cdr set1) (remove (car set1) set2))))
        (else (intersection-set (cdr set1) set2))))


; exercise 2.61
#|
(define (ordered-adjoin-set x set)
  (define (iter seq-l seq-r) ; set = append seq-l seq-r (seq-r starts from set)
    (cond ((null? seq-r) (list x))
          ((= x (car seq-r)) set)
          ; insert x inbetween seq-l and seq-r
          ((< x (car seq-r)) (append seq-l (cons x seq-r)))
          (else (iter (append seq-l (list (car seq-r))) (cdr seq-r)))))
  (iter '() set))
|#

(define (ordered-adjoin-set x set)
  (cond ((null? set) (list x))
        ((= x (car set)) set)
        ((< x (car set)) (cons x set))
        ((> x (car set)) (cons (car set) (ordered-adjoin-set x (cdr set))))))

; exercise 2.62
;O(n) implementation of union-set on ordered set
#|
(define (ordered-union-set set1 set2)
  (define (iter set1 set2 result)
    (cond ((and (null? set1) (null? set2)) result)
          ((null? set1) (append result set2))
          ((null? set2) (append result set1))
          (else
           (let ((x1 (car set1)) (x2 (car set2)))
             (cond ((= x1 x2)
                    (iter (cdr set1) (cdr set2) (append result (list x1))))
                   ((< x1 x2)
                    (iter (cdr set1) set2 (append result (list x1))))
                   ((> x1 x2)
                    (iter set1 (cdr set2) (append result (list x2)))))))))
  (iter set1 set2 '()))
|#

(define (ordered-union-set set1 set2)
  (cond ((null? set1) set2)
        ((null? set2) set1)
        ((= (car set1) (car set2))
         (cons (car set1) (ordered-union-set (cdr set1) (cdr set2))))
        ((< (car set1) (car set2))
         (cons (car set1) (ordered-union-set (cdr set1) set2)))
        ((> (car set1) (car set2))
         (cons (car set2) (ordered-union-set set1 (cdr set2))))))


; exercise 2.63
(define (entry tree) (car tree))
(define (left-branch tree) (cadr tree))
(define (right-branch tree) (caddr tree))
(define (make-tree entry left right)
  (list entry left right))

(define (tree->list-1 tree)
  (if (null? tree)
      '()
      (append (tree->list-1 (left-branch tree))
              (cons (entry tree)
                    (tree->list-1 (right-branch tree))))))

(define (tree->list-2 tree)
  (define (copy-to-list tree result-list)
    (if (null? tree)
        result-list
        (copy-to-list (left-branch tree)
                      (cons (entry tree)
                            (copy-to-list (right-branch tree) result-list)))))
  (copy-to-list tree '()))
; copy-to-list (3 1 5) (7 (copy-to-list (9 () 11) ()))
; copy-to-list (3 1 5) (7 (9 (copy-to-list (11 () ())))))


(define tree1
  (list 7 (list 3 (list 1 '() '()) (list 5 '() '())) (list 9 '() (list 11 '() '()))))
(define tree2
  (list 3 (list 1 '() '()) (list 7 (list 5 '() '()) (list 9 '() (list 11 '() '())))))
(define tree3
  (list 5 (list 3 (list 1 '() '()) '()) (list 9 (list 7 '() '()) (list 11 '() '()))))

; a)
; both are in-order traverse
;(tree->list-1 tree1)
;(tree->list-2 tree1)
;(tree->list-1 tree2)
;(tree->list-2 tree2)
;(tree->list-1 tree3)
;(tree->list-2 tree3)

; b)
; Both has O(n) complexity?


; exercise 2.64
; a)
; This is an iterative procedure where left-tree is the tree with the left half given the elts and n
; and right-tree is the tree with the right half given the elts and n.
; The final tree is constructued as cons (make-tree middle-entry left-tree right-tree) and
; left(right()-tree again breaks down into left-tree, mid-entry, and right-tree of itself, thus iterative.
; As right-result gets calculated with partial-tree procedure, whatever has been leftover from
; constructing left-tree is being passed as an argument with right-size.
; This will form remaining-elts at the end of the procedure.

; b)
; O(n) as the procedure access every element in the list to convert the list into a tree
; cons is used, which is O(1)


; exercise 2.65
; O(n) implementation of union-set and intersection-set on balanced binary tree
; tree->list2: O(n), ordered-union(intersection)-set: O(n), list->tree: O(n) -> total: O(n)

;(define (bbt-union-set bbt1 bbt2)
;  (list->tree (ordered-union-set (tree->list2 bbt1) (tree->list2 bbt2))))

;(define (bbt-intersection-set bbt1 bbt2)
;  (list->tree (ordered-intersection-set (tree->list2 bbt1) (tree->list2 bbt2))))


; exercise 2.66
(define (key entry) (car entry))

(define (lookup given-key record-tree)
  (cond ((null? record-tree) false)
        ((equal? given-key (key (entry record-tree))) (entry record-tree))
        ((< given-key (key (entry record-tree)))
         (lookup given-key (left-branch record-tree)))
        ((> given-key (key (entry record-tree)))
         (lookup given-key (right-branch record-tree)))))

;(define record-tree '((7 a) ((3 b) ((1 c) () ()) ((5 d) () ())) ((9 e) () ((11 f) () ()))))
;(lookup 11 record-tree)


; huffman encoding trees
(define (make-leaf symbol weight) (list 'leaf symbol weight))
(define (leaf? object) (eq? (car object) 'leaf))
(define (symbol-leaf x) (cadr x))
(define (weight-leaf x) (caddr x))

(define (left-branch-huff tree) (car tree))
(define (right-branch-huff tree) (cadr tree))
(define (symbols tree)
  (if (leaf? tree)
      (list (symbol-leaf tree))
      (caddr tree)))
(define (weight tree)
  (if (leaf? tree)
      (weight-leaf tree)
      (cadddr tree)))

(define (make-code-tree left right)
  (list left
        right
        (append (symbols left) (symbols right))
        (+ (weight left) (weight right))))


(define (choose-branch bit branch)
  (cond ((= bit 0) (left-branch-huff branch))
        ((= bit 1) (right-branch-huff branch))
        (else (error "bad bit: CHOOSE-BRANCH" bit))))

(define (decode bits tree)
  (define (decode-1 bits current-branch)
    (if (null? bits)
        '()
        (let ((next-branch (choose-branch (car bits) current-branch)))
          (if (leaf? next-branch)
              (cons (symbol-leaf next-branch) (decode-1 (cdr bits) tree))
              (decode-1 (cdr bits) next-branch)))))
  (decode-1 bits tree))

(define (adjoin-set-huff x set)
  (cond ((null? set) (list x))
        ((< (weight x) (weight (car set))) (cons x set))
        (else (cons (car set) (adjoin-set-huff x (cdr set))))))

(define (make-leaf-set pairs)
  (if (null? pairs)
      '()
      (let ((pair (car pairs)))
        (adjoin-set-huff (make-leaf (car pair)
                               (cadr pair))
                    (make-leaf-set (cdr pairs))))))


; exercise 2.67
(define sample-tree
  (make-code-tree (make-leaf 'A 4)
                  (make-code-tree
                   (make-leaf 'B 2)
                   (make-code-tree
                    (make-leaf 'D 1)
                    (make-leaf 'C 1)))))
(define sample-message '(0 1 1 0 0 1 0 1 0 1 1 1 0))
; (A D A B B C A)


; exercise 2.68
(define (encode message tree)
  (if (null? message)
      '()
      (append (encode-symbol (car message) tree)
              (encode (cdr message) tree))))

(define (encode-symbol symbol current-branch)
  (cond ((and (leaf? current-branch) nil))
        ((element-of-set? symbol (symbols (left-branch-huff current-branch)))
         (cons 0 (encode-symbol symbol (left-branch-huff current-branch))))
        ((element-of-set? symbol (symbols (right-branch-huff current-branch)))
         (cons 1 (encode-symbol symbol (right-branch-huff current-branch))))
        (else (error "symbol doesn't exist in a tree"))))


; exercise 2.69
(define (generate-huffman-tree pairs)
  (successive-merge (make-leaf-set pairs)))

; make-leaf-set: pairs to ordered set of leaves (small -> large)
; successive-merge: use make-code-tree
(define (successive-merge leaf-pairs)
  (cond ((null? leaf-pairs) '())
        ((null? (cdr leaf-pairs)) (car leaf-pairs))
        (else (successive-merge
               (adjoin-set-huff (make-code-tree (car leaf-pairs) (cadr leaf-pairs))
                                (cddr leaf-pairs))))))

; (generate-huffman-tree '((A 4) (B 2) (C 1) (D 1)))


; exercise 2.70
; huffman tree
(define lyric-tree (generate-huffman-tree
 '((WAH 1) (BOOM 1) (A 2) (GET 2) (JOB 2) (SHA 3) (YIP 9) (NA 16))))

(define song 
   '(GET A JOB
     SHA NA NA NA NA NA NA NA NA
     GET A JOB
     SHA NA NA NA NA NA NA NA NA
     WAH YIP YIP YIP YIP YIP YIP YIP YIP YIP
     SHA BOOM))

; (length (encode song lyric-tree)) ; 84

; fixed-length code
; 8 symbols -> needs 3 bits per symbol (2^3)
; 36 symbols in the song -> 36 * 3 = 108 bits


; exercise 2.71
; 2^0, 2^1, 2^2, 2^3, 2^4 ...
; for n=5, we need a tree with depth 3 (most frequent: 1 bit, least frequent: 3 bits)
; for n=10, we need a tree with depth 4 (most frequent: 1 bit, least frequent: 4 bits)