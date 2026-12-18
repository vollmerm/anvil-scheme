#lang racket/base

(require racket/match
         racket/set)

(provide (struct-out constant)
         (struct-out pair-of)
         current-shape-depth
         any-pair
         list-pair
         empty-list
         leb
         join
         limit
         keep-names
         names)

(struct constant (value) #:transparent)
(struct pair-of (car car-name cdr cdr-name) #:transparent)

(define current-shape-depth (make-parameter 2))

(define any-pair (pair-of 'top #f 'top #f))
(define list-pair (pair-of 'top #f 'list #f))
(define empty-list (constant '()))

(define (name-leb n m)
  (or (not m) (eq? n m)))

(define (leb a b)
  (match* (a b)
    [('bot _) #t]
    [(_ 'top) #t]
    [((constant c) (constant c*)) (equal? c c*)]
    [((constant '()) 'list) #t]
    [('list 'list) #t]
    [((pair-of a1 n1 a2 n2) (pair-of b1 m1 b2 m2))
     (and (leb a1 b1) (name-leb n1 m1) (leb a2 b2) (name-leb n2 m2))]
    [((pair-of _ _ a2 _) 'list) (leb a2 'list)]
    [(_ _) #f]))

(define (list-shaped? a)
  (match a
    ['bot #t]
    ['list #t]
    [(constant '()) #t]
    [(pair-of _ _ d _) (list-shaped? d)]
    [_ #f]))

(define (same-name n m)
  (and (eq? n m) n))

(define (join a b)
  (cond
    [(eq? a 'bot) b]
    [(eq? b 'bot) a]
    [(equal? a b) a]
    [(and (pair-of? a) (pair-of? b))
     (pair-of (join (pair-of-car a) (pair-of-car b))
              (same-name (pair-of-car-name a) (pair-of-car-name b))
              (join (pair-of-cdr a) (pair-of-cdr b))
              (same-name (pair-of-cdr-name a) (pair-of-cdr-name b)))]
    [(and (list-shaped? a) (list-shaped? b)) 'list]
    [else 'top]))

(define (depth a)
  (match a
    [(pair-of a1 _ a2 _) (add1 (max (depth a1) (depth a2)))]
    [_ 0]))

(define (limit a k)
  (cond
    [(<= (depth a) k) a]
    [(<= k 0) (if (list-shaped? a) list-pair any-pair)]
    [else
     (match-define (pair-of a1 n1 a2 n2) a)
     (pair-of (limit a1 (sub1 k)) n1 (limit a2 (sub1 k)) n2)]))

(define (keep-names a keep?)
  (define (keep n) (and n (keep? n) n))
  (match a
    [(pair-of a1 n1 a2 n2)
     (pair-of (keep-names a1 keep?) (keep n1) (keep-names a2 keep?) (keep n2))]
    [_ a]))

(define (names a)
  (match a
    [(pair-of a1 n1 a2 n2)
     (set-union (if n1 (seteq n1) (seteq))
                (if n2 (seteq n2) (seteq))
                (names a1)
                (names a2))]
    [_ (seteq)]))
