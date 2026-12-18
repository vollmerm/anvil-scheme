#lang racket/base

(require racket/match
         racket/set
         nanopass/base
         "../languages.rkt"
         "lattice.rkt"
         "transfer.rkt")

(provide check-procedure)

(define (fresh? scope xs)
  (and (= (length xs) (set-count (list->seteq xs)))
       (not (ormap (lambda (x) (set-member? scope x)) xs))))

(define (check-procedure params body approx)
  (define (atom a) (atom-approx approx a))
  (define (refines? refine a x)
    (leb (refine (atom a)) (approx x)))
  (define (jump-argument? at-join a y)
    (and (leb (atom a) (approx y))
         (subset? (names (approx y)) at-join)))
  (define (check scope joins e)
    (nanopass-case (Lanf Expr) e
      [(let ,x ,r ,e)
       (and (fresh? scope (list x))
            (leb (transfer approx r) (approx x))
            (check (set-add scope x) joins e))]
      [(join ,k (,x* ...) ,e0 ,e1)
       (and (fresh? scope x*)
            (check (set-union scope (list->seteq x*)) joins e0)
            (check scope (hash-set joins k (cons x* scope)) e1))]
      [(loop ,k (,x* ...) ,e0 ,e1)
       (define inner (hash-set joins k (cons x* scope)))
       (and (fresh? scope x*)
            (check (set-union scope (list->seteq x*)) inner e0)
            (check scope inner e1))]
      [(jump ,k ,a* ...)
       (match (hash-ref joins k #f)
         [(cons ys at-join)
          (and (fresh? at-join ys)
               (= (length ys) (length a*))
               (andmap (lambda (a y) (jump-argument? at-join a y)) a* ys))]
         [#f #f])]
      [(if ,a ,e0 ,e1)
       (match (atom a)
         ['bot #t]
         [(constant #f) (check scope joins e1)]
         [(constant _) (check scope joins e0)]
         [_ (and (check scope joins e0) (check scope joins e1))])]
      [(case-pair ,a (,x0 ,e0) (,x1 ,e1))
       (and (fresh? scope (list x0 x1))
            (refines? refine-pair a x0)
            (refines? refine-not-pair a x1)
            (check (set-add scope x0) joins e0)
            (check (set-add scope x1) joins e1))]
      [(case-null ,a (,x0 ,e0) (,x1 ,e1))
       (and (fresh? scope (list x0 x1))
            (refines? refine-null a x0)
            (refines? refine-not-null a x1)
            (check (set-add scope x0) joins e0)
            (check (set-add scope x1) joins e1))]
      [else #t]))
  (and (fresh? (seteq) params)
       (andmap (lambda (p) (leb 'top (approx p))) params)
       (check (list->seteq params) (hash) body)))
