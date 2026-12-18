#lang racket/base

(require racket/match
         racket/set
         nanopass/base
         "../languages.rkt"
         "lattice.rkt"
         "transfer.rkt")

(provide analyze-procedure
         approx-of)

(define (approx-of analysis)
  (lambda (x) (hash-ref analysis x 'bot)))

(define (analyze-procedure params body)
  (define analysis (make-hasheq))
  (define approx (approx-of analysis))
  (define changed? #f)
  (define (raise! x a)
    (define old (approx x))
    (define new (limit (join old a) (current-shape-depth)))
    (unless (equal? old new)
      (hash-set! analysis x new)
      (set! changed? #t)))
  (define (arms test then-arm else-arm)
    (match (atom-approx approx test)
      ['bot (void)]
      [(constant #f) (else-arm)]
      [(constant _) (then-arm)]
      [_ (then-arm) (else-arm)]))
  (define (walk e scope joins)
    (nanopass-case (Lanf Expr) e
      [(let ,x ,r ,e)
       (raise! x (transfer approx r))
       (walk e (set-add scope x) joins)]
      [(join ,k (,x* ...) ,e0 ,e1)
       (walk e0 (set-union scope (list->seteq x*)) joins)
       (walk e1 scope (hash-set joins k (cons x* scope)))]
      [(loop ,k (,x* ...) ,e0 ,e1)
       (define inner (hash-set joins k (cons x* scope)))
       (walk e0 (set-union scope (list->seteq x*)) inner)
       (walk e1 scope inner)]
      [(jump ,k ,a* ...)
       (match-define (cons ys at-join) (hash-ref joins k))
       (for ([y ys] [a a*])
         (raise! y (keep-names (atom-approx approx a) (lambda (n) (set-member? at-join n)))))]
      [(if ,a ,e0 ,e1)
       (arms a (lambda () (walk e0 scope joins)) (lambda () (walk e1 scope joins)))]
      [(case-pair ,a (,x0 ,e0) (,x1 ,e1))
       (raise! x0 (refine-pair (atom-approx approx a)))
       (raise! x1 (refine-not-pair (atom-approx approx a)))
       (walk e0 (set-add scope x0) joins)
       (walk e1 (set-add scope x1) joins)]
      [(case-null ,a (,x0 ,e0) (,x1 ,e1))
       (raise! x0 (refine-null (atom-approx approx a)))
       (raise! x1 (refine-not-null (atom-approx approx a)))
       (walk e0 (set-add scope x0) joins)
       (walk e1 (set-add scope x1) joins)]
      [else (void)]))
  (for ([p params]) (hash-set! analysis p 'top))
  (let loop ()
    (set! changed? #f)
    (walk body (list->seteq params) (hash))
    (when changed? (loop)))
  analysis)
