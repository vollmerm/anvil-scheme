#lang racket/base

(require racket/match
         nanopass/base
         "../languages.rkt"
         "../primitives.rkt"
         "lattice.rkt")

(provide atom-approx
         atom-name
         transfer
         car-of
         cdr-of
         refine-pair
         refine-not-pair
         refine-null
         refine-not-null)

(define (literal-approx d)
  (cond
    [(pair? d) (pair-of (literal-approx (car d)) #f (literal-approx (cdr d)) #f)]
    [(string? d) 'top]
    [else (constant d)]))

(define (atom-approx approx a)
  (nanopass-case (Lanf Atom) a
    [,x (approx x)]
    [(quote ,d) (literal-approx d)]))

(define (atom-name a)
  (nanopass-case (Lanf Atom) a
    [,x x]
    [else #f]))

(define (integer-operation op)
  (lambda (a b)
    (and (exact-integer? a)
         (exact-integer? b)
         (let ([result (op a b)])
           (and (or (boolean? result) (fixnum-value? result))
                (list result))))))

(define (total-operation op)
  (lambda arguments
    (list (apply op arguments))))

(define foldable-operations
  (hasheq '+ (integer-operation +)
          '- (integer-operation -)
          '* (integer-operation *)
          '= (integer-operation =)
          '< (integer-operation <)
          '> (integer-operation >)
          'eq? (total-operation eqv?)
          'symbol? (total-operation symbol?)))

(define (fold-operation operation approxes)
  (if (andmap constant? approxes)
      (match (apply operation (map constant-value approxes))
        [(list result) (constant result)]
        [#f 'bot])
      'top))

(define (car-of a)
  (match a
    [(pair-of a1 _ _ _) a1]
    [(or 'list 'top) 'top]
    [_ 'bot]))

(define (cdr-of a)
  (match a
    [(pair-of _ _ a2 _) a2]
    ['list 'list]
    ['top 'top]
    [_ 'bot]))

(define (pair-test a)
  (match a
    [(pair-of _ _ _ _) (constant #t)]
    [(constant _) (constant #f)]
    ['bot 'bot]
    [_ 'top]))

(define (null-test a)
  (match a
    [(constant '()) (constant #t)]
    [(or (constant _) (pair-of _ _ _ _)) (constant #f)]
    ['bot 'bot]
    [_ 'top]))

(define (refine-pair a)
  (match a
    ['top any-pair]
    ['list list-pair]
    [(constant _) 'bot]
    [_ a]))

(define (refine-not-pair a)
  (match a
    ['list empty-list]
    [(pair-of _ _ _ _) 'bot]
    [_ a]))

(define (refine-null a)
  (match a
    [(or 'list 'top) empty-list]
    [(pair-of _ _ _ _) 'bot]
    [_ a]))

(define (refine-not-null a)
  (match a
    ['list list-pair]
    [(constant '()) 'bot]
    [_ a]))

(define (transfer approx r)
  (define (of a) (atom-approx approx a))
  (nanopass-case (Lanf Rhs) r
    [(primcall ,pr ,a0 ,a1)
     (guard (eq? pr 'cons))
     (pair-of (of a0) (atom-name a0) (of a1) (atom-name a1))]
    [(primcall ,pr ,a)
     (guard (memq pr '(car unsafe-car)))
     (car-of (of a))]
    [(primcall ,pr ,a)
     (guard (memq pr '(cdr unsafe-cdr)))
     (cdr-of (of a))]
    [(primcall ,pr ,a)
     (guard (eq? pr 'pair?))
     (pair-test (of a))]
    [(primcall ,pr ,a)
     (guard (eq? pr 'null?))
     (null-test (of a))]
    [(primcall ,pr ,a* ...)
     (guard (hash-has-key? foldable-operations pr))
     (fold-operation (hash-ref foldable-operations pr) (map of a*))]
    [(primcall ,pr ,a* ...) 'top]
    [(make-closure ,f ,a* ...) 'top]
    [(closure-call ,a ,a* ...) 'top]
    [(closure-apply ,a0 ,a* ... ,a1) 'top]
    [else (of r)]))
