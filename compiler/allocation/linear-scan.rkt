#lang racket/base

(require racket/list
         racket/set
         "liveness.rkt"
         "registers.rkt")

(provide linear-scan)

(define (overlap a b)
  (cond
    [(or (null? a) (null? b)) '()]
    [(< (cdar a) (caar b)) (overlap (cdr a) b)]
    [(< (cdar b) (caar a)) (overlap a (cdr b))]
    [else
     (cons (cons (max (caar a) (caar b)) (min (cdar a) (cdar b)))
           (if (< (cdar a) (cdar b))
               (overlap (cdr a) b)
               (overlap a (cdr b))))]))

(define (meet? a b shared)
  (for/or ([r (overlap a b)])
    (> (add1 (- (cdr r) (car r)))
       (for/sum ([n shared]) (if (<= (car r) n (cdr r)) 1 0)))))

(define (linear-scan intervals copies partners)
  (define homes (make-hasheq))
  (define placed (make-hasheq))
  (define slots 0)
  (define-values (fixed variables)
    (partition (lambda (iv) (allocatable-register? (interval-variable iv))) intervals))
  (for ([iv fixed])
    (hash-set! placed (interval-variable iv) (list iv)))
  (define (shared x y)
    (set-union (hash-ref copies (cons x y) (seteqv))
               (hash-ref copies (cons y x) (seteqv))))
  (define (register-of y)
    (cond
      [(allocatable-register? y) y]
      [(hash-ref homes y #f) => (lambda (home) (and (eq? (car home) 'register) (cdr home)))]
      [else #f]))
  (for ([current variables])
    (define x (interval-variable current))
    (define start (interval-start current))
    (for ([r allocatable-registers])
      (hash-set! placed r
                 (filter (lambda (iv) (>= (interval-end iv) start))
                         (hash-ref placed r '()))))
    (define (free? r)
      (for/and ([iv (hash-ref placed r)])
        (not (meet? (interval-ranges iv) (interval-ranges current) (shared x (interval-variable iv))))))
    (define preferred
      (filter-map register-of (hash-ref partners x '())))
    (define register
      (or (findf free? preferred)
          (findf free? allocatable-registers)))
    (cond
      [register
       (hash-set! placed register (cons current (hash-ref placed register)))
       (hash-set! homes x (cons 'register register))]
      [else
       (hash-set! homes x (cons 'stack slots))
       (set! slots (add1 slots))]))
  (values homes slots))
