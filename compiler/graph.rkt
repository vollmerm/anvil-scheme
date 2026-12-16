#lang racket/base

(require racket/list
         racket/set)

(provide strongly-connected-components)

(define (strongly-connected-components nodes successors)
  (define position (for/hasheq ([v nodes] [i (in-naturals)]) (values v i)))
  (define (in-order vs) (sort vs < #:key (lambda (v) (hash-ref position v))))
  (define index (make-hasheq))
  (define low (make-hasheq))
  (define on-stack (mutable-seteq))
  (define stack '())
  (define components '())
  (define (visit v)
    (hash-set! index v (hash-count index))
    (hash-set! low v (hash-ref index v))
    (set! stack (cons v stack))
    (set-add! on-stack v)
    (for ([w (in-order (filter (lambda (w) (hash-has-key? position w)) (successors v)))])
      (cond
        [(not (hash-has-key? index w))
         (visit w)
         (hash-set! low v (min (hash-ref low v) (hash-ref low w)))]
        [(set-member? on-stack w)
         (hash-set! low v (min (hash-ref low v) (hash-ref index w)))]))
    (when (= (hash-ref low v) (hash-ref index v))
      (define-values (above rest) (splitf-at stack (lambda (w) (not (eq? w v)))))
      (define component (cons v above))
      (set! stack (cdr rest))
      (for ([w component]) (set-remove! on-stack w))
      (set! components (cons (in-order component) components))))
  (for ([v nodes] #:unless (hash-has-key? index v))
    (visit v))
  (reverse components))
