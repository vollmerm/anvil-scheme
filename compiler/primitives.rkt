#lang racket/base

(provide fixnum-value?
         primitive?
         operation?
         variadic-primitive?
         primitive-arity
         primitive-minimum-arity
         primitive-identity)

(define fixnum-limit (expt 2 60))

(define (fixnum-value? x)
  (and (exact-integer? x) (< (- fixnum-limit) x fixnum-limit)))

(struct fixed (count))
(struct variadic (minimum identity))

(define primitive-table
  (hasheq 'car (fixed 1)
          'cdr (fixed 1)
          'cons (fixed 2)
          'pair? (fixed 1)
          'null? (fixed 1)
          'symbol? (fixed 1)
          'eq? (fixed 2)
          'not (fixed 1)
          'box (fixed 1)
          'unbox (fixed 1)
          'set-box! (fixed 2)
          'make-vector (fixed 2)
          'vector? (fixed 1)
          'vector-length (fixed 1)
          'vector-ref (fixed 2)
          'vector-set! (fixed 3)
          '+ (variadic 0 0)
          '* (variadic 0 1)
          '- (variadic 1 0)
          '= (fixed 2)
          '< (fixed 2)
          '> (fixed 2)
          'quotient (fixed 2)
          'remainder (fixed 2)
          'char? (fixed 1)
          'char->integer (fixed 1)
          'integer->char (fixed 1)
          'string? (fixed 1)
          'make-string (fixed 2)
          'string-length (fixed 1)
          'string-ref (fixed 2)
          'string-set! (fixed 3)
          'string->symbol (fixed 1)
          'symbol->string (fixed 1)))

(define (primitive? x)
  (and (symbol? x) (hash-has-key? primitive-table x)))

(define (operation? x)
  (or (primitive? x) (eq? x 'unsafe-car) (eq? x 'unsafe-cdr)))

(define (variadic-primitive? pr)
  (variadic? (hash-ref primitive-table pr)))

(define (primitive-arity pr)
  (fixed-count (hash-ref primitive-table pr)))

(define (primitive-minimum-arity pr)
  (variadic-minimum (hash-ref primitive-table pr)))

(define (primitive-identity pr)
  (variadic-identity (hash-ref primitive-table pr)))
