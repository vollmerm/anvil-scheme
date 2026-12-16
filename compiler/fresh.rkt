#lang racket/base

(require racket/string)

(provide current-name-counter
         fresh
         base-name
         generated-name?
         largest-generated-suffix)

(define current-name-counter (make-parameter (box 0)))

(define (fresh name)
  (define counter (current-name-counter))
  (set-box! counter (add1 (unbox counter)))
  (string->symbol (format "~a.~a" (base-name name) (unbox counter))))

(define generated-suffix #px"\\.[0-9]+$")

(define (generated-name? x)
  (regexp-match? generated-suffix (symbol->string x)))

(define (base-name x)
  (string->symbol (string-trim (symbol->string x) generated-suffix #:left? #f)))

(define (largest-generated-suffix datum)
  (cond
    [(pair? datum)
     (max (largest-generated-suffix (car datum)) (largest-generated-suffix (cdr datum)))]
    [(and (symbol? datum) (regexp-match #px"\\.([0-9]+)$" (symbol->string datum)))
     => (lambda (m) (string->number (cadr m)))]
    [else 0]))
