#lang racket/base

(require nanopass/base
         "languages.rkt")

(provide procedure-parameters
         procedure-body
         program-bodies
         atom-variable)

(define (procedure-parameters proc)
  (nanopass-case (Lanf Procedure) proc
    [(procedure ,f (,x0* ...) (,x1* ...) ,e) (append x0* x1*)]
    [(procedure ,f (,x0* ...) (,x1* ...) ,x ,e) (append x0* x1* (list x))]))

(define (procedure-body proc)
  (nanopass-case (Lanf Procedure) proc
    [(procedure ,f (,x0* ...) (,x1* ...) ,e) e]
    [(procedure ,f (,x0* ...) (,x1* ...) ,x ,e) e]))

(define (program-bodies p)
  (nanopass-case (Lanf Program) p
    [(program (,proc* ...) ,e) (cons e (map procedure-body proc*))]))

(define (atom-variable a)
  (nanopass-case (Lanf Atom) a
    [,x x]
    [else #f]))
