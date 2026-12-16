#lang racket/base

(require nanopass/base
         "primitives.rkt")

(provide Lsrc unparse-Lsrc parse-Lsrc
         Lcore unparse-Lcore parse-Lcore
         Lpure unparse-Lpure parse-Lpure
         Ltail unparse-Ltail parse-Ltail
         Lnoletrec unparse-Lnoletrec parse-Lnoletrec
         datum?)

(define (datum? x)
  (or (number? x) (boolean? x) (char? x) (string? x) (null? x) (symbol? x)
      (and (pair? x) (datum? (car x)) (datum? (cdr x)))))

(define-language Lsrc
  (terminals
   (symbol (x))
   (datum (d))
   (primitive (pr)))
  (Program (p)
    (program def* ... e))
  (Definition (def)
    (define x e))
  (Body (bd)
    (body (def* ...) e* ... e))
  (CondClause (cl)
    (test e bd)
    (test=> e0 e1)
    (test-value e)
    (else bd))
  (CaseClause (cc)
    (keys (d* ...) bd)
    (else bd))
  (Template (tm)
    (qq-datum d)
    (qq-pair tm0 tm1)
    (qq-unquote e))
  (Expr (e)
    x
    (quote d)
    (if e0 e1 e2)
    (when e bd)
    (unless e bd)
    (begin e* ... e)
    (lambda (x* ...) bd)
    (lambda (x* ...) x bd)
    (let ([x* e*] ...) bd)
    (let x ([x* e*] ...) bd)
    (let* ([x* e*] ...) bd)
    (letrec ([x* e*] ...) bd)
    (cond cl* ...)
    (case e cc* ...)
    (and e* ...)
    (or e* ...)
    (qq tm)
    (primref pr)
    (primcall pr e* ...)
    (apply e0 e* ... e1)
    (app e e* ...)))

(define-language Lcore
  (terminals
   (symbol (x))
   (datum (d))
   (primitive (pr)))
  (Program (p)
    (program def* ... e))
  (Definition (def)
    (define x e))
  (Expr (e)
    x
    (quote d)
    (if e0 e1 e2)
    (begin e* ... e)
    (lambda (x* ...) e)
    (lambda (x* ...) x e)
    (let ([x* e*] ...) e)
    (letrec ([x* e*] ...) e)
    (primcall pr e* ...)
    (apply e0 e* ... e1)
    (app e e* ...)))

(define-language Lpure
  (terminals
   (symbol (x))
   (datum (d))
   (primitive (pr)))
  (Program (p)
    (program e))
  (Lambda (le)
    (lambda (x* ...) e)
    (lambda (x* ...) x e))
  (Expr (e)
    x
    le
    (quote d)
    (if e0 e1 e2)
    (begin e* ... e)
    (let ([x* e*] ...) e)
    (letrec ([x* le*] ...) e)
    (primcall pr e* ...)
    (apply e0 e* ... e1)
    (app e e* ...)))

(define-language Ltail
  (extends Lpure)
  (Expr (e)
    (+ (self-tail-call x e* ...)
       (group-tail-call x e* ...))))

(define-language Lnoletrec
  (extends Ltail)
  (Expr (e)
    (- (letrec ([x* le*] ...) e))))

(define-parser parse-Lsrc Lsrc)
(define-parser parse-Lcore Lcore)
(define-parser parse-Lpure Lpure)
(define-parser parse-Ltail Ltail)
(define-parser parse-Lnoletrec Lnoletrec)
