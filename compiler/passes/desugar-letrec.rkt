#lang racket/base

(require racket/set
         nanopass/base
         "../languages.rkt")

(provide desugar-letrec)

(define-pass desugar-letrec : Ltail (p) -> Lnoletrec ()
  (Program : Program (p) -> Program ()
    [(program ,e) `(program ,(Expr e (seteq)))])

  (Lambda : Lambda (le boxed) -> Lambda ())

  (Expr : Expr (e boxed) -> Expr ()
    [,x (if (set-member? boxed x) `(primcall unbox ,x) x)]
    [(letrec ([,x* ,le*] ...) ,e)
     (define boxed^ (set-union boxed (list->seteq x*)))
     (define cells (map (lambda (x) `(primcall box (quote #f))) x*))
     (define inits (map (lambda (le) (Lambda le boxed^)) le*))
     (define body (Expr e boxed^))
     `(let ([,x* ,cells] ...)
        (begin (primcall set-box! ,x* ,inits) ... ,body))]))
