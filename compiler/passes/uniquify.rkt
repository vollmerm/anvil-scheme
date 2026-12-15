#lang racket/base

(require nanopass/base
         "../languages.rkt"
         "../fresh.rkt")

(provide uniquify)

(define (extend env xs)
  (for/fold ([env env]) ([x xs])
    (hash-set env x (fresh x))))

(define (rename env x)
  (hash-ref env x (lambda () (error 'uniquify "unbound variable: ~a" x))))

(define (rename-all env xs)
  (map (lambda (x) (rename env x)) xs))

(define (definition-name def)
  (nanopass-case (Lcore Definition) def
    [(define ,x ,e) x]))

(define-pass uniquify : Lcore (p) -> Lcore ()
  (Program : Program (p) -> Program ()
    [(program ,def* ... ,e)
     (define env (extend (hasheq) (map definition-name def*)))
     (define defs (map (lambda (def) (Definition def env)) def*))
     (define main (Expr e env))
     `(program ,defs ... ,main)])

  (Definition : Definition (def env) -> Definition ()
    [(define ,x ,[e]) `(define ,(rename env x) ,e)])

  (Expr : Expr (e env) -> Expr ()
    [,x (rename env x)]
    [(lambda (,x* ...) ,e)
     (define env^ (extend env x*))
     (define body (Expr e env^))
     `(lambda (,(rename-all env^ x*) ...) ,body)]
    [(lambda (,x* ...) ,x ,e)
     (define env^ (extend env (append x* (list x))))
     (define body (Expr e env^))
     `(lambda (,(rename-all env^ x*) ...) ,(rename env^ x) ,body)]
    [(let ([,x* ,e*] ...) ,e)
     (define inits (map (lambda (e) (Expr e env)) e*))
     (define env^ (extend env x*))
     (define body (Expr e env^))
     `(let ([,(rename-all env^ x*) ,inits] ...) ,body)]
    [(letrec ([,x* ,e*] ...) ,e)
     (define env^ (extend env x*))
     (define inits (map (lambda (e) (Expr e env^)) e*))
     (define body (Expr e env^))
     `(letrec ([,(rename-all env^ x*) ,inits] ...) ,body)]))
