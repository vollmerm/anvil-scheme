#lang racket/base

(require racket/list
         nanopass/base
         "../languages.rkt"
         "../primitives.rkt"
         "../fresh.rkt")

(provide desugar)

(define (false-expr) (with-output-language (Lcore Expr) `(quote #f)))
(define (true-expr) (with-output-language (Lcore Expr) `(quote #t)))

(define (negation-of e)
  (nanopass-case (Lcore Expr) e
    [(if ,e0 (quote ,d1) (quote ,d2))
     (and (eq? d1 #f) (eq? d2 #t) e0)]
    [else #f]))

(define (make-if test then else)
  (cond
    [(negation-of test) => (lambda (inner) (make-if inner else then))]
    [else (with-output-language (Lcore Expr) `(if ,test ,then ,else))]))

(define (make-begin init last)
  (if (null? init)
      last
      (with-output-language (Lcore Expr) `(begin ,init ... ,last))))

(define (or-chain es)
  (if (null? (cdr es))
      (car es)
      (bind-once (car es)
        (lambda (t)
          (with-output-language (Lcore Expr)
            `(if ,t ,t ,(or-chain (cdr es))))))))

(define (and-chain es)
  (if (null? (cdr es))
      (car es)
      (make-if (car es) (and-chain (cdr es)) (false-expr))))

(define (bind-once e k)
  (define t (fresh 'tmp))
  (with-output-language (Lcore Expr)
    `(let ([,t ,e]) ,(k t))))

(define (static-datum e)
  (nanopass-case (Lcore Expr) e
    [(quote ,d) (box d)]
    [else #f]))

(define (template-cons a d)
  (define sa (static-datum a))
  (define sd (static-datum d))
  (with-output-language (Lcore Expr)
    (if (and sa sd)
        `(quote ,(cons (unbox sa) (unbox sd)))
        `(primcall cons ,a ,d))))

(define (primitive-application pr args)
  (with-output-language (Lcore Expr)
    (cond
      [(eq? pr 'not) (make-if (car args) (false-expr) (true-expr))]
      [(variadic-primitive? pr) (fold-arithmetic pr args)]
      [else `(primcall ,pr ,args ...)])))

(define (fold-arithmetic pr args)
  (with-output-language (Lcore Expr)
    (define identity `(quote ,(primitive-identity pr)))
    (cond
      [(null? args) identity]
      [(null? (cdr args)) `(primcall ,pr ,identity ,(car args))]
      [else
       (for/fold ([acc (car args)]) ([arg (cdr args)])
         `(primcall ,pr ,acc ,arg))])))

(define (primitive-procedure pr)
  (with-output-language (Lcore Expr)
    (cond
      [(variadic-primitive? pr) (variadic-procedure pr)]
      [else
       (define params (for/list ([_ (primitive-arity pr)]) (fresh 'arg)))
       `(lambda (,params ...) ,(primitive-application pr params))])))

(define (variadic-procedure pr)
  (with-output-language (Lcore Expr)
    (define (accumulate start args)
      (define loop (fresh 'loop))
      (define acc (fresh 'acc))
      (define rest (fresh 'rest))
      `(letrec ([,loop (lambda (,acc ,rest)
                         (if (primcall null? ,rest)
                             ,acc
                             (app ,loop
                                  (primcall ,pr ,acc (primcall car ,rest))
                                  (primcall cdr ,rest))))])
         (app ,loop ,start ,args)))
    (if (zero? (primitive-minimum-arity pr))
        (let ([args (fresh 'args)])
          `(lambda () ,args ,(accumulate `(quote ,(primitive-identity pr)) args)))
        (let* ([first (fresh 'first)] [args (fresh 'args)])
          `(lambda (,first) ,args
             (if (primcall null? ,args)
                 (primcall ,pr (quote ,(primitive-identity pr)) ,first)
                 ,(accumulate first args)))))))

(define-pass desugar : Lsrc (p) -> Lcore ()
  (Binding : Definition (def) -> * (x e)
    [(define ,x ,[e]) (values x e)])

  (Body : Body (bd) -> Expr ()
    [(body (,[Binding : def* -> x* e0*] ...) ,[e*] ... ,[e])
     (define inner (make-begin e* e))
     (if (null? x*)
         inner
         `(letrec ([,x* ,e0*] ...) ,inner))])

  (Clauses : * (clauses clause->expr) -> Expr ()
    (if (null? clauses)
        (false-expr)
        (clause->expr (car clauses) (lambda () (Clauses (cdr clauses) clause->expr)))))

  (CondClause : CondClause (cl otherwise) -> Expr ()
    [(test ,[e0] ,[e1]) (make-if e0 e1 (otherwise))]
    [(test=> ,[e0] ,[e1])
     (bind-once e0 (lambda (t) `(if ,t (app ,e1 ,t) ,(otherwise))))]
    [(test-value ,[e])
     (bind-once e (lambda (t) `(if ,t ,t ,(otherwise))))]
    [(else ,[e]) e])

  (CaseClause : CaseClause (cc key otherwise) -> Expr ()
    [(keys (,d* ...) ,[e])
     (define tests (for/list ([d d*]) `(primcall eq? ,key (quote ,d))))
     (if (null? tests)
         (otherwise)
         (make-if (foldr (lambda (t more) (make-if t (true-expr) more)) (last tests) (drop-right tests 1))
                  e
                  (otherwise)))]
    [(else ,[e]) e])

  (Template : Template (tm) -> Expr ()
    [(qq-datum ,d) `(quote ,d)]
    [(qq-unquote ,[e]) e]
    [(qq-pair ,[e0] ,[e1]) (template-cons e0 e1)])

  (Expr : Expr (e) -> Expr ()
    [(if ,[e0] ,[e1] ,[e2]) (make-if e0 e1 e2)]
    [(when ,[e0] ,[e1]) (make-if e0 e1 (false-expr))]
    [(unless ,[e0] ,[e1]) (make-if e0 (false-expr) e1)]
    [(lambda (,x* ...) ,[e]) `(lambda (,x* ...) ,e)]
    [(lambda (,x* ...) ,x ,[e]) `(lambda (,x* ...) ,x ,e)]
    [(let () ,[e]) e]
    [(let ([,x* ,[e*]] ...) ,[e]) `(let ([,x* ,e*] ...) ,e)]
    [(let ,x ([,x* ,[e*]] ...) ,[e])
     `(app (letrec ([,x (lambda (,x* ...) ,e)]) ,x) ,e* ...)]
    [(let* ([,x* ,[e*]] ...) ,[e])
     (for/foldr ([inner e]) ([x x*] [init e*])
       `(let ([,x ,init]) ,inner))]
    [(letrec ([,x* ,[e*]] ...) ,[e]) `(letrec ([,x* ,e*] ...) ,e)]
    [(cond ,cl* ...)
     (Clauses cl* CondClause)]
    [(case ,[e] ,cc* ...)
     (bind-once e
       (lambda (key)
         (Clauses cc* (lambda (cc otherwise) (CaseClause cc key otherwise)))))]
    [(and ,[e*] ...) (if (null? e*) (true-expr) (and-chain e*))]
    [(or ,[e*] ...) (if (null? e*) (false-expr) (or-chain e*))]
    [(qq ,[e]) e]
    [(primref ,pr) (primitive-procedure pr)]
    [(primcall ,pr ,[e*] ...) (primitive-application pr e*)]))
