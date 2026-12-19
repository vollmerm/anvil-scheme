#lang racket/base

(require racket/match
         racket/list
         racket/set
         nanopass/base
         "../languages.rkt"
         "../primitives.rkt"
         "../fresh.rkt")

(provide parse)

(define keywords
  (seteq 'quote 'if 'when 'unless 'begin 'lambda 'let 'let* 'letrec
         'cond 'case 'and 'or 'quasiquote 'apply 'define))

(define unsupported
  (hasheq 'set! "set! is not supported; use a box"
          'call/cc "first-class continuations are not supported"
          'call-with-current-continuation "first-class continuations are not supported"
          'define-library "libraries are not supported"
          'import "imports are not supported"
          'unquote "unquote outside of quasiquote"
          'unquote-splicing "unquote-splicing outside of quasiquote"))

(define (syntax-error message form)
  (error 'parse "~a: ~s" message form))

(define (bound? env x)
  (set-member? env x))

(define (form-head env s)
  (match s
    [(cons (? symbol? head) _) #:when (not (bound? env head)) head]
    [_ #f]))

(define (define-form? env s)
  (eq? (form-head env s) 'define))

(define (check-variable x)
  (unless (symbol? x)
    (syntax-error "expected an identifier" x))
  (when (generated-name? x)
    (syntax-error "identifiers ending in .<digits> are reserved" x))
  x)

(define (check-distinct xs form)
  (cond
    [(check-duplicates xs eq?) => (lambda (x) (syntax-error "duplicate binding" x))]
    [else xs]))

(define (split-formals formals form)
  (let loop ([rest formals] [fixed '()])
    (match rest
      ['() (values (reverse fixed) #f)]
      [(? symbol? r) (values (reverse fixed) r)]
      [(cons x more) (loop more (cons x fixed))]
      [_ (syntax-error "malformed parameter list" form)])))

(define (plural n noun)
  (format "~a ~a~a" n noun (if (= n 1) "" "s")))

(define (check-arity pr args form)
  (define n (length args))
  (if (variadic-primitive? pr)
      (unless (>= n (primitive-minimum-arity pr))
        (syntax-error (format "~a expects at least ~a" pr (plural (primitive-minimum-arity pr) "argument")) form))
      (unless (= n (primitive-arity pr))
        (syntax-error (format "~a expects ~a" pr (plural (primitive-arity pr) "argument")) form))))

(define (normalize-define s)
  (match s
    [`(define (,name . ,formals) ,body ...) `(define ,name (lambda ,formals ,@body))]
    [`(define ,(? symbol? name) ,value) s]
    [_ (syntax-error "malformed define" s)]))

(define (definition-name s)
  (check-variable (cadr (normalize-define s))))

(define (binding-pairs bindings form)
  (match bindings
    [`((,xs ,es) ...)
     (values (check-distinct (map check-variable xs) form) es)]
    [_ (syntax-error "malformed bindings" form)]))

(define-pass parse : * (forms) -> Lsrc ()
  (Program : * (forms) -> Program ()
    (when (null? forms)
      (syntax-error "a program needs a main expression" forms))
    (define-values (defs main) (split-at-right forms 1))
    (for ([s defs])
      (unless (define-form? (seteq) s)
        (syntax-error "only definitions may precede the main expression" s)))
    (when (define-form? (seteq) (car main))
      (syntax-error "a program must end with an expression" (car main)))
    (define env (list->seteq (check-distinct (map definition-name defs) forms)))
    `(program ,(map (lambda (s) (Definition s env)) defs) ... ,(Expr (car main) env)))

  (Definition : * (s env) -> Definition ()
    (match (normalize-define s)
      [`(define ,x ,e) `(define ,x ,(Expr e env))]))

  (Body : * (forms env context) -> Body ()
    (define-values (defs exprs) (splitf-at forms (lambda (s) (define-form? env s))))
    (when (null? exprs)
      (syntax-error "a body needs at least one expression" context))
    (for ([s exprs])
      (when (define-form? env s)
        (syntax-error "definitions must come before expressions in a body" context)))
    (define body-env
      (set-union env (list->seteq (check-distinct (map definition-name defs) context))))
    (define-values (init last) (split-at-right exprs 1))
    `(body (,(map (lambda (s) (Definition s body-env)) defs) ...)
           ,(map (lambda (s) (Expr s body-env)) init) ...
           ,(Expr (car last) body-env)))

  (CondClause : * (s env) -> CondClause ()
    (match s
      [`(else ,body ..1) `(else ,(Body body env s))]
      [`(,test => ,f) `(test=> ,(Expr test env) ,(Expr f env))]
      [`(,test) `(test-value ,(Expr test env))]
      [`(,test ,body ..1) `(test ,(Expr test env) ,(Body body env s))]
      [_ (syntax-error "malformed cond clause" s)]))

  (CaseClause : * (s env) -> CaseClause ()
    (match s
      [`(else ,body ..1) `(else ,(Body body env s))]
      [`(,(? list? ds) ,body ..1)
       (for ([d ds])
         (unless (or (symbol? d) (fixnum-value? d) (boolean? d) (char? d) (null? d))
           (syntax-error "case keys must be symbols or immediates" d)))
       `(keys (,ds ...) ,(Body body env s))]
      [_ (syntax-error "malformed case clause" s)]))

  (Template : * (s depth env) -> Template ()
    (define (tagged tag inner)
      `(qq-pair (qq-datum ,tag) (qq-pair ,inner (qq-datum ()))))
    (match s
      [(list 'unquote e)
       (if (= depth 1)
           `(qq-unquote ,(Expr e env))
           (tagged 'unquote (Template e (sub1 depth) env)))]
      [(list 'unquote-splicing e)
       (if (= depth 1)
           (syntax-error "unquote-splicing is not supported" s)
           (tagged 'unquote-splicing (Template e (sub1 depth) env)))]
      [(list 'quasiquote e)
       (tagged 'quasiquote (Template e (add1 depth) env))]
      [(cons a d)
       `(qq-pair ,(Template a depth env) ,(Template d depth env))]
      [(? datum?) `(qq-datum ,s)]
      [_ (syntax-error "unsupported datum in quasiquote" s)]))

  (Expr : * (s env) -> Expr ()
    (cond
      [(symbol? s) (Variable s env)]
      [(and (number? s) (not (fixnum-value? s)))
       (syntax-error "only integers between -2^60 and 2^60 are supported" s)]
      [(or (number? s) (boolean? s) (char? s) (string? s)) `(quote ,s)]
      [(and (pair? s) (list? s))
       (define head (form-head env s))
       (cond
         [(and head (hash-ref unsupported head #f)) => (lambda (message) (syntax-error message s))]
         [(and head (set-member? keywords head)) (Special s env)]
         [(and head (primitive? head))
          (check-arity head (cdr s) s)
          `(primcall ,head ,(map (lambda (a) (Expr a env)) (cdr s)) ...)]
         [else
          `(app ,(Expr (car s) env) ,(map (lambda (a) (Expr a env)) (cdr s)) ...)])]
      [else (syntax-error "unsupported expression" s)]))

  (Variable : * (x env) -> Expr ()
    (cond
      [(bound? env x) (check-variable x)]
      [(hash-ref unsupported x #f) => (lambda (message) (syntax-error message x))]
      [(set-member? keywords x) (syntax-error "keyword used as a variable" x)]
      [(primitive? x) `(primref ,x)]
      [else (check-variable x)]))

  (Special : * (s env) -> Expr ()
    (define (sub e) (Expr e env))
    (match s
      [`(quote ,d)
       (unless (datum? d)
         (syntax-error "unsupported quoted datum" d))
       `(quote ,d)]
      [`(if ,e0 ,e1 ,e2) `(if ,(sub e0) ,(sub e1) ,(sub e2))]
      [`(if ,e0 ,e1) `(when ,(sub e0) (body () ,(sub e1)))]
      [`(when ,e ,body ..1) `(when ,(sub e) ,(Body body env s))]
      [`(unless ,e ,body ..1) `(unless ,(sub e) ,(Body body env s))]
      [`(begin ,es ..1)
       (define-values (init last) (split-at-right es 1))
       `(begin ,(map sub init) ... ,(sub (car last)))]
      [`(lambda ,formals ,body ..1)
       (define-values (fixed rest) (split-formals formals s))
       (define params (check-distinct (map check-variable (if rest (append fixed (list rest)) fixed)) s))
       (define body-env (set-union env (list->seteq params)))
       (if rest
           `(lambda (,fixed ...) ,rest ,(Body body body-env s))
           `(lambda (,fixed ...) ,(Body body body-env s)))]
      [`(let ,(? symbol? name) ,bindings ,body ..1)
       (define-values (xs es) (binding-pairs bindings s))
       (define body-env (set-union env (list->seteq (cons (check-variable name) xs))))
       `(let ,name ([,xs ,(map sub es)] ...) ,(Body body body-env s))]
      [`(let ,bindings ,body ..1)
       (define-values (xs es) (binding-pairs bindings s))
       `(let ([,xs ,(map sub es)] ...) ,(Body body (set-union env (list->seteq xs)) s))]
      [`(let* ,bindings ,body ..1)
       (match bindings
         [`((,xs ,es) ...)
          (define-values (inits body-env)
            (for/fold ([inits '()] [scope env] #:result (values (reverse inits) scope))
                      ([x xs] [e es])
              (values (cons (Expr e scope) inits) (set-add scope (check-variable x)))))
          `(let* ([,xs ,inits] ...) ,(Body body body-env s))]
         [_ (syntax-error "malformed bindings" s)])]
      [`(letrec ,bindings ,body ..1)
       (define-values (xs es) (binding-pairs bindings s))
       (define rec-env (set-union env (list->seteq xs)))
       `(letrec ([,xs ,(map (lambda (e) (Expr e rec-env)) es)] ...) ,(Body body rec-env s))]
      [`(cond ,clauses ...)
       (check-else-last clauses s)
       `(cond ,(map (lambda (c) (CondClause c env)) clauses) ...)]
      [`(case ,e ,clauses ...)
       (check-else-last clauses s)
       `(case ,(sub e) ,(map (lambda (c) (CaseClause c env)) clauses) ...)]
      [`(and ,es ...) `(and ,(map sub es) ...)]
      [`(or ,es ...) `(or ,(map sub es) ...)]
      [(list 'quasiquote template) `(qq ,(Template template 1 env))]
      [`(apply ,f ,args ..1)
       (define-values (init last) (split-at-right args 1))
       `(apply ,(sub f) ,(map sub init) ... ,(sub (car last)))]
      [`(define . ,_) (syntax-error "definitions are only allowed at the start of a body" s)]
      [_ (syntax-error (format "malformed ~a" (car s)) s)]))

  (Program forms))

(define (check-else-last clauses form)
  (for ([c (drop-right clauses (min 1 (length clauses)))])
    (when (and (pair? c) (eq? (car c) 'else))
      (syntax-error "else must be the last clause" form))))
