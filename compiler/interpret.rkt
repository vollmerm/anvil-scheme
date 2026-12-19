#lang racket/base

(require racket/list
         nanopass/base
         "languages.rkt"
         "primitives.rkt")

(provide interpret
         (struct-out closure)
         (struct-out exn:fail:unchecked))

(struct closure (procedure values)
  #:methods gen:custom-write
  [(define (write-proc c port mode)
     (fprintf port "#<procedure ~a>" (closure-procedure c)))])

(struct exn:fail:unchecked exn:fail ())

(struct code (captures parameters rest body))

(define (unchecked-accessor name accessor)
  (lambda (v)
    (unless (pair? v)
      (raise (exn:fail:unchecked
              (format "~a applied to a non-pair: ~e" name v)
              (current-continuation-marks))))
    (accessor v)))

(define (checked-arithmetic name op)
  (lambda (a b)
    (define result (op a b))
    (unless (fixnum-value? result)
      (error name "integer overflow"))
    result))

(define operations
  (hasheq 'car car 'cdr cdr 'cons cons 'pair? pair? 'null? null?
          'symbol? symbol? 'eq? eqv? 'not not
          'box box 'unbox unbox 'set-box! set-box!
          'make-vector make-vector 'vector? vector? 'vector-length vector-length
          'vector-ref vector-ref 'vector-set! vector-set!
          '+ (checked-arithmetic '+ +) '* (checked-arithmetic '* *) '- (checked-arithmetic '- -)
          '= = '< < '> > 'quotient quotient 'remainder remainder
          'char? char? 'char->integer char->integer 'integer->char integer->char
          'string? string? 'make-string make-string 'string-length string-length
          'string-ref string-ref 'string-set! string-set!
          'string->symbol string->symbol 'symbol->string symbol->string
          'unsafe-car (unchecked-accessor 'unsafe-car car)
          'unsafe-cdr (unchecked-accessor 'unsafe-cdr cdr)))

(define (interpret program)
  (define codes (make-hasheq))

  (define (bind env xs vs)
    (for/fold ([env env]) ([x xs] [v vs])
      (hash-set env x v)))

  (define (call f values arguments)
    (define c (hash-ref codes f))
    (define count (length (code-parameters c)))
    (define rest (code-rest c))
    (unless (if rest (>= (length arguments) count) (= (length arguments) count))
      (error 'anvil "~a expects ~a argument~a, given ~a"
             f count (if (= count 1) "" "s") (length arguments)))
    (define env
      (bind (bind (hasheq) (code-captures c) values)
            (code-parameters c)
            (take arguments count)))
    (Expr (code-body c)
          (if rest (hash-set env rest (drop arguments count)) env)
          (hasheq)))

  (define (call-closure v arguments)
    (unless (closure? v)
      (error 'anvil "attempt to call a non-procedure: ~e" v))
    (call (closure-procedure v) (closure-values v) arguments))

  (define (spread arguments last)
    (unless (list? last)
      (error 'anvil "apply expects a list, given ~e" last))
    (append arguments last))

  (define (Atom a env)
    (nanopass-case (Lanf Atom) a
      [,x (hash-ref env x (lambda () (error 'anvil "unbound variable: ~a" x)))]
      [(quote ,d) d]))

  (define (Atoms as env)
    (for/list ([a as]) (Atom a env)))

  (define (Rhs r env)
    (nanopass-case (Lanf Rhs) r
      [(primcall ,pr ,a* ...) (apply (hash-ref operations pr) (Atoms a* env))]
      [(make-closure ,f ,a* ...) (closure f (Atoms a* env))]
      [(closure-call ,a ,a* ...) (call-closure (Atom a env) (Atoms a* env))]
      [(closure-apply ,a0 ,a* ... ,a1)
       (call-closure (Atom a0 env) (spread (Atoms a* env) (Atom a1 env)))]
      [,a (Atom a env)]))

  (define (Expr e env joins)
    (nanopass-case (Lanf Expr) e
      [(let ,x ,r ,e) (Expr e (hash-set env x (Rhs r env)) joins)]
      [(join ,k (,x* ...) ,e0 ,e1)
       (define (enter vs) (Expr e0 (bind env x* vs) joins))
       (Expr e1 env (hash-set joins k enter))]
      [(loop ,k (,x* ...) ,e0 ,e1)
       (define (enter vs) (Expr e0 (bind env x* vs) (hash-set joins k enter)))
       (Expr e1 env (hash-set joins k enter))]
      [(jump ,k ,a* ...) ((hash-ref joins k) (Atoms a* env))]
      [(if ,a ,e0 ,e1) (if (Atom a env) (Expr e0 env joins) (Expr e1 env joins))]
      [(case-pair ,a (,x0 ,e0) (,x1 ,e1))
       (define v (Atom a env))
       (if (pair? v) (Expr e0 (hash-set env x0 v) joins) (Expr e1 (hash-set env x1 v) joins))]
      [(case-null ,a (,x0 ,e0) (,x1 ,e1))
       (define v (Atom a env))
       (if (null? v) (Expr e0 (hash-set env x0 v) joins) (Expr e1 (hash-set env x1 v) joins))]
      [(return ,a) (Atom a env)]
      [(tail-call ,a ,a* ...) (call-closure (Atom a env) (Atoms a* env))]
      [(tail-apply ,a0 ,a* ... ,a1)
       (call-closure (Atom a0 env) (spread (Atoms a* env) (Atom a1 env)))]
      [(direct-tail-call ,f ,a* ...)
       (define c (hash-ref codes f))
       (define vs (Atoms a* env))
       (define captured (length (code-captures c)))
       (call f (take vs captured) (drop vs captured))]))

  (define (Procedure! proc)
    (nanopass-case (Lanf Procedure) proc
      [(procedure ,f (,x0* ...) (,x1* ...) ,e) (hash-set! codes f (code x0* x1* #f e))]
      [(procedure ,f (,x0* ...) (,x1* ...) ,x ,e) (hash-set! codes f (code x0* x1* x e))]))

  (nanopass-case (Lanf Program) program
    [(program (,proc* ...) ,e)
     (for-each Procedure! proc*)
     (Expr e (hasheq) (hasheq))]))
