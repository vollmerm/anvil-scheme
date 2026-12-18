#lang racket/base

(require nanopass/base
         "../languages.rkt"
         "../fresh.rkt")

(provide anf-convert)

(struct context (loop group captures renames))

(define (self-looping? e)
  (nanopass-case (Lclosure Expr) e
    [(self-tail-call ,x ,e* ...) #t]
    [(if ,e0 ,e1 ,e2) (or (self-looping? e1) (self-looping? e2))]
    [(begin ,e* ... ,e) (self-looping? e)]
    [(let ([,x* ,e*] ...) ,e) (self-looping? e)]
    [else #f]))

(define (rhs-form? e)
  (nanopass-case (Lclosure Expr) e
    [(primcall ,pr ,e* ...) #t]
    [(make-closure ,cd ,e* ...) #t]
    [(closure-call ,e ,e* ...) #t]
    [(closure-apply ,e0 ,e* ... ,e1) #t]
    [else #f]))

(define (type-test e)
  (nanopass-case (Lclosure Expr) e
    [(primcall ,pr ,e* ...)
     (and (memq pr '(pair? null?)) (= (length e*) 1) (cons pr (car e*)))]
    [else #f]))

(define (rename ctx x)
  (hash-ref (context-renames ctx) x x))

(define (narrow ctx x y)
  (if x
      (struct-copy context ctx [renames (hash-set (context-renames ctx) x y)])
      ctx))

(define (variable-name e)
  (nanopass-case (Lclosure Expr) e
    [,x x]
    [else #f]))

(define-pass anf-convert : Lclosure (p) -> Lanf ()
  (definitions
    (define procedures '())
    (define (add-procedure! proc)
      (set! procedures (cons proc procedures)))
    (define (bind-temp r k)
      (define t (fresh 'tmp))
      (with-output-language (Lanf Expr)
        `(let ,t ,r ,(k t))))
    (define (sequence es ctx rest)
      (if (null? es)
          (rest)
          (Value (car es) ctx (lambda (a) (sequence (cdr es) ctx rest)) 'lambda)))
    (define (bindings xs es ctx rest)
      (if (null? xs)
          (rest)
          (Named (car es) (car xs) ctx
                 (lambda () (bindings (cdr xs) (cdr es) ctx rest)))))
    (define (branch test ctx then else)
      (define case-kind (type-test test))
      (with-output-language (Lanf Expr)
        (if case-kind
            (let ([subject (cdr case-kind)])
              (Value subject ctx
                     (lambda (a)
                       (define base (if (symbol? a) a 'tmp))
                       (define x0 (fresh base))
                       (define x1 (fresh base))
                       (define source (variable-name subject))
                       (define e0 (then (narrow ctx source x0)))
                       (define e1 (else (narrow ctx source x1)))
                       (if (eq? (car case-kind) 'pair?)
                           `(case-pair ,a (,x0 ,e0) (,x1 ,e1))
                           `(case-null ,a (,x0 ,e0) (,x1 ,e1))))
                     'lambda))
            (Value test ctx
                   (lambda (a)
                     (define e0 (then ctx))
                     `(if ,a ,e0 ,(else ctx)))
                   'lambda))))
    (define (atoms es ctx k [hints '()])
      (let loop ([es es] [hints hints] [done '()])
        (if (null? es)
            (k (reverse done))
            (Value (car es) ctx
                   (lambda (a) (loop (cdr es) (if (null? hints) '() (cdr hints)) (cons a done)))
                   (if (null? hints) 'lambda (car hints)))))))

  (Program : Program (p) -> Program ()
    [(program ,e)
     (define main (Tail e (context #f (hasheq) '() (hasheq))))
     `(program (,(reverse procedures) ...) ,main)])

  (Code : Code (cd name group) -> Procedure ()
    [(lambda (,x0* ...) (,x1* ...) ,e)
     (if (self-looping? e)
         (let ([k (fresh 'loop)] [params (map fresh x1*)])
           `(procedure ,name (,x0* ...) (,params ...)
              (loop ,k (,x1* ...) ,(Tail e (context k group x0* (hasheq))) (jump ,k ,params ...))))
         `(procedure ,name (,x0* ...) (,x1* ...) ,(Tail e (context #f group x0* (hasheq)))))]
    [(lambda (,x0* ...) (,x1* ...) ,x ,e)
     `(procedure ,name (,x0* ...) (,x1* ...) ,x ,(Tail e (context #f group x0* (hasheq))))])

  (Rhs : Expr (e ctx hint k) -> Expr ()
    [(primcall ,pr ,e* ...)
     (define hints
       (if (and (eq? pr 'set-box!) (variable-name (car e*)))
           (list 'box (variable-name (car e*)))
           '()))
     (atoms e* ctx (lambda (as) (k (in-context Rhs `(primcall ,pr ,as ...)))) hints)]
    [(make-closure ,cd ,e* ...)
     (define name (fresh hint))
     (add-procedure! (Code cd name (context-group ctx)))
     (atoms e* ctx (lambda (as) (k (in-context Rhs `(make-closure ,name ,as ...)))))]
    [(closure-call ,e ,e* ...)
     (atoms (cons e e*) ctx
            (lambda (as) (k (in-context Rhs `(closure-call ,(car as) ,(cdr as) ...)))))]
    [(closure-apply ,e0 ,e* ... ,e1)
     (atoms (cons e0 (append e* (list e1))) ctx
            (lambda (as)
              (define args (cdr as))
              (k (in-context Rhs
                   `(closure-apply ,(car as) ,(reverse (cdr (reverse args))) ...
                                   ,(car (reverse args)))))))]
    [else (error 'anf-convert "not a right-hand side: ~s" (unparse-Lclosure e))])

  (Named : Expr (e x ctx rest) -> Expr ()
    [else
     (if (rhs-form? e)
         (Rhs e ctx x (lambda (r) `(let ,x ,r ,(rest))))
         (Value e ctx (lambda (a) `(let ,x ,a ,(rest))) x))])

  (Group : Expr (e ctx k) -> Expr ()
    [(group-closures (,e* ...) ([,x* ,cd*] ...))
     (atoms e* ctx
            (lambda (values)
              (define names (map fresh x*))
              (define group
                (for/fold ([group (context-group ctx)]) ([x x*] [f names])
                  (hash-set group x f)))
              (for ([cd cd*] [f names])
                (add-procedure! (Code cd f group)))
              (let loop ([x* x*] [names names])
                (if (null? x*)
                    (k (in-context Atom `(quote #f)))
                    (let ([closure (fresh 'closure)] [ignored (fresh 'tmp)])
                      `(let ,closure (make-closure ,(car names) ,values ...)
                         (let ,ignored (primcall set-box! ,(rename ctx (car x*)) ,closure)
                           ,(loop (cdr x*) (cdr names)))))))))]
    [else (error 'anf-convert "not a group: ~s" (unparse-Lclosure e))])

  (Value : Expr (e ctx k hint) -> Expr ()
    [,x (k (rename ctx x))]
    [(quote ,d) (k (in-context Atom `(quote ,d)))]
    [(if ,e0 ,e1 ,e2)
     (define j (fresh 'join))
     (define y (fresh 'tmp))
     `(join ,j (,y) ,(k y)
        ,(branch e0 ctx
                 (lambda (ctx) (Value e1 ctx (lambda (a1) `(jump ,j ,a1)) hint))
                 (lambda (ctx) (Value e2 ctx (lambda (a2) `(jump ,j ,a2)) hint))))]
    [(begin ,e* ... ,e) (sequence e* ctx (lambda () (Value e ctx k hint)))]
    [(let ([,x* ,e*] ...) ,e) (bindings x* e* ctx (lambda () (Value e ctx k hint)))]
    [(group-closures (,e* ...) ([,x* ,cd*] ...)) (Group e ctx k)]
    [else (Rhs e ctx hint (lambda (r) (bind-temp r k)))])

  (Tail : Expr (e ctx) -> Expr ()
    [(if ,e0 ,e1 ,e2)
     (branch e0 ctx (lambda (ctx) (Tail e1 ctx)) (lambda (ctx) (Tail e2 ctx)))]
    [(begin ,e* ... ,e) (sequence e* ctx (lambda () (Tail e ctx)))]
    [(let ([,x* ,e*] ...) ,e) (bindings x* e* ctx (lambda () (Tail e ctx)))]
    [(closure-call ,e ,e* ...)
     (atoms (cons e e*) ctx (lambda (as) `(tail-call ,(car as) ,(cdr as) ...)))]
    [(closure-apply ,e0 ,e* ... ,e1)
     (atoms (cons e0 (append e* (list e1))) ctx
            (lambda (as)
              (define args (cdr as))
              `(tail-apply ,(car as) ,(reverse (cdr (reverse args))) ... ,(car (reverse args)))))]
    [(self-tail-call ,x ,e* ...)
     (atoms e* ctx (lambda (as) `(jump ,(context-loop ctx) ,as ...)))]
    [(group-tail-call ,x ,e* ...)
     (define target (hash-ref (context-group ctx) x))
     (atoms e* ctx
            (lambda (as) `(direct-tail-call ,target
                                ,(append (map (lambda (c) (rename ctx c)) (context-captures ctx)) as)
                                ...)))]
    [else (Value e ctx (lambda (a) `(return ,a)) 'lambda)]))
