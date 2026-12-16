#lang racket/base

(require racket/list
         racket/set
         nanopass/base
         "../languages.rkt"
         "../graph.rkt")

(provide mark-tail-calls)

(struct use (name kind))

(define (variable-name e)
  (nanopass-case (Lpure Expr) e
    [,x x]
    [else #f]))

(define (uses e)
  (uses-in e #t))

(define (uses-in e tail?)
  (define (non-tail es)
    (append-map (lambda (e) (uses-in e #f)) es))
  (define (captured u)
    (use (use-name u) 'captured))
  (nanopass-case (Lpure Expr) e
    [,x (list (use x 'value))]
    [(quote ,d) '()]
    [(lambda (,x* ...) ,e) (map captured (uses e))]
    [(lambda (,x* ...) ,x ,e) (map captured (uses e))]
    [(if ,e0 ,e1 ,e2) (append (uses-in e0 #f) (uses-in e1 tail?) (uses-in e2 tail?))]
    [(begin ,e* ... ,e) (append (non-tail e*) (uses-in e tail?))]
    [(let ([,x* ,e*] ...) ,e) (append (non-tail e*) (uses-in e tail?))]
    [(letrec ([,x* ,le*] ...) ,e) (append (non-tail le*) (uses-in e tail?))]
    [(primcall ,pr ,e* ...) (non-tail e*)]
    [(apply ,e0 ,e* ... ,e1) (non-tail (cons e0 (append e* (list e1))))]
    [(app ,e ,e* ...)
     (define f (variable-name e))
     (append (if f (list (use f (if tail? 'tail-call 'call))) (uses-in e #f))
             (non-tail e*))]))

(define (group-uses e names)
  (filter (lambda (u) (set-member? names (use-name u))) (uses e)))

(define (only-kinds? us kinds)
  (for/and ([u us]) (memq (use-kind u) kinds)))

(define (lambda-parts le)
  (nanopass-case (Lpure Lambda) le
    [(lambda (,x* ...) ,e) (values (length x*) #f e)]
    [(lambda (,x* ...) ,x ,e) (values (length x*) #t e)]))

(define (tail-call-graph x* le* names)
  (for/hasheq ([x x*] [le le*])
    (define-values (arity variadic? body) (lambda-parts le))
    (values x (for/seteq ([u (group-uses body names)]
                          #:when (eq? (use-kind u) 'tail-call))
                (use-name u)))))

(define (mutual-tail-group? x* le* body)
  (define names (list->seteq x*))
  (define graph (tail-call-graph x* le* names))
  (and (> (length x*) 1)
       (for/and ([le le*])
         (define-values (arity variadic? lambda-body) (lambda-parts le))
         (and (not variadic?)
              (only-kinds? (group-uses lambda-body names) '(tail-call))))
       (= 1 (length (strongly-connected-components
                     x*
                     (lambda (x) (set->list (hash-ref graph x))))))
       (only-kinds? (group-uses body names) '(call tail-call))))

(define (callable-group x* le* names)
  (for/fold ([group (hasheq)]) ([x x*] [le le*] #:when (set-member? names x))
    (define-values (arity variadic? body) (lambda-parts le))
    (if variadic? group (hash-set group x arity))))

(define-pass mark-tail-calls : Lpure (p) -> Ltail ()
  (Program : Program (p) -> Program ()
    [(program ,e) `(program ,(Expr e (hasheq) #t))])

  (Lambda : Lambda (le group) -> Lambda ()
    [(lambda (,x* ...) ,e) `(lambda (,x* ...) ,(Expr e group #t))]
    [(lambda (,x* ...) ,x ,e) `(lambda (,x* ...) ,x ,(Expr e group #t))])

  (Expr : Expr (e group tail?) -> Expr ()
    [,x x]
    [,le (Lambda le (hasheq))]
    [(quote ,d) `(quote ,d)]
    [(if ,e0 ,e1 ,e2)
     `(if ,(Expr e0 group #f) ,(Expr e1 group tail?) ,(Expr e2 group tail?))]
    [(begin ,e* ... ,e)
     `(begin ,(map (lambda (e) (Expr e group #f)) e*) ... ,(Expr e group tail?))]
    [(let ([,x* ,e*] ...) ,e)
     `(let ([,x* ,(map (lambda (e) (Expr e group #f)) e*)] ...) ,(Expr e group tail?))]
    [(letrec ([,x* ,le*] ...) ,e)
     (define mutual? (mutual-tail-group? x* le* e))
     (define (group-of x)
       (callable-group x* le* (if mutual? (list->seteq x*) (seteq x))))
     `(letrec ([,x* ,(map (lambda (x le) (Lambda le (group-of x))) x* le*)] ...)
        ,(Expr e group tail?))]
    [(primcall ,pr ,e* ...)
     `(primcall ,pr ,(map (lambda (e) (Expr e group #f)) e*) ...)]
    [(apply ,e0 ,e* ... ,e1)
     `(apply ,(Expr e0 group #f) ,(map (lambda (e) (Expr e group #f)) e*) ... ,(Expr e1 group #f))]
    [(app ,e ,e* ...)
     (define f (variable-name e))
     (define args (map (lambda (e) (Expr e group #f)) e*))
     (cond
       [(and tail? f (eqv? (hash-ref group f #f) (length e*)))
        (if (> (hash-count group) 1)
            `(group-tail-call ,f ,args ...)
            `(self-tail-call ,f ,args ...))]
       [else `(app ,(Expr e group #f) ,args ...)])]))
