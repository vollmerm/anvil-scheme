#lang racket/base

(require racket/list
         racket/set
         nanopass/base
         "../languages.rkt"
         "../fresh.rkt")

(provide closure-convert)

(define (free-in e bound)
  (define (all es) (append-map (lambda (e) (free-in e bound)) es))
  (define (under xs e) (free-in e (set-union bound (list->seteq xs))))
  (nanopass-case (Lnoletrec Expr) e
    [,x (if (set-member? bound x) '() (list x))]
    [(lambda (,x* ...) ,e) (under x* e)]
    [(lambda (,x* ...) ,x ,e) (under (cons x x*) e)]
    [(quote ,d) '()]
    [(if ,e0 ,e1 ,e2) (all (list e0 e1 e2))]
    [(begin ,e* ... ,e) (all (append e* (list e)))]
    [(let ([,x* ,e*] ...) ,e) (append (all e*) (under x* e))]
    [(primcall ,pr ,e* ...) (all e*)]
    [(apply ,e0 ,e* ... ,e1) (all (cons e0 (append e* (list e1))))]
    [(app ,e ,e* ...) (all (cons e e*))]
    [(self-tail-call ,x ,e* ...) (all e*)]
    [(group-tail-call ,x ,e* ...) (all e*)]))

(define (free-variables le [also-bound '()])
  (remove-duplicates (free-in le (list->seteq also-bound)) eq?))

(define (lambda-body le)
  (nanopass-case (Lnoletrec Lambda) le
    [(lambda (,x* ...) ,e) e]
    [(lambda (,x* ...) ,x ,e) e]))

(define (has-group-tail-call? e)
  (nanopass-case (Lnoletrec Expr) e
    [(group-tail-call ,x ,e* ...) #t]
    [(if ,e0 ,e1 ,e2) (or (has-group-tail-call? e1) (has-group-tail-call? e2))]
    [(begin ,e* ... ,e) (has-group-tail-call? e)]
    [(let ([,x* ,e*] ...) ,e) (has-group-tail-call? e)]
    [else #f]))

(define (variable-name e)
  (nanopass-case (Lnoletrec Expr) e
    [,x x]
    [else #f]))

(define (lambda-expr? e)
  (nanopass-case (Lnoletrec Expr) e
    [(lambda (,x* ...) ,e) #t]
    [(lambda (,x* ...) ,x ,e) #t]
    [else #f]))

(define (group-member e)
  (nanopass-case (Lnoletrec Expr) e
    [(primcall ,pr ,e* ...)
     (and (eq? pr 'set-box!)
          (= (length e*) 2)
          (variable-name (car e*))
          (lambda-expr? (cadr e*))
          (cons (variable-name (car e*)) (cadr e*)))]
    [else #f]))

(define (tail-group-prefix e*)
  (define members (map group-member (takef e* group-member)))
  (if (ormap (lambda (m) (has-group-tail-call? (lambda-body (cdr m)))) members)
      (values members (drop e* (length members)))
      (values '() e*)))

(define-pass closure-convert : Lnoletrec (p) -> Lclosure ()
  (Program : Program (p) -> Program ()
    [(program ,e) `(program ,(Expr e (hasheq)))])

  (Code : Lambda (le env captures) -> Code ()
    [(lambda (,x* ...) ,e) `(lambda (,captures ...) (,x* ...) ,(Expr e env))]
    [(lambda (,x* ...) ,x ,e) `(lambda (,captures ...) (,x* ...) ,x ,(Expr e env))])

  (Closure : Lambda (le env) -> Expr ()
    [else
     (define free (free-variables le))
     (define captures (map fresh free))
     (define inner-env
       (for/fold ([env env]) ([x free] [c captures]) (hash-set env x c)))
     `(make-closure ,(Code le inner-env captures)
                    ,(map (lambda (x) (hash-ref env x x)) free) ...)])

  (Group : * (members env) -> Expr ()
    (define names (map car members))
    (define shared (free-variables-of-all (map cdr members) names))
    (define codes
      (for/list ([m members])
        (define captures (map fresh shared))
        (define inner-env
          (for/fold ([env env]) ([x shared] [c captures]) (hash-set env x c)))
        (Code (cdr m) inner-env captures)))
    `(group-closures (,(map (lambda (x) (hash-ref env x x)) shared) ...)
                     ([,names ,codes] ...)))

  (Expr : Expr (e env) -> Expr ()
    [,x (hash-ref env x x)]
    [,le (Closure le env)]
    [(begin ,e* ... ,e)
     (define-values (members rest) (tail-group-prefix e*))
     (define group (if (null? members) '() (list (Group members env))))
     (define rest-converted (map (lambda (e) (Expr e env)) rest))
     `(begin ,(append group rest-converted) ... ,(Expr e env))]
    [(apply ,[e0] ,[e*] ... ,[e1]) `(closure-apply ,e0 ,e* ... ,e1)]
    [(app ,[e] ,[e*] ...) `(closure-call ,e ,e* ...)]))

(define (free-variables-of-all les bound)
  (remove-duplicates (append-map (lambda (le) (free-variables le bound)) les) eq?))
