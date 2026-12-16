#lang racket/base

(require racket/list
         racket/match
         racket/set
         nanopass/base
         "../languages.rkt"
         "../graph.rkt")

(provide purify-letrec)

(define (references e)
  (define (all es)
    (for/fold ([names (seteq)]) ([e es])
      (set-union names (references e))))
  (nanopass-case (Lcore Expr) e
    [,x (seteq x)]
    [(quote ,d) (seteq)]
    [(if ,e0 ,e1 ,e2) (all (list e0 e1 e2))]
    [(begin ,e* ... ,e) (all (cons e e*))]
    [(lambda (,x* ...) ,e) (references e)]
    [(lambda (,x* ...) ,x ,e) (references e)]
    [(let ([,x* ,e*] ...) ,e) (all (cons e e*))]
    [(letrec ([,x* ,e*] ...) ,e) (all (cons e e*))]
    [(primcall ,pr ,e* ...) (all e*)]
    [(apply ,e0 ,e* ... ,e1) (all (cons e0 (cons e1 e*)))]
    [(app ,e ,e* ...) (all (cons e e*))]))

(define (lambda-expr? e)
  (nanopass-case (Lcore Expr) e
    [(lambda (,x* ...) ,e) #t]
    [(lambda (,x* ...) ,x ,e) #t]
    [else #f]))

(struct binding (name init lambda? position needs))

(struct value-frame (binding))
(struct procedures-frame (bindings))

(define (make-bindings x* e*)
  (define names (list->seteq x*))
  (for/list ([x x*] [e e*] [position (in-naturals)])
    (binding x e (lambda-expr? e) position (set-intersect (references e) names))))

(define (reachable start by-name)
  (let loop ([todo (set->list start)] [seen (seteq)])
    (cond
      [(null? todo) seen]
      [(set-member? seen (car todo)) (loop (cdr todo) seen)]
      [else
       (define b (hash-ref by-name (car todo)))
       (loop (if (binding-lambda? b)
                 (append (set->list (binding-needs b)) (cdr todo))
                 (cdr todo))
             (set-add seen (car todo)))])))

(define (check-initialized b reached by-name)
  (define too-late
    (for/list ([name reached]
               #:unless (binding-lambda? (hash-ref by-name name))
               #:when (>= (binding-position (hash-ref by-name name)) (binding-position b)))
      (hash-ref by-name name)))
  (unless (null? too-late)
    (define first-late (argmin binding-position too-late))
    (error 'purify-letrec "~a is used before it is initialized, by the definition of ~a"
           (binding-name first-late) (binding-name b))))

(define (procedure-frames procedures by-name)
  (define components
    (strongly-connected-components
     (map binding-name procedures)
     (lambda (name) (set->list (binding-needs (hash-ref by-name name))))))
  (for/list ([component components])
    (procedures-frame (map (lambda (name) (hash-ref by-name name)) component))))

(define (order-bindings bindings)
  (define by-name
    (for/hasheq ([b bindings]) (values (binding-name b) b)))
  (define (procedures-in names emitted)
    (filter (lambda (b)
              (and (binding-lambda? b)
                   (set-member? names (binding-name b))
                   (not (set-member? emitted (binding-name b)))))
            bindings))
  (let loop ([rest bindings] [emitted (seteq)] [frames '()])
    (cond
      [(null? rest)
       (define remaining (procedures-in (list->seteq (map binding-name bindings)) emitted))
       (append (reverse frames) (procedure-frames remaining by-name))]
      [(binding-lambda? (car rest)) (loop (cdr rest) emitted frames)]
      [else
       (define b (car rest))
       (define reached (reachable (binding-needs b) by-name))
       (check-initialized b reached by-name)
       (define needed (procedures-in reached emitted))
       (loop (cdr rest)
             (set-union emitted (list->seteq (map binding-name needed)))
             (cons (value-frame b)
                   (append (reverse (procedure-frames needed by-name)) frames)))])))

(define (definition-parts def*)
  (for/lists (x* e*) ([def def*])
    (nanopass-case (Lcore Definition) def
      [(define ,x ,e) (values x e)])))

(define-pass purify-letrec : Lcore (p) -> Lpure ()
  (Program : Program (p) -> Program ()
    [(program ,def* ... ,e)
     (define-values (x* e*) (definition-parts def*))
     `(program ,(Group x* e* e))])

  (Group : * (x* e* body) -> Expr ()
    (define frames (order-bindings (make-bindings x* e*)))
    (for/foldr ([inner (Expr body)]) ([frame frames])
      (match frame
        [(value-frame b)
         `(let ([,(binding-name b) ,(Expr (binding-init b))]) ,inner)]
        [(procedures-frame bs)
         `(letrec ([,(map binding-name bs) ,(map (lambda (b) (Expr (binding-init b))) bs)] ...)
            ,inner)])))

  (Expr : Expr (e) -> Expr ()
    [(letrec ([,x* ,e*] ...) ,e) (Group x* e* e)]))
