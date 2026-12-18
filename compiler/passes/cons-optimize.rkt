#lang racket/base

(require racket/match
         racket/list
         nanopass/base
         "../languages.rkt"
         "../cons/lattice.rkt"
         "../cons/transfer.rkt"
         "../cons/analyze.rkt"
         "../lanf.rkt"
         "../cons/check.rkt")

(provide cons-optimize)

(define (analyze-and-check params body)
  (define approx (approx-of (analyze-procedure params body)))
  (and (check-procedure params body approx) approx))

(define (varying approx xs)
  (filter (lambda (x) (not (constant? (approx x)))) xs))

(define-pass cons-optimize : Lanf (p) -> Lanf ()
  (definitions
    (define (bind-constants approx xs body)
      (with-output-language (Lanf Expr)
        (for/foldr ([body body]) ([x xs])
          (match (approx x)
            [(constant c) `(let ,x (quote ,c) ,body)]
            [_ body]))))
    (define (case-arms approx a x0 x1 e0 e1 both)
      (with-output-language (Lanf Expr)
        (cond
          [(and (eq? (approx x1) 'bot) (not (eq? (approx x0) 'bot))) `(let ,x0 ,a ,e0)]
          [(and (eq? (approx x0) 'bot) (not (eq? (approx x1) 'bot))) `(let ,x1 ,a ,e1)]
          [else (both e0 e1)]))))

  (Program : Program (p) -> Program ()
    [(program (,proc* ...) ,e)
     (define approxes
       (for/list ([proc proc*])
         (analyze-and-check (procedure-parameters proc) (procedure-body proc))))
     (define main (analyze-and-check '() e))
     (if (and main (andmap values approxes))
         `(program (,(map Procedure proc* approxes) ...) ,(Expr e main (hash)))
         p)])

  (Procedure : Procedure (proc approx) -> Procedure ()
    [(procedure ,f (,x0* ...) (,x1* ...) ,e)
     `(procedure ,f (,x0* ...) (,x1* ...) ,(Expr e approx (hash)))]
    [(procedure ,f (,x0* ...) (,x1* ...) ,x ,e)
     `(procedure ,f (,x0* ...) (,x1* ...) ,x ,(Expr e approx (hash)))])

  (Access : Rhs (r approx) -> Rhs ()
    [(primcall ,pr ,a)
     (guard (memq pr '(car unsafe-car cdr unsafe-cdr)))
     (define car? (memq pr '(car unsafe-car)))
     (match (atom-approx approx a)
       [(pair-of _ car-name _ cdr-name)
        (define name (if car? car-name cdr-name))
        (cond
          [name name]
          [car? `(primcall unsafe-car ,a)]
          [else `(primcall unsafe-cdr ,a)])]
       [_ r])]
    [else r])

  (Rhs : Rhs (r approx) -> Rhs ()
    [else
     (match (transfer approx r)
       [(constant c) `(quote ,c)]
       [_ (Access r approx)])])

  (Expr : Expr (e approx joins) -> Expr ()
    [(let ,x ,r ,e) `(let ,x ,(Rhs r approx) ,(Expr e approx joins))]
    [(join ,k (,x* ...) ,e0 ,e1)
     `(join ,k (,(varying approx x*) ...)
        ,(bind-constants approx x* (Expr e0 approx joins))
        ,(Expr e1 approx (hash-set joins k x*)))]
    [(loop ,k (,x* ...) ,e0 ,e1)
     (define inner (hash-set joins k x*))
     `(loop ,k (,(varying approx x*) ...)
        ,(bind-constants approx x* (Expr e0 approx inner))
        ,(Expr e1 approx inner))]
    [(jump ,k ,a* ...)
     (define x* (hash-ref joins k))
     `(jump ,k ,(for/list ([x x*] [a a*] #:unless (constant? (approx x))) a) ...)]
    [(if ,a ,e0 ,e1)
     (match (atom-approx approx a)
       [(constant #f) (Expr e1 approx joins)]
       [(constant _) (Expr e0 approx joins)]
       [_ `(if ,a ,(Expr e0 approx joins) ,(Expr e1 approx joins))])]
    [(case-pair ,a (,x0 ,e0) (,x1 ,e1))
     (case-arms approx a x0 x1 (Expr e0 approx joins) (Expr e1 approx joins)
                (lambda (e0 e1) `(case-pair ,a (,x0 ,e0) (,x1 ,e1))))]
    [(case-null ,a (,x0 ,e0) (,x1 ,e1))
     (case-arms approx a x0 x1 (Expr e0 approx joins) (Expr e1 approx joins)
                (lambda (e0 e1) `(case-null ,a (,x0 ,e0) (,x1 ,e1))))]))
