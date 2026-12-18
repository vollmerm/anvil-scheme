#lang racket/base

(require nanopass/base
         "../languages.rkt")

(provide propagate-copies)

(define (copyable? a)
  (nanopass-case (Lanf Atom) a
    [,x #t]
    [(quote ,d) (not (or (pair? d) (string? d)))]))

(define-pass propagate-copies : Lanf (p) -> Lanf ()
  (definitions
    (define (with-copy copies x a)
      (if (copyable? a) (hash-set copies x a) copies)))

  (Program : Program (p) -> Program ()
    [(program (,proc* ...) ,e)
     `(program (,(map Procedure proc*) ...) ,(Expr e (hasheq)))])

  (Procedure : Procedure (proc) -> Procedure ()
    [(procedure ,f (,x0* ...) (,x1* ...) ,e)
     `(procedure ,f (,x0* ...) (,x1* ...) ,(Expr e (hasheq)))]
    [(procedure ,f (,x0* ...) (,x1* ...) ,x ,e)
     `(procedure ,f (,x0* ...) (,x1* ...) ,x ,(Expr e (hasheq)))])

  (Atom : Atom (a copies) -> Atom ()
    [,x (hash-ref copies x x)])

  (Rhs : Rhs (r copies) -> Rhs ())

  (Expr : Expr (e copies) -> Expr ()
    [(let ,x ,r ,e)
     (define source
       (nanopass-case (Lanf Rhs) r
         [,a (let ([a (Atom a copies)]) (and (copyable? a) a))]
         [else #f]))
     (if source
         (Expr e (hash-set copies x source))
         `(let ,x ,(Rhs r copies) ,(Expr e copies)))]
    [(case-pair ,a (,x0 ,e0) (,x1 ,e1))
     (define subject (Atom a copies))
     `(case-pair ,subject
        (,x0 ,(Expr e0 (with-copy copies x0 subject)))
        (,x1 ,(Expr e1 (with-copy copies x1 subject))))]
    [(case-null ,a (,x0 ,e0) (,x1 ,e1))
     (define subject (Atom a copies))
     `(case-null ,subject
        (,x0 ,(Expr e0 (with-copy copies x0 subject)))
        (,x1 ,(Expr e1 (with-copy copies x1 subject))))]))
