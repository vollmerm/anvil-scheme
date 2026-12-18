#lang racket/base

(require racket/match
         nanopass/base
         "../languages.rkt")

(provide contract-joins)

(define (jump-counts e)
  (define counts (make-hasheq))
  (let count ([e e])
    (nanopass-case (Lanf Expr) e
      [(let ,x ,r ,e) (count e)]
      [(join ,k (,x* ...) ,e0 ,e1) (count e0) (count e1)]
      [(loop ,k (,x* ...) ,e0 ,e1) (count e0) (count e1)]
      [(jump ,k ,a* ...) (hash-update! counts k add1 0)]
      [(if ,a ,e0 ,e1) (count e0) (count e1)]
      [(case-pair ,a (,x0 ,e0) (,x1 ,e1)) (count e0) (count e1)]
      [(case-null ,a (,x0 ,e0) (,x1 ,e1)) (count e0) (count e1)]
      [else (void)]))
  counts)

(define-pass contract-joins : Lanf (p) -> Lanf ()
  (definitions
    (define (bind xs as body)
      (with-output-language (Lanf Expr)
        (for/foldr ([body body]) ([x xs] [a as])
          `(let ,x ,a ,body))))
    (define (Body e)
      (Expr e (jump-counts e) (hasheq))))

  (Program : Program (p) -> Program ()
    [(program (,proc* ...) ,e)
     `(program (,(map Procedure proc*) ...) ,(Body e))])

  (Procedure : Procedure (proc) -> Procedure ()
    [(procedure ,f (,x0* ...) (,x1* ...) ,e)
     `(procedure ,f (,x0* ...) (,x1* ...) ,(Body e))]
    [(procedure ,f (,x0* ...) (,x1* ...) ,x ,e)
     `(procedure ,f (,x0* ...) (,x1* ...) ,x ,(Body e))])

  (Expr : Expr (e counts moved) -> Expr ()
    [(join ,k (,x* ...) ,e0 ,e1)
     (case (hash-ref counts k 0)
       [(0) (Expr e1 counts moved)]
       [(1) (Expr e1 counts (hash-set moved k (cons x* e0)))]
       [else `(join ,k (,x* ...) ,(Expr e0 counts moved) ,(Expr e1 counts moved))])]
    [(loop ,k (,x* ...) ,e0 ,e1)
     (define back (hash-ref (jump-counts e0) k 0))
     (define entries (- (hash-ref counts k 0) back))
     (cond
       [(= entries 0) (Expr e1 counts moved)]
       [(and (= entries 1) (= back 0)) (Expr e1 counts (hash-set moved k (cons x* e0)))]
       [else `(loop ,k (,x* ...) ,(Expr e0 counts moved) ,(Expr e1 counts moved))])]
    [(jump ,k ,a* ...)
     (match (hash-ref moved k #f)
       [(cons x* body) (bind x* a* (Expr body counts moved))]
       [#f `(jump ,k ,a* ...)])]))
