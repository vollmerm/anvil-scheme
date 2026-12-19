#lang racket/base

(require racket/list
         nanopass/base
         "../languages.rkt"
         "../lanf.rkt"
         "../fresh.rkt")

(provide explicate-control)

(define-pass explicate-control : Lanf (p) -> Lblock ()
  (definitions
    (define order '())
    (define blocks (make-hasheq))
    (define (make-block! l e joins [statements '()])
      (set! order (cons l order))
      (define-values (body tail) (Explicate e joins))
      (hash-set! blocks l
                 (with-output-language (Lblock Block)
                   `(block ,l (,(append statements body) ...) ,tail))))
    (define (arm e joins [bind #f] [subject #f])
      (define l (fresh 'block))
      (make-block! l e joins
                   (if bind
                       (list (with-output-language (Lblock Statement) `(set ,bind ,(Atom subject))))
                       '()))
      l)
    (define (jump-moves ys as)
      (with-output-language (Lblock Statement)
        (define sources (filter-map atom-variable as))
        (if (ormap (lambda (y) (memq y sources)) ys)
            (let ([ts (map fresh ys)])
              (append (for/list ([t ts] [a as]) `(set ,t ,(Atom a)))
                      (for/list ([y ys] [t ts]) `(set ,y ,t))))
            (for/list ([y ys] [a as]) `(set ,y ,(Atom a))))))
    (define (blocks-of e)
      (set! order '())
      (hash-clear! blocks)
      (make-block! (fresh 'entry) e (hasheq))
      (for/list ([l (reverse order)]) (hash-ref blocks l))))

  (Program : Program (p) -> Program ()
    [(program (,proc* ...) ,e)
     (define main
       (with-output-language (Lblock Procedure)
         `(procedure main () () (,(blocks-of e) ...))))
     `(program main (,(map Procedure proc*) ... ,main))])

  (Procedure : Procedure (proc) -> Procedure ()
    [(procedure ,f (,x0* ...) (,x1* ...) ,e)
     `(procedure ,f (,x0* ...) (,x1* ...) (,(blocks-of e) ...))]
    [(procedure ,f (,x0* ...) (,x1* ...) ,x ,e)
     `(procedure ,f (,x0* ...) (,x1* ...) ,x (,(blocks-of e) ...))])

  (Atom : Atom (a) -> Atom ())

  (Rhs : Rhs (r) -> Rhs ())

  (Explicate : Expr (e joins) -> * (statements tail)
    [(let ,x ,r ,e)
     (define-values (statements tail) (Explicate e joins))
     (values (cons (in-context Statement `(set ,x ,(Rhs r))) statements) tail)]
    [(join ,k (,x* ...) ,e0 ,e1)
     (make-block! k e0 joins)
     (Explicate e1 (hash-set joins k x*))]
    [(loop ,k (,x* ...) ,e0 ,e1)
     (define inner (hash-set joins k x*))
     (make-block! k e0 inner)
     (Explicate e1 inner)]
    [(jump ,k ,a* ...)
     (values (jump-moves (hash-ref joins k) a*) (in-context Tail `(goto ,k)))]
    [(if ,a ,e0 ,e1)
     (define l0 (arm e0 joins))
     (define l1 (arm e1 joins))
     (values '() (in-context Tail `(if ,(Atom a) ,l0 ,l1)))]
    [(case-pair ,a (,x0 ,e0) (,x1 ,e1))
     (define l0 (arm e0 joins x0 a))
     (define l1 (arm e1 joins x1 a))
     (values '() (in-context Tail `(case-pair ,(Atom a) ,l0 ,l1)))]
    [(case-null ,a (,x0 ,e0) (,x1 ,e1))
     (define l0 (arm e0 joins x0 a))
     (define l1 (arm e1 joins x1 a))
     (values '() (in-context Tail `(case-null ,(Atom a) ,l0 ,l1)))]
    [(return ,a) (values '() (in-context Tail `(return ,(Atom a))))]
    [(tail-call ,a ,a* ...)
     (values '() (in-context Tail `(tail-call ,(Atom a) ,(map Atom a*) ...)))]
    [(tail-apply ,a0 ,a* ... ,a1)
     (values '() (in-context Tail `(tail-apply ,(Atom a0) ,(map Atom a*) ... ,(Atom a1))))]
    [(direct-tail-call ,f ,a* ...)
     (values '() (in-context Tail `(direct-tail-call ,f ,(map Atom a*) ...)))]))
