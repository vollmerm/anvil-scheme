#lang racket/base

(require racket/list
         racket/set
         nanopass/base
         "../languages.rkt"
         "../lanf.rkt")

(provide remove-dead-definitions)

(define removable-operations
  '(cons pair? null? symbol? eq? char? string? vector? unsafe-car unsafe-cdr))

(define (removable? r)
  (nanopass-case (Lanf Rhs) r
    [(primcall ,pr ,a* ...) (and (memq pr removable-operations) #t)]
    [,a #t]
    [else #f]))

(define (rhs-atoms r)
  (nanopass-case (Lanf Rhs) r
    [(primcall ,pr ,a* ...) a*]
    [(make-closure ,f ,a* ...) a*]
    [(closure-call ,a ,a* ...) (cons a a*)]
    [(closure-apply ,a0 ,a* ... ,a1) (cons a0 (append a* (list a1)))]
    [,a (list a)]))

(define (variables as)
  (filter-map atom-variable as))

(define (live-variables bodies)
  (define live (mutable-seteq))
  (define definitions (make-hasheq))
  (define parameters (make-hasheq))
  (define arguments (make-hasheq))
  (define work '())
  (define (mark! x)
    (unless (set-member? live x)
      (set-add! live x)
      (set! work (cons x work))))
  (define (mark-atoms! as)
    (for-each mark! (variables as)))
  (define (note-parameters! k xs)
    (for ([x xs] [i (in-naturals)])
      (hash-set! parameters x (cons k i))))
  (define (gather e)
    (nanopass-case (Lanf Expr) e
      [(let ,x ,r ,e)
       (if (removable? r)
           (hash-set! definitions x (variables (rhs-atoms r)))
           (mark-atoms! (rhs-atoms r)))
       (gather e)]
      [(join ,k (,x* ...) ,e0 ,e1) (note-parameters! k x*) (gather e0) (gather e1)]
      [(loop ,k (,x* ...) ,e0 ,e1) (note-parameters! k x*) (gather e0) (gather e1)]
      [(jump ,k ,a* ...) (hash-update! arguments k (lambda (args) (cons a* args)) '())]
      [(if ,a ,e0 ,e1) (mark-atoms! (list a)) (gather e0) (gather e1)]
      [(case-pair ,a (,x0 ,e0) (,x1 ,e1)) (mark-atoms! (list a)) (gather e0) (gather e1)]
      [(case-null ,a (,x0 ,e0) (,x1 ,e1)) (mark-atoms! (list a)) (gather e0) (gather e1)]
      [(return ,a) (mark-atoms! (list a))]
      [(tail-call ,a ,a* ...) (mark-atoms! (cons a a*))]
      [(tail-apply ,a0 ,a* ... ,a1) (mark-atoms! (cons a0 (cons a1 a*)))]
      [(direct-tail-call ,f ,a* ...) (mark-atoms! a*)]))
  (define (needs! x)
    (cond
      [(hash-ref parameters x #f)
       => (lambda (k+i)
            (for ([args (hash-ref arguments (car k+i) '())])
              (mark-atoms! (list (list-ref args (cdr k+i))))))]
      [(hash-ref definitions x #f)
       => (lambda (xs) (for-each mark! xs))]))
  (for-each gather bodies)
  (let loop ()
    (unless (null? work)
      (define x (car work))
      (set! work (cdr work))
      (needs! x)
      (loop)))
  live)

(define-pass remove-dead-definitions : Lanf (p) -> Lanf ()
  (definitions
    (define live (live-variables (program-bodies p)))
    (define (live? x) (set-member? live x)))

  (Expr : Expr (e joins) -> Expr ()
    [(let ,x ,r ,e)
     (if (and (removable? r) (not (live? x)))
         (Expr e joins)
         `(let ,x ,r ,(Expr e joins)))]
    [(join ,k (,x* ...) ,e0 ,e1)
     `(join ,k (,(filter live? x*) ...)
        ,(Expr e0 joins)
        ,(Expr e1 (hash-set joins k x*)))]
    [(loop ,k (,x* ...) ,e0 ,e1)
     (define inner (hash-set joins k x*))
     `(loop ,k (,(filter live? x*) ...) ,(Expr e0 inner) ,(Expr e1 inner))]
    [(jump ,k ,a* ...)
     `(jump ,k ,(for/list ([x (hash-ref joins k)] [a a*] #:when (live? x)) a) ...)])

  (Procedure : Procedure (proc) -> Procedure ()
    [(procedure ,f (,x0* ...) (,x1* ...) ,e)
     `(procedure ,f (,x0* ...) (,x1* ...) ,(Expr e (hash)))]
    [(procedure ,f (,x0* ...) (,x1* ...) ,x ,e)
     `(procedure ,f (,x0* ...) (,x1* ...) ,x ,(Expr e (hash)))])

  (Program : Program (p) -> Program ()
    [(program (,proc* ...) ,e)
     `(program (,(map Procedure proc*) ...) ,(Expr e (hash)))]))
