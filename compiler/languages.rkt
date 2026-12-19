#lang racket/base

(require nanopass/base
         "primitives.rkt")

(provide Lsrc unparse-Lsrc parse-Lsrc
         Lcore unparse-Lcore parse-Lcore
         Lpure unparse-Lpure parse-Lpure
         Ltail unparse-Ltail parse-Ltail
         Lnoletrec unparse-Lnoletrec parse-Lnoletrec
         Lclosure unparse-Lclosure parse-Lclosure
         Lanf unparse-Lanf parse-Lanf
         Lblock unparse-Lblock parse-Lblock
         Lmachine unparse-Lmachine parse-Lmachine
         datum?
         register?)

(define (datum? x)
  (or (fixnum-value? x) (boolean? x) (char? x) (string? x) (null? x) (symbol? x)
      (and (pair? x) (datum? (car x)) (datum? (cdr x)))))

(define-language Lsrc
  (terminals
   (symbol (x))
   (datum (d))
   (primitive (pr)))
  (Program (p)
    (program def* ... e))
  (Definition (def)
    (define x e))
  (Body (bd)
    (body (def* ...) e* ... e))
  (CondClause (cl)
    (test e bd)
    (test=> e0 e1)
    (test-value e)
    (else bd))
  (CaseClause (cc)
    (keys (d* ...) bd)
    (else bd))
  (Template (tm)
    (qq-datum d)
    (qq-pair tm0 tm1)
    (qq-unquote e))
  (Expr (e)
    x
    (quote d)
    (if e0 e1 e2)
    (when e bd)
    (unless e bd)
    (begin e* ... e)
    (lambda (x* ...) bd)
    (lambda (x* ...) x bd)
    (let ([x* e*] ...) bd)
    (let x ([x* e*] ...) bd)
    (let* ([x* e*] ...) bd)
    (letrec ([x* e*] ...) bd)
    (cond cl* ...)
    (case e cc* ...)
    (and e* ...)
    (or e* ...)
    (qq tm)
    (primref pr)
    (primcall pr e* ...)
    (apply e0 e* ... e1)
    (app e e* ...)))

(define-language Lcore
  (terminals
   (symbol (x))
   (datum (d))
   (primitive (pr)))
  (Program (p)
    (program def* ... e))
  (Definition (def)
    (define x e))
  (Expr (e)
    x
    (quote d)
    (if e0 e1 e2)
    (begin e* ... e)
    (lambda (x* ...) e)
    (lambda (x* ...) x e)
    (let ([x* e*] ...) e)
    (letrec ([x* e*] ...) e)
    (primcall pr e* ...)
    (apply e0 e* ... e1)
    (app e e* ...)))

(define-language Lpure
  (terminals
   (symbol (x))
   (datum (d))
   (primitive (pr)))
  (Program (p)
    (program e))
  (Lambda (le)
    (lambda (x* ...) e)
    (lambda (x* ...) x e))
  (Expr (e)
    x
    le
    (quote d)
    (if e0 e1 e2)
    (begin e* ... e)
    (let ([x* e*] ...) e)
    (letrec ([x* le*] ...) e)
    (primcall pr e* ...)
    (apply e0 e* ... e1)
    (app e e* ...)))

(define-language Ltail
  (extends Lpure)
  (Expr (e)
    (+ (self-tail-call x e* ...)
       (group-tail-call x e* ...))))

(define-language Lnoletrec
  (extends Ltail)
  (Expr (e)
    (- (letrec ([x* le*] ...) e))))

(define-language Lclosure
  (terminals
   (symbol (x c))
   (datum (d))
   (primitive (pr)))
  (Program (p)
    (program e))
  (Code (cd)
    (lambda (c* ...) (x* ...) e)
    (lambda (c* ...) (x* ...) x e))
  (Expr (e)
    x
    (quote d)
    (if e0 e1 e2)
    (begin e* ... e)
    (let ([x* e*] ...) e)
    (make-closure cd e* ...)
    (group-closures (e* ...) ([x* cd*] ...))
    (primcall pr e* ...)
    (closure-apply e0 e* ... e1)
    (closure-call e e* ...)
    (self-tail-call x e* ...)
    (group-tail-call x e* ...)))

(define-language Lanf
  (terminals
   (symbol (x f k))
   (datum (d))
   (operation (pr)))
  (Program (p)
    (program (proc* ...) e))
  (Procedure (proc)
    (procedure f (x0* ...) (x1* ...) e)
    (procedure f (x0* ...) (x1* ...) x e))
  (Atom (a)
    x
    (quote d))
  (Rhs (r)
    a
    (primcall pr a* ...)
    (make-closure f a* ...)
    (closure-call a a* ...)
    (closure-apply a0 a* ... a1))
  (Expr (e)
    (let x r e)
    (join k (x* ...) e0 e1)
    (loop k (x* ...) e0 e1)
    (jump k a* ...)
    (if a e0 e1)
    (case-pair a (x0 e0) (x1 e1))
    (case-null a (x0 e0) (x1 e1))
    (return a)
    (tail-call a a* ...)
    (tail-apply a0 a* ... a1)
    (direct-tail-call f a* ...)))

(define-language Lblock
  (terminals
   (symbol (x f l))
   (datum (d))
   (operation (pr)))
  (Program (p)
    (program f (proc* ...)))
  (Procedure (proc)
    (procedure f (x0* ...) (x1* ...) (bl* ...))
    (procedure f (x0* ...) (x1* ...) x (bl* ...)))
  (Block (bl)
    (block l (s* ...) t))
  (Atom (a)
    x
    (quote d))
  (Rhs (r)
    a
    (primcall pr a* ...)
    (make-closure f a* ...)
    (closure-call a a* ...)
    (closure-apply a0 a* ... a1))
  (Statement (s)
    (set x r))
  (Tail (t)
    (goto l)
    (if a l0 l1)
    (case-pair a l0 l1)
    (case-null a l0 l1)
    (return a)
    (tail-call a a* ...)
    (tail-apply a0 a* ... a1)
    (direct-tail-call f a* ...)))

(define registers
  '(x0 x1 x2 x3 x4 x5 x6 x7 x8 x13 x14 x15 x16 x17
    x19 x20 x21 x22 x23 x24 x25 x26 x27 x28))

(define (register? x)
  (and (memq x registers) #t))

(define-language Lmachine
  (terminals
   (symbol (x f l c))
   (integer (n))
   (register (r))
   (string (s)))
  (Program (p)
    (program f (s* ...) (dt* ...) (proc* ...)))
  (Data (dt)
    (words l w* ...)
    (characters l s))
  (Word (w)
    n
    (address l n))
  (Procedure (proc)
    (procedure f (bl* ...))
    (procedure f n (r* ...) (bl* ...)))
  (Block (bl)
    (block l (i* ...)))
  (Operand (o)
    x
    (reg r)
    (stack n)
    (imm n)
    (address l n))
  (Instruction (i)
    (move o0 o1)
    (load o0 o1 n)
    (store o0 o1 n)
    (equal-set o0 o1 o2)
    (tag-set o0 o1 n)
    (call-runtime c (r* ...))
    (call-closure (r* ...))
    (check-argument-count n)
    (jump l)
    (branch-equal o0 o1 l0 l1)
    (branch-tag o n l0 l1)
    (return)
    (tail-procedure f (r* ...))
    (tail-closure (r* ...))
    (tail-runtime c (r* ...))))

(define-parser parse-Lsrc Lsrc)
(define-parser parse-Lcore Lcore)
(define-parser parse-Lpure Lpure)
(define-parser parse-Ltail Ltail)
(define-parser parse-Lnoletrec Lnoletrec)
(define-parser parse-Lclosure Lclosure)
(define-parser parse-Lanf Lanf)
(define-parser parse-Lblock Lblock)
(define-parser parse-Lmachine Lmachine)
