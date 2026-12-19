#lang racket/base

(require racket/list
         nanopass/base
         "../languages.rkt"
         "../allocation/liveness.rkt"
         "../allocation/linear-scan.rkt"
         "../allocation/registers.rkt")

(provide allocate-registers)

(define-pass allocate-registers : Lmachine (p) -> Lmachine ()
  (Procedure : Procedure (proc) -> Procedure ()
    [(procedure ,f (,bl* ...))
     (define points (liveness bl*))
     (define-values (homes slots)
       (linear-scan (live-intervals points) (copy-points points) (move-partners points)))
     (define used
       (for/list ([r callee-saved-registers]
                  #:when (for/or ([home (in-hash-values homes)])
                           (equal? home (cons 'register r))))
         r))
     (define blocks (for/list ([bl bl*]) (Block bl homes)))
     `(procedure ,f ,slots (,used ...) (,blocks ...))])

  (Block : Block (bl homes) -> Block ()
    [(block ,l (,i* ...))
     (define instructions
       (for/list ([i i*]) (Instruction i homes)))
     `(block ,l (,(filter-not self-move? instructions) ...))])

  (Instruction : Instruction (i homes) -> Instruction ())

  (Operand : Operand (o homes) -> Operand ()
    [,x
     (define home (hash-ref homes x))
     (if (eq? (car home) 'register)
         `(reg ,(cdr home))
         `(stack ,(cdr home)))]))
