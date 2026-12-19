#lang racket/base

(require racket/list
         nanopass/base
         "../languages.rkt"
         "../allocation/liveness.rkt"
         "../allocation/coalesce.rkt")

(provide coalesce-copies)

(define-pass coalesce-copies : Lmachine (p) -> Lmachine ()
  (Procedure : Procedure (proc) -> Procedure ()
    [(procedure ,f (,bl* ...))
     (define renames (coalesce bl*))
     `(procedure ,f (,(for/list ([bl bl*]) (Block bl renames)) ...))])

  (Block : Block (bl renames) -> Block ()
    [(block ,l (,i* ...))
     (define instructions
       (for/list ([i i*]) (Instruction i renames)))
     `(block ,l (,(filter-not self-move? instructions) ...))])

  (Instruction : Instruction (i renames) -> Instruction ())

  (Operand : Operand (o renames) -> Operand ()
    [,x (hash-ref renames x x)]))
