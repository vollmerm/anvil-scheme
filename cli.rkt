#lang racket/base

(require racket/cmdline
         racket/pretty
         "compiler/pipeline.rkt"
         "compiler/read.rkt")

(provide main)

(define (main argv)
  (define stop-after (car (reverse (pass-names))))
  (define dump-after '())
  (define (pass-argument s)
    (define name (string->symbol s))
    (unless (memq name (pass-names))
      (raise-user-error 'anvil "unknown pass ~a; expected one of ~a" s (pass-names)))
    name)
  (define file
    (command-line
     #:program "anvil"
     #:argv argv
     #:multi
     [("--dump-after") pass "Print the program after <pass>"
      (set! dump-after (cons (pass-argument pass) dump-after))]
     #:once-each
     [("--dump-all") "Print the program after every pass"
      (set! dump-after (pass-names))]
     [("--stop-after") pass "Stop compiling after <pass>"
      (set! stop-after (pass-argument pass))]
     #:args (source-file) source-file))
  (define (show name program)
    (when (memq name dump-after)
      (printf ";; ~a\n" name)
      (pretty-write program)
      (newline)))
  (define result
    (with-handlers ([exn:fail? (lambda (e) (raise-user-error (exn-message e)))])
      (compile-program (read-program-file file) #:stop-after stop-after #:observe show)))
  (when (null? dump-after)
    (pretty-write result)))
