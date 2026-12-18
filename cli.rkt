#lang racket/base

(require racket/cmdline
         racket/pretty
         "compiler/pipeline.rkt"
         "compiler/read.rkt"
         "compiler/languages.rkt"
         "compiler/interpret.rkt"
         "compiler/cons/lattice.rkt")

(provide main)

(define (main argv)
  (define stop-after (car (reverse (pass-names))))
  (define dump-after '())
  (define shape-depth (current-shape-depth))
  (define run? #f)
  (define (pass-argument s)
    (define name (string->symbol s))
    (unless (memq name (pass-names))
      (raise-user-error 'anvil "unknown pass ~a; expected one of ~a" s (pass-names)))
    name)
  (define (depth-argument s)
    (define k (string->number s))
    (unless (exact-nonnegative-integer? k)
      (raise-user-error 'anvil "--shape-depth expects a natural number, not ~a" s))
    k)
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
     [("--shape-depth") k "How deeply the cons analysis describes nested pairs"
      (set! shape-depth (depth-argument k))]
     [("--run") "Run the compiled program and print its value"
      (set! run? #t)]
     #:args (source-file) source-file))
  (define (show name program)
    (when (memq name dump-after)
      (printf ";; ~a\n" name)
      (pretty-write program)
      (newline)))
  (define result
    (with-handlers ([exn:fail? (lambda (e) (raise-user-error (exn-message e)))])
      (parameterize ([current-shape-depth shape-depth])
        (compile-program (read-program-file file) #:stop-after stop-after #:observe show))))
  (cond
    [run?
     (unless (memq stop-after (member 'anf-convert (pass-names)))
       (raise-user-error 'anvil "--run needs the program in Lanf, so compilation must reach anf-convert"))
     (with-handlers ([exn:fail? (lambda (e) (raise-user-error (exn-message e)))])
       (pretty-write (interpret (parse-Lanf result))))]
    [(null? dump-after)
     (pretty-write result)]))
