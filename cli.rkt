#lang racket/base

(require racket/cmdline
         racket/list
         racket/pretty
         "compiler/pipeline.rkt"
         "compiler/read.rkt"
         "compiler/languages.rkt"
         "compiler/interpret.rkt"
         "compiler/build.rkt"
         "compiler/cons/lattice.rkt")

(provide main)

(define (main argv)
  (define stop-after (car (reverse (pass-names))))
  (define dump-after '())
  (define shape-depth (current-shape-depth))
  (define interpret? #f)
  (define run? #f)
  (define output #f)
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
     [("--interpret") "Interpret the program in Lanf and print its value"
      (set! interpret? #t)]
     [("--run") "Compile the program to an executable, run it, and print its value"
      (set! run? #t)]
     [("-o") file "Compile the program to the executable <file>"
      (set! output file)]
     #:args (source-file) source-file))
  (define (show name program)
    (when (memq name dump-after)
      (printf ";; ~a\n" name)
      (print-program program)
      (newline)))
  (define (print-program program)
    (if (string? program) (write-string program) (pretty-write program)))
  (define (reaches? name)
    (memq stop-after (member name (pass-names))))
  (define compiled-language (last-pass-in-language 'Lanf))
  (when interpret?
    (unless (reaches? 'anf-convert)
      (raise-user-error 'anvil "--interpret needs the program in Lanf, so compilation must reach anf-convert"))
    (when (reaches? (next-pass compiled-language))
      (set! stop-after compiled-language)))
  (when (and (or run? output) (not (eq? stop-after (last (pass-names)))))
    (raise-user-error 'anvil "--run and -o need the whole compiler, so they cannot be used with --stop-after"))
  (when (and interpret? (or run? output))
    (raise-user-error 'anvil "--interpret cannot be used with --run or -o"))
  (define result
    (with-handlers ([exn:fail? (lambda (e) (raise-user-error (exn-message e)))])
      (parameterize ([current-shape-depth shape-depth])
        (compile-program (read-program-file file) #:stop-after stop-after #:observe show))))
  (cond
    [interpret?
     (with-handlers ([exn:fail? (lambda (e) (raise-user-error (exn-message e)))])
       (pretty-write (interpret (parse-Lanf result))))]
    [output (build-executable result output)]
    [run?
     (flush-output)
     (exit (run-executable result))]
    [(null? dump-after)
     (print-program result)]))
