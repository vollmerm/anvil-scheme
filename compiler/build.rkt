#lang racket/base

(require racket/file
         racket/port
         racket/runtime-path
         racket/system)

(provide build-executable
         run-executable)

(define-runtime-path runtime-source "../runtime/runtime.c")

(define (find-c-compiler)
  (or (find-executable-path "clang")
      (find-executable-path "cc")
      (raise-user-error 'anvil "could not find clang or cc to assemble the program")))

(define (build-executable assembly output)
  (define directory (make-temporary-directory "anvil~a"))
  (define assembly-file (build-path directory "program.s"))
  (dynamic-wind
   void
   (lambda ()
     (call-with-output-file assembly-file (lambda (out) (write-string assembly out)))
     (define errors (open-output-string))
     (define ok?
       (parameterize ([current-error-port errors] [current-output-port errors])
         (system* (find-c-compiler) "-O2" "-o" (path->string (path->complete-path output))
                  (path->string assembly-file) (path->string runtime-source))))
     (unless ok?
       (raise-user-error 'anvil "the C compiler failed:\n~a" (get-output-string errors))))
   (lambda () (delete-directory/files directory))))

(define (run-executable assembly)
  (define directory (make-temporary-directory "anvil~a"))
  (define executable (build-path directory "program"))
  (dynamic-wind
   void
   (lambda ()
     (build-executable assembly executable)
     (system*/exit-code executable))
   (lambda () (delete-directory/files directory))))
