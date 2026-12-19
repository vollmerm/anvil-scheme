#lang racket/base

(require racket/file
         racket/path
         racket/port
         racket/runtime-path
         racket/system
         rackunit
         "../compiler/pipeline.rkt"
         "../compiler/read.rkt"
         "../compiler/build.rkt"
         "../compiler/cons/lattice.rkt")

(define-runtime-path here ".")

(define (native-target?)
  (and (eq? (system-type 'os) 'macosx)
       (eq? (system-type 'arch) 'aarch64)
       (find-executable-path "clang")
       #t))

(define (run-native source)
  (define directory (make-temporary-directory "anvil-test~a"))
  (define executable (build-path directory "program"))
  (dynamic-wind
   void
   (lambda ()
     (build-executable (compile-program source) executable)
     (define output (open-output-string))
     (define errors (open-output-string))
     (define ok?
       (parameterize ([current-output-port output] [current-error-port errors])
         (system* executable)))
     (unless ok?
       (error 'native-test "the program failed: ~a" (get-output-string errors)))
     (with-input-from-string (get-output-string output) read))
   (lambda () (delete-directory/files directory))))

(define (run-failing source)
  (define directory (make-temporary-directory "anvil-test~a"))
  (define executable (build-path directory "program"))
  (dynamic-wind
   void
   (lambda ()
     (build-executable (compile-program source) executable)
     (define errors (open-output-string))
     (define code
       (parameterize ([current-output-port (open-output-nowhere)] [current-error-port errors])
         (system*/exit-code executable)))
     (values code (get-output-string errors)))
   (lambda () (delete-directory/files directory))))

(module+ test
  (when (native-target?)
    (for ([file (directory-list (build-path here "programs") #:build? #t)]
          #:when (path-has-extension? file #".scm"))
      (define source (read-program-file file))
      (define expected (file->value (path-replace-extension file #".expected")))
      (for ([k '(0 2)])
        (test-case (format "~a runs natively at depth ~a" (file-name-from-path file) k)
          (parameterize ([current-shape-depth k])
            (check-equal? (run-native source) expected)))))

    (for ([program '((((car 5)) "car: expected a pair")
                     ((((lambda (x) x) 1 2)) "wrong number of arguments")
                     (((5 1)) "non-procedure")
                     (((define (f . xs) xs) (apply f 1 2)) "apply: expected a list")
                     (((+ 1 'a)) "+: expected an integer")
                     (((quotient 1 0)) "division by zero")
                     (((* 1152921504606846975 2)) "integer overflow"))])
      (test-case (format "~s fails at run time" (car program))
        (define-values (code message) (run-failing (car program)))
        (check-equal? code 1)
        (check-regexp-match (regexp-quote (cadr program)) message)))))
