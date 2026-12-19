#lang racket/base

(require racket/file
         racket/path
         racket/runtime-path
         racket/string
         rackunit
         "../compiler/pipeline.rkt"
         "../compiler/read.rkt")

(define-runtime-path here ".")

(define (case-files pass-name)
  (define dir (build-path here (symbol->string pass-name)))
  (if (directory-exists? dir)
      (sort (for/list ([f (directory-list dir #:build? #t)]
                       #:when (path-has-extension? f #".in"))
              f)
            path<?)
      '()))

(define (sibling file extension)
  (path-replace-extension file extension))

(define (read-input pass-name file)
  (define forms (call-with-input-file file read-program))
  (if (eq? pass-name 'parse) forms (car forms)))

(define (check-case p file)
  (define name (format "~a/~a" (pass-name p) (file-name-from-path file)))
  (define input (read-input (pass-name p) file))
  (define expected-output (sibling file #".out"))
  (define expected-assembly (sibling file #".s"))
  (define expected-error (sibling file #".err"))
  (test-case name
    (cond
      [(file-exists? expected-output)
       (check-equal? (run-pass p input) (file->value expected-output))]
      [(file-exists? expected-assembly)
       (check-equal? (run-pass p input) (file->string expected-assembly))]
      [(file-exists? expected-error)
       (define message (string-trim (file->string expected-error)))
       (check-exn (lambda (e) (and (exn:fail? e) (string-contains? (exn-message e) message)))
                  (lambda () (run-pass p input)))]
      [else (fail (format "~a has no .out, .s or .err file" name))])))

(define (check-program file)
  (test-case (format "programs/~a" (file-name-from-path file))
    (check-not-exn (lambda () (compile-program (read-program-file file))))))

(module+ test
  (for* ([p passes]
         [file (case-files (pass-name p))])
    (check-case p file))
  (for ([file (directory-list (build-path here "programs") #:build? #t)]
        #:when (path-has-extension? file #".scm"))
    (check-program file)))
