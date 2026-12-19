#lang racket/base

(require racket/file
         racket/list
         racket/path
         racket/runtime-path
         rackunit
         "../compiler/languages.rkt"
         "../compiler/pipeline.rkt"
         "../compiler/read.rkt"
         "../compiler/interpret.rkt"
         "../compiler/cons/lattice.rkt")

(define-runtime-path here ".")

(define lanf-stages
  (for/list ([p passes] #:when (eq? (pass-language p) 'Lanf))
    (pass-name p)))

(define (run source stage)
  (interpret (parse-Lanf (compile-program source #:stop-after stage))))

(module+ test
  (test-case "unsafe-car of a non-pair is reported"
    (check-exn exn:fail:unchecked?
               (lambda () (interpret (parse-Lanf '(program () (let x.1 (primcall unsafe-car '5) (return x.1))))))))

  (test-case "joins, loops and case forms run"
    (check-equal?
     (interpret
      (parse-Lanf
       '(program ()
          (loop k.1 (l.2 n.3)
            (case-null l.2
              (l.4 (return n.3))
              (l.5 (let r.6 (primcall cdr l.5) (let m.7 (primcall + n.3 '1) (jump k.1 r.6 m.7)))))
            (jump k.1 '(a b c) '0)))))
     3))

  (for ([file (directory-list (build-path here "programs") #:build? #t)]
        #:when (path-has-extension? file #".scm"))
    (define source (read-program-file file))
    (define expected (file->value (path-replace-extension file #".expected")))
    (for* ([k '(0 1 2 3)]
           [stage lanf-stages])
      (test-case (format "~a after ~a at depth ~a" (file-name-from-path file) stage k)
        (parameterize ([current-shape-depth k])
          (check-equal? (run source stage) expected))))))
