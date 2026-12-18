#lang racket/base

(require racket/file
         racket/path
         racket/runtime-path
         rackunit
         nanopass/base
         "../compiler/languages.rkt"
         "../compiler/pipeline.rkt"
         "../compiler/read.rkt"
         "../compiler/cons/lattice.rkt"
         "../compiler/cons/analyze.rkt"
         "../compiler/lanf.rkt"
         "../compiler/cons/check.rkt")

(define-runtime-path here ".")

(define (bodies program)
  (nanopass-case (Lanf Program) (parse-Lanf program)
    [(program (,proc* ...) ,e)
     (cons (cons '() e)
           (for/list ([proc proc*])
             (cons (procedure-parameters proc) (procedure-body proc))))]))

(define (accepted? program [override (hasheq)])
  (for/and ([params+body (bodies program)])
    (define params (car params+body))
    (define body (cdr params+body))
    (define analysis (approx-of (analyze-procedure params body)))
    (check-procedure params body (lambda (x) (hash-ref override x (lambda () (analysis x)))))))

(define (case-input name)
  (file->value (build-path here "cons-optimize" (string-append name ".in"))))

(define (lanf-programs)
  (append
   (for/list ([f (directory-list (build-path here "cons-optimize") #:build? #t)]
              #:when (path-has-extension? f #".in"))
     (cons f (file->value f)))
   (for/list ([f (directory-list (build-path here "programs") #:build? #t)]
              #:when (path-has-extension? f #".scm"))
     (cons f (compile-program (read-program-file f) #:stop-after 'anf-convert)))))

(module+ test
  (for* ([program (lanf-programs)]
         [k '(0 1 2 3)])
    (test-case (format "the analysis of ~a is accepted at depth ~a" (file-name-from-path (car program)) k)
      (parameterize ([current-shape-depth k])
        (check-true (accepted? (cdr program))))))

  (test-case "a definition claimed to be a different constant is rejected"
    (check-false (accepted? (case-input "known-components") (hasheq 'tmp.8 (constant 4)))))

  (test-case "a join parameter naming a variable out of scope at the join is rejected"
    (check-false (accepted? (case-input "join-names")
                            (hasheq 'p.6 (pair-of 'top 'q.10 'top 'x.2)
                                    'a.7 'top
                                    'r.9 (pair-of 'top 'a.7 'top 'd.8)))))

  (test-case "a join parameter naming a variable in scope at the join is accepted"
    (check-true (accepted? (case-input "join-names")
                           (hasheq 'p.6 (pair-of 'top #f 'top 'x.2)
                                   'a.7 'top
                                   'r.9 (pair-of 'top 'a.7 'top 'd.8)))))

  (test-case "a parameter of a procedure claimed to be a pair is rejected"
    (check-false (accepted? (case-input "unknown-pair") (hasheq 'x.2 any-pair))))

  (test-case "a refinement that claims more than the test shows is rejected"
    (check-false (accepted? (case-input "unknown-call") (hasheq 'v.5 any-pair))))

  (test-case "a loop variable that misses the value of a back edge is rejected"
    (check-false (accepted? (case-input "built-in-loop") (hasheq 'acc.5 empty-list))))

  (test-case "an arm the analysis proves dead is not checked"
    (check-true (accepted? (case-input "constant-branch") (hasheq 'v.3 (constant 'anything))))))
