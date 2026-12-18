#lang racket/base

(require racket/list
         "languages.rkt"
         "fresh.rkt"
         "passes/parse.rkt"
         "passes/desugar.rkt"
         "passes/uniquify.rkt"
         "passes/purify-letrec.rkt"
         "passes/mark-tail-calls.rkt"
         "passes/desugar-letrec.rkt"
         "passes/closure-convert.rkt"
         "passes/anf-convert.rkt"
         "passes/cons-optimize.rkt"
         "passes/contract-joins.rkt"
         "passes/propagate-copies.rkt"
         "passes/remove-dead-definitions.rkt")

(provide (struct-out pass)
         passes
         pass-names
         find-pass
         run-pass
         compile-program)

(struct pass (name run read-input write-output))

(define passes
  (list (pass 'parse parse values unparse-Lsrc)
        (pass 'desugar desugar parse-Lsrc unparse-Lcore)
        (pass 'uniquify uniquify parse-Lcore unparse-Lcore)
        (pass 'purify-letrec purify-letrec parse-Lcore unparse-Lpure)
        (pass 'mark-tail-calls mark-tail-calls parse-Lpure unparse-Ltail)
        (pass 'desugar-letrec desugar-letrec parse-Ltail unparse-Lnoletrec)
        (pass 'closure-convert closure-convert parse-Lnoletrec unparse-Lclosure)
        (pass 'anf-convert anf-convert parse-Lclosure unparse-Lanf)
        (pass 'cons-optimize cons-optimize parse-Lanf unparse-Lanf)
        (pass 'contract-joins contract-joins parse-Lanf unparse-Lanf)
        (pass 'propagate-copies propagate-copies parse-Lanf unparse-Lanf)
        (pass 'remove-dead-definitions remove-dead-definitions parse-Lanf unparse-Lanf)))

(define (pass-names)
  (map pass-name passes))

(define (find-pass name)
  (or (findf (lambda (p) (eq? (pass-name p) name)) passes)
      (error 'anvil "unknown pass: ~a" name)))

(define (run-pass p input)
  (parameterize ([current-name-counter (box (largest-generated-suffix input))])
    ((pass-write-output p) ((pass-run p) ((pass-read-input p) input)))))

(define (compile-program forms
                         #:stop-after [stop-after (last (pass-names))]
                         #:observe [observe void])
  (parameterize ([current-name-counter (box 0)])
    (let loop ([remaining passes] [program forms])
      (define p (car remaining))
      (define result ((pass-run p) program))
      (observe (pass-name p) ((pass-write-output p) result))
      (if (or (eq? (pass-name p) stop-after) (null? (cdr remaining)))
          ((pass-write-output p) result)
          (loop (cdr remaining) result)))))
