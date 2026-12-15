#lang racket/base

(require "compiler/pipeline.rkt"
         "compiler/read.rkt")

(provide compile-program
         read-program
         read-program-file
         passes
         pass-names
         run-pass
         find-pass)

(module+ main
  (require "cli.rkt")
  (main (current-command-line-arguments)))
