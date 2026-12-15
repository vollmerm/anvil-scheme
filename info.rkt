#lang info

(define collection "anvil")
(define pkg-desc "Anvil: a Scheme compiler built with nanopass")
(define version "0.1")
(define deps '("base" "nanopass" "rackunit-lib"))
(define build-deps '("scribble-lib" "racket-doc"))
(define scribblings '(("docs/anvil.scrbl" (multi-page))))
(define test-omit-paths '("docs" "tests/programs" "runtime"))
(define compile-omit-paths '("tests/programs" "runtime"))
