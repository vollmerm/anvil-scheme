#lang racket/base

(provide caller-saved-registers
         callee-saved-registers
         allocatable-registers
         allocatable-register?)

(define caller-saved-registers
  '(x8 x13 x7 x6 x5 x4 x3 x2 x1 x0))

(define callee-saved-registers
  '(x19 x20 x21 x22 x23 x24 x25 x26 x27 x28))

(define allocatable-registers
  (append caller-saved-registers callee-saved-registers))

(define (allocatable-register? x)
  (and (memq x allocatable-registers) #t))
