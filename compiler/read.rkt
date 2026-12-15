#lang racket/base

(provide read-program
         read-program-file)

(define (read-program in)
  (parameterize ([read-accept-reader #f]
                 [read-accept-lang #f])
    (for/list ([form (in-port read in)])
      form)))

(define (read-program-file path)
  (call-with-input-file path read-program))
