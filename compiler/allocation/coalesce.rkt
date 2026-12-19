#lang racket/base

(require racket/list
         racket/set
         nanopass/base
         "../languages.rkt"
         "liveness.rkt"
         "registers.rkt")

(provide coalesce)

(define (copied-variables i)
  (define (variable o)
    (nanopass-case (Lmachine Operand) o
      [,x x]
      [else #f]))
  (nanopass-case (Lmachine Instruction) i
    [(move ,o0 ,o1)
     (define destination (variable o0))
     (define source (variable o1))
     (and destination source (not (eq? destination source)) (cons destination source))]
    [else #f]))

(define (variable? x)
  (not (allocatable-register? x)))

(define (interference block-points)
  (define neighbors (make-hasheq))
  (define (add-edge! a b)
    (unless (eq? a b)
      (hash-update! neighbors a (lambda (s) (set-add s b)) (seteq))
      (hash-update! neighbors b (lambda (s) (set-add s a)) (seteq))))
  (define live-on-entry
    (filter variable? (set->list (point-before (first (first block-points))))))
  (for* ([a live-on-entry] [b live-on-entry])
    (add-edge! a b))
  (for ([p (append* block-points)])
    (define copy (copied-variables (point-instruction p)))
    (define others
      (if copy (set-remove (point-after p) (cdr copy)) (point-after p)))
    (for* ([d (instruction-defs (point-instruction p))]
           #:when (variable? d)
           [x others]
           #:when (variable? x))
      (add-edge! d x)))
  neighbors)

(define (loop-depths blocks)
  (define index
    (for/hasheq ([bl blocks] [i (in-naturals)])
      (values (block-label bl) i)))
  (define depths (make-vector (length blocks) 0))
  (for ([bl blocks] [i (in-naturals)])
    (for ([l (instruction-successors (last (block-instructions bl)))])
      (define target (hash-ref index l))
      (when (<= target i)
        (for ([j (in-range target (add1 i))])
          (vector-set! depths j (add1 (vector-ref depths j)))))))
  depths)

(define register-count (length callee-saved-registers))

(define (coalesce blocks)
  (define neighbors (interference (liveness blocks)))
  (define depths (loop-depths blocks))
  (define copies
    (sort (for*/list ([(bl i) (in-indexed blocks)]
                      [instruction (block-instructions bl)]
                      #:when (copied-variables instruction))
            (cons (vector-ref depths i) (copied-variables instruction)))
          >
          #:key car))
  (define parent (make-hasheq))
  (define members (make-hasheq))
  (define (find x)
    (define up (hash-ref parent x x))
    (if (eq? up x)
        x
        (let ([root (find up)])
          (hash-set! parent x root)
          root)))
  (define (neighbors-of x)
    (hash-ref neighbors x (seteq)))
  (define (members-of x)
    (hash-ref members x (lambda () (seteq x))))
  (define (neighbor-classes x)
    (for/seteq ([y (neighbors-of x)]) (find y)))
  (define (interferes? a b)
    (not (set-empty? (set-intersect (neighbors-of a) (members-of b)))))
  (define (safe-to-merge? a b)
    (define a-neighbors (neighbor-classes a))
    (define b-neighbors (neighbor-classes b))
    (define both (set-intersect a-neighbors b-neighbors))
    (define significant
      (for/sum ([n (set-union a-neighbors b-neighbors)])
        (define degree
          (- (set-count (neighbor-classes n)) (if (set-member? both n) 1 0)))
        (if (>= degree register-count) 1 0)))
    (< significant register-count))
  (define (merge! a b)
    (hash-set! parent b a)
    (hash-set! members a (set-union (members-of a) (members-of b)))
    (hash-set! neighbors a (set-union (neighbors-of a) (neighbors-of b))))
  (for ([copy copies])
    (define a (find (cadr copy)))
    (define b (find (cddr copy)))
    (unless (or (eq? a b) (interferes? a b) (not (safe-to-merge? a b)))
      (merge! a b)))
  (for/hasheq ([x (in-hash-keys parent)])
    (values x (find x))))
