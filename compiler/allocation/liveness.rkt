#lang racket/base

(require racket/list
         racket/set
         nanopass/base
         "../languages.rkt"
         "registers.rkt")

(provide block-label
         block-instructions
         self-move?
         instruction-uses
         instruction-defs
         instruction-successors
         (struct-out point)
         liveness
         (struct-out interval)
         interval-start
         interval-end
         live-intervals
         copy-points
         move-partners)

(define (operand-location o)
  (nanopass-case (Lmachine Operand) o
    [,x x]
    [(reg ,r) (and (memq r caller-saved-registers) r)]
    [else #f]))

(define (locations . os)
  (filter-map operand-location os))

(define (tracked registers)
  (filter (lambda (r) (memq r caller-saved-registers)) registers))

(define (instruction-uses i)
  (nanopass-case (Lmachine Instruction) i
    [(move ,o0 ,o1) (locations o1)]
    [(load ,o0 ,o1 ,n) (locations o1)]
    [(store ,o0 ,o1 ,n) (locations o0 o1)]
    [(equal-set ,o0 ,o1 ,o2) (locations o1 o2)]
    [(tag-set ,o0 ,o1 ,n) (locations o1)]
    [(branch-equal ,o0 ,o1 ,l0 ,l1) (locations o0 o1)]
    [(branch-tag ,o ,n ,l0 ,l1) (locations o)]
    [(call-runtime ,c (,r* ...)) (tracked r*)]
    [(call-closure (,r* ...)) (tracked r*)]
    [(return) '(x0)]
    [(tail-procedure ,f (,r* ...)) (tracked r*)]
    [(tail-closure (,r* ...)) (tracked r*)]
    [(tail-runtime ,c (,r* ...)) (tracked r*)]
    [else '()]))

(define (instruction-defs i)
  (nanopass-case (Lmachine Instruction) i
    [(move ,o0 ,o1) (locations o0)]
    [(load ,o0 ,o1 ,n) (locations o0)]
    [(equal-set ,o0 ,o1 ,o2) (locations o0)]
    [(tag-set ,o0 ,o1 ,n) (locations o0)]
    [(call-runtime ,c (,r* ...)) caller-saved-registers]
    [(call-closure (,r* ...)) caller-saved-registers]
    [else '()]))

(define (instruction-successors i)
  (nanopass-case (Lmachine Instruction) i
    [(jump ,l) (list l)]
    [(branch-equal ,o0 ,o1 ,l0 ,l1) (list l0 l1)]
    [(branch-tag ,o ,n ,l0 ,l1) (list l0 l1)]
    [else '()]))

(define (block-label bl)
  (nanopass-case (Lmachine Block) bl
    [(block ,l (,i* ...)) l]))

(define (block-instructions bl)
  (nanopass-case (Lmachine Block) bl
    [(block ,l (,i* ...)) i*]))

(define (self-move? i)
  (nanopass-case (Lmachine Instruction) i
    [(move ,o0 ,o1) (equal? (unparse-Lmachine o0) (unparse-Lmachine o1))]
    [else #f]))

(struct point (instruction before after))

(define (live-before i after)
  (set-union (list->seteq (instruction-uses i))
             (set-subtract after (list->seteq (instruction-defs i)))))

(define (liveness blocks)
  (define labels (map block-label blocks))
  (define code
    (for/hasheq ([bl blocks])
      (values (block-label bl) (block-instructions bl))))
  (define live-in (make-hasheq))
  (define (live-out l)
    (for/fold ([live (seteq)])
              ([successor (instruction-successors (last (hash-ref code l)))])
      (set-union live (hash-ref live-in successor (seteq)))))
  (define (block-live-in l)
    (for/foldr ([live (live-out l)]) ([i (hash-ref code l)])
      (live-before i live)))
  (let loop ()
    (define changed?
      (for/fold ([changed? #f]) ([l (reverse labels)])
        (define live (block-live-in l))
        (cond
          [(equal? live (hash-ref live-in l (seteq))) changed?]
          [else (hash-set! live-in l live) #t])))
    (when changed? (loop)))
  (for/list ([l labels])
    (for/foldr ([points '()] [after (live-out l)] #:result points)
               ([i (hash-ref code l)])
      (define before (live-before i after))
      (values (cons (point i before after) points) before))))

(struct interval (variable ranges))

(define (interval-start iv)
  (car (first (interval-ranges iv))))

(define (interval-end iv)
  (cdr (last (interval-ranges iv))))

(define (mention-order points)
  (define order (make-hasheq))
  (for* ([p points]
         [x (append (instruction-uses (point-instruction p))
                    (instruction-defs (point-instruction p)))])
    (unless (hash-has-key? order x)
      (hash-set! order x (hash-count order))))
  (for ([p points])
    (for ([x (sort (set->list (point-before p)) symbol<?)])
      (unless (hash-has-key? order x)
        (hash-set! order x (hash-count order)))))
  order)

(define (live-intervals block-points)
  (define points (append* block-points))
  (define order (mention-order points))
  (define (in-order xs)
    (sort (set->list xs) < #:key (lambda (x) (hash-ref order x))))
  (define ranges (make-hasheq))
  (define (occupy! x n)
    (define rs (hash-ref ranges x '()))
    (if (and (pair? rs) (>= (cdar rs) (sub1 n)))
        (hash-set! ranges x (cons (cons (caar rs) n) (cdr rs)))
        (hash-set! ranges x (cons (cons n n) rs))))
  (for ([p points] [n (in-naturals)])
    (define defined (list->seteq (instruction-defs (point-instruction p))))
    (for ([x (in-order (set-union (point-before p) (point-after p) defined))])
      (occupy! x n)))
  (sort (for/list ([x (in-order (list->seteq (hash-keys ranges)))])
          (interval x (reverse (hash-ref ranges x))))
        <
        #:key interval-start))

(define (move-locations i)
  (nanopass-case (Lmachine Instruction) i
    [(move ,o0 ,o1)
     (define destination (operand-location o0))
     (define source (operand-location o1))
     (and destination source (cons destination source))]
    [else #f]))

(define (copy-points block-points)
  (for/fold ([copies (hash)])
            ([p (append* block-points)] [n (in-naturals)])
    (define move (move-locations (point-instruction p)))
    (if (and move (not (set-member? (point-after p) (cdr move))))
        (hash-update copies move (lambda (ns) (set-add ns n)) (seteqv))
        copies)))

(define (move-partners block-points)
  (define partners (make-hasheq))
  (define (note! x y)
    (define ys (hash-ref partners x '()))
    (unless (memq y ys)
      (hash-set! partners x (append ys (list y)))))
  (for ([p (append* block-points)])
    (define move (move-locations (point-instruction p)))
    (when move
      (note! (car move) (cdr move))
      (note! (cdr move) (car move))))
  partners)
