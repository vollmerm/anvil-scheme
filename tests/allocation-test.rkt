#lang racket/base

(require racket/list
         racket/path
         racket/runtime-path
         racket/set
         nanopass/base
         rackunit
         "../compiler/languages.rkt"
         "../compiler/pipeline.rkt"
         "../compiler/read.rkt"
         "../compiler/allocation/liveness.rkt"
         "../compiler/allocation/linear-scan.rkt"
         "../compiler/allocation/coalesce.rkt"
         "../compiler/allocation/registers.rkt"
         "../compiler/cons/lattice.rkt")

(provide misread-variables
         class-homes)

(define-runtime-path here ".")

(define (home-of x homes)
  (if (allocatable-register? x)
      (cons 'register x)
      (hash-ref homes x)))

(define (allocate blocks)
  (define points (liveness blocks))
  (define-values (homes slots)
    (linear-scan (live-intervals points) (copy-points points) (move-partners points)))
  homes)

(define (copy-source i)
  (nanopass-case (Lmachine Instruction) i
    [(move ,o0 ,o1)
     (define sources (instruction-uses i))
     (and (pair? sources) (pair? (instruction-defs i)) (car sources))]
    [else #f]))

(define (holding state home)
  (hash-ref state home (seteq)))

(define (forget state x)
  (for/hash ([(home xs) state]) (values home (set-remove xs x))))

(define (step state i homes)
  (define source (copy-source i))
  (define copied
    (if (and source (set-member? (holding state (home-of source homes)) source))
        (holding state (home-of source homes))
        (seteq)))
  (for/fold ([state state]) ([d (instruction-defs i)])
    (hash-set (forget state d)
              (home-of d homes)
              (set-add (if source copied (seteq)) d))))

(define (meet states)
  (for/fold ([result (car states)]) ([state (cdr states)])
    (for/hash ([(home xs) result] #:when (hash-has-key? state home))
      (values home (set-intersect xs (hash-ref state home))))))

(define (misread-variables blocks [homes (allocate blocks)])
  (define entry (block-label (first blocks)))
  (define entry-state
    (for/hash ([r allocatable-registers]) (values (cons 'register r) (seteq r))))
  (define predecessors (make-hasheq))
  (for* ([bl blocks]
         [l (instruction-successors (last (block-instructions bl)))])
    (hash-update! predecessors l (lambda (ls) (cons (block-label bl) ls)) '()))
  (define outs (make-hasheq))
  (define (state-in l)
    (define known
      (filter-map (lambda (p) (hash-ref outs p #f)) (hash-ref predecessors l '())))
    (define states (if (eq? l entry) (cons entry-state known) known))
    (and (pair? states) (meet states)))
  (define (run bl state)
    (for/fold ([state state]) ([i (block-instructions bl)])
      (step state i homes)))
  (let loop ()
    (define changed?
      (for/fold ([changed? #f]) ([bl blocks])
        (define in (state-in (block-label bl)))
        (define out (and in (run bl in)))
        (cond
          [(or (not out) (equal? out (hash-ref outs (block-label bl) #f))) changed?]
          [else (hash-set! outs (block-label bl) out) #t])))
    (when changed? (loop)))
  (for*/fold ([problems '()] #:result (reverse problems))
             ([bl blocks]
              #:when (state-in (block-label bl)))
    (for/fold ([state (state-in (block-label bl))] [problems problems] #:result problems)
              ([i (block-instructions bl)])
      (values (step state i homes)
              (append (reverse
                       (for/list ([x (instruction-uses i)]
                                  #:unless (set-member? (holding state (home-of x homes)) x))
                         (list x (unparse-Lmachine i))))
                      problems)))))

(define (procedure-blocks proc)
  (nanopass-case (Lmachine Procedure) proc
    [(procedure ,f (,bl* ...)) (cons f bl*)]
    [else (error 'allocation-test "the procedure already has homes")]))

(define (program-procedures program)
  (nanopass-case (Lmachine Program) program
    [(program ,f (,s* ...) (,dt* ...) (,proc* ...)) (map procedure-blocks proc*)]))

(define (class-homes blocks)
  (define renames (coalesce blocks))
  (for*/hasheq ([p (append* (liveness blocks))]
                [x (append (instruction-uses (point-instruction p))
                           (instruction-defs (point-instruction p))
                           (set->list (point-before p)))]
                #:unless (allocatable-register? x))
    (values x (cons 'class (hash-ref renames x x)))))

(define (blocks-of program)
  (cdr (car (program-procedures (parse-Lmachine program)))))

(module+ test
  (test-case "an allocation that clobbers a live value is rejected"
    (define blocks
      (blocks-of
       '(program main () ()
          ((procedure main
             ((block entry.1
                ((move a.2 (imm 8))
                 (move b.3 (imm 16))
                 (store a.2 b.3 7)
                 (return)))))))))
    (check-equal? (misread-variables blocks) '())
    (check-not-equal?
     (misread-variables blocks (hasheq 'a.2 '(register . x19) 'b.3 '(register . x19)))
     '()))

  (test-case "a copy shares its source's register when the source dies"
    (define blocks
      (blocks-of
       '(program main () ()
          ((procedure main
             ((block entry.1
                ((move a.2 (reg x0))
                 (move b.3 a.2)
                 (store b.3 b.3 7)
                 (return)))))))))
    (define homes (allocate blocks))
    (check-equal? (hash-ref homes 'a.2) (hash-ref homes 'b.3)))

  (test-case "only a value live across a call gets a callee-saved register"
    (define blocks
      (blocks-of
       '(program main () ()
          ((procedure main
             ((block entry.1
                ((move a.2 (imm 8))
                 (move b.3 (imm 16))
                 (move (reg x0) a.2)
                 (call-runtime anvil_box (x0))
                 (move c.4 (reg x0))
                 (move (reg x0) b.3)
                 (move (reg x1) c.4)
                 (call-runtime anvil_cons (x0 x1))
                 (return)))))))))
    (define homes (allocate blocks))
    (check-not-false (memq (cdr (hash-ref homes 'b.3)) callee-saved-registers))
    (check-not-false (memq (cdr (hash-ref homes 'a.2)) caller-saved-registers))
    (check-not-false (memq (cdr (hash-ref homes 'c.4)) caller-saved-registers)))

  (test-case "coalescing merges a loop variable with its update but not with a live value"
    (define blocks
      (blocks-of
       '(program main () ()
          ((procedure main
             ((block entry.1
                ((move i.2 (reg x0))
                 (jump loop.3)))
              (block loop.3
                ((move j.4 i.2)
                 (load k.5 i.2 7)
                 (move i.2 k.5)
                 (store j.4 i.2 7)
                 (branch-equal i.2 (imm 0) loop.3 done.6)))
              (block done.6 ((return)))))))))
    (define renames (coalesce blocks))
    (check-equal? (hash-ref renames 'k.5 'k.5) (hash-ref renames 'i.2 'i.2))
    (check-not-equal? (hash-ref renames 'j.4 'j.4) (hash-ref renames 'i.2 'i.2))
    (check-equal? (misread-variables blocks (class-homes blocks)) '())
    (check-not-equal?
     (misread-variables blocks (hash-set (class-homes blocks) 'j.4 '(class . i.2)))
     '()))

  (define (stage-procedures file k stage)
    (parameterize ([current-shape-depth k])
      (program-procedures
       (parse-Lmachine
        (compile-program (read-program-file file) #:stop-after stage)))))

  (for* ([file (directory-list (build-path here "programs") #:build? #t)]
         #:when (path-has-extension? file #".scm")
         [k '(0 2)])
    (test-case (format "~a coalesces only variables that never interfere at depth ~a" (file-name-from-path file) k)
      (for ([procedure (stage-procedures file k 'select-instructions)])
        (define blocks (cdr procedure))
        (check-equal? (misread-variables blocks (class-homes blocks)) '()
                      (format "~a" (car procedure)))))
    (test-case (format "~a allocates without conflicts at depth ~a" (file-name-from-path file) k)
      (for ([procedure (stage-procedures file k 'coalesce-copies)])
        (check-equal? (misread-variables (cdr procedure)) '() (format "~a" (car procedure)))))))
