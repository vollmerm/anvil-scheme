#lang racket/base

(require racket/list
         racket/string
         nanopass/base
         "../languages.rkt"
         "select-instructions.rkt")

(provide emit-aarch64)

(define (mangle x)
  (apply string-append
         (for/list ([c (symbol->string x)])
           (cond
             [(or (char-alphabetic? c) (char-numeric? c))
              (if (< (char->integer c) 128) (string c) (format "_u~x_" (char->integer c)))]
             [(char=? c #\_) "__"]
             [else (format "_~a" (string-upcase (number->string (char->integer c) 16)))]))))

(define (global-label l)
  (string-append "_anvil_" (mangle l)))

(define (block-label l)
  (string-append "Lanvil_" (mangle l)))

(define (runtime-label c)
  (string-append "_" (symbol->string c)))

(define (frame-bytes slots)
  (* 16 (quotient (+ (* 8 slots) 15) 16)))

(define (immediate-lines register n)
  (define bits (bitwise-and n (sub1 (expt 2 64))))
  (if (< bits 65536)
      (list (format "mov ~a, #~a" register bits))
      (for/list ([shift '(0 16 32 48)]
                 #:when (or (= shift 0) (not (zero? (bitwise-and (arithmetic-shift bits (- shift)) #xffff)))))
        (define half (bitwise-and (arithmetic-shift bits (- shift)) #xffff))
        (if (= shift 0)
            (format "movz ~a, #~a" register half)
            (format "movk ~a, #~a, lsl #~a" register half shift)))))

(define (address-lines register l offset)
  (append (list (format "adrp ~a, ~a@PAGE" register (global-label l))
                (format "add ~a, ~a, ~a@PAGEOFF" register register (global-label l)))
          (if (zero? offset) '() (list (format "add ~a, ~a, #~a" register register offset)))))

(define current-saved-registers (make-parameter '()))

(define (slot-address i)
  (format "[sp, #~a]" (* 8 (+ (length (current-saved-registers)) i))))

(define (register-pairs registers)
  (cond
    [(null? registers) '()]
    [(null? (cdr registers)) (list (list (car registers)))]
    [else (cons (list (car registers) (cadr registers)) (register-pairs (cddr registers)))]))

(define (saved-register-lines instruction single)
  (for/list ([pair (register-pairs (current-saved-registers))] [k (in-naturals)])
    (if (null? (cdr pair))
        (format "~a ~a, [sp, #~a]" single (car pair) (* 16 k))
        (format "~a ~a, ~a, [sp, #~a]" instruction (car pair) (cadr pair) (* 16 k)))))

(define (read-operand o scratch)
  (nanopass-case (Lmachine Operand) o
    [(reg ,r) (values '() (symbol->string r))]
    [(stack ,n) (values (list (format "ldr ~a, ~a" scratch (slot-address n))) scratch)]
    [(imm ,n) (values (immediate-lines scratch n) scratch)]
    [(address ,l ,n) (values (address-lines scratch l n) scratch)]
    [,x (error 'anvil "variable ~a has no home" x)]))

(define (write-operand o register)
  (nanopass-case (Lmachine Operand) o
    [(reg ,r) (if (equal? (symbol->string r) register) '() (list (format "mov ~a, ~a" r register)))]
    [(stack ,n) (list (format "str ~a, ~a" register (slot-address n)))]
    [else (error 'anvil "cannot write to ~s" (unparse-Lmachine o))]))

(define (small-immediate o)
  (nanopass-case (Lmachine Operand) o
    [(imm ,n) (and (<= 0 n 4095) n)]
    [else #f]))

(define (memory base n)
  (if (<= -256 n 255)
      (values '() (format "[~a, #~a]" base n))
      (values (append (immediate-lines "x11" n) (list (format "add x11, x11, ~a" base))) "[x11]")))

(define (compare o0 o1)
  (define-values (code0 r0) (read-operand o0 "x9"))
  (define n (small-immediate o1))
  (if n
      (append code0 (list (format "cmp ~a, #~a" r0 n)))
      (let-values ([(code1 r1) (read-operand o1 "x10")])
        (append code0 code1 (list (format "cmp ~a, ~a" r0 r1))))))

(define (tag-test o n)
  (define-values (code r) (read-operand o "x9"))
  (append code (list (format "and x9, ~a, #7" r) (format "cmp x9, #~a" n))))

(define (target o)
  (nanopass-case (Lmachine Operand) o
    [(reg ,r) (symbol->string r)]
    [else "x9"]))

(define (boolean-into o)
  (define r (target o))
  (append (list (format "cset ~a, eq" r)
                (format "lsl ~a, ~a, #4" r r)
                (format "add ~a, ~a, #~a" r r false-value))
          (write-operand o r)))

(define (epilogue)
  (append (saved-register-lines "ldp" "ldr")
          (list "mov sp, x29" "ldp x29, x30, [sp], #16")))

(define closure-check
  (list "and x16, x15, #7"
        (format "cmp x16, #~a" closure-tag)
        "b.eq 1f"
        "b _anvil_not_a_procedure"
        "1:"
        (format "ldur x16, [x15, #~a]" (- 8 closure-tag))))

(define (instruction-lines i)
  (nanopass-case (Lmachine Instruction) i
    [(move ,o0 ,o1)
     (nanopass-case (Lmachine Operand) o0
       [(reg ,r)
        (define-values (code register) (read-operand o1 (symbol->string r)))
        (append code (write-operand o0 register))]
       [else
        (define-values (code register) (read-operand o1 "x9"))
        (append code (write-operand o0 register))])]
    [(load ,o0 ,o1 ,n)
     (define-values (code base) (read-operand o1 "x10"))
     (define-values (address-code address) (memory base n))
     (define r (target o0))
     (append code address-code (list (format "ldur ~a, ~a" r address)) (write-operand o0 r))]
    [(store ,o0 ,o1 ,n)
     (define-values (value-code value) (read-operand o0 "x9"))
     (define-values (base-code base) (read-operand o1 "x10"))
     (define-values (address-code address) (memory base n))
     (append value-code base-code address-code (list (format "stur ~a, ~a" value address)))]
    [(equal-set ,o0 ,o1 ,o2) (append (compare o1 o2) (boolean-into o0))]
    [(tag-set ,o0 ,o1 ,n) (append (tag-test o1 n) (boolean-into o0))]
    [(call-runtime ,c (,r* ...)) (list (format "bl ~a" (runtime-label c)))]
    [(call-closure (,r* ...)) (append closure-check (list "blr x16"))]
    [(check-argument-count ,n)
     (define count (* n (expt 2 fixnum-shift)))
     (append (if (<= count 4095)
                 (list (format "cmp x14, #~a" count))
                 (append (immediate-lines "x9" count) (list "cmp x14, x9")))
             (list "b.eq 1f" "b _anvil_wrong_arity" "1:"))]
    [(jump ,l) (list (format "b ~a" (block-label l)))]
    [(branch-equal ,o0 ,o1 ,l0 ,l1)
     (append (compare o0 o1)
             (list (format "b.eq ~a" (block-label l0)) (format "b ~a" (block-label l1))))]
    [(branch-tag ,o ,n ,l0 ,l1)
     (append (tag-test o n)
             (list (format "b.eq ~a" (block-label l0)) (format "b ~a" (block-label l1))))]
    [(return) (append (epilogue) (list "ret"))]
    [(tail-procedure ,f (,r* ...)) (append (epilogue) (list (format "b ~a" (global-label f))))]
    [(tail-closure (,r* ...)) (append closure-check (epilogue) (list "br x16"))]
    [(tail-runtime ,c (,r* ...)) (append (epilogue) (list (format "b ~a" (runtime-label c))))]))

(define (prologue slots)
  (define bytes (frame-bytes (+ slots (length (current-saved-registers)))))
  (append (list "stp x29, x30, [sp, #-16]!" "mov x29, sp")
          (cond
            [(zero? bytes) '()]
            [(<= bytes 4095) (list (format "sub sp, sp, #~a" bytes))]
            [else (append (immediate-lines "x9" bytes) (list "sub sp, sp, x9"))])
          (saved-register-lines "stp" "str")))

(define (procedure-text proc main)
  (nanopass-case (Lmachine Procedure) proc
    [(procedure ,f ,n (,r* ...) (,bl* ...))
     (when (> (* 8 (+ n (length r*))) 32760)
       (error 'anvil "~a needs too many stack slots" f))
     (parameterize ([current-saved-registers r*])
      (string-append*
      (append
       (list "\n.p2align 2\n")
       (if (eq? f main) (list ".globl " (global-label f) "\n") '())
       (list (global-label f) ":\n")
       (for/list ([line (prologue n)]) (string-append "    " line "\n"))
       (for/list ([bl bl*])
         (nanopass-case (Lmachine Block) bl
           [(block ,l (,i* ...))
            (string-append*
             (block-label l) ":\n"
             (for/list ([line (append-map instruction-lines i*)])
               (if (string-suffix? line ":")
                   (string-append line "\n")
                   (string-append "    " line "\n"))))])))))]
    [(procedure ,f (,bl* ...))
     (error 'anvil "~a has not had its variables assigned homes" f)]))

(define (word-text w)
  (nanopass-case (Lmachine Word) w
    [,n (format "    .quad ~a\n" n)]
    [(address ,l ,n) (format "    .quad ~a+~a\n" (global-label l) n)]))

(define (bytes-text bs)
  (if (null? bs)
      ""
      (format "    .byte ~a\n" (string-join (map number->string bs) ","))))

(define (data-text dt)
  (nanopass-case (Lmachine Data) dt
    [(words ,l ,w* ...)
     (string-append* "\n.p2align 3\n" (global-label l) ":\n" (map word-text w*))]
    [(characters ,l ,s)
     (define bs (bytes->list (string->bytes/latin-1 s (char->integer #\?))))
     (string-append "\n.p2align 3\n" (global-label l) ":\n"
                    (format "    .quad ~a\n" (+ (* (length bs) 256) string-tag))
                    (bytes-text bs)
                    ".p2align 3\n")]))

(define (symbol-table-text names)
  (string-append*
   "\n.section __TEXT,__cstring\n"
   (append
    (for/list ([name names] [i (in-naturals)])
      (string-append (format "Lanvil_symbol_name_~a:\n" i)
                     (bytes-text (append (bytes->list (string->bytes/utf-8 name)) (list 0)))))
    (list "\n.section __DATA,__const\n.p2align 3\n.globl _anvil_symbol_count\n_anvil_symbol_count:\n"
          (format "    .quad ~a\n" (length names))
          ".globl _anvil_symbol_names\n_anvil_symbol_names:\n")
    (for/list ([i (in-range (length names))])
      (format "    .quad Lanvil_symbol_name_~a\n" i))
    (if (null? names) (list "    .quad 0\n") '()))))

(define (emit-aarch64 p)
  (nanopass-case (Lmachine Program) p
    [(program ,f (,s* ...) (,dt* ...) (,proc* ...))
     (string-append*
      ".text\n"
      (append
       (for/list ([proc proc*]) (procedure-text proc f))
       (list "\n.section __DATA,__data\n")
       (map data-text dt*)
       (list (symbol-table-text s*))))]))
