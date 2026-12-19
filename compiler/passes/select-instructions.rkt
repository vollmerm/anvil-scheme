#lang racket/base

(require racket/list
         nanopass/base
         "../languages.rkt"
         "../fresh.rkt")

(provide select-instructions
         entry-label
         fixnum-shift
         false-value
         true-value
         null-value
         void-value
         pair-tag
         closure-tag
         vector-tag
         symbol-tag
         string-tag)

(define fixnum-shift 3)
(define pair-tag 1)
(define box-tag 2)
(define closure-tag 3)
(define vector-tag 4)
(define symbol-tag 5)
(define string-tag 7)
(define null-value 20)
(define false-value 36)
(define true-value 52)
(define void-value 84)
(define character-low-byte 12)

(define pair-header 2)
(define car-offset (- 8 pair-tag))
(define cdr-offset (- 16 pair-tag))
(define (capture-offset i) (- (+ 16 (* 8 i)) closure-tag))
(define (element-offset i) (- (+ 8 (* 8 i)) vector-tag))

(define argument-registers '(x0 x1 x2 x3 x4 x5 x6 x7))
(define bundle-register 'x7)

(define (passed-registers count)
  (take argument-registers (min count (length argument-registers))))

(define closure-call-registers '(x14 x15))

(define (closure-call-registers-for arguments)
  (append (passed-registers (length arguments)) closure-call-registers))

(define (entry-label f)
  (string->symbol (format "~a/entry" f)))

(define (fixnum n)
  (* n (expt 2 fixnum-shift)))

(define runtime-functions
  (hasheq 'car 'anvil_car
          'cdr 'anvil_cdr
          'cons 'anvil_cons
          'box 'anvil_box
          'unbox 'anvil_unbox
          'set-box! 'anvil_set_box
          'make-vector 'anvil_make_vector
          'vector? 'anvil_vectorp
          'vector-length 'anvil_vector_length
          'vector-ref 'anvil_vector_ref
          'vector-set! 'anvil_vector_set
          '+ 'anvil_add
          '- 'anvil_subtract
          '* 'anvil_multiply
          '= 'anvil_numeric_equal
          '< 'anvil_less
          '> 'anvil_greater
          'quotient 'anvil_quotient
          'remainder 'anvil_remainder
          'char? 'anvil_charp
          'char->integer 'anvil_char_to_integer
          'integer->char 'anvil_integer_to_char
          'string? 'anvil_stringp
          'make-string 'anvil_make_string
          'string-length 'anvil_string_length
          'string-ref 'anvil_string_ref
          'string-set! 'anvil_string_set
          'string->symbol 'anvil_string_to_symbol
          'symbol->string 'anvil_symbol_to_string))

(define-pass select-instructions : Lblock (p) -> Lmachine ()
  (definitions
    (define symbols '())
    (define data '())

    (define (symbol-index name)
      (or (index-of symbols name)
          (begin (set! symbols (append symbols (list name)))
                 (sub1 (length symbols)))))

    (define (add-data! dt)
      (set! data (cons dt data)))

    (define (encode d)
      (cond
        [(exact-integer? d) (fixnum d)]
        [(eq? d #f) false-value]
        [(eq? d #t) true-value]
        [(null? d) null-value]
        [(char? d) (+ (* (char->integer d) 256) character-low-byte)]
        [(symbol? d) (+ (* (symbol-index d) (expt 2 fixnum-shift)) symbol-tag)]
        [(string? d)
         (define l (fresh 'string))
         (add-data! (with-output-language (Lmachine Data) `(characters ,l ,d)))
         (cons l string-tag)]
        [(pair? d)
         (define l (fresh 'pair))
         (define car-word (literal-word (car d)))
         (define cdr-word (literal-word (cdr d)))
         (add-data! (with-output-language (Lmachine Data)
                      `(words ,l ,pair-header ,car-word ,cdr-word)))
         (cons l pair-tag)]
        [else (error 'anvil "cannot compile the constant ~s" d)]))

    (define (literal-word d)
      (with-output-language (Lmachine Word)
        (define v (encode d))
        (if (pair? v) `(address ,(car v) ,(cdr v)) v)))

    (define (literal d)
      (with-output-language (Lmachine Operand)
        (define v (encode d))
        (if (pair? v) `(address ,(car v) ,(cdr v)) `(imm ,v))))

    (define (instructions . groups)
      (apply append groups))

    (define (argument-locations count)
      (with-output-language (Lmachine Operand)
        (if (<= count (length argument-registers))
            (for/list ([r (take argument-registers count)]) `(reg ,r))
            (append (for/list ([r (take argument-registers 7)]) `(reg ,r))
                    (for/list ([k (in-range (- count 7))]) (list 'bundle k))))))

    (define (receive params)
      (with-output-language (Lmachine Instruction)
        (for/list ([x params] [location (argument-locations (length params))])
          (if (pair? location)
              `(load ,x (reg ,bundle-register) ,(element-offset (cadr location)))
              `(move ,x ,location)))))

    (define (pass operands)
      (with-output-language (Lmachine Instruction)
        (define count (length operands))
        (if (<= count (length argument-registers))
            (for/list ([o operands] [r argument-registers]) `(move (reg ,r) ,o))
            (let ([bundle (fresh 'bundle)]
                  [bundled (drop operands 7)])
              (append
               (list `(move (reg x0) (imm ,(length bundled)))
                     `(call-runtime anvil_alloc_bundle (x0))
                     `(move ,bundle (reg x0)))
               (for/list ([o bundled] [k (in-naturals)])
                 `(store ,o ,bundle ,(element-offset k)))
               (for/list ([o (take operands 7)] [r argument-registers]) `(move (reg ,r) ,o))
               (list `(move (reg ,bundle-register) ,bundle)))))))

    (define (call-runtime dst function operands)
      (with-output-language (Lmachine Instruction)
        (append (pass operands)
                (list `(call-runtime ,function (,(passed-registers (length operands)) ...))
                      `(move ,dst (reg x0))))))

    (define (prepend-list leading last)
      (with-output-language (Lmachine Instruction)
        (for/foldr ([code '()] [tail last] #:result (values code tail))
                   ([o leading])
          (define cell (fresh 'arguments))
          (values (append code (call-runtime cell 'anvil_cons (list o tail))) cell))))

    (define (prepare-closure-call closure operands)
      (with-output-language (Lmachine Instruction)
        (append (pass operands)
                (list `(move (reg x15) ,closure)
                      `(move (reg x14) (imm ,(fixnum (length operands))))))))

    (define (prepare-apply closure leading last)
      (with-output-language (Lmachine Instruction)
        (define-values (code arguments) (prepend-list leading last))
        (append code (pass (list closure arguments)))))

    (define (closure-entry f captures parameters rest)
      (with-output-language (Lmachine Procedure)
        (define entry (fresh 'entry))
        (if rest
            `(procedure ,(entry-label f)
               ((block ,entry ((move (reg x16) (address ,f 0))
                               (move (reg x17) (imm ,(length parameters)))
                               (tail-runtime anvil_variadic_entry
                                             (,(append argument-registers
                                                       closure-call-registers
                                                       '(x16 x17))
                                              ...))))))
            (let ([arguments (map fresh parameters)]
                  [values (map fresh captures)]
                  [closure (fresh 'closure)])
              `(procedure ,(entry-label f)
                 ((block ,entry
                    (,(instructions
                       (list (in-context Instruction `(check-argument-count ,(length parameters))))
                       (receive arguments)
                       (list (in-context Instruction `(move ,closure (reg x15))))
                       (for/list ([v values] [i (in-naturals)])
                         (in-context Instruction `(load ,v ,closure ,(capture-offset i))))
                       (pass (append values arguments))
                       (list (in-context Instruction
                               `(tail-procedure ,f (,(passed-registers (+ (length captures) (length parameters))) ...)))))
                     ...)))))))))

  (Program : Program (p) -> Program ()
    [(program ,f (,proc* ...))
     (define procedures (append-map (lambda (proc) (Procedure proc f)) proc*))
     `(program ,f (,(map symbol->string symbols) ...) (,(reverse data) ...) (,procedures ...))])

  (Procedure : Procedure (proc main) -> * (procs)
    [(procedure ,f (,x0* ...) (,x1* ...) (,bl* ...))
     (cons (in-context Procedure `(procedure ,f (,(Blocks bl* (append x0* x1*)) ...)))
           (if (eq? f main) '() (list (closure-entry f x0* x1* #f))))]
    [(procedure ,f (,x0* ...) (,x1* ...) ,x (,bl* ...))
     (list (in-context Procedure `(procedure ,f (,(Blocks bl* (append x0* x1* (list x))) ...)))
           (closure-entry f x0* x1* x))])

  (Blocks : * (bl* params) -> * (blocks)
    (cons (Block (car bl*) (receive params))
          (for/list ([bl (cdr bl*)]) (Block bl '()))))

  (Block : Block (bl prologue) -> Block ()
    [(block ,l (,s* ...) ,t)
     `(block ,l (,(append prologue (append-map Statement s*) (Tail t)) ...))])

  (Atom : Atom (a) -> Operand ()
    [,x x]
    [(quote ,d) (literal d)])

  (Statement : Statement (s) -> * (instructions)
    [(set ,x ,r) (Rhs r x)])

  (Rhs : Rhs (r dst) -> * (instructions)
    [(primcall ,pr ,a* ...)
     (define operands (map Atom a*))
     (with-output-language (Lmachine Instruction)
       (case pr
         [(unsafe-car) (list `(load ,dst ,(car operands) ,car-offset))]
         [(unsafe-cdr) (list `(load ,dst ,(car operands) ,cdr-offset))]
         [(eq?) (list `(equal-set ,dst ,(car operands) ,(cadr operands)))]
         [(null?) (list `(equal-set ,dst ,(car operands) (imm ,null-value)))]
         [(not) (list `(equal-set ,dst ,(car operands) (imm ,false-value)))]
         [(pair?) (list `(tag-set ,dst ,(car operands) ,pair-tag))]
         [(symbol?) (list `(tag-set ,dst ,(car operands) ,symbol-tag))]
         [else (call-runtime dst (hash-ref runtime-functions pr) operands)]))]
    [(make-closure ,f ,a* ...)
     (with-output-language (Lmachine Instruction)
       (append
        (list `(move (reg x0) (address ,(entry-label f) 0))
              `(move (reg x1) (imm ,(length a*)))
              `(call-runtime anvil_alloc_closure (x0 x1))
              `(move ,dst (reg x0)))
        (for/list ([a a*] [i (in-naturals)])
          `(store ,(Atom a) ,dst ,(capture-offset i)))))]
    [(closure-call ,a ,a* ...)
     (with-output-language (Lmachine Instruction)
       (append (prepare-closure-call (Atom a) (map Atom a*))
               (list `(call-closure (,(closure-call-registers-for a*) ...))
                     `(move ,dst (reg x0)))))]
    [(closure-apply ,a0 ,a* ... ,a1)
     (with-output-language (Lmachine Instruction)
       (append (prepare-apply (Atom a0) (map Atom a*) (Atom a1))
               (list `(call-runtime anvil_apply (x0 x1)) `(move ,dst (reg x0)))))]
    [,a (list (in-context Instruction `(move ,dst ,(Atom a))))])

  (Tail : Tail (t) -> * (instructions)
    [(goto ,l) (list (in-context Instruction `(jump ,l)))]
    [(if ,a ,l0 ,l1)
     (list (in-context Instruction `(branch-equal ,(Atom a) (imm ,false-value) ,l1 ,l0)))]
    [(case-pair ,a ,l0 ,l1)
     (list (in-context Instruction `(branch-tag ,(Atom a) ,pair-tag ,l0 ,l1)))]
    [(case-null ,a ,l0 ,l1)
     (list (in-context Instruction `(branch-equal ,(Atom a) (imm ,null-value) ,l0 ,l1)))]
    [(return ,a)
     (with-output-language (Lmachine Instruction)
       (list `(move (reg x0) ,(Atom a)) `(return)))]
    [(tail-call ,a ,a* ...)
     (append (prepare-closure-call (Atom a) (map Atom a*))
             (list (in-context Instruction `(tail-closure (,(closure-call-registers-for a*) ...)))))]
    [(tail-apply ,a0 ,a* ... ,a1)
     (append (prepare-apply (Atom a0) (map Atom a*) (Atom a1))
             (list (in-context Instruction `(tail-runtime anvil_apply (x0 x1)))))]
    [(direct-tail-call ,f ,a* ...)
     (append (pass (map Atom a*))
             (list (in-context Instruction `(tail-procedure ,f (,(passed-registers (length a*)) ...)))))]))
