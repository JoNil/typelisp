;; compiler_backend_peephole.tl - Legacy-text frame lowering, stack probes and Win64 unwind.
(import compiler_backend_operands as be_operand)
(import compiler_backend_state as be_state)
(import stdlib.comptime)
(import stdlib.iterator)
(import stdlib.text_buf)
(import stdlib.text_buf_borrowed)
(import stdlib.vector)
(import stdlib.arena)
(import stdlib.hashmap)
(import (hashmap.hashmap String i64) as backend_string_i64_map)

;; Block labels are interned ids, so their maps are integer-keyed.
(import stdlib.string)
(import compiler_str_cat as str_cat)

(define (asm-byte [data : (Ptr u8)] [i : i64]) : i64
  (be_state.compiler-backend-peephole-byte-at data i))

(define (asm-eq? [data : (Ptr u8)] [s : i64] [e : i64] [lit : (& str)]) : bool
  (be_operand.compiler-backend-peephole-range-eq? data s e lit))

(define (asm-byte-is? [data : (Ptr u8)] [pos : i64] [byte : i64]) : bool
  (= (asm-byte data pos) byte))

(define (asm-prefix? [data : (Ptr u8)] [s : i64] [e : i64] [lit : (& lit str)]) : bool
  (be_operand.compiler-backend-peephole-prefix-eq? data s e lit))

(defmacro (asm-any?
  [predicate : Expr]
  [data : Expr]
  [start : Expr]
  [end : Expr]
  [literals : Expr ...]) : bool
  (let
    [checks : comptime.ExprList (comptime.expr-list-empty)]
    [i : i64 (comptime.expr-list-length literals)]
    (while (> i 0)
      (-= i 1)
      (set!
        checks
        (comptime.expr-list-cons
          `(,predicate ,data ,start ,end ,(comptime.expr-list-nth literals i))
          checks)))
    `(or ,@checks)))

;; Start index of the signed decimal immediately preceding `pos`, or -1 when
;; there is none (a bare/indexed form the audit must reject).
(define (compiler-backend-text-int-start
  [data : (Ptr u8)]
  [line-start : i64]
  [pos : i64]) : i64
  (let
    [j : i64 pos]
    (while (and
      (> j line-start)
      (let
        [b : i64 (asm-byte data (- j 1))]
        (and (>= b 48) (<= b 57))))
      (-= j 1))
    (if (= j pos)
      -1
      (if (and (> j line-start) (asm-byte-is? data (- j 1) 45))
        (- j 1)
        j))))

;; Parse the (optionally '-'-signed) decimal in [start,end).
(define (compiler-backend-text-parse-int
  [data : (Ptr u8)]
  [start : i64]
  [end : i64]) : i64
  (let
    [neg : bool (asm-byte-is? data start 45)]
    [v : i64 0]
    (for [j
      (iterator.range
        (if neg
          (+ start 1)
          start)
        end)]
      (set! v (+ (* v 10) (- (asm-byte data j) 48))))
    (if neg
      (- 0 v)
      v)))

;; ---------------------------------------------------------------------------
;; Win64 unwind lowering: shared `.xdata` records and leaf omission.
;;
;; A `.seh_proc` function gets one UNWIND_INFO record from the assembler, and
;; most functions spell one of a few hundred prologues. On the group's final
;; text, every prologue made of pushes, register/XMM saves, a frame-pointer
;; setup, a stack allocation and the `__chkstk` probe is encoded here, byte for byte as the assembler encodes its
;; `.seh_*` directives, and interned per emission: the function keeps its
;; `.pdata` row (`.rva start, end, record`) and names the emission's single
;; copy of its record. A function whose record would hold no codes and whose
;; body neither calls nor moves %rsp is a Win64 leaf: the unwinder treats a
;; function without a `.pdata` row exactly so, and the row is dropped. Any
;; other prologue (unknown bytes or malformed directives) keeps its directives
;; for the assembler.
;; The UNWIND_INFO bytes of one encodable prologue: `info` is their `.byte`
;; operand text (the intern key), `record` the same bytes as `.byte` lines, one
;; per unwind code and named in its comment. `body` is the first byte after
;; `.seh_endprologue`, or -1 when the prologue is not encodable; `empty` marks
;; a record with no prologue bytes and no codes.
(defstruct CompilerBackendWin64Prologue
  (body i64)
  (info String)
  (record String)
  (empty bool))

;; The `.seh_endproc` line that closes a function body (-1 when the body holds
;; another `.seh_` directive or never closes), whether the body calls or moves
;; %rsp, and whether its last instruction is a `call` -- a call to a noreturn
;; callee, whose return address is the function's end.
(defstruct CompilerBackendWin64UnwindBody
  (close i64)
  (close-end i64)
  (stack? bool)
  (trailing-call? bool))

;; One span of the group text the lowering replaces.
(defstruct CompilerBackendWin64UnwindEdit
  (start i64)
  (end i64)
  (text String))

(import (vector.vector CompilerBackendWin64UnwindEdit core) as win64_unwind_edits)

(define (compiler-backend-win64-line-end
  [data : (Ptr u8)]
  [start : i64]
  [n : i64]) : i64
  (let
    [i : i64 start]
    (while (and (< i n) (not (asm-byte-is? data i 10)))
      (+= i 1))
    i))

;; Hardware number of the 64-bit GP register spelled in [s,e), or -1.
(define (compiler-backend-win64-unwind-reg
  [data : (Ptr u8)]
  [s : i64]
  [e : i64]) : i64
  (let
    [names : (Array String 16)
      (array
        "%rax"
        "%rcx"
        "%rdx"
        "%rbx"
        "%rsp"
        "%rbp"
        "%rsi"
        "%rdi"
        "%r8"
        "%r9"
        "%r10"
        "%r11"
        "%r12"
        "%r13"
        "%r14"
        "%r15")]
    [found : i64 -1]
    (for [r (iterator.range 0 16)]
      (when
        (and (< found 0) (asm-eq? data s e (& (array-ref names r))))
        (set! found r)))
    found))

;; Hardware number of the XMM register (%xmm0..%xmm15) spelled in [s,e), or -1.
(define (compiler-backend-win64-unwind-xmm
  [data : (Ptr u8)]
  [s : i64]
  [e : i64]) : i64
  (let
    [names : (Array String 16)
      (array
        "%xmm0"
        "%xmm1"
        "%xmm2"
        "%xmm3"
        "%xmm4"
        "%xmm5"
        "%xmm6"
        "%xmm7"
        "%xmm8"
        "%xmm9"
        "%xmm10"
        "%xmm11"
        "%xmm12"
        "%xmm13"
        "%xmm14"
        "%xmm15")]
    [found : i64 -1]
    (for [r (iterator.range 0 16)]
      (when
        (and (< found 0) (asm-eq? data s e (& (array-ref names r))))
        (set! found r)))
    found))

;; The unsigned decimal in [s,e) fitting in u32 (0..0xffffffff), or -1.
(define (compiler-backend-win64-unwind-u32
  [data : (Ptr u8)]
  [s : i64]
  [e : i64]) : i64
  (let
    [v : i64
      (if (< s e)
        0
        -1)]
    (for [j (iterator.range s e)]
      (let
        [b : i64 (asm-byte data j)]
        (if (and
          (>= v 0)
          (>= b 48)
          (<= b 57)
          (or (< v 429496729) (and (= v 429496729) (<= (- b 48) 5))))
          (set! v (+ (* v 10) (- b 48)))
          (set! v -1))))
    v))

;; Parse a base-displacement memory operand `DISP(%base)` in [s,e). Returns
;; (base-reg, sib+disp bytes), or (-1, -1) when [s,e) is not a valid operand.
(define (compiler-backend-win64-unwind-mem-size
  [data : (Ptr u8)]
  [s : i64]
  [e : i64]) : (Tuple i64 i64)
  (let
    [lparen : i64
      (be_operand.compiler-backend-peephole-scan-byte-range data s e 40)]
    (if (not (and (< lparen (- e 1)) (asm-byte-is? data (- e 1) 41)))
      (tuple -1 -1)
      (let
        [base : i64
          (compiler-backend-win64-unwind-reg data (+ lparen 1) (- e 1))]
        (if (< base 0)
          (tuple -1 -1)
          (let
            [neg? : bool (and (< s lparen) (asm-byte-is? data s 45))]
            [mag : i64
              (cond
                [(= s lparen) 0]
                [neg? (compiler-backend-win64-unwind-u32 data (+ s 1) lparen)]
                [else (compiler-backend-win64-unwind-u32 data s lparen)])]
            [valid? : bool
              (if neg?
                (and (>= mag 0) (<= mag 2147483648))
                (and (>= mag 0) (<= mag 2147483647)))]
            (if (not valid?)
              (tuple -1 -1)
              (let
                [disp : i64
                  (if neg?
                    (- 0 mag)
                    mag)]
                [sib-bytes : i64
                  (if (= (bit-and base 7) 4)
                    1
                    0)]
                [disp-bytes : i64
                  (cond
                    [(and (= disp 0) (not (= (bit-and base 7) 5))) 0]
                    [(and (>= disp -128) (<= disp 127)) 1]
                    [else 4])]
                (tuple base (+ sib-bytes disp-bytes))))))))))

;; The unsigned decimal in [s,e), or -1 when it is empty, not all digits, or
;; does not fit a 32-bit immediate.
(define (compiler-backend-win64-unwind-int
  [data : (Ptr u8)]
  [s : i64]
  [e : i64]) : i64
  (let
    [v : i64
      (if (< s e)
        0
        -1)]
    (for [j (iterator.range s e)]
      (let
        [b : i64 (asm-byte data j)]
        (if (and (>= v 0) (>= b 48) (<= b 57) (< v 214748364))
          (set! v (+ (* v 10) (- b 48)))
          (set! v -1))))
    v))

;; The immediate of `PREFIX$N, SUFFIX` spelled in [first,last), or -1.
(define (compiler-backend-win64-unwind-imm
  [data : (Ptr u8)]
  [first : i64]
  [last : i64]
  [prefix : String]
  [suffix : String]) : i64
  (let
    [p : i64 (string.string-length (& prefix))]
    [q : i64 (string.string-length (& suffix))]
    (if (and
      (<= (+ first p q) last)
      (asm-prefix? data first last prefix)
      (asm-eq? data (- last q) last (& suffix)))
      (compiler-backend-win64-unwind-int data (+ first p) (- last q))
      -1)))

;; Encoded size of the prologue instruction in [first,last), or -1 for any
;; instruction the lowering does not encode.
(define (compiler-backend-win64-unwind-instr-size
  [data : (Ptr u8)]
  [first : i64]
  [last : i64]) : i64
  (cond
    [(asm-prefix? data first last "pushq ")
      (let
        [reg : i64 (compiler-backend-win64-unwind-reg data (+ first 6) last)]
        (cond [(< reg 0) -1] [(>= reg 8) 2] [else 1]))]
    [(asm-prefix? data first last "movq ")
      (let
        [comma : i64
          (be_operand.compiler-backend-peephole-scan-byte-range
            data
            (+ first 5)
            last
            44)]
        (if (>= comma last)
          -1
          (let
            [src-end : i64
              (be_operand.compiler-backend-cold-line-last
                data
                (+ first 5)
                comma)]
            [src : i64
              (compiler-backend-win64-unwind-reg data (+ first 5) src-end)]
            [dst-start : i64
              (be_operand.compiler-backend-cold-line-first
                data
                (+ comma 1)
                last)]
            (cond
              [(< src 0) -1]
              [(>= (compiler-backend-win64-unwind-reg data dst-start last) 0) 3]
              [else
                (let
                  [mem : (Tuple i64 i64)
                    (compiler-backend-win64-unwind-mem-size data dst-start last)]
                  (if (< (tuple-ref mem 0) 0)
                    -1
                    (+ 3 (tuple-ref mem 1))))]))))]
    [(asm-prefix? data first last "movdqu ")
      (let
        [comma : i64
          (be_operand.compiler-backend-peephole-scan-byte-range
            data
            (+ first 7)
            last
            44)]
        (if (>= comma last)
          -1
          (let
            [src-end : i64
              (be_operand.compiler-backend-cold-line-last
                data
                (+ first 7)
                comma)]
            [src : i64
              (compiler-backend-win64-unwind-xmm data (+ first 7) src-end)]
            [dst-start : i64
              (be_operand.compiler-backend-cold-line-first
                data
                (+ comma 1)
                last)]
            (if (< src 0)
              -1
              (let
                [mem : (Tuple i64 i64)
                  (compiler-backend-win64-unwind-mem-size data dst-start last)]
                [base : i64 (tuple-ref mem 0)]
                (if (< base 0)
                  -1
                  (+
                    4
                    (if (or (>= src 8) (>= base 8))
                      1
                      0)
                    (tuple-ref mem 1))))))))]
    [(asm-eq? data first last "subq %rax, %rsp") 3]
    [(asm-any? asm-eq? data first last "callq __chkstk" "call __chkstk") 5]
    [(>=
        (compiler-backend-win64-unwind-imm data first last "movl $" ", %eax")
        0)
      5]
    [(asm-prefix? data first last "leaq ")
      (let
        [comma : i64
          (be_operand.compiler-backend-peephole-scan-byte-range
            data
            (+ first 5)
            last
            44)]
        (if (>= comma last)
          -1
          (let
            [src-end : i64
              (be_operand.compiler-backend-cold-line-last
                data
                (+ first 5)
                comma)]
            [dst-start : i64
              (be_operand.compiler-backend-cold-line-first
                data
                (+ comma 1)
                last)]
            [dst : i64 (compiler-backend-win64-unwind-reg data dst-start last)]
            (if (< dst 0)
              -1
              (let
                [mem : (Tuple i64 i64)
                  (compiler-backend-win64-unwind-mem-size
                    data
                    (+ first 5)
                    src-end)]
                (if (< (tuple-ref mem 0) 0)
                  -1
                  (+ 3 (tuple-ref mem 1))))))))]
    [else
      (let
        [amount : i64
          (compiler-backend-win64-unwind-imm data first last "subq $" ", %rsp")]
        (cond [(< amount 0) -1] [(< amount 128) 4] [else 7]))]))

(define (compiler-backend-win64-unwind-slot-text [slot : i64]) : String
  (str_cat.str-cat
    ", "
    (string.int->string (bit-and slot 255))
    ", "
    (string.int->string (shr slot 8))))

;; Record one unwind code of 1-3 slots and the comment that names it.
(define (compiler-backend-win64-unwind-code!
  [slots : (&mut slots (__tl_dyn-array i64))]
  [starts : (&mut starts (__tl_dyn-array i64))]
  [names : (&mut names (__tl_dyn-array String))]
  [first : i64]
  [second : i64]
  [third : i64]
  [name : String]) : unit
  (__tl_array-push! starts (array-length slots))
  (__tl_array-push! names name)
  (__tl_array-push! slots first)
  (when (>= second 0) (__tl_array-push! slots second))
  (when (>= third 0) (__tl_array-push! slots third)))

;; Parse the prologue of the `.seh_proc` line [proc-first,proc-end): the
;; function label must follow it, then only encodable instructions and
;; `.seh_pushreg`, `.seh_setframe`, `.seh_stackalloc`, `.seh_savereg`, or
;; `.seh_savexmm` up to `.seh_endprologue`. Codes are recorded as 16-bit slots
;; in prologue order, each at the offset just past the instruction it describes;
;; UNWIND_INFO lists them newest first.
(define (compiler-backend-win64-unwind-prologue
  [data : (Ptr u8)]
  [text : (& text str)]
  [proc-first : i64]
  [proc-end : i64]
  [n : i64]) : CompilerBackendWin64Prologue
  (let
    [fail : CompilerBackendWin64Prologue
      (CompilerBackendWin64Prologue -1 "" "" false)]
    [sym : i64 (+ proc-first 10)]
    [sym-end : i64
      (be_operand.compiler-backend-cold-line-last data sym proc-end)]
    [label : i64 (+ proc-end 1)]
    [label-end : i64 (compiler-backend-win64-line-end data label n)]
    (unless
      (and
        (< sym sym-end)
        (= (- label-end label) (+ (- sym-end sym) 1))
        (asm-byte-is? data (- label-end 1) 58)
        (let
          [same : bool true]
          (for [k (iterator.range 0 (- sym-end sym))]
            (unless
              (asm-byte-is? data (+ sym k) (asm-byte data (+ label k)))
              (set! same false)))
          same))
      (return fail))
    (let
      [slots : (__tl_dyn-array i64) (__tl_make-array i64 0)]
      [starts : (__tl_dyn-array i64) (__tl_make-array i64 0)]
      [names : (__tl_dyn-array String) (__tl_make-array String 0)]
      [offset : i64 0]
      [frame-byte : i64 0]
      [body : i64 -1]
      [ok : bool true]
      [i : i64 (+ label-end 1)]
      (while (and ok (< body 0) (< i n))
        (let
          [e : i64 (compiler-backend-win64-line-end data i n)]
          [first : i64 (be_operand.compiler-backend-cold-line-first data i e)]
          [last : i64 (be_operand.compiler-backend-cold-line-last data first e)]
          (cond
            [(or
                (= first last)
                (asm-byte-is? data first 35)
                (asm-any? asm-prefix? data first last ".loc " ".cv_loc "))
              unit]
            [(asm-prefix? data first last ".seh_endprologue")
              (set! body (+ e 1))]
            [(asm-prefix? data first last ".seh_pushreg ")
              (let
                [reg : i64
                  (compiler-backend-win64-unwind-reg data (+ first 13) last)]
                (if (< reg 0)
                  (set! ok false)
                  (compiler-backend-win64-unwind-code!
                    (&mut slots)
                    (&mut starts)
                    (&mut names)
                    (+ offset (shl reg 12))
                    -1
                    -1
                    (str_cat.str-cat
                      "UWOP_PUSH_NONVOL "
                      (string.substring text (+ first 13) (- last (+ first 13)))))))]
            [(asm-prefix? data first last ".seh_setframe ")
              (let
                [comma : i64
                  (be_operand.compiler-backend-peephole-scan-byte-range
                    data
                    (+ first 14)
                    last
                    44)]
                [reg-end : i64
                  (be_operand.compiler-backend-cold-line-last
                    data
                    (+ first 14)
                    comma)]
                [reg : i64
                  (compiler-backend-win64-unwind-reg data (+ first 14) reg-end)]
                [off-start : i64
                  (if (< comma last)
                    (be_operand.compiler-backend-cold-line-first
                      data
                      (+ comma 1)
                      last)
                    last)]
                [off : i64
                  (compiler-backend-win64-unwind-int data off-start last)]
                (if (and
                  (= frame-byte 0)
                  (< comma last)
                  (> reg 0)
                  (>= off 0)
                  (<= off 240)
                  (= (% off 16) 0))
                  (begin
                    (set! frame-byte (+ off reg))
                    (compiler-backend-win64-unwind-code!
                      (&mut slots)
                      (&mut starts)
                      (&mut names)
                      (+ offset (shl 3 8))
                      -1
                      -1
                      (str_cat.str-cat
                        "UWOP_SET_FPREG "
                        (string.substring
                          text
                          (+ first 14)
                          (- last (+ first 14))))))
                  (set! ok false)))]
            [(asm-any?
                asm-prefix?
                data
                first
                last
                ".seh_savereg "
                ".seh_savexmm ")
              (let
                [xmm? : bool (asm-prefix? data first last ".seh_savexmm ")]
                [scale : i64
                  (if xmm?
                    16
                    8)]
                [comma : i64
                  (be_operand.compiler-backend-peephole-scan-byte-range
                    data
                    (+ first 13)
                    last
                    44)]
                [reg-start : i64
                  (be_operand.compiler-backend-cold-line-first
                    data
                    (+ first 13)
                    comma)]
                [reg-end : i64
                  (be_operand.compiler-backend-cold-line-last
                    data
                    reg-start
                    comma)]
                [reg : i64
                  (if xmm?
                    (compiler-backend-win64-unwind-xmm data reg-start reg-end)
                    (compiler-backend-win64-unwind-reg data reg-start reg-end))]
                [off-start : i64
                  (if (< comma last)
                    (be_operand.compiler-backend-cold-line-first
                      data
                      (+ comma 1)
                      last)
                    last)]
                [off : i64
                  (compiler-backend-win64-unwind-u32 data off-start last)]
                (if (and
                  (< comma last)
                  (>= reg 0)
                  (>= off 0)
                  (= (% off scale) 0))
                  (let
                    [base-op : i64
                      (+
                        (shl reg 4)
                        (if xmm?
                          8
                          4))]
                    [operands : String
                      (string.substring text (+ first 13) (- last (+ first 13)))]
                    (if (<= (/ off scale) 65535)
                      (compiler-backend-win64-unwind-code!
                        (&mut slots)
                        (&mut starts)
                        (&mut names)
                        (+ offset (shl base-op 8))
                        (/ off scale)
                        -1
                        (str_cat.str-cat
                          (if xmm?
                            "UWOP_SAVE_XMM128 "
                            "UWOP_SAVE_NONVOL ")
                          operands))
                      (compiler-backend-win64-unwind-code!
                        (&mut slots)
                        (&mut starts)
                        (&mut names)
                        (+ offset (shl (+ base-op 1) 8))
                        (bit-and off 65535)
                        (shr off 16)
                        (str_cat.str-cat
                          (if xmm?
                            "UWOP_SAVE_XMM128_FAR "
                            "UWOP_SAVE_NONVOL_FAR ")
                          operands))))
                  (set! ok false)))]
            [(asm-prefix? data first last ".seh_stackalloc ")
              (let
                [size : i64
                  (compiler-backend-win64-unwind-u32 data (+ first 16) last)]
                [amount : String (string.int->string size)]
                (cond
                  [(or (<= size 0) (not (= (% size 8) 0))) (set! ok false)]
                  [(<= size 128)
                    (compiler-backend-win64-unwind-code!
                      (&mut slots)
                      (&mut starts)
                      (&mut names)
                      (+ offset (shl (+ 2 (shl (- (/ size 8) 1) 4)) 8))
                      -1
                      -1
                      (str_cat.str-cat "UWOP_ALLOC_SMALL " amount))]
                  [(<= size 524280)
                    (compiler-backend-win64-unwind-code!
                      (&mut slots)
                      (&mut starts)
                      (&mut names)
                      (+ offset (shl 1 8))
                      (/ size 8)
                      -1
                      (str_cat.str-cat "UWOP_ALLOC_LARGE " amount))]
                  [else
                    (compiler-backend-win64-unwind-code!
                      (&mut slots)
                      (&mut starts)
                      (&mut names)
                      (+ offset (shl 17 8))
                      (bit-and size 65535)
                      (shr size 16)
                      (str_cat.str-cat "UWOP_ALLOC_LARGE " amount))]))]
            [else
              (let
                [size : i64
                  (if (asm-prefix? data first last ".seh_")
                    -1
                    (compiler-backend-win64-unwind-instr-size data first last))]
                (if (< size 0)
                  (set! ok false)
                  (+= offset size)))])
          (set! i (+ e 1))))
      (let
        [count : i64 (array-length slots)]
        (if (or (not ok) (< body 0) (> offset 255) (> count 255))
          fail
          (let
            [header : String
              (str_cat.str-cat
                "1, "
                (string.int->string offset)
                ", "
                (string.int->string count)
                ", "
                (string.int->string frame-byte))]
            [info : String (string.copy (& header))]
            [record : String (str_cat.str-cat "    .byte " header "\n")]
            [code : i64 (- (array-length starts) 1)]
            (while (>= code 0)
              (let
                [lo : i64 (array-ref starts code)]
                [hi : i64
                  (if (= code (- (array-length starts) 1))
                    count
                    (array-ref starts (+ code 1)))]
                [line : String ""]
                (for [k (iterator.range lo hi)]
                  (set!
                    line
                    (str_cat.str-cat
                      line
                      (compiler-backend-win64-unwind-slot-text
                        (array-ref slots k)))))
                (set! info (str_cat.str-cat info line))
                ;; `line` starts with ", ": the record line drops that comma.
                (set!
                  record
                  (str_cat.str-cat
                    record
                    "    .byte "
                    (string.substring
                      (& line)
                      2
                      (- (string.string-length (& line)) 2))
                    "    # "
                    (string.copy (& (array-ref names code)))
                    "\n")))
              (-= code 1))
            ;; Even slot count; a record without codes still spans 8 bytes.
            (cond
              [(= count 0)
                (set! info (str_cat.str-cat info ", 0, 0, 0, 0"))
                (set! record (str_cat.str-cat record "    .byte 0, 0, 0, 0\n"))]
              [(= (% count 2) 1)
                (set! info (str_cat.str-cat info ", 0, 0"))
                (set! record (str_cat.str-cat record "    .byte 0, 0\n"))]
              [else unit])
            (CompilerBackendWin64Prologue
              body
              info
              record
              (and (= offset 0) (= count 0) (= frame-byte 0)))))))))

;; Scan the body from `start` to its `.seh_endproc` line; `leaf-check?` also
;; asks whether any line calls, pushes, pops or writes %rsp.
(define (compiler-backend-win64-unwind-body
  [data : (Ptr u8)]
  [start : i64]
  [n : i64]
  [leaf-check? : bool]) : CompilerBackendWin64UnwindBody
  (let
    [close : i64 -1]
    [close-end : i64 -1]
    [stack? : bool false]
    [trailing-call? : bool false]
    [done : bool false]
    [i : i64 start]
    (while (and (not done) (< i n))
      (let
        [e : i64 (compiler-backend-win64-line-end data i n)]
        [first : i64 (be_operand.compiler-backend-cold-line-first data i e)]
        (when
          (and
            (< first e)
            (not (asm-byte-is? data first 46))
            (not (asm-byte-is? data first 35))
            (not
              (asm-byte-is?
                data
                (- (be_operand.compiler-backend-cold-line-last data first e) 1)
                58)))
          (set! trailing-call? (asm-prefix? data first e "call")))
        (when
          (< first e)
          (if (asm-byte-is? data first 46)
            (when
              (asm-prefix? data first e ".seh_")
              (set! done true)
              (when
                (asm-prefix? data first e ".seh_endproc")
                (set! close i)
                (set!
                  close-end
                  (if (< e n)
                    (+ e 1)
                    n))))
            (when
              (and leaf-check? (not stack?))
              (let
                [last : i64
                  (be_operand.compiler-backend-cold-line-last data first e)]
                (when
                  (or
                    (asm-any?
                      asm-prefix?
                      data
                      first
                      last
                      "call"
                      "push"
                      "pop"
                      "leave"
                      "enter")
                    (and
                      (>= (- last first) 4)
                      (asm-eq? data (- last 4) last "%rsp")))
                  (set! stack? true))))))
        (set! i (+ e 1))))
    (CompilerBackendWin64UnwindBody close close-end stack? trailing-call?)))

;; The `.xdata` label of `info`, interning it in the emission's table on first
;; use when `publish?` is true; the returned flag says the record is new and
;; must be emitted. Conditional assembly blocks (`.ifdef`/`.ifndef`/`.if`) pass
;; `publish? = false` so they still reuse already-emitted unconditional records
;; without exposing a conditionally-defined label to later unconditional code.
;; A record first published by a COMDAT function (`comdat?`) is named by its
;; bytes and lives in a `discard` COMDAT of its own: the PE linker's section GC
;; keeps it exactly while a surviving `.pdata` row names it, and equal names
;; are equal records, so any copy may stand for another object's. Every other
;; record stays a local label in the plain `.xdata` section.
(define (compiler-backend-win64-unwind-intern!
  [stream : be_state.CompilerBackendStreamState]
  [info : String]
  [publish? : bool]
  [comdat? : bool]
  [home : arena.Arena]) : (Tuple String bool)
  (let
    [data : (MutPtr be_state.CompilerBackendStreamStateData)
      (be_state.compiler-backend-stream-state-ptr stream)]
    [ids : backend_string_i64_map.Map
      (unsafe
        (deref data).win64-xdata-ids)]
    [named? : bool (and publish? comdat?)]
    (match (backend_string_i64_map.get-borrowed (& ids) (& info))
      [(LookupFound id)
        (tuple (compiler-backend-win64-xdata-label (& info) id) false)]
      [(LookupMissing)
        (let
          [id : i64
            (unsafe
              (deref data).win64-xdata-count)]
          ;; A negative id marks a record named by its bytes.
          [key : i64
            (if named?
              (- -1 id)
              id)]
          (unsafe
            (when
              publish?
              (in-arena
                (arena.from-raw-handle (arena.raw-handle home))
                (backend_string_i64_map.insert-ref!
                  (&mut ids)
                  (string.copy (& info))
                  key))
              (set! (deref data).win64-xdata-ids ids))
            (set! (deref data).win64-xdata-count (+ id 1)))
          (tuple (compiler-backend-win64-xdata-label (& info) key) true))])))

;; The label of an interned record: `__tl_xdata_` and its bytes as two lowercase
;; hex digits each for a record named by them (negative KEY), otherwise its
;; local `.L_tl_xdata_` id. Fixed-width digits keep distinct records apart.
(define (compiler-backend-win64-xdata-label [info : (& str)] [key : i64]) : String
  (if (< key 0)
    (let
      [digits : String "0123456789abcdef"]
      [n : i64 (string.string-length info)]
      [label : String (string.copy "__tl_xdata_")]
      [value : i64 0]
      [i : i64 0]
      ;; INFO spells each byte in decimal, followed by ", " except the last.
      (while (<= i n)
        (let
          [c : char
            (if (< i n)
              (string.string-ref info i)
              ',')]
          (when
            (and (>= c '0') (<= c '9'))
            (set! value (+ (* value 10) (- (cast c : i64) 48))))
          (when
            (= c ',')
            (set!
              label
              (str_cat.str-cat
                label
                (string.substring (& digits) (/ value 16) 1)
                (string.substring (& digits) (% value 16) 1)))
            (set! value 0))
          (+= i 1)))
      label)
    (str_cat.str-cat ".L_tl_xdata_" (string.int->string key))))

;; The text that replaces a lowered function's `.seh_endproc` line: its end
;; label, the record on first use, and its `.pdata` row. A function in a
;; `one_only` or `discard` COMDAT (`comdat` non-empty) gets its row in a
;; `.pdata` section associative to that COMDAT, so the linker drops or folds
;; the row with the function, and the record it publishes first gets a COMDAT
;; of its own (see compiler-backend-win64-unwind-intern!).
(define (compiler-backend-win64-unwind-close-text
  [stream : be_state.CompilerBackendStreamState]
  [symbol : String]
  [comdat : (& str)]
  [publish-xdata? : bool]
  [pro : (& pro CompilerBackendWin64Prologue)]
  [home : arena.Arena]) : String
  (let
    [data : (MutPtr be_state.CompilerBackendStreamStateData)
      (be_state.compiler-backend-stream-state-ptr stream)]
    [end-id : i64
      (unsafe
        (deref data).win64-unwind-end-count)]
    [_count : unit
      (unsafe
        (set! (deref data).win64-unwind-end-count (+ end-id 1)))]
    [end : String
      (str_cat.str-cat ".L_tl_seh_end_" (string.int->string end-id))]
    [interned : (Tuple String bool)
      (compiler-backend-win64-unwind-intern!
        stream
        (string.copy (& pro.info))
        publish-xdata?
        (> (string.string-length comdat) 0)
        home)]
    [xdata : String (tuple-ref interned 0)]
    (str_cat.str-cat
      end
      ":\n"
      (cond
        [(not (tuple-ref interned 1)) ""]
        [(string.is-string-prefix-at (& xdata) "__tl_xdata_" 0)
          (str_cat.str-cat
            "    .pushsection .xdata,\"dr\",discard,"
            xdata
            "\n    .globl "
            xdata
            "\n    .p2align 2\n"
            xdata
            ":\n"
            (string.copy (& pro.record))
            "    .popsection\n")]
        [else
          (str_cat.str-cat
            "    .pushsection .xdata,\"dr\"\n    .p2align 2\n"
            xdata
            ":\n"
            (string.copy (& pro.record))
            "    .popsection\n")])
      "    .pushsection .pdata,\"dr\""
      (if (= (string.string-length comdat) 0)
        ""
        (str_cat.str-cat ",associative," comdat))
      "\n    .rva "
      symbol
      ", "
      end
      ", "
      xdata
      "\n    .popsection\n")))

;; Lower every encodable `.seh_proc` function of the rendered group `text`.
;; The edits are planned in the active (scratch) arena; the lowered group is
;; one allocation in `home`, written once.
(define (compiler-backend-win64-lower-unwind
  [stream : be_state.CompilerBackendStreamState]
  [text : String]
  [home : arena.Arena]) : String
  (let
    [data : (Ptr u8)
      (unsafe
        (string-data (& text)))]
    [n : i64 (string.string-length (& text))]
    [edits : win64_unwind_edits.Vec (win64_unwind_edits.new)]
    [delta : i64 0]
    ;; The `one_only` or `discard` COMDAT symbol of the active `.text` section,
    ;; or "".
    [comdat : String ""]
    ;; Nesting depth inside `.ifdef`/`.ifndef`/`.if` conditional assembly.
    [ifdef-depth : i64 0]
    [i : i64 0]
    (while (< i n)
      (let
        [e : i64 (compiler-backend-win64-line-end data i n)]
        [first : i64 (be_operand.compiler-backend-cold-line-first data i e)]
        [next : i64 (+ e 1)]
        (when
          (and (< first e) (asm-byte-is? data first 46))
          (cond
            [(asm-any? asm-prefix? data first e ".ifdef " ".ifndef " ".if ")
              (+= ifdef-depth 1)]
            [(asm-prefix? data first e ".endif")
              (when (> ifdef-depth 0) (-= ifdef-depth 1))]
            [(asm-any?
                asm-prefix?
                data
                first
                e
                ".section"
                ".text"
                ".data"
                ".bss")
              (set!
                comdat
                (cond
                  [(asm-prefix? data first e ".section .text,\"xr\",one_only,")
                    (string.substring
                      (& text)
                      (+ first 29)
                      (-
                        (be_operand.compiler-backend-cold-line-last
                          data
                          (+ first 29)
                          e)
                        (+ first 29)))]
                  [(asm-prefix? data first e ".section .text,\"xr\",discard,")
                    (string.substring
                      (& text)
                      (+ first 28)
                      (-
                        (be_operand.compiler-backend-cold-line-last
                          data
                          (+ first 28)
                          e)
                        (+ first 28)))]
                  [else ""]))]
            [else unit]))
        (when
          (and
            (< first e)
            (asm-byte-is? data first 46)
            (asm-prefix? data first e ".seh_proc "))
          (let
            [pro : CompilerBackendWin64Prologue
              (compiler-backend-win64-unwind-prologue data (& text) first e n)]
            (when
              (>= pro.body 0)
              (let
                [body : CompilerBackendWin64UnwindBody
                  (compiler-backend-win64-unwind-body data pro.body n pro.empty)]
                (when
                  (>= body.close 0)
                  (let
                    [symbol : String
                      (string.substring
                        (& text)
                        (+ first 10)
                        (-
                          (be_operand.compiler-backend-cold-line-last
                            data
                            (+ first 10)
                            e)
                          (+ first 10)))]
                    ;; A body that ends in a call to a noreturn callee gets a
                    ;; `ud2` after it, so the call's return address -- what
                    ;; RtlLookupFunctionEntry is given for this frame while the
                    ;; callee unwinds or captures a backtrace -- stays inside
                    ;; the function's `.pdata` range instead of at its end.
                    [close-text : String
                      (str_cat.str-cat
                        (if body.trailing-call?
                          "    ud2\n"
                          "")
                        (if (and pro.empty (not body.stack?))
                          ""
                          (compiler-backend-win64-unwind-close-text
                            stream
                            symbol
                            (& comdat)
                            (= ifdef-depth 0)
                            (& pro)
                            home)))]
                    [j : i64 i]
                    ;; Drop every `.seh_` line of the prologue.
                    (while (< j pro.body)
                      (let
                        [je : i64 (compiler-backend-win64-line-end data j n)]
                        [jf : i64
                          (be_operand.compiler-backend-cold-line-first
                            data
                            j
                            je)]
                        [jn : i64
                          (if (< je n)
                            (+ je 1)
                            n)]
                        (when
                          (asm-prefix? data jf je ".seh_")
                          (win64_unwind_edits.push-ref!
                            (&mut edits)
                            (CompilerBackendWin64UnwindEdit j jn ""))
                          (-= delta (- jn j)))
                        (set! j jn)))
                    (+=
                      delta
                      (-
                        (string.string-length (& close-text))
                        (- body.close-end body.close)))
                    (win64_unwind_edits.push-ref!
                      (&mut edits)
                      (CompilerBackendWin64UnwindEdit
                        body.close
                        body.close-end
                        close-text))
                    (set! next body.close-end)))))))
        (set! i next)))
    (unsafe
      (in-arena
        (arena.from-raw-handle (arena.raw-handle home))
        (let
          [total : i64 (+ n delta)]
          [out : (__tl_dyn-array u8)
            (__tl_make-array
              u8
              (if (< total 1)
                1
                total))]
          [dst : (MutPtr u8) (__tl_array-data out)]
          [from : i64 0]
          [pos : i64 0]
          [slots : (& edits (__tl_dyn-array CompilerBackendWin64UnwindEdit))
            (win64_unwind_edits.slots (& edits))]
          (for [k (iterator.range 0 edits.len)]
            (let
              [edit : (& edits CompilerBackendWin64UnwindEdit)
                (& (array-ref slots k))]
              [len : i64 (string.string-length (& edit.text))]
              (text_buf_borrowed.copy-byte-range-into
                data
                from
                (- edit.start from)
                dst
                pos)
              (+= pos (- edit.start from))
              (text_buf_borrowed.copy-byte-range-into
                (string-data (& edit.text))
                0
                len
                dst
                pos)
              (+= pos len)
              (set! from edit.end)))
          (text_buf_borrowed.copy-byte-range-into data from (- n from) dst pos)
          (string-from-bytes (ptr-cast dst : (Ptr u8)) total))))))

;; A `subq $N, %rsp` allocating more than a page, or 0 for any other line.
(define (compiler-backend-stack-probe-amount
  [data : (Ptr u8)]
  [line : i64]
  [end : i64]) : i64
  (let
    [ms : i64 line]
    (while (and
      (< ms end)
      (or (asm-byte-is? data ms 32) (asm-byte-is? data ms 9)))
      (+= ms 1))
    (let
      [start : i64 (+ ms 6)]
      [stop : i64 (- end 6)]
      (if (and
        ;; Reject the common small immediates before inspecting their text.
        (>= (- stop start) 4)
        (or (> (- stop start) 4) (>= (asm-byte data start) 52))
        (> (- end ms) 12)
        (asm-eq? data ms (+ ms 4) "subq")
        (asm-byte-is? data (+ ms 4) 32)
        (asm-byte-is? data (- start 1) 36)
        (asm-eq? data stop end ", %rsp")
        (= (compiler-backend-text-int-start data start stop) start))
        (let
          [amount : i64 (compiler-backend-text-parse-int data start stop)]
          (if (> amount 4096)
            amount
            0))
        0))))

;; Stack probes of assembly text. A page-crossing stack allocation that
;; directly follows a `# tl-stack-entry` marker is a function's entry
;; allocation: the marker is dropped on every target, and Linux probes the
;; allocation only beyond 32 KiB, the guard gap its callers leave. Every other
;; page-crossing allocation is probed on Linux. Returns `text` itself when no
;; line changes.
(define (compiler-backend-expand-stack-probes [text : String] [linux? : bool]) : String
  (let
    [data : (Ptr u8)
      (unsafe
        (string-data (& text)))]
    [n : i64 (string.string-length (& text))]
    [out : text_buf.TextBuf (text_buf.empty)]
    [copied : i64 0]
    [prev : i64 -1]
    [prev-end : i64 -1]
    [i : i64 0]
    (while (< i n)
      (let
        [nl : i64
          (be_operand.compiler-backend-peephole-scan-byte-range data i n 10)]
        [amount : i64 (compiler-backend-stack-probe-amount data i nl)]
        (when
          (> amount 0)
          (let
            [entry? : bool
              (and
                (>= prev 0)
                (= (- prev-end prev) 16)
                (asm-eq? data prev prev-end "# tl-stack-entry"))]
            [expand? : bool (and linux? (or (not entry?) (> amount 32768)))]
            (when
              (or entry? expand?)
              (set!
                out
                (text_buf.append
                  out
                  (string.substring
                    (& text)
                    copied
                    (-
                      (if entry?
                        prev
                        i)
                      copied))))
              (if expand?
                (begin
                  (set!
                    out
                    (text_buf.append
                      out
                      (be_operand.compiler-backend-emit-stack-probe amount)))
                  (set!
                    copied
                    (if (< nl n)
                      (+ nl 1)
                      n)))
                (set! copied i)))))
        (set! prev i)
        (set! prev-end nl)
        (set! i (+ nl 1))))
    (if (= copied 0)
      text
      (text_buf.render
        (text_buf.append out (string.substring (& text) copied (- n copied)))))))