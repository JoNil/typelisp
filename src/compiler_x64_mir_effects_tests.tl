;; The register table of typed MIR instructions: total over opcodes, sub-ops and
;; vector rows, against the registers the printed instruction names, and right
;; on implicit operands and vector forms with general registers.
(import compiler_abi as abi)
(import compiler_x64_encode_vector_forms as forms)
(import compiler_x64_mir_effects as fx)
(import compiler_x64_mir_object as mo)
(import compiler_x64_mir_print as mir_print)
(import stdlib.iterator)
(import stdlib.str_cat_runtime as str_cat)
(import stdlib.string)
(import stdlib.test)

(define no-reg : i64
  mo.mir-no-reg)
(define rows : i64
  (cast (length forms.vector-forms) : i64))

(define (mk
  [op : i64]
  [w : i64]
  [cc : i64]
  [d : i64]
  [s1 : i64]
  [s2 : i64]
  [scale : i64]
  [flags : i64]
  [imm : i64]) : mo.MirInstr
  (mo.MirInstr
    (cast op : u8)
    (cast w : u8)
    (cast cc : u8)
    (cast d : u8)
    (cast s1 : u8)
    (cast s2 : u8)
    (cast scale : u8)
    (cast flags : u8)
    imm))

(define (vec
  [w : i64]
  [cc : i64]
  [row : i64]
  [d : i64]
  [s1 : i64]
  [s2 : i64]
  [scale : i64]
  [imm : i64]) : mo.MirInstr
  (mk mo.mir-op-fp w cc d s1 s2 (+ scale (* 128 (/ row 256))) (% row 256) imm))

;; Whether `ins` can be emitted: the encoder takes it, or it is one of the
;; labels, direct branches and calls that go through the layout.
(define (emits? [ins : (& mo.MirInstr)]) : bool
  (let
    [op : i64 (cast ins.op : i64)]
    [code (mo.mir-code-new)]
    (mo.mir-encode-instr! (&mut code) ins)
    (or
      code.valid
      (and
        (= op mo.mir-op-sys)
        (let
          [parts (mo.mir-tls-code ins)]
          (and
            (tuple-ref parts 0).valid
            (tuple-ref parts 1).valid
            (or
              (< (cast ins.cc : i64) 5)
              (= (cast ins.src1 : i64) mo.mir-rip-reg)))))
      (layout? op))))

(define (reg-bit [r : i64]) : i64
  (if (< r 16)
    (shl 1 r)
    0))

(define (spell-regs [out : String] [file : String] [mask : i64]) : String
  (for [r (iterator.range 0 16)]
    (when
      (!= (bit-and mask (shl 1 r)) 0)
      (set!
        out
        (str_cat.str-cat
          out
          " "
          (if (= (string.string-length (& file)) 0)
            (abi.compiler-abi-register-spelling r)
            (str_cat.str-cat (string.copy (& file)) (string.int->string r)))))))
  out)

;; The registers of a mask as `mir-instr-writes` gives it.
(define (spell [mask : i64]) : String
  (spell-regs
    (spell-regs (spell-regs "" "" mask) "xmm" (shr mask 16))
    "k"
    (shr mask 32)))

;; `ins` prints as the first part of `expected` and writes what follows ` >`.
(define (spot [ins : mo.MirInstr] [expected : String]) : unit
  (spot-row ins "" expected))

;; As `spot`, with what it reads after ` |`.
(define (spot-reads [ins : mo.MirInstr] [expected : String]) : unit
  (spot-row
    ins
    (str_cat.str-cat " |" (spell (fx.mir-instr-reads (& ins))))
    expected))

(define (spot-row [ins : mo.MirInstr] [reads : String] [expected : String]) : unit
  (test.assert-true
    (emits? (& ins))
    (str_cat.str-cat "encodes: " (string.copy (& expected))))
  (test.assert-string-eq
    (str_cat.str-cat
      (mir_print.format-non-layout-instr (& ins) "sym" 0)
      reads
      " >"
      (spell (fx.mir-instr-writes (& ins))))
    expected
    "row"))

;; How many sub-ops or conditions (`cc`) opcode `op` tells apart.
(define (sub-ops [op : i64]) : i64
  (cond
    [(any? [alu
        (array
          mo.mir-op-alu-rr
          mo.mir-op-alu-ri
          mo.mir-op-alu-rm
          mo.mir-op-alu-rm-sym
          mo.mir-op-alu-mi
          mo.mir-op-alu-mr)]
        (= op alu))
      8]
    [(any? [four
        (array
          mo.mir-op-shift-imm
          mo.mir-op-shift-cl
          mo.mir-op-muldiv
          mo.mir-op-atomic)]
        (= op four))
      4]
    [(any? [condition (array mo.mir-op-setcc mo.mir-op-cmovcc mo.mir-op-jcc)]
        (= op condition))
      16]
    [(= op mo.mir-op-jcc-local) (+ mo.mir-cc-jmp-local 1)]
    [(= op mo.mir-op-sys) (+ mo.mir-sys-load-gs 1)]
    [(= op mo.mir-op-rep-stosq) (+ mo.mir-rep-movs-down 1)]
    [(= op mo.mir-op-fp) mo.mir-fp-count]
    [else 1]))

(define (register-named [name : (& str)]) : i64
  (for [r (iterator.range 0 16)]
    (for [w (array (cast 8 : i64) 4 2 1)]
      (when (string.eq (& (mir_print.reg-name r w)) name) (return (shl 1 r))))
    (for [w (array (cast 16 : i64) 32 64)]
      (when
        (string.eq (& (mir_print.reg-name r w)) name)
        (return (shl 1 (+ r 16))))))
  (for [r (iterator.range 0 8)]
    (when
      (string.eq (& (str_cat.str-cat "%k" (string.int->string r))) name)
      (return (shl 1 (+ r 32)))))
  0)

;; The registers that the text of an instruction names, as a mask.
(define (named-in [text : (& str)]) : i64
  (let
    [mask : i64 0]
    [n : i64 (string.string-length text)]
    [i : i64 0]
    (while (< i n)
      (let
        [start : i64 i]
        (+= i 1)
        (when
          (= (string.string-ref text start) '%')
          (while (and
            (< i n)
            (let
              [c : char (string.string-ref text i)]
              (or (and (>= c 'a') (<= c 'z')) (and (>= c '0') (<= c '9')))))
            (+= i 1))
          (set!
            mask
            (bit-or
              mask
              (register-named (& (string.substring text start (- i start)))))))))
    mask))

;; The registers an instruction writes by its text and the x86 manual, as a
;; mask: the last operand of each line, when it is a register, and what the
;; mnemonic implies.
(define (written-in [text : (& str)]) : i64
  (let
    [mask : i64 0]
    [n : i64 (string.string-length text)]
    [start : i64 0]
    (while (< start n)
      (let
        [newline : i64 (string.index-of-byte text start 10)]
        [end : i64
          (if (< newline 0)
            n
            newline)]
        [line : String (string.substring text start (- end start))]
        (set! mask (bit-or mask (written-in-line (& (string.trim (& line))))))
        (set! start (+ end 1))))
    mask))

(define (written-in-line [line : (& str)]) : i64
  (let
    [n : i64 (string.string-length line)]
    [head : i64
      (cond
        [(string.is-string-prefix-at line "lock " 0) 5]
        [(string.is-string-prefix-at line "rep " 0) 4]
        [else 0])]
    [space : i64 (string.index-of-byte line head 32)]
    [operands : i64
      (if (< space 0)
        n
        space)]
    [name : String (string.substring line head (- operands head))]
    [depth : i64 0]
    [first-end : i64 n]
    [last : i64 operands]
    ;; The commas of an address are inside its parentheses.
    (for [i (iterator.range operands n)]
      (let
        [c : char (string.string-ref line i)]
        (cond
          [(= c '(') (+= depth 1)]
          [(= c ')') (-= depth 1)]
          [(and (= c ',') (= depth 0))
            (when (= first-end n) (set! first-end i))
            (set! last (+ i 1))]
          [else unit])))
    (let
      [one-operand? : bool (= first-end n)]
      [muldiv? : bool
        (or
          (word? (& name) " mull mulq divl divq idivl idivq ")
          (and one-operand? (word? (& name) " imull imulq ")))]
      (bit-or
        ;; What writes no operand: it sets flags, stores at (%rdi) or on the
        ;; stack, or has its results in fixed registers. An indirect jump or
        ;; call has `*` before its operand, which is thus no bare register.
        (if (or
          muldiv?
          (word?
            (& name)
            " cmpb cmpw cmpl cmpq testb testw testl testq btl btq comiss ucomiss ucomisd ptest vmaskmovdqu pushq kortestb kortestw kortestd kortestq ktestb ktestw ktestd ktestq "))
          0
          (bare-register line last n))
        (bit-or
          ;; These write their other operand too.
          (if (word? (& name) " xchgl xchgq xaddl xaddq ")
            (bare-register line operands first-end)
            0)
          (cond
            [muldiv? 0x0005]
            [(word? (& name) " cltd cqto ") 0x0004]
            [(word? (& name) " cmpxchgl cmpxchgq ") 0x0001]
            [(word? (& name) " stosb stosq ") 0x0082]
            [(word? (& name) " movsb movsq ") 0x00c2]
            [(word? (& name) " syscall ") 0x0803]
            [(word? (& name) " cpuid ") 0x000f]
            [(word? (& name) " xgetbv ") 0x0005]
            [(word? (& name) " leave ") 0x0030]
            ;; Not a call, after which %rsp is what it was.
            [(word? (& name) " pushq popq ret ") 0x0010]
            [else 0]))))))

;; The registers `ins`, whose text is `text`, reads by that and the manual: all
;; operands but a last one that it only writes, and what the mnemonic implies.
(define (read-in [ins : (& mo.MirInstr)] [text : (& str)]) : i64
  (let
    [op : i64 (cast ins.op : i64)]
    [n : i64 (string.string-length text)]
    [head : i64
      (cond
        [(string.is-string-prefix-at text "lock " 0) 5]
        [(string.is-string-prefix-at text "rep " 0) 4]
        [else 0])]
    [space : i64 (string.index-of-byte text head 32)]
    [operands : i64
      (if (< space 0)
        n
        space)]
    [name : String (string.substring text head (- operands head))]
    [depth : i64 0]
    [commas : i64 0]
    [last : i64 operands]
    (when
      (= op mo.mir-op-sys)
      (return
        (match (cast ins.cc : i64)
          [0 0x07c5]
          [1 0x0003]
          [2 0x0002]
          ;; The arena store reads the arena.
          [4 (reg-bit (cast ins.src1 : i64))]
          [6 (reg-bit (cast ins.src2 : i64))]
          [8 (reg-bit (cast ins.src1 : i64))]
          [_ 0])))
    (when (= op mo.mir-op-rep-stosq) (return (implicit ins)))
    ;; The value at an address this loaded itself.
    (when (mo.mir-got-access? ins) (return 0))
    ;; Printed as an `xor`.
    (when (or (= op mo.mir-op-mov-ri) (= op mo.mir-op-xorps-zero)) (return 0))
    (for [i (iterator.range operands n)]
      (let
        [c : char (string.string-ref text i)]
        (cond
          [(= c '(') (+= depth 1)]
          [(= c ')') (-= depth 1)]
          [(and (= c ',') (= depth 0))
            (+= commas 1)
            (set! last (+ i 1))]
          [else unit])))
    (bit-or
      (named-in (& (string.substring text operands (- last operands))))
      (bit-or
        (if (and
          (!= (bare-register text last n) 0)
          (or
            (and (= commas 2) (string.is-string-prefix-at (& name) "imul" 0))
            (any? [only-writes
              (array
                "mov"
                "lea"
                "set"
                "cvt"
                "sqrt"
                "pop"
                "bsr"
                "bsf"
                "pmov"
                "vmov")]
              (string.is-string-prefix-at (& name) (& only-writes) 0))))
          0
          (named-in (& (string.substring text last (- n last)))))
        (cond
          [(word? (& name) " mull mulq cltd cqto cmpxchgl cmpxchgq ") 0x0001]
          [(and (= commas 0) (string.is-string-prefix-at (& name) "imul" 0))
            0x0001]
          [(word? (& name) " divl divq idivl idivq ") 0x0005]
          [(word? (& name) " leave ") 0x0020]
          [(word? (& name) " pushq popq ret call ") 0x0010]
          [else 0])))))

;; Whether `name` is one of `words`, each with a space on both sides.
(define (word? [name : (& str)] [words : (& str)]) : bool
  (string.contains words (& (str_cat.str-cat " " (string.copy name) " "))))

;; The register that is the operand in [start, end) of `line`: none for an
;; address, an immediate or `%fs:`, and without the opmask that predicates it.
(define (bare-register [line : (& str)] [start : i64] [end : i64]) : i64
  (let
    [operand : String
      (string.trim (& (string.substring line start (- end start))))]
    [brace : i64 (string.index-of-byte (& operand) 0 123)]
    (when (>= brace 0) (set! operand (string.substring (& operand) 0 brace)))
    (if (string.is-string-prefix-at (& operand) "%" 0)
      (named-in (& operand))
      0)))

;; The general registers `ins` uses that its text does not name.
(define (implicit [ins : (& mo.MirInstr)]) : i64
  (let
    [op : i64 (cast ins.op : i64)]
    [cc : i64 (cast ins.cc : i64)]
    (cond
      [(= op mo.mir-op-muldiv) 0x0005]
      [(= op mo.mir-op-cxt) 0x0005]
      [(= op mo.mir-op-rep-stosq)
        (if (= cc mo.mir-rep-stos)
          0x0083
          0x00c2)]
      [(and (= op mo.mir-op-atomic) (= cc 3)) 0x0001]
      [(= op mo.mir-op-leave) 0x0030]
      [(= op mo.mir-op-sys)
        (cond [(= cc 0) 0x0fc7] [(= cc 1) 0x000f] [(= cc 2) 0x0007] [else 0])]
      [(any? [stack
          (array
            mo.mir-op-push-r
            mo.mir-op-pop-r
            mo.mir-op-ret
            mo.mir-op-call-r
            mo.mir-op-call-m)]
          (= op stack))
        0x0010]
      [(and
          (vec? ins)
          (string.eq
            (& (array-ref forms.vector-forms (mo.mir-vec-row ins)).name)
            "vmaskmovdqu"))
        0x0080]
      [else 0])))

;; The index register of the memory operand in `text`, as a mask.
(define (index-named [text : (& str)]) : i64
  (let
    [open : i64 (string.index-of-byte text 0 40)]
    [comma : i64
      (if (< open 0)
        -1
        (string.index-of-byte text open 44))]
    [close : i64 (string.index-of-byte text (max-i64 open 0) 41)]
    (if (and (>= comma 0) (< comma close))
      (named-in (& (string.substring text comma (- close comma))))
      0)))

(define (max-i64 [a : i64] [b : i64]) : i64
  (if (> a b)
    a
    b))

;; Whether the memory operand that `text` shows is one based on `src1`: it is no
;; symbol of its own.
(define (shows-memory? [ins : (& mo.MirInstr)] [text : (& str)]) : bool
  (and
    (>= (string.index-of-byte text 0 40) 0)
    (not
      (any? [other
        (array
          mo.mir-op-lea-sym
          mo.mir-op-load-sym
          mo.mir-op-store-sym
          mo.mir-op-alu-rm-sym
          mo.mir-op-imul-rm-sym
          mo.mir-op-load-sym-idx
          mo.mir-op-sys)]
        (= (cast ins.op : i64) other)))))

;; "", or how the masks of `ins`, not one of the layout's, are wrong: it uses
;; what its text names and the implicit registers, reads and writes just what its
;; text says, has the memory operand and index of its text, and a field is a
;; general register just when the text has it.
(define (check-masks [ins : (& mo.MirInstr)]) : String
  (let
    [printed : String (mir_print.format-non-layout-instr ins "sym" 0)]
    [text : String
      (if (vec? ins)
        printed
        (legacy-text printed))]
    [scratch : i64 (unnamed-scratch ins)]
    [named : i64 (bit-or (named-in (& text)) scratch)]
    [uses : i64 (fx.mir-instr-uses ins)]
    [writes : i64 (fx.mir-instr-writes ins)]
    [written : i64 (bit-or (written-in (& text)) scratch)]
    [fields : i64
      (bit-or
        (field-reg ins 2 (cast ins.dst : i64))
        (bit-or
          (field-reg ins 1 (cast ins.src1 : i64))
          (field-reg ins 0 (cast ins.src2 : i64))))]
    (if (and
      (= uses (bit-or named (implicit ins)))
      (= writes written)
      (or (vec? ins) (= (fx.mir-instr-reads ins) (read-in ins (& text))))
      (= (fx.mir-instr-mem? ins) (shows-memory? ins (& text)))
      (or
        (not (fx.mir-instr-mem? ins))
        (= (reg-bit (fx.mir-instr-index ins)) (index-named (& text))))
      (= (bit-and fields (bit-not named)) 0)
      (=
        (bit-and
          (bit-and named 0xffff)
          (bit-not (bit-or fields (unfielded ins))))
        0))
      ""
      (str_cat.str-cat
        text
        " uses"
        (spell uses)
        " >"
        (spell writes)
        " not >"
        (spell written)
        " fields"
        (spell fields)
        "\n"))))

;; The legacy form of the VEX instruction `text`, any other as it is: without the
;; `v` and, of a destination named twice, the source that is what the legacy form
;; keeps or reads of it.
(define (legacy-text [text : String]) : String
  (let
    [n : i64 (string.string-length (& text))]
    [last : i64 -1]
    (unless (string.is-string-prefix-at (& text) "v" 0) (return text))
    (for [i (iterator.range 0 n)]
      (when (= (string.string-ref (& text) i) ',') (set! last i)))
    (let
      [dst : String
        (if (< last 0)
          ""
          (string.substring (& text) last (- n last)))]
      [size : i64 (string.string-length (& dst))]
      [twice? : bool
        (and
          (> size 0)
          (>= last size)
          (string.is-string-prefix-at (& text) (& dst) (- last size)))]
      (string.substring
        (& text)
        1
        (-
          (if twice?
            last
            n)
          1)))))

;; Registers in the text that no field holds: %cl, %rax and %r11 of the arena.
(define (unfielded [ins : (& mo.MirInstr)]) : i64
  (cond
    [(= (cast ins.op : i64) mo.mir-op-shift-cl) 2]
    [(= (cast ins.op : i64) mo.mir-op-sys) 0x0801]
    [else 0]))

;; The `dst` that the store of a thread-local writes by its row, but in an
;; executable not by its bytes.
(define (unnamed-scratch [ins : (& mo.MirInstr)]) : i64
  (if (and
    (= (cast ins.op : i64) mo.mir-op-sys)
    (and (= (cast ins.cc : i64) 6) (= (bit-and (cast ins.flags : i64) 4) 0)))
    (shl 1 (cast ins.dst : i64))
    0))

(define (field-reg [ins : (& mo.MirInstr)] [field : i64] [reg : i64]) : i64
  (if (and (< reg 16) (fx.mir-field-gp? ins field))
    (shl 1 reg)
    0))

(define (layout? [op : i64]) : bool
  (any? [layout
    (array
      mo.mir-op-jmp
      mo.mir-op-jcc
      mo.mir-op-call-sym
      mo.mir-op-call-helper
      mo.mir-op-jmp-sym
      mo.mir-op-label
      mo.mir-op-blk-label
      mo.mir-op-jcc-local
      mo.mir-op-local)]
    (= op layout)))

(define (vec? [ins : (& mo.MirInstr)]) : bool
  (and
    (= (cast ins.op : i64) mo.mir-op-fp)
    (or
      (= (cast ins.cc : i64) mo.mir-fp-vec)
      (= (cast ins.cc : i64) mo.mir-fp-vec-mem))))

(test
  x64-mir-effects-match-printed-registers
  ;; The operand shapes of `x64-mir-direct-encoder-matches-text-encoder` and
  ;; `x64-mir-fp-all-subops-match-text-encoder`, where they encode. Each sub-op
  ;; is seen, but for the `imul` the encoder has only as opcode 27.
  (let
    [regs : (Array (Array i64 3) 13)
      (array
        (array 0 1 2)
        (array 4 5 6)
        (array 7 12 13)
        (array 8 4 5)
        (array 13 0 12)
        (array 15 7 255)
        (array 1 mo.mir-rip-reg 255)
        (array 255 mo.mir-rip-reg 9)
        (array 1 mo.mir-rip-reg 9)
        (array 6 13 255)
        (array 12 4 255)
        (array 255 4 11)
        (array 6 6 6))]
    [missing : String ""]
    [report : String ""]
    (for [op (iterator.range 0 mo.mir-op-count)]
      (for [cc (iterator.range 0 (sub-ops op))]
        (let
          [seen? : bool false]
          [wrong : String ""]
          (for [w (array (cast 1 : i64) 2 4 8)]
            (for [flags (iterator.range 0 (+ mo.mir-vex-flag 8))]
              (for [r (iterator.range 0 13)]
                (for [imm (array (cast 0 : i64) 1 7 -16 0x800000010)]
                  (let
                    [t (array-ref regs r)]
                    [ins : mo.MirInstr
                      (mk
                        op
                        w
                        cc
                        (array-ref t 0)
                        (array-ref t 1)
                        (array-ref t 2)
                        0
                        flags
                        imm)]
                    (when
                      (and (not (vec? (& ins))) (emits? (& ins)))
                      (set! seen? true)
                      (when
                        (and
                          (not (layout? op))
                          (= (string.string-length (& wrong)) 0))
                        (set! wrong (check-masks (& ins))))))))))
          (when
            (< (string.string-length (& report)) 2000)
            (set! report (str_cat.str-cat report wrong)))
          (unless
            seen?
            (set!
              missing
              (str_cat.str-cat
                missing
                (string.int->string op)
                "/"
                (string.int->string cc)
                " "))))))
    (test.assert-string-eq report "" "masks")
    (test.assert-string-eq
      missing
      "9/6 10/6 28/6 52/6 53/6 62/17 62/18 "
      "sub-ops without a form")
    ;; The layout's print elsewhere: a call needs %rsp, the others nothing, and
    ;; none writes. %rsp is as before once a call returns.
    (for [op (iterator.range 0 mo.mir-op-count)]
      (when
        (layout? op)
        (let
          [ins : mo.MirInstr (mk op 8 0 1 2 3 0 0 0)]
          [name : String
            (cond
              [(= op mo.mir-op-call-sym) "call-sym"]
              [(= op mo.mir-op-call-helper) "call-helper"]
              [else (str_cat.str-cat "opcode " (string.int->string op))])]
          (test.assert-i64-eq
            (fx.mir-instr-writes (& ins))
            0
            (str_cat.str-cat (string.copy (& name)) " writes"))
          (test.assert-i64-eq
            (fx.mir-instr-uses (& ins))
            (if (string.is-string-prefix-at (& name) "call-" 0)
              0x0010
              0)
            (str_cat.str-cat name " uses")))))))

(test
  x64-mir-effects-vector-rows-match-printed-registers
  ;; Every row at every width and mask the encoder takes, with one register for
  ;; each operand and with the same one twice.
  (let
    [compared : i64 0]
    [report : String ""]
    (for [row (iterator.range 0 rows)]
      (for [w (array (cast 16 : i64) 32 64 65 72 79)]
        (for [cc (array mo.mir-fp-vec mo.mir-fp-vec-mem)]
          (for [src2 (array (cast 3 : i64) 6)]
            (let
              [ins : mo.MirInstr (vec w cc row 5 6 src2 34 4)]
              (when
                (emits? (& ins))
                (+= compared 1)
                (when
                  (< (string.string-length (& report)) 2000)
                  (set! report (str_cat.str-cat report (check-masks (& ins)))))))))))
    (test.assert-string-eq report "" "masks")
    (test.assert-true (> compared 2000) "compared")))

(test
  x64-mir-effects-vector-writes-for-ipra
  ;; C392 PR10: an XMM clobber is recorded for the destination of a vector
  ;; instruction, but not for a store, an opmask write, or `vzeroupper`, which
  ;; keeps every XMM low half.
  (let
    [reg : i64 mo.mir-fp-vec]
    [mem : i64 mo.mir-fp-vec-mem]
    (for [form
      (array
        (array (cast 32 : i64) mem forms.vpmaskmovq-store)
        (array 32 mem forms.vmovdqu-store)
        (array 65 mem forms.vmovdqu64-z-store)
        (array 64 reg forms.vpcmpq-z)
        (array 64 reg forms.kandq)
        (array 64 reg forms.kmovw-gk)
        (array 64 reg forms.kmovq-kk)
        (array 32 mo.mir-fp-vzeroupper 0))]
      (test.assert-i64-eq
        (bit-and
          (shr
            (fx.mir-instr-writes
              (&
                (vec
                  (array-ref form 0)
                  (array-ref form 1)
                  (array-ref form 2)
                  5
                  2
                  3
                  0
                  0)))
            16)
          0xffff)
        0
        "writes no XMM"))
    (for [form
      (array
        (array (cast 16 : i64) reg forms.pshufd)
        (array 32 reg forms.vpaddq)
        (array 32 mem forms.vpmaskmovq-load)
        (array 32 reg forms.vextracti128)
        (array 64 mem forms.vmovups-z-load)
        (array 64 reg forms.vpmullq-z))]
      (test.assert-i64-eq
        (bit-and
          (shr
            (fx.mir-instr-writes
              (&
                (vec
                  (array-ref form 0)
                  (array-ref form 1)
                  (array-ref form 2)
                  5
                  2
                  3
                  0
                  0)))
            16)
          0xffff)
        32
        "writes its destination"))
    (test.assert-true
      (fx.mir-field-gp? (& (vec 64 reg forms.vpbroadcastq-z-g 9 3 0 0 0)) 1)
      "a GP broadcast reads its GP source")
    (test.assert-false
      (fx.mir-field-gp? (& (vec 64 reg forms.vpbroadcastq-z 9 3 0 0 0)) 1)
      "an XMM broadcast reads no GP register")))

(test
  x64-mir-effects-forms-of-issue-12601
  ;; Vector instructions with a general register: as the result, which is then
  ;; no vector register, as the source, or with no register result at all.
  (for [form
    (array
      (NamedForm "kmovb" "kd" "%rbx")
      (NamedForm "kmovw" "kd" "%rbx")
      (NamedForm "kmovd" "kd" "%rbx")
      (NamedForm "kmovq" "kq" "%rbx")
      (NamedForm "vmovq" "xq" "%rbx")
      (NamedForm "vpextrq" "ixm ixq" "%rbx")
      (NamedForm "vpmovmskb" "xd xq yd yq" "%rbx")
      (NamedForm "cvttsd2si" "xq" "%rbx")
      (NamedForm "ucomisd" "mx xx" "")
      (NamedForm "ucomiss" "mx xx" "")
      (NamedForm "comiss" "mx xx" "")
      (NamedForm "vmaskmovdqu" "xx" "")
      (NamedForm "cvtsi2sdq" "mx qx" "xmm3 from %rdx")
      (NamedForm "cvtsi2ssq" "mx qx" "xmm3 from %rdx")
      (NamedForm "pinsrw" "idx imx iqx" "xmm3 from %rdx"))]
    (let
      [ins : mo.MirInstr
        (vec
          16
          mo.mir-fp-vec
          (row-named (& form.name) (& form.signatures))
          3
          2
          0
          0
          1)]
      [writes : i64 (fx.mir-instr-writes (& ins))]
      [b (mo.mir-fn-builder-new)]
      (test.assert-true (emits? (& ins)) (string.copy (& form.name)))
      (test.assert-string-eq
        (cond
          [(= writes 0) ""]
          [(= writes 8) "%rbx"]
          [(and (= writes 0x80000) (fx.mir-field-gp? (& ins) 1))
            "xmm3 from %rdx"]
          [else "other"])
        form.writes
        (string.copy (& form.name)))
      (test.assert-bool-eq
        (fx.mir-field-gp? (& ins) 2)
        (= writes 8)
        (string.copy (& form.name)))
      (when
        (= writes 0x80000)
        (test.assert-i64-eq
          (bit-and (fx.mir-instr-uses (& ins)) 0xffff)
          4
          (string.copy (& form.name))))
      ;; What callers of the function are told.
      (mo.mir-fn-builder-push-instr!
        (&mut b)
        mo.mir-op-fp
        (cast ins.width : i64)
        (cast ins.cc : i64)
        3
        2
        0
        (cast ins.scale : i64)
        (cast ins.flags : i64)
        1)
      (test.assert-i64-eq
        (fx.mir-clobbers (& b) 0 b.instrs.len)
        writes
        form.name))))

(defstruct NamedForm
  (name String)
  (signatures String)
  (writes String))

;; The VEX or legacy row of that mnemonic and those operands.
(define (row-named [name : (& str)] [signatures : (& str)]) : i64
  (for [row (iterator.range 0 rows)]
    (let
      [form (& (array-ref forms.vector-forms row))]
      (when
        (and
          (string.eq (& form.name) name)
          (string.eq (& form.signatures) signatures))
        (return row))))
  (test.assert-true false (string.copy name))
  -1)

(test
  x64-mir-effects-every-opcode-has-its-row
  ;; A row names the opcode or sub-op it is for: one at another place, or too
  ;; few of them, fails here. The last two are found by name.
  (let
    [at : i64 0]
    (for [count
      (array
        mo.mir-op-count
        mo.mir-sys-load-gs
        (sub-ops mo.mir-op-atomic)
        mo.mir-fp-count)]
      (for [i (iterator.range 0 count)]
        (test.assert-i64-eq (array-ref fx.op-rows at).op i "row")
        (+= at 1)))
    (for [op (array mo.mir-rep-movs mo.mir-sys-load-gs)]
      (test.assert-i64-eq (array-ref fx.op-rows at).op op "row")
      (+= at 1))
    (test.assert-i64-eq (cast (length fx.op-rows) : i64) at "rows")))

(test
  x64-mir-effects-masked-access-counts-whole
  ;; The size bounds what an instruction can touch, whatever its mask holds.
  (for [form
    (array
      (array (cast 16 : i64) forms.vpmaskmovq-load 16)
      (array 32 forms.vpmaskmovq-load 32)
      (array 32 forms.vpmaskmovq-store 32)
      (array 32 forms.vmaskmovps-load 32)
      (array 32 forms.vmaskmovps-store 32)
      (array 65 forms.vmovdqu64-z-load 64)
      (array 74 forms.vmovdqu64-z-load 64)
      (array 65 forms.vmovdqu64-z-store 64)
      (array 71 forms.vmovups-z-store 64)
      (array 66 forms.vpaddq-z 64)
      ;; One element, whatever the mask.
      (array 66 forms.vpbroadcastq-z 8)
      ;; An opmask, which has 64 bits at most.
      (array 64 forms.kmovq-kk 8)
      (array 64 forms.kmovq-store 8))]
    (test.assert-i64-eq
      (fx.mir-instr-mem-bytes
        (&
          (vec
            (array-ref form 0)
            mo.mir-fp-vec-mem
            (array-ref form 1)
            3
            4
            no-reg
            16
            8)))
      (array-ref form 2)
      "masked access"))
  (test.assert-i64-eq
    (fx.mir-instr-mem-bytes (& (mk mo.mir-op-load 1 0 0 4 no-reg 0 0 8)))
    1
    "byte load")
  (test.assert-i64-eq
    (fx.mir-instr-mem-bytes (& (mk mo.mir-op-load-xmm 16 0 0 4 no-reg 0 0 8)))
    16
    "movups")
  ;; `flags` 2 is the whole register for a load, a memory source for `cvtsi2sd`.
  (test.assert-i64-eq
    (fx.mir-instr-mem-bytes
      (& (mk mo.mir-op-fp 8 mo.mir-fp-load 3 4 no-reg 0 2 8)))
    16
    "movdqu")
  (test.assert-i64-eq
    (fx.mir-instr-mem-bytes
      (& (mk mo.mir-op-fp 8 mo.mir-fp-cvt-i2f 3 4 no-reg 0 2 8)))
    4
    "cvtsi2sdl"))

(test
  x64-mir-effects-thread-locals-in-shared-object
  ;; The store of the arena finds its variable by %rax, which the instruction does
  ;; not name, another store by `dst`, a load or an address by its own result.
  (for [shared (array (cast 0 : i64) 4)]
    (let
      [thread-local
        (lambda ([cc : i64] [dst : i64] [src2 : i64]) : mo.MirInstr
          (mk mo.mir-op-sys 8 cc dst mo.mir-rip-reg src2 0 shared 0))]
      (for [case
        (array
          (tuple (mk mo.mir-op-sys 8 3 0 0 0 0 shared 0) (cast 1 : i64))
          (tuple
            (mk mo.mir-op-sys 8 4 0 7 0 0 shared 0)
            (+ 0x880 (shr shared 2)))
          (tuple (thread-local 5 3 0) 8)
          (tuple (thread-local 6 0 7) 1)
          (tuple (thread-local 6 9 7) 0x200)
          (tuple (thread-local 7 3 0) 8))]
        (let
          [ins : mo.MirInstr (tuple-ref case 0)]
          [text : String (mir_print.format-non-layout-instr (& ins) "sym" 0)]
          (test.assert-i64-eq
            (fx.mir-instr-writes (& ins))
            (tuple-ref case 1)
            (string.copy (& text)))
          (test.assert-true
            (string.contains
              (& text)
              (if (= shared 0)
                "@tpoff"
                "@gottpoff(%rip), %r"))
            text)))
      ;; The value would be lost.
      (for [ins
        (array
          (mk mo.mir-op-sys 8 4 0 0 0 0 shared 0)
          (thread-local 6 0 0)
          (thread-local 6 9 9)
          (thread-local 6 no-reg 7))]
        (let
          [valid? : bool (and (= shared 0) (= (cast ins.cc : i64) 4))]
          [codes (mo.mir-tls-code (& ins))]
          (test.assert-true
            (=
              (string.eq (mir_print.format-non-layout-instr (& ins) "sym" 0) "")
              (not valid?))
            "a store that loses its value, or has no scratch, has no text")
          (test.assert-true
            (= (and (tuple-ref codes 0).valid (tuple-ref codes 1).valid) valid?)
            "a store that loses its value, or has no scratch, has no code"))))))

(test
  x64-mir-effects-spot-general-rows
  (let
    [xor : i64 mo.mir-alu-xor]
    [sbb : i64 mo.mir-alu-sbb]
    ;; Moves: `movl` copies four bytes, extensions are none.
    (spot-reads
      (mk mo.mir-op-mov-rr 8 0 0 3 0 0 0 0)
      "movq %rbx, %rax | %rbx > %rax")
    (spot-reads
      (mk mo.mir-op-mov-rr 4 0 0 3 0 0 0 0)
      "movl %ebx, %eax | %rbx > %rax")
    (spot-reads
      (mk mo.mir-op-mov-zx 1 0 0 3 0 0 0 0)
      "movzbl %bl, %eax | %rbx > %rax")
    (spot-reads
      (mk mo.mir-op-load 4 0 0 4 no-reg 0 0 8)
      "movl 8(%rsp), %eax | %rsp > %rax")
    (spot-reads
      (mk mo.mir-op-load 4 0 0 4 no-reg 0 1 8)
      "movslq 8(%rsp), %rax | %rsp > %rax")
    (spot-reads
      (mk mo.mir-op-store-r 8 0 9 4 3 3 0 8)
      "movq %rbx, 8(%rsp,%r9,8) | %rbx %rsp %r9 >")
    (spot-reads
      (mk mo.mir-op-store-i 8 0 9 4 0 3 0 1)
      "movq $1, (%rsp,%r9,8) | %rsp %r9 >")
    (spot-reads
      (mk mo.mir-op-lea-idx 8 0 0 3 9 3 0 8)
      "leaq 8(%rbx,%r9,8), %rax | %rbx %r9 > %rax")
    (spot-reads
      (mk mo.mir-op-load 8 0 0 mo.mir-rip-reg no-reg 0 0 0x100000000)
      "movq sym(%rip), %rax | > %rax")
    ;; Zero idioms; `mov $0` is one.
    (spot-reads
      (mk mo.mir-op-mov-ri 8 0 3 0 0 0 0 0)
      "xorl %ebx, %ebx | > %rbx")
    (spot-reads (mk mo.mir-op-mov-ri 8 0 3 0 0 0 1 0) "movl $0, %ebx | > %rbx")
    (spot-reads
      (mk mo.mir-op-alu-rr 4 xor 3 3 0 0 0 0)
      "xorl %ebx, %ebx | %rbx > %rbx")
    (spot-reads
      (mk mo.mir-op-alu-rr 4 xor 3 9 0 0 0 0)
      "xorl %r9d, %ebx | %rbx %r9 > %rbx")
    (spot-reads
      (mk mo.mir-op-alu-rr 8 mo.mir-alu-and 3 3 0 0 0 0)
      "andq %rbx, %rbx | %rbx > %rbx")
    (spot-reads
      (mk mo.mir-op-alu-rr 8 sbb 3 3 0 0 0 0)
      "sbbq %rbx, %rbx | %rbx > %rbx")
    (spot-reads
      (mk mo.mir-op-alu-ri 8 mo.mir-alu-adc 2 0 0 0 0 0)
      "adcq $0, %rdx | %rdx > %rdx")
    (spot-reads
      (mk mo.mir-op-alu-mr 4 mo.mir-alu-add 0 7 1 2 0 8)
      "addl %eax, 8(%rdi,%rcx,4) | %rax %rcx %rdi >")
    (spot-reads
      (mk mo.mir-op-alu-mi 4 mo.mir-alu-add 0 7 1 2 0 8)
      "addl $8, (%rdi,%rcx,4) | %rcx %rdi >")
    ;; Flags and partial writes.
    (spot-reads (mk mo.mir-op-setcc 1 4 3 0 0 0 0 0) "sete %bl | > %rbx")
    (spot-reads
      (mk mo.mir-op-cmovcc 8 4 3 9 0 0 0 0)
      "cmove %r9, %rbx | %rbx %r9 > %rbx")
    (spot-reads (mk mo.mir-op-not 8 0 3 0 0 0 0 0) "notq %rbx | %rbx > %rbx")
    (spot-reads
      (mk mo.mir-op-cmp-mr 4 1 0 7 1 2 0 8)
      "cmpl 8(%rdi,%rcx,4), %eax | %rax %rcx %rdi >")
    (spot-reads
      (mk mo.mir-op-test-mi 1 0 1 7 0 2 0 8)
      "testb $8, (%rdi,%rcx,4) | %rcx %rdi >")
    (spot-reads (mk mo.mir-op-bt 8 0 3 no-reg 0 0 0 5) "btq $5, %rbx | %rbx >")
    ;; Implicit operands.
    (spot-reads
      (mk mo.mir-op-shift-cl 8 0 3 0 0 0 0 0)
      "shlq %cl, %rbx | %rcx %rbx > %rbx")
    (spot-reads
      (mk mo.mir-op-muldiv 8 0 0 3 0 0 0 0)
      "mulq %rbx | %rax %rbx > %rax %rdx")
    (spot-reads
      (mk mo.mir-op-muldiv 4 3 0 3 0 0 0 0)
      "idivl %ebx | %rax %rdx %rbx > %rax %rdx")
    (spot-reads (mk mo.mir-op-cxt 8 0 2 0 0 0 0 0) "cqto | %rax > %rdx")
    (spot-reads
      (mk mo.mir-op-atomic 8 0 2 7 no-reg 0 0 0)
      "xchgq %rdx, (%rdi) | %rdx %rdi > %rdx")
    (spot-reads
      (mk mo.mir-op-atomic 8 1 2 7 no-reg 0 0 0)
      "lock addq %rdx, (%rdi) | %rdx %rdi >")
    (spot-reads
      (mk mo.mir-op-atomic 4 2 2 7 no-reg 0 0 0)
      "lock xaddl %edx, (%rdi) | %rdx %rdi > %rdx")
    (spot-reads
      (mk mo.mir-op-atomic 8 3 2 7 no-reg 0 0 0)
      "lock cmpxchgq %rdx, (%rdi) | %rax %rdx %rdi > %rax")
    (spot-reads
      (mk mo.mir-op-rep-stosq 0 0 0 0 0 0 0 0)
      "rep stosq | %rax %rcx %rdi > %rcx %rdi")
    (spot-reads
      (mk mo.mir-op-rep-stosq 1 mo.mir-rep-stos 0 0 0 0 0 0)
      "rep stosb | %rax %rcx %rdi > %rcx %rdi")
    (spot-reads
      (mk mo.mir-op-rep-stosq 8 mo.mir-rep-movs 0 0 0 0 0 0)
      "rep movsq | %rcx %rsi %rdi > %rcx %rsi %rdi")
    (spot-reads
      (mk mo.mir-op-rep-stosq 1 mo.mir-rep-movs-down 0 0 0 0 0 0)
      "std\n    rep movsb\n    cld | %rcx %rsi %rdi > %rcx %rsi %rdi")
    (spot-reads
      (mk mo.mir-op-sys 0 0 0 0 0 0 0 0)
      "syscall | %rax %rdx %rsi %rdi %r8 %r9 %r10 > %rax %rcx %r11")
    (spot-reads
      (mk mo.mir-op-sys 0 1 0 0 0 0 0 0)
      "cpuid | %rax %rcx > %rax %rcx %rdx %rbx")
    (spot-reads (mk mo.mir-op-sys 0 2 0 0 0 0 0 0) "xgetbv | %rcx > %rax %rdx")
    (spot-reads
      (mk mo.mir-op-sys 8 4 0 7 0 0 0 0)
      "leaq .L_tl_null_arena(%rip), %r11\n    testq %rdi, %rdi\n    cmovzq %r11, %rdi\n    movq %rdi, %fs:tl_current_arena@tpoff | %rdi > %rdi %r11")
    (spot-reads
      (mk mo.mir-op-sys 8 4 0 7 0 0 4 0)
      "leaq .L_tl_null_arena(%rip), %r11\n    testq %rdi, %rdi\n    cmovzq %r11, %rdi\n    movq tl_current_arena@gottpoff(%rip), %rax\n    movq %rdi, %fs:(%rax) | %rdi > %rax %rdi %r11")
    (spot-reads
      (mk mo.mir-op-sys 8 mo.mir-sys-load-gs 8 no-reg no-reg 0 1 0x28)
      "movq %gs:40, %r8 | > %r8")
    (spot-reads
      (mk mo.mir-op-sys 8 mo.mir-sys-load-gs 1 1 no-reg 0 1 0)
      "movq %gs:(%rcx), %rcx | %rcx > %rcx")
    ;; A thread-local: load, store, address.
    (spot-reads
      (mk mo.mir-op-sys 8 5 3 mo.mir-rip-reg no-reg 0 0 0x100000000)
      "movq %fs:sym@tpoff, %rbx | > %rbx")
    (spot-reads
      (mk mo.mir-op-sys 8 6 1 mo.mir-rip-reg 9 0 0 0x100000000)
      "movq %r9, %fs:sym@tpoff | %r9 > %rcx")
    (spot-reads
      (mk mo.mir-op-sys 8 6 1 mo.mir-rip-reg 9 0 4 0x100000000)
      "movq sym@gottpoff(%rip), %rcx\n    movq %r9, %fs:(%rcx) | %r9 > %rcx")
    (for [dst (array (cast 0 : i64) 9)]
      (spot-reads
        (mk mo.mir-op-sys 8 7 dst mo.mir-rip-reg no-reg 0 0 0x100000000)
        (if (= dst 0)
          "movq %fs:0, %rax\n    addq $sym@tpoff, %rax | > %rax"
          "movq %fs:0, %r9\n    addq $sym@tpoff, %r9 | > %r9")))
    (spot-reads
      (mk mo.mir-op-push-r 8 0 0 3 0 0 0 0)
      "pushq %rbx | %rbx %rsp > %rsp")
    (spot-reads
      (mk mo.mir-op-pop-r 8 0 3 0 0 0 0 0)
      "popq %rbx | %rsp > %rbx %rsp")
    (spot-reads (mk mo.mir-op-leave 8 0 0 0 0 0 0 0) "leave | %rbp > %rsp %rbp")
    (spot-reads
      (mk mo.mir-op-call-r 8 0 0 3 0 0 0 0)
      "call *%rbx | %rbx %rsp >")
    (spot-reads
      (mk mo.mir-op-call-m 8 0 0 3 1 3 0 8)
      "call *8(%rbx,%rcx,8) | %rcx %rbx %rsp >")
    (spot-reads (mk mo.mir-op-ret 0 0 0 0 0 0 0 0) "ret | %rsp > %rsp")))

;; What reads a global's cell in place of a loaded value uses its other operand and
;; nothing for the address.
(test
  x64-mir-effects-global-cell-operands
  (let
    [fp : i64 mo.mir-op-fp]
    [add : i64 mo.mir-alu-add]
    [rip : i64 mo.mir-rip-reg]
    [sym : i64 0x100000000]
    (for [ins
      (array
        (mk mo.mir-op-alu-rm-sym 8 add 3 0 0 0 0 0)
        (mk mo.mir-op-imul-rm-sym 8 0 3 0 0 0 0 0)
        (mk mo.mir-op-load-sym 8 0 3 0 0 0 0 0))]
      (test.assert-string-eq (spell (fx.mir-instr-uses (& ins))) " %rbx" "uses")
      (test.assert-string-eq
        (spell (fx.mir-instr-writes (& ins)))
        " %rbx"
        "writes"))
    (for [ins
      (array
        (mk mo.mir-op-alu-mr 8 add 3 rip no-reg 0 0 sym)
        (mk mo.mir-op-cmp-mr 8 0 3 rip no-reg 0 0 sym))]
      (test.assert-true (emits? (& ins)) "encodes")
      (test.assert-string-eq (spell (fx.mir-instr-uses (& ins))) " %rbx" "uses")
      (test.assert-string-eq (spell (fx.mir-instr-writes (& ins))) "" "writes"))
    (for [ins
      (array
        (mk fp 8 mo.mir-fp-arith 3 rip no-reg 0 5 sym)
        (mk fp 8 mo.mir-fp-load 3 rip no-reg 0 0 sym))]
      (test.assert-true (emits? (& ins)) "encodes")
      (test.assert-string-eq (spell (fx.mir-instr-uses (& ins))) " xmm3" "uses")
      (test.assert-string-eq
        (spell (fx.mir-instr-writes (& ins)))
        " xmm3"
        "writes"))))

(test
  x64-mir-effects-spot-vector-rows
  (let
    [fp : i64 mo.mir-op-fp]
    [reg : i64 mo.mir-fp-vec]
    [mem : i64 mo.mir-fp-vec-mem]
    (spot
      (mk mo.mir-op-xorps-zero 16 0 3 0 0 0 0 0)
      "xorps %xmm3, %xmm3 > xmm3")
    (spot
      (mk fp 8 mo.mir-fp-load 3 4 no-reg 0 0 8)
      "movsd 8(%rsp), %xmm3 > xmm3")
    (spot (mk fp 4 mo.mir-fp-store 9 4 3 3 2 8) "movups %xmm3, 8(%rsp,%r9,8) >")
    (spot (mk fp 4 mo.mir-fp-mov 3 2 0 0 0 0) "movaps %xmm2, %xmm3 > xmm3")
    (spot (mk fp 4 mo.mir-fp-mov 3 2 0 0 1 0) "movss %xmm2, %xmm3 > xmm3")
    (spot (mk fp 8 mo.mir-fp-arith 3 2 0 0 1 0) "subsd %xmm2, %xmm3 > xmm3")
    (spot (mk fp 8 mo.mir-fp-arith 3 3 0 0 1 0) "subsd %xmm3, %xmm3 > xmm3")
    (spot (mk fp 8 mo.mir-fp-sqrt 3 2 0 0 0 0) "sqrtsd %xmm2, %xmm3 > xmm3")
    (spot
      (mk fp 8 mo.mir-fp-neg 3 mo.mir-rip-reg no-reg 0 0 0x100000000)
      "xorpd sym(%rip), %xmm3 > xmm3")
    (spot (mk fp 8 mo.mir-fp-cmp 3 2 0 0 0 0) "ucomisd %xmm2, %xmm3 >")
    ;; The width is the result's.
    (spot
      (mk fp 4 mo.mir-fp-cvt-ff 3 4 no-reg 0 1 8)
      "cvtsd2ss 8(%rsp), %xmm3 > xmm3")
    (spot
      (mk fp 8 mo.mir-fp-cvt-i2f 3 4 no-reg 0 2 8)
      "cvtsi2sdl 8(%rsp), %xmm3 > xmm3")
    (spot
      (mk fp 8 mo.mir-fp-cvt-i2f 3 2 0 0 1 0)
      "cvtsi2sdq %rdx, %xmm3 > xmm3")
    (spot
      (mk fp 8 mo.mir-fp-cvt-f2i 3 2 0 0 0 0)
      "cvttsd2siq %xmm2, %rbx > %rbx")
    (spot (mk fp 8 mo.mir-fp-g2x 3 2 0 0 0 0) "movq %rdx, %xmm3 > xmm3")
    (spot (mk fp 8 mo.mir-fp-x2g 3 2 0 0 0 0) "movq %xmm2, %rbx > %rbx")
    (spot (mk fp 4 mo.mir-fp-x2g 3 2 0 0 2 0) "pmovmskb %xmm2, %ebx > %rbx")
    (spot (mk fp 8 mo.mir-fp-logic 3 3 0 0 0 0) "xorpd %xmm3, %xmm3 > xmm3")
    (spot (mk fp 8 mo.mir-fp-logic 3 3 0 0 1 0) "andpd %xmm3, %xmm3 > xmm3")
    (spot (mk fp 8 mo.mir-fp-bsr 3 2 0 0 0 0) "bsrq %rdx, %rbx > %rbx")
    (spot
      (mk fp 4 mo.mir-fp-bsr 9 9 0 0 mo.mir-fp-bsf-flag 0)
      "bsfl %r9d, %r9d > %r9")
    (spot (mk fp 8 mo.mir-fp-bts-ri 3 0 0 0 0 63) "btsq $63, %rbx > %rbx")
    (spot (mk fp 0 mo.mir-fp-vzeroupper 0 0 0 0 0 0) "vzeroupper >")
    ;; Legacy two-operand and VEX three-operand forms, zero idioms.
    (spot (vec 16 reg forms.paddq 3 2 0 0 0) "paddq %xmm2, %xmm3 > xmm3")
    (spot
      (vec 16 reg forms.pshufd 3 2 0 0 238)
      "pshufd $238, %xmm2, %xmm3 > xmm3")
    (spot (vec 16 reg forms.psrlq-i 3 0 0 0 32) "psrlq $32, %xmm3 > xmm3")
    (spot (vec 16 reg forms.pxor 3 3 0 0 0) "pxor %xmm3, %xmm3 > xmm3")
    (spot (vec 16 reg forms.pcmpeqd 3 3 0 0 0) "pcmpeqd %xmm3, %xmm3 > xmm3")
    (spot (vec 16 reg forms.subps 3 3 0 0 0) "subps %xmm3, %xmm3 > xmm3")
    (spot
      (vec 32 reg forms.vpaddq 3 2 1 0 0)
      "vpaddq %ymm1, %ymm2, %ymm3 > xmm3")
    (spot (vec 32 reg forms.vpxor 3 2 2 0 0) "vpxor %ymm2, %ymm2, %ymm3 > xmm3")
    (spot
      (vec 32 reg forms.vpcmpeqd 3 2 2 0 0)
      "vpcmpeqd %ymm2, %ymm2, %ymm3 > xmm3")
    (spot
      (vec 32 reg forms.vpsrlq-i 3 2 0 0 32)
      "vpsrlq $32, %ymm2, %ymm3 > xmm3")
    (spot
      (vec 32 reg forms.vblendvpd 3 2 1 0 4)
      "vblendvpd %ymm4, %ymm1, %ymm2, %ymm3 > xmm3")
    (spot
      (vec 32 reg forms.vmovdqu-load 3 2 0 0 0)
      "vmovdqu %ymm2, %ymm3 > xmm3")
    (spot
      (vec 32 mem forms.vmovdqu-store 3 4 no-reg 0 8)
      "vmovdqu %ymm3, 8(%rsp) >")
    (spot
      (vec 32 mem forms.vpmaskmovq-load 3 4 no-reg 16 8)
      "vpmaskmovq 8(%rsp), %ymm2, %ymm3 > xmm3")
    (spot
      (vec 32 mem forms.vpmaskmovq-store 3 4 no-reg 16 8)
      "vpmaskmovq %ymm3, %ymm2, 8(%rsp) >")
    ;; Merging reads the old value, zeroing and compares do not.
    (spot
      (vec 64 reg forms.vpaddq-z 3 2 1 0 0)
      "vpaddq %zmm1, %zmm2, %zmm3 > xmm3")
    (spot
      (vec 66 reg forms.vpaddq-z 3 2 1 0 0)
      "vpaddq %zmm1, %zmm2, %zmm3{%k2} > xmm3")
    (spot
      (vec 74 reg forms.vpaddq-z 3 2 1 0 0)
      "vpaddq %zmm1, %zmm2, %zmm3{%k2}{z} > xmm3")
    (spot
      (vec 66 reg forms.vpxord-z 3 2 2 0 0)
      "vpxord %zmm2, %zmm2, %zmm3{%k2} > xmm3")
    (spot
      (vec 66 reg forms.vpcmpq-z 3 2 1 0 1)
      "vpcmpq $1, %zmm1, %zmm2, %k3{%k2} > k3")
    (spot
      (vec 74 mem forms.vmovdqu64-z-load 3 4 no-reg 0 8)
      "vmovdqu64 8(%rsp), %zmm3{%k2}{z} > xmm3")
    (spot
      (vec 66 mem forms.vmovdqu64-z-store 3 4 no-reg 0 8)
      "vmovdqu64 %zmm3, 8(%rsp){%k2} >")
    (spot (vec 64 reg forms.kandq 3 2 1 0 0) "kandq %k1, %k2, %k3 > k3")
    (spot (vec 64 reg forms.kandnb 2 2 1 0 0) "kandnb %k1, %k2, %k2 > k2")
    (spot (vec 64 reg forms.kmovw-gk 3 2 0 0 0) "kmovw %edx, %k3 > k3")
    (spot (vec 64 reg forms.kmovq-kg 3 2 0 0 0) "kmovq %k2, %rbx > %rbx")
    (spot (vec 64 reg forms.kmovq-kk 3 2 0 0 0) "kmovq %k2, %k3 > k3")
    (spot (vec 64 mem forms.kmovq-kk 3 4 no-reg 0 8) "kmovq 8(%rsp), %k3 > k3")
    (spot (vec 64 mem forms.kmovq-store 3 4 no-reg 0 8) "kmovq %k3, 8(%rsp) >")
    (spot (vec 64 reg forms.knotb 3 2 0 0 0) "knotb %k2, %k3 > k3")
    (spot (vec 64 reg forms.knotw 3 2 0 0 0) "knotw %k2, %k3 > k3")
    (spot (vec 32 reg forms.vpxor 3 2 0 0 0) "vpxor %ymm0, %ymm2, %ymm3 > xmm3")
    (spot
      (vec 64 reg forms.vpbroadcastq-z-g 3 2 0 0 0)
      "vpbroadcastq %rdx, %zmm3 > xmm3")))