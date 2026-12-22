;; The effects table of typed MIR instructions: total over opcodes, sub-ops and
;; vector rows, consistent with the older partial lists, right on the
;; instructions with implicit operands.
(import compiler_abi as abi)
(import compiler_backend_program_data as be_data)
(import compiler_x64_encode_vector_forms as forms)
(import compiler_x64_mir_effects as fx)
(import compiler_x64_mir_object as mo)
(import compiler_x64_mir_print as mir_print)
(import stdlib.iterator)
(import stdlib.str_cat_runtime as str_cat)
(import stdlib.string)
(import stdlib.test)
(import stdlib.text_buf)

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
        (or (= (cast ins.cc : i64) 3) (< (cast ins.src1 : i64) 16)))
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
        (= op layout)))))

(define (reg-bit [r : i64]) : i64
  (if (and (>= r 0) (< r 16))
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

(define (spell-rw [bits : i64]) : String
  (cond [(= bits 1) "r"] [(= bits 2) "w"] [(= bits 3) "rw"] [else "address"]))

;; `reads > writes`, then the flags, memory, copy and upper halves if any.
(define (spell [e : (& fx.MirEffects)]) : String
  (let
    [out : String
      (spell-regs
        (spell-regs (spell-regs "" "" e.gp-r) "xmm" e.xmm-r)
        "k"
        e.k-r)]
    (set! out (str_cat.str-cat out " >"))
    (set!
      out
      (spell-regs
        (spell-regs (spell-regs out "" e.gp-w) "xmm" e.xmm-w)
        "k"
        e.k-w))
    (when
      (!= e.flags 0)
      (set! out (str_cat.str-cat out " flags:" (spell-rw e.flags))))
    (when
      (!= e.mem 0)
      (set! out (str_cat.str-cat out " mem:" (spell-rw e.mem))))
    (when
      (!= e.mem-bytes 0)
      (set! out (str_cat.str-cat out " " (string.int->string e.mem-bytes))))
    (when (!= e.copy 0) (set! out (str_cat.str-cat out " copy")))
    (when
      (!= e.xmm-hi-w 0)
      (set! out (spell-regs (str_cat.str-cat out " upper") "ymm" e.xmm-hi-w)))
    out))

(define (spot [ins : mo.MirInstr] [expected : String]) : unit
  (let
    [e : fx.MirEffects (fx.mir-instr-effects (& ins))]
    [text : String (mir_print.mir-instr-format-placeholder (& ins))]
    (test.assert-true
      (emits? (& ins))
      (str_cat.str-cat "encodes: " (string.copy (& expected))))
    (test.assert-string-eq
      (str_cat.str-cat text " |" (spell (& e)))
      expected
      "row")))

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
    [(= op mo.mir-op-sys) 5]
    [(= op mo.mir-op-fp) mo.mir-fp-subop-count]
    [else 1]))

(define (in-range? [e : (& fx.MirEffects)]) : bool
  (and
    (= (bit-and (bit-or e.gp-r e.gp-w) -65536) 0)
    (= (bit-and (bit-or e.xmm-r e.xmm-w) -65536) 0)
    (= (bit-and (bit-or e.k-r e.k-w) -256) 0)
    (>= e.flags 0)
    (<= e.flags 3)
    (>= e.mem 0)
    (<= e.mem fx.address)
    ;; A size with every access and every copy, and only then.
    (=
      (!= e.mem-bytes 0)
      (or (= e.copy 1) (and (!= e.mem 0) (!= e.mem fx.address))))))

(test
  x64-mir-effects-row-for-every-opcode-and-sub-op
  ;; None panics, and each is seen in a form the encoder takes, but for the
  ;; `imul` it has only as opcode 27 and the vector sub-ops 62/17 and 62/18,
  ;; whose rows have their own test.
  (let
    [missing : String ""]
    (for [op (iterator.range 0 mo.mir-op-count)]
      (for [cc (iterator.range 0 (sub-ops op))]
        (let
          [seen? : bool false]
          (for [w (array (cast 1 : i64) 2 4 8 16)]
            (for [flags (iterator.range 0 17)]
              (let
                [ins : mo.MirInstr (mk op w cc 1 2 3 0 flags 1)]
                (when
                  (and
                    (emits? (& ins))
                    (or
                      (!= op mo.mir-op-fp)
                      (< cc mo.mir-fp-vec)
                      (= cc mo.mir-fp-vzeroupper)))
                  (set! seen? true)
                  (test.assert-true
                    (in-range? (& (fx.mir-instr-effects (& ins))))
                    (str_cat.str-cat "opcode " (string.int->string op)))))))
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
    (test.assert-string-eq
      missing
      "9/6 10/6 28/6 52/6 53/6 62/17 62/18 "
      "sub-ops without a form")))

;; The operand class the chosen signature of vector instruction `ins` gives its
;; result, or ' ' when it has none (it only sets flags or stores).
(define (vec-result-class [ins : (& mo.MirInstr)]) : char
  (let
    [form (& (array-ref forms.vector-forms (mo.mir-vec-row ins)))]
    [sig : mo.MirVecSignature
      (mo.mir-vec-signature
        form
        (cast ins.width : i64)
        (= (cast ins.cc : i64) mo.mir-fp-vec-mem))]
    (if (any? [name
      (array
        "comiss"
        "ucomiss"
        "ucomisd"
        "vmaskmovdqu"
        "kortestb"
        "kortestw"
        "kortestd"
        "kortestq"
        "ktestb"
        "ktestw"
        "ktestd"
        "ktestq")]
      (string.eq (& form.name) (& name)))
      ' '
      (string.string-ref (& form.signatures) (- (+ sig.start sig.count) 1)))))

(define (vec? [ins : (& mo.MirInstr)]) : bool
  (and
    (= (cast ins.op : i64) mo.mir-op-fp)
    (or
      (= (cast ins.cc : i64) mo.mir-fp-vec)
      (= (cast ins.cc : i64) mo.mir-fp-vec-mem))))

;; The registers `mir-instr-written-reg` does not name, or names wrongly.
(define (gp-difference [ins : (& mo.MirInstr)]) : i64
  (let
    [op : i64 (cast ins.op : i64)]
    [cc : i64 (cast ins.cc : i64)]
    [d : i64 (cast ins.dst : i64)]
    (cond
      ;; %rsp, which no caller asks for: every one keeps it apart.
      [(or (= op mo.mir-op-push-r) (= op mo.mir-op-ret) (= op mo.mir-op-leave))
        0x0010]
      [(= op mo.mir-op-pop-r) (bit-xor (reg-bit d) (bit-or (reg-bit d) 0x0010))]
      ;; It trusts `dst`, which the encoder ignores, to be %rax and %rdx.
      [(= op mo.mir-op-muldiv) (bit-xor (reg-bit d) 5)]
      [(= op mo.mir-op-cxt) (bit-xor (reg-bit d) 4)]
      ;; More than one register: callers add these by hand, as
      ;; `mir-fn-builder-clobber-gp-in` does.
      [(= op mo.mir-op-rep-stosq) 0x0082]
      [(= op mo.mir-op-sys)
        (cond
          [(= cc 0) 0x0803]
          [(= cc 1) 0x000f]
          [(= cc 2) 0x0005]
          [(= cc 3) 0]
          [else
            (bit-or
              (bit-or 0x0800 (shr (bit-and (cast ins.flags : i64) 4) 2))
              (reg-bit (cast ins.src1 : i64)))])]
      ;; Finding: a vector instruction with a general result (`vmovq`,
      ;; `kmovw`, `vpextrq`, `vpmovmskb`, `cvttsd2si`) has none there.
      [(vec? ins)
        (let
          [class : char (vec-result-class ins)]
          (if (or (= class 'd') (= class 'q'))
            (reg-bit d)
            0))]
      [else 0])))

;; The same for `mir-instr-written-xmm`. Finding: it takes `dst` for a written
;; vector register when the row's last signature has a general result and when
;; there is no result (`ucomisd`, `vmaskmovdqu`).
(define (xmm-difference [ins : (& mo.MirInstr)]) : i64
  (if (vec? ins)
    (let
      [class : char (vec-result-class ins)]
      [old? : bool (mo.mir-vec-writes-vector? ins)]
      [new? : bool (or (= class 'x') (= class 'y') (= class 'z'))]
      (if (= old? new?)
        0
        (reg-bit (cast ins.dst : i64))))
    0))

;; "" or how the writes of `ins` differ from the older functions unexplained.
(define (compare-writes [ins : (& mo.MirInstr)]) : String
  (let
    [e : fx.MirEffects (fx.mir-instr-effects ins)]
    [old-gp : i64 (reg-bit (mo.mir-instr-written-reg (deref ins)))]
    [old-xmm : i64 (reg-bit (mo.mir-instr-written-xmm (deref ins)))]
    (if (and
      (=
        (fx.mir-instr-writes ins)
        (bit-or e.gp-w (bit-or (shl e.xmm-w 16) (shl e.k-w 32))))
      (= (bit-xor e.gp-w old-gp) (gp-difference ins))
      (= (bit-xor e.xmm-w old-xmm) (xmm-difference ins)))
      ""
      (str_cat.str-cat
        "opcode "
        (string.int->string (cast ins.op : i64))
        " "
        (mir_print.mir-instr-format-placeholder ins)
        " |"
        (spell (& e))
        "\n"))))

(test
  x64-mir-effects-writes-agree-over-encoder-sweep
  ;; The operand shapes of `x64-mir-direct-encoder-matches-text-encoder` and
  ;; `x64-mir-fp-all-subops-match-text-encoder`, where they encode.
  (let
    [regs : (Array (Array i64 3) 12)
      (array
        (array 0 1 2)
        (array 4 5 6)
        (array 7 12 13)
        (array 8 4 5)
        (array 13 0 12)
        (array 15 7 255)
        (array 1 mo.mir-rip-reg 255)
        (array 255 mo.mir-rip-reg 9)
        (array 6 13 255)
        (array 12 4 255)
        (array 255 4 11)
        (array 6 6 6))]
    [compared : i64 0]
    [report : String ""]
    (for [op (iterator.range 0 mo.mir-op-count)]
      (for [cc (iterator.range 0 (sub-ops op))]
        (for [w (array (cast 1 : i64) 2 4 8)]
          (for [flags (iterator.range 0 17)]
            (for [r (iterator.range 0 12)]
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
                    (+= compared 1)
                    (when
                      (< (string.string-length (& report)) 2000)
                      (set!
                        report
                        (str_cat.str-cat report (compare-writes (& ins)))))))))))))
    (test.assert-string-eq report "" "unexplained differences")
    (test.assert-true (> compared 10000) "compared")))

(test
  x64-mir-effects-vector-rows
  ;; Every row at every width and mask the encoder takes: its effects are in
  ;; range, its writes agree, and each register it names is one of its operands
  ;; (all different here).
  (let
    [compared : i64 0]
    [report : String ""]
    [wrong : String ""]
    (for [row (iterator.range 0 rows)]
      (for [w (array (cast 16 : i64) 32 64 65 72 79)]
        (for [cc (array mo.mir-fp-vec mo.mir-fp-vec-mem)]
          (let
            [ins : mo.MirInstr (vec w cc row 5 6 3 34 4)]
            (when
              (emits? (& ins))
              (+= compared 1)
              (let
                [e : fx.MirEffects (fx.mir-instr-effects (& ins))]
                [name : String
                  (string.copy (& (array-ref forms.vector-forms row).name))]
                (test.assert-true (in-range? (& e)) (string.copy (& name)))
                (test.assert-i64-eq
                  (bit-and
                    (bit-or e.gp-r (bit-or e.gp-w (bit-or e.xmm-r e.xmm-w)))
                    (bit-not 0x00f8))
                  0
                  (string.copy (& name)))
                (when
                  (!= (xmm-difference (& ins)) 0)
                  (set! wrong (note wrong (& name))))
                (set! report (str_cat.str-cat report (compare-writes (& ins))))))))))
    (test.assert-string-eq report "" "unexplained differences")
    ;; The rows `mir-instr-written-xmm` gets wrong.
    (test.assert-string-eq
      wrong
      (str_cat.str-cat
        "comiss cvttsd2si cvttsd2sil cvttsd2siq cvttss2si cvttss2sil "
        "cvttss2siq kmovb kmovd kmovq kmovw movd movmskpd movmskps movq "
        "pextrw pmovmskb ucomisd ucomiss vmaskmovdqu vmovd vmovq vpextrd "
        "vpextrq vpmovmskb ")
      "written-xmm")
    (test.assert-true (> compared 1000) "compared")))

(test
  x64-mir-effects-fp-register-files-agree
  ;; `mir-fp-dst-gp?`, `mir-fp-src1-gp?` and `mir-fp-src2-gp?` against the
  ;; general registers the table names. Findings: `dst` of a vector instruction
  ;; with a general result, and `src1` of one whose general source is not in
  ;; the first place of its row's first signature.
  (let
    [dst-only : String ""]
    [src-only : String ""]
    (for [cc (iterator.range 0 mo.mir-fp-subop-count)]
      (for [row (iterator.range 0 rows)]
        (for [w (array (cast 4 : i64) 8 16 32 64)]
          (let
            [ins : mo.MirInstr (vec w cc row 5 6 3 0 4)]
            (when
              (and (emits? (& ins)) (or (vec? (& ins)) (< row 32)))
              (let
                [e : fx.MirEffects (fx.mir-instr-effects (& ins))]
                [gp : i64 (bit-or e.gp-r e.gp-w)]
                [dst? : bool (!= (bit-and gp 0x20) 0)]
                [src1? : bool (!= (bit-and gp 0x40) 0)]
                [src2? : bool (!= (bit-and gp 0x08) 0)]
                [name : String
                  (if (vec? (& ins))
                    (string.copy (& (array-ref forms.vector-forms row).name))
                    (str_cat.str-cat "sub-op " (string.int->string cc)))]
                (when
                  (!= dst? (mo.mir-fp-dst-gp? ins))
                  (set! dst-only (note dst-only (& name))))
                (when
                  (!= src1? (mo.mir-fp-src1-gp? ins))
                  (set! src-only (note src-only (& name))))
                (test.assert-bool-eq src2? (mo.mir-fp-src2-gp? ins) name)))))))
    (test.assert-string-eq
      dst-only
      (str_cat.str-cat
        "cvttsd2si cvttsd2sil cvttsd2siq cvttss2si cvttss2sil cvttss2siq "
        "kmovb kmovd kmovq kmovw movd movmskpd movmskps movq pextrw pmovmskb "
        "vmovd vmovq vpextrd vpextrq vpmovmskb ")
      "dst")
    (test.assert-string-eq src-only "cvtsi2sdq cvtsi2ssq pinsrw " "src1")))

;; `names` with `name` after it, unless that is its last one already.
(define (note [names : String] [name : (& str)]) : String
  (let
    [more : String (str_cat.str-cat name " ")]
    [at : i64
      (- (string.string-length (& names)) (string.string-length (& more)))]
    (if (and (>= at 0) (string.is-string-prefix-at (& names) (& more) at))
      names
      (str_cat.str-cat names more))))

(test
  x64-mir-effects-vex-memory-sizes-match-evex-rows
  ;; The table derives the memory size of a VEX instruction, but the row of its
  ;; EVEX form states it, for a compressed displacement: the same when it does
  ;; not grow with the vector, else twice the 32-byte one.
  (let
    [compared : i64 0]
    (for [row (iterator.range 0 (- rows 1))]
      (let
        [form (& (array-ref forms.vector-forms row))]
        [x : mo.MirInstr (vec 16 mo.mir-fp-vec-mem row 5 6 3 32 4)]
        [y : mo.MirInstr (vec 32 mo.mir-fp-vec-mem row 5 6 3 32 4)]
        (when
          (and (emits? (& x)) (emits? (& y)))
          (for [other (iterator.range (+ row 1) (min-i64 rows (+ row 8)))]
            (let
              [z : mo.MirInstr (vec 64 mo.mir-fp-vec-mem other 5 6 3 32 4)]
              [zform (& (array-ref forms.vector-forms other))]
              (when
                (and
                  (emits? (& z))
                  (string.eq (& form.name) (& zform.name))
                  (= form.opcode zform.opcode))
                (let
                  [a : i64 (fx.mir-instr-effects (& x)).mem-bytes]
                  [b : i64 (fx.mir-instr-effects (& y)).mem-bytes]
                  (+= compared 1)
                  (test.assert-i64-eq
                    (if (= a b)
                      b
                      (* 2 b))
                    (fx.mir-instr-effects (& z)).mem-bytes
                    (string.copy (& form.name))))))))))
    (test.assert-true (> compared 50) "compared")))

(define (min-i64 [a : i64] [b : i64]) : i64
  (if (< a b)
    a
    b))

(test
  x64-mir-effects-match-clobber-scan
  ;; Against `mir-fn-builder-clobber-gp-in`, %rsp apart, for the instructions
  ;; that write more than `mir-instr-written-reg` names: every sub-op, `flags`
  ;; and register (in `src1`, or an atomic's `dst`); the other `dst`s as lowering
  ;; sets them.
  (for [op
    (array
      mo.mir-op-muldiv
      mo.mir-op-cxt
      mo.mir-op-sys
      mo.mir-op-rep-stosq
      mo.mir-op-atomic
      mo.mir-op-push-r
      mo.mir-op-pop-r
      mo.mir-op-leave)]
    (for [cc (iterator.range 0 (sub-ops op))]
      (for [flags (iterator.range 0 256)]
        (for [reg (iterator.range 0 16)]
          (let
            [d : i64
              (cond
                [(= op mo.mir-op-cxt) 2]
                [(or (= op mo.mir-op-atomic) (= op mo.mir-op-pop-r)) reg]
                [else 0])]
            [ins : mo.MirInstr (mk op 8 cc d reg no-reg 0 flags 0)]
            [b (mo.mir-fn-builder-new)]
            (mo.mir-fn-builder-push-instr!
              (&mut b)
              op
              8
              cc
              d
              reg
              no-reg
              0
              flags
              0)
            (test.assert-i64-eq
              (bit-and (fx.mir-instr-writes (& ins)) (bit-not 16))
              (bit-and (mo.mir-fn-builder-clobber-gp (& b)) (bit-not 16))
              (string.int->string op))))))))

(test
  x64-mir-effects-arena-access-in-shared-object
  ;; The rewrite of the finished assembly borrows %rax for the store, which the
  ;; instruction does not name; the load needs only its own %rax.
  (for [arena
    (array
      (mk mo.mir-op-sys 8 3 0 0 0 0 4 0)
      (mk mo.mir-op-sys 8 4 0 7 0 0 4 0))]
    (match (be_data.compiler-backend-shared-object-assembly
      (str_cat.str-cat
        "    .text\nf:\n    "
        (mir_print.mir-instr-format-placeholder (& arena))
        "\n"))
      [(Ok text)
        (test.assert-true
          (string.contains (& (text_buf.render text)) "@gottpoff(%rip), %rax")
          "through %rax")]
      [(Err _) (test.assert-true false "rewritten")])
    (test.assert-i64-eq
      (bit-and (fx.mir-instr-writes (& arena)) 1)
      1
      "writes %rax")))

(test
  x64-mir-effects-spot-general-rows
  (let
    [xor : i64 mo.mir-alu-xor]
    [sbb : i64 mo.mir-alu-sbb]
    ;; Moves: `movl` copies four bytes, extensions are none.
    (spot
      (mk mo.mir-op-mov-rr 8 0 0 3 0 0 0 0)
      "movq %rbx, %rax | %rbx > %rax 8 copy")
    (spot
      (mk mo.mir-op-mov-rr 4 0 0 3 0 0 0 0)
      "movl %ebx, %eax | %rbx > %rax 4 copy")
    (spot
      (mk mo.mir-op-mov-zx 1 0 0 3 0 0 0 0)
      "movzbl %bl, %eax | %rbx > %rax")
    (spot
      (mk mo.mir-op-load 4 0 0 4 no-reg 0 0 8)
      "movl 8(%rsp), %eax | %rsp > %rax mem:r 4 copy")
    (spot
      (mk mo.mir-op-load 4 0 0 4 no-reg 0 1 8)
      "movslq 8(%rsp), %rax | %rsp > %rax mem:r 4")
    (spot
      (mk mo.mir-op-store-r 8 0 9 4 3 3 0 8)
      "movq %rbx, 8(%rsp,%r9,8) | %rbx %rsp %r9 > mem:w 8 copy")
    (spot
      (mk mo.mir-op-store-i 8 0 9 4 0 3 0 1)
      "movq $1, (%rsp,%r9,8) | %rsp %r9 > mem:w 8")
    (spot
      (mk mo.mir-op-lea-idx 8 0 0 3 9 3 0 8)
      "leaq 8(%rbx,%r9,8), %rax | %rbx %r9 > %rax mem:address")
    (spot
      (mk mo.mir-op-load 8 0 0 mo.mir-rip-reg no-reg 0 0 0x100000000)
      "movq sym(%rip), %rax | > %rax mem:r 8 copy")
    ;; Zero idioms; `mov $0` is one.
    (spot
      (mk mo.mir-op-mov-ri 8 0 3 0 0 0 0 0)
      "xorl %ebx, %ebx | > %rbx flags:w")
    (spot (mk mo.mir-op-mov-ri 8 0 3 0 0 0 1 0) "movl $0, %ebx | > %rbx")
    (spot
      (mk mo.mir-op-alu-rr 4 xor 3 3 0 0 0 0)
      "xorl %ebx, %ebx | > %rbx flags:w")
    (spot
      (mk mo.mir-op-alu-rr 4 xor 3 9 0 0 0 0)
      "xorl %r9d, %ebx | %rbx %r9 > %rbx flags:w")
    (spot
      (mk mo.mir-op-alu-rr 8 mo.mir-alu-and 3 3 0 0 0 0)
      "andq %rbx, %rbx | %rbx > %rbx flags:w")
    (spot
      (mk mo.mir-op-alu-rr 8 sbb 3 3 0 0 0 0)
      "sbbq %rbx, %rbx | > %rbx flags:rw")
    (spot
      (mk mo.mir-op-alu-ri 8 mo.mir-alu-adc 2 0 0 0 0 0)
      "adcq $0, %rdx | %rdx > %rdx flags:rw")
    (spot
      (mk mo.mir-op-alu-mr 4 mo.mir-alu-add 0 7 1 2 0 8)
      "addl %eax, 8(%rdi,%rcx,4) | %rax %rcx %rdi > flags:w mem:rw 4")
    (spot
      (mk mo.mir-op-alu-mi 4 mo.mir-alu-add 0 7 1 2 0 8)
      "addl $8, (%rdi,%rcx,4) | %rcx %rdi > flags:w mem:rw 4")
    ;; Flags and partial writes.
    (spot (mk mo.mir-op-setcc 1 4 3 0 0 0 0 0) "sete %bl | > %rbx flags:r")
    (spot
      (mk mo.mir-op-cmovcc 8 4 3 9 0 0 0 0)
      "cmove %r9, %rbx | %rbx %r9 > %rbx flags:r")
    (spot (mk mo.mir-op-not 8 0 3 0 0 0 0 0) "notq %rbx | %rbx > %rbx")
    (spot
      (mk mo.mir-op-cmp-mr 4 1 0 7 1 2 0 8)
      "cmpl 8(%rdi,%rcx,4), %eax | %rax %rcx %rdi > flags:w mem:r 4")
    (spot
      (mk mo.mir-op-test-mi 1 0 1 7 0 2 0 8)
      "testb $8, (%rdi,%rcx,4) | %rcx %rdi > flags:w mem:r 1")
    (spot
      (mk mo.mir-op-bt 8 0 3 no-reg 0 0 0 5)
      "btq $5, %rbx | %rbx > flags:w")
    ;; Implicit operands.
    (spot
      (mk mo.mir-op-shift-cl 8 0 3 0 0 0 0 0)
      "shlq %cl, %rbx | %rcx %rbx > %rbx flags:w")
    (spot
      (mk mo.mir-op-muldiv 8 0 0 3 0 0 0 0)
      "mulq %rbx | %rax %rbx > %rax %rdx flags:w")
    (spot
      (mk mo.mir-op-muldiv 4 3 0 3 0 0 0 0)
      "idivl %ebx | %rax %rdx %rbx > %rax %rdx flags:w")
    (spot (mk mo.mir-op-cxt 8 0 2 0 0 0 0 0) "cqto | %rax > %rdx")
    (spot
      (mk mo.mir-op-atomic 8 0 2 7 no-reg 0 0 0)
      "xchgq %rdx, (%rdi) | %rdx %rdi > %rdx mem:rw 8")
    (spot
      (mk mo.mir-op-atomic 8 1 2 7 no-reg 0 0 0)
      "lock addq %rdx, (%rdi) | %rdx %rdi > flags:w mem:rw 8")
    (spot
      (mk mo.mir-op-atomic 4 2 2 7 no-reg 0 0 0)
      "lock xaddl %edx, (%rdi) | %rdx %rdi > %rdx flags:w mem:rw 4")
    (spot
      (mk mo.mir-op-atomic 8 3 2 7 no-reg 0 0 0)
      "lock cmpxchgq %rdx, (%rdi) | %rax %rdx %rdi > %rax flags:w mem:rw 8")
    (spot
      (mk mo.mir-op-rep-stosq 0 0 0 0 0 0 0 0)
      "rep stosq | %rax %rcx %rdi > %rcx %rdi mem:w -1")
    (spot
      (mk mo.mir-op-sys 0 0 0 0 0 0 0 0)
      "syscall | %rax %rdx %rsi %rdi %r8 %r9 %r10 > %rax %rcx %r11 flags:w")
    (spot
      (mk mo.mir-op-sys 0 1 0 0 0 0 0 0)
      "cpuid | %rax %rcx > %rax %rcx %rdx %rbx")
    (spot (mk mo.mir-op-sys 0 2 0 0 0 0 0 0) "xgetbv | %rcx > %rax %rdx")
    (spot
      (mk mo.mir-op-sys 8 4 0 7 0 0 0 0)
      "leaq .L_tl_null_arena(%rip), %r11\n    testq %rdi, %rdi\n    cmovzq %r11, %rdi\n    movq %rdi, %fs:tl_current_arena@tpoff | %rdi > %rdi %r11 flags:w mem:w 8")
    (spot
      (mk mo.mir-op-sys 8 4 0 7 0 0 4 0)
      "leaq .L_tl_null_arena(%rip), %r11\n    testq %rdi, %rdi\n    cmovzq %r11, %rdi\n    movq %rdi, %fs:tl_current_arena@tpoff | %rdi > %rax %rdi %r11 flags:w mem:w 8")
    (spot
      (mk mo.mir-op-push-r 8 0 0 3 0 0 0 0)
      "pushq %rbx | %rbx %rsp > %rsp mem:w 8 copy")
    (spot
      (mk mo.mir-op-pop-r 8 0 3 0 0 0 0 0)
      "popq %rbx | %rsp > %rbx %rsp mem:r 8 copy")
    (spot
      (mk mo.mir-op-leave 8 0 0 0 0 0 0 0)
      "leave | %rbp > %rsp %rbp mem:r 8")
    (spot (mk mo.mir-op-call-r 8 0 0 3 0 0 0 0) "call *%rbx | %rbx %rsp >")
    (spot
      (mk mo.mir-op-call-m 8 0 0 3 1 3 0 8)
      "call *8(%rbx,%rcx,8) | %rcx %rbx %rsp > mem:r 8")
    (spot (mk mo.mir-op-ret 0 0 0 0 0 0 0 0) "ret | %rsp > %rsp mem:r 8")))

(test
  x64-mir-effects-spot-vector-rows
  (let
    [fp : i64 mo.mir-op-fp]
    [reg : i64 mo.mir-fp-vec]
    [mem : i64 mo.mir-fp-vec-mem]
    (spot
      (mk mo.mir-op-xorps-zero 16 0 3 0 0 0 0 0)
      "xorps %xmm3, %xmm3 | > xmm3")
    (spot
      (mk fp 8 mo.mir-fp-load 3 4 no-reg 0 0 8)
      "movsd 8(%rsp), %xmm3 | %rsp > xmm3 mem:r 8 copy")
    (spot
      (mk fp 4 mo.mir-fp-store 9 4 3 3 2 8)
      "movups %xmm3, 8(%rsp,%r9,8) | %rsp %r9 xmm3 > mem:w 16 copy")
    (spot
      (mk fp 4 mo.mir-fp-mov 3 2 0 0 0 0)
      "movaps %xmm2, %xmm3 | xmm2 > xmm3 16 copy")
    (spot
      (mk fp 4 mo.mir-fp-mov 3 2 0 0 1 0)
      "movss %xmm2, %xmm3 | xmm2 > xmm3 4 copy")
    (spot
      (mk fp 8 mo.mir-fp-arith 3 2 0 0 1 0)
      "subsd %xmm2, %xmm3 | xmm2 xmm3 > xmm3")
    (spot
      (mk fp 8 mo.mir-fp-arith 3 3 0 0 1 0)
      "subsd %xmm3, %xmm3 | xmm3 > xmm3")
    (spot
      (mk fp 8 mo.mir-fp-sqrt 3 2 0 0 0 0)
      "sqrtsd %xmm2, %xmm3 | xmm2 > xmm3")
    (spot
      (mk fp 8 mo.mir-fp-neg 3 mo.mir-rip-reg no-reg 0 0 0x100000000)
      "xorpd sym(%rip), %xmm3 | xmm3 > xmm3 mem:r 16")
    (spot
      (mk fp 8 mo.mir-fp-cmp 3 2 0 0 0 0)
      "ucomisd %xmm2, %xmm3 | xmm2 xmm3 > flags:w")
    ;; The width is the result's.
    (spot
      (mk fp 4 mo.mir-fp-cvt-ff 3 4 no-reg 0 1 8)
      "cvtsd2ss 8(%rsp), %xmm3 | %rsp > xmm3 mem:r 8")
    (spot
      (mk fp 8 mo.mir-fp-cvt-i2f 3 4 no-reg 0 2 8)
      "cvtsi2sdl 8(%rsp), %xmm3 | %rsp > xmm3 mem:r 4")
    (spot
      (mk fp 8 mo.mir-fp-cvt-i2f 3 2 0 0 1 0)
      "cvtsi2sdq %rdx, %xmm3 | %rdx > xmm3")
    (spot
      (mk fp 8 mo.mir-fp-cvt-f2i 3 2 0 0 0 0)
      "cvttsd2siq %xmm2, %rbx | xmm2 > %rbx")
    (spot
      (mk fp 8 mo.mir-fp-g2x 3 2 0 0 0 0)
      "movq %rdx, %xmm3 | %rdx > xmm3 8 copy")
    (spot
      (mk fp 8 mo.mir-fp-x2g 3 2 0 0 0 0)
      "movq %xmm2, %rbx | xmm2 > %rbx 8 copy")
    (spot
      (mk fp 4 mo.mir-fp-x2g 3 2 0 0 2 0)
      "pmovmskb %xmm2, %ebx | xmm2 > %rbx")
    (spot (mk fp 8 mo.mir-fp-logic 3 3 0 0 0 0) "xorpd %xmm3, %xmm3 | > xmm3")
    (spot
      (mk fp 8 mo.mir-fp-logic 3 3 0 0 1 0)
      "andpd %xmm3, %xmm3 | xmm3 > xmm3")
    (spot
      (mk fp 8 mo.mir-fp-bsr 3 2 0 0 0 0)
      "bsrq %rdx, %rbx | %rdx > %rbx flags:w")
    (spot
      (mk fp 8 mo.mir-fp-bts-ri 3 0 0 0 0 63)
      "btsq $63, %rbx | %rbx > %rbx flags:w")
    (spot
      (mk fp 0 mo.mir-fp-vzeroupper 0 0 0 0 0 0)
      "vzeroupper | > upper ymm0 ymm1 ymm2 ymm3 ymm4 ymm5 ymm6 ymm7 ymm8 ymm9 ymm10 ymm11 ymm12 ymm13 ymm14 ymm15")
    ;; Legacy two-operand and VEX three-operand forms, zero idioms.
    (spot
      (vec 16 reg forms.paddq 3 2 0 0 0)
      "paddq %xmm2, %xmm3 | xmm2 xmm3 > xmm3")
    (spot
      (vec 16 reg forms.pshufd 3 2 0 0 238)
      "pshufd $238, %xmm2, %xmm3 | xmm2 > xmm3")
    (spot
      (vec 16 reg forms.psrlq-i 3 0 0 0 32)
      "psrlq $32, %xmm3 | xmm3 > xmm3")
    (spot (vec 16 reg forms.pxor 3 3 0 0 0) "pxor %xmm3, %xmm3 | > xmm3")
    (spot (vec 16 reg forms.pcmpeqd 3 3 0 0 0) "pcmpeqd %xmm3, %xmm3 | > xmm3")
    (spot (vec 16 reg forms.subps 3 3 0 0 0) "subps %xmm3, %xmm3 | xmm3 > xmm3")
    (spot
      (vec 32 reg forms.vpaddq 3 2 1 0 0)
      "vpaddq %ymm1, %ymm2, %ymm3 | xmm1 xmm2 > xmm3")
    (spot
      (vec 32 reg forms.vpxor 3 2 2 0 0)
      "vpxor %ymm2, %ymm2, %ymm3 | > xmm3")
    (spot
      (vec 32 reg forms.vpcmpeqd 3 2 2 0 0)
      "vpcmpeqd %ymm2, %ymm2, %ymm3 | > xmm3")
    (spot
      (vec 32 reg forms.vpsrlq-i 3 2 0 0 32)
      "vpsrlq $32, %ymm2, %ymm3 | xmm2 > xmm3")
    (spot
      (vec 32 reg forms.vblendvpd 3 2 1 0 4)
      "vblendvpd %ymm4, %ymm1, %ymm2, %ymm3 | xmm1 xmm2 xmm4 > xmm3")
    (spot
      (vec 32 reg forms.vmovdqu-load 3 2 0 0 0)
      "vmovdqu %ymm2, %ymm3 | xmm2 > xmm3 32 copy")
    (spot
      (vec 32 mem forms.vmovdqu-store 3 4 no-reg 0 8)
      "vmovdqu %ymm3, 8(%rsp) | %rsp xmm3 > mem:w 32 copy")
    (spot
      (vec 32 mem forms.vpmaskmovq-load 3 4 no-reg 16 8)
      "vpmaskmovq 8(%rsp), %ymm2, %ymm3 | %rsp xmm2 > xmm3 mem:r 32")
    (spot
      (vec 32 mem forms.vpmaskmovq-store 3 4 no-reg 16 8)
      "vpmaskmovq %ymm3, %ymm2, 8(%rsp) | %rsp xmm2 xmm3 > mem:rw 32")
    ;; Merging reads the old value, zeroing and compares do not.
    (spot
      (vec 64 reg forms.vpaddq-z 3 2 1 0 0)
      "vpaddq %zmm1, %zmm2, %zmm3 | xmm1 xmm2 > xmm3")
    (spot
      (vec 66 reg forms.vpaddq-z 3 2 1 0 0)
      "vpaddq %zmm1, %zmm2, %zmm3{%k2} | xmm1 xmm2 xmm3 k2 > xmm3")
    (spot
      (vec 74 reg forms.vpaddq-z 3 2 1 0 0)
      "vpaddq %zmm1, %zmm2, %zmm3{%k2}{z} | xmm1 xmm2 k2 > xmm3")
    (spot
      (vec 66 reg forms.vpxord-z 3 2 2 0 0)
      "vpxord %zmm2, %zmm2, %zmm3{%k2} | xmm3 k2 > xmm3")
    (spot
      (vec 66 reg forms.vpcmpq-z 3 2 1 0 1)
      "vpcmpq $1, %zmm1, %zmm2, %k3{%k2} | xmm1 xmm2 k2 > k3")
    (spot
      (vec 74 mem forms.vmovdqu64-z-load 3 4 no-reg 0 8)
      "vmovdqu64 8(%rsp), %zmm3{%k2}{z} | %rsp k2 > xmm3 mem:r 64")
    (spot
      (vec 66 mem forms.vmovdqu64-z-store 3 4 no-reg 0 8)
      "vmovdqu64 %zmm3, 8(%rsp){%k2} | %rsp xmm3 k2 > mem:rw 64")
    (spot (vec 64 reg forms.kandw 3 2 1 0 0) "kandw %k1, %k2, %k3 | k1 k2 > k3")
    (spot
      (vec 64 reg forms.kmovw-gk 3 2 0 0 0)
      "kmovw %edx, %k3 | %rdx > k3 2 copy")
    (spot
      (vec 64 reg forms.vpbroadcastq-z-g 3 2 0 0 0)
      "vpbroadcastq %rdx, %zmm3 | %rdx > xmm3")))