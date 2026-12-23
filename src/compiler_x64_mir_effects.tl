;; compiler_x64_mir_effects.tl - Which registers a typed x86-64 MIR instruction
;; uses and writes, from the bytes `mir-encode-instr!` emits and the x86 manual.
(import compiler_x64_encode_vector_forms as forms)
(import compiler_x64_mir_object as mo)
(import stdlib.iterator as it)
(import stdlib.string)

;; What an opcode does with registers, in hex digits from the right: 0 to 2 how
;; it uses the one that `src2`, `src1` and `dst` name (0 not, 1 reads it, 5 in
;; `src1` as the base of an address and in `dst` as its index, 2 writes it, 3
;; both, and 8 more for a vector register), 3 to 5 the implicit general registers
;; it reads, 6 to 8 those it writes, and 9, of an `fp` sub-op, the `flags` that
;; select its memory form.
(defstruct OpRow
  (op i64)
  (facts i64))

;; By opcode.
(define op-rows : (Array OpRow 63)
  (array
    (OpRow mo.mir-op-mov-rr 0x210)
    (OpRow mo.mir-op-mov-ri 0x200)
    (OpRow mo.mir-op-mov-zx 0x210)
    (OpRow mo.mir-op-mov-sx 0x210)
    (OpRow mo.mir-op-load 0x251)
    (OpRow mo.mir-op-store-r 0x551)
    (OpRow mo.mir-op-store-i 0x550)
    (OpRow mo.mir-op-lea-sym 0x200)
    (OpRow mo.mir-op-lea-idx 0x251)
    (OpRow mo.mir-op-alu-rr 0x310)
    (OpRow mo.mir-op-alu-ri 0x300)
    (OpRow mo.mir-op-imul-rr 0x310)
    (OpRow mo.mir-op-imul-ri 0x210)
    (OpRow mo.mir-op-shift-imm 0x300)
    (OpRow mo.mir-op-shift-cl 0x2300)
    (OpRow mo.mir-op-neg 0x300)
    (OpRow mo.mir-op-not 0x300)
    (OpRow mo.mir-op-cmp-rr 0x011)
    (OpRow mo.mir-op-cmp-ri 0x010)
    (OpRow mo.mir-op-test-rr 0x011)
    (OpRow mo.mir-op-test-ri 0x010)
    (OpRow mo.mir-op-setcc 0x200)
    (OpRow mo.mir-op-cmovcc 0x310)
    (OpRow mo.mir-op-jmp 0x000)
    (OpRow mo.mir-op-jcc 0x000)
    (OpRow mo.mir-op-ret 0x10010000)
    (OpRow mo.mir-op-load-sym 0x200)
    (OpRow mo.mir-op-alu-rm 0x351)
    (OpRow mo.mir-op-alu-rm-sym 0x300)
    (OpRow mo.mir-op-cmp-mr 0x151)
    (OpRow mo.mir-op-cmp-mi 0x051)
    (OpRow mo.mir-op-xorps-zero 0xa00)
    (OpRow mo.mir-op-store-xmm 0x559)
    (OpRow mo.mir-op-push-r 0x10010010)
    (OpRow mo.mir-op-pop-r 0x10010200)
    (OpRow mo.mir-op-leave 0x30020000)
    (OpRow mo.mir-op-call-sym 0x10000)
    (OpRow mo.mir-op-jmp-sym 0x000)
    (OpRow mo.mir-op-inc 0x300)
    (OpRow mo.mir-op-dec 0x300)
    (OpRow mo.mir-op-store-sym 0x001)
    (OpRow mo.mir-op-test-mi 0x550)
    (OpRow mo.mir-op-load-xmm 0xa51)
    (OpRow mo.mir-op-jmp-r 0x010)
    (OpRow mo.mir-op-label 0x000)
    (OpRow mo.mir-op-blk-label 0x000)
    (OpRow mo.mir-op-load-sym-idx 0x201)
    (OpRow mo.mir-op-muldiv 0x5001010)
    (OpRow mo.mir-op-cxt 0x4001000)
    (OpRow mo.mir-op-jcc-local 0x000)
    (OpRow mo.mir-op-local 0x000)
    (OpRow mo.mir-op-imul-rm-sym 0x300)
    (OpRow mo.mir-op-alu-mi 0x051)
    (OpRow mo.mir-op-alu-mr 0x151)
    (OpRow mo.mir-op-ud2 0x000)
    (OpRow mo.mir-op-call-helper 0x10000)
    (OpRow mo.mir-op-bt 0x110)
    (OpRow mo.mir-op-call-r 0x10010)
    (OpRow mo.mir-op-call-m 0x10051)
    (OpRow mo.mir-op-sys 0x000) ; `sys-rows`
    (OpRow mo.mir-op-rep-stosq 0x82083000) ; %rax %rcx %rdi; %rcx %rdi
    (OpRow mo.mir-op-atomic 0x000) ; `atomic-rows`
    (OpRow mo.mir-op-fp 0x000))) ; `fp-rows`

;; By `cc`.
(define sys-rows : (Array OpRow 5)
  (array
    (OpRow 0 0x8037c5000) ; syscall: %rax and arguments; %rax %rcx %r11
    (OpRow 1 0xf003000) ; cpuid
    (OpRow 2 0x5002000) ; xgetbv
    (OpRow 3 0x1000000) ; arena load
    (OpRow 4 0x800000010))) ; arena store: also `src1`
(define atomic-rows : (Array OpRow 4)
  (array
    (OpRow 0 0x351) ; xchg
    (OpRow 1 0x151) ; lock add
    (OpRow 2 0x351) ; lock xadd
    (OpRow 3 0x1001151))) ; lock cmpxchg

;; By `cc`, up to the vector ones: the register form, if there are two.
(define fp-rows : (Array OpRow 17)
  (array
    (OpRow mo.mir-fp-load 0xa51)
    (OpRow mo.mir-fp-store 0x559)
    (OpRow mo.mir-fp-mov 0xa90)
    (OpRow mo.mir-fp-arith 0x4000000b90)
    (OpRow mo.mir-fp-sqrt 0x1000000a90)
    (OpRow mo.mir-fp-neg 0xb51) ; `xorps` of a sign mask
    (OpRow mo.mir-fp-cmp 0x1000000990)
    (OpRow mo.mir-fp-cvt-ff 0x1000000a90)
    (OpRow mo.mir-fp-cvt-i2f 0x2000000a10)
    (OpRow mo.mir-fp-cvt-f2i 0x290)
    (OpRow mo.mir-fp-g2x 0xa10)
    (OpRow mo.mir-fp-x2g 0x290)
    (OpRow mo.mir-fp-logic 0xb90)
    (OpRow mo.mir-fp-minmax 0x2000000b90)
    (OpRow mo.mir-fp-cmps 0xb90)
    (OpRow mo.mir-fp-bsr 0x210) ; of zero undefined, not the old value
    (OpRow mo.mir-fp-bts-ri 0x300)))

(define (vec? [ins : (& mo.MirInstr)]) : bool
  (and
    (= (cast ins.op : i64) mo.mir-op-fp)
    (or
      (= (cast ins.cc : i64) mo.mir-fp-vec)
      (= (cast ins.cc : i64) mo.mir-fp-vec-mem))))

;; The facts of `ins`, which is no `vec?`.
(define (facts-of [ins : (& mo.MirInstr)]) : i64
  (let
    [op : i64 (cast ins.op : i64)]
    [cc : i64 (cast ins.cc : i64)]
    (cond
      [(or (< op mo.mir-op-sys) (= op mo.mir-op-rep-stosq))
        (array-ref op-rows op).facts]
      [(= op mo.mir-op-sys) (array-ref sys-rows cc).facts]
      [(= op mo.mir-op-atomic) (array-ref atomic-rows cc).facts]
      [(= cc mo.mir-fp-vzeroupper) 0]
      ;; With a memory source, the address is in `src1` and `src2`.
      [(!=
          (bit-and
            (cast ins.flags : i64)
            (digit (array-ref fp-rows cc).facts 9))
          0)
        (+ (shl (shr (array-ref fp-rows cc).facts 8) 8) 0x51)]
      [else (array-ref fp-rows cc).facts])))

;; The registers `ins` writes: a bit for each general register, from bit 16 on
;; for each vector register. Several passes ask about every instruction, so the
;; common ones take the first arm.
(define (mir-instr-writes [ins : (& mo.MirInstr)]) : i64
  (let
    [op : i64 (cast ins.op : i64)]
    (cond
      [(< op mo.mir-op-sys)
        (row-writes (array-ref op-rows op).facts (cast ins.dst : i64))]
      [(vec? ins) (vec-writes ins)]
      ;; The arena store replaces a null `src1`, and in a shared object finds
      ;; the variable by %rax (`compiler-backend-shared-object-tls-line`).
      [(and (= op mo.mir-op-sys) (= (cast ins.cc : i64) 4))
        (bit-or
          (row-writes (facts-of ins) (cast ins.dst : i64))
          (bit-or
            (shr (bit-and (cast ins.flags : i64) 4) 2)
            (field-bit 1 (cast ins.src1 : i64))))]
      [else (row-writes (facts-of ins) (cast ins.dst : i64))])))

;; The implicit registers and, if digit 2 has 2, `dst`: 16 further up if that
;; digit has 8.
(define (row-writes [facts : i64] [dst : i64]) : i64
  (let
    [role : i64 (shr facts 9)]
    (bit-or
      (bit-and (shr facts 24) 0xfff)
      (shl (bit-and role 1) (+ (bit-and dst 15) (* 4 (bit-and role 4)))))))

;; Register `reg` of a field used as `role`, if that reads it: none for an absent
;; one or %rip.
(define (field-bit [role : i64] [reg : i64]) : i64
  (if (or (= (bit-and role 1) 0) (> reg 15))
    0
    (shl 1 (+ reg (* 2 (bit-and role 8))))))

;; The registers `ins` reads or writes, as in `mir-instr-writes`.
(define (mir-instr-uses [ins : (& mo.MirInstr)]) : i64
  (if (vec? ins)
    (vec-uses ins)
    (bit-or (mir-instr-writes ins) (mir-instr-reads ins))))

;; The registers `ins`, no vector instruction, reads. The source of a zero idiom
;; is one. `dst` is none for a partial write, which keeps the rest of it: `setcc`,
;; `sqrts*`, `cvt*2s*`, `movss` and `movsd` between registers. So `setcc` cannot
;; join the leaf's `plain-op?` as it is.
(define (mir-instr-reads [ins : (& mo.MirInstr)]) : i64
  (let
    [facts : i64 (facts-of ins)]
    (bit-or
      ;; Only a divide takes the high half.
      (if (and
        (= (cast ins.op : i64) mo.mir-op-muldiv)
        (> (cast ins.cc : i64) 1))
        5
        (bit-and (shr facts 12) 0xfff))
      (bit-or
        (field-bit (digit facts 2) (cast ins.dst : i64))
        (bit-or
          (field-bit (digit facts 1) (cast ins.src1 : i64))
          (field-bit (digit facts 0) (cast ins.src2 : i64)))))))

(define (digit [facts : i64] [n : i64]) : i64
  (bit-and (shr facts (* 4 n)) 15))

;; Whether field `field`, 0 to 2 for `src2`, `src1` and `dst`, of `ins` names a
;; general register.
(define (mir-field-gp? [ins : (& mo.MirInstr)] [field : i64]) : bool
  (cond
    [(not (vec? ins))
      (let
        [role : i64 (digit (facts-of ins) field)]
        (and (!= role 0) (< role 8)))]
    [(= (cast ins.cc : i64) mo.mir-fp-vec-mem) (< field 2)]
    [else
      (let
        [sig : mo.MirVecSignature (vec-signature ins)]
        [at : i64 (+ (- sig.count 3) field)]
        [bit : i64
          (if (and (> field 0) (>= at 0))
            (vec-bit ins (& sig) at)
            0)]
        (and (!= bit 0) (< bit 0x10000)))]))

;; Whether `ins` has a memory operand, or `lea` its address, based on `src1`.
(define (mir-instr-mem? [ins : (& mo.MirInstr)]) : bool
  (let
    [op : i64 (cast ins.op : i64)]
    (cond
      [(< op mo.mir-op-sys) (= (digit (array-ref op-rows op).facts 1) 5)]
      [(vec? ins) (= (cast ins.cc : i64) mo.mir-fp-vec-mem)]
      [else (= (digit (facts-of ins) 1) 5)])))

;; The index field of that operand: a store has it in `dst`.
(define (mir-instr-index [ins : (& mo.MirInstr)]) : i64
  (if (and (not (vec? ins)) (= (digit (facts-of ins) 2) 5))
    (cast ins.dst : i64)
    (cast ins.src2 : i64)))

;; The registers instructions [lo, hi) of `b` write, as `mir-instr-writes`. An
;; indirect call may write every caller-saved one; the lowering of a direct call
;; notes what its callee does.
(define (mir-clobbers [b : (& mo.MirFnBuilder)] [lo : i64] [hi : i64]) : i64
  (let
    [mask : i64 0]
    (for [i (it.range lo hi)]
      (let
        [ins (& (array-ref b.instrs.slots i))]
        [op : i64 (cast ins.op : i64)]
        (set! mask (bit-or mask (mir-instr-writes ins)))
        (when
          (or (= op mo.mir-op-call-r) (= op mo.mir-op-call-m))
          (set! mask (bit-or mask 0xffff0fc7)))))
    mask))

;; The most bytes the memory operand of `ins`, one of `mir-instr-mem?`, can
;; touch: 8 for any fewer. A masked access counts whole, and so does every
;; vector form but a broadcast of one element and the move of an opmask.
(define (mir-instr-mem-bytes [ins : (& mo.MirInstr)]) : i64
  (let
    [op : i64 (cast ins.op : i64)]
    [cc : i64 (cast ins.cc : i64)]
    [w : i64 (cast ins.width : i64)]
    (cond
      [(vec? ins)
        (cond
          [(named?
              (& (array-ref forms.vector-forms (mo.mir-vec-row ins)))
              "vpbroadcast vbroadcasts kmov")
            8]
          [(< w mo.mir-fp-evex-width) w]
          [else mo.mir-fp-evex-width])]
      [(or
          (= op mo.mir-op-load-xmm)
          (= op mo.mir-op-store-xmm)
          (and
            (= op mo.mir-op-fp)
            (or
              ;; `xorps` with a sign mask.
              (= cc mo.mir-fp-neg)
              (and
                (or (= cc mo.mir-fp-load) (= cc mo.mir-fp-store))
                (= (cast ins.flags : i64) mo.mir-fp-vec-flag)))))
        16]
      [else 8])))

;; Whether the mnemonic of `form` starts with one of the words of `heads`.
(define (named? [form : (& forms.VectorForm)] [heads : (& str)]) : bool
  (let
    [at : i64 0]
    [same? : bool true]
    (for [i (it.range 0 (string.string-length heads))]
      (let
        [c : char (string.string-ref heads i)]
        (cond
          [(!= c ' ')
            (set!
              same?
              (and
                same?
                (< at (string.string-length (& form.name)))
                (= c (string.string-ref (& form.name) at))))
            (+= at 1)]
          [same? (return true)]
          [else
            (set! at 0)
            (set! same? true)])))
    same?))

;; A vector instruction's row of `forms.vector-forms` lists its operands in AT&T
;; order, sources first and the result last.
(define (vec-signature [ins : (& mo.MirInstr)]) : mo.MirVecSignature
  (mo.mir-vec-signature
    (& (array-ref forms.vector-forms (mo.mir-vec-row ins)))
    (cast ins.width : i64)
    (= (cast ins.cc : i64) mo.mir-fp-vec-mem)))

;; Operand `at`, as in `mir-instr-writes`: 0 for an immediate, memory and an
;; opmask, which no caller asks about.
(define (vec-bit
  [ins : (& mo.MirInstr)]
  [sig : (& mo.MirVecSignature)]
  [at : i64]) : i64
  (let
    [form (& (array-ref forms.vector-forms (mo.mir-vec-row ins)))]
    [class : char (string.string-ref (& form.signatures) (+ sig.start at))]
    (cond
      [(or (= class 'i') (= class 'm') (= class 'k')) 0]
      [(or (= class 'd') (= class 'q'))
        (field-bit 1 (mo.mir-vec-operand ins at sig.count))]
      [else (field-bit 9 (mo.mir-vec-operand ins at sig.count))])))

(define (vec-writes [ins : (& mo.MirInstr)]) : i64
  (let
    [sig : mo.MirVecSignature (vec-signature ins)]
    ;; These only set flags, or store.
    (if (named?
      (& (array-ref forms.vector-forms (mo.mir-vec-row ins)))
      "comis ucomis ptest vmaskmovdqu")
      0
      (vec-bit ins (& sig) (- sig.count 1)))))

(define (vec-uses [ins : (& mo.MirInstr)]) : i64
  (let
    [sig : mo.MirVecSignature (vec-signature ins)]
    [uses : i64
      (cond
        [(= (cast ins.cc : i64) mo.mir-fp-vec-mem)
          (bit-or
            (field-bit 1 (cast ins.src1 : i64))
            (field-bit 1 (cast ins.src2 : i64)))]
        ;; It stores at (%rdi).
        [(named?
            (& (array-ref forms.vector-forms (mo.mir-vec-row ins)))
            "vmaskmovdqu")
          0x0080]
        [else 0])]
    (for [at (it.range 0 sig.count)]
      (set! uses (bit-or uses (vec-bit ins (& sig) at))))
    uses))