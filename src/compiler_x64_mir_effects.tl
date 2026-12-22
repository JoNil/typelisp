;; compiler_x64_mir_effects.tl - What each typed x86-64 MIR instruction reads
;; and writes, from the bytes `mir-encode-instr!` emits and the x86 manual. It
;; shares no register list with the passes it is there to check.
(import compiler_x64_encode_vector_forms as forms)
(import compiler_x64_mir_object as mo)
(import stdlib.iterator as it)
(import stdlib.string)

;; Register sets are bit masks by register number, implicit operands included.
;; A register is read only when a result depends on its old value: not by a
;; zero idiom, nor for bits a partial write leaves alone (`setcc`, the upper
;; lanes of a scalar float result). Masked merging and `cmov` do read it.
;; - `flags`: `rd` and `wr`. A write may keep some flags (`inc` the carry) or,
;;   when shifting by zero, all.
;; - `mem`: 0, `rd`, `wr`, `rw`, or `address` (computed only). A masked store
;;   is `rw`: it keeps the bytes its mask leaves out.
;; - `mem-bytes`: the most bytes it can touch: a masked access counts whole, and
;;   a form of unknown size as the largest. -1 is any number (`rep stosq`): it
;;   may reach every frame word. Of a copy between registers, the bytes copied.
;; - `copy`: 1 when the low `mem-bytes` bytes of the result are the source's,
;;   and a general register is zero above. `mov-zx`, `mov-sx` and
;;   sign-extending loads are conversions, not copies.
;; - `xmm-hi-w`: vector registers that lose all but their low 128 bits.
;; A call has its own operands only: %rsp is as before once it returns, and the
;; caller adds what the callee does. `syscall` lists all six argument registers:
;; it does not say how many are set.
(defstruct MirEffects
  (gp-r i64)
  (gp-w i64)
  (xmm-r i64)
  (xmm-w i64)
  (k-r i64)
  (k-w i64)
  (flags i64)
  (mem i64)
  (mem-bytes i64)
  (copy i64)
  (xmm-hi-w i64))

(define rd : i64
  1)
(define wr : i64
  2)
(define rw : i64
  3)
(define address : i64
  4)

;; What an opcode does, one hex digit a fact, from the right:
;; - 0 to 2: how it uses the register that `src2`, `src1` and `dst` name: `rd` +
;;   `wr`, plus 4 for the base or index of an address, which may be absent, or
;;   8 for a vector register; 0 for a field it ignores;
;; - 3 `flags`, 4 `mem`, 5 `copy`, as above; 6 `mem-bytes` / 8, 0 for the
;;   instruction's width and f for -1;
;; - 7 to 9 the implicit general registers it reads, 10 to 12 those it writes.
;; `mir-instr-effects` adds what other fields of the instruction change.
(defstruct OpRow
  (op i64)
  (facts i64))

;; By opcode.
(define op-rows : (Array OpRow 63)
  (array
    (OpRow mo.mir-op-mov-rr 0x100210)
    (OpRow mo.mir-op-mov-ri 0x000200)
    (OpRow mo.mir-op-mov-zx 0x000210)
    (OpRow mo.mir-op-mov-sx 0x000210)
    (OpRow mo.mir-op-load 0x110255)
    (OpRow mo.mir-op-store-r 0x120551)
    (OpRow mo.mir-op-store-i 0x020550)
    (OpRow mo.mir-op-lea-sym 0x040200)
    (OpRow mo.mir-op-lea-idx 0x040255)
    (OpRow mo.mir-op-alu-rr 0x002310)
    (OpRow mo.mir-op-alu-ri 0x002300)
    (OpRow mo.mir-op-imul-rr 0x002310)
    (OpRow mo.mir-op-imul-ri 0x002210)
    (OpRow mo.mir-op-shift-imm 0x002300)
    (OpRow mo.mir-op-shift-cl 0x20002300)
    (OpRow mo.mir-op-neg 0x002300)
    (OpRow mo.mir-op-not 0x000300)
    (OpRow mo.mir-op-cmp-rr 0x002011)
    (OpRow mo.mir-op-cmp-ri 0x002010)
    (OpRow mo.mir-op-test-rr 0x002011)
    (OpRow mo.mir-op-test-ri 0x002010)
    (OpRow mo.mir-op-setcc 0x001200)
    (OpRow mo.mir-op-cmovcc 0x001310)
    (OpRow mo.mir-op-jmp 0x000000)
    (OpRow mo.mir-op-jcc 0x001000)
    (OpRow mo.mir-op-ret 0x100101010000)
    (OpRow mo.mir-op-load-sym 0x110200)
    (OpRow mo.mir-op-alu-rm 0x012355)
    (OpRow mo.mir-op-alu-rm-sym 0x012300)
    (OpRow mo.mir-op-cmp-mr 0x012155)
    (OpRow mo.mir-op-cmp-mi 0x012055)
    (OpRow mo.mir-op-xorps-zero 0x000a00)
    (OpRow mo.mir-op-store-xmm 0x2120559)
    (OpRow mo.mir-op-push-r 0x100101120010)
    (OpRow mo.mir-op-pop-r 0x100101110200)
    (OpRow mo.mir-op-leave 0x300201010000)
    (OpRow mo.mir-op-call-sym 0x100000000)
    (OpRow mo.mir-op-jmp-sym 0x000000)
    (OpRow mo.mir-op-inc 0x002300)
    (OpRow mo.mir-op-dec 0x002300)
    (OpRow mo.mir-op-store-sym 0x120001)
    (OpRow mo.mir-op-test-mi 0x012550)
    (OpRow mo.mir-op-load-xmm 0x2110a55)
    (OpRow mo.mir-op-jmp-r 0x000010)
    (OpRow mo.mir-op-label 0x000000)
    (OpRow mo.mir-op-blk-label 0x000000)
    (OpRow mo.mir-op-load-sym-idx 0x110201)
    (OpRow mo.mir-op-muldiv 0x50010002010)
    (OpRow mo.mir-op-cxt 0x40010000000)
    (OpRow mo.mir-op-jcc-local 0x001000)
    (OpRow mo.mir-op-local 0x000000)
    (OpRow mo.mir-op-imul-rm-sym 0x012300)
    (OpRow mo.mir-op-alu-mi 0x032055)
    (OpRow mo.mir-op-alu-mr 0x032155)
    (OpRow mo.mir-op-ud2 0x000000)
    (OpRow mo.mir-op-call-helper 0x100000000)
    (OpRow mo.mir-op-bt 0x002150)
    (OpRow mo.mir-op-call-r 0x100000010)
    (OpRow mo.mir-op-call-m 0x101010055)
    (OpRow mo.mir-op-sys 0x000000) ; `sys-rows`
    (OpRow mo.mir-op-rep-stosq 0x82083f020000) ; %rax %rcx %rdi; %rcx %rdi
    (OpRow mo.mir-op-atomic 0x000000) ; `atomic-rows`
    (OpRow mo.mir-op-fp 0x000000))) ; `fp-rows`

;; By `cc`.
(define sys-rows : (Array OpRow 5)
  (array
    (OpRow 0 0x8037c50002000) ; syscall: %rax and arguments; %rax %rcx %r11
    (OpRow 1 0xf0030000000) ; cpuid
    (OpRow 2 0x50020000000) ; xgetbv
    (OpRow 3 0x10001012000) ; arena load
    (OpRow 4 0x8000001022010))) ; arena store: also `src1`
(define atomic-rows : (Array OpRow 4)
  (array
    (OpRow 0 0x030355) ; xchg
    (OpRow 1 0x032155) ; lock add
    (OpRow 2 0x032355) ; lock xadd
    (OpRow 3 0x10010032155))) ; lock cmpxchg

;; By `cc`, up to the vector ones: the register form, if there are two.
(define fp-rows : (Array OpRow 17)
  (array
    (OpRow mo.mir-fp-load 0x110a55)
    (OpRow mo.mir-fp-store 0x120559)
    (OpRow mo.mir-fp-mov 0x100a90)
    (OpRow mo.mir-fp-arith 0x000b90)
    (OpRow mo.mir-fp-sqrt 0x000a90)
    (OpRow mo.mir-fp-neg 0x2010b55) ; `xorps` of a sign mask
    (OpRow mo.mir-fp-cmp 0x002990)
    (OpRow mo.mir-fp-cvt-ff 0x000a90)
    (OpRow mo.mir-fp-cvt-i2f 0x000a10)
    (OpRow mo.mir-fp-cvt-f2i 0x000290)
    (OpRow mo.mir-fp-g2x 0x100a10)
    (OpRow mo.mir-fp-x2g 0x100290)
    (OpRow mo.mir-fp-logic 0x000b90)
    (OpRow mo.mir-fp-minmax 0x000b90)
    (OpRow mo.mir-fp-cmps 0x000b90)
    (OpRow mo.mir-fp-bsr 0x002210) ; of zero undefined, not the old value
    (OpRow mo.mir-fp-bts-ri 0x002300)))

(define (digit [facts : i64] [n : i64]) : i64
  (bit-and (shr facts (* 4 n)) 15))

(define (pick [c : bool] [a : i64] [b : i64]) : i64
  (if c
    a
    b))

(define (vec? [ins : (& mo.MirInstr)]) : bool
  (and
    (= (cast ins.op : i64) mo.mir-op-fp)
    (or
      (= (cast ins.cc : i64) mo.mir-fp-vec)
      (= (cast ins.cc : i64) mo.mir-fp-vec-mem))))

;; The facts of `ins`, which is no `vec?`: in its memory form if it has two.
(define (facts-of [ins : (& mo.MirInstr)]) : i64
  (let
    [op : i64 (cast ins.op : i64)]
    [cc : i64 (cast ins.cc : i64)]
    (cond
      [(= op mo.mir-op-sys) (array-ref sys-rows cc).facts]
      [(= op mo.mir-op-atomic) (array-ref atomic-rows cc).facts]
      [(!= op mo.mir-op-fp) (array-ref op-rows op).facts]
      [(= cc mo.mir-fp-vzeroupper) 0]
      [else
        (let
          [facts : i64 (array-ref fp-rows cc).facts]
          (if (and
            (= (digit facts 4) 0)
            (mo.mir-fp-mem? cc (cast ins.flags : i64)))
            (+ (shl (shr facts 8) 8) 0x10055)
            facts))])))

;; Registers, as one mask: a bit for each general register, from bit 16 on for
;; each vector register, from bit 32 on for each opmask. Several passes ask
;; about every instruction, so the common ones take the first arm.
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
          (+ 0x0800 (shr (bit-and (cast ins.flags : i64) 4) 2))
          (field-bit rd (cast ins.src1 : i64) rd))]
      [else (row-writes (facts-of ins) (cast ins.dst : i64))])))

;; The implicit registers and, if digit 2 has `wr`, `dst`: 16 further up if that
;; digit has 8.
(define (row-writes [facts : i64] [dst : i64]) : i64
  (let
    [role : i64 (shr facts 9)]
    (bit-or
      (shr facts 40)
      (shl (bit-and role 1) (+ (bit-and dst 15) (* 4 (bit-and role 4)))))))

;; Register `reg` of a field used as `role`, if that is one of the `uses`.
(define (field-bit [role : i64] [reg : i64] [uses : i64]) : i64
  (if (or (= (bit-and role uses) 0) (> reg 15))
    0
    (shl 1 (+ reg (* 2 (bit-and role 8))))))

;; The registers `ins` reads (`uses` is `rd`) or uses at all (`rw`). It has the
;; source of a zero idiom among them, which `mir-instr-effects` leaves out.
(define (mir-instr-regs [ins : (& mo.MirInstr)] [uses : i64]) : i64
  (if (vec? ins)
    (let
      [e : MirEffects (vec-effects ins)]
      (bit-or
        (bit-or e.gp-r (bit-or (shl e.xmm-r 16) (shl e.k-r 32)))
        (if (= uses rd)
          0
          (vec-writes ins))))
    (let
      [facts : i64 (facts-of ins)]
      (bit-or
        (bit-or
          (bit-and (shr facts 28) 0xfff)
          (if (= uses rd)
            0
            (shr facts 40)))
        (bit-or
          (field-bit (digit facts 2) (cast ins.dst : i64) uses)
          (bit-or
            (field-bit (digit facts 1) (cast ins.src1 : i64) uses)
            (field-bit (digit facts 0) (cast ins.src2 : i64) uses)))))))

;; Whether field `field`, 0 to 2 for `src2`, `src1` and `dst`, of `ins` names a
;; general register: for passes that rename or compare fields.
(define (mir-field-gp? [ins : (& mo.MirInstr)] [field : i64]) : bool
  (if (vec? ins)
    (if (= (cast ins.cc : i64) mo.mir-fp-vec-mem)
      (< field 2)
      (let
        [sig : mo.MirVecSignature (vec-signature ins)]
        [at : i64 (+ (- sig.count 3) field)]
        (and
          (> field 0)
          (>= at 0)
          (= (shr (vec-bit ins (& sig) at) 16) 0)
          (!= (vec-bit ins (& sig) at) 0))))
    (let
      [role : i64 (digit (facts-of ins) field)]
      (and (!= role 0) (< role 8)))))

(define (effects
  [reads : i64]
  [writes : i64]
  [flags : i64]
  [mem : i64]
  [bytes : i64]
  [copy : i64]) : MirEffects
  (MirEffects
    (bit-and reads 0xffff)
    (bit-and writes 0xffff)
    (bit-and (shr reads 16) 0xffff)
    (bit-and (shr writes 16) 0xffff)
    (shr reads 32)
    (shr writes 32)
    flags
    mem
    (pick (= (+ copy (bit-and mem rw)) 0) 0 bytes)
    copy
    0))

(define (mir-instr-effects [ins : (& mo.MirInstr)]) : MirEffects
  (cond
    [(vec? ins) (vec-effects ins)]
    [(and
        (= (cast ins.op : i64) mo.mir-op-fp)
        (= (cast ins.cc : i64) mo.mir-fp-vzeroupper))
      (MirEffects 0 0 0 0 0 0 0 0 0 0 0xffff)]
    [else
      (let
        [op : i64 (cast ins.op : i64)]
        [cc : i64 (cast ins.cc : i64)]
        [w : i64 (cast ins.width : i64)]
        [form : i64 (cast ins.flags : i64)]
        [facts : i64 (facts-of ins)]
        [reads : i64 (mir-instr-regs ins rd)]
        [same? : bool (= ins.dst ins.src1)]
        [flags : i64 (digit facts 3)]
        [mem : i64 (digit facts 4)]
        [copy : i64 (digit facts 5)]
        [size : i64 (digit facts 6)]
        [bytes : i64
          (cond
            [(= size 15) -1]
            [(> size 0) (* 8 size)]
            [else (pick (or (= w 1) (= w 2) (= w 4)) w 8)])]
        (cond
          [(= op mo.mir-op-mov-rr) (set! bytes (pick (= w 4) 4 8))]
          ;; Zero is an `xor`.
          [(= op mo.mir-op-mov-ri)
            (set! flags (pick (= (bit-or ins.imm form) 0) wr 0))]
          [(or (= op mo.mir-op-load) (= op mo.mir-op-load-sym))
            (set! copy (pick (or (= form 0) (= w 8)) 1 0))]
          ;; `movl`, or `movswq`.
          [(= op mo.mir-op-load-sym-idx)
            (set! bytes (pick (= w 4) 4 2))
            (set! copy (pick (= w 4) 1 0))]
          ;; Only a divide takes the high half.
          [(= op mo.mir-op-muldiv)
            (set! reads (bit-or reads (pick (< cc 2) 0 4)))]
          [(= op mo.mir-op-jcc-local)
            (set! flags (pick (= cc mo.mir-cc-jmp-local) 0 rd))]
          [(or
              (= op mo.mir-op-alu-rr)
              (= op mo.mir-op-alu-ri)
              (= op mo.mir-op-alu-rm)
              (= op mo.mir-op-alu-rm-sym)
              (= op mo.mir-op-alu-mr)
              (= op mo.mir-op-alu-mi))
            (let
              [carry? : bool (or (= cc mo.mir-alu-adc) (= cc mo.mir-alu-sbb))]
              [zero? : bool (or (= cc mo.mir-alu-xor) (= cc mo.mir-alu-sub))]
              ;; `sbb r,r` is the carry alone.
              (when
                (and
                  (= op mo.mir-op-alu-rr)
                  same?
                  (or zero? (= cc mo.mir-alu-sbb)))
                (set! reads 0))
              (when carry? (set! flags rw) (set! bytes 8)))]
          [(!= op mo.mir-op-fp) unit]
          ;; `movss` and `movsd`, else the whole register.
          [(= cc mo.mir-fp-mov) (set! bytes (pick (= form 1) w 16))]
          [(or (= cc mo.mir-fp-load) (= cc mo.mir-fp-store))
            (set! bytes (pick (= form mo.mir-fp-vec-flag) 16 w))]
          ;; `pmovmskb`, or a move.
          [(= cc mo.mir-fp-x2g)
            (set! copy (pick (= form mo.mir-fp-vec-flag) 0 1))]
          [(and (= cc mo.mir-fp-logic) (= form 0) same?) (set! reads 0)]
          ;; The width is the result's.
          [(= cc mo.mir-fp-cvt-ff) (set! bytes (- 12 w))]
          [(= cc mo.mir-fp-cvt-i2f) (set! bytes (+ 4 (* 4 (bit-and form 1))))]
          [else unit])
        (effects reads (mir-instr-writes ins) flags mem bytes copy))]))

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

;; The bytes of the memory operand, or that a move copies, at vector width `w`,
;; which is also the size of a form not named here.
(define (vec-bytes [form : (& forms.VectorForm)] [w : i64]) : i64
  (let
    [scale : i64 (cast form.fields.disp-scale : i64)]
    [scalar? : bool
      (=
        (string.string-ref
          (& form.name)
          (- (string.string-length (& form.name)) 2))
        's')]
    (cond
      ;; An EVEX row states it. Others say 1, and so does a byte broadcast.
      [(!= scale 1) (pick (< scale 0) w scale)]
      [(named? form "movdq vmovdq vpsllv vpsrlv vpsrav") w]
      [(named? form "kmovb vpbroadcastb") 1]
      [(named? form "kmovw vpbroadcastw") 2]
      [(named? form "kmovd comiss ucomiss vbroadcastss vpbroadcastd") 4]
      [(named? form "kmovq movq vmovq ucomisd vbroadcastsd vpbroadcastq") 8]
      [(named? form "vbroadcastf128 vbroadcasti128 vpsll vpsrl vpsra") 16]
      [(named? form "movd vmovd cvtsi2s vfmadd")
        (+ 4 (* 4 (cast form.w : i64)))]
      [(named? form "vpmovsxbd vpmovzxbd") (/ w 4)]
      [(named? form "vpmovsx vpmovzx") (/ w 2)]
      ;; Scalar float, `*ss` or `*sd`: prefix F3 reads a single, F2 a double.
      [(and scalar? (= (cast form.pp : i64) 2)) 4]
      [(and scalar? (= (cast form.pp : i64) 3)) 8]
      [else w])))

;; A vector or opmask instruction: its row of `forms.vector-forms` lists its
;; operands in AT&T order, sources first and the result last.
(define (vec-signature [ins : (& mo.MirInstr)]) : mo.MirVecSignature
  (mo.mir-vec-signature
    (& (array-ref forms.vector-forms (mo.mir-vec-row ins)))
    (cast ins.width : i64)
    (= (cast ins.cc : i64) mo.mir-fp-vec-mem)))

;; Operand `at`, as in `mir-instr-writes`: 0 for an immediate or memory.
(define (vec-bit
  [ins : (& mo.MirInstr)]
  [sig : (& mo.MirVecSignature)]
  [at : i64]) : i64
  (let
    [form (& (array-ref forms.vector-forms (mo.mir-vec-row ins)))]
    [class : char (string.string-ref (& form.signatures) (+ sig.start at))]
    [file : i64
      (cond [(or (= class 'd') (= class 'q')) 0] [(= class 'k') 32] [else 16])]
    (if (or (= class 'i') (= class 'm'))
      0
      (shl (field-bit rd (mo.mir-vec-operand ins at sig.count) rd) file))))

;; Only flags or, for `vmaskmovdqu`, 16 bytes at (%rdi).
(define (no-result? [form : (& forms.VectorForm)]) : bool
  (named? form "comis ucomis ptest kortest ktest vmaskmovdqu"))

(define (vec-writes [ins : (& mo.MirInstr)]) : i64
  (let
    [sig : mo.MirVecSignature (vec-signature ins)]
    (if (no-result? (& (array-ref forms.vector-forms (mo.mir-vec-row ins))))
      0
      (vec-bit ins (& sig) (- sig.count 1)))))

(define (vec-effects [ins : (& mo.MirInstr)]) : MirEffects
  (let
    [form (& (array-ref forms.vector-forms (mo.mir-vec-row ins)))]
    [w : i64 (cast ins.width : i64)]
    [mem? : bool (= (cast ins.cc : i64) mo.mir-fp-vec-mem)]
    [sig : mo.MirVecSignature (vec-signature ins)]
    [last : i64 (- sig.count 1)]
    [writes : i64 (vec-writes ins)]
    ;; Opmask bits, plus 8 to zero what they leave out.
    [mask : i64 (pick (< w mo.mir-fp-evex-width) 0 (bit-and w 15))]
    [maskmov? : bool (named? form "vmaskmovdqu")]
    [move? : bool
      (and
        (= mask 0)
        (named? form "mov vmov kmov")
        (not (named? form "movmsk")))]
    [store? : bool
      (= (string.string-ref (& form.signatures) (+ sig.start last)) 'm')]
    ;; A store of three operands has a vector mask. A masked compare clears the
    ;; opmask bits it leaves out.
    [keeps? : bool
      (or
        maskmov?
        (and store? (= last 2))
        (and (> mask 0) (< mask 8) (< writes 0x100000000)))]
    ;; Legacy forms write their second operand: all but these also read it.
    [adds? : bool
      (match form.kind
        [(Legacy) (not (named? form "mov cvt sqrt pshufd pextr pmov"))]
        [_ (or (no-result? form) (named? form "vfmadd vpternlog"))])]
    [first : i64
      (pick (= (string.string-ref (& form.signatures) sig.start) 'i') 1 0)]
    ;; Alike whatever is in the register that is both sources.
    [idiom? : bool
      (and
        (not mem?)
        (named? form "pxor xorp vpxor psub vpsub pandn vpandn pcmp vpcmp")
        (= (vec-bit ins (& sig) first) (vec-bit ins (& sig) (+ first 1))))]
    [reads : i64
      (bit-or
        (if (> mask 0)
          (shl (field-bit rd (bit-and mask 7) rd) 32)
          0)
        (if mem?
          (bit-or
            (field-bit rd (cast ins.src1 : i64) rd)
            (field-bit rd (cast ins.src2 : i64) rd))
          (pick maskmov? 0x0080 0)))]
    (for [at (it.range first sig.count)]
      (when
        (or (and (= at last) keeps?) (and (not idiom?) (or adds? (< at last))))
        (set! reads (bit-or reads (vec-bit ins (& sig) at)))))
    (effects
      reads
      writes
      (pick (and (no-result? form) (not maskmov?)) wr 0)
      (cond [(or maskmov? store?) (pick keeps? rw wr)] [mem? rd] [else 0])
      (pick maskmov? 16 (vec-bytes form (pick (< w 64) w 64)))
      (pick move? 1 0))))