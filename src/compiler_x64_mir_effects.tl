;; compiler_x64_mir_effects.tl - What each typed x86-64 MIR instruction reads
;; and writes, from the bytes `mir-encode-instr!` emits and the x86 manual. It
;; shares no register list with the passes it is there to check.
(import compiler_x64_encode_vector_forms as forms)
(import compiler_x64_mir_object as mo)
(import stdlib.io)
(import stdlib.iterator as it)
(import stdlib.str_cat_runtime as str_cat)
(import stdlib.string)

;; Register sets are bit masks by register number, implicit operands included.
;; A register is read only when a result depends on its old value: not by a
;; zero idiom, nor for bits a partial write leaves alone (`setcc`, the upper
;; lanes of a scalar float result). Masked merging and `cmov` do read it.
;; - `flags`: `rd` and `wr`. A write may keep some flags (`inc` the carry) or,
;;   when shifting by zero, all.
;; - `mem`: 0, `rd`, `wr`, `rw`, or `address` (computed only). A masked store
;;   is `rw`: it keeps the bytes its mask leaves out.
;; - `mem-bytes`: bytes accessed, or -1 when %rcx counts them (`rep stosq`). Of
;;   a copy between registers, the bytes copied.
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

;; What each opcode does, one hex digit a fact, from the right:
;; - 0 to 2: how it uses the register that `src2`, `src1` and `dst` name: `rd` +
;;   `wr`, plus 4 for the base or index of an address, which may be absent, or
;;   8 for a vector register; 0 for a field it ignores;
;; - 3 `flags`, 4 `mem`, 5 `copy`, as above; 6 `mem-bytes` / 8, 0 for the
;;   instruction's width and f for -1;
;; - 7 to 9 the implicit general registers it reads, 10 to 12 those it writes.
;; By opcode up to `call-m`, then as `row-of` says; an `fp` sub-op's register
;; form, if it has two. `mir-instr-effects` adds what other fields change.
(define op-rows : (Array (Array i64 4) 23)
  (array
    (array 0x100210 0x000200 0x000210 0x000210) ; mov-rr mov-ri mov-zx mov-sx
    (array 0x110255 0x120551 0x020550 0x040200) ; load store-r store-i lea-sym
    (array 0x040255 0x002310 0x002300 0x002310) ; lea-idx alu-rr alu-ri imul-rr
    (array 0x002210 0x002300 0x20002300 0x002300) ; imul-ri shift-imm shift-cl neg
    (array 0x000300 0x002011 0x002010 0x002011) ; not cmp-rr cmp-ri test-rr
    (array 0x002010 0x001200 0x001310 0x000000) ; test-ri setcc cmovcc jmp
    (array 0x001000 0x100101010000 0x110200 0x012355) ; jcc ret load-sym alu-rm
    (array 0x012300 0x012155 0x012055 0x000a00) ; alu-rm-sym cmp-mr cmp-mi xorps-zero
    (array 0x2120559 0x100101120010 0x100101110200 0x300201010000) ; store-xmm push-r pop-r leave
    (array 0x100000000 0x000000 0x002300 0x002300) ; call-sym jmp-sym inc dec
    (array 0x120001 0x012550 0x2110a55 0x000010) ; store-sym test-mi load-xmm jmp-r
    (array 0x000000 0x000000 0x110201 0x50010002010) ; label blk-label load-sym-idx muldiv
    (array 0x40010000000 0x001000 0x000000 0x012300) ; cxt jcc-local local imul-rm-sym
    (array 0x032055 0x032155 0x000000 0x100000000) ; alu-mi alu-mr ud2 call-helper
    (array 0x002150 0x100000010 0x101010055 0x82083f020000) ; bt call-r call-m rep-stosq
    (array 0x8037c50002000 0xf0030000000 0x50020000000 0x10001012000) ; syscall cpuid xgetbv arena-load
    (array 0x8000001022010 0x000000 0x000000 0x000000) ; arena-store
    (array 0x030355 0x032155 0x032355 0x10010032155) ; xchg add xadd cmpxchg
    (array 0x110a55 0x120559 0x100a90 0x000b90) ; fp-load fp-store fp-mov fp-arith
    (array 0x000a90 0x2010b55 0x002990 0x000a90) ; fp-sqrt fp-neg fp-cmp fp-cvt-ff
    (array 0x000a10 0x000290 0x100a10 0x100290) ; fp-cvt-i2f fp-cvt-f2i fp-g2x fp-x2g
    (array 0x000b90 0x000b90 0x000b90 0x002210) ; fp-logic fp-minmax fp-cmps fp-bsr
    (array 0x002300 0x000000 0x000000 0x000000))) ; fp-bts-ri

(define (row-of [op : i64] [cc : i64]) : i64
  (let
    [at : i64
      (cond
        [(< op mo.mir-op-sys) op]
        [(= op mo.mir-op-rep-stosq) 59]
        [(and (= op mo.mir-op-sys) (< cc 5)) (+ 60 cc)]
        [(and (= op mo.mir-op-atomic) (< cc 4)) (+ 68 cc)]
        [(and (= op mo.mir-op-fp) (< cc mo.mir-fp-vec)) (+ 72 cc)]
        [else (unknown "opcode " op)])]
    (array-ref (array-ref op-rows (shr at 2)) (bit-and at 3))))

(define (digit [row : i64] [n : i64]) : i64
  (bit-and (shr row (* 4 n)) 15))

(define (unknown [what : (& str)] [n : i64]) : never
  (io.panic (& (str_cat.str-cat "mir effects: " what (string.int->string n)))))

(define (pick [c : bool] [a : i64] [b : i64]) : i64
  (if c
    a
    b))

;; The registers `ins` writes: a bit for each general register, from bit 16 on
;; for each vector register, from bit 32 on for each opmask. Several passes ask
;; for every instruction: most of them end in the first arm.
(define (mir-instr-writes [ins : (& mo.MirInstr)]) : i64
  (let
    [op : i64 (cast ins.op : i64)]
    (if (< op mo.mir-op-sys)
      (row-writes
        (array-ref (array-ref op-rows (shr op 2)) (bit-and op 3))
        (cast ins.dst : i64))
      (rare-writes ins))))

;; `row`'s implicit registers and, if its digit 2 has `wr`, `dst`: 16 further up
;; if that digit has 8.
(define (row-writes [row : i64] [dst : i64]) : i64
  (let
    [role : i64 (shr row 9)]
    (bit-or
      (shr row 40)
      (shl (bit-and role 1) (+ (bit-and dst 15) (* 4 (bit-and role 4)))))))

(define (rare-writes [ins : (& mo.MirInstr)]) : i64
  (let
    [op : i64 (cast ins.op : i64)]
    [cc : i64 (cast ins.cc : i64)]
    (if (and (= op mo.mir-op-fp) (>= cc mo.mir-fp-vec))
      (vec-writes ins)
      (let
        [writes : i64 (row-writes (row-of op cc) (cast ins.dst : i64))]
        ;; The arena store replaces a null `src1`, and in a shared object finds
        ;; the variable by %rax (`compiler-backend-shared-object-tls-line`).
        (if (and (= op mo.mir-op-sys) (= cc 4))
          (bit-or
            (bit-or writes (shr (bit-and (cast ins.flags : i64) 4) 2))
            (read-bit rd (cast ins.src1 : i64)))
          writes)))))

;; Bit `reg`, as in `mir-instr-writes`, of a field used as `role` if it is read.
(define (read-bit [role : i64] [reg : i64]) : i64
  (cond
    [(= (bit-and role rd) 0) 0]
    [(< reg 16) (shl 1 (+ reg (* 2 (bit-and role 8))))]
    [(and (> role 4) (or (= reg mo.mir-no-reg) (= reg mo.mir-rip-reg))) 0]
    [else (unknown "no register " reg)]))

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
  (let
    [op : i64 (cast ins.op : i64)]
    [cc : i64 (cast ins.cc : i64)]
    [w : i64 (cast ins.width : i64)]
    [form : i64 (cast ins.flags : i64)]
    (when
      (and (= op mo.mir-op-fp) (>= cc mo.mir-fp-vec))
      (return
        (if (= cc mo.mir-fp-vzeroupper)
          (MirEffects 0 0 0 0 0 0 0 0 0 0 0xffff)
          (vec-effects ins))))
    (let
      [row : i64 (row-of op cc)]
      ;; The memory form of an `fp` sub-op that has two.
      [folds? : bool (and (= (digit row 4) 0) (mo.mir-instr-mem? (deref ins)))]
      [reads : i64
        (bit-or
          (bit-or
            (bit-and (shr row 28) 0xfff)
            (read-bit (digit row 2) (cast ins.dst : i64)))
          (bit-or
            (read-bit (pick folds? 5 (digit row 1)) (cast ins.src1 : i64))
            (read-bit (pick folds? 5 (digit row 0)) (cast ins.src2 : i64))))]
      [same? : bool (= ins.dst ins.src1)]
      [flags : i64 (digit row 3)]
      [mem : i64 (pick folds? rd (digit row 4))]
      [copy : i64 (digit row 5)]
      [size : i64 (digit row 6)]
      [bytes : i64 (cond [(= size 0) w] [(= size 15) -1] [else (* 8 size)])]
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
      (effects reads (mir-instr-writes ins) flags mem bytes copy))))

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

;; The bytes of the memory operand, or that a move copies, at vector width `w`.
(define (vec-bytes [form : (& forms.VectorForm)] [w : i64]) : i64
  (let
    [scale : i64 (cast form.fields.disp-scale : i64)]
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
      ;; Scalar float: prefix F3 is single, F2 double.
      [(= (cast form.pp : i64) 2) 4]
      [(= (cast form.pp : i64) 3) 8]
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
      (shl (read-bit rd (mo.mir-vec-operand ins at sig.count)) file))))

;; Only flags or, for `vmaskmovdqu`, 16 bytes at (%rdi).
(define (no-result? [form : (& forms.VectorForm)]) : bool
  (named? form "comis ucomis ptest kortest ktest vmaskmovdqu"))

(define (vec-writes [ins : (& mo.MirInstr)]) : i64
  (if (= (cast ins.cc : i64) mo.mir-fp-vzeroupper)
    0
    (let
      [sig : mo.MirVecSignature (vec-signature ins)]
      (if (no-result? (& (array-ref forms.vector-forms (mo.mir-vec-row ins))))
        0
        (vec-bit ins (& sig) (- sig.count 1))))))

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
          (shl (read-bit rd (bit-and mask 7)) 32)
          0)
        (if mem?
          (bit-or
            (read-bit 5 (cast ins.src1 : i64))
            (read-bit 5 (cast ins.src2 : i64)))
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