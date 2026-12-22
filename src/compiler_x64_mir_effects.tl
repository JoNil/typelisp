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
(define rax : i64
  1)
(define rcx : i64
  2)
(define rdx : i64
  4)
(define rsp : i64
  16)

(define (gp [r : i64] [w : i64] [flags : i64]) : MirEffects
  (MirEffects r w 0 0 0 0 flags 0 0 0 0))

(define (gpm
  [r : i64]
  [w : i64]
  [flags : i64]
  [mem : i64]
  [bytes : i64]
  [copy : i64]) : MirEffects
  (MirEffects r w 0 0 0 0 flags mem bytes copy 0))

(define (xmm
  [gp-r : i64]
  [r : i64]
  [w : i64]
  [mem : i64]
  [bytes : i64]
  [copy : i64]) : MirEffects
  (MirEffects gp-r 0 r w 0 0 0 mem bytes copy 0))

(define (pick [c : bool] [a : i64] [b : i64]) : i64
  (if c
    a
    b))

(define (unknown [what : (& str)] [n : i64]) : never
  (io.panic (& (str_cat.str-cat "mir effects: " what (string.int->string n)))))

(define (bit [reg : i64]) : i64
  (if (< reg 16)
    (shl 1 reg)
    (unknown "no register " reg)))

;; A register that may be absent, or %rip.
(define (opt [reg : i64]) : i64
  (if (or (= reg mo.mir-no-reg) (= reg mo.mir-rip-reg))
    0
    (bit reg)))

;; How many sub-ops (`cc`) an opcode has; the others leave the field alone.
(define (mir-sub-op-count [op : i64]) : i64
  (cond
    [(or (= op mo.mir-op-alu-rr) (= op mo.mir-op-alu-ri)) 8]
    [(or (= op mo.mir-op-alu-rm) (= op mo.mir-op-alu-rm-sym)) 8]
    [(or (= op mo.mir-op-alu-mi) (= op mo.mir-op-alu-mr)) 8]
    [(or (= op mo.mir-op-shift-imm) (= op mo.mir-op-shift-cl)) 4]
    [(or (= op mo.mir-op-muldiv) (= op mo.mir-op-atomic)) 4]
    [(or (= op mo.mir-op-setcc) (= op mo.mir-op-cmovcc)) 16]
    [(= op mo.mir-op-jcc) 16]
    [(= op mo.mir-op-jcc-local) (+ mo.mir-cc-jmp-local 1)]
    [(= op mo.mir-op-sys) 5]
    [(= op mo.mir-op-fp) mo.mir-fp-subop-count]
    [else 256]))

(define (mir-instr-effects [ins : (& mo.MirInstr)]) : MirEffects
  (let
    [op : i64 (cast ins.op : i64)]
    [w : i64 (cast ins.width : i64)]
    [cc : i64 (cast ins.cc : i64)]
    [d : i64 (cast ins.dst : i64)]
    [s1 : i64 (cast ins.src1 : i64)]
    [s2 : i64 (cast ins.src2 : i64)]
    [flags : i64 (cast ins.flags : i64)]
    [bytes : i64 (mo.mir-store-width w)]
    [carry? : bool (or (= cc mo.mir-alu-adc) (= cc mo.mir-alu-sbb))]
    [alu : i64 (pick carry? rw wr)]
    [mem? : bool (mo.mir-instr-mem? (deref ins))]
    [fp-store? : bool (and (= op mo.mir-op-fp) (= cc mo.mir-fp-store))]
    ;; The memory operand's registers; these index with `dst`.
    [by-dst? : bool
      (or
        (= op mo.mir-op-store-r)
        (= op mo.mir-op-store-i)
        (= op mo.mir-op-store-xmm)
        (= op mo.mir-op-test-mi)
        fp-store?)]
    [m : i64
      (if mem?
        (bit-or (opt s1) (opt (pick by-dst? d s2)))
        0)]
    (when (>= cc (mir-sub-op-count op)) (unknown "sub-op of opcode " op))
    (cond
      [(= op mo.mir-op-mov-rr) (gpm (bit s1) (bit d) 0 0 (pick (= w 4) 4 8) 1)]
      ;; Zero is an `xor`.
      [(= op mo.mir-op-mov-ri)
        (gp 0 (bit d) (pick (= (bit-or ins.imm flags) 0) wr 0))]
      [(or (= op mo.mir-op-mov-zx) (= op mo.mir-op-mov-sx))
        (gp (bit s1) (bit d) 0)]
      [(or (= op mo.mir-op-load) (= op mo.mir-op-load-sym))
        (gpm m (bit d) 0 rd bytes (pick (or (= flags 0) (= w 8)) 1 0))]
      ;; `movl`, or `movswq`.
      [(= op mo.mir-op-load-sym-idx)
        (gpm (bit s2) (bit d) 0 rd (pick (= w 4) 4 2) (pick (= w 4) 1 0))]
      [(or (= op mo.mir-op-store-r) (= op mo.mir-op-store-sym))
        (gpm (bit-or m (bit s2)) 0 0 wr bytes 1)]
      [(= op mo.mir-op-store-i) (gpm m 0 0 wr bytes 0)]
      [(or (= op mo.mir-op-lea-sym) (= op mo.mir-op-lea-idx))
        (gpm m (bit d) 0 address 0 0)]
      ;; `sbb r,r` is the carry alone.
      [(and
          (= op mo.mir-op-alu-rr)
          (= d s1)
          (or (= cc mo.mir-alu-xor) (= cc mo.mir-alu-sub) (= cc mo.mir-alu-sbb)))
        (gp 0 (bit d) alu)]
      [(= op mo.mir-op-alu-rr) (gp (bit-or (bit d) (bit s1)) (bit d) alu)]
      [(= op mo.mir-op-alu-ri) (gp (bit d) (bit d) alu)]
      [(or (= op mo.mir-op-alu-rm) (= op mo.mir-op-alu-rm-sym))
        (gpm (bit-or m (bit d)) (bit d) alu rd w 0)]
      [(= op mo.mir-op-alu-mr) (gpm (bit-or m (bit d)) 0 alu rw w 0)]
      [(= op mo.mir-op-alu-mi) (gpm m 0 alu rw (pick carry? 8 w) 0)]
      [(= op mo.mir-op-imul-rr) (gp (bit-or (bit d) (bit s1)) (bit d) wr)]
      [(= op mo.mir-op-imul-ri) (gp (bit s1) (bit d) wr)]
      [(= op mo.mir-op-imul-rm-sym) (gpm (bit d) (bit d) wr rd w 0)]
      [(= op mo.mir-op-shift-cl) (gp (bit-or (bit d) rcx) (bit d) wr)]
      [(or (= op mo.mir-op-shift-imm) (= op mo.mir-op-neg))
        (gp (bit d) (bit d) wr)]
      [(or (= op mo.mir-op-inc) (= op mo.mir-op-dec)) (gp (bit d) (bit d) wr)]
      [(= op mo.mir-op-not) (gp (bit d) (bit d) 0)]
      ;; Only a divide takes the high half.
      [(= op mo.mir-op-muldiv)
        (gp (bit-or (bit s1) (pick (< cc 2) rax (+ rax rdx))) (+ rax rdx) wr)]
      [(= op mo.mir-op-cxt) (gp rax rdx 0)]
      [(or (= op mo.mir-op-cmp-rr) (= op mo.mir-op-test-rr))
        (gp (bit-or (bit s1) (bit s2)) 0 wr)]
      [(or (= op mo.mir-op-cmp-ri) (= op mo.mir-op-test-ri)) (gp (bit s1) 0 wr)]
      [(= op mo.mir-op-cmp-mr) (gpm (bit-or m (bit d)) 0 wr rd w 0)]
      [(or (= op mo.mir-op-cmp-mi) (= op mo.mir-op-test-mi))
        (gpm m 0 wr rd w 0)]
      [(= op mo.mir-op-bt) (gp (bit-or (bit d) (opt s1)) 0 wr)]
      [(= op mo.mir-op-setcc) (gp 0 (bit d) rd)]
      [(= op mo.mir-op-cmovcc) (gp (bit-or (bit d) (bit s1)) (bit d) rd)]
      [(= op mo.mir-op-jcc) (gp 0 0 rd)]
      [(= op mo.mir-op-jcc-local)
        (gp 0 0 (pick (< cc mo.mir-cc-jmp-local) rd 0))]
      [(or (= op mo.mir-op-jmp) (= op mo.mir-op-jmp-sym)) (gp 0 0 0)]
      [(= op mo.mir-op-jmp-r) (gp (bit s1) 0 0)]
      [(= op mo.mir-op-call-r) (gp (bit-or rsp (bit s1)) 0 0)]
      [(= op mo.mir-op-call-m) (gpm (bit-or rsp m) 0 0 rd 8 0)]
      [(or (= op mo.mir-op-call-sym) (= op mo.mir-op-call-helper)) (gp rsp 0 0)]
      [(= op mo.mir-op-push-r) (gpm (bit-or rsp (bit s1)) rsp 0 wr 8 1)]
      [(= op mo.mir-op-pop-r) (gpm rsp (bit-or rsp (bit d)) 0 rd 8 1)]
      ;; From %rbp: %rsp and %rbp.
      [(= op mo.mir-op-leave) (gpm 0x20 0x30 0 rd 8 0)]
      [(= op mo.mir-op-ret) (gpm rsp rsp 0 rd 8 0)]
      [(or (= op mo.mir-op-label) (= op mo.mir-op-blk-label)) (gp 0 0 0)]
      [(or (= op mo.mir-op-local) (= op mo.mir-op-ud2)) (gp 0 0 0)]
      [(= op mo.mir-op-sys)
        (cond
          ;; %rax %rdi %rsi %rdx %r10 %r8 %r9; writes %rax, %rcx, %r11.
          [(= cc 0) (gp 0x07c5 0x0803 wr)]
          ;; `cpuid` writes %rbx too.
          [(= cc 1) (gp (+ rax rcx) 0x000f 0)]
          [(= cc 2) (gp rcx (+ rax rdx) 0)]
          [(= cc 3) (gpm 0 rax wr rd 8 0)]
          ;; Null becomes the null arena, by way of %r11.
          [else (gpm (bit s1) (bit-or 0x0800 (bit s1)) wr wr 8 0)])]
      ;; %rax times %rcx at (%rdi).
      [(= op mo.mir-op-rep-stosq) (gpm 0x0083 0x0082 0 wr -1 0)]
      ;; `xchg`, `add`, `xadd`, `cmpxchg`.
      [(= op mo.mir-op-atomic)
        (if (= cc 3)
          (gpm (bit-or rax (bit-or m (bit d))) rax wr rw w 0)
          (gpm
            (bit-or m (bit d))
            (pick (= cc 1) 0 (bit d))
            (pick (= cc 0) 0 wr)
            rw
            w
            0))]
      [(= op mo.mir-op-xorps-zero) (xmm 0 0 (bit d) 0 0 0)]
      [(= op mo.mir-op-load-xmm) (xmm m 0 (bit d) rd 16 1)]
      [(= op mo.mir-op-store-xmm) (xmm m (bit s2) 0 wr 16 1)]
      [(= op mo.mir-op-fp)
        (cond
          [(or (= cc mo.mir-fp-vec) (= cc mo.mir-fp-vec-mem))
            (vec-effects ins m)]
          ;; Every upper half, no low one.
          [(= cc mo.mir-fp-vzeroupper) (MirEffects 0 0 0 0 0 0 0 0 0 0 0xffff)]
          [(= cc mo.mir-fp-bts-ri) (gp (bit d) (bit d) wr)]
          [mem? (fp-effects cc w flags m 0 (bit (pick fp-store? s2 d)) rd w)]
          [else (fp-effects cc w flags 0 (bit s1) (bit d) 0 0)])]
      [else (unknown "opcode " op)])))

;; The other `mir-op-fp` sub-ops: `m` the address registers of a memory source
;; of `bytes` bytes (`mem` is `rd`), else `x` the source; `y` is `dst`, but the
;; source of a store.
(define (fp-effects
  [cc : i64]
  [w : i64]
  [flags : i64]
  [m : i64]
  [x : i64]
  [y : i64]
  [mem : i64]
  [bytes : i64]) : MirEffects
  (let
    [vec? : bool (= flags mo.mir-fp-vec-flag)]
    [full : i64 (pick vec? 16 w)]
    (cond
      [(= cc mo.mir-fp-load) (xmm m 0 y rd full 1)]
      [(= cc mo.mir-fp-store) (xmm m y 0 wr full 1)]
      ;; `movss` and `movsd`, else the whole register.
      [(= cc mo.mir-fp-mov) (xmm 0 x y 0 (pick (= flags 1) w 16) 1)]
      [(and (= cc mo.mir-fp-logic) (= flags 0) (= x y)) (xmm 0 0 y 0 0 0)]
      [(or
          (= cc mo.mir-fp-arith)
          (= cc mo.mir-fp-minmax)
          (= cc mo.mir-fp-cmps)
          (= cc mo.mir-fp-logic))
        (xmm m (bit-or x y) y mem bytes 0)]
      ;; `xorps` with a 16-byte sign mask.
      [(= cc mo.mir-fp-neg) (xmm m y y rd 16 0)]
      [(= cc mo.mir-fp-sqrt) (xmm m x y mem bytes 0)]
      [(= cc mo.mir-fp-cmp)
        (MirEffects m 0 (bit-or x y) 0 0 0 wr mem bytes 0 0)]
      ;; `w` is the result's width, the source has the other one.
      [(= cc mo.mir-fp-cvt-ff) (xmm m x y mem (pick (= mem rd) (- 12 w) 0) 0)]
      [(= cc mo.mir-fp-cvt-i2f)
        (let
          [size : i64 (+ 4 (* 4 (bit-and flags 1)))]
          (xmm (bit-or m x) 0 y mem (pick (= mem rd) size 0) 0))]
      [(= cc mo.mir-fp-g2x) (xmm x 0 y 0 w 1)]
      [(= cc mo.mir-fp-cvt-f2i) (MirEffects 0 y x 0 0 0 0 0 0 0 0)]
      ;; `pmovmskb`, or a move.
      [(= cc mo.mir-fp-x2g)
        (MirEffects 0 y x 0 0 0 0 0 (pick vec? 0 w) (pick vec? 0 1) 0)]
      ;; Of a zero source the result is undefined, not the old value.
      [(= cc mo.mir-fp-bsr) (gp x y wr)]
      [else (unknown "fp sub-op " cc)])))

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
;; operands in AT&T order, sources first and the result last. `m`: the registers
;; of its memory operand.
(define (vec-effects [ins : (& mo.MirInstr)] [m : i64]) : MirEffects
  (let
    [row : i64 (mo.mir-vec-row ins)]
    [form (& (array-ref forms.vector-forms row))]
    [w : i64 (cast ins.width : i64)]
    [mem? : bool (= (cast ins.cc : i64) mo.mir-fp-vec-mem)]
    [sig : mo.MirVecSignature (mo.mir-vec-signature form w mem?)]
    [n : i64 sig.count]
    ;; Opmask bits, plus 8 to zero what they leave out.
    [mask : i64 (pick (< w mo.mir-fp-evex-width) 0 (bit-and w 15))]
    [maskmov? : bool (named? form "vmaskmovdqu")]
    [compare? : bool (named? form "comis ucomis ptest kortest ktest")]
    [move? : bool
      (and
        (= mask 0)
        (named? form "mov vmov kmov")
        (not (named? form "movmsk")))]
    ;; Legacy forms write their second operand: all but these also read it.
    [adds? : bool
      (match form.kind
        [(Legacy) (not (named? form "mov cvt sqrt pshufd pextr pmov"))]
        [_ (named? form "vfmadd vpternlog")])]
    ;; By register file: general, vector, opmask.
    [rs : (Array i64 3) (array 0 0 0)]
    [ws : (Array i64 3) (array 0 0 0)]
    [e : MirEffects (gp 0 0 (pick compare? wr 0))]
    (when (< sig.start 0) (unknown "no such form of vector row " row))
    (when
      (or mem? move?)
      (set! e.mem-bytes (vec-bytes form (pick (< w 64) w 64)))
      (set! e.copy (pick move? 1 0)))
    (when (> mask 0) (set! (array-ref rs 2) (bit (bit-and mask 7))))
    (let
      [at0 : i64
        (pick (= (string.string-ref (& form.signatures) sig.start) 'i') 1 0)]
      ;; Alike whatever is in the register that is both sources.
      [idiom? : bool
        (and
          (not mem?)
          (named? form "pxor xorp vpxor psub vpsub pandn vpandn pcmp vpcmp")
          (=
            (mo.mir-vec-operand ins at0 n)
            (mo.mir-vec-operand ins (+ at0 1) n)))]
      (for [at (it.range at0 n)]
        (let
          [class : char
            (string.string-ref (& form.signatures) (+ sig.start at))]
          [w? : bool (and (= at (- n 1)) (not compare?) (not maskmov?))]
          ;; A masked compare clears the opmask bits it leaves out. A store of
          ;; three operands has a vector mask.
          [keeps? : bool
            (or
              (and (> mask 0) (< mask 8) (!= class 'k'))
              (and (= class 'm') (= n 3)))]
          [r? : bool
            (or (and w? keeps?) (and (not idiom?) (or adds? (not w?))))]
          (if (= class 'm')
            (begin
              (set! e.mem (+ (pick r? rd 0) (pick w? wr 0)))
              (set! (array-ref rs 0) m))
            (let
              [reg : i64 (bit (mo.mir-vec-operand ins at n))]
              [file : i64
                (cond
                  [(or (= class 'd') (= class 'q')) 0]
                  [(= class 'k') 2]
                  [else 1])]
              (when
                r?
                (set! (array-ref rs file) (bit-or (array-ref rs file) reg)))
              (when w? (set! (array-ref ws file) reg)))))))
    ;; It stores at (%rdi).
    (when
      maskmov?
      (set! (array-ref rs 0) 0x0080)
      (set! e.mem rw)
      (set! e.mem-bytes 16))
    (set! e.gp-r (array-ref rs 0))
    (set! e.gp-w (array-ref ws 0))
    (set! e.xmm-r (array-ref rs 1))
    (set! e.xmm-w (array-ref ws 1))
    (set! e.k-r (array-ref rs 2))
    (set! e.k-w (array-ref ws 2))
    e))