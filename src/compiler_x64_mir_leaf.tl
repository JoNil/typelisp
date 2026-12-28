;; compiler_x64_mir_leaf.tl - Direct IR -> MirFunction -> binary lowering for
;; eligible scalar functions (leaf, framed, spilling, Phi, Alloc/AddrOf, and
;; direct Call/TailCall on Linux ELF64 and Windows COFF64).
(import compiler_backend_ir_prepare as be_prepare)
(import compiler_backend_copy_thunks as be_copy)
(import compiler_abi as abi)
(import compiler_ast_types as ast)
(import compiler_backend_calls as bc)
(import compiler_backend_div_magic as be_div)
(import compiler_backend_operands as bo)
(import compiler_backend_program_facts as bf)
(import compiler_backend_debug_tables as be_debug)
(import compiler_backend_simd as be_simd)
(import compiler_backend_state as bs)
(import compiler_builtin_ids as cbi)
(import compiler_intern as ci)
(import compiler_intern_state as cis)
(import compiler_ir_types as ir)

(defmacro (ir-ty [t : Expr]) : Expr
  `(ir.ir-type-unpack ,t))

(import compiler_liveness as live)
(import compiler_regalloc as regalloc)
(import compiler_tli_types as tli)
(import compiler_x64_mir_debug as mir_dbg)
(import compiler_x64_mir_effects as fx)
(import compiler_x64_mir_ipra as x64_ipra)
(import compiler_x64_encode_vector_forms as vf)
(import compiler_x64_mir_object as mo)
(import compiler_x64_mir_shrink as shrink)
(import compiler_x64_mir_wrap as wrap)
(import stdlib.arena)
(import stdlib.hashmap)
(import (hashmap.hashmap i64 i64) as lmap)
(import stdlib.iterator as it)
(import stdlib.io)
(import stdlib.option)
(import (option.option i64) as opt64)
(import stdlib.string as str)
(import stdlib.text_buf)
(import stdlib.vector)

;; Caller-saved GP bitmask (Linux SysV & Win64 Internal):
;; rax(0), rcx(1), rdx(2), rsi(6), rdi(7), r8(8), r9(9), r10(10), r11(11).
(define caller-gp-mask : i64
  0x0fc7)

;; Callee-saved GP bitmask (Linux SysV & Win64 Internal): rbx(3), r12..r15.
(define callee-gp-mask : i64
  0xf008)

;; %rax and %rdx, fixed by div/mul.
(define ar-div-mask : i64
  5)

;; Reg home encoding: >=0 GP reg, -1 dead, -2 Remat, -3 RematLoad, -4 Spill.
(define reg-dead : i64
  -1)
(define reg-remat : i64
  -2)
(define reg-remat-load : i64
  -3)
(define reg-spill : i64
  -4)
(define r-rax : i64
  abi.compiler-reg-id-rax)
(define r-rcx : i64
  abi.compiler-reg-id-rcx)
(define r-rsp : i64
  abi.compiler-reg-id-rsp)
(define r-rbp : i64
  abi.compiler-reg-id-rbp)
(define r-r8 : i64
  abi.compiler-reg-id-r8)
(define r-r9 : i64
  abi.compiler-reg-id-r9)
(define r-r10 : i64
  abi.compiler-reg-id-r10)
(define r-r11 : i64
  abi.compiler-reg-id-r11)
(define no-reg : i64
  mo.mir-no-reg)

;; A tail block after the body: a Phi edge (`abort?` false) or a cold abort
;; stub for instruction `dst-bi` of block `from-lbl` (`abort?` true).
(defstruct PhiTramp
  (from-lbl i64)
  (dst-bi i64)
  (mir-blk i64)
  (abort? bool)
  (aux i64)
  ;; `at + 1` in `ctx.earlier` when this stub is the abort of an earlier check
  ;; that a widened check's stub reruns, else 0.
  (earlier i64))

;; One entry of the record of the widened bounds check whose site key is `key`:
;; a check that ran before it in the source, at its index plus `offset`. The
;; entries of a key stand together, in program order. `site` is a value of
;; `abort-sites!`.
(defstruct EarlierCheck
  (key i64)
  (offset i64)
  (site i64))

(import (vector.vector PhiTramp core) as phi_tramps)
(import (vector.vector EarlierCheck core) as earlier_checks)
(import (vector.vector i64 core) as tail_ends)
(import (vector.vector mir_dbg.MirDebugParam core) as dbg_params)

;; Packed scalar type bitfield (`0` = invalid):
;; bits 0..3 = width (0|1|2|4|8), bit 4 = signed (16), bit 5 = unsigned-rel (32),
;; bit 6 = bool (64), bit 7 = unit/never (128), bit 8 = two-GP-word group (256),
;; bit 12 = 128-bit SSE2 vector (4096), bit 13 = non-NaN vector lanes (8192),
;; bit 14 = 256-bit AVX2 vector (16384), bit 15 = 512-bit AVX-512 vector
;; (32768), bit 16 = AVX-512 opmask (65536).
(defstruct ScanInfo
  (ok bool)
  ;; `at-instr` of the instruction that made `ok` false, 0 for none.
  (bad i64)
  (var-refs (__tl_dyn-array bool))
  (var-written (__tl_dyn-array bool))
  (use-counts (__tl_dyn-array i64))
  (var-tys (__tl_dyn-array i64))
  (force-stack (__tl_dyn-array bool))
  (addr-words (__tl_dyn-array i64))
  (blk-phi-end (__tl_dyn-array i64))
  (lbl-to-blk lmap.Map)
  (b0-hit? bool)
  ;; Some block branches to itself or to a block before it.
  (loop? bool)
  (var-shift? bool)
  (has-calls? bool)
  (has-real-calls? bool)
  (has-atomic? bool)
  (has-sys? bool)
  (has-alloc? bool)
  (has-addrof? bool)
  ;; Per block: a frame address may reach a tail transfer there.
  (tail-frame (__tl_dyn-array bool))
  (has-phis? bool)
  (max-out-bytes i64)
  (var-div? bool)
  (ppos (__tl_dyn-array i64))
  (in-words i64)
  (has-mem-param? bool))

(defstruct LeafCtx
  (bases i64)
  (win? bool)
  (regs (__tl_dyn-array i64))
  (regs1 (__tl_dyn-array i64))
  (slots (__tl_dyn-array i64))
  (remats (__tl_dyn-array ir.CompilerIrValue))
  (remats1 (__tl_dyn-array ir.CompilerIrValue))
  (remat-loads (__tl_dyn-array i64))
  (tys (__tl_dyn-array i64))
  (uses (__tl_dyn-array i64))
  (sb (__tl_dyn-array i64))
  ;; Per var: 1 for a `bit_and` count mask its shifts apply themselves
  ;; (be_prepare.compiler-backend-shift-count-mask-free); it emits as a move.
  (mf (__tl_dyn-array i64))
  ;; Per var, the SSE2 sign-bit plan code of an i64x2 compare
  ;; (`vec-sign-bits`); empty when none.
  (vsb (__tl_dyn-array i64))
  ;; Per var of a vector function, its defs a branch on it
  ;; directly follows (`branch-pairs`); empty otherwise.
  (fbr (__tl_dyn-array i64))
  (blk-phi-end (__tl_dyn-array i64))
  (lbls lmap.Map)
  (ret-ty i64)
  (used i64)
  (s1 i64)
  (s2 i64)
  (boff i64)
  (sub-bytes i64)
  (saved-regs (Array i64 8))
  (saved-cnt i64)
  (anchor? bool)
  (in-stack-args i64)
  (has-mem-param? bool)
  (tail-frame (__tl_dyn-array bool))
  (ipra-ctx i64)
  (cur-scc i64)
  (sites lmap.Map)
  (fsec? bool)
  (fname i64)
  (compact? bool)
  (cold? bool)
  (daddr (__tl_dyn-array MirAddr))
  (calls? bool)
  ;; Block layout: IR block `bi` is MIR block `pos[bi] + boff`, and `order`
  ;; is the inverse.
  (pos (__tl_dyn-array i64))
  (order (__tl_dyn-array i64))
  (wr wrap.Wrap)
  ;; Per block, the registers its switch may not rebase its index in.
  (sw-out (__tl_dyn-array i64))
  ;; Homes whose values die at the instruction being lowered.
  (dying i64)
  ;; Per var, 1 when only Loads write it (`load-vars`).
  (ld (__tl_dyn-array i64))
  ;; Single-block leaf self-loop hoisted wide imm64 constants.
  (hoist-loop i64)
  (hoist-cnt i64)
  (hoist-regs (Array i64 4))
  (hoist-vals (Array i64 4))
  (in-hoist? bool)
  ;; Base rsp-relative offset of two pre-allocated 8-byte emergency scratch
  ;; save/restore slots, or `no-slot` when none were needed.
  (emerg-off i64)
  ;; The lane buffer of predicated accesses (`lane-buffer-bytes`), or `no-slot`.
  (lane-off i64)
  ;; When true, `lower-ins!` lowers only instruction `ii` with no multi-instr
  ;; fusion (used for exact single-instr retry and emergency scratch borrow).
  (no-fuse? bool)
  (main? bool)
  (c-export? bool)
  ;; XMM0..15 home bitmask and Win64 callee-save XMM6..15 layout.
  (used-xmm i64)
  (saved-xmms (Array i64 10))
  (saved-xmm-cnt i64)
  (xmm-save-off i64)
  (gp-save-off i64)
  (win-framed? bool)
  ;; Per-Gep folded byte displacement from pre-regalloc `fold-gep-offsets`.
  (gep-disp (__tl_dyn-array i64))
  ;; Crypto symbols preserve constant-time, wipe, and atomic-ticket asm shapes.
  (crypto? bool)
  (o2? bool)
  ;; The function's vector width in bytes, or 0.
  (vw i64)
  (earlier earlier_checks.Vec))

;; The LeafCtx fields of these names as code without the frame sees them:
;; nothing saved, %rsp as the caller left it.
(defstruct Homes
  (regs (__tl_dyn-array i64))
  (regs1 (__tl_dyn-array i64))
  (slots (__tl_dyn-array i64))
  (daddr (__tl_dyn-array MirAddr))
  (used i64)
  (s1 i64)
  (s2 i64)
  (sub-bytes i64)
  (saved-cnt i64))

(define (homes-new [vars : i64]) : Homes
  (Homes
    (__tl_make-array i64 vars)
    (__tl_make-array i64 vars)
    (__tl_make-array i64 vars)
    (__tl_make-array MirAddr 0)
    0
    -1
    -1
    0
    0))

(defstruct ClobberAcc
  (gp i64)
  (xmm i64)
  (fail-closed? bool))

(defstruct MirAddr
  (ok bool)
  (extern? bool)
  (base i64)
  (idx i64)
  (scale i64)
  (disp i64))

(defstruct O2Plan
  (fail-reason i64)
  (blocks ir.CompilerIrBlockList)
  (vars i64)
  (asgn regalloc.CompilerRegAssignmentTable)
  ;; The legacy frame slot of each variable's lowest word, or empty.
  (color (__tl_dyn-array i64))
  (params ir.CompilerIrParamSeq)
  (gep-disp (__tl_dyn-array i64))
  ;; Loop depth of each planned block; empty when unknown (a SIMD plan).
  (loop-depths (__tl_dyn-array i64))
  ;; The function's vector width in bytes, or 0.
  (vec-bytes i64))

;; Two-word group (`String`, slice refs, 16-B all-GP register groups): word0 at
;; the home's low slot / first register, word1 at +8 / second register.
(define grp-t : i64
  264)

(define (grp? [t : i64]) : bool
  (!= (bit-and t 256) 0))

(define (ty-w [t : i64]) : i64
  (bit-and t 15))

(define (ty-s [t : i64]) : i64
  (bit-and (shr t 4) 1))

(define (ty-u? [t : i64]) : bool
  (!= (bit-and t 32) 0))

(define (ty-b? [t : i64]) : bool
  (!= (bit-and t 64) 0))

;; Scalar float (`f32` = 516, `f64` = 520) and per-word SSE class bits (10, 11)
;; for two-word register groups (`RegisterGroup 2 mask`).
(define ty-f32 : i64
  516)
(define ty-f64 : i64
  520)

(define (ty-f? [t : i64]) : bool
  (!= (bit-and t 512) 0))

(define (grp-word-f? [t : i64] [k : i64]) : bool
  (!= (bit-and t (shl 1024 k)) 0))

(define (grp-has-sse? [t : i64]) : bool
  (!= (bit-and t 3072) 0))

;; A 128-bit SSE2 vector in one XMM home (bit 12), of the integer domain (width
;; 8) or the float domain (width 4), whatever its lanes: an instruction names
;; its own element type.
(define ty-vi : i64
  4104)
(define ty-vf : i64
  4100)

(define (ty-v? [t : i64]) : bool
  (!= (bit-and t 4096) 0))

(define (ty-vf? [t : i64]) : bool
  (and (ty-v? t) (= (ty-w t) 4)))

;; Bit 13 of a vector type: every lane provably non-NaN (a single-def splat of
;; a non-NaN float literal, or a single-def copy of one).
(define ty-vnn : i64
  8192)

;; Bit 14 of a vector type: the whole 256-bit YMM register (AVX2), VEX
;; encoded.
(define ty-vy : i64
  16384)

(define (ty-vy? [t : i64]) : bool
  (!= (bit-and t ty-vy) 0))

;; Bit 15 of a vector type: the whole 512-bit ZMM register (AVX-512), EVEX
;; encoded.
(define ty-vz : i64
  32768)

(define (ty-vz? [t : i64]) : bool
  (!= (bit-and t ty-vz) 0))

;; Bit 16 of a ZMM type: a lane mask in an opmask register (k1-k7), one bit
;; per lane.
(define ty-vk : i64
  65536)

(define (ty-vk? [t : i64]) : bool
  (!= (bit-and t ty-vk) 0))

;; Whether vector type `t` is VEX/EVEX only (YMM or ZMM).
(define (ty-vw? [t : i64]) : bool
  (!= (bit-and t (bit-or ty-vy ty-vz)) 0))

;; Whether vector types `a` and `b` name the same register: a bit cast of whole
;; vectors is no instruction, so an integer reader may take a float vector as it
;; is, and the other way around.
(define (same-vreg? [a : i64] [b : i64]) : bool
  (= (bit-or a (bit-xor ty-vi ty-vf)) (bit-or b (bit-xor ty-vi ty-vf))))

;; A vector type's lane class (`ty-vi` / `ty-vf`) without its width, mask and
;; non-NaN bits.
(define (vbase [t : i64]) : i64
  (bit-and t (bit-not (bit-or (bit-or ty-vy ty-vnn) (bit-or ty-vz ty-vk)))))

;; Element types of a vector instruction, one bit each, so a set of them is one
;; value.
(define el-i8 : i64
  1)
(define el-i16 : i64
  4)
(define el-i32 : i64
  16)
(define el-i64 : i64
  64)
(define el-f32 : i64
  256)
(define el-f64 : i64
  512)
(define el-bool : i64
  1024)

;; Both signs of one width, and larger sets.
(define el-8 : i64
  3)
(define el-16 : i64
  12)
(define el-32 : i64
  48)
(define el-64 : i64
  192)
(define el-int : i64
  255)
(define el-unsigned : i64
  170)
(define el-float : i64
  768)

(define (elem-of [ty : (& ast.AstType)]) : i64
  (match ty
    [(I8) el-i8]
    [(U8) 2]
    [(I16) el-i16]
    [(U16) 8]
    [(I32) el-i32]
    [(U32) 32]
    [(I64) el-i64]
    [(U64) 128]
    [(F32) el-f32]
    [(F64) el-f64]
    [(Bool) el-bool]
    [_ 0]))

(define (el-in? [e : i64] [set : i64]) : bool
  (!= (bit-and e set) 0))

;; The bytes of an `e` element in memory.
(define (elem-bytes [e : i64]) : i64
  (cond
    [(el-in? e (bit-or el-8 el-bool)) 1]
    [(el-in? e el-16) 2]
    [(el-in? e (bit-or el-32 el-f32)) 4]
    [else 8]))

;; The scalar type of a float element.
(define (elem-fp-ty [e : i64]) : i64
  (pick (= e el-f32) ty-f32 ty-f64))

;; The vector type of a `lanes` x `elem` SPMD shape MIR lowers, or 0: a whole
;; SSE2, AVX2 or AVX-512 register. `bool` lanes are masks (`val-ty`).
(define (vec-ty [lanes : i64] [elem : (& ast.AstType)]) : i64
  (let
    [e : i64 (elem-of elem)]
    [base : i64 (pick (el-in? e el-float) ty-vf ty-vi)]
    [bytes : i64 (* lanes (elem-bytes e))]
    (cond
      [(or (= e 0) (= e el-bool)) 0]
      [(= bytes 16) base]
      [(= bytes 32) (bit-or base ty-vy)]
      [(= bytes 64) (bit-or base ty-vz)]
      [else 0])))

;; `vec-ty`, or for `bool` the type of a mask, in a function of `vw`-byte
;; vectors.
(define (val-ty [lanes : i64] [elem : (& ast.AstType)] [vw : i64]) : i64
  (if (= (elem-of elem) el-bool)
    (mask-ty lanes vw)
    (vec-ty lanes elem)))

;; The type of a `lanes`-lane mask in a function of `vw`-byte vectors, or 0:
;; all-ones or zero per lane of a whole integer vector, or an AVX-512 opmask.
(define (mask-ty [lanes : i64] [vw : i64]) : i64
  (cond
    [(or (<= lanes 0) (> (/ vw lanes) 8) (!= (% vw lanes) 0)) 0]
    [(= vw 64) (bit-or ty-vi (bit-or ty-vz ty-vk))]
    [(= vw 32) (bit-or ty-vi ty-vy)]
    [else ty-vi]))

;; Whether `t` is a type of lane masks: of a vector, any integer one.
(define (mask-ty? [t : i64]) : bool
  (and (= (vbase t) ty-vi) (= (ty-vz? t) (ty-vk? t))))

;; The type of the mask of a `lanes`-lane compare, access or select of `elem`.
(define (mask-of [lanes : i64] [elem : (& ast.AstType)]) : i64
  (let
    [t : i64 (vec-ty lanes elem)]
    (cond
      [(= t 0) 0]
      [(ty-vz? t) (bit-or ty-vi (bit-or ty-vz ty-vk))]
      [else (bit-or ty-vi (bit-and t ty-vy))])))

;; The register bytes of vector type `t` (16 XMM, 32 YMM, 64 ZMM), or 0.
(define (vty-bytes [t : i64]) : i64
  (cond [(not (ty-v? t)) 0] [(ty-vy? t) 32] [(ty-vz? t) 64] [else 16]))

;; The frame bytes of a variable of type `t`: a pair takes two words, a vector
;; its register's width, and an opmask one word.
(define (home-bytes [t : i64]) : i64
  (cond [(grp? t) 16] [(ty-vk? t) 8] [(ty-v? t) (vty-bytes t)] [else 8]))

(define (gp-reg? [r : i64]) : bool
  (and (>= r 0) (< r 16)))

(define (xmm-reg? [r : i64]) : bool
  (and (>= r 32) (< r 48)))

(define (xmm-idx [r : i64]) : i64
  (- r 32))

;; An opmask home: `48 + k` for k1-k7 (`assign-o2-from-plan!`).
(define (k-reg? [r : i64]) : bool
  (and (> r 48) (< r 56)))

(define (k-idx [r : i64]) : i64
  (- r 48))

;; Group return register location (`kind`: 0 GP, 2 XMM) for word `k` (0 or 1).
(define (group-ret-kind [t : i64] [k : i64]) : i64
  (pick (grp-word-f? t k) 2 0))

(define (group-ret-val [t : i64] [k : i64]) : i64
  (let
    [w0f : bool (grp-word-f? t 0)]
    [w1f : bool (grp-word-f? t 1)]
    (cond
      [(= k 0) 0]
      [w1f (pick w0f 1 0)]
      [else (pick w0f r-rax abi.compiler-reg-id-rdx)])))

(define (fp-ins!
  [b : (&mut mo.MirFnBuilder)]
  [w : i64]
  [cc : i64]
  [d : i64]
  [s1 : i64]
  [s2 : i64]
  [sc : i64]
  [fl : i64]
  [imm : i64]) : unit
  (mo.mir-fn-builder-push-instr! b mo.mir-op-fp w cc d s1 s2 sc fl imm))

(define (fp-load-rsp!
  [b : (&mut mo.MirFnBuilder)]
  [w : i64]
  [dx : i64]
  [off : i64]) : unit
  (fp-ins! b w mo.mir-fp-load dx r-rsp no-reg 0 0 off))

(define (fp-store-rsp!
  [b : (&mut mo.MirFnBuilder)]
  [w : i64]
  [sx : i64]
  [off : i64]) : unit
  (fp-ins! b w mo.mir-fp-store no-reg r-rsp sx 0 0 off))

(define (fp-load-addr!
  [b : (&mut mo.MirFnBuilder)]
  [w : i64]
  [dx : i64]
  [a : MirAddr]) : unit
  (fp-ins! b w mo.mir-fp-load dx a.base a.idx a.scale 0 a.disp))

(define (fp-store-addr!
  [b : (&mut mo.MirFnBuilder)]
  [w : i64]
  [a : MirAddr]
  [sx : i64]) : unit
  (fp-ins! b w mo.mir-fp-store a.idx a.base sx a.scale 0 a.disp))

(define (fp-mov! [b : (&mut mo.MirFnBuilder)] [w : i64] [dx : i64] [sx : i64]) : unit
  (when (!= dx sx) (fp-ins! b w mo.mir-fp-mov dx sx 0 0 0 0)))

(define (fp-g2x! [b : (&mut mo.MirFnBuilder)] [w : i64] [dx : i64] [sgp : i64]) : unit
  (fp-ins! b w mo.mir-fp-g2x dx sgp 0 0 0 0))

(define (fp-x2g! [b : (&mut mo.MirFnBuilder)] [w : i64] [dgp : i64] [sx : i64]) : unit
  (fp-ins! b w mo.mir-fp-x2g dgp sx 0 0 0 0))

(define (pick [c : bool] [a : i64] [b : i64]) : i64
  (if c
    a
    b))

(define (gp-home-ok? [r : i64]) : bool
  (and (>= r 0) (< r 16) (!= r r-rsp) (!= r r-rbp)))

(define (reg-skip? [r : i64]) : bool
  (or (= r reg-dead) (= r reg-remat) (= r reg-remat-load)))

(define (mov!
  [b : (&mut mo.MirFnBuilder)]
  [op : i64]
  [w : i64]
  [d : i64]
  [s : i64]
  [fl : i64]
  [imm : i64]) : unit
  (mo.mir-fn-builder-push-instr! b op w 0 d s 0 0 fl imm))

(define (rr! [b : (&mut mo.MirFnBuilder)] [d : i64] [s : i64]) : unit
  (mov! b mo.mir-op-mov-rr 8 d s 0 0))

(define (alu!
  [b : (&mut mo.MirFnBuilder)]
  [op : i64]
  [w : i64]
  [cc : i64]
  [d : i64]
  [s : i64]
  [imm : i64]) : unit
  (mo.mir-fn-builder-push-instr! b op w cc d s 0 0 0 imm))

(define (cmp!
  [b : (&mut mo.MirFnBuilder)]
  [op : i64]
  [w : i64]
  [s1 : i64]
  [s2 : i64]
  [imm : i64]) : unit
  (mo.mir-fn-builder-push-instr! b op w 0 0 s1 s2 0 0 imm))

(define (br! [b : (&mut mo.MirFnBuilder)] [op : i64] [cc : i64] [tgt : i64]) : unit
  (mo.mir-fn-builder-push-instr! b op 0 cc 0 0 0 0 0 tgt))

(define (br-fl!
  [b : (&mut mo.MirFnBuilder)]
  [op : i64]
  [cc : i64]
  [fl : i64]
  [tgt : i64]) : unit
  (mo.mir-fn-builder-push-instr! b op 0 cc 0 0 0 0 fl tgt))

(define (mem!
  [b : (&mut mo.MirFnBuilder)]
  [op : i64]
  [w : i64]
  [d : i64]
  [s1 : i64]
  [s2 : i64]
  [sc : i64]
  [fl : i64]
  [imm : i64]) : unit
  (mo.mir-fn-builder-push-instr! b op w 0 d s1 s2 sc fl imm))

(define (push-reg! [b : (&mut mo.MirFnBuilder)] [r : i64]) : unit
  (mo.mir-fn-builder-push-instr! b mo.mir-op-push-r 8 0 0 r 0 0 0 0))

(define (pop-reg! [b : (&mut mo.MirFnBuilder)] [r : i64]) : unit
  (mo.mir-fn-builder-push-instr! b mo.mir-op-pop-r 8 0 r 0 0 0 0 0))

(define (rsp-load! [b : (&mut mo.MirFnBuilder)] [d : i64] [off : i64]) : unit
  (mem! b mo.mir-op-load 8 d r-rsp no-reg 0 0 off))

(define (rsp-store-r! [b : (&mut mo.MirFnBuilder)] [r : i64] [off : i64]) : unit
  (mem! b mo.mir-op-store-r 8 no-reg r-rsp r 0 0 off))

(define (mem-imm!
  [b : (&mut mo.MirFnBuilder)]
  [op : i64]
  [w : i64]
  [base : i64]
  [idx : i64]
  [sc : i64]
  [disp : i64]
  [imm : i64]) : unit
  (let
    [d : i64 (pick (= op mo.mir-op-store-i) idx 0)]
    [s2 : i64 (pick (= op mo.mir-op-store-i) 0 idx)]
    (cond
      [(= base mo.mir-rip-reg)
        (let
          [off : i64 (bit-and disp 0xffffffff)]
          (mem!
            b
            op
            w
            d
            base
            s2
            (/ off 8)
            1
            (mo.mir-pack-disp-imm (shr disp 32) imm)))]
      [(and (= disp 0) (!= op mo.mir-op-alu-mi))
        (mem! b op w d base s2 sc 0 imm)]
      [else (mem! b op w d base s2 sc 1 (mo.mir-pack-disp-imm disp imm))])))

;; Whether `disp` can be the displacement off `base`. Off a local symbol that is
;; up to 16 MiB (small code model); off an extern symbol it is capped at 64 KiB
;; because a static link may place an imported symbol near 2 GiB.
(define (disp-ok? [base : i64] [extern? : bool] [disp : i64]) : bool
  (if (= base mo.mir-rip-reg)
    (and
      (= (bit-and disp 0xff000000) 0)
      (or (not extern?) (<= (bit-and disp 0xffffffff) 65536)))
    (imm32? disp)))

;; `cmp $imm, a` at width `w`.
(define (cmp-mem-imm!
  [b : (&mut mo.MirFnBuilder)]
  [w : i64]
  [a : MirAddr]
  [imm : i64]) : unit
  (mem-imm! b mo.mir-op-cmp-mi w a.base a.idx a.scale a.disp imm))

;; Whether `mem-imm!` takes the displacement `disp` off `base`.
(define (imm-disp? [base : i64] [disp : i64]) : bool
  (if (= base mo.mir-rip-reg)
    (= (bit-and disp 0xfffff807) 0)
    (imm32? disp)))

(define (rsp-store-i! [b : (&mut mo.MirFnBuilder)] [imm : i64] [off : i64]) : unit
  (mem-imm! b mo.mir-op-store-i 8 r-rsp no-reg 0 off imm))

(define (rsp-sub-i! [b : (&mut mo.MirFnBuilder)] [n : i64]) : unit
  (alu! b mo.mir-op-alu-ri 8 mo.mir-alu-sub r-rsp 0 n))

(define (rsp-touch! [b : (&mut mo.MirFnBuilder)]) : unit
  (mem! b mo.mir-op-test-mi 1 no-reg r-rsp 0 0 0 0))

(define (rsp-alu-rm!
  [b : (&mut mo.MirFnBuilder)]
  [w : i64]
  [ak : i64]
  [dr : i64]
  [disp : i64]) : unit
  (mo.mir-fn-builder-push-instr!
    b
    mo.mir-op-alu-rm
    w
    ak
    dr
    r-rsp
    no-reg
    0
    0
    disp))

(define (mk-ins
  [op : i64]
  [w : i64]
  [d : i64]
  [s1 : i64]
  [s2 : i64]
  [fl : i64]
  [imm : i64]) : mo.MirInstr
  (mo.MirInstr
    (cast op : u8)
    (cast w : u8)
    (cast 0 : u8)
    (cast d : u8)
    (cast s1 : u8)
    (cast s2 : u8)
    (cast 0 : u8)
    (cast fl : u8)
    imm))

(define (ty-of
  [bases : i64]
  [pi : bs.CompilerBackendProgramIndex]
  [ty : (& ast.AstType)]
  [allow-unit : bool]) : i64
  (match ty
    [(or (Region _ inner) (Invalidate _ inner))
      (let
        [u : ast.AstType (ast.ast-type-segment-bases-get bases inner)]
        (ty-of bases pi (& u) allow-unit))]
    [(I64) 24]
    [(U64) 40]
    [(I32) 20]
    [(U32) 36]
    [(I16) 18]
    [(U16) 34]
    [(I8) 17]
    [(U8) 33]
    [(F32) ty-f32]
    [(F64) ty-f64]
    [(Bool) 65]
    [(Char) 33]
    [(or (Ptr _) (MutPtr _) (Box _) (CFunc _ _) (Func _ _)) 8]
    [(or (Ref _ inner) (MutRef _ inner))
      (pick (ast.ast-type-segment-bases-fat-referent? bases inner) grp-t 8)]
    [(String) grp-t]
    [(or (Unit) (Never)) (pick allow-unit 128 0)]
    [(or (DynArray _) (Array _ _) (Tuple _) (Struct _) (StructArgs _ _) (Enum _)
         (EnumArgs _ _))
      (match (bf.compiler-backend-group-representation-kind bases pi ty)
        [(RegisterGroup cnt mask)
          (pick
            (and (= cnt 2) (>= mask 0) (<= mask 3))
            (+ grp-t (shl mask 10))
            0)]
        ;; Ordinary structs/aggregates and SysV private-memory transport structs
        ;; (`__tl_internal_abi_mem_s*`) travel as 8-byte GP pointers.
        [_ 8])]
    [_ 0]))

;; A `unit` or `never` value: it has no size and nothing to observe. As a
;; parameter or an argument it still takes one GP word, whose value is
;; unspecified. No var of such a type has a type code or a home.
(define (unit-ty? [bases : i64] [ty : (& ast.AstType)]) : bool
  (match ty
    [(or (Unit) (Never)) true]
    [(or (Region _ inner) (Invalidate _ inner))
      (let
        [u : ast.AstType (ast.ast-type-segment-bases-get bases inner)]
        (unit-ty? bases (& u)))]
    [_ false]))

;; A type a parameter, an argument or a stored value can have.
(define (arg-ty-ok?
  [bases : i64]
  [pi : bs.CompilerBackendProgramIndex]
  [ty : (& ast.AstType)]) : bool
  (or (!= (ty-of bases pi ty false) 0) (unit-ty? bases ty)))

(define (cty
  [ctx : (& LeafCtx)]
  [pi : bs.CompilerBackendProgramIndex]
  [ty : (& ast.AstType)]) : i64
  (ty-of ctx.bases pi ty false))

(define (tok?
  [bases : i64]
  [pi : bs.CompilerBackendProgramIndex]
  [ty : (& ast.AstType)]) : bool
  (let
    [t : i64 (ty-of bases pi ty false)]
    (and (!= t 0) (not (grp? t)))))

;; Scalar, a 16-byte group (the only group size Load/StorePtr move), or a unit,
;; which moves nothing.
(define (gtok?
  [bases : i64]
  [pi : bs.CompilerBackendProgramIndex]
  [ty : (& ast.AstType)]) : bool
  (let
    [t : i64 (ty-of bases pi ty false)]
    (if (= t 0)
      (unit-ty? bases ty)
      (or (not (grp? t)) (= (bo.compiler-backend-type-size bases ty) 16)))))

(define (crypto-sym? [sym : (& str)] [raw : (& str)]) : bool
  (or
    (str.is-string-prefix-at sym "_tl_stdlib_crypto_" 0)
    (str.is-string-prefix-at sym "_tl_crypto_" 0)
    (str.is-string-prefix-at raw "stdlib.crypto." 0)
    (str.is-string-prefix-at raw "stdlib_crypto_" 0)
    (str.is-string-prefix-at raw "crypto." 0)
    (str.is-string-prefix-at raw "crypto_" 0)
    (str.is-string-prefix-at raw "_tl_stdlib_crypto_" 0)
    (str.is-string-prefix-at raw "_tl_crypto_" 0)))

(define (var-ok? [id : i64] [vars : i64]) : bool
  (and (>= id 0) (< id vars)))

(define (val-ok? [v : (& ir.CompilerIrValue)] [vars : i64]) : bool
  (match v
    [(Var id) (var-ok? id vars)]
    [(or (I64 _) (F64 _) (Bool _) (Char _) (Unit) (GlobalAddr _) (StrDesc _)
         (String _) (Bytes _) (Function _))
      true]))

(define (ptr-ok? [v : (& ir.CompilerIrValue)] [vars : i64]) : bool
  (match v
    [(Var id) (var-ok? id vars)]
    [(or (GlobalAddr _) (StrDesc _) (String _) (Bytes _) (Function _) (I64 _))
      true]
    [_ false]))

(define (imm32? [n : i64]) : bool
  (and (>= n (- 0 2147483648)) (<= n 2147483647)))

(define (mask-w [n : i64] [w : i64]) : i64
  (cond
    [(= w 1) (bit-and n 0xff)]
    [(= w 2) (bit-and n 0xffff)]
    [(= w 4) (bit-and n 0xffffffff)]
    [else n]))

(define (norm-imm [n : i64] [t : i64]) : i64
  (let
    [w : i64 (ty-w t)]
    (cond
      [(ty-b? t) (pick (= n 0) 0 1)]
      [(= (ty-s t) 0) (mask-w n w)]
      [(= w 4) (cast (cast n : i32) : i64)]
      [(= w 2) (cast (cast n : i16) : i64)]
      [(= w 1) (cast (cast n : i8) : i64)]
      [else n])))

(define (const-val [v : (& ir.CompilerIrValue)]) : opt64.Option
  (match v
    [(I64 n) (Some n)]
    [(Bool b) (Some (pick b 1 0))]
    [(Char c) (Some (bs.compiler-backend-char-code c))]
    [(Unit) (Some 0)]
    [_ (None)]))

(define (scale-shift [sc : i64]) : i64
  (cond [(= sc 1) 0] [(= sc 2) 1] [(= sc 4) 2] [(= sc 8) 3] [else -1]))

(define (first-free [mask : i64]) : i64
  (for [r (it.range 0 16)]
    (when (!= (bit-and mask (shl 1 r)) 0) (return r)))
  -1)

(define (cmp-cc [op : (& ir.CompilerIrBinOp)] [uns : bool]) : i64
  (match op
    [(or (Eq) (BitTestEq)) 4]
    [(or (Ne) (BitTestNe)) 5]
    [(Lt) (pick uns 2 12)]
    [(Le) (pick uns 6 14)]
    [(Gt) (pick uns 7 15)]
    [(Ge) (pick uns 3 13)]
    [_ -1]))

(define (swap-cc [cc : i64]) : i64
  (cond [(or (= cc 4) (= cc 5)) cc] [(< cc 8) (- 9 cc)] [else (- 27 cc)]))

(define (alu-kind [op : (& ir.CompilerIrBinOp)]) : i64
  (match op
    [(Add) mo.mir-alu-add]
    [(Sub) mo.mir-alu-sub]
    [(or (And) (BitAnd)) mo.mir-alu-and]
    [(or (Or) (BitOr)) mo.mir-alu-or]
    [(BitXor) mo.mir-alu-xor]
    [(Mul) 5]
    [_ -1]))

(define (var-w [ctx : (& LeafCtx)] [id : i64]) : i64
  (let
    [t : i64 (array-ref ctx.tys id)]
    (pick (!= t 0) (ty-w t) 1)))

;; A faithful copy: an unsupported value (a function reference, a string, an
;; f64) must stay unsupported so `val-ok?` rejects it rather than read as 0.
(define (copy-val [v : (& ir.CompilerIrValue)]) : ir.CompilerIrValue
  (match v
    [(Var id) (ir.CompilerIrValue.Var id)]
    [(I64 n) (ir.CompilerIrValue.I64 n)]
    [(Bool b) (ir.CompilerIrValue.Bool b)]
    [(Char c) (ir.CompilerIrValue.Char c)]
    [(GlobalAddr g) (ir.CompilerIrValue.GlobalAddr g)]
    [(Unit) (ir.CompilerIrValue.Unit)]
    [_ (deref v)]))

(define (call-arg-at [args : (& ir.CompilerIrCallArgs)] [i : i64]) : ir.CompilerIrValue
  (match args
    [(One v) (copy-val v)]
    [(Two p)
      (if (= i 0)
        (copy-val (& p.first))
        (copy-val (& p.second)))]
    [(Array vals) (copy-val (& (array-ref vals i)))]
    [(Sret sret) (copy-val (& (array-ref sret.values i)))]
    [(Nil) (ir.CompilerIrValue.Unit)]))

;; Place one argument of one GP word, or two for a group, at `cur` =
;; [register index, stack slot] as the legacy bank walk
;; (`compiler-backend-abi-bank-step!`) does. Returns the first word's code: code
;; Per-word argument/parameter placement code:
;;   <= -2   -> SysV memory-class stack block starting at slot (-2 - c)
;;   -1      -> no word: the size and `(Unit)` marker of a C memory argument
;;   0..63   -> GP ABI argument register index c
;;   64..127 -> XMM ABI argument register index (c - 64)
;;   >= 128  -> stack slot index (c - 128)
;;   >= pos-cell0 -> cell of a vector SPMD helper's argument block (c - pos-cell0)
(define pos-cell0 : i64
  4294967296)

(define (pos-is-cell? [c : i64]) : bool
  (>= c pos-cell0))

(define (pos-mem-code [slot : i64]) : i64
  (- -2 slot))

(define (pos-is-mem? [c : i64]) : bool
  (<= c -2))

(define (pos-mem-idx [c : i64]) : i64
  (- -2 c))

(define (private-mem-slots [size : i64]) : i64
  (/ (+ size 7) 8))

(define (private-mem-size [bases : i64] [sysv? : bool] [ty : (& ast.AstType)]) : i64
  (if sysv?
    (bf.compiler-backend-abi-memory-size-ref bases ty)
    0))

(define (private-mem-arg-size
  [bases : i64]
  [sysv? : bool]
  [c-abi? : bool]
  [ptypes : (& ast.AstTypeList)]
  [idx : i64]) : i64
  (if (and sysv? (not c-abi?) (< idx ptypes.len))
    (let
      [pt : ast.AstType
        (ast.ast-type-segment-bases-get bases (array-ref ptypes.slots idx))]
      (bf.compiler-backend-abi-memory-size-ref bases (& pt)))
    0))

(define (private-memory-args?
  [bases : i64]
  [fa : abi.CompilerRegTargetAbi]
  [conv : abi.CompilerCallConvention]
  [c-abi? : bool]
  [ptypes : (& ast.AstTypeList)]
  [ac : i64]) : bool
  (let
    [sysv? : bool (abi.compiler-abi-aggregate-eightbyte-classes? fa conv)]
    (when (or (not sysv?) c-abi?) (return false))
    (for [i (it.range 0 ac)]
      (when
        (> (private-mem-arg-size bases sysv? c-abi? ptypes i) 0)
        (return true))))
  false)

(define (pos-is-gp? [c : i64]) : bool
  (and (>= c 0) (< c 64)))

(define (pos-is-xmm? [c : i64]) : bool
  (and (>= c 64) (< c 128)))

(define (pos-is-stk? [c : i64]) : bool
  (and (>= c 128) (< c pos-cell0)))

(define (pos-xmm-idx [c : i64]) : i64
  (- c 64))

(define (pos-stk-idx [c : i64]) : i64
  (- c 128))

;; Assign placement codes for one scalar, 2-word group, or SysV private-memory
;; argument of packed type `t` (and byte size `mem-size` when private-memory),
;; updating `cur = [int_or_pos_idx, flt_idx, stk_idx]`, writing word 0/1
;; codes into `pos[2*idx]` and `pos[2*idx + 1]` when `pos` is long enough.
(define (arg-step!
  [indep? : bool]
  [sysv? : bool]
  [gp-rcnt : i64]
  [fp-rcnt : i64]
  [t : i64]
  [mem-size : i64]
  [cur : (&mut cur (Array i64 3))]
  [pos : (&mut (__tl_dyn-array i64))]
  [idx : i64]) : unit
  (let
    [c0 : i64 0]
    [c1 : i64 0]
    (cond
      [(> mem-size 0)
        (let
          [s : i64 (array-ref cur 2)]
          (set! c0 (pos-mem-code s))
          (set! c1 c0)
          (set! (array-ref cur 2) (+ s (private-mem-slots mem-size))))]
      [(grp? t)
        (let
          [w0f : bool (grp-word-f? t 0)]
          [w1f : bool (grp-word-f? t 1)]
          (if indep?
            (let
              [ngp : i64 (+ (pick w0f 0 1) (pick w1f 0 1))]
              [nfp : i64 (+ (pick w0f 1 0) (pick w1f 1 0))]
              [ig : i64 (array-ref cur 0)]
              [ifp : i64 (array-ref cur 1)]
              (if (and sysv? (<= (+ ig ngp) gp-rcnt) (<= (+ ifp nfp) fp-rcnt))
                (begin
                  (if w0f
                    (begin
                      (set! c0 (+ 64 ifp))
                      (+= ifp 1))
                    (begin
                      (set! c0 ig)
                      (+= ig 1)))
                  (if w1f
                    (begin
                      (set! c1 (+ 64 ifp))
                      (+= ifp 1))
                    (begin
                      (set! c1 ig)
                      (+= ig 1)))
                  (set! (array-ref cur 0) ig)
                  (set! (array-ref cur 1) ifp))
                (let
                  [s : i64 (array-ref cur 2)]
                  (set! c0 (+ 128 s))
                  (set! c1 (+ 129 s))
                  (set! (array-ref cur 2) (+ s 2)))))
            (let
              [p : i64 (array-ref cur 0)]
              [s : i64 (array-ref cur 2)]
              (if (< p gp-rcnt)
                (begin
                  (set! c0 (pick w0f (+ 64 p) p))
                  (+= p 1))
                (begin
                  (set! c0 (+ 128 s))
                  (+= s 1)))
              (if (< p gp-rcnt)
                (begin
                  (set! c1 (pick w1f (+ 64 p) p))
                  (+= p 1))
                (begin
                  (set! c1 (+ 128 s))
                  (+= s 1)))
              (set! (array-ref cur 0) p)
              (set! (array-ref cur 2) s))))]
      [(ty-f? t)
        (if indep?
          (let
            [ifp : i64 (array-ref cur 1)]
            (if (< ifp fp-rcnt)
              (begin
                (set! c0 (+ 64 ifp))
                (set! (array-ref cur 1) (+ ifp 1)))
              (let
                [s : i64 (array-ref cur 2)]
                (set! c0 (+ 128 s))
                (set! (array-ref cur 2) (+ s 1)))))
          (let
            [p : i64 (array-ref cur 0)]
            (if (< p gp-rcnt)
              (begin
                (set! c0 (+ 64 p))
                (set! (array-ref cur 0) (+ p 1)))
              (let
                [s : i64 (array-ref cur 2)]
                (set! c0 (+ 128 s))
                (set! (array-ref cur 2) (+ s 1))))))]
      [else
        (let
          [ig : i64 (array-ref cur 0)]
          (if (< ig gp-rcnt)
            (begin
              (set! c0 ig)
              (set! (array-ref cur 0) (+ ig 1)))
            (let
              [s : i64 (array-ref cur 2)]
              (set! c0 (+ 128 s))
              (set! (array-ref cur 2) (+ s 1)))))])
    (when
      (< (+ (* idx 2) 1) (array-length pos))
      (set! (array-ref pos (* idx 2)) c0)
      (set! (array-ref pos (+ (* idx 2) 1)) c1))))

(define (arg-val-ty
  [tys : (& (__tl_dyn-array i64))]
  [v : (& ir.CompilerIrValue)]) : i64
  (match v
    [(Var id)
      (if (and (var-ok? id (array-length tys)) (!= (array-ref tys id) 0))
        (array-ref tys id)
        24)]
    [(F64 _) ty-f64]
    [_ 24]))

;; The size of the struct that C argument `i` passes by value in memory, or 0.
;; Lowering writes one as three values: its address, its size and `(Unit)`; no
;; other C argument is `(Unit)`.
(define (c-mem-arg-size
  [sysv? : bool]
  [c-abi? : bool]
  [args : (& ir.CompilerIrCallArgs)]
  [i : i64]
  [ac : i64]) : i64
  (when (or (not sysv?) (not c-abi?) (>= (+ i 2) ac)) (return 0))
  (let
    [mark : ir.CompilerIrValue (call-arg-at args (+ i 2))]
    [size : ir.CompilerIrValue (call-arg-at args (+ i 1))]
    (match (& mark)
      [(Unit)
        (match (& size)
          [(I64 n) n]
          [_ 0])]
      [_ 0])))

;; The parameter types that place the arguments of a direct call: the declared
;; ones, or none when the values' own types do, as for a C call that can pass a
;; struct in memory or is variadic.
(define (direct-call-ptypes
  [pi : bs.CompilerBackendProgramIndex]
  [name : i64]
  [ac : i64]) : ast.AstTypeList
  (let
    [ptypes : ast.AstTypeList
      (bc.compiler-backend-call-param-types-index name pi)]
    (if (and
      (= ptypes.len ac)
      (not
        (bf.compiler-backend-extern-call-info-memory-args?
          (bo.compiler-backend-index-extern-call-info pi name))))
      ptypes
      (ast.ast-type-list-new))))

;; Word codes (2 per arg) into `pos` (when long enough), starting at GP/pos
;; index `start-reg` (1 for closure calls). Returns the outgoing stack-slot count.
(define (call-words-from
  [bases : i64]
  [fa : abi.CompilerRegTargetAbi]
  [conv : abi.CompilerCallConvention]
  [c-abi? : bool]
  [pi : bs.CompilerBackendProgramIndex]
  [ptypes : (& ast.AstTypeList)]
  [args : (& ir.CompilerIrCallArgs)]
  [tys : (& (__tl_dyn-array i64))]
  [ac : i64]
  [start-reg : i64]
  [pos : (&mut (__tl_dyn-array i64))]) : i64
  (let
    [gp-rcnt : i64 (abi.compiler-abi-gp-arg-register-count fa conv)]
    [fp-rcnt : i64 (abi.compiler-abi-float-arg-register-count fa conv)]
    [indep? : bool (abi.compiler-abi-arg-banks-independent? fa conv)]
    [sysv? : bool (abi.compiler-abi-aggregate-eightbyte-classes? fa conv)]
    [cur : (Array i64 3) (array start-reg 0 0)]
    ;; Arguments below `next` belong to the C memory argument before them.
    [next : i64 0]
    (for [i (it.range 0 ac)]
      (when
        (< i next)
        (when
          (< (+ (* i 2) 1) (array-length pos))
          (set! (array-ref pos (* i 2)) -1)
          (set! (array-ref pos (+ (* i 2) 1)) -1))
        (continue))
      (let
        [c-mem : i64 (c-mem-arg-size sysv? c-abi? args i ac)]
        [t : i64
          (if (< i ptypes.len)
            (ty-of
              bases
              pi
              (&
                (ast.ast-type-segment-bases-get
                  bases
                  (array-ref ptypes.slots i)))
              false)
            (let
              [av : ir.CompilerIrValue (call-arg-at args i)]
              (arg-val-ty tys (& av))))]
        [msz : i64
          (if (> c-mem 0)
            c-mem
            (private-mem-arg-size bases sysv? c-abi? ptypes i))]
        (when (> c-mem 0) (set! next (+ i 3)))
        (arg-step! indep? sysv? gp-rcnt fp-rcnt t msz (&mut cur) pos i)))
    (array-ref cur 2)))

(define (call-words
  [bases : i64]
  [fa : abi.CompilerRegTargetAbi]
  [pi : bs.CompilerBackendProgramIndex]
  [name : i64]
  [args : (& ir.CompilerIrCallArgs)]
  [tys : (& (__tl_dyn-array i64))]
  [ac : i64]
  [pos : (&mut (__tl_dyn-array i64))]) : i64
  (let
    [ptypes : ast.AstTypeList (direct-call-ptypes pi name ac)]
    [c-abi? : bool
      (bo.compiler-backend-extern-call-info-c-abi?
        (bo.compiler-backend-index-extern-call-info pi name))]
    (call-words-from
      bases
      fa
      (regalloc.compiler-reg-direct-call-convention name)
      c-abi?
      pi
      (& ptypes)
      args
      tys
      ac
      0
      pos)))

(define (indirect-call-ok?
  [bases : i64]
  [pi : bs.CompilerBackendProgramIndex]
  [vars : i64]
  [callee : (& ir.CompilerIrValue)]
  [args : (& ir.CompilerIrCallArgs)]
  [ty : (& ast.AstType)]
  [sig : (& ast.AstType)]) : bool
  (let
    [rt : i64 (ty-of bases pi ty true)]
    [ac : i64 (ir.compiler-ir-call-args-count args)]
    [ptypes : ast.AstTypeList
      (bc.compiler-backend-closure-call-param-types bases sig)]
    (and
      (!= rt 0)
      (val-ok? callee vars)
      (or (= ptypes.len 0) (= ptypes.len ac))
      (all? [i (it.range 0 ac)]
        (let
          [av : ir.CompilerIrValue (call-arg-at args i)]
          (val-ok? (& av) vars)))
      (all? [i (it.range 0 ptypes.len)]
        (let
          [pt : ast.AstType
            (ast.ast-type-segment-bases-get bases (array-ref ptypes.slots i))]
          (arg-ty-ok? bases pi (& pt)))))))

;; Whether `p` calls a helper of the scalar SPMD backend. It takes the active
;; mask, one `bool`, and then its arguments as any Internal function.
(define (spmd-scalar? [p : (& ir.CompilerIrInstrSpmdCallPayload)]) : bool
  (= (spmd-width (& p.backend)) 0))

;; The register bytes of the vectors of an SPMD backend.
(define (spmd-width [backend : (& ir.CompilerIrSpmdBackend)]) : i64
  (match backend
    [(Scalar) 0]
    [(Sse2) 16]
    [(Avx2) 32]
    [(Avx512) 64]))

;; The vector type of argument `i` of `p`, 0 for a uniform one, -1 for one of no
;; type MIR lowers.
(define (spmd-arg-ty [p : (& ir.CompilerIrInstrSpmdCallPayload)] [i : i64]) : i64
  (match (& (array-ref p.args.slots i))
    [(Arg class _ ty) (spmd-ty class p.lanes ty (spmd-width (& p.backend)))]))

;; The type of an active mask of `p`.
(define (spmd-mask-ty [p : (& ir.CompilerIrInstrSpmdCallPayload)]) : i64
  (spmd-ty
    (& (ir.CompilerIrSpmdValueClass.Mask))
    p.lanes
    (& (ast.AstType.Bool))
    (spmd-width (& p.backend))))

;; The vector type of the result of `p`: 0 for none or a uniform one, or -1.
(define (spmd-result-ty [p : (& ir.CompilerIrInstrSpmdCallPayload)]) : i64
  (match (& p.result)
    [(Unit) 0]
    [(Value _ class ty) (spmd-ty class p.lanes ty (spmd-width (& p.backend)))]))

;; Outgoing bytes of `p`, `st` stack words of Internal arguments among them; its
;; argument block, one cell for each vector, starts at `spmd-block-off`.
(define (spmd-out-bytes [p : (& ir.CompilerIrInstrSpmdCallPayload)] [st : i64]) : i64
  (let
    [cells : i64 (pick (spmd-scalar? p) 0 1)]
    (when (= cells 0) (return (* st 8)))
    (for [i (it.range 0 p.args.len)]
      (when (!= (spmd-arg-ty p i) 0) (+= cells 1)))
    (+ (spmd-block-off st) (* cells (spmd-width (& p.backend))))))

(define (spmd-block-off [st : i64]) : i64
  (bit-and (+ (* st 8) 15) (bit-not 15)))

(define (c-indirect-ok?
  [vars : i64]
  [callee : (& ir.CompilerIrValue)]
  [args : (& ir.CompilerIrCallArgs)]) : bool
  (and
    (val-ok? callee vars)
    (all? [i (it.range 0 (ir.compiler-ir-call-args-count args))]
      (let
        [av : ir.CompilerIrValue (call-arg-at args i)]
        (val-ok? (& av) vars)))))

;; The byte size legacy's fast-alloc path serves for this call (the bump
;; stub, or its inline form in a loop block), or 0 for an ordinary call.
(define (fast-alloc-size
  [plan : bs.CompilerBackendRuntimePlan]
  [pi : bs.CompilerBackendProgramIndex]
  [name : i64]
  [args : (& ir.CompilerIrCallArgs)]
  [ty : (& ast.AstType)]) : i64
  (let
    [fast-sz : i64 (bc.compiler-backend-fast-alloc-size args)]
    (if (and
      (> fast-sz 0)
      (or
        (cbi.compiler-builtin-backend-tl-alloc-id? name)
        (match ty
          [(MutPtr _) true]
          [_ false]))
      (bo.compiler-backend-plan-provides-id?
        plan
        cbi.compiler-builtin-id-tl-alloc)
      (let
        [csym : String (bo.compiler-backend-call-symbol-index name plan pi)]
        (or
          (str.eq (& csym) "tl_alloc")
          (and
            (= name cbi.compiler-builtin-id-tl-alloc-global)
            (str.eq (& csym) "tl_alloc_global")))))
      fast-sz
      0)))

(define (call-ok?
  [bases : i64]
  [plan : bs.CompilerBackendRuntimePlan]
  [pi : bs.CompilerBackendProgramIndex]
  [vars : i64]
  [name : i64]
  [args : (& ir.CompilerIrCallArgs)]
  [ty : (& ast.AstType)]
  [tail? : bool]) : bool
  (let
    [rt : i64 (ty-of bases pi ty true)]
    [ac : i64 (ir.compiler-ir-call-args-count args)]
    (when (= rt 0) (return false))
    (for [i (it.range 0 ac)]
      (let
        [av : ir.CompilerIrValue (call-arg-at args i)]
        (unless (val-ok? (& av) vars) (return false))))
    (when
      (and
        (bc.compiler-backend-tls-current-arena-call-id? name)
        (not (bo.compiler-backend-index-function-defines? pi name)))
      (return
        (cond
          [(cbi.compiler-builtin-backend-tls-current-arena-load-id? name)
            (and (= ac 0) (not (grp? rt)) (= (bit-and rt 128) 0))]
          [(cbi.compiler-builtin-backend-tls-current-arena-store-id? name)
            (and (= ac 1) (not (grp? rt)))]
          [else false])))
    ;; A fixed-size `tl_alloc` calls its bump stub (`lower-fast-alloc!`); the
    ;; global-arena CAS and tail forms stay legacy.
    (when
      (> (fast-alloc-size plan pi name args ty) 0)
      (return
        (and (not tail?) (!= name cbi.compiler-builtin-id-tl-alloc-global))))
    (let
      [ptypes : ast.AstTypeList (direct-call-ptypes pi name ac)]
      (for [i (it.range 0 ptypes.len)]
        (let
          [pt : ast.AstType
            (ast.ast-type-segment-bases-get bases (array-ref ptypes.slots i))]
          (unless (arg-ty-ok? bases pi (& pt)) (return false))))
      true)))

(define (c-result-slots-ok?
  [bases : i64]
  [pi : bs.CompilerBackendProgramIndex]
  [slots : (& ir.CompilerIrCAbiReturnSlotSeq)]) : bool
  (and
    (<= slots.len 2)
    (all? [k (it.range 0 slots.len)]
      (match (& (array-ref slots.slots k))
        [(Slot sty off) (and (tok? bases pi sty) (imm32? off))]))))

(define (instr-ok?
  [bases : i64]
  [tp : bs.CompilerBackendTargetPolicy]
  [st : bs.CompilerBackendState]
  [plan : bs.CompilerBackendRuntimePlan]
  [pi : bs.CompilerBackendProgramIndex]
  [vars : i64]
  [ins : (& ir.CompilerIrInstr)]) : bool
  ;; `instr-shape-ok?` already accepted the kind, operator and placement.
  (match ins
    [(Mov d s ty)
      (and
        (var-ok? d vars)
        (val-ok? s vars)
        (or
          (!= (ty-of bases pi ty false) 0)
          (match ty
            [(Unit) true]
            [_ false])))]
    [(Pack d ws _)
      (and
        (var-ok? d vars)
        (= ws.len 2)
        (val-ok? (& (array-ref ws.slots 0)) vars)
        (val-ok? (& (array-ref ws.slots 1)) vars))]
    [(Word d src idx ty)
      (and
        (var-ok? d vars)
        (or (= idx 0) (= idx 1))
        (tok? bases pi ty)
        (match src
          [(Var sid) (var-ok? sid vars)]
          [_ false]))]
    [(Alloc d _) (var-ok? d vars)]
    [(AddrOf d src sw)
      (and (var-ok? d vars) (var-ok? src vars) (> sw 0) (>= (+ (- src sw) 1) 0))]
    [(Lend d (Var src) _) (and (var-ok? d vars) (var-ok? src vars))]
    [(Lend _ _ _) false]
    [(Phi d inputs ty)
      (when
        (or (not (var-ok? d vars)) (= (ty-of bases pi ty true) 0))
        (return false))
      (for [k (it.range 0 (ir.compiler-ir-phi-input-seq-count inputs))]
        (unless
          (val-ok?
            (& (array-ref inputs.slots (+ (cast inputs.start : i64) k)).value)
            vars)
          (return false)))
      true]
    [(Call d name args ty)
      (and
        (var-ok? d vars)
        (call-ok? bases plan pi vars name args (& (ir-ty ty)) false))]
    [(TailCall name args ty) (call-ok? bases plan pi vars name args ty true)]
    [(CallIndirect p)
      (and
        (var-ok? p.dst vars)
        (indirect-call-ok?
          bases
          pi
          vars
          (& p.callee)
          (& p.args)
          (& p.ty)
          (& p.signature)))]
    [(TailCallIndirect func args sig)
      (let
        [s : ast.AstType (ir-ty sig)]
        [rt : ast.AstType (ir.compiler-ir-signature-result s)]
        (indirect-call-ok? bases pi vars func args (& rt) (& s)))]
    [(SpmdCall p)
      (let
        [args : ir.CompilerIrCallArgs
          (bc.compiler-backend-spmd-internal-args p)]
        [ptypes : ast.AstTypeList
          (bc.compiler-backend-spmd-internal-arg-types p)]
        (and
          (all? [i (it.range 0 ptypes.len)]
            (let
              [av : ir.CompilerIrValue (call-arg-at (& args) i)]
              [pt : ast.AstType
                (ast.ast-type-segment-bases-get
                  bases
                  (array-ref ptypes.slots i))]
              (and (val-ok? (& av) vars) (arg-ty-ok? bases pi (& pt)))))
          (or
            (spmd-scalar? p)
            (and
              (>= (spmd-result-ty p) 0)
              (mask-val-ok? (& p.active-mask) vars)
              (all? [i (it.range 0 p.args.len)]
                (match (& (array-ref p.args.slots i))
                  [(Arg class v _)
                    (match class
                      [(Uniform) true]
                      [(Varying)
                        (and (> (spmd-arg-ty p i) 0) (var-val? v vars))]
                      [(Mask)
                        (and (> (spmd-arg-ty p i) 0) (mask-val-ok? v vars))])]))))
          (match (& p.result)
            [(Unit) true]
            [(Value d _ ty)
              (and (var-ok? d vars) (!= (ty-of bases pi ty true) 0))])))]
    [(CallIndirectC p)
      (let
        [rt : i64 (ty-of bases pi (& p.ty) true)]
        (and
          (var-ok? p.dst vars)
          (!= rt 0)
          (not (grp? rt))
          (c-indirect-ok? vars (& p.callee) (& p.args))))]
    [(CallCAbiStoreResult p)
      (and
        (val-ok? (& p.base) vars)
        (call-ok?
          bases
          plan
          pi
          vars
          p.name
          (& p.args)
          (& (ast.AstType.Unit))
          false)
        (c-result-slots-ok? bases pi (& p.slots)))]
    [(CallIndirectCAbiStoreResult p)
      (and
        (val-ok? (& p.base) vars)
        (c-indirect-ok? vars (& p.callee) (& p.args))
        (c-result-slots-ok? bases pi (& p.slots)))]
    [(Syscall d args)
      (let
        [ac : i64 (ir.compiler-ir-call-args-count args)]
        (and
          tp.linux-syscall
          (var-ok? d vars)
          (>= ac 1)
          (<= ac 7)
          (all? [k (it.range 0 ac)]
            (let
              [av : ir.CompilerIrValue (call-arg-at args k)]
              (val-ok? (& av) vars)))))]
    [(or (EntryArgc d) (EntryArgv d) (EntryEnvp d)) (var-ok? d vars)]
    [(CpuId d l s _) (and (var-ok? d vars) (val-ok? l vars) (val-ok? s vars))]
    [(Xgetbv d idx) (and (var-ok? d vars) (val-ok? idx vars))]
    [(Store g v ty)
      (and
        (val-ok? v vars)
        (arg-ty-ok? bases pi ty)
        (not (bs.compiler-backend-inline-aggregate-global? st g)))]
    [(BinOp d op l r ty)
      (let
        [t : i64 (ty-of bases pi (& (ir-ty ty)) false)]
        (and
          (var-ok? d vars)
          (val-ok? l vars)
          (val-ok? r vars)
          (!= t 0)
          (not (grp? t))
          (if (ty-f? t)
            (match op
              [(or (Add) (Sub) (Mul) (Div) (SafeDiv) (Eq) (Ne) (Lt) (Le) (Gt)
                   (Ge))
                true]
              [_ false])
            (match op
              [(Rotr)
                (match r
                  [(I64 c)
                    (and
                      (or (= (ty-w t) 4) (= (ty-w t) 8))
                      (= (ty-s t) 0)
                      (> c 0)
                      (< c (* (ty-w t) 8)))]
                  [_ false])]
              [_ true]))))]
    [(UnOp d op s ty)
      (let
        [t : i64 (ty-of bases pi ty false)]
        (and
          (var-ok? d vars)
          (val-ok? s vars)
          (!= t 0)
          (not (grp? t))
          (match op
            [(Sqrt) (ty-f? t)]
            [(BitLength) (and (= (ty-w t) 8) (!= (bit-and t 48) 0))]
            [(or (Not) (BitNot)) (not (ty-f? t))]
            [_ true])))]
    [(FloatMulAdd p)
      (and
        (var-ok? p.dst vars)
        (val-ok? (& p.a) vars)
        (val-ok? (& p.b) vars)
        (val-ok? (& p.c) vars)
        (el-in? (elem-of (& p.ty)) el-float))]
    [(Select sp)
      (if (> sp.lanes 0)
        (and
          (var-ok? sp.dst vars)
          (var-val? (& sp.mask) vars)
          (var-val? (& sp.on-true) vars)
          (var-val? (& sp.on-false) vars)
          (lane-ty? sp.lanes (& sp.ty)))
        (and
          (var-ok? sp.dst vars)
          (val-ok? (& sp.mask) vars)
          (val-ok? (& sp.on-true) vars)
          (val-ok? (& sp.on-false) vars)
          (tok? bases pi (& sp.ty))))]
    [(Load d p ty) (and (var-ok? d vars) (ptr-ok? p vars) (gtok? bases pi ty))]
    [(or (StorePtr p v ty) (StoreOwned p v ty))
      (and (ptr-ok? p vars) (val-ok? v vars) (gtok? bases pi ty))]
    [(Gep d base off ety)
      (let
        [esz : i64 (bo.compiler-backend-type-size bases (& (ir-ty ety)))]
        (and
          (var-ok? d vars)
          (val-ok? base vars)
          (match off
            [(Var oid)
              (and (var-ok? oid vars) (or (= esz 0) (gep-stride-ok? esz)))]
            [(I64 _) true]
            [_ false])))]
    [(Cast d s fty tty)
      (and
        (var-ok? d vars)
        (tok? bases pi (& (ir-ty fty)))
        (tok? bases pi (& (ir-ty tty)))
        (val-ok? s vars))]
    [(Bitcast d s fty tty)
      (let
        [ft : i64 (ty-of bases pi (& (ir-ty fty)) false)]
        [tt : i64 (ty-of bases pi (& (ir-ty tty)) false)]
        [fw : i64 (ty-w ft)]
        [tw : i64 (ty-w tt)]
        [f-ok : bool (or (ty-f? ft) (!= (bit-and ft 48) 0))]
        [t-ok : bool (or (ty-f? tt) (!= (bit-and tt 48) 0))]
        (and
          (var-ok? d vars)
          (or (= fw 4) (= fw 8))
          (or (= tw 4) (= tw 8))
          f-ok
          t-ok
          (or
            (= fw tw)
            (and (ty-f? ft) (= fw 4) (not (ty-f? tt)) (= tw 8))
            (and (not (ty-f? ft)) (= fw 8) (ty-f? tt) (= tw 4)))
          (val-ok? s vars)))]
    [(BoundsCheck i l _) (and (val-ok? i vars) (val-ok? l vars))]
    [(CopyBytes d s n) (and (ptr-ok? d vars) (ptr-ok? s vars) (<= n 1024))]
    [(or (Switch i _ _ _ _) (TotalEnumSwitch i _ _ _ _)) (val-ok? i vars)]
    [(Jump _) true]
    [(or (Branch c _ _) (TotalEnumBranch c _ _)) (val-ok? c vars)]
    [(Return mv)
      (match mv
        [(No) true]
        [(Some v) (val-ok? v vars)])]
    [(Splat d v lanes ty)
      (let
        [t : i64 (vec-ty lanes ty)]
        (and
          (var-ok? d vars)
          (or (!= t 0) (= (elem-of ty) el-bool))
          (match v
            [(Var id) (var-ok? id vars)]
            [(I64 _) (= (vbase t) ty-vi)]
            [(Bool _) true]
            [(F64 _) (= (vbase t) ty-vf)]
            [_ false])))]
    [(VectorLoad d base idx lanes ty)
      (and
        (var-ok? d vars)
        (!= (vec-ty lanes (& (ir-ty ty))) 0)
        (vec-index-ok? base idx vars))]
    [(VectorStore p)
      (and
        (!= (vec-ty p.lanes (& p.ty)) 0)
        (vec-index-ok? (& p.base) (& p.index) vars)
        (var-val? (& p.value) vars))]
    [(VectorBinOp p)
      (let
        [t : i64 (vec-ty p.lanes (& p.ty))]
        (and
          (var-ok? p.dst vars)
          (var-val? (& p.lhs) vars)
          (var-val? (& p.rhs) vars)
          (!= t 0)
          (vec-binop-ok? t (binop-vop (& p.op)) (elem-of (& p.ty)))))]
    [(VectorCompare p)
      (and
        (var-ok? p.dst vars)
        (var-val? (& p.lhs) vars)
        (var-val? (& p.rhs) vars)
        (lane-ty? p.lanes (& p.ty))
        (match p.op
          [(or (Eq) (Ne)) true]
          [_
            (and (!= (elem-of (& p.ty)) el-bool) (>= (compare-code (& p.op)) 0))]))]
    [(GatherLoad p)
      (and
        (var-ok? p.dst vars)
        (>= (elem-bytes (elem-of (& p.ty))) 4)
        (ty-vw? (vec-ty p.lanes (& p.ty)))
        (ptr-ok? (& p.base) vars)
        (not (lit-val? (& p.base)))
        (vec-index-ok? (& p.index-base) (& p.index) vars))]
    [(VectorShuffle p)
      (and
        (var-ok? p.dst vars)
        (>= (elem-bytes (elem-of (& p.ty))) 4)
        (ty-vw? (vec-ty p.lanes (& p.ty)))
        (var-val? (& p.source) vars)
        (var-val? (& p.selector-low) vars)
        ;; One vector of `i64` selectors for each half of 32-bit lanes.
        (match (& p.selector-high)
          [(Some v)
            (and (var-val? v vars) (= (elem-bytes (elem-of (& p.ty))) 4))]
          [(No) (= (elem-bytes (elem-of (& p.ty))) 8)])
        (gp-arg-ok? (& p.active-lanes) vars))]
    [(LaneId d _ ty) (and (var-ok? d vars) (el-in? (elem-of ty) el-int))]
    [(or (MaskNot d v _) (MaskReduce d _ v _))
      (and (var-ok? d vars) (var-val? v vars))]
    [(MaskBinOp d _ l r _)
      (and (var-ok? d vars) (var-val? l vars) (var-val? r vars))]
    [(TailMask d idx end _)
      (and (var-ok? d vars) (gp-arg-ok? idx vars) (gp-arg-ok? end vars))]
    [(PredicatedLoad p)
      (and
        (var-ok? p.dst vars)
        (lane-ty? p.lanes (& p.ty))
        (vec-index-ok? (& p.base) (& p.index) vars)
        (var-val? (& p.mask) vars))]
    [(PredicatedStore p)
      (and
        (lane-ty? p.lanes (& p.ty))
        (vec-index-ok? (& p.base) (& p.index) vars)
        (var-val? (& p.value) vars)
        (var-val? (& p.mask) vars))]
    [(VectorUnOp p)
      (and
        (var-ok? p.dst vars)
        (var-val? (& p.src) vars)
        (= (vbase (vec-ty p.lanes (& p.ty))) ty-vf)
        (match p.op
          [(Sqrt) true]
          [_ false])
        ;; SSE2 and AVX2 zero a masked sqrt's inactive lanes first, as the text
        ;; backend.
        (match (& p.mask)
          [(No) true]
          [(Some m) (and (!= (mask-of p.lanes (& p.ty)) 0) (var-val? m vars))]))]
    [(VectorReduce d op src lanes ty)
      (and
        (var-ok? d vars)
        (var-val? src vars)
        (!= (vec-ty lanes (& (ir-ty ty))) 0)
        ;; A narrower sum would leave its neighbours in the result.
        (>= (elem-bytes (elem-of (& (ir-ty ty)))) 4)
        (match op
          [(Sum) true]
          [(LastLane) (not (el-in? (elem-of (& (ir-ty ty))) el-float))]
          [_
            (or
              (= (elem-of (& (ir-ty ty))) el-i32)
              (= (elem-of (& (ir-ty ty))) el-i64))]))]
    ;; Prefixes in AVX2 and AVX-512; only a sum may do without a carry.
    [(VectorPrefix p)
      (let
        [e : i64 (elem-of (& p.ty))]
        [num? : bool (or (= e el-i32) (= e el-i64))]
        (and
          (var-ok? p.dst vars)
          (var-val? (& p.src) vars)
          (or (= e el-bool) (ty-vw? (vec-ty p.lanes (& p.ty))))
          (match (& p.carry)
            [(Unit)
              (match p.op
                [(or (Sum) (SplatLast)) num?]
                [_ false])]
            [(Var c)
              (and
                (var-ok? c vars)
                (match p.op
                  [(SplatLast) false]
                  [(or (All) (Any)) (= e el-bool)]
                  [_ num?]))]
            [_ false])))]))

;; Whether `elem` lanes, `bool` ones among them, are held in a vector or mask.
(define (lane-ty? [lanes : i64] [elem : (& ast.AstType)]) : bool
  (or (= (elem-of elem) el-bool) (!= (vec-ty lanes elem) 0)))

;; A lane mask: a var, or the same `bool` in every lane.
(define (mask-val-ok? [v : (& ir.CompilerIrValue)] [vars : i64]) : bool
  (match v
    [(Bool _) true]
    [_ (var-val? v vars)]))

(define (var-val? [v : (& ir.CompilerIrValue)] [vars : i64]) : bool
  (match v
    [(Var id) (var-ok? id vars)]
    [_ false]))

;; A GP operand: a var or an imm32.
(define (gp-arg-ok? [v : (& ir.CompilerIrValue)] [vars : i64]) : bool
  (match v
    [(Var id) (var-ok? id vars)]
    [(I64 n) (and (>= n (- 0 2147483648)) (<= n 2147483647))]
    [_ false]))

;; A vector access `base[idx]`: a pointer and an element index (imm32 bytes).
(define (vec-index-ok?
  [base : (& ir.CompilerIrValue)]
  [idx : (& ir.CompilerIrValue)]
  [vars : i64]) : bool
  (and
    (ptr-ok? base vars)
    (not (lit-val? base))
    (match idx
      [(Var id) (var-ok? id vars)]
      [(I64 n) (and (>= n (- 0 268435456)) (<= n 268435455))]
      [_ false])))

;; A variable Gep index scales by SIB (1, 2, 4, 8) or, for a wider power of
;; two (16-byte String elements), by a `shlq` of a staged index copy.
(define (gep-stride-ok? [esz : i64]) : bool
  (or
    (>= (scale-shift esz) 0)
    (match (be_prepare.compiler-backend-power-of-two-shift esz)
      [(Some k) (< k 32)]
      [(None) false])))

;; Notes `label` in `refs`.
(define (note-label! [refs : (&mut lmap.Map)] [label : i64]) : unit
  (lmap.insert-ref! refs label 0))

;; -O0 IR keeps an empty block after an if/match whose arms all leave the
;; function. With every other block ending in a terminator, one no control
;; edge, BoundsCheck success label or phi predecessor names is unreachable,
;; and the -O0 stack-only MIR path drops it. Whether every empty block
;; of `seq` is such a block.
(define (empty-blocks-droppable?
  [st : bs.CompilerBackendState]
  [seq : (& fn ir.CompilerIrBlockSeq)]) : bool
  (when (= (empty-block-count seq) 0) (return true))
  (when
    (or
      (not (bs.compiler-backend-state-unoptimized? st))
      (match (& (array-ref seq.slots 0))
        [(Block _ ins) (<= ins.len 0)]))
    (return false))
  (let
    [refs : lmap.Map (lmap.with-capacity seq.len)]
    (for [b (it.range 0 seq.len)]
      (match (& (array-ref seq.slots b))
        [(Block _ ins)
          (for [i (it.range 0 ins.len)]
            (let
              [instr : (& fn ir.CompilerIrInstr) (& (array-ref ins.slots i))]
              (match instr
                [(BoundsCheck _ _ ok) (note-label! (&mut refs) ok)]
                [(Phi _ inputs _)
                  (for [k
                    (it.range 0 (ir.compiler-ir-phi-input-seq-count inputs))]
                    (note-label!
                      (&mut refs)
                      (array-ref inputs.slots (+ (cast inputs.start : i64) k)).label))]
                [_
                  (ir.compiler-ir-instr-visit-successors
                    instr
                    note-label!
                    (&mut refs))])))]))
    (all? [b (it.range 0 seq.len)]
      (match (& (array-ref seq.slots b))
        [(Block lbl ins)
          (or
            (> ins.len 0)
            (< (lmap.lookup-value-or (lmap.get-borrowed (& refs) lbl) -1) 0))]))))

;; The blocks of `seq` with no instruction.
(define (empty-block-count [seq : (& ir.CompilerIrBlockSeq)]) : i64
  (let
    [n : i64 0]
    (for [b (it.range 0 seq.len)]
      (match (& (array-ref seq.slots b))
        [(Block _ ins) (when (<= ins.len 0) (+= n 1))]))
    n))

;; `blocks` without the empty blocks `empty-blocks-droppable?` accepts: each
;; is unreachable once precheck passed.
(define (drop-empty-blocks [blocks : (& ir.CompilerIrBlockList)]) : ir.CompilerIrBlockList
  (match blocks
    [(Array seq)
      (let
        [kept : i64 (- seq.len (empty-block-count seq))]
        [slots : (__tl_dyn-array ir.CompilerIrBlock)
          (unsafe
            (__tl_make-array-uninit ir.CompilerIrBlock kept))]
        [at : i64 0]
        (for [b (it.range 0 seq.len)]
          (match (& (array-ref seq.slots b))
            [(Block _ ins)
              (when
                (> ins.len 0)
                (set!
                  (array-ref slots at)
                  (ir.clone-compiler-ir-block (& (array-ref seq.slots b))))
                (+= at 1))]))
        (ir.CompilerIrBlockList.Array (ir.CompilerIrBlockSeq slots kept)))]))

;; -O0 IR keeps each literal operand in a temp (`%1 = mov 32`, `%2 = div %0,
;; %1`). A temp defined once, by such a move, and never addressed holds its
;; literal: `literal-temps` gives it, else -1 (a negative literal reads as
;; absent, which only skips forwarding it).
(define (literal-temps [seq : (& fn ir.CompilerIrBlockSeq)] [vars : i64]) : (__tl_dyn-array
    i64)
  (let
    [defs : (__tl_dyn-array i64) (__tl_make-array i64 vars)]
    [lit : (__tl_dyn-array i64) (__tl_make-array i64 vars)]
    (for [v (it.range 0 vars)]
      (set! (array-ref lit v) -1))
    (for [b (it.range 0 seq.len)]
      (match (& (array-ref seq.slots b))
        [(Block _ ins)
          (for [i (it.range 0 ins.len)]
            (let
              [instr : (& fn ir.CompilerIrInstr) (& (array-ref ins.slots i))]
              [d : i64 (ir.compiler-ir-instr-dst instr)]
              (when (var-ok? d vars) (+= (array-ref defs d) 1))
              (match instr
                [(Mov md (I64 n) _)
                  (when (var-ok? md vars) (set! (array-ref lit md) n))]
                [(AddrOf _ src sw)
                  (for [k (it.range 0 sw)]
                    (when
                      (var-ok? (- src k) vars)
                      (set! (array-ref defs (- src k)) 2)))]
                [(Lend _ (Var src) _)
                  (when (var-ok? src vars) (set! (array-ref defs src) 2))]
                [_ unit])))]))
    (for [v (it.range 0 vars)]
      (when (!= (array-ref defs v) 1) (set! (array-ref lit v) -1)))
    lit))

;; The literal temp an integer division or remainder `instr` of block `b`
;; divides by, when its move came earlier in that block (`seen` holds b + 1
;; for the temps moved so far in it), else -1.
(define (literal-divisor
  [bases : i64]
  [pi : bs.CompilerBackendProgramIndex]
  [lit : (& (__tl_dyn-array i64))]
  [seen : (& (__tl_dyn-array i64))]
  [b : i64]
  [instr : (& ir.CompilerIrInstr)]) : i64
  (match instr
    [(BinOp _ op _ (Var v) ty)
      (if (and
        (> (divmod-kind op) 0)
        (var-ok? v (array-length (deref lit)))
        (>= (array-ref (deref lit) v) 0)
        (= (array-ref (deref seen) v) (+ b 1))
        (not (ty-f? (ty-of bases pi (& (ir-ty ty)) false))))
        v
        -1)]
    [_ -1]))

;; `seq` with each literal divisor forwarded into its -O0 division, as -O1
;; constant folding leaves it, so the constant-divisor lowering emits no
;; `idivq` or division trap; empty when there is none.
(define (forward-literal-divisors
  [bases : i64]
  [pi : bs.CompilerBackendProgramIndex]
  [seq : (& fn ir.CompilerIrBlockSeq)]
  [vars : i64]) : ir.CompilerIrBlockList
  (let
    [lit : (__tl_dyn-array i64) (literal-temps seq vars)]
    [seen : (__tl_dyn-array i64) (__tl_make-array i64 vars)]
    [hits : (__tl_dyn-array bool) (__tl_make-array bool seq.len)]
    [any? : bool false]
    (for [b (it.range 0 seq.len)]
      (match (& (array-ref seq.slots b))
        [(Block _ ins)
          (for [i (it.range 0 ins.len)]
            (let
              [instr : (& fn ir.CompilerIrInstr) (& (array-ref ins.slots i))]
              (when
                (>= (literal-divisor bases pi (& lit) (& seen) b instr) 0)
                (set! (array-ref hits b) true)
                (set! any? true))
              (match instr
                [(Mov md (I64 _) _)
                  (when (var-ok? md vars) (set! (array-ref seen md) (+ b 1)))]
                [_ unit])))]))
    (unless any? (return (empty-blocks)))
    (for [v (it.range 0 vars)]
      (set! (array-ref seen v) 0))
    (let
      [slots : (__tl_dyn-array ir.CompilerIrBlock)
        (unsafe
          (__tl_make-array-uninit ir.CompilerIrBlock seq.len))]
      (for [b (it.range 0 seq.len)]
        (set!
          (array-ref slots b)
          (match (ir.clone-compiler-ir-block (& (array-ref seq.slots b)))
            [(Block lbl ins)
              (when
                (array-ref hits b)
                (for [i (it.range 0 ins.len)]
                  (let
                    [v : i64
                      (literal-divisor
                        bases
                        pi
                        (& lit)
                        (& seen)
                        b
                        (& (array-ref ins.slots i)))]
                    (when
                      (>= v 0)
                      (set!
                        (array-ref ins.slots i)
                        (match (ir.compiler-ir-instr-seq-take! (&mut ins) i)
                          [(BinOp d op l _ ty)
                            (ir.CompilerIrInstr.BinOp
                              d
                              op
                              l
                              (ir.CompilerIrValue.I64 (array-ref lit v))
                              ty)]
                          ;; Unreached: `literal-divisor` matched a BinOp.
                          [_
                            (ir.CompilerIrInstr.Jump
                              (ir.compiler-ir-label-none))])))
                    (match (& (array-ref ins.slots i))
                      [(Mov md (I64 _) _)
                        (when
                          (var-ok? md vars)
                          (set! (array-ref seen md) (+ b 1)))]
                      [_ unit]))))
              (ir.CompilerIrBlock.Block lbl ins)])))
      (ir.CompilerIrBlockList.Array (ir.CompilerIrBlockSeq slots seq.len)))))

;; A literal or function descriptor address, never a vector access base.
(define (lit-val? [v : (& ir.CompilerIrValue)]) : bool
  (match v
    [(or (StrDesc _) (String _) (Bytes _) (Function _)) true]
    [_ false]))

;; The opcode-kind half of `instr-ok?`: terminator placement and the kinds and
;; operators MIR lowers, with no type, value or call check. Most rejected
;; functions fail here, before any `instr-ok?` work. `vec?` is set for a
;; `vec-instr?`.
(define (instr-shape-ok?
  [ret-unit : bool]
  [last? : bool]
  [ins : (& ir.CompilerIrInstr)]
  [vec? : (&mut bool)]) : bool
  (match ins
    [(or (Jump _) (Branch _ _ _) (TotalEnumBranch _ _ _) (TailCall _ _ _)
         (TailCallIndirect _ _ _) (Switch _ _ _ _ _)
         (TotalEnumSwitch _ _ _ _ _))
      last?]
    [(Return mv)
      (and
        last?
        (match mv
          [(No) ret-unit]
          [(Some _) true]))]
    ;; A `never` call may end its block: nothing follows a noreturn callee.
    [(Call _ _ _ ty) (or (not last?) (ir.ir-type-never? ty))]
    [(CallIndirect p)
      (or
        (not last?)
        (match (& p.ty)
          [(Never) true]
          [_ false]))]
    [(CallIndirectC p)
      (or
        (not last?)
        (match (& p.ty)
          [(Never) true]
          [_ false]))]
    [(SpmdCall p)
      (unless (spmd-scalar? p) (set! (deref vec?) true))
      (not last?)]
    [(or (Mov _ _ _) (Pack _ _ _) (Word _ _ _ _) (Alloc _ _) (AddrOf _ _ _)
         (Lend _ _ _) (Phi _ _ _) (Store _ _ _) (Load _ _ _) (StorePtr _ _ _)
         (StoreOwned _ _ _) (Gep _ _ _ _) (Cast _ _ _ _) (Bitcast _ _ _ _)
         (BoundsCheck _ _ _) (CopyBytes _ _ _) (CallCAbiStoreResult _)
         (CallIndirectCAbiStoreResult _) (Syscall _ _) (EntryArgc _)
         (EntryArgv _) (EntryEnvp _) (CpuId _ _ _ _) (Xgetbv _ _))
      (not last?)]
    [(BinOp _ op _ _ _)
      (and
        (not last?)
        (match op
          ;; Lowering names the count type of every shift.
          [(or (ShlOther) (ShrOther)) false]
          [_ true]))]
    [(or (UnOp _ _ _ _) (FloatMulAdd _)) (not last?)]
    [(Select sp)
      (when (> sp.lanes 0) (set! (deref vec?) true))
      (not last?)]
    [(or (Splat _ _ _ _) (VectorLoad _ _ _ _ _) (VectorStore _) (VectorBinOp _)
         (VectorUnOp _) (VectorReduce _ _ _ _ _) (VectorCompare _)
         (MaskBinOp _ _ _ _ _) (MaskNot _ _ _) (TailMask _ _ _ _)
         (PredicatedLoad _) (PredicatedStore _) (VectorPrefix _) (LaneId _ _ _)
         (MaskReduce _ _ _ _) (GatherLoad _) (VectorShuffle _))
      (set! (deref vec?) true)
      (not last?)]))

;; The vector type an instruction (`vec-instr?`) works in, or 0, in a function
;; of `vw`-byte vectors.
(define (vec-instr-ty [ins : (& ir.CompilerIrInstr)] [vw : i64]) : i64
  (match ins
    [(or (Splat _ _ lanes ty) (LaneId _ lanes ty)) (val-ty lanes ty vw)]
    [(or (VectorLoad _ _ _ lanes ty) (VectorReduce _ _ _ lanes ty))
      (vec-ty lanes (& (ir-ty ty)))]
    [(VectorStore p) (vec-ty p.lanes (& p.ty))]
    [(VectorBinOp p) (vec-ty p.lanes (& p.ty))]
    [(VectorUnOp p) (vec-ty p.lanes (& p.ty))]
    [(VectorPrefix p) (val-ty p.lanes (& p.ty) vw)]
    [(VectorCompare p) (val-ty p.lanes (& p.ty) vw)]
    [(PredicatedLoad p) (val-ty p.lanes (& p.ty) vw)]
    [(GatherLoad p) (vec-ty p.lanes (& p.ty))]
    [(VectorShuffle p) (vec-ty p.lanes (& p.ty))]
    [(PredicatedStore p) (val-ty p.lanes (& p.ty) vw)]
    [(Select p) (val-ty p.lanes (& p.ty) vw)]
    [(or (MaskBinOp _ _ _ _ lanes) (TailMask _ _ _ lanes) (MaskNot _ _ lanes)
         (MaskReduce _ _ _ lanes))
      (mask-ty lanes vw)]
    [(SpmdCall p) (pick (spmd-scalar? p) 0 (spmd-mask-ty p))]
    [_ 0]))

;; The vector register bytes of a function with vectors in a build of `vw`.
(define (fn-vec-width
  [fabi : (& ir.CompilerIrFunctionAbi)]
  [blocks : (& ir.CompilerIrBlockList)]
  [vw : i64]) : i64
  (match (be_simd.compiler-backend-function-mode
    (match vw
      [16 (bs.CompilerBackendMode.Sse2)]
      [32 (bs.CompilerBackendMode.Avx2)]
      [64 (bs.CompilerBackendMode.Avx512)]
      [_ (bs.CompilerBackendMode.Scalar)])
    fabi
    blocks)
    [(Scalar) 0]
    [(Sse2) 16]
    [(Avx2) 32]
    [(Avx512) 64]))

;; A vector instruction, or a call that passes vectors.
(define (vec-instr? [ins : (& ir.CompilerIrInstr)]) : bool
  (match ins
    [(or (Splat _ _ _ _) (VectorLoad _ _ _ _ _) (VectorStore _) (VectorBinOp _)
         (VectorUnOp _) (VectorReduce _ _ _ _ _) (VectorCompare _)
         (MaskBinOp _ _ _ _ _) (MaskNot _ _ _) (TailMask _ _ _ _)
         (PredicatedLoad _) (PredicatedStore _) (VectorPrefix _) (LaneId _ _ _)
         (MaskReduce _ _ _ _) (GatherLoad _) (VectorShuffle _))
      true]
    [(Select sp) (> sp.lanes 0)]
    [(SpmdCall p) (not (spmd-scalar? p))]
    [_ false]))

(define (main-fn? [fname : i64] [sym : (& str)]) : bool
  (or
    (= (ir.compiler-ir-symbol-id fname) cbi.compiler-builtin-id-fix-main)
    (str.eq sym "main")))

(define (main-global-init-selected?
  [st : bs.CompilerBackendState]
  [name : i64]
  [sel : i64]) : bool
  (if (= sel 0)
    true
    (let
      [t : String (bs.compiler-backend-symbol-text-state st name)]
      [stdlib? : bool
        (or
          (bo.compiler-backend-string-prefix-at? (& t) "stdlib." 0)
          (bo.compiler-backend-string-prefix-at? (& t) "stdlib/" 0)
          (bo.compiler-backend-string-prefix-at? (& t) "stdlib\\" 0))]
      (if (= sel 1)
        stdlib?
        (not stdlib?)))))

(define (main-has-inits?
  [st : bs.CompilerBackendState]
  [globals : (& ir.CompilerIrGlobalSeq)]) : bool
  (when
    (or
      (bs.compiler-backend-state-test-harness-entry? st)
      (> (array-length (bs.compiler-backend-state-startup-init-symbols st)) 0))
    (return true))
  (for [i (it.range 0 globals.len)]
    (match (ir.compiler-ir-global-seq-borrow globals i)
      [(Global _ _ (Runtime _) _) (return true)]
      [_ unit]))
  false)

(define (c-export-bool-params?
  [bases : i64]
  [pi : bs.CompilerBackendProgramIndex]
  [params : (& ir.CompilerIrParamSeq)]) : bool
  (for [i (it.range 0 params.len)]
    (match (& (array-ref params.slots i))
      [(Param _ pty _) (when (= (ty-of bases pi pty false) 65) (return true))]))
  false)

(define (emit-main-global-inits-sel!
  [b : (&mut mo.MirFnBuilder)]
  [bases : i64]
  [tp : bs.CompilerBackendTargetPolicy]
  [st : bs.CompilerBackendState]
  [pi : bs.CompilerBackendProgramIndex]
  [globals : (& ir.CompilerIrGlobalSeq)]
  [sel : i64]) : unit
  (for [i (it.range 0 globals.len)]
    (match (ir.compiler-ir-global-seq-borrow globals i)
      [(Global gname ty (Runtime init) storage)
        (when
          (main-global-init-selected? st gname sel)
          (let
            [gsym : String (bs.compiler-backend-state-user-symbol-id st gname)]
            [isym : String (bs.compiler-backend-state-user-symbol-id st init)]
            [inline? : bool
              (match (& storage)
                [(Inline _ _) true]
                [(Word) false])]
            (when
              inline?
              (let
                [gsid : i64 (mo.mir-fn-builder-intern-sym! b (& gsym))]
                (mem!
                  b
                  mo.mir-op-lea-sym
                  8
                  (pick tp.windows r-rcx abi.compiler-reg-id-rdi)
                  0
                  0
                  0
                  0
                  gsid)))
            (let
              [isid : i64 (mo.mir-fn-builder-intern-sym! b (& isym))]
              (br! b mo.mir-op-call-sym 0 isid))
            (unless
              inline?
              (let
                [gsid : i64 (mo.mir-fn-builder-intern-sym! b (& gsym))]
                [gt : i64 (ty-of bases pi ty false)]
                (cond
                  [(ty-f? gt)
                    (fp-ins!
                      b
                      (ty-w gt)
                      mo.mir-fp-store
                      no-reg
                      mo.mir-rip-reg
                      0
                      0
                      0
                      (shl (+ gsid 1) 32))]
                  [(grp? gt)
                    (for [k (it.range 0 2)]
                      (let
                        [rk : i64 (group-ret-kind gt k)]
                        [rv : i64 (group-ret-val gt k)]
                        [disp : i64 (+ (shl (+ gsid 1) 32) (* k 8))]
                        (if (= rk 2)
                          (fp-ins!
                            b
                            8
                            mo.mir-fp-store
                            no-reg
                            mo.mir-rip-reg
                            rv
                            0
                            0
                            disp)
                          (mem!
                            b
                            mo.mir-op-store-r
                            8
                            no-reg
                            mo.mir-rip-reg
                            rv
                            0
                            0
                            disp))))]
                  [else (mem! b mo.mir-op-store-sym 8 0 0 r-rax 0 0 gsid)])))))]
      [_ unit])))

(define (emit-main-prologue-body!
  [b : (&mut mo.MirFnBuilder)]
  [bases : i64]
  [tp : bs.CompilerBackendTargetPolicy]
  [st : bs.CompilerBackendState]
  [pi : bs.CompilerBackendProgramIndex]
  [globals : (& ir.CompilerIrGlobalSeq)]
  [emit-entry : bool]
  [crt-entry : bool]) : unit
  (when
    ;; Only a Linux link enters through a C runtime.
    (and emit-entry tp.windows)
    (let
      [s-argc : i64 (mo.mir-fn-builder-intern-sym! b ".L_tl_argc")]
      [s-argv : i64 (mo.mir-fn-builder-intern-sym! b ".L_tl_argv")]
      (mem! b mo.mir-op-store-sym 8 0 0 r-rcx 0 0 s-argc)
      (mem! b mo.mir-op-store-sym 8 0 0 abi.compiler-reg-id-rdx 0 0 s-argv)))
  (when
    (and crt-entry tp.linux)
    (let
      [s-argc : i64 (mo.mir-fn-builder-intern-sym! b ".L_tl_argc")]
      [s-argv : i64 (mo.mir-fn-builder-intern-sym! b ".L_tl_argv")]
      [s-envp : i64 (mo.mir-fn-builder-intern-sym! b ".L_tl_envp")]
      (mem! b mo.mir-op-store-sym 8 0 0 abi.compiler-reg-id-rdi 0 0 s-argc)
      (mem! b mo.mir-op-store-sym 8 0 0 abi.compiler-reg-id-rsi 0 0 s-argv)
      (mem! b mo.mir-op-store-sym 8 0 0 abi.compiler-reg-id-rdx 0 0 s-envp)))
  (when
    (or tp.windows (and crt-entry tp.linux))
    (when
      (bs.compiler-backend-state-test-harness-entry? st)
      (let
        [s-th : i64
          (mo.mir-fn-builder-intern-sym! b "__tl_test_harness_bootstrap")]
        (br! b mo.mir-op-call-sym 0 s-th)))
    (let
      [startup : (__tl_dyn-array String)
        (bs.compiler-backend-state-startup-init-symbols st)]
      (if (= (array-length startup) 0)
        (emit-main-global-inits-sel! b bases tp st pi globals 0)
        (begin
          (emit-main-global-inits-sel! b bases tp st pi globals 1)
          (for [k (it.range 0 (array-length startup))]
            (let
              [s-st : i64
                (mo.mir-fn-builder-intern-sym! b (& (array-ref startup k)))]
              (br! b mo.mir-op-call-sym 0 s-st)))
          (emit-main-global-inits-sel! b bases tp st pi globals 2))))))

(define (c-entry-debug-fn! [st : bs.CompilerBackendState]) : i64
  (if (bs.compiler-backend-state-debug-info? st)
    (mir_dbg.mir-debug-sink-push-fn!
      (mo.mir-data-sink-debug
        (mo.mir-data-sink-from-address
          (bs.compiler-backend-state-mir-data-sink-address st)))
      (& (mir_dbg.MirDebugFn -2 "" "" 0 0 false 0 0 0 "" 0 0)))
    -1))

(define (mir-emit-c-entry-shared! [st : bs.CompilerBackendState]) : unit
  (let
    [b : mo.MirFnBuilder (mo.mir-fn-builder-with-capacity 8)]
    (mo.mir-fn-builder-begin-block! (&mut b))
    (push-reg! (&mut b) abi.compiler-reg-id-rsi)
    (push-reg! (&mut b) abi.compiler-reg-id-rdi)
    (alu! (&mut b) mo.mir-op-alu-ri 8 mo.mir-alu-sub r-rsp 0 8)
    (mo.mir-fn-builder-set-seh! (&mut b) 2 8 b.instrs.len)
    (mem! (&mut b) mo.mir-op-call-r 8 0 r-r11 0 0 0 0)
    (alu! (&mut b) mo.mir-op-alu-ri 8 mo.mir-alu-add r-rsp 0 8)
    (pop-reg! (&mut b) abi.compiler-reg-id-rdi)
    (pop-reg! (&mut b) abi.compiler-reg-id-rsi)
    (br! (&mut b) mo.mir-op-ret 0 0)
    (set! b.debug-fn (c-entry-debug-fn! st))
    (mo.mir-fn-builder-commit!
      (mo.mir-data-sink-from-address
        (bs.compiler-backend-state-mir-data-sink-address st))
      "__tl$c_entry"
      false
      false
      1
      (& b))))

(define (emit-win64-c-export-entry!
  [bases : i64]
  [target : bs.CompilerBackendTarget]
  [tp : bs.CompilerBackendTargetPolicy]
  [st : bs.CompilerBackendState]
  [pi : bs.CompilerBackendProgramIndex]
  [fname : i64]
  [params : (& ir.CompilerIrParamSeq)]
  [body : (& str)]
  [optional? : bool]) : unit
  (let
    [entry : String (bo.compiler-backend-index-extern-link-symbol pi fname)]
    [p : bf.CompilerBackendCEntryPlan
      (bf.compiler-backend-c-entry-plan bases pi params)]
    [sink : mo.MirDataSinkHandle
      (mo.mir-data-sink-from-address
        (bs.compiler-backend-state-mir-data-sink-address st))]
    [b : mo.MirFnBuilder
      (mo.mir-fn-builder-with-capacity (pick (<= p.len 4) 2 (+ 10 (* p.len 2))))]
    (mo.mir-fn-builder-begin-block! (&mut b))
    (if (<= p.len 4)
      (let
        [bsid : i64 (mo.mir-fn-builder-intern-sym! (&mut b) body)]
        [csid : i64 (mo.mir-fn-builder-intern-sym! (&mut b) "__tl$c_entry")]
        (mem! (&mut b) mo.mir-op-lea-sym 8 r-r11 0 0 0 0 bsid)
        (br! (&mut b) mo.mir-op-jmp-sym 0 csid))
      (begin
        (emit-prologue!
          (&mut b)
          true
          (&
            (array abi.compiler-reg-id-rsi abi.compiler-reg-id-rdi 0 0 0 0 0 0))
          2
          false
          p.frame
          true)
        (for [pos (it.range 4 p.len)]
          (let
            [off : i64 (bf.compiler-backend-c-entry-incoming-offset (& p) pos)]
            (if (and (< pos 6) (array-ref p.float-words pos))
              (fp-load-rsp! (&mut b) 8 pos off)
              (begin
                (mem! (&mut b) mo.mir-op-load 8 r-rax r-rsp no-reg 0 0 off)
                (if (< pos 6)
                  (rr!
                    (&mut b)
                    (abi.compiler-abi-gp-arg-register-id tp.abi (Internal) pos)
                    r-rax)
                  (mem!
                    (&mut b)
                    mo.mir-op-store-r
                    8
                    no-reg
                    r-rsp
                    r-rax
                    0
                    0
                    (bf.compiler-backend-outgoing-stack-arg-offset
                      target
                      (Internal)
                      (- pos 6))))))))
        (let
          [bsid : i64 (mo.mir-fn-builder-intern-sym! (&mut b) body)]
          (br! (&mut b) mo.mir-op-call-sym 0 bsid))
        (alu! (&mut b) mo.mir-op-alu-ri 8 mo.mir-alu-add r-rsp 0 p.frame)
        (pop-reg! (&mut b) abi.compiler-reg-id-rdi)
        (pop-reg! (&mut b) abi.compiler-reg-id-rsi)
        (br! (&mut b) mo.mir-op-ret 0 0)
        (set! b.debug-fn (c-entry-debug-fn! st))))
    (set! b.optional optional?)
    (mo.mir-fn-builder-commit!
      sink
      (& entry)
      (bs.compiler-backend-state-function-sections? st target)
      false
      1
      (& b))))

(define fb-ok : i64
  0)
(define fb-precheck-header-abi : i64
  2)
(define fb-precheck-ret-type : i64
  3)
(define fb-precheck-empty-or-phi : i64
  4)
(define fb-precheck-instr-shape : i64
  5)
(define fb-precheck-param-type : i64
  6)
(define fb-precheck-instr-ok : i64
  7)
(define fb-precheck-sym-runtime : i64
  8)
(define fb-lower-empty-seq : i64
  10)
(define fb-lower-scan-fail : i64
  11)
(define fb-lower-regalloc : i64
  12)
(define fb-lower-frame-limit : i64
  14)
(define fb-lower-scratch-guard : i64
  15)
(define fb-lower-compact-switch : i64
  16)
(define fb-lower-other : i64
  17)

;; Reason `code` at instruction `ii` of block `bi`.
(define (at-instr [code : i64] [bi : i64] [ii : i64]) : i64
  (bit-or code (bit-or (shl (+ bi 1) 8) (shl ii 36))))

;; The IR text of the instruction `code` names in `blocks`, or "".
(define (refused-instr
  [bases : i64]
  [blocks : (& ir.CompilerIrBlockList)]
  [code : i64])
  (:cold) : String
  (let
    [bi : i64 (- (bit-and (shr code 8) 0xfffffff) 1)]
    [ii : i64 (shr code 36)]
    (match blocks
      [(Array seq)
        (when
          (and (>= bi 0) (< bi seq.len))
          (match (& (array-ref seq.slots bi))
            [(Block _ ins)
              (when
                (< ii ins.len)
                (return
                  (str.trim
                    (&
                      (ir.compiler-ir-instr-render
                        (cis.InternStructuralSessionHandle 0)
                        bases
                        (& (array-ref ins.slots ii)))))))]))])
    ""))

(define (record-fallback!
  [st : bs.CompilerBackendState]
  [sym : (& str)]
  [code0 : i64]
  [instr : (& str)])
  (:cold) : unit
  (let
    [code : i64 (bit-and code0 255)]
    [sink : mo.MirDataSinkHandle
      (mo.mir-data-sink-from-address
        (bs.compiler-backend-state-mir-data-sink-address st))]
    (mo.mir-sink-record-fallback!
      sink
      sym
      (cond
        [(= code fb-precheck-header-abi) "precheck:header-abi"]
        [(= code fb-precheck-ret-type) "precheck:ret-type"]
        [(= code fb-precheck-empty-or-phi) "precheck:empty-or-phi"]
        [(= code fb-precheck-instr-shape) "precheck:instr-shape"]
        [(= code fb-precheck-param-type) "precheck:param-type"]
        [(= code fb-precheck-instr-ok) "precheck:instr-ok"]
        [(= code fb-precheck-sym-runtime) "precheck:sym-runtime"]
        [(= code fb-lower-empty-seq) "lower:empty-seq"]
        [(= code fb-lower-scan-fail) "lower:scan-fail"]
        [(= code fb-lower-regalloc) "lower:regalloc"]
        [(= code fb-lower-frame-limit) "lower:frame-limit"]
        [(= code fb-lower-scratch-guard) "lower:scratch-guard"]
        [(= code fb-lower-compact-switch) "lower:compact-switch"]
        [else "lower:other"])
      instr)))

;; `vec-bytes` gets the vector width of a function with a vector instruction, if
;; MIR takes it.
(define (precheck?
  [bases : i64]
  [tp : bs.CompilerBackendTargetPolicy]
  [st : bs.CompilerBackendState]
  [plan : bs.CompilerBackendRuntimePlan]
  [pi : bs.CompilerBackendProgramIndex]
  [func : (& fn ir.CompilerIrFunction)]
  [vw : i64]
  [vec-bytes : (&mut i64)]) : i64
  ;; Cheapest rejects first: id compares, then the instruction shape scan,
  ;; then per-instruction types and calls, and symbol-text scans last.
  (match func
    [(Function name params ret-ty vars raw-blocks fn-abi cold?)
      (when
        (or
          (< vars 0)
          (bc.compiler-backend-tls-current-arena-call-id? name)
          (cbi.compiler-builtin-backend-tl-alloc-id? name)
          (= name cbi.compiler-builtin-id-tl-alloc-global))
        (return fb-precheck-header-abi))
      (let
        [rt : i64 (ty-of bases pi ret-ty true)]
        [ret-unit : bool (!= (bit-and rt 128) 0)]
        [va : VecAbi (vec-abi func)]
        ;; The function's vector width, once a vector instruction needs it.
        [width : i64 (pick (> va.width 0) va.width -1)]
        (when (or (= rt 0) (< va.ret 0)) (return fb-precheck-ret-type))
        (when (> va.width 0) (set! (deref vec-bytes) va.width))
        (match raw-blocks
          [(Array seq)
            (when (<= seq.len 0) (return fb-precheck-empty-or-phi))
            (for [p (it.range 0 params.len)]
              (match (& (array-ref params.slots p))
                [(Param _ pty pid)
                  (when
                    (or
                      (not (arg-ty-ok? bases pi pty))
                      (not (var-ok? pid vars))
                      (< (vec-abi-param (& va) p) 0))
                    (return fb-precheck-param-type))]))
            (unless
              (empty-blocks-droppable? st seq)
              (return fb-precheck-empty-or-phi))
            (for [b (it.range 0 seq.len)]
              (match (& (array-ref seq.slots b))
                [(Block _ ins)
                  (let
                    [seen-non-phi : bool false]
                    (for [i (it.range 0 ins.len)]
                      (let
                        [instr : (& fn ir.CompilerIrInstr)
                          (& (array-ref ins.slots i))]
                        [vec? : bool false]
                        (match instr
                          [(Phi _ _ _)
                            (when
                              seen-non-phi
                              (return fb-precheck-empty-or-phi))]
                          [_ (set! seen-non-phi true)])
                        (unless
                          (and
                            (instr-shape-ok?
                              ret-unit
                              (= (+ i 1) ins.len)
                              instr
                              (&mut vec?))
                            (or
                              (not vec?)
                              (begin
                                (when
                                  (< width 0)
                                  (set!
                                    width
                                    (fn-vec-width fn-abi raw-blocks vw))
                                  (set! (deref vec-bytes) width))
                                (and
                                  (> width 0)
                                  (=
                                    (vty-bytes (vec-instr-ty instr width))
                                    width)))))
                          (return (at-instr fb-precheck-instr-shape b i)))
                        (unless
                          (instr-ok? bases tp st plan pi vars instr)
                          (return (at-instr fb-precheck-instr-ok b i))))))]))]))
      ;; Such a name belongs to a vector helper. Only hand-written IR gives one the
      ;; ordinary ABI.
      (if (and
        (ir.compiler-ir-function-abi-ordinary? fn-abi)
        (or
          (be_simd.compiler-backend-spmd-varying-return-function? st name)
          (be_simd.compiler-backend-spmd-mask-return-function? st name)
          (be_simd.compiler-backend-spmd-symbol-prefix?
            st
            name
            "__tl_spmd_ret_uniform_")))
        fb-precheck-sym-runtime
        fb-ok)]))

;; A jump to a C function: it needs no shadow space, leaves nothing in %rax to
;; extend, and takes no aggregate.
(define (c-tail-ok?
  [bases : i64]
  [fa : abi.CompilerRegTargetAbi]
  [pi : bs.CompilerBackendProgramIndex]
  [name : i64]
  [ptypes : (& ast.AstTypeList)]
  [ac : i64]) : bool
  (and
    (= (abi.compiler-abi-outgoing-shadow-space fa (Platform)) 0)
    (match (bf.compiler-backend-index-signature pi name)
      [(Some _ (Bool)) false]
      [(Some _ _) true]
      [(No) false])
    (not
      (bf.compiler-backend-extern-call-info-memory-args?
        (bo.compiler-backend-index-extern-call-info pi name)))
    (all? [i (it.range 0 (pick (< ac ptypes.len) ac ptypes.len))]
      (not
        (grp?
          (ty-of
            bases
            pi
            (&
              (ast.ast-type-segment-bases-get bases (array-ref ptypes.slots i)))
            false))))))

(define (direct-tail-ok?
  [bases : i64]
  [fa : abi.CompilerRegTargetAbi]
  [pi : bs.CompilerBackendProgramIndex]
  [frame? : bool]
  [in-stack-args : i64]
  [has-mem-param? : bool]
  [name : i64]
  [ac : i64]
  [tstack : i64]) : bool
  (let
    [conv : abi.CompilerCallConvention
      (regalloc.compiler-reg-direct-call-convention name)]
    [c-abi? : bool
      (bo.compiler-backend-extern-call-info-c-abi?
        (bo.compiler-backend-index-extern-call-info pi name))]
    [ptypes : ast.AstTypeList
      (bc.compiler-backend-call-param-types-index name pi)]
    (and
      (not frame?)
      ;; A C export of this program has C facts too, but its body is ours.
      (or
        (and
          (abi.compiler-abi-internal? conv)
          (bo.compiler-backend-index-function-defines? pi name))
        (and c-abi? (c-tail-ok? bases fa pi name (& ptypes) ac)))
      (<= tstack in-stack-args)
      (not (and has-mem-param? (> tstack 0)))
      (not (private-memory-args? bases fa conv c-abi? (& ptypes) ac)))))

(define (call-out-bytes-from
  [fa : abi.CompilerRegTargetAbi]
  [conv : abi.CompilerCallConvention]
  [st : i64]) : i64
  (let
    [sh : i64 (abi.compiler-abi-outgoing-shadow-space fa conv)]
    (if (or (> st 0) (> sh 0))
      (+ sh (* st 8))
      0)))

(define (call-out-bytes
  [fa : abi.CompilerRegTargetAbi]
  [pi : bs.CompilerBackendProgramIndex]
  [name : i64]
  [st : i64]) : i64
  (when (bc.compiler-backend-inline-arena-tls? name pi) (return 0))
  ;; The program declares no extern for an implicit runtime abort, whose
  ;; provider still follows the platform contract.
  (call-out-bytes-from
    fa
    (if (bf.compiler-backend-runtime-abort-call? pi name)
      (Platform)
      (regalloc.compiler-reg-direct-call-convention name))
    st))

(define (mark-args!
  [refs : (&mut (__tl_dyn-array bool))]
  [uses : (&mut (__tl_dyn-array i64))]
  [args : (& ir.CompilerIrCallArgs)]) : unit
  (for [k (it.range 0 (ir.compiler-ir-call-args-count args))]
    (let
      [av : ir.CompilerIrValue (call-arg-at args k)]
      (mark-val! refs uses (& av)))))

(define (note-call-dst!
  [refs : (&mut (__tl_dyn-array bool))]
  [written : (&mut (__tl_dyn-array bool))]
  [tys : (&mut (__tl_dyn-array i64))]
  [d : i64]
  [rt : i64]) : bool
  (if (= (bit-and rt 128) 0)
    (note-def! refs written tys d rt)
    (begin
      (set! (array-ref written d) true)
      true)))

(define (mark-val!
  [refs : (&mut (__tl_dyn-array bool))]
  [uses : (&mut (__tl_dyn-array i64))]
  [v : (& ir.CompilerIrValue)]) : unit
  (match v
    [(Var id)
      (when
        (var-ok? id (array-length refs))
        (set! (array-ref refs id) true)
        (set! (array-ref uses id) (+ (array-ref uses id) 1)))]
    [_ unit]))

(define (mark-uses!
  [refs : (&mut (__tl_dyn-array bool))]
  [uses : (&mut (__tl_dyn-array i64))]
  [ins : (& ir.CompilerIrInstr)]
  [ids : (&mut ir.CompilerIrIdList)]) : unit
  (set! ids.len 0)
  (ir.compiler-ir-instr-use-var-ids-into! ins ids)
  (for [u (it.range 0 ids.len)]
    (mark-val! refs uses (& (ir.CompilerIrValue.Var (array-ref ids.slots u))))))

(define (note-def!
  [refs : (&mut (__tl_dyn-array bool))]
  [written : (&mut (__tl_dyn-array bool))]
  [tys : (&mut (__tl_dyn-array i64))]
  [id : i64]
  [t : i64]) : bool
  (when (or (not (var-ok? id (array-length tys))) (= t 0)) (return false))
  (set! (array-ref refs id) true)
  (set! (array-ref written id) true)
  (let
    [prev : i64 (array-ref tys id)]
    (if (= prev 0)
      (begin
        (set! (array-ref tys id) t)
        true)
      ;; `set!` of an aggregate writes its address, as a pointer or a `u64`.
      (or (= prev t) (and (word-ty? prev) (word-ty? t))))))

;; A 64-bit integer or an address: any two are the same register word.
(define (word-ty? [t : i64]) : bool
  (or (= t 8) (= t 24) (= t 40)))

;; Group value test: only `Var`s of group type carry two words.
(define (vgrp? [tys : (& (__tl_dyn-array i64))] [v : (& ir.CompilerIrValue)]) : bool
  (match v
    [(Var id) (and (var-ok? id (array-length tys)) (grp? (array-ref tys id)))]
    [_ false]))

(define (args-grp-ok-list?
  [bases : i64]
  [pi : bs.CompilerBackendProgramIndex]
  [tys : (& (__tl_dyn-array i64))]
  [ptypes : (& ast.AstTypeList)]
  [args : (& ir.CompilerIrCallArgs)]) : bool
  (for [i (it.range 0 (ir.compiler-ir-call-args-count args))]
    (let
      [av : ir.CompilerIrValue (call-arg-at args i)]
      (when
        (and
          (< i ptypes.len)
          (!=
            (vgrp? tys (& av))
            (grp?
              (ty-of
                bases
                pi
                (&
                  (ast.ast-type-segment-bases-get
                    bases
                    (array-ref ptypes.slots i)))
                false))))
        (return false))))
  true)

(define (args-grp-ok?
  [bases : i64]
  [pi : bs.CompilerBackendProgramIndex]
  [tys : (& (__tl_dyn-array i64))]
  [name : i64]
  [args : (& ir.CompilerIrCallArgs)]) : bool
  (let
    [ptypes : ast.AstTypeList
      (direct-call-ptypes pi name (ir.compiler-ir-call-args-count args))]
    (args-grp-ok-list? bases pi tys (& ptypes) args)))

(define (no-grp-args?
  [tys : (& (__tl_dyn-array i64))]
  [args : (& ir.CompilerIrCallArgs)]) : bool
  (all? [i (it.range 0 (ir.compiler-ir-call-args-count args))]
    (let
      [av : ir.CompilerIrValue (call-arg-at args i)]
      (not (vgrp? tys (& av))))))

;; Fail closed unless every operand's word count matches what its instruction
;; moves: groups flow only through Mov/Phi/Pack/Word/Call/Return/Load/StorePtr,
;; and address-taken groups are their own one-var AddrOf range (16-byte slot).
(define (groups-ok?
  [bases : i64]
  [pi : bs.CompilerBackendProgramIndex]
  [tys : (& (__tl_dyn-array i64))]
  [fstack : (& (__tl_dyn-array bool))]
  [awords : (& (__tl_dyn-array i64))]
  [ret-g : bool]
  [seq : (& ir.CompilerIrBlockSeq)]) : bool
  (for [u (it.range 0 (array-length tys))]
    (let
      [w : i64 (array-ref awords u)]
      (for [k (it.range (pick (> w 0) (+ (- u w) 1) u) u)]
        (when (grp? (array-ref tys k)) (return false)))
      (when
        (and (grp? (array-ref tys u)) (array-ref fstack u) (!= w 1))
        (return false))))
  (for [bi (it.range 0 seq.len)]
    (match (& (array-ref seq.slots bi))
      [(Block _ instrs)
        (for [ii (it.range 0 instrs.len)]
          (unless
            (match (& (array-ref instrs.slots ii))
              [(Mov d s _) (= (grp? (array-ref tys d)) (vgrp? tys s))]
              [(Phi d inputs _)
                (let
                  [g : bool (grp? (array-ref tys d))]
                  (for [k
                    (it.range 0 (ir.compiler-ir-phi-input-seq-count inputs))]
                    (when
                      (!=
                        (vgrp?
                          tys
                          (&
                            (array-ref
                              inputs.slots
                              (+ (cast inputs.start : i64) k)).value))
                        g)
                      (return false)))
                  true)]
              [(Pack d ws _)
                (and
                  (grp? (array-ref tys d))
                  (not (vgrp? tys (& (array-ref ws.slots 0))))
                  (not (vgrp? tys (& (array-ref ws.slots 1)))))]
              [(Word d src _ _)
                (and (vgrp? tys src) (not (grp? (array-ref tys d))))]
              [(or (Call _ name args _) (TailCall name args _))
                (args-grp-ok? bases pi tys name args)]
              [(CallIndirect p)
                (let
                  [pt : ast.AstTypeList
                    (bc.compiler-backend-closure-call-param-types
                      bases
                      (& p.signature))]
                  (and
                    (not (vgrp? tys (& p.callee)))
                    (args-grp-ok-list? bases pi tys (& pt) (& p.args))))]
              [(TailCallIndirect f args sig)
                (let
                  [pt : ast.AstTypeList
                    (bc.compiler-backend-closure-call-param-types
                      bases
                      (& (ir-ty sig)))]
                  (and
                    (not (vgrp? tys f))
                    (args-grp-ok-list? bases pi tys (& pt) args)))]
              [(SpmdCall p)
                (let
                  [pt : ast.AstTypeList
                    (bc.compiler-backend-spmd-internal-arg-types p)]
                  [args : ir.CompilerIrCallArgs
                    (bc.compiler-backend-spmd-internal-args p)]
                  (args-grp-ok-list? bases pi tys (& pt) (& args)))]
              [(CallIndirectC p) (not (vgrp? tys (& p.callee)))]
              [(CallCAbiStoreResult p)
                (and
                  (not (vgrp? tys (& p.base)))
                  (args-grp-ok? bases pi tys p.name (& p.args)))]
              [(CallIndirectCAbiStoreResult p)
                (and
                  (not (vgrp? tys (& p.base)))
                  (not (vgrp? tys (& p.callee))))]
              [(Syscall _ args) (no-grp-args? tys args)]
              [(CpuId _ l s _) (and (not (vgrp? tys l)) (not (vgrp? tys s)))]
              [(Xgetbv _ idx) (not (vgrp? tys idx))]
              [(Return (Some v)) (= (vgrp? tys v) ret-g)]
              [(Load _ p _) (not (vgrp? tys p))]
              [(or (StorePtr p v ty) (StoreOwned p v ty))
                (and
                  (not (vgrp? tys p))
                  (= (vgrp? tys v) (grp? (ty-of bases pi ty false))))]
              [(Store _ v ty)
                (= (vgrp? tys v) (grp? (ty-of bases pi ty false)))]
              [(or (UnOp _ _ v _) (Cast _ v _ _) (Bitcast _ v _ _)
                   (Branch v _ _) (TotalEnumBranch v _ _))
                (not (vgrp? tys v))]
              ;; A compare of a whole group reads its first word (an enum tag).
              [(BinOp _ op l r ty)
                (or
                  (and (not (vgrp? tys l)) (not (vgrp? tys r)))
                  (and
                    (ir.compiler-ir-binop-compare? op)
                    (let
                      [t : i64 (ty-of bases pi (& (ir-ty ty)) false)]
                      (and (= (ty-w t) 8) (not (grp? t))))))]
              [(Gep _ base off _)
                (and (not (vgrp? tys base)) (not (vgrp? tys off)))]
              [(FloatMulAdd p)
                (not
                  (or
                    (vgrp? tys (& p.a))
                    (vgrp? tys (& p.b))
                    (vgrp? tys (& p.c))))]
              [(Select sp)
                (and
                  (not (vgrp? tys (& sp.mask)))
                  (not (vgrp? tys (& sp.on-true)))
                  (not (vgrp? tys (& sp.on-false))))]
              [_ true])
            (return false)))]))
  true)

;; Incoming per-word codes (2 per param) of each Internal param into `ppos`.
;; Returns the incoming stack-slot count.
(define (param-words
  [bases : i64]
  [fa : abi.CompilerRegTargetAbi]
  [pi : bs.CompilerBackendProgramIndex]
  [params : (& ir.CompilerIrParamSeq)]
  [va : (& VecAbi)]
  [ppos : (&mut (__tl_dyn-array i64))]) : i64
  (let
    [cell : i64 pos-cell0]
    [gp-rcnt : i64 (abi.compiler-abi-gp-arg-register-count fa (Internal))]
    [fp-rcnt : i64 (abi.compiler-abi-float-arg-register-count fa (Internal))]
    [indep? : bool (abi.compiler-abi-arg-banks-independent? fa (Internal))]
    [sysv? : bool (abi.compiler-abi-aggregate-eightbyte-classes? fa (Internal))]
    [cur : (Array i64 3) (array 0 0 0)]
    (for [p (it.range 0 params.len)]
      (match (& (array-ref params.slots p))
        [(Param _ pty _)
          (when
            (!= (vec-abi-param va p) 0)
            (set! (array-ref ppos (* p 2)) cell)
            (set! (array-ref ppos (+ (* p 2) 1)) cell)
            (+= cell 1)
            (continue))
          (arg-step!
            indep?
            sysv?
            gp-rcnt
            fp-rcnt
            (ty-of bases pi pty false)
            (private-mem-size bases sysv? pty)
            (&mut cur)
            ppos
            p)]))
    (array-ref cur 2)))

;; Room for the MIR of `seq`: about two machine instructions per IR
;; instruction plus the prologue and epilogue.
(define (mir-capacity-hint [seq : (& ir.CompilerIrBlockSeq)]) : i64
  (let
    [n : i64 16]
    (for [b (it.range 0 seq.len)]
      (match (& (array-ref seq.slots b))
        [(Block _ ins) (+= n (* 2 ins.len))]))
    n))

(define (vec-note! [vt : (&mut (__tl_dyn-array i64))] [d : i64] [t : i64]) : bool
  (cond
    [(not (var-ok? d (array-length vt))) false]
    [(= (array-ref vt d) 0)
      (set! (array-ref vt d) t)
      true]
    [else (same-vreg? (array-ref vt d) t)]))

;; What `vec-vars` returns when instruction `bad` (`at-instr`) breaks a class: the
;; last of the `vars + 1` elements is `bad`.
(define (vec-vars-failed [vars : i64] [bad : i64])
  (:cold) : (__tl_dyn-array i64)
  (let
    [vt : (__tl_dyn-array i64) (__tl_make-array i64 (+ vars 1))]
    (set! (array-ref vt vars) bad)
    vt))

;; The vector type (`ty-vi`/`ty-vf`) of every var a vector instruction defines,
;; closed over var-to-var moves both ways (as the SIMD plan classes them);
;; empty when the function has no vector value, and `vars + 1` long when the
;; class is not closed: a vector value reaching any other instruction, a
;; non-vector def of a vector var, or two register widths or a mask meeting.
(define (vec-vars
  [vars : i64]
  [params : (& ir.CompilerIrParamSeq)]
  [va : (& VecAbi)]
  [seq : (& ir.CompilerIrBlockSeq)]
  [vw : i64]) : (__tl_dyn-array i64)
  (unless
    (or
      (> va.width 0)
      (any? [bi (it.range 0 seq.len)]
        (match (& (array-ref seq.slots bi))
          [(Block _ ins)
            (any? [i (it.range 0 ins.len)]
              (vec-instr? (& (array-ref ins.slots i))))])))
    (return (__tl_make-array i64 0)))
  (let
    [vt : (__tl_dyn-array i64) (__tl_make-array i64 vars)]
    [any : bool (> va.width 0)]
    [ok : bool true]
    [bad : i64 0]
    (for [p (it.range 0 (array-length va.params))]
      (match (& (array-ref params.slots p))
        [(Param _ _ pid) (set! (array-ref vt pid) (array-ref va.params p))]))
    (for [bi (it.range 0 seq.len)]
      (match (& (array-ref seq.slots bi))
        [(Block _ ins)
          (for [i (it.range 0 ins.len)]
            (let
              [ty-d : (Array i64 2)
                (match (& (array-ref ins.slots i))
                  [(or (Splat d _ lanes ty) (LaneId d lanes ty))
                    (array d (val-ty lanes ty vw))]
                  [(VectorLoad d _ _ lanes ty)
                    (array d (vec-ty lanes (& (ir-ty ty))))]
                  [(VectorBinOp p) (array p.dst (vec-ty p.lanes (& p.ty)))]
                  [(GatherLoad p) (array p.dst (vec-ty p.lanes (& p.ty)))]
                  [(VectorShuffle p) (array p.dst (vec-ty p.lanes (& p.ty)))]
                  [(VectorUnOp p) (array p.dst (vec-ty p.lanes (& p.ty)))]
                  [(VectorPrefix p) (array p.dst (val-ty p.lanes (& p.ty) vw))]
                  [(VectorCompare p) (array p.dst (mask-ty p.lanes vw))]
                  [(PredicatedLoad p)
                    (array p.dst (val-ty p.lanes (& p.ty) vw))]
                  [(Select p)
                    (if (> p.lanes 0)
                      (array p.dst (val-ty p.lanes (& p.ty) vw))
                      (array -1 0))]
                  [(or (MaskBinOp d _ _ _ lanes) (TailMask d _ _ lanes)
                       (MaskNot d _ lanes))
                    (array d (mask-ty lanes vw))]
                  [(SpmdCall p)
                    (match (& p.result)
                      [(Value d (or (Varying) (Mask)) _)
                        (if (spmd-scalar? p)
                          (array -1 0)
                          (array d (spmd-result-ty p)))]
                      [_ (array -1 0)])]
                  [_ (array -1 0)])]
              (when
                (>= (array-ref ty-d 0) 0)
                (set! any true)
                (unless
                  (and
                    (!= (array-ref ty-d 1) 0)
                    (vec-note! (&mut vt) (array-ref ty-d 0) (array-ref ty-d 1)))
                  (set! ok false)
                  (set! bad (at-instr 0 bi i))))))]))
    (when
      (or (not any) (not ok))
      (return
        (if ok
          (__tl_make-array i64 0)
          (vec-vars-failed vars bad))))
    (let
      [changed : bool true]
      (while (and changed ok)
        (set! changed false)
        (for [bi (it.range 0 seq.len)]
          (match (& (array-ref seq.slots bi))
            [(Block _ ins)
              (for [i (it.range 0 ins.len)]
                (match (& (array-ref ins.slots i))
                  [(Mov d (Var src) _)
                    (when
                      (and (var-ok? d vars) (var-ok? src vars))
                      (let
                        [a : i64 (array-ref vt d)]
                        [c : i64 (array-ref vt src)]
                        (cond
                          [(same-vreg? a c) unit]
                          [(and (!= a 0) (!= c 0))
                            (set! ok false)
                            (set! bad (at-instr 0 bi i))]
                          [(= a 0)
                            (set! (array-ref vt d) c)
                            (set! changed true)]
                          [else
                            (set! (array-ref vt src) a)
                            (set! changed true)])))]
                  [_ unit]))]))))
    ;; Every use and def of a vector var is a vector operand slot.
    (let
      [ids : ir.CompilerIrIdList (ir.compiler-ir-id-list-new)]
      (for [bi (it.range 0 seq.len)]
        (match (& (array-ref seq.slots bi))
          [(Block _ ins)
            (for [i (it.range 0 ins.len)]
              (let
                [instr (& (array-ref ins.slots i))]
                (unless
                  (vec-slots-ok? (& vt) va.ret instr (&mut ids))
                  (set! ok false)
                  (set! bad (at-instr 0 bi i)))))])))
    (when ok (vec-non-nan! vars seq (&mut vt)))
    (if ok
      vt
      (vec-vars-failed vars bad))))

;; Mark (`ty-vnn`) the float vector vars whose lanes are provably non-NaN: a
;; float op may then commute its operands
;; without changing which NaN propagates.
(define (vec-non-nan!
  [vars : i64]
  [seq : (& ir.CompilerIrBlockSeq)]
  [vt : (&mut (__tl_dyn-array i64))]) : unit
  (let
    [defs : (__tl_dyn-array i64) (__tl_make-array i64 vars)]
    [changed : bool true]
    (for [bi (it.range 0 seq.len)]
      (match (& (array-ref seq.slots bi))
        [(Block _ ins)
          (for [i (it.range 0 ins.len)]
            (let
              [d : i64 (ir.compiler-ir-instr-dst (& (array-ref ins.slots i)))]
              (when (var-ok? d vars) (+= (array-ref defs d) 1))))]))
    (while changed
      (set! changed false)
      (for [bi (it.range 0 seq.len)]
        (match (& (array-ref seq.slots bi))
          [(Block _ ins)
            (for [i (it.range 0 ins.len)]
              (let
                [nn : bool
                  (match (& (array-ref ins.slots i))
                    [(Splat d (F64 bits) _ ty)
                      (and
                        (= (array-ref defs d) 1)
                        (bo.compiler-backend-float-bits-non-nan? ty bits))]
                    [(Mov d (Var src) _)
                      (and
                        (var-ok? d vars)
                        (var-ok? src vars)
                        (= (array-ref defs d) 1)
                        (!= (bit-and (array-ref vt src) ty-vnn) 0))]
                    [_ false])]
                [d : i64 (ir.compiler-ir-instr-dst (& (array-ref ins.slots i)))]
                (when
                  (and
                    nn
                    (ty-vf? (array-ref vt d))
                    (= (bit-and (array-ref vt d) ty-vnn) 0))
                  (set! (array-ref vt d) (bit-or (array-ref vt d) ty-vnn))
                  (set! changed true))))])))))

(define (vec-of [vt : (& (__tl_dyn-array i64))] [v : (& ir.CompilerIrValue)]) : i64
  (match v
    [(Var id)
      (if (var-ok? id (array-length vt))
        (array-ref vt id)
        0)]
    [_ 0]))

;; Whether a value of type `t` is `lanes` x `elem`, and a mask of type `m` is for
;; its lanes: `bool` lanes are a mask themselves.
(define (mask-for? [m : i64] [t : i64] [lanes : i64] [elem : (& ast.AstType)]) : bool
  (if (= (elem-of elem) el-bool)
    (and (mask-ty? m) (same-vreg? t m))
    (and (same-vreg? t (vec-ty lanes elem)) (= m (mask-of lanes elem)))))

;; Whether `instr` reads vector vars exactly in its vector operand slots and
;; defines one exactly when it is a vector def (or a move of one).
(define (vec-slots-ok?
  [vt : (& (__tl_dyn-array i64))]
  [ret : i64]
  [instr : (& ir.CompilerIrInstr)]
  [ids : (&mut ir.CompilerIrIdList)]) : bool
  (match instr
    [(Splat _ v _ _) (= (vec-of vt v) 0)]
    [(LaneId _ _ _) true]
    [(GatherLoad p)
      (and
        (= (vec-of vt (& p.base)) 0)
        (= (vec-of vt (& p.index-base)) 0)
        (= (vec-of vt (& p.index)) 0))]
    [(VectorShuffle p)
      (let
        [t : i64 (vec-ty p.lanes (& p.ty))]
        [st : i64 (bit-or ty-vi (bit-and t (bit-or ty-vy ty-vz)))]
        (and
          (same-vreg? (vec-of vt (& p.source)) t)
          (same-vreg? (vec-of vt (& p.selector-low)) st)
          (match (& p.selector-high)
            [(Some v) (same-vreg? (vec-of vt v) st)]
            [(No) true])
          (= (vec-of vt (& p.active-lanes)) 0)))]
    [(VectorLoad _ base idx _ _)
      (and (= (vec-of vt base) 0) (= (vec-of vt idx) 0))]
    [(VectorStore p)
      (and
        (= (vec-of vt (& p.base)) 0)
        (= (vec-of vt (& p.index)) 0)
        (same-vreg? (vec-of vt (& p.value)) (vec-ty p.lanes (& p.ty))))]
    [(VectorBinOp p)
      (let
        [t : i64 (vec-ty p.lanes (& p.ty))]
        (and
          (same-vreg? (vec-of vt (& p.lhs)) t)
          (same-vreg? (vec-of vt (& p.rhs)) t)))]
    [(VectorPrefix p)
      (let
        [t : i64 (vec-of vt (& (ir.CompilerIrValue.Var p.dst)))]
        (and
          (same-vreg? (vec-of vt (& p.src)) t)
          (match (& p.carry)
            [(Unit) true]
            [_ (same-vreg? (vec-of vt (& p.carry)) t)])))]
    [(VectorUnOp p)
      (and
        (same-vreg? (vec-of vt (& p.src)) (vec-ty p.lanes (& p.ty)))
        (match (& p.mask)
          [(No) true]
          [(Some m) (= (vec-of vt m) (mask-of p.lanes (& p.ty)))]))]
    [(VectorReduce d _ src lanes ty)
      (and
        (same-vreg? (vec-of vt src) (vec-ty lanes (& (ir-ty ty))))
        (= (vec-of vt (& (ir.CompilerIrValue.Var d))) 0))]
    [(Mov d src _)
      (same-vreg? (vec-of vt (& (ir.CompilerIrValue.Var d))) (vec-of vt src))]
    [(VectorCompare p)
      (let
        [t : i64 (vec-of vt (& p.lhs))]
        (and
          (if (= (elem-of (& p.ty)) el-bool)
            (mask-ty? t)
            (same-vreg? t (vec-ty p.lanes (& p.ty))))
          (same-vreg? (vec-of vt (& p.rhs)) t)))]
    [(MaskNot _ v _) (mask-ty? (vec-of vt v))]
    [(MaskReduce d _ v _)
      (and
        (mask-ty? (vec-of vt v))
        (= (vec-of vt (& (ir.CompilerIrValue.Var d))) 0))]
    [(MaskBinOp _ _ l r _)
      (and (mask-ty? (vec-of vt l)) (= (vec-of vt r) (vec-of vt l)))]
    [(TailMask _ idx end _) (and (= (vec-of vt idx) 0) (= (vec-of vt end) 0))]
    [(PredicatedLoad p)
      (and
        (= (vec-of vt (& p.base)) 0)
        (= (vec-of vt (& p.index)) 0)
        (mask-for?
          (vec-of vt (& p.mask))
          (vec-of vt (& (ir.CompilerIrValue.Var p.dst)))
          p.lanes
          (& p.ty)))]
    [(PredicatedStore p)
      (and
        (= (vec-of vt (& p.base)) 0)
        (= (vec-of vt (& p.index)) 0)
        (mask-for?
          (vec-of vt (& p.mask))
          (vec-of vt (& p.value))
          p.lanes
          (& p.ty)))]
    [(Select p)
      (if (> p.lanes 0)
        (let
          [t : i64 (vec-of vt (& p.on-true))]
          (and
            (mask-for? (vec-of vt (& p.mask)) t p.lanes (& p.ty))
            (same-vreg? (vec-of vt (& p.on-false)) t)))
        (vec-free? vt instr ids))]
    [(Return (Some v)) (same-vreg? (vec-of vt v) ret)]
    [(SpmdCall p)
      (if (spmd-scalar? p)
        (vec-free? vt instr ids)
        (and
          (match (& p.active-mask)
            [(Bool _) true]
            [_ (= (vec-of vt (& p.active-mask)) (spmd-mask-ty p))])
          (all? [i (it.range 0 p.args.len)]
            (match (& (array-ref p.args.slots i))
              [(Arg (Mask) (Bool _) _) true]
              [(Arg _ v _) (same-vreg? (vec-of vt v) (spmd-arg-ty p i))]))
          (match (& p.result)
            [(Unit) true]
            [(Value d _ _)
              (= (vec-of vt (& (ir.CompilerIrValue.Var d))) (spmd-result-ty p))])))]
    [_ (vec-free? vt instr ids)]))

;; Whether `instr` neither reads nor defines a vector var.
(define (vec-free?
  [vt : (& (__tl_dyn-array i64))]
  [instr : (& ir.CompilerIrInstr)]
  [ids : (&mut ir.CompilerIrIdList)]) : bool
  (let
    [d : i64 (ir.compiler-ir-instr-dst instr)]
    (set! ids.len 0)
    (ir.compiler-ir-instr-use-var-ids-into! instr ids)
    (and
      (or (< d 0) (= (vec-of vt (& (ir.CompilerIrValue.Var d))) 0))
      (not
        (any? [u (it.range 0 ids.len)]
          (!=
            (vec-of vt (& (ir.CompilerIrValue.Var (array-ref ids.slots u))))
            0))))))

(define (scan-fn-with-tail
  [vw : i64]
  [bases : i64]
  [tp : bs.CompilerBackendTargetPolicy]
  [pi : bs.CompilerBackendProgramIndex]
  [vars : i64]
  [params : (& ir.CompilerIrParamSeq)]
  [va : (& VecAbi)]
  [ret-t : i64]
  [no-tail? : bool]
  [seq : (& fn ir.CompilerIrBlockSeq)]) : ScanInfo
  (let
    [refs : (__tl_dyn-array bool) (__tl_make-array bool vars)]
    [written : (__tl_dyn-array bool) (__tl_make-array bool vars)]
    [uses : (__tl_dyn-array i64) (__tl_make-array i64 vars)]
    [tys : (__tl_dyn-array i64) (__tl_make-array i64 vars)]
    [fstack : (__tl_dyn-array bool) (__tl_make-array bool vars)]
    [awords : (__tl_dyn-array i64) (__tl_make-array i64 vars)]
    [phi-end : (__tl_dyn-array i64) (__tl_make-array i64 seq.len)]
    [lbls : lmap.Map (lmap.with-capacity seq.len)]
    [b0-lbl : i64
      (match (& (array-ref seq.slots 0))
        [(Block l _) l])]
    [b0-hit : bool false]
    [loop : bool false]
    [var-sh : bool false]
    [has-calls : bool false]
    [has-real-calls : bool false]
    [has-atomic : bool false]
    [has-sys : bool false]
    [has-alloc : bool false]
    [has-addrof : bool false]
    [tails? : bool false]
    ;; Whether a frame address can escape: 0 not yet known, 1 no, 2 yes.
    [esc : i64 0]
    [tframe : (__tl_dyn-array bool) (__tl_make-array bool seq.len)]
    [has-phis : bool false]
    [max-out : i64 0]
    [var-div : bool false]
    [ok : bool true]
    [ppos : (__tl_dyn-array i64) (__tl_make-array i64 (* params.len 2))]
    [vt : (__tl_dyn-array i64) (vec-vars vars params va seq vw)]
    [vids : ir.CompilerIrIdList (ir.compiler-ir-id-list-new)]
    [bad : i64 0]
    [_vt-ok : unit
      (when
        (> (array-length vt) vars)
        (set! ok false)
        (set! bad (array-ref vt vars)))]
    [in-stack : i64 (param-words bases tp.abi pi params va (&mut ppos))]
    [has-mem-param? : bool
      (any? [p (it.range 0 params.len)]
        (pos-is-mem? (array-ref ppos (* p 2))))]
    [none : (__tl_dyn-array i64) (__tl_make-array i64 0)]
    (for [p (it.range 0 params.len)]
      (match (& (array-ref params.slots p))
        [(Param _ pty pid)
          (let
            [t : i64 (ty-of bases pi pty false)]
            (if (or
              (not (var-ok? pid vars))
              (and (= t 0) (not (unit-ty? bases pty))))
              (set! ok false)
              ;; A vector home's type is its vector's, not its element's.
              (set!
                (array-ref tys pid)
                (if (and ok (!= (vec-abi-param va p) 0))
                  (array-ref vt pid)
                  t))))]))
    (for [bi (it.range 0 seq.len)]
      (match (& (array-ref seq.slots bi))
        [(Block _ instrs)
          (for [ii (it.range 0 instrs.len)]
            (match (& (array-ref instrs.slots ii))
              [(Alloc _ _) (set! has-alloc true)]
              [(or (AddrOf _ _ _) (Lend _ _ _))
                (set! has-alloc true)
                (set! has-addrof true)]
              [(or (TailCall _ _ _) (TailCallIndirect _ _ _))
                (set! tails? true)]
              [_ unit]))]))
    ;; A tail call retires the frame unless a block
    ;; creating an address of it reaches the call and the address can escape.
    (when
      (and tails? has-alloc)
      (set! tframe (ir.compiler-ir-block-seq-frame-reach seq)))
    (for [bi (it.range 0 seq.len)]
      (match (& (array-ref seq.slots bi))
        [(Block lbl instrs)
          (lmap.insert-ref! (&mut lbls) lbl bi)
          (let
            [pe : i64 0]
            (for [ii (it.range 0 instrs.len)]
              (match (& (array-ref instrs.slots ii))
                [(Phi d inputs ty)
                  (set! pe (+ ii 1))
                  (set! has-phis true)
                  (for [k
                    (it.range 0 (ir.compiler-ir-phi-input-seq-count inputs))]
                    (mark-val!
                      (&mut refs)
                      (&mut uses)
                      (&
                        (array-ref inputs.slots (+ (cast inputs.start : i64) k)).value)))
                  (let
                    [t : i64 (ty-of bases pi ty true)]
                    (if (= (bit-and t 128) 0)
                      (unless
                        (note-def! (&mut refs) (&mut written) (&mut tys) d t)
                        (set! ok false))
                      (set! (array-ref written d) true)))]
                ;; Not a reference: an alloc nothing reads or addresses
                ;; needs no slot.
                [(Alloc d _)
                  (set! (array-ref fstack d) true)
                  (set! (array-ref written d) true)]
                [(AddrOf d src w)
                  (let
                    [lo : i64 (+ (- src w) 1)]
                    (if (< lo 0)
                      (set! ok false)
                      (begin
                        (when
                          (> w (array-ref awords src))
                          (set! (array-ref awords src) w))
                        (for [k (it.range lo (+ src 1))]
                          (set! (array-ref fstack k) true)
                          (set! (array-ref written k) true)
                          (set! (array-ref refs k) true))))
                    (unless
                      (note-def! (&mut refs) (&mut written) (&mut tys) d 8)
                      (set! ok false)))]
                [(Lend d (Var src) _)
                  (when
                    (< (array-ref awords src) 1)
                    (set! (array-ref awords src) 1))
                  (set! (array-ref fstack src) true)
                  (set! (array-ref written src) true)
                  (set! (array-ref refs src) true)
                  (unless
                    (note-def! (&mut refs) (&mut written) (&mut tys) d 8)
                    (set! ok false))]
                [(Call d name args ty)
                  (set! has-calls true)
                  (let
                    [imem : String
                      (bf.compiler-backend-inline-memory-helper pi name)]
                    (if (str.eq (& imem) "")
                      (set! has-real-calls true)
                      (when
                        (bf.compiler-backend-atomic-call-name? (& imem))
                        (set! has-atomic true))))
                  (let
                    [ac : i64 (ir.compiler-ir-call-args-count args)]
                    [st : i64
                      (call-words
                        bases
                        tp.abi
                        pi
                        name
                        args
                        (& tys)
                        ac
                        (&mut none))]
                    [ob : i64 (call-out-bytes tp.abi pi name st)]
                    (when (> ob max-out) (set! max-out ob))
                    (mark-args! (&mut refs) (&mut uses) args))
                  (unless
                    (note-call-dst!
                      (&mut refs)
                      (&mut written)
                      (&mut tys)
                      d
                      (ty-of bases pi (& (ir-ty ty)) true))
                    (set! ok false))]
                [(TailCall name args _)
                  (let
                    [ac : i64 (ir.compiler-ir-call-args-count args)]
                    [st : i64
                      (call-words
                        bases
                        tp.abi
                        pi
                        name
                        args
                        (& tys)
                        ac
                        (&mut none))]
                    [_ : unit
                      (when
                        (and (array-ref tframe bi) (= esc 0))
                        (set!
                          esc
                          (pick
                            (ir.compiler-ir-block-seq-capture-frame? seq)
                            2
                            1)))]
                    [fr : bool
                      (or no-tail? (and (array-ref tframe bi) (= esc 2)))]
                    (mark-args! (&mut refs) (&mut uses) args)
                    (set! (array-ref tframe bi) fr)
                    (unless
                      (direct-tail-ok?
                        bases
                        tp.abi
                        pi
                        fr
                        in-stack
                        has-mem-param?
                        name
                        ac
                        st)
                      (set! has-calls true)
                      (set! has-real-calls true)
                      (let
                        [ob : i64 (call-out-bytes tp.abi pi name st)]
                        (when (> ob max-out) (set! max-out ob)))))]
                [(CallIndirect p)
                  (set! has-calls true)
                  (set! has-real-calls true)
                  (mark-val! (&mut refs) (&mut uses) (& p.callee))
                  (mark-args! (&mut refs) (&mut uses) (& p.args))
                  (let
                    [pt : ast.AstTypeList
                      (bc.compiler-backend-closure-call-param-types
                        bases
                        (& p.signature))]
                    [st : i64
                      (call-words-from
                        bases
                        tp.abi
                        (Internal)
                        false
                        pi
                        (& pt)
                        (& p.args)
                        (& tys)
                        (ir.compiler-ir-call-args-count (& p.args))
                        1
                        (&mut none))]
                    [ob : i64 (call-out-bytes-from tp.abi (Internal) st)]
                    (when (> ob max-out) (set! max-out ob))
                    (unless
                      (note-call-dst!
                        (&mut refs)
                        (&mut written)
                        (&mut tys)
                        p.dst
                        (ty-of bases pi (& p.ty) true))
                      (set! ok false)))]
                [(SpmdCall p)
                  (set! has-calls true)
                  (set! has-real-calls true)
                  (let
                    [args : ir.CompilerIrCallArgs
                      (bc.compiler-backend-spmd-internal-args p)]
                    [pt : ast.AstTypeList
                      (bc.compiler-backend-spmd-internal-arg-types p)]
                    [st : i64
                      (call-words-from
                        bases
                        tp.abi
                        (Internal)
                        false
                        pi
                        (& pt)
                        (& args)
                        (& tys)
                        pt.len
                        0
                        (&mut none))]
                    [ob : i64 (spmd-out-bytes p st)]
                    (when (> ob max-out) (set! max-out ob))
                    (mark-args! (&mut refs) (&mut uses) (& args))
                    (unless
                      (spmd-scalar? p)
                      (mark-val! (&mut refs) (&mut uses) (& p.active-mask))
                      (for [i (it.range 0 p.args.len)]
                        (match (& (array-ref p.args.slots i))
                          [(Arg (Uniform) _ _) unit]
                          [(Arg _ v _) (mark-val! (&mut refs) (&mut uses) v)])))
                    (match (& p.result)
                      [(Unit) unit]
                      [(Value d _ ty)
                        (unless
                          (note-call-dst!
                            (&mut refs)
                            (&mut written)
                            (&mut tys)
                            d
                            (if (or (spmd-scalar? p) (= (spmd-result-ty p) 0))
                              (ty-of bases pi ty true)
                              (array-ref vt d)))
                          (set! ok false))]))]
                [(TailCallIndirect func args sig)
                  (mark-val! (&mut refs) (&mut uses) func)
                  (mark-args! (&mut refs) (&mut uses) args)
                  (let
                    [pt : ast.AstTypeList
                      (bc.compiler-backend-closure-call-param-types
                        bases
                        (& (ir-ty sig)))]
                    [st : i64
                      (call-words-from
                        bases
                        tp.abi
                        (Internal)
                        false
                        pi
                        (& pt)
                        args
                        (& tys)
                        (ir.compiler-ir-call-args-count args)
                        1
                        (&mut none))]
                    [_ : unit
                      (when
                        (and (array-ref tframe bi) (= esc 0))
                        (set!
                          esc
                          (pick
                            (ir.compiler-ir-block-seq-capture-frame? seq)
                            2
                            1)))]
                    [fr : bool
                      (or no-tail? (and (array-ref tframe bi) (= esc 2)))]
                    (set! (array-ref tframe bi) fr)
                    (when
                      (or fr (> st 0))
                      (set! has-calls true)
                      (set! has-real-calls true)
                      (let
                        [ob : i64 (call-out-bytes-from tp.abi (Internal) st)]
                        (when (> ob max-out) (set! max-out ob)))))]
                [(CallIndirectC p)
                  (set! has-calls true)
                  (set! has-real-calls true)
                  (mark-val! (&mut refs) (&mut uses) (& p.callee))
                  (mark-args! (&mut refs) (&mut uses) (& p.args))
                  (let
                    [empty-pt : ast.AstTypeList (ast.ast-type-list-new)]
                    [st : i64
                      (call-words-from
                        bases
                        tp.abi
                        (Platform)
                        true
                        pi
                        (& empty-pt)
                        (& p.args)
                        (& tys)
                        (ir.compiler-ir-call-args-count (& p.args))
                        0
                        (&mut none))]
                    [ob : i64 (call-out-bytes-from tp.abi (Platform) st)]
                    (when (> ob max-out) (set! max-out ob))
                    (unless
                      (note-call-dst!
                        (&mut refs)
                        (&mut written)
                        (&mut tys)
                        p.dst
                        (ty-of bases pi (& p.ty) true))
                      (set! ok false)))]
                [(CallCAbiStoreResult p)
                  (set! has-calls true)
                  (set! has-real-calls true)
                  (mark-val! (&mut refs) (&mut uses) (& p.base))
                  (mark-args! (&mut refs) (&mut uses) (& p.args))
                  (let
                    [st : i64
                      (call-words
                        bases
                        tp.abi
                        pi
                        p.name
                        (& p.args)
                        (& tys)
                        (ir.compiler-ir-call-args-count (& p.args))
                        (&mut none))]
                    ;; The result address waits above the arguments.
                    [ob : i64 (+ (call-out-bytes-from tp.abi (Platform) st) 16)]
                    (when (> ob max-out) (set! max-out ob)))]
                [(CallIndirectCAbiStoreResult p)
                  (set! has-calls true)
                  (set! has-real-calls true)
                  (mark-val! (&mut refs) (&mut uses) (& p.base))
                  (mark-val! (&mut refs) (&mut uses) (& p.callee))
                  (mark-args! (&mut refs) (&mut uses) (& p.args))
                  (let
                    [empty-pt : ast.AstTypeList (ast.ast-type-list-new)]
                    [st : i64
                      (call-words-from
                        bases
                        tp.abi
                        (Platform)
                        true
                        pi
                        (& empty-pt)
                        (& p.args)
                        (& tys)
                        (ir.compiler-ir-call-args-count (& p.args))
                        0
                        (&mut none))]
                    [ob : i64 (+ (call-out-bytes-from tp.abi (Platform) st) 16)]
                    (when (> ob max-out) (set! max-out ob)))]
                [(Syscall d args)
                  (set! has-sys true)
                  (mark-args! (&mut refs) (&mut uses) args)
                  (unless
                    (note-def! (&mut refs) (&mut written) (&mut tys) d 24)
                    (set! ok false))]
                [(or (EntryArgc d) (EntryArgv d) (EntryEnvp d))
                  (let
                    [t : i64
                      (match (& (array-ref instrs.slots ii))
                        [(EntryArgc _) 24]
                        [_ 8])]
                    (unless
                      (note-def! (&mut refs) (&mut written) (&mut tys) d t)
                      (set! ok false)))]
                [(CpuId d l s _)
                  (set! has-sys true)
                  (mark-val! (&mut refs) (&mut uses) l)
                  (mark-val! (&mut refs) (&mut uses) s)
                  (unless
                    (note-def! (&mut refs) (&mut written) (&mut tys) d 24)
                    (set! ok false))]
                [(Xgetbv d idx)
                  (set! has-sys true)
                  (mark-val! (&mut refs) (&mut uses) idx)
                  (unless
                    (note-def! (&mut refs) (&mut written) (&mut tys) d 24)
                    (set! ok false))]
                [(Store _ v _) (mark-val! (&mut refs) (&mut uses) v)]
                [(or (BoundsCheck i l _) (CopyBytes i l _))
                  (mark-val! (&mut refs) (&mut uses) i)
                  (mark-val! (&mut refs) (&mut uses) l)]
                [(Pack d ws ty)
                  (mark-val! (&mut refs) (&mut uses) (& (array-ref ws.slots 0)))
                  (mark-val! (&mut refs) (&mut uses) (& (array-ref ws.slots 1)))
                  (unless
                    (note-def!
                      (&mut refs)
                      (&mut written)
                      (&mut tys)
                      d
                      (ty-of bases pi ty false))
                    (set! ok false))]
                [(Word d src _ ty)
                  (mark-val! (&mut refs) (&mut uses) src)
                  (unless
                    (note-def!
                      (&mut refs)
                      (&mut written)
                      (&mut tys)
                      d
                      (ty-of bases pi ty false))
                    (set! ok false))]
                [(Mov d s ty)
                  (mark-val! (&mut refs) (&mut uses) s)
                  (unless
                    (match ty
                      [(Unit) true]
                      [_ false])
                    (unless
                      (note-def!
                        (&mut refs)
                        (&mut written)
                        (&mut tys)
                        d
                        (if (and
                          (var-ok? d (array-length vt))
                          (!= (array-ref vt d) 0))
                          (array-ref vt d)
                          (ty-of bases pi ty false)))
                      (set! ok false)))]
                [(or (UnOp d _ s ty) (Load d s ty))
                  (mark-val! (&mut refs) (&mut uses) s)
                  (unless
                    (or
                      (unit-ty? bases ty)
                      (note-def!
                        (&mut refs)
                        (&mut written)
                        (&mut tys)
                        d
                        (ty-of bases pi ty false)))
                    (set! ok false))]
                [(or (Cast d s _ ty) (Bitcast d s _ ty))
                  (mark-val! (&mut refs) (&mut uses) s)
                  (unless
                    (note-def!
                      (&mut refs)
                      (&mut written)
                      (&mut tys)
                      d
                      (ty-of bases pi (& (ir-ty ty)) false))
                    (set! ok false))]
                [(BinOp d op l r ty)
                  (mark-val! (&mut refs) (&mut uses) l)
                  (mark-val! (&mut refs) (&mut uses) r)
                  (let
                    [bt : i64 (ty-of bases pi (& (ir-ty ty)) false)]
                    (when
                      (and (> (divmod-kind op) 0) (not (ty-f? bt)))
                      (set! var-div true))
                    (when
                      (and
                        (ir.compiler-ir-binop-shift? op)
                        (match r
                          [(Var _) true]
                          [_
                            (const-shift-traps?
                              bases
                              (& (array-ref instrs.slots ii)))]))
                      (set! var-sh true))
                    (unless
                      (note-def!
                        (&mut refs)
                        (&mut written)
                        (&mut tys)
                        d
                        (if (ir.compiler-ir-binop-compare? op)
                          65
                          bt))
                      (set! ok false)))]
                [(Select sp)
                  (mark-val! (&mut refs) (&mut uses) (& sp.mask))
                  (mark-val! (&mut refs) (&mut uses) (& sp.on-true))
                  (mark-val! (&mut refs) (&mut uses) (& sp.on-false))
                  (unless
                    (note-def!
                      (&mut refs)
                      (&mut written)
                      (&mut tys)
                      sp.dst
                      (if (> sp.lanes 0)
                        (array-ref vt sp.dst)
                        (ty-of bases pi (& sp.ty) false)))
                    (set! ok false))]
                [(FloatMulAdd p)
                  (mark-val! (&mut refs) (&mut uses) (& p.a))
                  (mark-val! (&mut refs) (&mut uses) (& p.b))
                  (mark-val! (&mut refs) (&mut uses) (& p.c))
                  (unless
                    (note-def!
                      (&mut refs)
                      (&mut written)
                      (&mut tys)
                      p.dst
                      (ty-of bases pi (& p.ty) false))
                    (set! ok false))]
                [(or (StorePtr p v _) (StoreOwned p v _))
                  (mark-val! (&mut refs) (&mut uses) p)
                  (mark-val! (&mut refs) (&mut uses) v)]
                [(Gep d base off _)
                  (mark-val! (&mut refs) (&mut uses) base)
                  (mark-val! (&mut refs) (&mut uses) off)
                  (unless
                    (note-def! (&mut refs) (&mut written) (&mut tys) d 8)
                    (set! ok false))]
                [(Jump tl)
                  (when (= tl b0-lbl) (set! b0-hit true))
                  (when (>= (lbl-of (& lbls) tl) 0) (set! loop true))]
                [(or (Switch i _ cases dl _) (TotalEnumSwitch i _ cases dl _))
                  (mark-val! (&mut refs) (&mut uses) i)
                  (when (= dl b0-lbl) (set! b0-hit true))
                  (when (>= (lbl-of (& lbls) dl) 0) (set! loop true))
                  (for [k (it.range 0 cases.len)]
                    (match (ir.compiler-ir-switch-case-seq-borrow cases k)
                      [(Case _ cl)
                        (when (= cl b0-lbl) (set! b0-hit true))
                        (when (>= (lbl-of (& lbls) cl) 0) (set! loop true))]))]
                [(or (Branch c tl fl) (TotalEnumBranch c tl fl))
                  (mark-val! (&mut refs) (&mut uses) c)
                  (when (or (= tl b0-lbl) (= fl b0-lbl)) (set! b0-hit true))
                  (when
                    (or (>= (lbl-of (& lbls) tl) 0) (>= (lbl-of (& lbls) fl) 0))
                    (set! loop true))]
                [(Return (Some v)) (mark-val! (&mut refs) (&mut uses) v)]
                [(or (Splat d _ _ _) (VectorLoad d _ _ _ _) (LaneId d _ _)
                     (VectorReduce d _ _ _ _) (MaskReduce d _ _ _))
                  (let
                    [ins : (& fn ir.CompilerIrInstr)
                      (& (array-ref instrs.slots ii))]
                    (mark-uses! (&mut refs) (&mut uses) ins (&mut vids))
                    (unless
                      (note-def!
                        (&mut refs)
                        (&mut written)
                        (&mut tys)
                        d
                        (match ins
                          [(VectorReduce _ _ _ _ ty)
                            (ty-of bases pi (& (ir-ty ty)) false)]
                          [(MaskReduce _ _ _ _)
                            (ty-of bases pi (& (ast.AstType.Bool)) false)]
                          [_ (array-ref vt d)]))
                      (set! ok false)))]
                [(or (VectorBinOp _) (VectorUnOp _) (VectorCompare _)
                     (MaskBinOp _ _ _ _ _) (MaskNot _ _ _) (TailMask _ _ _ _)
                     (PredicatedLoad _) (VectorPrefix _) (GatherLoad _)
                     (VectorShuffle _))
                  (let
                    [ins : (& fn ir.CompilerIrInstr)
                      (& (array-ref instrs.slots ii))]
                    [d : i64 (ir.compiler-ir-instr-dst ins)]
                    (mark-uses! (&mut refs) (&mut uses) ins (&mut vids))
                    (unless
                      (note-def!
                        (&mut refs)
                        (&mut written)
                        (&mut tys)
                        d
                        (array-ref vt d))
                      (set! ok false)))]
                [(or (VectorStore _) (PredicatedStore _))
                  (mark-uses!
                    (&mut refs)
                    (&mut uses)
                    (& (array-ref instrs.slots ii))
                    (&mut vids))]
                [_ unit])
              (when (and (not ok) (= bad 0)) (set! bad (at-instr 0 bi ii))))
            (set! (array-ref phi-end bi) pe))]))
    ;; A `unit` parameter needs no home: what reads it passes 0.
    (for [p (it.range 0 params.len)]
      (match (& (array-ref params.slots p))
        [(Param _ _ pid)
          (when
            (and (var-ok? pid vars) (= (array-ref tys pid) 0))
            (set! (array-ref refs pid) false))]))
    (when
      (and
        ok
        (not
          (groups-ok? bases pi (& tys) (& fstack) (& awords) (grp? ret-t) seq)))
      (set! ok false))
    (ScanInfo
      ok
      bad
      refs
      written
      uses
      tys
      fstack
      awords
      phi-end
      lbls
      b0-hit
      loop
      var-sh
      has-calls
      has-real-calls
      has-atomic
      has-sys
      has-alloc
      has-addrof
      tframe
      has-phis
      max-out
      var-div
      ppos
      in-stack
      has-mem-param?)))

;; Deferred address values: a Gep, or an `add x, c`, whose every use is an
;; address use (Gep base/offset, Load/Store pointer) later in its own block is
;; not materialized; its consumers address `base + idx<<scale + disp` through
;; the registers it was formed from. The scan
;; proves those registers are not written before the last use.
(define (no-addr) : MirAddr
  (MirAddr false false -1 mo.mir-no-reg 0 0))

(define (scan-addr
  [regs : (& (__tl_dyn-array i64))]
  [da : (& (__tl_dyn-array MirAddr))]
  [v : (& ir.CompilerIrValue)]) : MirAddr
  (match v
    [(Var id)
      (cond
        [(array-ref da id).ok (array-ref da id)]
        [(>= (array-ref regs id) 0)
          (MirAddr true false (array-ref regs id) mo.mir-no-reg 0 0)]
        [else (no-addr)])]
    [_ (no-addr)]))

(define (compose-gep
  [ba : MirAddr]
  [off : (& ir.CompilerIrValue)]
  [oa : MirAddr]
  [esz : i64]) : MirAddr
  (when (or (not ba.ok) (<= esz 0)) (return (no-addr)))
  (match off
    [(I64 n)
      (let
        [disp : i64 (+ ba.disp (* n esz))]
        (if (and (imm32? (* n esz)) (disp-ok? ba.base ba.extern? disp))
          (MirAddr true ba.extern? ba.base ba.idx ba.scale disp)
          (no-addr)))]
    [(Var _)
      (let
        [sh : i64 (scale-shift esz)]
        [disp : i64 (+ ba.disp (* oa.disp esz))]
        (if (and
          oa.ok
          (!= ba.base mo.mir-rip-reg)
          (>= sh 0)
          (= ba.idx mo.mir-no-reg)
          (= oa.idx mo.mir-no-reg)
          ;; %rsp is no index register.
          (!= oa.base r-rsp)
          (imm32? disp))
          (MirAddr true false ba.base oa.base sh disp)
          (no-addr)))]
    [_ (no-addr)]))

;; An `i64`/`u64` type: integer arithmetic that address math may absorb.
(define (wide-int-ty? [ty : (& ast.AstType)]) : bool
  (match ty
    [(or (I64) (U64)) true]
    [_ false]))

(define (gep-disp-of [gd : (& (__tl_dyn-array i64))] [g : i64]) : i64
  (if (and (>= g 0) (< g (array-length gd)))
    (array-ref gd g)
    0))

(define (addr-add-disp [a : MirAddr] [extra : i64]) : MirAddr
  (cond
    [(or (not a.ok) (= extra 0)) a]
    [else
      (let
        [disp : i64 (+ a.disp extra)]
        (if (and
          (disp-ok? a.base a.extern? disp)
          (or (!= a.base mo.mir-rip-reg) (= (shr disp 32) (shr a.disp 32))))
          (MirAddr true a.extern? a.base a.idx a.scale disp)
          (no-addr)))]))

(define (defer-cand
  [b : (&mut mo.MirFnBuilder)]
  [pi : bs.CompilerBackendProgramIndex]
  [bases : i64]
  [regs : (& (__tl_dyn-array i64))]
  [da : (& (__tl_dyn-array MirAddr))]
  [gdisp : (& (__tl_dyn-array i64))]
  [ins : (& ir.CompilerIrInstr)]) : MirAddr
  (match ins
    [(Gep g base off ety)
      (addr-add-disp
        (compose-gep
          (match base
            [(Var _) (scan-addr regs da base)]
            [_ (rip-addr! b pi base)])
          off
          (scan-addr regs da off)
          (bo.compiler-backend-type-size bases (& (ir-ty ety))))
        (gep-disp-of gdisp g))]
    [(BinOp _ op (Var x) (I64 c) aty)
      (let
        [k : i64 (offset-of op c)]
        ;; A 64-bit sum only: a narrower one wraps, which an address does not.
        (if (and
          (wide-int-ty? (& (ir-ty aty)))
          (>= (array-ref regs x) 0)
          (not (array-ref da x).ok)
          (imm32? k))
          (MirAddr true false (array-ref regs x) mo.mir-no-reg 0 k)
          (no-addr)))]
    [_ (no-addr)]))

;; The displacement `x op c` adds to `x`: `c` for an add, `-c` for a sub, else
;; one no imm32 holds.
(define (offset-of [op : (& ir.CompilerIrBinOp)] [c : i64]) : i64
  (match op
    [(Add) c]
    [(Sub) (pick (= c -9223372036854775808) c (- 0 c))]
    [_ -9223372036854775808]))

;; Where `t = x +/- c` at `j` sinks, or -1: just before its first use, when
;; that is a Gep offset and nothing in between sets `x` or may write memory.
;; `x` then stays live into the
;; access and `t` defers into its displacement instead of taking a register.
(define (sink-at
  [instrs : (& ir.CompilerIrInstrSeq)]
  [j : i64]
  [ids : (&mut ir.CompilerIrIdList)]) : i64
  (match (& (array-ref instrs.slots j))
    [(BinOp t op (Var x) (I64 c) aty)
      (unless
        (and (!= t x) (imm32? (offset-of op c)) (wide-int-ty? (& (ir-ty aty))))
        (return -1))
      (for [k
        (it.range (+ j 1) (pick (< instrs.len (+ j 48)) instrs.len (+ j 48)))]
        (let
          [ins (& (array-ref instrs.slots k))]
          [d : i64 (ir.compiler-ir-instr-dst ins)]
          (set! ids.len 0)
          (ir.compiler-ir-instr-use-var-ids-into! ins ids)
          (when
            (any? [u (it.range 0 ids.len)]
              (= (array-ref ids.slots u) t))
            (return
              (match ins
                [(Gep _ base (Var o) _)
                  (pick (and (= o t) (> k (+ j 1)) (not (var-is? base t))) k -1)]
                [_ -1])))
          (unless
            (and
              (!= d x)
              (!= d t)
              (match ins
                [(or (Gep _ _ _ _) (Load _ _ _) (BinOp _ _ _ _ _) (Cast _ _ _ _)
                     (Bitcast _ _ _ _) (UnOp _ _ _ _) (Mov _ _ _)
                     (BoundsCheck _ _ _))
                  true]
                [_ false]))
            (return -1))))
      -1]
    [_ -1]))

(defstruct FoldedGepBlocks
  (any bool)
  (blocks ir.CompilerIrBlockList)
  (disp (__tl_dyn-array i64))
  (dropped (__tl_dyn-array bool)))

(define (gep-fold-scan-binop!
  [bases : i64]
  [vars : i64]
  [ins : (& ir.CompilerIrInstrSeq)]
  [j : i64]
  [defs : (& (__tl_dyn-array i64))]
  [uses : (& (__tl_dyn-array i64))]
  [addr-taken : (& (__tl_dyn-array bool))]
  [ids : (&mut ir.CompilerIrIdList)]
  [drop-var : (&mut (__tl_dyn-array bool))]
  [gep-idx : (&mut (__tl_dyn-array i64))]
  [gep-disp : (&mut (__tl_dyn-array i64))]) : bool
  (match (& (array-ref ins.slots j))
    [(BinOp t op (Var x) (I64 c) aty)
      (let
        [k : i64 (offset-of op c)]
        (unless
          (and
            (var-ok? t vars)
            (var-ok? x vars)
            (!= t x)
            (= (array-ref defs t) 1)
            (> (array-ref uses t) 0)
            (not (array-ref addr-taken t))
            (not (array-ref addr-taken x))
            (not (array-ref drop-var x))
            (imm32? k)
            (wide-int-ty? (& (ir-ty aty))))
          (return false))
        (let
          [need : i64 (array-ref uses t)]
          [seen : i64 0]
          [last-k : i64 j]
          (for [m (it.range (+ j 1) ins.len)]
            (let
              [md : i64 (ir.compiler-ir-instr-dst (& (array-ref ins.slots m)))]
              [t-uses : i64 0]
              (set! ids.len 0)
              (ir.compiler-ir-instr-use-var-ids-into!
                (& (array-ref ins.slots m))
                ids)
              (for [u (it.range 0 ids.len)]
                (when (= (array-ref ids.slots u) t) (+= t-uses 1)))
              (when
                (> t-uses 0)
                (match (& (array-ref ins.slots m))
                  [(Gep g base (Var o) ety)
                    (let
                      [esz : i64
                        (bo.compiler-backend-type-size bases (& (ir-ty ety)))]
                      (if (and
                        (= t-uses 1)
                        (= o t)
                        (not (var-is? base t))
                        (var-ok? g vars)
                        (= (array-ref defs g) 1)
                        (< (array-ref gep-idx g) 0)
                        (>= (scale-shift esz) 0)
                        (imm32? (* k esz)))
                        (begin
                          (+= seen 1)
                          (set! last-k m))
                        (return false)))]
                  [_ (return false)]))
              (when (>= seen need) (break))
              (when (or (= md x) (= md t)) (return false))))
          (unless (= seen need) (return false))
          (set! (array-ref drop-var t) true)
          (for [m (it.range (+ j 1) (+ last-k 1))]
            (match (& (array-ref ins.slots m))
              [(Gep g _ (Var o) ety)
                (when
                  (= o t)
                  (let
                    [esz : i64
                      (bo.compiler-backend-type-size bases (& (ir-ty ety)))]
                    (set! (array-ref gep-idx g) x)
                    (set! (array-ref gep-disp g) (* k esz))))]
              [_ unit]))
          true))]
    [_ false]))

;; Fold `t = x +/- c` whose only uses across the function are as `Gep` index
;; operands in the same block (with `x` unmodified in between, neither `t` nor
;; `x` address-taken, power-of-two element size, and imm32 byte displacement)
;; BEFORE regalloc, deleting `t` and recording `c * sizeof(elem)` in `disp[g]`.
;; Matches GAP9 so unrolled loop offsets never steal registers from outer-loop
;; pointers. `any` needs a fold at loop depth 2 or more, as the caller plans a
;; second time for it, which only a nested loop's spills repay. Without
;; `depths` (empty: unknown, never depth 0) a fold in any block counts.
(define (fold-gep-offsets
  [bases : i64]
  [vars : i64]
  [params : (& ir.CompilerIrParamSeq)]
  [blocks : (& ir.CompilerIrBlockList)]
  [depths : (& (__tl_dyn-array i64))]) : FoldedGepBlocks
  (match blocks
    [(Array seq)
      (when
        (<= vars 0)
        (return
          (FoldedGepBlocks
            false
            (empty-blocks)
            (__tl_make-array i64 0)
            (__tl_make-array bool 0))))
      (let
        [known? : bool (= (array-length depths) seq.len)]
        [has-gep? : bool false]
        (for [bi (it.range 0 seq.len)]
          (when (and known? (< (array-ref depths bi) 2)) (continue))
          (let
            [ins (blk-instrs seq bi)]
            (for [i (it.range 0 ins.len)]
              (match (& (array-ref ins.slots i))
                [(Gep _ _ (Var _) _)
                  (set! has-gep? true)
                  (break)]
                [_ unit])))
          (when has-gep? (break)))
        (unless
          has-gep?
          (return
            (FoldedGepBlocks
              false
              (empty-blocks)
              (__tl_make-array i64 0)
              (__tl_make-array bool 0))))
        (let
          [defs : (__tl_dyn-array i64) (__tl_make-array i64 vars)]
          [uses : (__tl_dyn-array i64) (__tl_make-array i64 vars)]
          [addr-taken : (__tl_dyn-array bool) (__tl_make-array bool vars)]
          [ids : ir.CompilerIrIdList (ir.compiler-ir-id-list-new)]
          (for [p (it.range 0 params.len)]
            (match (& (array-ref params.slots p))
              [(Param _ _ pid)
                (when (var-ok? pid vars) (+= (array-ref defs pid) 1))]))
          (for [bi (it.range 0 seq.len)]
            (let
              [ins (blk-instrs seq bi)]
              (for [i (it.range 0 ins.len)]
                (let
                  [in (& (array-ref ins.slots i))]
                  [d : i64 (ir.compiler-ir-instr-dst in)]
                  (when (var-ok? d vars) (+= (array-ref defs d) 1))
                  (match in
                    [(AddrOf _ src w)
                      (let
                        [lo : i64
                          (pick (< (+ (- src w) 1) 0) 0 (+ (- src w) 1))]
                        [hi : i64 (pick (< (+ src 1) vars) (+ src 1) vars)]
                        (for [k (it.range lo hi)]
                          (set! (array-ref addr-taken k) true)))]
                    [(Lend _ (Var src) _)
                      (when
                        (var-ok? src vars)
                        (set! (array-ref addr-taken src) true))]
                    [_ unit])
                  (set! ids.len 0)
                  (ir.compiler-ir-instr-use-var-ids-into! in (&mut ids))
                  (for [u (it.range 0 ids.len)]
                    (let
                      [uid : i64 (array-ref ids.slots u)]
                      (when (var-ok? uid vars) (+= (array-ref uses uid) 1))))))))
          (let
            [drop-var : (__tl_dyn-array bool) (__tl_make-array bool vars)]
            [gep-disp : (__tl_dyn-array i64) (__tl_make-array i64 vars)]
            [gep-idx : (__tl_dyn-array i64) (__tl_make-array i64 vars)]
            [any : bool false]
            (for [v (it.range 0 vars)]
              (set! (array-ref gep-idx v) -1))
            (for [bi (it.range 0 seq.len)]
              (let
                [ins (blk-instrs seq bi)]
                (for [j (it.range 0 ins.len)]
                  (when
                    (gep-fold-scan-binop!
                      bases
                      vars
                      ins
                      j
                      (& defs)
                      (& uses)
                      (& addr-taken)
                      (&mut ids)
                      (&mut drop-var)
                      (&mut gep-idx)
                      (&mut gep-disp))
                    (when
                      (or (not known?) (>= (array-ref depths bi) 2))
                      (set! any true))))))
            (unless
              any
              (return
                (FoldedGepBlocks
                  false
                  (empty-blocks)
                  (__tl_make-array i64 0)
                  (__tl_make-array bool 0))))
            (let
              [out : (__tl_dyn-array ir.CompilerIrBlock)
                (__tl_make-array ir.CompilerIrBlock seq.len)]
              (for [bi (it.range 0 seq.len)]
                (match (& (array-ref seq.slots bi))
                  [(Block lbl ins)
                    (let
                      [slots : (__tl_dyn-array ir.CompilerIrInstr)
                        (__tl_make-array ir.CompilerIrInstr ins.len)]
                      [w : i64 0]
                      (for [i (it.range 0 ins.len)]
                        (let
                          [in (& (array-ref ins.slots i))]
                          (match in
                            [(BinOp t _ _ _ _)
                              (when
                                (and (var-ok? t vars) (array-ref drop-var t))
                                (continue))]
                            [(Gep g base _ ety)
                              (when
                                (and
                                  (var-ok? g vars)
                                  (>= (array-ref gep-idx g) 0))
                                (set!
                                  (array-ref slots w)
                                  (ir.CompilerIrInstr.Gep
                                    g
                                    (copy-val base)
                                    (ir.CompilerIrValue.Var
                                      (array-ref gep-idx g))
                                    (ir.clone-compiler-ir-type ety)))
                                (+= w 1)
                                (continue))]
                            [_ unit])
                          (set!
                            (array-ref slots w)
                            (ir.clone-compiler-ir-instr in))
                          (+= w 1)))
                      (set!
                        (array-ref out bi)
                        (ir.CompilerIrBlock.Block
                          lbl
                          (ir.CompilerIrInstrSeq slots w))))]))
              (FoldedGepBlocks
                true
                (ir.CompilerIrBlockList.Array
                  (ir.CompilerIrBlockSeq out seq.len))
                gep-disp
                drop-var)))))]))

;; `blocks` with each offset add moved to its `sink-at`; empty when none moves.
;; `m[j]` of a moved add is `-1 - at`, `m[at]` of its Gep `j + 1`, else 0.
(define (sink-offset-adds [blocks : (& ir.CompilerIrBlockList)]) : ir.CompilerIrBlockList
  (match blocks
    [(Array seq)
      (let
        [ids : ir.CompilerIrIdList (ir.compiler-ir-id-list-new)]
        [ms : (__tl_dyn-array (__tl_dyn-array i64))
          (__tl_make-array (__tl_dyn-array i64) seq.len)]
        [out : (__tl_dyn-array ir.CompilerIrBlock)
          (__tl_make-array ir.CompilerIrBlock seq.len)]
        [any : bool false]
        (for [bi (it.range 0 seq.len)]
          (let
            [ins (blk-instrs seq bi)]
            [m : (__tl_dyn-array i64) (__tl_make-array i64 ins.len)]
            (for [j (it.range 0 ins.len)]
              (let
                [at : i64 (sink-at ins j (&mut ids))]
                (when
                  (>= at 0)
                  (set! (array-ref m j) (- -1 at))
                  (set! (array-ref m at) (+ j 1))
                  (set! any true))))
            (set! (array-ref ms bi) m)))
        (unless
          any
          (return (ir.CompilerIrBlockList.Array (ir.CompilerIrBlockSeq out 0))))
        (for [bi (it.range 0 seq.len)]
          (match (& (array-ref seq.slots bi))
            [(Block lbl ins)
              (let
                [m (& (array-ref ms bi))]
                [slots : (__tl_dyn-array ir.CompilerIrInstr)
                  (__tl_make-array ir.CompilerIrInstr ins.len)]
                [w : i64 0]
                (for [i (it.range 0 ins.len)]
                  (for [s
                    (array
                      (- (array-ref m i) 1)
                      (pick (>= (array-ref m i) 0) i -1))]
                    (when
                      (>= s 0)
                      (set!
                        (array-ref slots w)
                        (ir.clone-compiler-ir-instr (& (array-ref ins.slots s))))
                      (+= w 1))))
                (set!
                  (array-ref out bi)
                  (ir.CompilerIrBlock.Block
                    lbl
                    (ir.CompilerIrInstrSeq slots ins.len))))]))
        (ir.CompilerIrBlockList.Array (ir.CompilerIrBlockSeq out seq.len)))]))

;; Address uses of `d` in `ins`; -1 when `ins` may write a register in `r`
;; or is not a plain instruction. An address off no register (`r` 0) is off a
;; symbol: an indexed `Gep` or a copy would have to form it.
(define (defer-uses
  [pi : bs.CompilerBackendProgramIndex]
  [regs : (& (__tl_dyn-array i64))]
  [g1 : (& (__tl_dyn-array i64))]
  [da : (& (__tl_dyn-array MirAddr))]
  [ins : (& ir.CompilerIrInstr)]
  [d : i64]
  [r : i64]) : i64
  (let
    [is-d : i64 0]
    [dst : i64 -1]
    (match ins
      [(Gep g base off _)
        (set! dst g)
        (match base
          [(Var id)
            (when
              (= id d)
              (match off
                [(I64 _) unit]
                [_ (when (= r 0) (return -1))])
              (+= is-d 1))]
          [_ unit])
        (match off
          [(Var id) (when (= id d) (+= is-d 1))]
          [_ unit])]
      [(Load g p _)
        (set! dst g)
        (match p
          [(Var id) (when (= id d) (+= is-d 1))]
          [_ unit])]
      [(or (StorePtr p _ _) (StoreOwned p _ _))
        (match p
          [(Var id) (when (= id d) (+= is-d 1))]
          [_ unit])]
      [(or (Mov g _ _) (Cast g _ _ _) (Bitcast g _ _ _) (UnOp g _ _ _)
           (AddrOf g _ _) (Lend g _ _))
        (set! dst g)]
      [(BinOp g op _ r2 _)
        (when
          (or
            (> (divmod-kind op) 0)
            (and
              (ir.compiler-ir-binop-shift? op)
              (match r2
                [(I64 _) false]
                [_ true])))
          (return -1))
        (set! dst g)]
      [(Select sp) (set! dst sp.dst)]
      [(CopyBytes cd cs _)
        (match cd
          [(Var id) (when (= id d) (+= is-d 1))]
          [_ unit])
        (match cs
          [(Var id) (when (= id d) (+= is-d 1))]
          [_ unit])
        (when (and (= r 0) (> is-d 0)) (return -1))]
      [(BoundsCheck _ _ _) unit]
      ;; A vector access addresses `base[idx]`; vector defs write no GP.
      [(VectorLoad _ p idx _ _)
        (when (var-is? idx d) (return -1))
        (when (var-is? p d) (+= is-d 1))]
      [(VectorStore vp)
        (when (var-is? (& vp.index) d) (return -1))
        (when (var-is? (& vp.base) d) (+= is-d 1))]
      [(PredicatedLoad pp)
        (when (var-is? (& pp.index) d) (return -1))
        (when (var-is? (& pp.base) d) (+= is-d 1))]
      [(PredicatedStore pp)
        (when (var-is? (& pp.index) d) (return -1))
        (when (var-is? (& pp.base) d) (+= is-d 1))]
      [(GatherLoad gp)
        (when
          (or
            (var-is? (& gp.base) d)
            (var-is? (& gp.index-base) d)
            (var-is? (& gp.index) d))
          (return -1))]
      [(VectorShuffle sp) (when (var-is? (& sp.active-lanes) d) (return -1))]
      [(Splat _ v _ _) (when (var-is? v d) (return -1))]
      [(or (VectorBinOp _) (VectorUnOp _) (VectorCompare _)
           (MaskBinOp _ _ _ _ _) (MaskNot _ _ _) (VectorPrefix _)
           (LaneId _ _ _))
        unit]
      [(or (VectorReduce g _ _ _ _) (MaskReduce g _ _ _)) (set! dst g)]
      [(Call _ cname args _)
        (let
          [imem : String (bf.compiler-backend-inline-memory-helper pi cname)]
          (if (and
            (not (str.eq (& imem) ""))
            (not (bf.compiler-backend-atomic-call-name? (& imem)))
            (not (bc.compiler-backend-volatile-op-load? (str.copy (& imem))))
            (= (ir.compiler-ir-call-args-count args) 2))
            (let
              [hits : i64
                (match (call-arg-at args 0)
                  [(Var id) (pick (= id d) 1 0)]
                  [_ 0])]
              [used-as-val? : bool
                (match (call-arg-at args 1)
                  [(Var id) (= id d)]
                  [_ false])]
              (if (and (> hits 0) (not used-as-val?))
                (return (- 0 (+ hits 2)))
                (return -1)))
            (return -1)))]
      [_ (return -1)])
    (when
      (and
        (>= dst 0)
        (>= (array-ref regs dst) 0)
        (not (array-ref da dst).ok)
        (or
          (!= (bit-and r (shl 1 (array-ref regs dst))) 0)
          ;; A two-word def also writes its word-1 register.
          (and
            (>= (array-ref g1 dst) 0)
            (!= (bit-and r (shl 1 (array-ref g1 dst))) 0))))
      (return (- 0 (+ is-d 2))))
    is-d))

;; Defer the Gep/Add at `ii` of `instrs` when its address stays valid through
;; its last use; a deferred value's register operands are pinned (never
;; deferred later), since its address reads them.
(define (defer-try!
  [b : (&mut mo.MirFnBuilder)]
  [pi : bs.CompilerBackendProgramIndex]
  [bases : i64]
  [instrs : (& ir.CompilerIrInstrSeq)]
  [ii : i64]
  [regs : (& (__tl_dyn-array i64))]
  [g1 : (& (__tl_dyn-array i64))]
  [uses : (& (__tl_dyn-array i64))]
  [gdisp : (& (__tl_dyn-array i64))]
  [da : (&mut (__tl_dyn-array MirAddr))]
  [pin : (&mut (__tl_dyn-array bool))]
  [adds-only? : bool]) : unit
  (let
    [d : i64
      (match (& (array-ref instrs.slots ii))
        [(Gep g _ _ _) (pick adds-only? -1 g)]
        [(BinOp g _ _ _ _) g]
        [_ -1])]
    (when
      (or
        (< d 0)
        (>= d (array-length regs))
        (array-ref da d).ok
        (array-ref pin d)
        (<= (array-ref uses d) 0)
        (not (or (>= (array-ref regs d) 0) (= (array-ref regs d) reg-spill))))
      (return unit))
    (let
      [cand : MirAddr
        (defer-cand b pi bases regs da gdisp (& (array-ref instrs.slots ii)))]
      [r : i64
        (bit-or
          (if (and (>= cand.base 0) (< cand.base 16))
            (shl 1 cand.base)
            0)
          (if (< cand.idx 16)
            (shl 1 cand.idx)
            0))]
      [need : i64 (array-ref uses d)]
      [seen : i64 0]
      [k : i64 (+ ii 1)]
      (when
        (or
          (not cand.ok)
          (= cand.base r-rsp)
          (and (= cand.base mo.mir-rip-reg) (> need 2)))
        (return unit))
      (while (< k instrs.len)
        (let
          [u : i64
            (defer-uses pi regs g1 da (& (array-ref instrs.slots k)) d r)]
          (+=
            seen
            (if (>= u 0)
              u
              (if (< u -1)
                (- (- 0 u) 2)
                0)))
          (when
            (>= seen need)
            (set! (array-ref da d) cand)
            (match (& (array-ref instrs.slots ii))
              [(Gep _ base off _)
                (defer-pin! da pin base)
                (defer-pin! da pin off)]
              [(BinOp _ _ x _ _) (defer-pin! da pin x)]
              [_ unit])
            (return unit))
          (when (< u 0) (return unit))
          (+= k 1))))))

(define (defer-pin!
  [da : (& (__tl_dyn-array MirAddr))]
  [pin : (&mut (__tl_dyn-array bool))]
  [v : (& ir.CompilerIrValue)]) : unit
  (match v
    [(Var id) (unless (array-ref da id).ok (set! (array-ref pin id) true))]
    [_ unit]))

;; Forward passes, `add x, c` forms first: a later pass may defer more now
;; that earlier deferred defs are known not to write their registers; no pass
;; revisits a decision, so every earlier proof still holds.
;; Word-1 register of each register-pair group var, else -1.
(define (word1-regs
  [tys : (& (__tl_dyn-array i64))]
  [regs : (& (__tl_dyn-array i64))]
  [regs1 : (& (__tl_dyn-array i64))]) : (__tl_dyn-array i64)
  (let
    [n : i64 (array-length regs)]
    [out : (__tl_dyn-array i64) (__tl_make-array i64 n)]
    (for [v (it.range 0 n)]
      (set!
        (array-ref out v)
        (if (and (grp? (array-ref tys v)) (>= (array-ref regs v) 0))
          (array-ref regs1 v)
          -1)))
    out))

(define (defer-scan
  [b : (&mut mo.MirFnBuilder)]
  [pi : bs.CompilerBackendProgramIndex]
  [bases : i64]
  [seq : (& ir.CompilerIrBlockSeq)]
  [vars : i64]
  [on? : bool]
  [regs : (& (__tl_dyn-array i64))]
  [g1 : (& (__tl_dyn-array i64))]
  [uses : (& (__tl_dyn-array i64))]
  [frame : (& (__tl_dyn-array MirAddr))]
  [slots : (& (__tl_dyn-array i64))]
  [gdisp : (& (__tl_dyn-array i64))]) : (__tl_dyn-array MirAddr)
  (let
    [da : (__tl_dyn-array MirAddr) (__tl_make-array MirAddr vars)]
    (if (> (array-length (deref frame)) 0)
      (for [v (it.range 0 vars)]
        (let
          [a : MirAddr (array-ref frame v)]
          (set!
            (array-ref da v)
            (if a.ok
              (MirAddr
                true
                false
                r-rsp
                no-reg
                0
                (+ (array-ref slots a.idx) a.disp))
              a))))
      (for [v (it.range 0 vars)]
        (set! (array-ref da v) (no-addr))))
    (when
      on?
      (let
        [pin : (__tl_dyn-array bool) (__tl_make-array bool vars)]
        (for [pass (it.range 0 3)]
          (for [bi (it.range 0 seq.len)]
            (match (& (array-ref seq.slots bi))
              [(Block _ instrs)
                (for [ii (it.range 0 instrs.len)]
                  (defer-try!
                    b
                    pi
                    bases
                    instrs
                    ii
                    regs
                    g1
                    uses
                    gdisp
                    (&mut da)
                    (&mut pin)
                    (= pass 0)))])))))
    da))

(define (var-addr [ctx : (& LeafCtx)] [v : (& ir.CompilerIrValue)]) : MirAddr
  (scan-addr (& ctx.regs) (& ctx.daddr) v))

(define (deferred? [ctx : (& LeafCtx)] [id : i64]) : bool
  (array-ref ctx.daddr id).ok)

(define (lea-addr! [b : (&mut mo.MirFnBuilder)] [d : i64] [a : MirAddr]) : unit
  (mem! b mo.mir-op-lea-idx 8 d a.base a.idx a.scale 0 a.disp))

(define (resolve-val [ctx : (& c LeafCtx)] [v : (& c ir.CompilerIrValue)]) : (&
    c
    ir.CompilerIrValue)
  (match v
    [(Var id)
      (if (= (array-ref ctx.regs id) reg-remat)
        (& (array-ref ctx.remats id))
        v)]
    [_ v]))

;; Width of a symbol-address `lea-sym`: 4 is `movl $sym`, whose zero-extended
;; imm32 holds only an address below 4 GiB. A closed ELF link places each
;; symbol this object defines there; an import may name any address.
(define (literal-addr-w [pi : bs.CompilerBackendProgramIndex]) : i64
  (pick
    (and
      (bs.compiler-backend-state-closed-link? pi.backend-state)
      (bs.compiler-backend-state-absolute-switch-ok? pi.backend-state))
    4
    8))

;; Whether `g` names an import. A function this program defines wins over an
;; extern of the same name, for the address of `g` and for every read and write
;; through it, so all of them take their symbol from `global-sym!`.
(define (import-global? [pi : bs.CompilerBackendProgramIndex] [g : i64]) : bool
  (and
    (bo.compiler-backend-index-extern-references? pi g)
    (not (bo.compiler-backend-index-function-defines? pi g))))

(define (global-sym!
  [b : (&mut mo.MirFnBuilder)]
  [pi : bs.CompilerBackendProgramIndex]
  [g : i64]) : i64
  (mo.mir-fn-builder-intern-sym!
    b
    (& (bo.compiler-backend-function-or-global-addr-symbol pi g))))

(define (global-addr-w [pi : bs.CompilerBackendProgramIndex] [g : i64]) : i64
  (if (import-global? pi g)
    8
    (literal-addr-w pi)))

;; Symbol name of a literal or function-descriptor operand, or "" for an empty
;; string (null address 0) or non-literal.
(define (lit-sym
  [pi : bs.CompilerBackendProgramIndex]
  [v : (& ir.CompilerIrValue)]) : String
  (match v
    [(Function f)
      (bo.compiler-backend-closure-descriptor-label
        (bs.compiler-backend-symbol-text-index pi f))]
    [(StrDesc id)
      (bo.compiler-backend-string-desc-label
        (& (ir.compiler-ir-payload-text id)))]
    [(Bytes id)
      (bo.compiler-backend-bytes-fat-label (& (ir.compiler-ir-payload-text id)))]
    [(String id)
      (let
        [txt : String (ir.compiler-ir-payload-text id)]
        (if (= (str.string-length (& txt)) 0)
          ""
          (bo.compiler-backend-string-data-label (& txt))))]
    [_ ""]))

(define (extern-got-global? [pi : bs.CompilerBackendProgramIndex] [g : i64]) : bool
  (and
    (bs.compiler-backend-state-emission-target-policy pi.backend-state).shared-object
    (import-global? pi g)))

;; The global whose address `v` is, or -1.
(define (addr-global [v : (& ir.CompilerIrValue)]) : i64
  (match v
    [(GlobalAddr g) g]
    [_ -1]))

;; The storage `v` names, as a memory operand. An import may be an absolute
;; address as far as `lea` reaches, so it stays one outside shared-object.
(define (rip-addr!
  [b : (&mut mo.MirFnBuilder)]
  [pi : bs.CompilerBackendProgramIndex]
  [v : (& ir.CompilerIrValue)]) : MirAddr
  (match v
    [(or (StrDesc _) (String _) (Bytes _) (Function _))
      (let
        [lbl : String (lit-sym pi v)]
        (if (= (str.string-length (& lbl)) 0)
          (no-addr)
          (sym-addr! b (& lbl))))]
    [_
      (let
        [g : i64 (addr-global v)]
        (when (or (< g 0) (extern-got-global? pi g)) (return (no-addr)))
        (global-mem! b pi g))]))

(define (sym-id-addr [sid : i64] [extern? : bool]) : MirAddr
  (MirAddr true extern? mo.mir-rip-reg no-reg 0 (shl (+ sid 1) 32)))

(define (sym-addr! [b : (&mut mo.MirFnBuilder)] [sym : (& str)]) : MirAddr
  (sym-id-addr (mo.mir-fn-builder-intern-sym! b sym) false))

;; The word at global `g`, as a memory operand; not for one behind the GOT.
(define (global-mem!
  [b : (&mut mo.MirFnBuilder)]
  [pi : bs.CompilerBackendProgramIndex]
  [g : i64]) : MirAddr
  (sym-id-addr (global-sym! b pi g) (import-global? pi g)))

(define (wide-lit-sym!
  [b : (&mut mo.MirFnBuilder)]
  [pi : bs.CompilerBackendProgramIndex]
  [imm : i64]) : i64
  (let
    [addr : i64
      (bs.compiler-backend-state-mir-data-sink-address pi.backend-state)]
    (when (= addr 0) (return -1))
    (let
      [sym : String
        (mo.mir-data-sink-int-literal! (mo.mir-data-sink-from-address addr) imm)]
      (mo.mir-fn-builder-intern-sym! b (& sym)))))

;; What `p` points to, as a memory operand, if no instruction need form it.
(define (pointee!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& c LeafCtx)]
  [pi : bs.CompilerBackendProgramIndex]
  [p : (& c ir.CompilerIrValue)]) : MirAddr
  (let
    [g : MirAddr (rip-addr! b pi (resolve-val ctx p))]
    (if g.ok
      g
      (var-addr ctx p))))

;; The word cell of global `g`, as a memory operand.
(define (cell-mem!
  [b : (&mut mo.MirFnBuilder)]
  [pi : bs.CompilerBackendProgramIndex]
  [g : i64]) : MirAddr
  (if (or
    (bs.compiler-backend-inline-aggregate-global? pi.backend-state g)
    (extern-got-global? pi g))
    (no-addr)
    (global-mem! b pi g)))

;; The spill slot that holds `v`, or the cell it reads, as a memory operand.
(define (value-mem!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& LeafCtx)]
  [pi : bs.CompilerBackendProgramIndex]
  [v : (& ir.CompilerIrValue)]) : MirAddr
  (match v
    [(Var id)
      (let
        [r : i64 (array-ref ctx.regs id)]
        (cond
          [(= r reg-spill)
            (MirAddr true false r-rsp no-reg 0 (array-ref ctx.slots id))]
          [(= r reg-remat-load) (cell-mem! b pi (array-ref ctx.remat-loads id))]
          [else (no-addr)]))]
    [_ (no-addr)]))

(define (load-f!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& LeafCtx)]
  [pi : bs.CompilerBackendProgramIndex]
  [rv : (& ir.CompilerIrValue)]
  [t : i64]
  [d : i64]
  [kfl : i64]) : bool
  (let
    [v : ir.CompilerIrValue
      (match rv
        [(Var id)
          (if (= (array-ref ctx.regs id) reg-remat)
            (copy-val (& (array-ref ctx.remats id)))
            (copy-val rv))]
        [_ (copy-val rv)])]
    (match (& v)
      [(Var id)
        (let
          [sr : i64 (array-ref ctx.regs id)]
          (cond
            [(deferred? ctx id)
              (lea-addr! b d (array-ref ctx.daddr id))
              true]
            [(>= sr 0)
              (when (!= sr d) (rr! b d sr))
              true]
            [(= sr reg-spill)
              (rsp-load! b d (array-ref ctx.slots id))
              true]
            [(= sr reg-remat-load)
              (let
                [g : i64 (array-ref ctx.remat-loads id)]
                [sid : i64 (global-sym! b pi g)]
                (if (extern-got-global? pi g)
                  (begin
                    (mov! b mo.mir-op-lea-sym 8 d 0 0 sid)
                    (mem! b mo.mir-op-load 8 d d no-reg 0 0 0))
                  (mov! b mo.mir-op-load-sym 8 d 0 0 sid))
                true)]
            [else false]))]
      [(GlobalAddr g)
        (mov!
          b
          mo.mir-op-lea-sym
          (global-addr-w pi g)
          d
          0
          0
          (global-sym! b pi g))
        true]
      [(or (StrDesc _) (String _) (Bytes _) (Function _))
        (let
          [lbl : String (lit-sym pi (& v))]
          (if (= (str.string-length (& lbl)) 0)
            (mov! b mo.mir-op-mov-ri 8 d 0 kfl 0)
            (mov!
              b
              mo.mir-op-lea-sym
              (literal-addr-w pi)
              d
              0
              0
              (mo.mir-fn-builder-intern-sym! b (& lbl))))
          true)]
      [_
        (match (const-val (& v))
          [(Some raw)
            (mov! b mo.mir-op-mov-ri 8 d 0 kfl (norm-imm raw t))
            true]
          [(None) false])])))

(define (load!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& LeafCtx)]
  [pi : bs.CompilerBackendProgramIndex]
  [v : (& ir.CompilerIrValue)]
  [t : i64]
  [d : i64]) : bool
  (load-f! b ctx pi v t d 0))

(define (float-label-for-w [w : i64] [bits : u64]) : String
  (let
    [ty : ast.AstType
      (if (= w 4)
        (ast.AstType.F32)
        (ast.AstType.F64))]
    (bo.compiler-backend-float-label (& ty) bits)))

(define (fp-mem-operand!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& LeafCtx)]
  [pi : bs.CompilerBackendProgramIndex]
  [rv : (& ir.CompilerIrValue)]
  [w : i64]) : MirAddr
  (match rv
    [(Var sid)
      (let
        [sr : i64 (array-ref ctx.regs sid)]
        (cond
          [(= sr reg-spill)
            (MirAddr true false r-rsp no-reg 0 (array-ref ctx.slots sid))]
          [(= sr reg-remat-load)
            (let
              [g : i64 (array-ref ctx.remat-loads sid)]
              (if (extern-got-global? pi g)
                (no-addr)
                (global-mem! b pi g)))]
          [(= sr reg-remat)
            (fp-mem-operand! b ctx pi (& (array-ref ctx.remats sid)) w)]
          [else (no-addr)]))]
    [(F64 bits) (sym-addr! b (& (float-label-for-w w bits)))]
    [_ (no-addr)]))

(define (free-gp-scr [ctx : (& LeafCtx)] [a : i64] [b : i64]) : i64
  (cond
    [(and (>= ctx.s1 0) (!= ctx.s1 a) (!= ctx.s1 b)) ctx.s1]
    [(and (>= ctx.s2 0) (!= ctx.s2 a) (!= ctx.s2 b)) ctx.s2]
    [else -1]))

(define (load-fp!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& LeafCtx)]
  [pi : bs.CompilerBackendProgramIndex]
  [rv : (& ir.CompilerIrValue)]
  [t : i64]
  [dx : i64]) : bool
  (let
    [w : i64 (ty-w t)]
    (match rv
      [(Var sid)
        (let
          [sr : i64 (array-ref ctx.regs sid)]
          (cond
            [(xmm-reg? sr)
              (fp-mov! b w dx (xmm-idx sr))
              true]
            [(gp-reg? sr)
              (fp-g2x! b w dx sr)
              true]
            [(= sr reg-spill)
              (fp-load-rsp! b w dx (array-ref ctx.slots sid))
              true]
            [(= sr reg-remat)
              (load-fp! b ctx pi (& (array-ref ctx.remats sid)) t dx)]
            [(= sr reg-remat-load)
              ;; A float's cell is one of the program's own
              ;; (compiler-reg-cell-load-folds?), so it is never in the GOT.
              (let
                [cell : MirAddr
                  (cell-mem! b pi (array-ref ctx.remat-loads sid))]
                (unless cell.ok (return false))
                (fp-load-addr! b w dx cell)
                true)]
            [else false]))]
      [(F64 bits)
        (if (= bits (cast 0 : u64))
          (mov! b mo.mir-op-xorps-zero 16 dx 0 0 0)
          (let
            [a : MirAddr (sym-addr! b (& (float-label-for-w w bits)))]
            (fp-load-addr! b w dx a)))
        true]
      [(I64 raw)
        (if (= raw 0)
          (mov! b mo.mir-op-xorps-zero 16 dx 0 0 0)
          (let
            [a : MirAddr
              (sym-addr! b (& (float-label-for-w w (cast raw : u64))))]
            (fp-load-addr! b w dx a)))
        true]
      [_ false])))

(define (store-fp-var!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& LeafCtx)]
  [dst : i64]
  [t : i64]
  [sx : i64]) : bool
  (let
    [dr : i64 (array-ref ctx.regs dst)]
    [w : i64 (ty-w t)]
    (cond
      [(reg-skip? dr) true]
      [(xmm-reg? dr)
        (fp-mov! b w (xmm-idx dr) sx)
        true]
      [(= dr reg-spill)
        (fp-store-rsp! b w sx (array-ref ctx.slots dst))
        true]
      [else false])))

(define (store-var!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& LeafCtx)]
  [dst : i64]
  [r : i64]) : bool
  (let
    [dr : i64 (array-ref ctx.regs dst)]
    (cond
      [(>= dr 0)
        (when (!= dr r) (rr! b dr r))
        true]
      [(= dr reg-spill)
        (rsp-store-r! b r (array-ref ctx.slots dst))
        true]
      [(reg-skip? dr) true]
      [else false])))

(define (load-ptr!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& c LeafCtx)]
  [pi : bs.CompilerBackendProgramIndex]
  [rp : (& c ir.CompilerIrValue)]
  [d : i64]) : i64
  (match (resolve-val ctx rp)
    [(Var pid)
      (let
        [pr : i64 (array-ref ctx.regs pid)]
        (cond
          [(deferred? ctx pid)
            (if (>= d 0)
              (begin
                (lea-addr! b d (array-ref ctx.daddr pid))
                d)
              -1)]
          [(>= pr 0) pr]
          [(and (>= d 0) (load! b ctx pi rp 8 d)) d]
          [else -1]))]
    [_
      (if (and (>= d 0) (load! b ctx pi rp 8 d))
        d
        -1)]))

(define (extend! [b : (&mut mo.MirFnBuilder)] [sr : i64] [dr : i64] [t : i64]) : unit
  (let
    [w : i64 (ty-w t)]
    [s? : bool (!= (ty-s t) 0)]
    (cond
      [(= w 8) (when (!= sr dr) (rr! b dr sr))]
      [(= w 4) (mov! b (pick s? mo.mir-op-mov-sx mo.mir-op-mov-rr) 4 dr sr 0 0)]
      [else (mov! b (pick s? mo.mir-op-mov-sx mo.mir-op-mov-zx) w dr sr 0 0)])))

;; General parallel move emitter for GP registers (`kind=0`), 8-byte stack
;; slots (`kind=1`), XMM registers (`kind=2`), and 4-byte f32 stack slots
;; (`kind=3`), breaking cycles with free XMM/GP scratches or `emerg-off`. An XMM
;; register also takes a whole vector of type `t` from the offset `v` in the
;; argument block at %r10 (`kind = loc-cell + 8t`), a source only: %r10 is busy
;; until the last such move. No cycle runs through one, for nothing else that
;; goes to %r10 comes from an XMM register.
(define loc-cell : i64
  4)

;; Load vector or opmask register `x` from the offset `off` in the argument
;; block.
(define (cell-load!
  [b : (&mut mo.MirFnBuilder)]
  [t : i64]
  [x : i64]
  [off : i64]) : unit
  (if (ty-vw? t)
    (vec-mem!
      b
      (vty-bytes t)
      (if (ty-vk? t)
        vf.kmovq-kk
        (vec-load-row t))
      x
      0
      (MirAddr true false r-r10 no-reg 0 off))
    (fp-ins! b (ty-w t) mo.mir-fp-load x r-r10 no-reg 0 mo.mir-fp-vec-flag off)))

(define (loc-same? [k1 : i64] [v1 : i64] [k2 : i64] [v2 : i64]) : bool
  (and
    (= v1 v2)
    (or (= k1 k2) (and (or (= k1 1) (= k1 3)) (or (= k2 1) (= k2 3))))))

(define (emit-one-loc-move!
  [b : (&mut mo.MirFnBuilder)]
  [dk : i64]
  [dv : i64]
  [sk : i64]
  [sv : i64]
  [tmp : i64]
  [emerg-off : i64]
  [avoid : i64]) : bool
  (cond
    [(and (= dk 0) (= sk 0))
      (when (!= dv sv) (rr! b dv sv))
      true]
    [(and (= dk 0) (= sk 1))
      (rsp-load! b dv sv)
      true]
    [(and (= dk 0) (= sk 3))
      (mem! b mo.mir-op-load 4 dv r-rsp no-reg 0 0 sv)
      true]
    [(and (= dk 1) (= sk 0))
      (rsp-store-r! b sv dv)
      true]
    [(and (= dk 3) (= sk 0))
      (mem! b mo.mir-op-store-r 4 no-reg r-rsp sv 0 0 dv)
      true]
    [(and (= dk 2) (= sk 2))
      (when (!= dv sv) (fp-mov! b 4 dv sv))
      true]
    [(and (= dk 2) (= sk 1))
      (fp-load-rsp! b 8 dv sv)
      true]
    [(and (= dk 2) (= sk 3))
      (fp-load-rsp! b 4 dv sv)
      true]
    [(and (= dk 2) (>= sk loc-cell))
      (cell-load! b (/ sk 8) dv sv)
      true]
    [(and (= dk 1) (= sk 2))
      (fp-store-rsp! b 8 sv dv)
      true]
    [(and (= dk 3) (= sk 2))
      (fp-store-rsp! b 4 sv dv)
      true]
    [(and (= dk 0) (= sk 2))
      (fp-x2g! b 8 dv sv)
      true]
    [(and (= dk 2) (= sk 0))
      (fp-g2x! b 8 dv sv)
      true]
    [(and (or (= dk 1) (= dk 3)) (or (= sk 1) (= sk 3)))
      (when (= dv sv) (return true))
      (let
        [mw : i64 (pick (or (= dk 3) (= sk 3)) 4 8)]
        (when
          (>= tmp 0)
          (mem! b mo.mir-op-load mw tmp r-rsp no-reg 0 0 sv)
          (mem! b mo.mir-op-store-r mw no-reg r-rsp tmp 0 0 dv)
          (return true))
        (when (= emerg-off no-slot) (return false))
        (let
          [r : i64 (pick (= avoid r-r10) r-r11 r-r10)]
          (rsp-store-r! b r emerg-off)
          (mem! b mo.mir-op-load mw r r-rsp no-reg 0 0 sv)
          (mem! b mo.mir-op-store-r mw no-reg r-rsp r 0 0 dv)
          (rsp-load! b r emerg-off)
          true))]
    [else false]))

(define (emit-par-loc-moves-emerg!
  [b : (&mut mo.MirFnBuilder)]
  [cnt : i64]
  [loc : (&mut (__tl_dyn-array i64))]
  [free-mask : i64]
  [emerg-off : i64]) : bool
  (when (<= cnt 0) (return true))
  (let
    [rem : i64 0]
    [fm : i64 free-mask]
    [dst-xmm : i64 0]
    (for [i (it.range 0 cnt)]
      (let
        [bi : i64 (shl i 2)]
        [dki : i64 (array-ref loc bi)]
        [dvi : i64 (array-ref loc (+ bi 1))]
        [ski : i64 (array-ref loc (+ bi 2))]
        (when (= dki 0) (set! fm (bit-and fm (bit-not (shl 1 dvi)))))
        (when (= dki 2) (set! dst-xmm (bit-or dst-xmm (shl 1 dvi))))
        (if (loc-same? dki dvi ski (array-ref loc (+ bi 3)))
          (set! (array-ref loc (+ bi 2)) -1)
          (when (>= ski 0) (+= rem 1)))))
    (while (> rem 0)
      (let
        [busy : i64 0]
        [busy-xmm : i64 dst-xmm]
        [idx : i64 -1]
        (for [i (it.range 0 cnt)]
          (let
            [bi : i64 (shl i 2)]
            [ski : i64 (array-ref loc (+ bi 2))]
            (when
              (>= ski 0)
              (when
                (= ski 0)
                (set! busy (bit-or busy (shl 1 (array-ref loc (+ bi 3))))))
              (when
                (>= ski 2)
                (if (= ski 2)
                  (set!
                    busy-xmm
                    (bit-or busy-xmm (shl 1 (array-ref loc (+ bi 3)))))
                  (when
                    (>= ski loc-cell)
                    (set! busy (bit-or busy (shl 1 r-r10))))))
              (when
                (= (array-ref loc bi) 0)
                (set! busy (bit-or busy (shl 1 (array-ref loc (+ bi 1))))))
              (when
                (= (array-ref loc bi) 2)
                (set!
                  busy-xmm
                  (bit-or busy-xmm (shl 1 (array-ref loc (+ bi 1)))))))))
        (for [i (it.range 0 cnt)]
          (let
            [bi : i64 (shl i 2)]
            (when
              (>= (array-ref loc (+ bi 2)) 0)
              (let
                [dki : i64 (array-ref loc bi)]
                [dvi : i64 (array-ref loc (+ bi 1))]
                [blk : bool false]
                (for [j (it.range 0 cnt)]
                  (let
                    [bj : i64 (shl j 2)]
                    [skj : i64 (array-ref loc (+ bj 2))]
                    (when
                      (and
                        (>= skj 0)
                        (if (>= skj loc-cell)
                          (and (= dki 0) (= dvi r-r10))
                          (loc-same? skj (array-ref loc (+ bj 3)) dki dvi)))
                      (set! blk true)
                      (break))))
                (unless blk (set! idx i) (break))))))
        (let
          [avail : i64 (bit-and fm (bit-not busy))]
          (if (>= idx 0)
            (let
              [bi : i64 (shl idx 2)]
              (unless
                (emit-one-loc-move!
                  b
                  (array-ref loc bi)
                  (array-ref loc (+ bi 1))
                  (array-ref loc (+ bi 2))
                  (array-ref loc (+ bi 3))
                  (first-free avail)
                  emerg-off
                  -1)
                (return false))
              (set! (array-ref loc (+ bi 2)) -1)
              (-= rem 1))
            (let
              [st : i64 -1]
              [tmp : i64 (first-free avail)]
              [xtmp : i64 (first-free (bit-and 0x0003 (bit-not busy-xmm)))]
              (for [i (it.range 0 cnt)]
                (when
                  (>= (array-ref loc (+ (shl i 2) 2)) 0)
                  (set! st i)
                  (break)))
              (when (< st 0) (return false))
              (let
                [bst : i64 (shl st 2)]
                [dk0 : i64 (array-ref loc bst)]
                [dv0 : i64 (array-ref loc (+ bst 1))]
                [sk0 : i64 (array-ref loc (+ bst 2))]
                [sv0 : i64 (array-ref loc (+ bst 3))]
                [xmm-tmp? : bool (and (= sk0 2) (>= xtmp 0))]
                [reg-tmp? : bool (and (not xmm-tmp?) (>= tmp 0))]
                (when
                  (and (not xmm-tmp?) (not reg-tmp?) (= emerg-off no-slot))
                  (return false))
                (let
                  [tk : i64
                    (cond [xmm-tmp? 2] [reg-tmp? 0] [(= sk0 3) 3] [else 1])]
                  [tv : i64
                    (cond [xmm-tmp? xtmp] [reg-tmp? tmp] [else emerg-off])]
                  [tmp2 : i64
                    (cond
                      [xmm-tmp? tmp]
                      [reg-tmp?
                        (first-free (bit-and avail (bit-not (shl 1 tmp))))]
                      [else -1])]
                  [em-step : i64
                    (pick (or xmm-tmp? reg-tmp?) emerg-off (+ emerg-off 8))]
                  [av : i64 (pick reg-tmp? tmp -1)]
                  [hk : i64 sk0]
                  [hv : i64 sv0]
                  (unless
                    (emit-one-loc-move!
                      b
                      tk
                      tv
                      sk0
                      sv0
                      -1
                      (pick (or xmm-tmp? reg-tmp?) no-slot em-step)
                      -1)
                    (return false))
                  (while (not (loc-same? hk hv dk0 dv0))
                    (let
                      [f : i64 -1]
                      (for [j (it.range 0 cnt)]
                        (let
                          [bj : i64 (shl j 2)]
                          (when
                            (and
                              (>= (array-ref loc (+ bj 2)) 0)
                              (loc-same?
                                (array-ref loc bj)
                                (array-ref loc (+ bj 1))
                                hk
                                hv))
                            (set! f j)
                            (break))))
                      (when (< f 0) (return false))
                      (let
                        [bf : i64 (shl f 2)]
                        [nsk : i64 (array-ref loc (+ bf 2))]
                        [nsv : i64 (array-ref loc (+ bf 3))]
                        (unless
                          (emit-one-loc-move!
                            b
                            ;; `hk` is the width of what was there before.
                            (array-ref loc bf)
                            hv
                            nsk
                            nsv
                            tmp2
                            em-step
                            av)
                          (return false))
                        (set! (array-ref loc (+ bf 2)) -1)
                        (-= rem 1)
                        (set! hk nsk)
                        (set! hv nsv))))
                  (unless
                    (emit-one-loc-move!
                      b
                      dk0
                      dv0
                      tk
                      tv
                      -1
                      (pick (or xmm-tmp? reg-tmp?) no-slot em-step)
                      -1)
                    (return false))
                  (set! (array-ref loc (+ bst 2)) -1)
                  (-= rem 1))))))))
    true))

;; Emit non-conflicting constant/global/remat values into reg (`dk=0` GP,
;; `dk=2` XMM) or slot (`dk=1` 8B, `dk=3` 4B f32).
(define (emit-val-to-loc!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& LeafCtx)]
  [pi : bs.CompilerBackendProgramIndex]
  [dk : i64]
  [dv : i64]
  [t : i64]
  [val : ir.CompilerIrValue]
  [scr : i64]
  [xscr : i64]) : bool
  (when (= dk 2) (return (load-fp! b ctx pi (& val) t dv)))
  (when
    (and (= dk 0) (ty-f? t))
    (let
      [w : i64 (ty-w t)]
      (when
        (>= xscr 0)
        (unless (load-fp! b ctx pi (& val) t xscr) (return false))
        (fp-x2g! b w dv xscr)
        (return true))
      (match (& val)
        [(F64 bits)
          (mov! b mo.mir-op-mov-ri w dv 0 0 (mask-w (cast bits : i64) w))
          (return true)]
        [_ unit])
      (let
        [a : MirAddr (fp-mem-operand! b ctx pi (& val) w)]
        (unless a.ok (return false))
        (mem! b mo.mir-op-load w dv a.base a.idx a.scale 0 a.disp)
        (return true))))
  (when
    (ty-f? t)
    (let
      [w : i64 (ty-w t)]
      (match (& val)
        [(F64 bits)
          (let
            [raw : i64 (cast bits : i64)]
            (when
              (or (= w 4) (imm32? raw))
              (mem-imm! b mo.mir-op-store-i w r-rsp no-reg 0 dv (mask-w raw w))
              (return true)))]
        [_ unit])
      (when
        (>= xscr 0)
        (unless (load-fp! b ctx pi (& val) t xscr) (return false))
        (fp-store-rsp! b w xscr dv)
        (return true))
      ;; No free XMM scratch: copy bits through GP scratch.
      (let
        [a : MirAddr (fp-mem-operand! b ctx pi (& val) w)]
        (when
          (and a.ok (>= scr 0))
          (mem! b mo.mir-op-load w scr a.base a.idx a.scale 0 a.disp)
          (mem! b mo.mir-op-store-r w no-reg r-rsp scr 0 0 dv)
          (return true)))
      (when (= ctx.emerg-off no-slot) (return false))
      (let
        [a : MirAddr (fp-mem-operand! b ctx pi (& val) w)]
        (unless a.ok (return false))
        (rsp-store-r! b r-r10 ctx.emerg-off)
        (mem! b mo.mir-op-load w r-r10 a.base a.idx a.scale 0 a.disp)
        (mem! b mo.mir-op-store-r w no-reg r-rsp r-r10 0 0 dv)
        (rsp-load! b r-r10 ctx.emerg-off)
        (return true))))
  (if (= dk 0)
    (load! b ctx pi (& val) t dv)
    (begin
      (match (const-val (& val))
        [(Some raw)
          (let
            [imm : i64 (norm-imm raw t)]
            (when (imm32? imm) (rsp-store-i! b imm dv) (return true)))]
        [(None) unit])
      (when
        (>= scr 0)
        (unless (load! b ctx pi (& val) t scr) (return false))
        (rsp-store-r! b scr dv)
        (return true))
      (when (= ctx.emerg-off no-slot) (return false))
      (rsp-store-r! b r-r10 ctx.emerg-off)
      (unless (load! b ctx pi (& val) t r-r10) (return false))
      (rsp-store-r! b r-r10 dv)
      (rsp-load! b r-r10 ctx.emerg-off)
      true)))

(defstruct ParMoves
  (loc (__tl_dyn-array i64))
  (lcnt i64)
  (cmeta (__tl_dyn-array i64))
  (cval (__tl_dyn-array ir.CompilerIrValue))
  (ccnt i64)
  (dst-rm i64)
  (dst-xmm-rm i64)
  (cap i64))

(define (par-new [cap : i64]) : ParMoves
  (ParMoves
    (__tl_make-array i64 0)
    0
    (__tl_make-array i64 0)
    (__tl_make-array ir.CompilerIrValue 0)
    0
    0
    0
    cap))

(define (par-add-loc!
  [pm : (&mut ParMoves)]
  [dki : i64]
  [dvi : i64]
  [ski : i64]
  [svi : i64]) : unit
  (when (= pm.lcnt 0) (set! pm.loc (__tl_make-array i64 (shl pm.cap 2))))
  (let
    [b : i64 (shl pm.lcnt 2)]
    (set! (array-ref pm.loc b) dki)
    (set! (array-ref pm.loc (+ b 1)) dvi)
    (set! (array-ref pm.loc (+ b 2)) ski)
    (set! (array-ref pm.loc (+ b 3)) svi)
    (+= pm.lcnt 1)))

(define (par-add-const!
  [pm : (&mut ParMoves)]
  [dki : i64]
  [dvi : i64]
  [t : i64]
  [v : ir.CompilerIrValue]) : bool
  (when
    (= pm.ccnt 0)
    (set! pm.cmeta (__tl_make-array i64 (* pm.cap 3)))
    (set! pm.cval (__tl_make-array ir.CompilerIrValue pm.cap)))
  (let
    [n : i64 pm.ccnt]
    [b : i64 (* n 3)]
    (set! (array-ref pm.cmeta b) dki)
    (set! (array-ref pm.cmeta (+ b 1)) dvi)
    (set! (array-ref pm.cmeta (+ b 2)) t)
    (set! (array-ref pm.cval n) v)
    (set! pm.ccnt (+ n 1))
    true))

(define (par-add-val!
  [pm : (&mut ParMoves)]
  [ctx : (& LeafCtx)]
  [dki : i64]
  [dvi : i64]
  [t : i64]
  [rv : (& ir.CompilerIrValue)]) : bool
  (when (= dki 0) (set! pm.dst-rm (bit-or pm.dst-rm (shl 1 dvi))))
  (when (= dki 2) (set! pm.dst-xmm-rm (bit-or pm.dst-xmm-rm (shl 1 dvi))))
  (match rv
    [(Var sid)
      (let
        [sr : i64 (array-ref ctx.regs sid)]
        [st : i64 (array-ref ctx.tys sid)]
        (cond
          [(gp-reg? sr)
            (par-add-loc! pm dki dvi 0 sr)
            true]
          [(xmm-reg? sr)
            (par-add-loc! pm dki dvi 2 (xmm-idx sr))
            true]
          [(= sr reg-spill)
            (par-add-loc!
              pm
              dki
              dvi
              (pick (and (ty-f? st) (= (ty-w st) 4)) 3 1)
              (array-ref ctx.slots sid))
            true]
          [(or (= sr reg-remat-load) (deferred? ctx sid))
            (par-add-const! pm dki dvi t (ir.CompilerIrValue.Var sid))]
          [else false]))]
    [_ (par-add-const! pm dki dvi t (copy-val rv))]))

;; Move word `k` of group var `sid` (register pair or 16-byte slot) into a loc.
(define (par-add-gword!
  [pm : (&mut ParMoves)]
  [ctx : (& LeafCtx)]
  [dki : i64]
  [dvi : i64]
  [sid : i64]
  [k : i64]) : bool
  (when (= dki 0) (set! pm.dst-rm (bit-or pm.dst-rm (shl 1 dvi))))
  (when (= dki 2) (set! pm.dst-xmm-rm (bit-or pm.dst-xmm-rm (shl 1 dvi))))
  (let
    [sr : i64 (array-ref ctx.regs sid)]
    [gt : i64 (array-ref ctx.tys sid)]
    (cond
      [(= sr reg-remat)
        (par-add-const!
          pm
          dki
          dvi
          (pick (grp-word-f? gt k) ty-f64 24)
          (gremat-word ctx sid k))]
      [(gp-reg? sr)
        (par-add-loc!
          pm
          dki
          dvi
          0
          (if (= k 0)
            sr
            (array-ref ctx.regs1 sid)))
        true]
      [(= sr reg-spill)
        (par-add-loc! pm dki dvi 1 (+ (array-ref ctx.slots sid) (* k 8)))
        true]
      [else false])))

;; Word `k` of a constant-Pack group (words in `remats` / `remats1`).
(define (gremat-word [ctx : (& LeafCtx)] [id : i64] [k : i64]) : ir.CompilerIrValue
  (if (= k 0)
    (copy-val (& (array-ref ctx.remats id)))
    (copy-val (& (array-ref ctx.remats1 id)))))

(define (remat-word? [v : (& ir.CompilerIrValue)]) : bool
  (match v
    [(or (I64 _) (F64 _) (Bool _) (Char _) (Unit) (StrDesc _) (String _)
         (Bytes _) (GlobalAddr _) (Function _))
      true]
    [_ false]))

;; Group vars defined only by one Pack of constants / literal addresses
;; rematerialize per word.
(define (const-packs!
  [seq : (& ir.CompilerIrBlockSeq)]
  [params : (& ir.CompilerIrParamSeq)]
  [tys : (& (__tl_dyn-array i64))]
  [fstack : (& (__tl_dyn-array bool))]
  [regs : (&mut (__tl_dyn-array i64))]
  [remats : (&mut (__tl_dyn-array ir.CompilerIrValue))]
  [remats1 : (&mut (__tl_dyn-array ir.CompilerIrValue))]) : unit
  (let
    [n : i64 (array-length tys)]
    [st : (__tl_dyn-array i64) (__tl_make-array i64 n)]
    (for [p (it.range 0 params.len)]
      (match (& (array-ref params.slots p))
        [(Param _ _ pid) (set! (array-ref st pid) 2)]))
    (for [bi (it.range 0 seq.len)]
      (match (& (array-ref seq.slots bi))
        [(Block _ instrs)
          (for [ii (it.range 0 instrs.len)]
            (match (& (array-ref instrs.slots ii))
              [(Pack d ws _)
                (if (and
                  (= (array-ref st d) 0)
                  (remat-word? (& (array-ref ws.slots 0)))
                  (remat-word? (& (array-ref ws.slots 1))))
                  (begin
                    (set! (array-ref st d) 1)
                    (set!
                      (array-ref remats d)
                      (copy-val (& (array-ref ws.slots 0))))
                    (set!
                      (array-ref remats1 d)
                      (copy-val (& (array-ref ws.slots 1)))))
                  (set! (array-ref st d) 2))]
              [(or (Mov d _ _) (Phi d _ _) (Call d _ _ _) (Load d _ _))
                (set! (array-ref st d) 2)]
              [(CallIndirect p) (set! (array-ref st p.dst) 2)]
              [(SpmdCall p)
                (match (& p.result)
                  [(Unit) unit]
                  [(Value d _ _) (set! (array-ref st d) 2)])]
              [_ unit]))]))
    (for [v (it.range 0 n)]
      (when
        (and
          (= (array-ref st v) 1)
          (grp? (array-ref tys v))
          (not (array-ref fstack v))
          (not (reg-skip? (array-ref regs v))))
        (set! (array-ref regs v) reg-remat)))))

;; Word of two-word call result `d` that `ins` reads alone (a `Word`, whose
;; home must not be `keep`), 2 when it takes both, or -1.
(define (pair-use
  [ins : (& ir.CompilerIrInstr)]
  [d : i64]
  [regs : (& (__tl_dyn-array i64))]
  [keep : i64]) : i64
  (match ins
    [(or (Mov _ (Var v) _) (Return (Some (Var v)))) (pick (= v d) 2 -1)]
    [(Word w (Var v) k _)
      (pick (and (= v d) (!= (array-ref regs w) keep)) k -1)]
    [_ -1]))

;; A two-word call result that the next instructions take whole, or word by
;; word, stays in %rax, %rdx: no var lives in them across the call, and those
;; instructions only move the words out. The call is the result's only def:
;; lowering gives every call a fresh id.
(define (call-pair-homes!
  [seq : (& ir.CompilerIrBlockSeq)]
  [scan : (& ScanInfo)]
  [regs : (&mut (__tl_dyn-array i64))]
  [regs1 : (&mut (__tl_dyn-array i64))]) : unit
  (for [bi (it.range 0 seq.len)]
    (match (& (array-ref seq.slots bi))
      [(Block _ ins)
        (for [i (it.range 0 (- ins.len 1))]
          (match (& (array-ref ins.slots i))
            [(Call d _ _ _)
              (when
                (and
                  (grp? (array-ref scan.var-tys d))
                  (not (grp-has-sse? (array-ref scan.var-tys d)))
                  (not (array-ref scan.force-stack d)))
                (let
                  [n : i64 (array-ref scan.use-counts d)]
                  [k : i64
                    (pair-use (& (array-ref ins.slots (+ i 1))) d regs no-reg)]
                  (when
                    (or
                      (and (= n 1) (>= k 0))
                      (and
                        (= n 2)
                        (=
                          (pair-use
                            (& (array-ref ins.slots (+ i 1)))
                            d
                            regs
                            abi.compiler-reg-id-rdx)
                          0)
                        (< (+ i 2) ins.len)
                        (=
                          (pair-use
                            (& (array-ref ins.slots (+ i 2)))
                            d
                            regs
                            no-reg)
                          1)))
                    (set! (array-ref regs d) r-rax)
                    (set! (array-ref regs1 d) abi.compiler-reg-id-rdx))))]
            [_ unit]))])))

;; Home kind of group var `id`: 0 register pair, 1 slot, -1 dead.
(define (gdk [ctx : (& LeafCtx)] [id : i64]) : i64
  (let
    [r : i64 (array-ref ctx.regs id)]
    (cond [(>= r 0) 0] [(= r reg-spill) 1] [else -1])))

(define (gdv [ctx : (& LeafCtx)] [id : i64] [k : i64]) : i64
  (let
    [r : i64 (array-ref ctx.regs id)]
    (cond
      [(< r 0) (+ (array-ref ctx.slots id) (* k 8))]
      [(= k 0) r]
      [else (array-ref ctx.regs1 id)])))

(define (par-flush!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& LeafCtx)]
  [pi : bs.CompilerBackendProgramIndex]
  [pm : (&mut ParMoves)]
  [fm : i64]) : bool
  (unless
    (emit-par-loc-moves-emerg! b pm.lcnt (&mut pm.loc) fm ctx.emerg-off)
    (return false))
  (when (= pm.ccnt 0) (return true))
  (let
    [cscr : i64 (first-free (bit-and fm (bit-not pm.dst-rm)))]
    [xpool : i64 (pick ctx.win? 0x003f 0xffff)]
    [cxscr : i64
      (first-free (bit-and xpool (bit-not (bit-or ctx.used-xmm pm.dst-xmm-rm))))]
    (for [k (it.range 0 pm.ccnt)]
      (let
        [cb : i64 (* k 3)]
        (unless
          (emit-val-to-loc!
            b
            ctx
            pi
            (array-ref pm.cmeta cb)
            (array-ref pm.cmeta (+ cb 1))
            (array-ref pm.cmeta (+ cb 2))
            (copy-val (& (array-ref pm.cval k)))
            cscr
            cxscr)
          (return false)))))
  true)

(define (emit-entry-moves-emerg!
  [b : (&mut mo.MirFnBuilder)]
  [fn-abi : abi.CompilerRegTargetAbi]
  [params : (& ir.CompilerIrParamSeq)]
  [var-refs : (& (__tl_dyn-array bool))]
  [var-regs : (& (__tl_dyn-array i64))]
  [var-slots : (& (__tl_dyn-array i64))]
  [var-regs1 : (& (__tl_dyn-array i64))]
  [var-tys : (& (__tl_dyn-array i64))]
  [ppos : (& (__tl_dyn-array i64))]
  [in-base : i64]
  [used-mask : i64]
  [emerg-off : i64]
  [c-export? : bool]) : bool
  (let
    [rcnt : i64 (abi.compiler-abi-gp-arg-register-count fn-abi (Internal))]
    [new-ppos? : bool (>= (array-length ppos) (* params.len 2))]
    [pm : ParMoves (par-new (* params.len 2))]
    [ldst : i64 0]
    [ldst-xmm : i64 0]
    (for [pi (it.range 0 params.len)]
      (match (& (array-ref params.slots pi))
        [(Param _ _ pid)
          (when
            (array-ref var-refs pid)
            (let
              [dr : i64 (array-ref var-regs pid)]
              [vt : i64
                (if (< pid (array-length var-tys))
                  (array-ref var-tys pid)
                  24)]
              [p0 : i64
                (if new-ppos?
                  (array-ref ppos (* pi 2))
                  (let
                    [raw : i64
                      (if (< pi (array-length ppos))
                        (array-ref ppos pi)
                        pi)]
                    (if (< raw rcnt)
                      raw
                      (+ 128 (- raw rcnt)))))]
              (when (reg-skip? dr) (continue))
              (when
                (pos-is-cell? p0)
                (let
                  [off : i64 (* (- p0 pos-cell0) (vty-bytes vt))]
                  (cond
                    [(xmm-reg? dr)
                      (set! ldst-xmm (bit-or ldst-xmm (shl 1 (xmm-idx dr))))
                      (par-add-loc!
                        (&mut pm)
                        2
                        (xmm-idx dr)
                        (+ loc-cell (* vt 8))
                        off)]
                    ;; No opmask register brings a parameter.
                    [(k-reg? dr) (cell-load! b vt (k-idx dr) off)]
                    [else
                      ;; Through XMM15 or %k7, which bring no parameter.
                      (let
                        [x : i64 (pick (ty-vk? vt) 7 15)]
                        (cell-load! b vt x off)
                        (vec-slot-store! b vt x (array-ref var-slots pid)))]))
                (continue))
              (when
                (pos-is-mem? p0)
                (cond
                  [(gp-reg? dr)
                    (when (!= (bit-and ldst (shl 1 dr)) 0) (return false))
                    (set! ldst (bit-or ldst (shl 1 dr)))]
                  [(= dr reg-spill) unit]
                  [else (return false)])
                (continue))
              (when
                (grp? vt)
                (for [k (it.range 0 2)]
                  (let
                    [c : i64
                      (if (< (+ (* pi 2) k) (array-length ppos))
                        (array-ref ppos (+ (* pi 2) k))
                        (+ p0 k))]
                    [ski : i64
                      (cond [(pos-is-gp? c) 0] [(pos-is-xmm? c) 2] [else 1])]
                    [svi : i64
                      (cond
                        [(pos-is-gp? c)
                          (abi.compiler-abi-gp-arg-register-id
                            fn-abi
                            (Internal)
                            c)]
                        [(pos-is-xmm? c)
                          (let
                            [xr : i64
                              (abi.compiler-abi-float-arg-register-id
                                fn-abi
                                (Internal)
                                (pos-xmm-idx c))]
                            (pick (>= xr 32) (- xr 32) -1))]
                        [else (+ in-base (* (pos-stk-idx c) 8))])]
                    [dki : i64 (pick (gp-reg? dr) 0 1)]
                    [dv : i64
                      (cond
                        [(not (gp-reg? dr))
                          (+ (array-ref var-slots pid) (* k 8))]
                        [(= k 0) dr]
                        [else (array-ref var-regs1 pid)])]
                    (when
                      (and (or (= ski 0) (= ski 2)) (< svi 0))
                      (return false))
                    (when
                      (gp-reg? dr)
                      (when (!= (bit-and ldst (shl 1 dv)) 0) (return false))
                      (set! ldst (bit-or ldst (shl 1 dv))))
                    (unless
                      (loc-same? dki dv ski svi)
                      (par-add-loc! (&mut pm) dki dv ski svi))))
                (continue))
              (when
                (gp-reg? dr)
                (when (!= (bit-and ldst (shl 1 dr)) 0) (return false))
                (set! ldst (bit-or ldst (shl 1 dr))))
              (when
                (xmm-reg? dr)
                (let
                  [xi : i64 (xmm-idx dr)]
                  (when (!= (bit-and ldst-xmm (shl 1 xi)) 0) (return false))
                  (set! ldst-xmm (bit-or ldst-xmm (shl 1 xi)))))
              (let
                [f32? : bool (and (ty-f? vt) (= (ty-w vt) 4))]
                [dki : i64
                  (cond [(gp-reg? dr) 0] [(xmm-reg? dr) 2] [f32? 3] [else 1])]
                [dvi : i64
                  (cond
                    [(gp-reg? dr) dr]
                    [(xmm-reg? dr) (xmm-idx dr)]
                    [else (array-ref var-slots pid)])]
                [ski : i64
                  (cond
                    [(pos-is-gp? p0) 0]
                    [(pos-is-xmm? p0) 2]
                    [f32? 3]
                    [else 1])]
                [svi : i64
                  (cond
                    [(pos-is-gp? p0)
                      (abi.compiler-abi-gp-arg-register-id fn-abi (Internal) p0)]
                    [(pos-is-xmm? p0)
                      (let
                        [xr : i64
                          (abi.compiler-abi-float-arg-register-id
                            fn-abi
                            (Internal)
                            (pos-xmm-idx p0))]
                        (pick (>= xr 32) (- xr 32) -1))]
                    [else (+ in-base (* (pos-stk-idx p0) 8))])]
                (when (and (or (= ski 0) (= ski 2)) (< svi 0)) (return false))
                (when
                  (and c-export? (= ski 0) (= vt 65))
                  (mov! b mo.mir-op-mov-zx 1 svi svi 0 0))
                (unless
                  (or
                    (loc-same? dki dvi ski svi)
                    (and c-export? (= ski 1) (= dr reg-spill) (= vt 65)))
                  (par-add-loc! (&mut pm) dki dvi ski svi)))))]))
    (let
      [fm : i64 (bit-and caller-gp-mask (bit-not (bit-or ldst used-mask)))]
      (unless
        (emit-par-loc-moves-emerg! b pm.lcnt (&mut pm.loc) fm emerg-off)
        (return false))
      (for [pi (it.range 0 params.len)]
        (match (& (array-ref params.slots pi))
          [(Param _ _ pid)
            (when
              (array-ref var-refs pid)
              (let
                [dr : i64 (array-ref var-regs pid)]
                [p0 : i64
                  (if new-ppos?
                    (array-ref ppos (* pi 2))
                    0)]
                (when
                  (and (not (reg-skip? dr)) (pos-is-mem? p0))
                  (let
                    [off : i64 (+ in-base (* (pos-mem-idx p0) 8))]
                    (unless (imm32? off) (return false))
                    (let
                      [addr : MirAddr (MirAddr true false r-rsp no-reg 0 off)]
                      (cond
                        [(gp-reg? dr) (lea-addr! b dr addr)]
                        [(= dr reg-spill)
                          (let
                            [tmp : i64 (first-free fm)]
                            (cond
                              [(>= tmp 0)
                                (lea-addr! b tmp addr)
                                (rsp-store-r! b tmp (array-ref var-slots pid))]
                              [(!= emerg-off no-slot)
                                (rsp-store-r! b r-r10 emerg-off)
                                (lea-addr! b r-r10 addr)
                                (rsp-store-r! b r-r10 (array-ref var-slots pid))
                                (rsp-load! b r-r10 emerg-off)]
                              [else (return false)]))]
                        [else (return false)]))))))]))
      (when
        c-export?
        (for [pi (it.range 0 params.len)]
          (match (& (array-ref params.slots pi))
            [(Param _ _ pid)
              (when
                (and
                  (array-ref var-refs pid)
                  (< pid (array-length var-tys))
                  (= (array-ref var-tys pid) 65))
                (let
                  [dr : i64 (array-ref var-regs pid)]
                  [p0 : i64
                    (if new-ppos?
                      (array-ref ppos (* pi 2))
                      (let
                        [raw : i64
                          (if (< pi (array-length ppos))
                            (array-ref ppos pi)
                            pi)]
                        (if (< raw rcnt)
                          raw
                          (+ 128 (- raw rcnt)))))]
                  (when
                    (pos-is-stk? p0)
                    (cond
                      [(gp-reg? dr) (mov! b mo.mir-op-mov-zx 1 dr dr 0 0)]
                      [(= dr reg-spill)
                        (let
                          [svi : i64 (+ in-base (* (pos-stk-idx p0) 8))]
                          [dvi : i64 (array-ref var-slots pid)]
                          [tmp : i64 (first-free fm)]
                          (cond
                            [(>= tmp 0)
                              (rsp-load! b tmp svi)
                              (mov! b mo.mir-op-mov-zx 1 tmp tmp 0 0)
                              (rsp-store-r! b tmp dvi)]
                            [(!= emerg-off no-slot)
                              (rsp-store-r! b r-r10 emerg-off)
                              (rsp-load! b r-r10 svi)
                              (mov! b mo.mir-op-mov-zx 1 r-r10 r-r10 0 0)
                              (rsp-store-r! b r-r10 dvi)
                              (rsp-load! b r-r10 emerg-off)]
                            [else (return false)]))]
                      [else unit]))))]))))
    true))

;; Copy group `sid` (or return registers per `ctx.tys[dst]` when `sid < 0`)
;; into group `dst`.
(define (emit-gcopy!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& LeafCtx)]
  [pi : bs.CompilerBackendProgramIndex]
  [dst : i64]
  [sid : i64]
  [r0 : i64]
  [r1 : i64]) : bool
  (let
    [dk : i64 (gdk ctx dst)]
    [dt : i64 (array-ref ctx.tys dst)]
    [pm : ParMoves (par-new 2)]
    (when (< dk 0) (return true))
    (for [k (it.range 0 2)]
      (let
        [dv : i64 (gdv ctx dst k)]
        (if (>= sid 0)
          (unless (par-add-gword! (&mut pm) ctx dk dv sid k) (return false))
          (let
            [sk : i64
              (if (grp-has-sse? dt)
                (group-ret-kind dt k)
                0)]
            [sv : i64
              (if (grp-has-sse? dt)
                (group-ret-val dt k)
                (pick (= k 0) r0 r1))]
            (when (= dk 0) (set! pm.dst-rm (bit-or pm.dst-rm (shl 1 dv))))
            (par-add-loc! (&mut pm) dk dv sk sv)))))
    (par-flush! b ctx pi (&mut pm) (ctx-free-mask ctx))))

;; Move group `sid` into return registers (`group-ret-kind`/`group-ret-val` for
;; `gt`).
(define (par-add-gregs!
  [pm : (&mut ParMoves)]
  [ctx : (& LeafCtx)]
  [sid : i64]
  [gt : i64]) : bool
  (and
    (par-add-gword! pm ctx (group-ret-kind gt 0) (group-ret-val gt 0) sid 0)
    (par-add-gword! pm ctx (group-ret-kind gt 1) (group-ret-val gt 1) sid 1)))

(define (emit-epilogue! [b : (&mut mo.MirFnBuilder)] [ctx : (& LeafCtx)]) : unit
  ;; Clean YMM upper halves before the (legacy-SSE) XMM restores and the
  ;; return or tail jump.
  (when b.vzeroupper? (mo.mir-fn-builder-push-vzeroupper! b))
  (for [xi (it.range 0 ctx.saved-xmm-cnt)]
    (mem!
      b
      mo.mir-op-load-xmm
      16
      (array-ref ctx.saved-xmms xi)
      r-rsp
      no-reg
      0
      0
      (+ ctx.xmm-save-off (* xi 16))))
  (if ctx.win-framed?
    (begin
      (let
        [i : i64 (- ctx.saved-cnt 1)]
        (while (>= i 0)
          (rsp-load! b (array-ref ctx.saved-regs i) (+ ctx.gp-save-off (* i 8)))
          (-= i 1)))
      (br! b mo.mir-op-leave 0 0))
    (begin
      (when
        (> ctx.sub-bytes 0)
        (alu! b mo.mir-op-alu-ri 8 mo.mir-alu-add r-rsp 0 ctx.sub-bytes))
      (let
        [i : i64 (- ctx.saved-cnt 1)]
        (while (>= i 0)
          (pop-reg! b (array-ref ctx.saved-regs i))
          (-= i 1))))))

;; Branch on `cc` to MIR block `tb`, else to `fb`. When neither follows, a
;; back edge takes the `jcc`, so only leaving the loop pays the `jmp`.
(define (emit-br!
  [b : (&mut mo.MirFnBuilder)]
  [cc : i64]
  [tb : i64]
  [fb : i64]
  [cur : i64]) : unit
  (let
    [nxt : i64 (+ cur 1)]
    (cond
      [(= tb fb) (when (!= tb nxt) (br! b mo.mir-op-jmp 0 tb))]
      [(= fb nxt) (br! b mo.mir-op-jcc cc tb)]
      [(or (= tb nxt) (and (<= fb cur) (> tb cur)))
        (br! b mo.mir-op-jcc (bit-xor cc 1) fb)
        (when (!= tb nxt) (br! b mo.mir-op-jmp 0 tb))]
      [else
        (br! b mo.mir-op-jcc cc tb)
        (br! b mo.mir-op-jmp 0 fb)])))

(define (ctx-free-mask [ctx : (& LeafCtx)]) : i64
  (bit-or
    (if (>= ctx.s1 0)
      (shl 1 ctx.s1)
      0)
    (bit-or
      (if (>= ctx.s2 0)
        (shl 1 ctx.s2)
        0)
      (bit-and caller-gp-mask (bit-not ctx.used)))))

(define (collect-phi-moves!
  [pm : (&mut ParMoves)]
  [ctx : (& c LeafCtx)]
  [pi : bs.CompilerBackendProgramIndex]
  [seq : (& c ir.CompilerIrBlockSeq)]
  [from-lbl : i64]
  [dst-bi : i64]) : bool
  (let
    [pcnt : i64 (array-ref ctx.blk-phi-end dst-bi)]
    (when (<= pcnt 0) (return true))
    (match (& (array-ref seq.slots dst-bi))
      [(Block _ dinstrs)
        (for [k (it.range 0 pcnt)]
          (match (& (array-ref dinstrs.slots k))
            [(Phi dst inputs ty)
              (let
                [dr : i64 (array-ref ctx.regs dst)]
                [t : i64 (ty-of ctx.bases pi ty true)]
                (when (or (reg-skip? dr) (!= (bit-and t 128) 0)) (continue))
                (let
                  [found : i64 -1]
                  (for [m
                    (it.range 0 (ir.compiler-ir-phi-input-seq-count inputs))]
                    (when
                      (=
                        (array-ref inputs.slots (+ (cast inputs.start : i64) m)).label
                        from-lbl)
                      (set! found m)
                      (break)))
                  (when (< found 0) (return false))
                  (when
                    (grp? (array-ref ctx.tys dst))
                    (match (&
                      (array-ref
                        inputs.slots
                        (+ (cast inputs.start : i64) found)).value)
                      [(Var sid)
                        (for [k (it.range 0 2)]
                          (unless
                            (par-add-gword!
                              pm
                              ctx
                              (gdk ctx dst)
                              (gdv ctx dst k)
                              sid
                              k)
                            (return false)))]
                      [_ (return false)])
                    (continue))
                  (unless
                    (par-add-val!
                      pm
                      ctx
                      (cond
                        [(gp-reg? dr) 0]
                        [(xmm-reg? dr) 2]
                        [(and (ty-f? t) (= (ty-w t) 4)) 3]
                        [else 1])
                      (cond
                        [(gp-reg? dr) dr]
                        [(xmm-reg? dr) (xmm-idx dr)]
                        [else (array-ref ctx.slots dst)])
                      t
                      (resolve-val
                        ctx
                        (&
                          (array-ref
                            inputs.slots
                            (+ (cast inputs.start : i64) found)).value)))
                    (return false))))]
            [_ unit]))
        true])))

(define (emit-phi-edge!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& c LeafCtx)]
  [pi : bs.CompilerBackendProgramIndex]
  [seq : (& c ir.CompilerIrBlockSeq)]
  [from-lbl : i64]
  [dst-bi : i64]) : bool
  (let
    [n : i64 (array-ref ctx.blk-phi-end dst-bi)]
    (when (= n 0) (return true))
    (let
      [pm : ParMoves (par-new (* n 2))]
      (and
        (collect-phi-moves! (&mut pm) ctx pi seq from-lbl dst-bi)
        (par-flush! b ctx pi (&mut pm) (ctx-free-mask ctx))))))

;; Whether the edge from block `from-lbl` leaves its region for a return that
;; other code runs without this frame: the edge makes its own copy.
(define (crosses?
  [ctx : (& LeafCtx)]
  [seq : (& ir.CompilerIrBlockSeq)]
  [from-lbl : i64]
  [bi : i64]) : bool
  (and
    (> (array-length ctx.wr.group) 0)
    (ret-blk? ctx seq bi)
    (!=
      (array-ref ctx.wr.group bi)
      (array-ref ctx.wr.group (lbl-blk ctx from-lbl)))))

;; Whether the edge into `dst-bi` needs any code. A coalesced edge emits
;; nothing, so its branch goes straight to the block instead of through a
;; trampoline that would only `jmp` there.
(define (phi-edge-moves?
  [ctx : (& c LeafCtx)]
  [pi : bs.CompilerBackendProgramIndex]
  [seq : (& c ir.CompilerIrBlockSeq)]
  [from-lbl : i64]
  [dst-bi : i64]) : bool
  (when (crosses? ctx seq from-lbl dst-bi) (return true))
  (when
    (and (= dst-bi ctx.hoist-loop) (!= from-lbl (blk-label seq dst-bi)))
    (return true))
  (when (<= (array-ref ctx.blk-phi-end dst-bi) 0) (return false))
  (let
    [pm : ParMoves (par-new (* 2 (array-ref ctx.blk-phi-end dst-bi)))]
    (when
      (or
        (not (collect-phi-moves! (&mut pm) ctx pi seq from-lbl dst-bi))
        (> pm.ccnt 0))
      (return true))
    (for [i (it.range 0 pm.lcnt)]
      (let
        [k : i64 (* i 4)]
        (unless
          (loc-same?
            (array-ref pm.loc k)
            (array-ref pm.loc (+ k 1))
            (array-ref pm.loc (+ k 2))
            (array-ref pm.loc (+ k 3)))
          (return true))))
    false))

(define (emit-return!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& c LeafCtx)]
  [pi : bs.CompilerBackendProgramIndex]
  [seq : (& c ir.CompilerIrBlockSeq)]
  [bi : i64]
  [mv : (& c ir.CompilerIrMaybeValue)]) : bool
  (when
    (grp? ctx.ret-ty)
    (let
      [pm : ParMoves (par-new 2)]
      (match mv
        [(Some (Var sid))
          (unless
            (and
              (par-add-gregs! (&mut pm) ctx sid ctx.ret-ty)
              (par-flush! b ctx pi (&mut pm) (ctx-free-mask ctx)))
            (return false))]
        [_ (return false)])
      (emit-epilogue! b ctx)
      (br! b mo.mir-op-ret 0 0)
      (return true)))
  (when
    (ty-v? ctx.ret-ty)
    (match mv
      [(Some rv)
        (let
          [r : i64 (spmd-ret-reg ctx.ret-ty)]
          [x : i64 (vin-at! b ctx rv r)]
          [vz? : bool b.vzeroupper?]
          (when (< x 0) (return false))
          (vmove! b ctx.ret-ty r x)
          ;; The caller reads the upper half.
          (set! b.vzeroupper? false)
          (emit-epilogue! b ctx)
          (set! b.vzeroupper? vz?))]
      [(No) (return false)])
    (br! b mo.mir-op-ret 0 0)
    (return true))
  (when
    (ty-f? ctx.ret-ty)
    (match mv
      [(Some rv) (unless (load-fp! b ctx pi rv ctx.ret-ty 0) (return false))]
      [(No) (return false)])
    (emit-epilogue! b ctx)
    (br! b mo.mir-op-ret 0 0)
    (return true))
  (if (= (bit-and ctx.ret-ty 128) 0)
    (match mv
      [(Some rv)
        (match (resolve-val ctx rv)
          [(Var sid)
            (let
              [sr : i64 (array-ref ctx.regs sid)]
              (if (>= sr 0)
                (extend!
                  b
                  sr
                  r-rax
                  (pick (bit-phi? ctx seq bi sid) 24 ctx.ret-ty))
                (begin
                  (unless (load! b ctx pi rv ctx.ret-ty r-rax) (return false))
                  (extend! b r-rax r-rax ctx.ret-ty))))]
          [_ (unless (load! b ctx pi rv ctx.ret-ty r-rax) (return false))])]
      [(No) (return false)])
    (when ctx.main? (mov! b mo.mir-op-mov-ri 4 r-rax 0 0 0)))
  (emit-epilogue! b ctx)
  (br! b mo.mir-op-ret 0 0)
  true)

;; Block `bi` holds only Phis and a terminator, and Phi `v` among them takes only
;; 0 or 1: each edge sets its whole register (`mov $k`), so it is extended.
(define (bit-phi?
  [ctx : (& c LeafCtx)]
  [seq : (& c ir.CompilerIrBlockSeq)]
  [bi : i64]
  [v : i64]) : bool
  (when (< bi 0) (return false))
  (let
    [instrs (blk-instrs seq bi)]
    [pe : i64 (array-ref ctx.blk-phi-end bi)]
    (when (!= instrs.len (+ pe 1)) (return false))
    (for [i (it.range 0 pe)]
      (match (& (array-ref instrs.slots i))
        [(Phi d inputs _)
          (when
            (= d v)
            (for [k (it.range 0 (ir.compiler-ir-phi-input-seq-count inputs))]
              (match (const-val
                (&
                  (array-ref inputs.slots (+ (cast inputs.start : i64) k)).value))
                [(Some raw) (when (!= (bit-and raw -2) 0) (return false))]
                [(None) (return false)]))
            (return true))]
        [_ unit]))
    false))

;; The terminator of block `bi` when only Phis precede it.
(define (blk-only
  [seq : (& s ir.CompilerIrBlockSeq)]
  [ctx : (& LeafCtx)]
  [bi : i64]) : (& s ir.CompilerIrInstr)
  (let
    [instrs (blk-instrs seq bi)]
    [pe : i64 (array-ref ctx.blk-phi-end bi)]
    (& (array-ref instrs.slots (pick (= instrs.len (+ pe 1)) pe 0)))))

;; Block `bi` holds only a `jump` to block `to` after its Phis.
(define (jumps-to?
  [ctx : (& LeafCtx)]
  [seq : (& ir.CompilerIrBlockSeq)]
  [bi : i64]
  [to : i64]) : bool
  (and
    (= (blk-instrs seq bi).len (+ (array-ref ctx.blk-phi-end bi) 1))
    (match (blk-only seq ctx bi)
      [(Jump t) (= (lbl-blk ctx t) to)]
      [_ false])))

;; Block `bi` holds only a `Return` after its Phis. An edge into it that has
;; made its moves returns in place.
(define (ret-blk?
  [ctx : (& LeafCtx)]
  [seq : (& ir.CompilerIrBlockSeq)]
  [bi : i64]) : bool
  (and
    (= (blk-instrs seq bi).len (+ (array-ref ctx.blk-phi-end bi) 1))
    (match (blk-only seq ctx bi)
      [(Return _) true]
      [_ false])))

;; Follow empty jump-only blocks with no edge moves (or hoist loads), staying
;; within the same shrink-wrap group and never bypassing the wrap entry.
(define (thread-jump
  [ctx : (& c LeafCtx)]
  [pi : bs.CompilerBackendProgramIndex]
  [seq : (& c ir.CompilerIrBlockSeq)]
  [bi : i64]) : i64
  (let
    [at : i64 bi]
    [wrapped? : bool (> (array-length ctx.wr.group) 0)]
    (for [_ (it.range 0 seq.len)]
      (when
        (or
          (and wrapped? (= at ctx.wr.entry))
          (!= (blk-instrs seq at).len (+ (array-ref ctx.blk-phi-end at) 1)))
        (break))
      (match (blk-only seq ctx at)
        [(Jump t)
          (let
            [tb : i64 (lbl-blk ctx t)]
            (when
              (or
                (< tb 0)
                (= tb at)
                (and
                  wrapped?
                  (!= (array-ref ctx.wr.group tb) (array-ref ctx.wr.group at)))
                (phi-edge-moves? ctx pi seq (blk-label seq at) tb))
              (break))
            (set! at tb))]
        [_ (break)]))
    at))

;; Branch to block `bi` (not the fall-through), duplicating it in place when
;; it is a return-only block, as the legacy layout does. A block that only
;; jumps on, with no moves on that edge, is branched past, but for the wrap
;; entry: its prologue runs first.
(define (emit-jump-or-ret!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& c LeafCtx)]
  [pi : bs.CompilerBackendProgramIndex]
  [seq : (& c ir.CompilerIrBlockSeq)]
  [bi : i64]) : bool
  (let
    [at : i64 (thread-jump ctx pi seq bi)]
    (when
      (ret-blk? ctx seq at)
      (match (blk-only seq ctx at)
        [(Return mv) (return (emit-return! b ctx pi seq at mv))]
        [_ unit]))
    (br! b mo.mir-op-jmp 0 (blk-lbl ctx at))
    true))

;; Whether a non-terminator instruction in a duplicated target block is pure,
;; label-free and abort-free, so lowering it again preserves abort/SEH metadata.
(define (dup-instr-ok? [bases : i64] [ins : (& ir.CompilerIrInstr)]) : bool
  (match ins
    [(or (Mov _ _ _) (UnOp _ _ _ _) (Cast _ _ _ _) (Bitcast _ _ _ _)
         (Word _ _ _ _) (Pack _ _ _) (Select _) (Gep _ _ _ _) (Load _ _ _)
         (Store _ _ _) (StorePtr _ _ _) (StoreOwned _ _ _))
      true]
    [(BinOp _ op _ r _)
      (and
        (= (divmod-kind op) 0)
        (or
          (not (ir.compiler-ir-binop-shift? op))
          (match r
            [(I64 _) (not (const-shift-traps? bases ins))]
            [_ false])))]
    [_ false]))

;; Whether block `t`, which an edge from block `bi` enters, is small enough
;; to lower again in the edge's place (the legacy layout's tail duplication):
;; after its Phis, at most two pure non-aborting instructions, then its jump,
;; branch or return. A copy branches nowhere a head block (`head-edges!`)
;; needs, and keeps to its frame.
(define (dup-block?
  [ctx : (& c LeafCtx)]
  [pi : bs.CompilerBackendProgramIndex]
  [seq : (& c ir.CompilerIrBlockSeq)]
  [bi : i64]
  [t : i64]) : bool
  (when
    (or
      ctx.crypto?
      (< t 0)
      (= t bi)
      (= t ctx.hoist-loop)
      (and
        (> (array-length ctx.wr.group) 0)
        (or
          (= t ctx.wr.entry)
          (!= (array-ref ctx.wr.group t) (array-ref ctx.wr.group bi)))))
    (return false))
  (let
    [ins (blk-instrs seq t)]
    [pe : i64 (array-ref ctx.blk-phi-end t)]
    [tl : i64 (blk-label seq t)]
    [end : i64 (- ins.len 1)]
    [k : i64
      (+
        pe
        (if (and
          (< pe end)
          (match (& (array-ref ins.slots pe))
            [(Mov _ _ _) true]
            [_ false]))
          1
          0))]
    [latch2? : bool
      (and
        (not ctx.cold?)
        (= (- end k) 2)
        (match (& (array-ref ins.slots end))
          [(or (Branch _ _ _) (TotalEnumBranch _ _ _)) true]
          [_ false])
        (match (& (array-ref ins.slots k))
          [(Gep _ _ _ _) true]
          [(BinOp _ op _ _ _)
            (match op
              [(or (Add) (Sub)) true]
              [_ false])]
          [_ false])
        (match (& (array-ref ins.slots (+ k 1)))
          [(BinOp _ op _ _ _) (ir.compiler-ir-binop-compare? (& op))]
          [_ false]))]
    (when (or (< end pe) (and (> (- end k) 1) (not latch2?))) (return false))
    (when
      (and
        (= pe 0)
        (not
          (bs.compiler-backend-state-scalar-registers-enabled? pi.backend-state)))
      (return false))
    (when
      (= (- end k) 1)
      (if (> pe 0)
        (unless
          (dup-instr-ok? ctx.bases (& (array-ref ins.slots k)))
          (return false))
        (match (& (array-ref ins.slots k))
          [(BinOp _ op _ _ _)
            (unless
              (or
                (ir.compiler-ir-binop-compare? (& op))
                (match op
                  [(or (Add) (Sub)) true]
                  [_ false]))
              (return false))]
          [_ (return false)])))
    (match (& (array-ref ins.slots end))
      [(Jump _) true]
      [(Return _) (> pe 0)]
      [(or (Branch _ tt ft) (TotalEnumBranch _ tt ft))
        (let
          [tb : i64 (lbl-blk ctx tt)]
          [fb : i64 (lbl-blk ctx ft)]
          (and
            (>= tb 0)
            (>= fb 0)
            (!= tb t)
            (!= fb t)
            (< (head-edge ctx tl tb) 0)
            (< (head-edge ctx tl fb) 0)))]
      [_ false])))

;; The IR block that the `jmp` ending MIR block code from `start` on enters
;; from block `bi` (at layout position `cur-p`, or -1 for a trampoline), when
;; it lowers again in the jump's place (`dup-block?`). Else -1.
(define (dup-target
  [ctx : (& c LeafCtx)]
  [pi : bs.CompilerBackendProgramIndex]
  [seq : (& c ir.CompilerIrBlockSeq)]
  [b : (& mo.MirFnBuilder)]
  [start : i64]
  [cur-p : i64]
  [bi : i64]) : i64
  (when (<= b.instrs.len start) (return -1))
  (let
    [last : mo.MirInstr (array-ref b.instrs.slots (- b.instrs.len 1))]
    [p : i64 (- last.imm ctx.boff)]
    [t : i64
      (if (and
        (= (cast last.op : i64) mo.mir-op-jmp)
        (> p 0)
        (< p (array-length ctx.order)))
        (array-ref ctx.order p)
        -1)]
    (when
      (or
        (< t 0)
        (= t bi)
        ;; Past only blocks that jump on to it, the `jmp` lands (encoder).
        (and
          (>= cur-p 0)
          (> p cur-p)
          (all? [q (it.range (+ cur-p 1) p)]
            (let
              [o : i64 (array-ref ctx.order q)]
              (and
                (>= o 0)
                (= (blk-instrs seq o).len (+ (array-ref ctx.blk-phi-end o) 1))
                (match (blk-only seq ctx o)
                  [(Jump u)
                    (let
                      [ub : i64 (lbl-blk ctx u)]
                      (and
                        (>= ub 0)
                        (> (array-ref ctx.pos ub) q)
                        (<= (array-ref ctx.pos ub) p)
                        (not (phi-edge-moves? ctx pi seq (blk-label seq o) ub))))]
                  [_ false]))))))
      (return -1))
    (unless (dup-block? ctx pi seq bi t) (return -1))
    ;; Trampolines (including a second copy) follow sunk-tail pruning. A
    ;; copied branch can thread past its old fallthrough to a return that
    ;; was never emitted. Keep the jump if either return has no block label.
    (when
      (< cur-p 0)
      (let
        [ins (blk-instrs seq t)]
        (match (& (array-ref ins.slots (- ins.len 1)))
          [(or (Branch _ tt ft) (TotalEnumBranch _ tt ft))
            (for [l (array tt ft)]
              (let
                [at : i64 (thread-jump ctx pi seq (lbl-blk ctx l))]
                [m : i64 (blk-lbl ctx at)]
                (when
                  (and
                    (ret-blk? ctx seq at)
                    (or
                      (>= m b.block-labels.len)
                      (= (array-ref b.block-labels.slots m) 0)))
                  (return -1))))]
          [_ unit])))
    t))

(define (emit-hoist-loads! [b : (&mut mo.MirFnBuilder)] [ctx : (& LeafCtx)]) : unit
  (for [hi (it.range 0 ctx.hoist-cnt)]
    (mov!
      b
      mo.mir-op-mov-ri
      8
      (array-ref ctx.hoist-regs hi)
      0
      0
      (array-ref ctx.hoist-vals hi))))

;; The edge into block `bi`: its moves, then a jump unless MIR block `nxt` is it.
(define (emit-edge!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& c LeafCtx)]
  [pi : bs.CompilerBackendProgramIndex]
  [seq : (& c ir.CompilerIrBlockSeq)]
  [from-lbl : i64]
  [bi : i64]
  [nxt : i64]) : bool
  (and
    (emit-phi-edge! b ctx pi seq from-lbl bi)
    (begin
      (when
        (and (= bi ctx.hoist-loop) (!= from-lbl (blk-label seq bi)))
        (emit-hoist-loads! b ctx))
      (or
        (and (= (blk-lbl ctx bi) nxt) (not (crosses? ctx seq from-lbl bi)))
        (emit-jump-or-ret! b ctx pi seq bi)))))

;; A block at the end of the function for the edge into `bi`.
(define (edge-tramp!
  [ctx : (& LeafCtx)]
  [tramps : (&mut phi_tramps.Vec)]
  [from-lbl : i64]
  [bi : i64]) : i64
  (let
    [tid : i64 (+ (+ (array-length ctx.order) ctx.boff) tramps.len)]
    (phi_tramps.push-ref! tramps (PhiTramp from-lbl bi tid false 0 0))
    tid))

;; The MIR block `head-edges!` lays out just before block `bi` for the edge
;; from the block labeled `from-lbl`, or -1.
(define (head-edge [ctx : (& LeafCtx)] [from-lbl : i64] [bi : i64]) : i64
  (let
    [g : i64 (- (array-ref ctx.pos bi) 1)]
    (if (and (>= g 0) (= (array-ref ctx.order g) (- -1 from-lbl)))
      (+ g ctx.boff)
      -1)))

;; A duplicated test of a literal Phi can put a whole exit path between
;; successive loop blocks. Keep the next arm on fallthrough and duplicate
;; the test after the moves in the trampoline instead. Keep debug moves
;; with their source row and frameless moves out of the framed trampolines.
(define (inline-phi-target?
  [ctx : (& c LeafCtx)]
  [pi : bs.CompilerBackendProgramIndex]
  [seq : (& c ir.CompilerIrBlockSeq)]
  [bi : i64]
  [t : i64]) : bool
  (and
    (dup-block? ctx pi seq bi t)
    (or
      ctx.cold?
      (bs.compiler-backend-state-debug-info? pi.backend-state)
      (bs.compiler-backend-state-optimize-for-size? pi.backend-state)
      (and (> (array-length ctx.wr.group) 0) (= (array-ref ctx.wr.group bi) 0))
      (not
        (match (blk-only seq ctx t)
          [(Branch (Var v) _ _) (bit-phi? ctx seq t v)]
          [_ false])))))

(define (emit-phi-br!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& c LeafCtx)]
  [pi : bs.CompilerBackendProgramIndex]
  [seq : (& c ir.CompilerIrBlockSeq)]
  [tramps : (&mut phi_tramps.Vec)]
  [from-lbl : i64]
  [cc : i64]
  [tb : i64]
  [fb : i64]
  [cur : i64]) : bool
  (let
    ;; An edge with a head block branches there, as to a block without moves.
    [ht : i64 (head-edge ctx from-lbl tb)]
    [hf : i64 (head-edge ctx from-lbl fb)]
    [tp? : bool (and (< ht 0) (phi-edge-moves? ctx pi seq from-lbl tb))]
    [fp? : bool (and (< hf 0) (phi-edge-moves? ctx pi seq from-lbl fb))]
    [nxt : i64 (+ cur 1)]
    [tb2 : i64
      (if (and (< ht 0) (not tp?))
        (let
          [nt : i64 (thread-jump ctx pi seq tb)]
          (if (and
            (or (!= (blk-lbl ctx tb) nxt) (and fp? (<= (blk-lbl ctx nt) cur)))
            (not (crosses? ctx seq from-lbl nt))
            (or (not fp?) (!= nt fb)))
            nt
            tb))
        tb)]
    [fb2 : i64
      (if (and (< hf 0) (not fp?))
        (let
          [nf : i64 (thread-jump ctx pi seq fb)]
          (if (and
            (or (!= (blk-lbl ctx fb) nxt) (and tp? (<= (blk-lbl ctx nf) cur)))
            (not (crosses? ctx seq from-lbl nf))
            (or (not tp?) (!= nf tb2)))
            nf
            fb))
        fb)]
    [tb : i64 tb2]
    [fb : i64 fb2]
    [mtb : i64 (pick (>= ht 0) ht (blk-lbl ctx tb))]
    [mfb : i64 (pick (>= hf 0) hf (blk-lbl ctx fb))]
    (cond
      [(and (not tp?) (not fp?) (!= mtb nxt) (!= mfb nxt) (!= tb fb) (< hf 0))
        (if (or (ret-blk? ctx seq tb) (and (<= mfb cur) (> mtb cur)))
          (begin
            (br! b mo.mir-op-jcc (bit-xor cc 1) mfb)
            (emit-jump-or-ret! b ctx pi seq tb))
          (begin
            (br! b mo.mir-op-jcc cc mtb)
            (emit-jump-or-ret! b ctx pi seq fb)))]
      [(and (not tp?) (not fp?))
        (emit-br! b cc mtb mfb cur)
        true]
      [(= tb fb) (emit-edge! b ctx pi seq from-lbl tb nxt)]
      ;; A next arm that only jumps on into the other's block keeps that
      ;; arm's moves in line, landing there, as does an arm whose block a
      ;; copy replaces the jump into (`inline-phi-target?`).
      [(and
        tp?
        (not fp?)
        (= mfb nxt)
        (not (jumps-to? ctx seq fb tb))
        (not (inline-phi-target? ctx pi seq (lbl-blk ctx from-lbl) tb)))
        (br! b mo.mir-op-jcc cc (edge-tramp! ctx tramps from-lbl tb))
        true]
      [(and tp? (not fp?))
        (br! b mo.mir-op-jcc (bit-xor cc 1) mfb)
        (emit-edge! b ctx pi seq from-lbl tb nxt)]
      [(and
        (not tp?)
        fp?
        (= mtb nxt)
        (not (jumps-to? ctx seq tb fb))
        (not (inline-phi-target? ctx pi seq (lbl-blk ctx from-lbl) fb)))
        (br!
          b
          mo.mir-op-jcc
          (bit-xor cc 1)
          (edge-tramp! ctx tramps from-lbl fb))
        true]
      [(and (not tp?) fp?)
        (br! b mo.mir-op-jcc cc mtb)
        (emit-edge! b ctx pi seq from-lbl fb nxt)]
      [(= mtb nxt)
        (br!
          b
          mo.mir-op-jcc
          (bit-xor cc 1)
          (edge-tramp! ctx tramps from-lbl fb))
        (emit-edge! b ctx pi seq from-lbl tb nxt)]
      [else
        (br! b mo.mir-op-jcc cc (edge-tramp! ctx tramps from-lbl tb))
        (emit-edge! b ctx pi seq from-lbl fb nxt)])))

;; Flags for comparing the result to zero. Only ZF and SF describe it
;; independently of overflow: signed < and >= need S and NS, not L and GE.
;; alu-rm also encodes imul, whose ZF and SF are undefined.
(define (result-zero-cc [ins : (& mo.MirInstr)] [cc : i64]) : i64
  (let
    [op : i64 (cast ins.op : i64)]
    (unless
      (or
        (= op mo.mir-op-inc)
        (= op mo.mir-op-dec)
        (and
          (or
            (= op mo.mir-op-alu-rr)
            (= op mo.mir-op-alu-rm)
            (= op mo.mir-op-alu-rm-sym)
            (= op mo.mir-op-alu-ri))
          (<= (cast ins.cc : i64) mo.mir-alu-xor)))
      (return -1))
    (match cc
      [4 4]
      [5 5]
      [12 8]
      [13 9]
      [_ -1])))

;; A duplicated successor can start with a compare of a phi, even though
;; its producer is the very last MIR instruction. Every block (including
;; empty blocks and edge trampolines) starts afresh. Local labels are
;; instructions and cannot be producers.
(define (last-zero-cc [b : (& mo.MirFnBuilder)] [r : i64] [w : i64] [cc : i64]) : i64
  (when
    (or
      (= r r-rsp)
      (>= r 16)
      (= b.block-starts.len 0)
      (<=
        b.instrs.len
        (array-ref b.block-starts.slots (- b.block-starts.len 1))))
    (return -1))
  (let
    [ins (& (array-ref b.instrs.slots (- b.instrs.len 1)))]
    (unless
      (and (= (cast ins.dst : i64) r) (= (cast ins.width : i64) w))
      (return -1))
    ;; NEG encodes at 64 bits only. Reuse its ZF, but keep the fusible
    ;; TEST + signed branch for sign comparisons.
    (if (= (cast ins.op : i64) mo.mir-op-neg)
      (pick (and (= w 8) (or (= cc 4) (= cc 5))) cc -1)
      (result-zero-cc ins cc))))

(defenum FlagSink
  (ToBool i64)
  (ToBranch i64 i64)
  (ToSelect i64 i64 i64 SelectArms))

(defenum ScalarOp
  (ReadMem i64)
  (WriteMem ir.CompilerIrValue i64 i64)
  (ScaleGep i64 i64 i64 i64 i64 i64)
  (UpdateMem i64 i64 i64 i64 MirAddr i64)
  (AluMem i64 i64 i64 MirAddr ir.CompilerIrValue)
  (ConvertMem i64)
  (CheckLength i64)
  (Compare i64 i64 i64 i64 ir.CompilerIrValue ir.CompilerIrValue)
  (FloatCompare ir.CompilerIrValue ir.CompilerIrValue)
  (FloatMinMax i64 i64 i64 ir.CompilerIrValue ir.CompilerIrValue)
  (FloatSelect
    i64
    i64
    i64
    i64
    ir.CompilerIrValue
    ir.CompilerIrValue
    ir.CompilerIrValue
    ir.CompilerIrValue))

(defstruct ScalarGroup
  (first i64)
  (end i64)
  (t i64)
  (addr MirAddr)
  (symbol ir.CompilerIrValue)
  (pre i64)
  (ipre i64)
  (fixed i64)
  (scratch i64)
  (save i64)
  (op ScalarOp)
  (cc i64)
  (sink FlagSink))

(define (scalar-group [ii : i64]) : ScalarGroup
  (ScalarGroup
    ii
    (+ ii 1)
    0
    (no-addr)
    (ir.CompilerIrValue.Unit)
    no-slot
    no-slot
    0
    0
    0
    (ScalarOp.ReadMem -1)
    -1
    (FlagSink.ToBool -1)))

(define (need-gp! [g : (&mut ScalarGroup)] [n : i64]) : unit
  (when (> n g.scratch) (set! g.scratch n)))

(define (planned-pointee
  [ctx : (& c LeafCtx)]
  [pi : bs.CompilerBackendProgramIndex]
  [p : (& c ir.CompilerIrValue)]) : MirAddr
  (match (resolve-val ctx p)
    [(GlobalAddr id)
      (if (extern-got-global? pi id)
        (no-addr)
        (MirAddr true (import-global? pi id) mo.mir-rip-reg no-reg 0 0))]
    [(String id)
      (if (= (str.string-length (& (ir.compiler-ir-payload-text id))) 0)
        (no-addr)
        (MirAddr true false mo.mir-rip-reg no-reg 0 0))]
    [(or (StrDesc _) (Bytes _) (Function _))
      (MirAddr true false mo.mir-rip-reg no-reg 0 0)]
    [_ (var-addr ctx p)]))

(define (bind-addr!
  [b : (&mut mo.MirFnBuilder)]
  [pi : bs.CompilerBackendProgramIndex]
  [a : (& MirAddr)]
  [sym : (& ir.CompilerIrValue)]) : MirAddr
  (when
    (or (!= a.base mo.mir-rip-reg) (!= (shr a.disp 32) 0))
    (return (MirAddr a.ok a.extern? a.base a.idx a.scale a.disp)))
  (let
    [sid : i64
      (match sym
        [(GlobalAddr id) (global-sym! b pi id)]
        [_ (mo.mir-fn-builder-intern-sym! b (& (lit-sym pi sym)))])]
    (MirAddr
      true
      a.extern?
      a.base
      a.idx
      a.scale
      (bit-or a.disp (shl (+ sid 1) 32)))))

(define (compare-memory!
  [g : (&mut ScalarGroup)]
  [ctx : (& LeafCtx)]
  [pi : bs.CompilerBackendProgramIndex]
  [v : (& ir.CompilerIrValue)]) : bool
  (match v
    [(Var id)
      (let
        [r : i64 (array-ref ctx.regs id)]
        (cond
          [(= r reg-spill)
            (set! g.addr (rsp-addr (array-ref ctx.slots id)))
            true]
          [(= r reg-remat-load)
            (let
              [cell : i64 (array-ref ctx.remat-loads id)]
              (when
                (or
                  (bs.compiler-backend-inline-aggregate-global?
                    pi.backend-state
                    cell)
                  (extern-got-global? pi cell))
                (return false))
              (set! g.symbol (ir.CompilerIrValue.GlobalAddr cell))
              (set!
                g.addr
                (MirAddr
                  true
                  (import-global? pi cell)
                  mo.mir-rip-reg
                  no-reg
                  0
                  0))
              true)]
          [else false]))]
    [_ false]))

(define (compare-form!
  [g : (&mut ScalarGroup)]
  [op : i64]
  [l : i64]
  [r : i64]
  [imm : i64]) : bool
  (set!
    g.op
    (ScalarOp.Compare
      op
      l
      r
      imm
      (ir.CompilerIrValue.Unit)
      (ir.CompilerIrValue.Unit)))
  true)

(define (gp-input? [ctx : (& LeafCtx)] [v : (& ir.CompilerIrValue)]) : bool
  (match v
    [(Var id)
      (let
        [r : i64 (array-ref ctx.regs id)]
        (or (gp-reg? r) (= r reg-spill) (= r reg-remat-load) (deferred? ctx id)))]
    [(F64 _) false]
    [_ (remat-word? v)]))

(define (fp-input?
  [ctx : (& LeafCtx)]
  [pi : bs.CompilerBackendProgramIndex]
  [v : (& ir.CompilerIrValue)]) : bool
  (match v
    [(Var id)
      (let
        [r : i64 (array-ref ctx.regs id)]
        (or
          (gp-reg? r)
          (xmm-reg? r)
          (= r reg-spill)
          (and
            (= r reg-remat-load)
            (let
              [cell : i64 (array-ref ctx.remat-loads id)]
              (not
                (or
                  (bs.compiler-backend-inline-aggregate-global?
                    pi.backend-state
                    cell)
                  (extern-got-global? pi cell)))))))]
    [(or (I64 _) (F64 _)) true]
    [_ false]))

(define (plan-compare!
  [g : (&mut ScalarGroup)]
  [b : (& mo.MirFnBuilder)]
  [ctx : (& c LeafCtx)]
  [pi : bs.CompilerBackendProgramIndex]
  [op : (& ir.CompilerIrBinOp)]
  [rl : (& c ir.CompilerIrValue)]
  [rr : (& c ir.CompilerIrValue)]
  [t : i64]) : bool
  (let
    [bt? : bool
      (match op
        [(or (BitTestEq) (BitTestNe)) true]
        [_ false])]
    [l (resolve-val ctx rl)]
    [r (resolve-val ctx rr)]
    [left : i64 (var-home ctx l)]
    [right : i64 (var-home ctx r)]
    [swap? : bool (and (< left 0) (>= right 0))]
    [lhs
      (if swap?
        r
        l)]
    [rhs
      (if swap?
        l
        r)]
    [lr : i64 (pick swap? right left)]
    [rrg : i64 (pick swap? left right)]
    [w : i64 (ty-w t)]
    [cc : i64 (cmp-cc op (ty-u? t))]
    [rr-op : i64 (pick bt? mo.mir-op-test-rr mo.mir-op-cmp-rr)]
    (when (< cc 0) (return false))
    (set! g.t t)
    (set!
      g.cc
      (if (and swap? (not bt?))
        (swap-cc cc)
        cc))
    (when (and (>= lr 0) (>= rrg 0)) (return (compare-form! g rr-op lr rrg 0)))
    (when
      (< lr 0)
      (match (const-val rhs)
        [(Some raw)
          (let
            [imm : i64 (mask-w raw w)]
            (when
              (and
                (not bt?)
                (or (< w 8) (imm32? imm))
                (not (and ctx.crypto? (not ctx.o2?) (= imm 0) (ty-u? t)))
                (compare-memory! g ctx pi lhs))
              (return (compare-form! g mo.mir-op-cmp-mi 0 0 imm))))]
        [_ unit])
      (unless (gp-input? ctx lhs) (return false))
      (when
        (and
          ctx.crypto?
          (match (const-val lhs)
            [(Some _) true]
            [_ false]))
        (set! g.fixed (shl 1 r-r9)))
      (need-gp! g 1))
    (when
      (and (not bt?) (compare-memory! g ctx pi rhs))
      (unless ctx.crypto? (set! g.cc (swap-cc g.cc)))
      (set!
        g.op
        (ScalarOp.Compare
          mo.mir-op-cmp-mr
          lr
          (pick ctx.crypto? 1 0)
          0
          (deref lhs)
          (ir.CompilerIrValue.Unit)))
      (return true))
    (match (const-val rhs)
      [(Some raw)
        (let
          [imm : i64 (mask-w raw w)]
          (when
            (and (not bt?) (= imm 0))
            (when
              (and
                (>= lr 0)
                (not ctx.no-fuse?)
                (bs.compiler-backend-state-scalar-registers-enabled?
                  pi.backend-state))
              (let
                [fc : i64 (last-zero-cc b lr w g.cc)]
                (when
                  (>= fc 0)
                  (set! g.cc fc)
                  (return (compare-form! g -1 0 0 0)))))
            (set!
              g.op
              (ScalarOp.Compare
                mo.mir-op-test-rr
                lr
                no-reg
                0
                (deref lhs)
                (ir.CompilerIrValue.Unit)))
            (return true))
          (when
            (or (< w 8) (imm32? imm))
            (set!
              g.op
              (ScalarOp.Compare
                (pick bt? mo.mir-op-test-ri mo.mir-op-cmp-ri)
                lr
                0
                imm
                (deref lhs)
                (ir.CompilerIrValue.Unit)))
            (return true))
          (when
            (and
              (not ctx.crypto?)
              (not bt?)
              (or (< lr 0) (< lr 16))
              (!=
                (bs.compiler-backend-state-mir-data-sink-address
                  pi.backend-state)
                0)
              (< b.syms.len 0x7ffffffd))
            (set! g.cc (swap-cc g.cc))
            (set!
              g.op
              (ScalarOp.Compare
                mo.mir-op-cmp-mr
                lr
                0
                imm
                (deref lhs)
                (ir.CompilerIrValue.Unit)))
            (return true)))]
      [_ unit])
    (unless (gp-input? ctx rhs) (return false))
    (need-gp! g (pick (< lr 0) 2 1))
    (set! g.op (ScalarOp.Compare rr-op lr -1 0 (deref lhs) (deref rhs)))
    true))

(define (emit-compare!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& c LeafCtx)]
  [pi : bs.CompilerBackendProgramIndex]
  [g : (& ScalarGroup)]
  [a : MirAddr]) : unit
  (match (& g.op)
    [(Compare op left right imm lhs rhs)
      (when (< op 0) (return unit))
      (let
        [w : i64 (ty-w g.t)]
        [lr : i64 (pick (>= left 0) left ctx.s1)]
        [rr : i64 right]
        (when
          (< left 0)
          (when (!= (bit-and g.fixed (shl 1 r-r9)) 0) (set! lr r-r9))
          (unless (load! b ctx pi lhs g.t lr) (io.panic "invalid compare lhs")))
        (cond
          [(= op mo.mir-op-cmp-mi) (cmp-mem-imm! b w a imm)]
          [(= op mo.mir-op-cmp-mr)
            (cond
              [(not a.ok)
                (cmp-mr! b w lr (sym-id-addr (wide-lit-sym! b pi imm) false))]
              [(= rr 1)
                (mo.mir-fn-builder-push-instr!
                  b
                  op
                  w
                  1
                  lr
                  a.base
                  no-reg
                  0
                  0
                  a.disp)]
              [else (cmp-mr! b w lr a)])]
          [else
            (when (= rr no-reg) (set! rr lr))
            (when
              (< rr 0)
              (set! rr (pick (= lr ctx.s1) ctx.s2 ctx.s1))
              (unless
                (load! b ctx pi rhs g.t rr)
                (io.panic "invalid compare rhs")))
            (cmp! b op w lr rr imm)]))]
    [_ unit]))

(define (emit-cmp!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& c LeafCtx)]
  [pi : bs.CompilerBackendProgramIndex]
  [op : (& ir.CompilerIrBinOp)]
  [rl : (& c ir.CompilerIrValue)]
  [rr : (& c ir.CompilerIrValue)]
  [t : i64]) : i64
  (let
    [g : ScalarGroup (scalar-group 0)]
    (unless (plan-compare! (&mut g) b ctx pi op rl rr t) (return -1))
    (when
      (or (and (> g.scratch 0) (< ctx.s1 0)) (and (> g.scratch 1) (< ctx.s2 0)))
      (return -1))
    (when
      (and (!= g.fixed 0) (= (bit-and g.fixed (ctx-free-mask ctx)) 0))
      (set! g.fixed 0))
    (emit-compare! b ctx pi (& g) (bind-addr! b pi (& g.addr) (& g.symbol)))
    g.cc))

;; Whether resolved values `x` and `y` are one var or one constant at width `w`.
(define (same-val?
  [x : (& ir.CompilerIrValue)]
  [y : (& ir.CompilerIrValue)]
  [w : i64]) : bool
  (match x
    [(Var a)
      (match y
        [(Var c) (= a c)]
        [_ false])]
    [_
      (match (const-val x)
        [(Some n)
          (match (const-val y)
            [(Some m) (= (mask-w n w) (mask-w m w))]
            [(None) false])]
        [(None) false])]))

;; The condition the flags already give compare `op rl rr` (at type `t`) at
;; `ii`, or -1. The last MIR instruction writes the register of `d`, the
;; previous IR instruction's result, at the compare's width. When it is that
;; `d = sub a, b` (`b`'s register or immediate), its flags are `cmp a, b`'s;
;; else `d ==/!= 0` reads the ZF and a signed `d < 0` or `d >= 0` the SF any
;; add, sub, logic op, inc or dec sets from its result.
(define (sub-flags-cc
  [b : (& mo.MirFnBuilder)]
  [ctx : (& c LeafCtx)]
  [ins : (& c ir.CompilerIrInstrSeq)]
  [ii : i64]
  [op : (& ir.CompilerIrBinOp)]
  [rl : (& c ir.CompilerIrValue)]
  [rr : (& c ir.CompilerIrValue)]
  [t : i64]) : i64
  (when (or (= ii 0) (= b.instrs.len 0)) (return -1))
  (match (& (array-ref ins.slots (- ii 1)))
    [(BinOp d pop pl pr _)
      (let
        [blk-start : i64
          (if (> b.block-starts.len 0)
            (array-ref b.block-starts.slots (- b.block-starts.len 1))
            0)]
        [w : i64 (ty-w t)]
        [dr : i64 (array-ref ctx.regs d)]
        [k : i64 (- b.instrs.len 1)]
        [res-reg : i64 dr]
        (when (or (deferred? ctx d) (< k blk-start)) (return -1))
        (when
          (match op
            [(or (Eq) (Ne) (Lt) (Le) (Gt) (Ge)) false]
            [_ true])
          (return -1))
        (cond
          [(>= dr 0) unit]
          [(= dr reg-spill)
            (let
              [st : mo.MirInstr (array-ref b.instrs.slots k)]
              (unless
                (and
                  (> k blk-start)
                  (= (cast st.op : i64) mo.mir-op-store-r)
                  (= (cast st.src1 : i64) r-rsp)
                  (= (cast st.dst : i64) no-reg)
                  (= st.imm (array-ref ctx.slots d))
                  (< (cast st.src2 : i64) 16))
                (return -1))
              (set! res-reg (cast st.src2 : i64))
              (-= k 1))]
          [else (return -1)])
        (while (> k blk-start)
          (let
            [mv : mo.MirInstr (array-ref b.instrs.slots k)]
            (if (and
              (= (cast mv.op : i64) mo.mir-op-mov-rr)
              (= (cast mv.dst : i64) res-reg)
              (= (cast mv.width : i64) w)
              (< (cast mv.src1 : i64) 16))
              (begin
                (set! res-reg (cast mv.src1 : i64))
                (-= k 1))
              (break))))
        (let
          [l : mo.MirInstr (array-ref b.instrs.slots k)]
          [lop : i64 (cast l.op : i64)]
          [lhs (resolve-val ctx rl)]
          [rhs (resolve-val ctx rr)]
          [cc : i64 (cmp-cc op (ty-u? t))]
          [dv : ir.CompilerIrValue (ir.CompilerIrValue.Var d)]
          [zero : ir.CompilerIrValue (ir.CompilerIrValue.I64 0)]
          (when
            (or (!= (cast l.dst : i64) res-reg) (!= (cast l.width : i64) w))
            (return -1))
          (when
            (and
              (match pop
                [(Sub) true]
                [_ false])
              (= (cast l.cc : i64) mo.mir-alu-sub)
              (cond
                [(= lop mo.mir-op-alu-rr)
                  (match (resolve-val ctx (& pr))
                    [(Var id) (= (array-ref ctx.regs id) (cast l.src1 : i64))]
                    [_ false])]
                [(= lop mo.mir-op-alu-rm)
                  (match (resolve-val ctx (& pr))
                    [(Var id)
                      (and
                        (= (array-ref ctx.regs id) reg-spill)
                        (= (cast l.src1 : i64) r-rsp)
                        (= (cast l.src2 : i64) no-reg)
                        (= l.imm (array-ref ctx.slots id)))]
                    [_ false])]
                [(= lop mo.mir-op-alu-ri)
                  (match (const-val (resolve-val ctx (& pr)))
                    [(Some n) (and (!= n 0) (= (mask-w n w) l.imm))]
                    [(None) false])]
                [else false]))
            (let
              [a (resolve-val ctx (& pl))]
              [c (resolve-val ctx (& pr))]
              (when (and (same-val? lhs a w) (same-val? rhs c w)) (return cc))
              (when
                (and (same-val? lhs c w) (same-val? rhs a w))
                (return (swap-cc cc)))))
          (cond
            [(and (same-val? lhs (& dv) w) (same-val? rhs (& zero) w))
              (result-zero-cc (& l) cc)]
            [(and (same-val? lhs (& zero) w) (same-val? rhs (& dv) w))
              (result-zero-cc (& l) (swap-cc cc))]
            [else -1])))]
    [_ -1]))

(define (cmp-op-ty
  [ctx : (& LeafCtx)]
  [pi : bs.CompilerBackendProgramIndex]
  [lhs : (& ir.CompilerIrValue)]
  [rhs : (& ir.CompilerIrValue)]
  [ty : (& ast.AstType)]) : i64
  (let
    [dir : i64 (cty ctx pi ty)]
    (when (not (ty-b? dir)) (return dir))
    (match lhs
      [(Var id)
        (when (!= (array-ref ctx.tys id) 0) (return (array-ref ctx.tys id)))]
      [_ unit])
    (match rhs
      [(Var id)
        (when (!= (array-ref ctx.tys id) 0) (return (array-ref ctx.tys id)))]
      [_ unit])
    (let
      [lt : i64
        (match lhs
          [(F64 _) ty-f64]
          [(Bool _) 65]
          [(Char _) 33]
          [_ 24])]
      [rt : i64
        (match rhs
          [(F64 _) ty-f64]
          [(Bool _) 65]
          [(Char _) 33]
          [_ 24])]
      (cond
        [(or (= lt 0) (= rt 0)) 0]
        [(or (ty-f? lt) (ty-f? rt)) (pick (ty-f? lt) lt rt)]
        [(or (ty-b? lt) (ty-b? rt)) 65]
        [(or (ty-u? lt) (ty-u? rt)) 33]
        [else 24]))))

;; Emit `ucomiss/ucomisd rhs, lhs` for scalar float comparison.
(define (emit-fp-cmp-flags!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& c LeafCtx)]
  [pi : bs.CompilerBackendProgramIndex]
  [lhs : (& c ir.CompilerIrValue)]
  [rhs : (& c ir.CompilerIrValue)]
  [ft : i64]) : bool
  (let
    [w : i64 (ty-w ft)]
    [lx : i64
      (match (resolve-val ctx lhs)
        [(Var lid)
          (let
            [lr : i64 (array-ref ctx.regs lid)]
            (if (xmm-reg? lr)
              (xmm-idx lr)
              -1))]
        [_ -1])]
    (when
      (< lx 0)
      (unless (load-fp! b ctx pi lhs ft 0) (return false))
      (set! lx 0))
    (let
      [rx : i64
        (match (resolve-val ctx rhs)
          [(Var rid)
            (let
              [rr : i64 (array-ref ctx.regs rid)]
              (if (xmm-reg? rr)
                (xmm-idx rr)
                -1))]
          [_ -1])]
      (when (>= rx 0) (fp-ins! b w mo.mir-fp-cmp lx rx 0 0 0 0) (return true)))
    (let
      [rm : MirAddr (fp-mem-operand! b ctx pi rhs w)]
      (when
        rm.ok
        (fp-ins! b w mo.mir-fp-cmp lx rm.base rm.idx rm.scale 1 rm.disp)
        (return true)))
    (let
      [sx : i64 (pick (= lx 0) 1 0)]
      (unless (load-fp! b ctx pi rhs ft sx) (return false))
      (fp-ins! b w mo.mir-fp-cmp lx sx 0 0 0 0)
      true)))

(define (emit-fp-equality!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& c LeafCtx)]
  [pi : bs.CompilerBackendProgramIndex]
  [seq : (& c ir.CompilerIrBlockSeq)]
  [tramps : (&mut phi_tramps.Vec)]
  [from-lbl : i64]
  [eq? : bool]
  [tb : i64]
  [fb : i64]
  [cur : i64]) : bool
  (let
    [nxt : i64 (+ cur 1)]
    (when (= tb fb) (return (emit-edge! b ctx pi seq from-lbl tb nxt)))
    (let
      [ht : i64 (head-edge ctx from-lbl tb)]
      [hf : i64 (head-edge ctx from-lbl fb)]
      [tp? : bool (and (< ht 0) (phi-edge-moves? ctx pi seq from-lbl tb))]
      [fp? : bool (and (< hf 0) (phi-edge-moves? ctx pi seq from-lbl fb))]
      [mtb : i64 (pick (>= ht 0) ht (blk-lbl ctx tb))]
      [mfb : i64 (pick (>= hf 0) hf (blk-lbl ctx fb))]
      (if eq?
        ;; Eq: NaN (PF=1) -> fb; ordered ZF=1 -> tb, ZF=0 -> fb.
        (cond
          [(and (not fp?) (= mfb nxt))
            (let
              [skip : i64 (mo.mir-fn-builder-new-label! b)]
              [t-tgt : i64
                (if tp?
                  (edge-tramp! ctx tramps from-lbl tb)
                  mtb)]
              (br! b mo.mir-op-jcc-local 10 skip)
              (br! b mo.mir-op-jcc 4 t-tgt)
              (br! b mo.mir-op-local 0 skip)
              true)]
          [(and (not tp?) (= mtb nxt))
            (let
              [f-tgt : i64
                (if fp?
                  (edge-tramp! ctx tramps from-lbl fb)
                  mfb)]
              (br! b mo.mir-op-jcc 10 f-tgt)
              (br! b mo.mir-op-jcc 5 f-tgt)
              true)]
          [else
            (let
              [t-tgt : i64
                (if tp?
                  (edge-tramp! ctx tramps from-lbl tb)
                  mtb)]
              [skip : i64 (mo.mir-fn-builder-new-label! b)]
              (br! b mo.mir-op-jcc-local 10 skip)
              (br! b mo.mir-op-jcc 4 t-tgt)
              (br! b mo.mir-op-local 0 skip)
              (emit-edge! b ctx pi seq from-lbl fb nxt))])
        ;; Ne: NaN (PF=1) -> tb; ordered ZF=0 -> tb, ZF=1 -> fb.
        (cond
          [(and (not tp?) (= mtb nxt))
            (let
              [skip : i64 (mo.mir-fn-builder-new-label! b)]
              [f-tgt : i64
                (if fp?
                  (edge-tramp! ctx tramps from-lbl fb)
                  mfb)]
              (br! b mo.mir-op-jcc-local 10 skip)
              (br! b mo.mir-op-jcc 4 f-tgt)
              (br! b mo.mir-op-local 0 skip)
              true)]
          [(and (not fp?) (= mfb nxt))
            (let
              [t-tgt : i64
                (if tp?
                  (edge-tramp! ctx tramps from-lbl tb)
                  mtb)]
              (br! b mo.mir-op-jcc 10 t-tgt)
              (br! b mo.mir-op-jcc 5 t-tgt)
              true)]
          [else
            (let
              [f-tgt : i64
                (if fp?
                  (edge-tramp! ctx tramps from-lbl fb)
                  mfb)]
              [skip : i64 (mo.mir-fn-builder-new-label! b)]
              (br! b mo.mir-op-jcc-local 10 skip)
              (br! b mo.mir-op-jcc 4 f-tgt)
              (br! b mo.mir-op-local 0 skip)
              (emit-edge! b ctx pi seq from-lbl tb nxt))])))))

;; Materialize bool result (0 or 1) of a scalar float compare into GP `dr`.
(define (emit-fp-cmp-bool!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& c LeafCtx)]
  [pi : bs.CompilerBackendProgramIndex]
  [op : (& ir.CompilerIrBinOp)]
  [lhs : (& c ir.CompilerIrValue)]
  [rhs : (& c ir.CompilerIrValue)]
  [ft : i64]
  [dr : i64]) : bool
  (match op
    [(or (Gt) (Ge) (Lt) (Le))
      (let
        [swap? : bool
          (match op
            [(or (Lt) (Le)) true]
            [_ false])]
        [cc : i64
          (match op
            [(or (Gt) (Lt)) 7]
            [_ 3])]
        (unless
          (emit-fp-cmp-flags!
            b
            ctx
            pi
            (if swap?
              rhs
              lhs)
            (if swap?
              lhs
              rhs)
            ft)
          (return false))
        (alu! b mo.mir-op-setcc 1 cc dr 0 0)
        (mov! b mo.mir-op-mov-zx 1 dr dr 0 0)
        true)]
    [(or (Eq) (Ne))
      (let
        [ne? : bool
          (match op
            [(Ne) true]
            [_ false])]
        [skip : i64 (mo.mir-fn-builder-new-label! b)]
        (mov! b mo.mir-op-mov-ri 4 dr 0 0 (pick ne? 1 0))
        (unless (emit-fp-cmp-flags! b ctx pi lhs rhs ft) (return false))
        (br! b mo.mir-op-jcc-local 10 skip)
        (alu! b mo.mir-op-setcc 1 (pick ne? 5 4) dr 0 0)
        (br! b mo.mir-op-local 0 skip)
        true)]
    [_ false]))

(define (fp-val-non-nan?
  [ctx : (& c LeafCtx)]
  [w : i64]
  [v : (& c ir.CompilerIrValue)]) : bool
  (match (resolve-val ctx v)
    [(F64 bits)
      (let
        [ty : ast.AstType
          (if (= w 4)
            (ast.AstType.F32)
            (ast.AstType.F64))]
        (bo.compiler-backend-float-bits-non-nan? (& ty) bits))]
    [(Var id)
      (if (= (array-ref ctx.regs id) reg-remat)
        (fp-val-non-nan? ctx w (& (array-ref ctx.remats id)))
        false)]
    [_ false]))

(define (fp-arith-kind [op : (& ir.CompilerIrBinOp)]) : i64
  (match op
    [(Add) 0]
    [(Sub) 1]
    [(Mul) 2]
    [(or (Div) (SafeDiv)) 3]
    [_ -1]))

;; Scalar float arithmetic (`Add`/`Sub`/`Mul`/`Div`/`SafeDiv`) into XMM `dx`.
(define (emit-fp-arith!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& c LeafCtx)]
  [pi : bs.CompilerBackendProgramIndex]
  [op : (& ir.CompilerIrBinOp)]
  [ft : i64]
  [dx : i64]
  [lhs : (& c ir.CompilerIrValue)]
  [rhs : (& c ir.CompilerIrValue)]) : bool
  (let
    [kind : i64 (fp-arith-kind op)]
    [w : i64 (ty-w ft)]
    [comm? : bool (or (= kind 0) (= kind 2))]
    [lx : i64
      (match (resolve-val ctx lhs)
        [(Var lid)
          (let
            [lr : i64 (array-ref ctx.regs lid)]
            (pick (xmm-reg? lr) (xmm-idx lr) -1))]
        [_ -1])]
    [rx : i64
      (match (resolve-val ctx rhs)
        [(Var rid)
          (let
            [rr : i64 (array-ref ctx.regs rid)]
            (pick (xmm-reg? rr) (xmm-idx rr) -1))]
        [_ -1])]
    (when (< kind 0) (return false))
    ;; Commutative op with rhs already in `dx`: swap so we avoid a copy only
    ;; when at least one operand is provably non-NaN (C278 IEEE LHS NaN order).
    (when
      (and
        comm?
        (= rx dx)
        (!= lx dx)
        (or (fp-val-non-nan? ctx w lhs) (fp-val-non-nan? ctx w rhs)))
      (return (emit-fp-arith! b ctx pi op ft dx rhs lhs)))
    ;; Non-commutative op where `dx == rx != lx`: compute in scratch XMM0/1
    ;; so we don't clobber rhs before reading it.
    (when
      (and (= rx dx) (!= lx dx))
      (let
        [tx : i64 (pick (= dx 0) 1 0)]
        (unless (load-fp! b ctx pi lhs ft tx) (return false))
        (fp-ins! b w mo.mir-fp-arith tx rx 0 0 kind 0)
        (fp-mov! b w dx tx)
        (return true)))
    (unless (load-fp! b ctx pi lhs ft dx) (return false))
    (when
      (>= rx 0)
      (fp-ins! b w mo.mir-fp-arith dx rx 0 0 kind 0)
      (return true))
    (let
      [rm : MirAddr (fp-mem-operand! b ctx pi rhs w)]
      (when
        rm.ok
        (fp-ins!
          b
          w
          mo.mir-fp-arith
          dx
          rm.base
          rm.idx
          rm.scale
          (+ kind 4)
          rm.disp)
        (return true)))
    (let
      [tx : i64 (pick (= dx 0) 1 0)]
      (unless (load-fp! b ctx pi rhs ft tx) (return false))
      (fp-ins! b w mo.mir-fp-arith dx tx 0 0 kind 0)
      true)))

;; The XMM register that is the home of scalar float `v`, or -1.
(define (fp-home [ctx : (& c LeafCtx)] [v : (& c ir.CompilerIrValue)]) : i64
  (match (resolve-val ctx v)
    [(Var id)
      (let
        [r : i64 (array-ref ctx.regs id)]
        (pick (xmm-reg? r) (xmm-idx r) -1))]
    [_ -1]))

;; The VEX multiply-add `row` on `dx` and `x`, its last operand `v` from a home, memory
;; or `tx`.
(define (fp-fma!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& c LeafCtx)]
  [pi : bs.CompilerBackendProgramIndex]
  [t : i64]
  [row : i64]
  [dx : i64]
  [x : i64]
  [v : (& c ir.CompilerIrValue)]
  [tx : i64]) : bool
  (let
    [vr : i64 (fp-home ctx v)]
    (when (>= vr 0) (vec-ins! b 16 row dx x vr 0) (return true))
    (let
      [m : MirAddr (fp-mem-operand! b ctx pi v (ty-w t))]
      (when m.ok (vec-mem! b 16 row dx x m) (return true)))
    (when (or (= tx dx) (= tx x)) (return false))
    (unless (load-fp! b ctx pi v t tx) (return false))
    (vec-ins! b 16 row dx x tx 0)
    true))

;; `x * y + z` with one rounding into XMM `dx`, which is %xmm0 or a home.
(define (emit-fp-mul-add!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& c LeafCtx)]
  [pi : bs.CompilerBackendProgramIndex]
  [t : i64]
  [dx : i64]
  [x : (& c ir.CompilerIrValue)]
  [y : (& c ir.CompilerIrValue)]
  [z : (& c ir.CompilerIrValue)]) : bool
  (let
    [xr : i64 (fp-home ctx x)]
    [yr : i64 (fp-home ctx y)]
    [single? : bool (= (ty-w t) 4)]
    ;; The factor in `dx` goes first, else one that has a register.
    (when
      (and (!= xr dx) (or (= yr dx) (and (< xr 0) (>= yr 0))))
      (return (emit-fp-mul-add! b ctx pi t dx y x z)))
    (cond
      ;; `dx = dx * y + z`
      [(= xr dx)
        (when (< yr 0) (unless (load-fp! b ctx pi y t 1) (return false)))
        (fp-fma!
          b
          ctx
          pi
          t
          (pick single? vf.vfmadd213ss vf.vfmadd213sd)
          dx
          (pick (>= yr 0) yr 1)
          z
          0)]
      ;; `dx = x * y + dx`
      [else
        (unless (load-fp! b ctx pi z t dx) (return false))
        (when (< xr 0) (unless (load-fp! b ctx pi x t 1) (return false)))
        (fp-fma!
          b
          ctx
          pi
          t
          (pick single? vf.vfmadd231ss vf.vfmadd231sd)
          dx
          (pick (>= xr 0) xr 1)
          y
          0)])))

;; Scalar float `Select`: branchless blend using `negq`/`cmpq $1` + `sbbq` +
;; `xor/and/xor` with XMM0/1 scratches (disjoint from regalloc homes XMM2..13),
;; or short branch if dst & both arms are non-register.
(define (emit-fp-sel!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& c LeafCtx)]
  [pi : bs.CompilerBackendProgramIndex]
  [dst : i64]
  [ft : i64]
  [mask : (& c ir.CompilerIrValue)]
  [on-true : (& c ir.CompilerIrValue)]
  [on-false : (& c ir.CompilerIrValue)]) : bool
  (let
    [w : i64 (ty-w ft)]
    [dr : i64 (array-ref ctx.regs dst)]
    [g : i64 ctx.s1]
    [tx : i64
      (match (resolve-val ctx on-true)
        [(Var id)
          (let
            [r : i64 (array-ref ctx.regs id)]
            (pick (xmm-reg? r) (xmm-idx r) -1))]
        [_ -1])]
    [fx : i64
      (match (resolve-val ctx on-false)
        [(Var id)
          (let
            [r : i64 (array-ref ctx.regs id)]
            (pick (xmm-reg? r) (xmm-idx r) -1))]
        [_ -1])]
    (when (< g 0) (return false))
    (unless (load! b ctx pi mask 65 g) (return false))
    (cond
      ;; Neither arm in XMM and dst spilled: short branch avoids 3rd XMM.
      [(and (< tx 0) (< fx 0) (not (xmm-reg? dr)))
        (let
          [lf : i64 (mo.mir-fn-builder-new-label! b)]
          [ld : i64 (mo.mir-fn-builder-new-label! b)]
          (cmp! b mo.mir-op-test-rr 1 g g 0)
          (br! b mo.mir-op-jcc-local 4 lf)
          (unless (load-fp! b ctx pi on-true ft 0) (return false))
          (br! b mo.mir-op-jcc-local mo.mir-cc-jmp-local ld)
          (br! b mo.mir-op-local 0 lf)
          (unless (load-fp! b ctx pi on-false ft 0) (return false))
          (br! b mo.mir-op-local 0 ld)
          (store-fp-var! b ctx dst ft 0))]
      [else
        (let
          [picks-true? : bool (or (>= fx 0) (< tx 0))]
          [base : i64 (cond [(>= fx 0) fx] [(>= tx 0) tx] [else (xmm-idx dr)])]
          [into-base? : bool (and (xmm-reg? dr) (= (xmm-idx dr) base))]
          [work : i64
            (if (and (xmm-reg? dr) (not into-base?))
              (xmm-idx dr)
              0)]
          ;; Materialize %xmm1 mask before any `load-fp!` so `g` (`ctx.s1`) is
          ;; dead before PIC extern-GOT loads can reuse `ctx.s1`.
          (if picks-true?
            (alu! b mo.mir-op-neg 8 0 g 0 0)
            (cmp! b mo.mir-op-cmp-ri 8 g 0 1))
          (alu! b mo.mir-op-alu-rr 8 mo.mir-alu-sbb g g 0)
          (fp-g2x! b w 1 g)
          (when
            (and (< fx 0) (< tx 0))
            (unless (load-fp! b ctx pi on-false ft base) (return false)))
          (unless
            (load-fp!
              b
              ctx
              pi
              (if picks-true?
                on-true
                on-false)
              ft
              work)
            (return false))
          (fp-ins! b w mo.mir-fp-logic work base 0 0 0 0)
          (fp-ins! b w mo.mir-fp-logic work 1 0 0 1 0)
          (if into-base?
            (begin
              (fp-ins! b w mo.mir-fp-logic base work 0 0 0 0)
              true)
            (begin
              (fp-ins! b w mo.mir-fp-logic work base 0 0 0 0)
              (store-fp-var! b ctx dst ft work))))])))

(define (same-fp-val?
  [ctx : (& LeafCtx)]
  [x : (& ir.CompilerIrValue)]
  [y : (& ir.CompilerIrValue)]) : bool
  (match x
    [(Var a)
      (match y
        [(Var c)
          (or
            (= a c)
            (let
              [ra : i64 (array-ref ctx.regs a)]
              [rc : i64 (array-ref ctx.regs c)]
              (and (xmm-reg? ra) (= ra rc))))]
        [_ false])]
    [(F64 a)
      (match y
        [(F64 b) (= a b)]
        [_ false])]
    [_ false]))

(define (fp-cmps-pred [op : (& ir.CompilerIrBinOp)] [comp? : bool]) : i64
  (match op
    [(Eq) (pick comp? 4 0)]
    [(Ne) (pick comp? 0 4)]
    [(or (Lt) (Gt)) (pick comp? 5 1)]
    [(or (Le) (Ge)) (pick comp? 6 2)]
    [_ -1]))

(define (xmm-home [ctx : (& LeafCtx)] [v : (& ir.CompilerIrValue)]) : i64
  (let
    [r : i64 (var-home ctx v)]
    (pick (xmm-reg? r) (xmm-idx r) -1)))

(define (plan-float-select!
  [g : (&mut ScalarGroup)]
  [ctx : (& c LeafCtx)]
  [pi : bs.CompilerBackendProgramIndex]
  [op : (& ir.CompilerIrBinOp)]
  [lhs : (& c ir.CompilerIrValue)]
  [rhs : (& c ir.CompilerIrValue)]
  [sp : (& c ir.CompilerIrInstrSelectPayload)]) : bool
  (when
    (or (!= (cty ctx pi (& sp.ty)) g.t) (< (fp-cmps-pred op false) 0))
    (return false))
  (let
    [swap? : bool
      (match op
        [(or (Gt) (Ge)) true]
        [_ false])]
    [x
      (resolve-val
        ctx
        (if swap?
          rhs
          lhs))]
    [y
      (resolve-val
        ctx
        (if swap?
          lhs
          rhs))]
    [rt (resolve-val ctx (& sp.on-true))]
    [rf (resolve-val ctx (& sp.on-false))]
    [dr : i64 (array-ref ctx.regs sp.dst)]
    [dx : i64 (pick (xmm-reg? dr) (xmm-idx dr) -1)]
    (unless
      (and
        (or (xmm-reg? dr) (= dr reg-spill))
        (fp-input? ctx pi rt)
        (fp-input? ctx pi rf))
      (return false))
    (set! g.end (+ g.first 2))
    (when
      (match op
        [(or (Lt) (Gt)) true]
        [_ false])
      (let
        [min? : bool (and (same-fp-val? ctx rt x) (same-fp-val? ctx rf y))]
        [max? : bool (and (same-fp-val? ctx rt y) (same-fp-val? ctx rf x))]
        (when
          (or min? max?)
          (let
            [dest
              (if min?
                x
                y)]
            [src
              (if min?
                y
                x)]
            [sx : i64 (xmm-home ctx src)]
            [out : i64 (pick (>= dx 0) dx 0)]
            [work : i64
              (pick
                (and (= sx out) (not (same-fp-val? ctx dest src)))
                (pick (= out 0) 1 0)
                out)]
            (set! g.fixed (pick (or (< sx 0) (< work 2)) 0x30000 0))
            (set!
              g.op
              (ScalarOp.FloatMinMax
                sp.dst
                (pick max? 1 0)
                work
                (deref dest)
                (deref src)))
            (return true)))))
    (let
      [fx : i64 (xmm-home ctx rf)]
      [tx : i64 (xmm-home ctx rt)]
      [base : i64 (cond [(>= fx 0) fx] [(>= tx 0) tx] [else dx])]
      [work : i64 (pick (and (>= dx 0) (!= dx base)) dx 0)]
      [picks-true? : bool (or (>= fx 0) (< tx 0))]
      (when (< base 0) (return false))
      (set! g.fixed 0x30000)
      (set!
        g.op
        (ScalarOp.FloatSelect
          sp.dst
          (fp-cmps-pred op (not picks-true?))
          base
          work
          (deref x)
          (deref y)
          (if (and (< fx 0) (< tx 0))
            (deref rf)
            (ir.CompilerIrValue.Unit))
          (if picks-true?
            (deref rt)
            (deref rf))))
      true)))

(define (emit-float-select!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& c LeafCtx)]
  [pi : bs.CompilerBackendProgramIndex]
  [g : (& ScalarGroup)]) : bool
  (let
    [w : i64 (ty-w g.t)]
    (match (& g.op)
      [(FloatMinMax dst fl work dest src)
        (let
          [sx : i64 (xmm-home ctx src)]
          (unless (load-fp! b ctx pi dest g.t work) (return false))
          (if (>= sx 0)
            (fp-ins! b w mo.mir-fp-minmax work sx 0 0 fl 0)
            (let
              [sm : MirAddr (fp-mem-operand! b ctx pi src w)]
              (if sm.ok
                (fp-ins!
                  b
                  w
                  mo.mir-fp-minmax
                  work
                  sm.base
                  sm.idx
                  sm.scale
                  (+ fl 2)
                  sm.disp)
                (let
                  [tmp : i64 (pick (= work 0) 1 0)]
                  (unless (load-fp! b ctx pi src g.t tmp) (return false))
                  (fp-ins! b w mo.mir-fp-minmax work tmp 0 0 fl 0)))))
          (store-fp-var! b ctx dst g.t work))]
      [(FloatSelect dst pred base work x y init arm)
        (let
          [yx : i64 (xmm-home ctx y)]
          [dr : i64 (array-ref ctx.regs dst)]
          (unless (load-fp! b ctx pi x g.t 1) (return false))
          (if (>= yx 0)
            (fp-ins! b w mo.mir-fp-cmps 1 yx 0 0 0 pred)
            (begin
              (unless (load-fp! b ctx pi y g.t 0) (return false))
              (fp-ins! b w mo.mir-fp-cmps 1 0 0 0 0 pred)))
          (match init
            [(Unit) unit]
            [_ (unless (load-fp! b ctx pi init g.t base) (return false))])
          (unless (load-fp! b ctx pi arm g.t work) (return false))
          (fp-ins! b w mo.mir-fp-logic work base 0 0 0 0)
          (fp-ins! b w mo.mir-fp-logic work 1 0 0 1 0)
          (if (and (xmm-reg? dr) (= (xmm-idx dr) base))
            (begin
              (fp-ins! b w mo.mir-fp-logic base work 0 0 0 0)
              true)
            (begin
              (fp-ins! b w mo.mir-fp-logic work base 0 0 0 0)
              (store-fp-var! b ctx dst g.t work))))]
      [_ false])))

;; `dr = lr * imm` as legacy selects it at 64 bits: 2, 3, 5 and 9 are one
;; `lea (lr,lr,imm-1)`, a power of two in place one `shl`, others `imul`.
(define (emit-mul-imm!
  [b : (&mut mo.MirFnBuilder)]
  [w : i64]
  [dr : i64]
  [lr : i64]
  [imm : i64]) : unit
  (let
    [sh : i64 (scale-shift (- imm 1))]
    (cond
      [(and (= w 8) (> imm 1) (>= sh 0) (!= lr r-rsp))
        (mem! b mo.mir-op-lea-idx 8 dr lr lr sh 0 0)]
      [(and (= w 8) (= lr dr) (> imm 1))
        (match (be_prepare.compiler-backend-power-of-two-shift imm)
          [(Some k) (alu! b mo.mir-op-shift-imm 8 mo.mir-shift-shl dr 0 k)]
          [(None) (alu! b mo.mir-op-imul-ri w 0 dr lr imm)])]
      [(and (= w 8) (> imm 1) (!= lr r-rsp) (>= (scale-shift imm) 0))
        (mem! b mo.mir-op-lea-idx 8 dr no-reg lr (scale-shift imm) 0 0)]
      [else (alu! b mo.mir-op-imul-ri w 0 dr lr imm)])))

;; Whether the next instruction compares `dst` against zero in a way
;; `sub-flags-cc` can satisfy from ALU flags (`== 0`, `!= 0`, signed `< 0` or
;; `>= 0`), so 32-bit `add` must set CPU flags rather than emit `leal`.
(define (next-reuses-flags?
  [ctx : (& c LeafCtx)]
  [instrs : (& c ir.CompilerIrInstrSeq)]
  [ii : i64]
  [dst : i64]) : bool
  (when (>= (+ ii 1) instrs.len) (return false))
  (match (& (array-ref instrs.slots (+ ii 1)))
    [(BinOp _ cop cl cr _)
      (let
        [dv : ir.CompilerIrValue (ir.CompilerIrValue.Var dst)]
        [zero : ir.CompilerIrValue (ir.CompilerIrValue.I64 0)]
        [a (resolve-val ctx (& cl))]
        [b (resolve-val ctx (& cr))]
        [zl? : bool (and (same-val? a (& dv) 8) (same-val? b (& zero) 8))]
        [zr? : bool (and (same-val? a (& zero) 8) (same-val? b (& dv) 8))]
        (match cop
          [(or (Eq) (Ne)) (or zl? zr?)]
          [(or (Lt) (Ge)) zl?]
          [(or (Gt) (Le)) zr?]
          [_ false]))]
    [_ false]))

;; Whether arithmetic at width `w` can read var `id`, at home `r`, from its cell.
(define (cell-operand?
  [ctx : (& LeafCtx)]
  [pi : bs.CompilerBackendProgramIndex]
  [r : i64]
  [id : i64]
  [mul? : bool]
  [w : i64]) : bool
  (and
    (= r reg-remat-load)
    (or (not mul?) (>= w 2))
    (not (extern-got-global? pi (array-ref ctx.remat-loads id)))))

(define (emit-arith!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& c LeafCtx)]
  [pi : bs.CompilerBackendProgramIndex]
  [ak : i64]
  [t : i64]
  [dr : i64]
  [scr : i64]
  [rl : (& c ir.CompilerIrValue)]
  [rr : (& c ir.CompilerIrValue)]
  [no-lea? : bool]) : bool
  (let
    [mul? : bool (= ak 5)]
    [w : i64 (pick (and mul? (= (ty-w t) 1)) 4 (ty-w t))]
    [orr : i64 (pick mul? mo.mir-op-imul-rr mo.mir-op-alu-rr)]
    [cc : i64 (pick mul? 0 ak)]
    [lhs : (& c ir.CompilerIrValue) (resolve-val ctx rl)]
    [rhs : (& c ir.CompilerIrValue) (resolve-val ctx rr)]
    (match rhs
      [(Var rid)
        (let
          [rreg : i64 (array-ref ctx.regs rid)]
          (cond
            [(and (>= rreg 0) (!= ak mo.mir-alu-sub) (= rreg dr))
              (match lhs
                [(Var lid)
                  (let
                    [lreg : i64 (array-ref ctx.regs lid)]
                    (cond
                      [(>= lreg 0)
                        (alu! b orr w cc dr lreg 0)
                        true]
                      [(and (= lreg reg-spill) (not mul?))
                        (rsp-alu-rm! b w ak dr (array-ref ctx.slots lid))
                        true]
                      ;; `dr` holds the other operand, so the cell goes right.
                      [(cell-operand? ctx pi lreg lid mul? w)
                        (emit-arith! b ctx pi ak t dr scr rhs lhs no-lea?)]
                      [else
                        (when
                          (or (< scr 0) (not (load! b ctx pi lhs t scr)))
                          (return false))
                        (alu! b orr w cc dr scr 0)
                        true]))]
                [_ (emit-arith! b ctx pi ak t dr scr rhs lhs no-lea?)])]
            [(and (>= rreg 0) (= ak mo.mir-alu-sub) (= rreg dr))
              (match lhs
                [(Var lid)
                  (when
                    (= (array-ref ctx.regs lid) dr)
                    (alu! b mo.mir-op-alu-rr w mo.mir-alu-xor dr dr 0)
                    (return true))]
                [_ unit])
              (when (< scr 0) (return false))
              (rr! b scr rreg)
              (unless (load! b ctx pi lhs t dr) (return false))
              (alu! b orr w cc dr scr 0)
              true]
            [(>= rreg 0)
              (when
                (and
                  (not ctx.crypto?)
                  (= ak mo.mir-alu-add)
                  (or (= w 8) (and (= w 4) (not no-lea?)))
                  (!= rreg r-rsp))
                (match lhs
                  [(Var lid)
                    (let
                      [lreg : i64 (array-ref ctx.regs lid)]
                      (when
                        (and (>= lreg 0) (!= lreg dr) (!= lreg r-rsp))
                        (mem! b mo.mir-op-lea-idx w dr lreg rreg 0 0 0)
                        (return true)))]
                  [_ unit]))
              (unless (load! b ctx pi lhs t dr) (return false))
              (alu! b orr w cc dr rreg 0)
              true]
            [(and (= rreg reg-spill) (not mul?))
              (unless (load! b ctx pi lhs t dr) (return false))
              (rsp-alu-rm! b w ak dr (array-ref ctx.slots rid))
              true]
            [(cell-operand? ctx pi rreg rid mul? w)
              (unless (load! b ctx pi lhs t dr) (return false))
              (alu!
                b
                (pick mul? mo.mir-op-imul-rm-sym mo.mir-op-alu-rm-sym)
                w
                ak
                dr
                0
                (global-sym! b pi (array-ref ctx.remat-loads rid)))
              true]
            [else
              (unless (load! b ctx pi lhs t dr) (return false))
              (when
                (or (< scr 0) (not (load! b ctx pi rhs t scr)))
                (return false))
              (alu! b orr w cc dr scr 0)
              true]))]
      [_
        (match (const-val rhs)
          [(Some raw)
            (let
              [imm : i64 (mask-w raw w)]
              [lr : i64 (var-home ctx lhs)]
              [wide? : bool (and (= w 8) (not (imm32? imm)))]
              (when
                (and ctx.in-hoist? wide?)
                (for [hi (it.range 0 ctx.hoist-cnt)]
                  (when
                    (= (array-ref ctx.hoist-vals hi) imm)
                    (let
                      [hreg : i64 (array-ref ctx.hoist-regs hi)]
                      (when
                        (and
                          (not ctx.crypto?)
                          (= ak mo.mir-alu-add)
                          (!= hreg r-rsp))
                        (match lhs
                          [(Var lid)
                            (let
                              [lreg : i64 (array-ref ctx.regs lid)]
                              (when
                                (and (>= lreg 0) (!= lreg dr) (!= lreg r-rsp))
                                (mem! b mo.mir-op-lea-idx 8 dr lreg hreg 0 0 0)
                                (return true)))]
                          [_ unit]))
                      (unless (load! b ctx pi lhs t dr) (return false))
                      (alu! b orr 8 cc dr hreg 0)
                      (return true)))))
              ;; A wide immediate needs a register. When the operands commute,
              ;; start with it in dr and read the other operand in place.
              (when
                (and
                  wide?
                  (or
                    mul?
                    (= ak mo.mir-alu-add)
                    (= ak mo.mir-alu-or)
                    (= ak mo.mir-alu-xor)
                    (and (= ak mo.mir-alu-and) (!= imm 0xffffffff)))
                  (gp-home-ok? lr)
                  (!= lr dr)
                  (match lhs
                    [(Var lid) (not (deferred? ctx lid))]
                    [_ false]))
                (mir-mov-ri! b 8 dr imm)
                (alu! b orr 8 cc dr lr 0)
                (return true))
              (when
                (and
                  (not mul?)
                  (= w 8)
                  (or (= ak mo.mir-alu-add) (= ak mo.mir-alu-sub)))
                (match lhs
                  [(Var lid)
                    (let
                      [lr : i64 (array-ref ctx.regs lid)]
                      [disp : i64
                        (if (= ak mo.mir-alu-add)
                          imm
                          (- 0 imm))]
                      (when
                        (and
                          (>= lr 0)
                          (!= lr dr)
                          (!= imm 0)
                          (or (= ak mo.mir-alu-add) (!= imm (- 0 2147483648)))
                          (imm32? disp))
                        (mem!
                          b
                          mo.mir-op-lea-idx
                          8
                          dr
                          lr
                          mo.mir-no-reg
                          0
                          0
                          disp)
                        (return true)))]
                  [_ unit]))
              (when
                (and mul? (not wide?))
                (when
                  (< lr 0)
                  (unless (load! b ctx pi lhs t dr) (return false))
                  (set! lr dr))
                (emit-mul-imm! b w dr lr imm)
                (return true))
              (unless
                mul?
                (when
                  (and (= ak mo.mir-alu-and) (= w 8))
                  (cond
                    [(= imm 0xffffffff)
                      (match lhs
                        [(Var lid)
                          (let
                            [lr : i64 (array-ref ctx.regs lid)]
                            (when
                              (>= lr 0)
                              (mov! b mo.mir-op-mov-rr 4 dr lr 0 0)
                              (return true)))]
                        [_ unit])
                      (unless (load! b ctx pi lhs t dr) (return false))
                      (mov! b mo.mir-op-mov-rr 4 dr dr 0 0)
                      (return true)]
                    [(or (= imm 0xff) (= imm 0xffff))
                      (match lhs
                        [(Var lid)
                          (let
                            [lr : i64 (array-ref ctx.regs lid)]
                            (when
                              (>= lr 0)
                              (mov!
                                b
                                mo.mir-op-mov-zx
                                (pick (= imm 0xff) 1 2)
                                dr
                                lr
                                0
                                0)
                              (return true)))]
                        [_ unit])]
                    [(and (> imm 0) (<= imm 0x7fffffff))
                      (unless (load! b ctx pi lhs t dr) (return false))
                      (alu! b mo.mir-op-alu-ri 4 ak dr 0 imm)
                      (return true)]
                    [else unit]))
                (unless (load! b ctx pi lhs t dr) (return false))
                (when (and (= imm 0) (!= ak mo.mir-alu-and)) (return true))
                (when
                  (and
                    (not ctx.crypto?)
                    (= imm 1)
                    (or (= ak mo.mir-alu-add) (= ak mo.mir-alu-sub)))
                  (alu!
                    b
                    (pick (= ak mo.mir-alu-add) mo.mir-op-inc mo.mir-op-dec)
                    w
                    0
                    dr
                    0
                    0)
                  (return true))
                (when
                  (not wide?)
                  (alu! b mo.mir-op-alu-ri w ak dr 0 imm)
                  (return true)))
              (when
                (and
                  (not ctx.crypto?)
                  wide?
                  (not (and (= ak mo.mir-alu-and) (= imm 0xffffffff))))
                (let
                  [sid : i64 (wide-lit-sym! b pi imm)]
                  (when
                    (>= sid 0)
                    (when
                      (and mul? (not (load! b ctx pi lhs t dr)))
                      (return false))
                    (alu!
                      b
                      (pick mul? mo.mir-op-imul-rm-sym mo.mir-op-alu-rm-sym)
                      8
                      cc
                      dr
                      0
                      sid)
                    (return true)))))]
          [(None)
            (unless mul? (unless (load! b ctx pi lhs t dr) (return false)))])
        (when (and mul? (not (load! b ctx pi lhs t dr))) (return false))
        (when (or (< scr 0) (not (load! b ctx pi rhs t scr))) (return false))
        (alu! b orr w cc dr scr 0)
        true])))

(define (shift-proven? [sb : (& (__tl_dyn-array i64))] [id : i64] [w : i64]) : bool
  (and
    (>= id 0)
    (< id (array-length (deref sb)))
    (> (array-ref (deref sb) id) 0)
    (<= (array-ref (deref sb) id) (* w 8))))

;; A variable count shifts through %rcx. Unless `ctx.sb` proves it below the
;; operand width, one unsigned compare at the count's own width sends it to a
;; cold abort stub (a negative count is above every width), the legacy guard.
;; Another value homed in %rcx waits in a free register from the shifted
;; operand's load to the shift, the guard between; a result homed there ends
;; it. The register of the result (`dr` if it can), else -1.
(define (emit-shift-trap!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& LeafCtx)]
  [tramps : (&mut phi_tramps.Vec)]
  [ct : i64]
  [w : i64]
  [cur : i64]
  [ii : i64]) : unit
  (if (and ctx.crypto? (= (ty-s ct) 1))
    (let
      [tid : i64 (+ (+ (array-length ctx.order) ctx.boff) tramps.len)]
      (phi_tramps.push-ref!
        tramps
        (PhiTramp (array-ref ctx.order (- cur ctx.boff)) ii tid true 0 0))
      (cmp! b mo.mir-op-test-rr (ty-w ct) r-rcx r-rcx 0)
      (br! b mo.mir-op-jcc 8 tid)
      (cmp! b mo.mir-op-cmp-ri (ty-w ct) r-rcx 0 (* w 8))
      (br! b mo.mir-op-jcc 3 tid))
    (begin
      (cmp! b mo.mir-op-cmp-ri (ty-w ct) r-rcx 0 (* w 8))
      (jcc-abort! b ctx tramps 3 cur ii 0))))

(define (emit-shift!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& c LeafCtx)]
  [pi : bs.CompilerBackendProgramIndex]
  [tramps : (&mut phi_tramps.Vec)]
  [cur : i64]
  [ii : i64]
  [op : (& ir.CompilerIrBinOp)]
  [ty : (& ast.AstType)]
  [t : i64]
  [dr : i64]
  [rl : (& c ir.CompilerIrValue)]
  [rr : (& c ir.CompilerIrValue)]) : i64
  (let
    [rcx : i64 abi.compiler-reg-id-rcx]
    [sc : i64 (pick (!= ctx.s1 rcx) ctx.s1 ctx.s2)]
    [kind : i64
      (cond
        [(ir.compiler-ir-binop-shl? op) mo.mir-shift-shl]
        [(ir.compiler-ir-binop-shr? op)
          (pick (!= (ty-s t) 0) mo.mir-shift-sar mo.mir-shift-shr)]
        [else mo.mir-shift-ror])]
    [w : i64 (ty-w t)]
    [lhs : (& c ir.CompilerIrValue) (resolve-val ctx rl)]
    [rhs : (& c ir.CompilerIrValue) (resolve-val ctx rr)]
    [traps? : bool
      (match rhs
        [(I64 c)
          (and
            (!= kind mo.mir-shift-ror)
            (not
              (be_prepare.compiler-backend-shift-count-valid-typed?
                ctx.bases
                c
                (ir.compiler-ir-binop-shift-count-type op)
                ty)))]
        [_ false])]
    (match rhs
      [(I64 c)
        (unless
          traps?
          (return
            (let
              [dr-lhs : i64 (dying-reg ctx lhs)]
              [tr : i64
                (cond [(>= dr 0) dr] [(>= dr-lhs 0) dr-lhs] [else ctx.s1])]
              (when (< tr 0) (return -1))
              (when
                (and (= kind mo.mir-shift-shl) (= w 8) (= c 1))
                (match lhs
                  [(Var lid)
                    (let
                      [lr : i64 (array-ref ctx.regs lid)]
                      (when
                        (and
                          (not (deferred? ctx lid))
                          (>= lr 0)
                          (!= lr tr)
                          (!= lr r-rsp))
                        (mem! b mo.mir-op-lea-idx 8 tr lr lr 0 0 0)
                        (return tr)))]
                  [_ unit]))
              (unless (load! b ctx pi lhs t tr) (return -1))
              (when
                (or (!= c 0) (= w 4))
                (alu! b mo.mir-op-shift-imm w kind tr 0 c))
              tr)))]
      [(Var _) unit]
      [_ (return -1)])
    ;; A count in %rcx: a var, or the constant that a trap reports.
    (let
      [cid : i64
        (match rhs
          [(Var id) id]
          [_ -1])]
      [proven? : bool (shift-proven? (& ctx.sb) cid w)]
      [cr : i64
        (if (>= cid 0)
          (array-ref ctx.regs cid)
          no-reg)]
      [cnt-ty : ast.AstType (ir.compiler-ir-binop-shift-count-type op)]
      [ct : i64 (ty-of ctx.bases pi (& cnt-ty) false)]
      [ev? : bool (and (!= cr rcx) (!= (bit-and ctx.used (shl 1 rcx)) 0))]
      [tr : i64
        (if (and (>= dr 0) (!= dr rcx) (not (and ev? (= dr cr))))
          dr
          sc)]
      [sv : i64 (pick (= ctx.s1 tr) ctx.s2 ctx.s1)]
      (when
        (or
          (= kind mo.mir-shift-ror)
          (= ct 0)
          (< tr 0)
          (and ev? (!= dr rcx) (< sv 0)))
        (return -1))
      (when
        ev?
        (unless (load! b ctx pi lhs t tr) (return -1))
        (when (!= dr rcx) (rr! b sv rcx)))
      (unless (load! b ctx pi rhs ct rcx) (return -1))
      (unless proven? (emit-shift-trap! b ctx tramps ct w cur ii))
      (unless (or ev? (load! b ctx pi lhs t tr)) (return -1))
      (alu! b mo.mir-op-shift-cl w kind tr 0 0)
      (when (and ev? (!= dr rcx)) (rr! b rcx sv))
      tr)))

;; Where the bit test `((x >> d) & 1)` against zero of single-use shift `ii`
;; ends: its `bit_test_*` or `eq`/`ne` instruction, else -1.
(define (bt-tail
  [ctx : (& c LeafCtx)]
  [ins : (& c ir.CompilerIrInstrSeq)]
  [ii : i64]) : i64
  (match (& (array-ref ins.slots ii))
    [(BinOp dst op _ _ _)
      (unless
        (and
          (ir.compiler-ir-binop-shr? (& op))
          (= (array-ref ctx.uses dst) 1)
          (< (+ ii 2) ins.len))
        (return -1))
      (match (& (array-ref ins.slots (+ ii 1)))
        [(BinOp _ (BitTestEq) (Var v) (I64 1) _) (pick (= v dst) (+ ii 1) -1)]
        [(BinOp _ (BitTestNe) (Var v) (I64 1) _) (pick (= v dst) (+ ii 1) -1)]
        [(BinOp d (BitAnd) (Var v) (I64 1) _)
          (if (and (= v dst) (= (array-ref ctx.uses d) 1))
            (match (& (array-ref ins.slots (+ ii 2)))
              [(BinOp _ (Eq) (Var u) (I64 0) _) (pick (= u d) (+ ii 2) -1)]
              [(BinOp _ (Ne) (Var u) (I64 0) _) (pick (= u d) (+ ii 2) -1)]
              [_ -1])
            -1)]
        [_ -1])]
    [_ -1]))

(define (bt-end [ins : (& c ir.CompilerIrInstrSeq)] [tk : i64]) : i64
  (if (< (+ tk 1) ins.len)
    (match (& (array-ref ins.slots (+ tk 1)))
      [(or (Branch _ _ _) (TotalEnumBranch _ _ _) (Select _)) (+ tk 2)]
      [_ (+ tk 1)])
    (+ tk 1)))

;; `bt` for the bit test of shift `ii` ending at `tk` (see `bt-tail`), its
;; flags branched on, selected on or set: CF is the tested bit. A count not
;; proven below the width keeps the `emit-shift!` guard on its copy in %rcx.
;; -2 leaves the shift to `emit-shift!`.
(define (try-bt!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& c LeafCtx)]
  [pi : bs.CompilerBackendProgramIndex]
  [seq : (& c ir.CompilerIrBlockSeq)]
  [tramps : (&mut phi_tramps.Vec)]
  [from-lbl : i64]
  [ins : (& c ir.CompilerIrInstrSeq)]
  [ii : i64]
  [tk : i64]
  [cur : i64]) : i64
  (match (& (array-ref ins.slots ii))
    [(BinOp dst op lhs rhs raw-ty)
      (let
        [t : i64 (cty ctx pi (& (ir-ty raw-ty)))]
        [w : i64 (ty-w t)]
        [lm (resolve-val ctx (& lhs))]
        [rm (resolve-val ctx (& rhs))]
        [cid : i64 (ir.compiler-ir-value-var-or (copy-val rm) -1)]
        [ccon : i64 (opt64.value-or (const-val rm) -1)]
        [cnt : i64 (pick (>= cid 0) (var-home ctx rm) ccon)]
        [ct : i64 (cty ctx pi (& (ir.compiler-ir-binop-shift-count-type op)))]
        [g? : bool (and (>= cid 0) (not (shift-proven? (& ctx.sb) cid w)))]
        [creg : i64 (pick (= cid -1) no-reg (pick g? r-rcx cnt))]
        [mv : i64 (var-home ctx lm)]
        [mr : i64 (pick (>= mv 0) mv (pick (= ctx.s1 creg) ctx.s2 ctx.s1))]
        [td : i64 (ir.compiler-ir-instr-dst (& (array-ref ins.slots tk)))]
        [cc : i64
          (match (& (array-ref ins.slots tk))
            [(BinOp _ (BitTestEq) _ _ _) 3]
            [(BinOp _ (Eq) _ _ _) 3]
            [_ 2])]
        (when
          (or
            (reg-skip? (array-ref ctx.regs dst))
            (deferred? ctx dst)
            (reg-skip? (array-ref ctx.regs td))
            (deferred? ctx td)
            (< mr 0)
            (< cnt 0)
            (= ct 0)
            (= t 0)
            (> w 8)
            (and (< cid 0) (>= cnt (* w 8)))
            (and g? (!= cnt r-rcx) (!= (bit-and ctx.used (shl 1 r-rcx)) 0)))
          (return -2))
        (when g? (rr! b r-rcx cnt) (emit-shift-trap! b ctx tramps ct w cur ii))
        (unless (or (>= mv 0) (load! b ctx pi lm t mr)) (return -1))
        (mo.mir-fn-builder-push-instr!
          b
          mo.mir-op-bt
          (pick (= w 4) 4 8)
          0
          mr
          creg
          0
          0
          0
          cnt)
        (let
          [g : ScalarGroup (scalar-group tk)]
          (set! g.cc cc)
          (if (and
            (plan-flags! (&mut g) ctx pi ins tk td)
            (emit-flags! b ctx pi seq tramps from-lbl cur (& g)))
            g.end
            -1)))]
    [_ -2]))

(define (emit-test-var!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& LeafCtx)]
  [pi : bs.CompilerBackendProgramIndex]
  [v : (& ir.CompilerIrValue)]) : bool
  (let
    [w : i64 1]
    (match v
      [(Var id)
        (let
          [r : i64 (array-ref ctx.regs id)]
          [ty : i64 (array-ref ctx.tys id)]
          (set!
            w
            (if (= ty 65)
              8
              (var-w ctx id)))
          (when (>= r 0) (cmp! b mo.mir-op-test-rr w r r 0) (return true))
          ;; A rematerialized static `bool` global is 1 byte in memory; a stack
          ;; spill slot is 8 bytes and always zero-extended.
          (when (= r reg-remat-load) (set! w (var-w ctx id))))]
      [_ unit])
    (let
      [m : MirAddr (value-mem! b ctx pi v)]
      (when m.ok (mem-imm! b mo.mir-op-cmp-mi w m.base no-reg 0 m.disp 0))
      m.ok)))

(define (emit-test-or-emerg!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& LeafCtx)]
  [pi : bs.CompilerBackendProgramIndex]
  [rc : (& ir.CompilerIrValue)]
  [t : i64]
  [w : i64]) : bool
  (when (emit-test-var! b ctx pi rc) (return true))
  (if (>= ctx.s1 0)
    (begin
      (unless (load! b ctx pi rc t ctx.s1) (return false))
      (cmp! b mo.mir-op-test-rr w ctx.s1 ctx.s1 0)
      true)
    (begin
      (when (= ctx.emerg-off no-slot) (return false))
      (rsp-store-r! b r-r10 ctx.emerg-off)
      (unless (load! b ctx pi rc t r-r10) (return false))
      (cmp! b mo.mir-op-test-rr w r-r10 r-r10 0)
      (rsp-load! b r-r10 ctx.emerg-off)
      true)))

(defstruct SelectArms
  (invert? bool)
  (src i64)
  (val ir.CompilerIrValue)
  (initial ir.CompilerIrValue))

(define (select-arms
  [ctx : (& c LeafCtx)]
  [dr : i64]
  [vt : (& c ir.CompilerIrValue)]
  [vf : (& c ir.CompilerIrValue)]) : SelectArms
  (let
    [tr : i64 (var-home ctx vt)]
    (if (and (>= dr 0) (= dr tr))
      (SelectArms true (var-home ctx vf) (deref vf) (ir.CompilerIrValue.Unit))
      (SelectArms false tr (deref vt) (deref vf)))))

(define (emit-select-arms!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& c LeafCtx)]
  [pi : bs.CompilerBackendProgramIndex]
  [dr : i64]
  [scr : i64]
  [t : i64]
  [mask : (& c ir.CompilerIrValue)]
  [arms : (& c SelectArms)]
  [ccin : i64]) : bool
  (let
    [direct? : bool (>= ccin 0)]
    [cc : i64 (pick direct? ccin 5)]
    [kfl : i64 (pick direct? 1 0)]
    [src : i64 (pick (>= arms.src 0) arms.src scr)]
    [early? : bool
      (and (not direct?) (not arms.invert?) (= (var-home ctx mask) dr))]
    (when
      (and
        (< arms.src 0)
        (or
          (< scr 0)
          (= scr dr)
          (not (load-f! b ctx pi (& arms.val) t scr kfl))))
      (return false))
    (when (and early? (not (emit-test-var! b ctx pi mask))) (return false))
    (unless
      (or
        arms.invert?
        (load-f! b ctx pi (& arms.initial) t dr (pick early? 1 kfl)))
      (return false))
    (unless (or direct? early? (emit-test-var! b ctx pi mask)) (return false))
    (when
      (!= src dr)
      (alu! b mo.mir-op-cmovcc 8 (pick arms.invert? (bit-xor cc 1) cc) dr src 0))
    true))

(define (emit-sel!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& c LeafCtx)]
  [pi : bs.CompilerBackendProgramIndex]
  [dr : i64]
  [scr : i64]
  [t : i64]
  [rm : (& c ir.CompilerIrValue)]
  [rt : (& c ir.CompilerIrValue)]
  [rf : (& c ir.CompilerIrValue)]
  [ccin : i64]) : bool
  (let
    [mask (resolve-val ctx rm)]
    [vt (resolve-val ctx rt)]
    [vf (resolve-val ctx rf)]
    (match (const-val mask)
      [(Some n)
        (load-f!
          b
          ctx
          pi
          (if (!= n 0)
            vt
            vf)
          t
          dr
          (pick (>= ccin 0) 1 0))]
      [(None)
        (match mask
          [(Var _)
            (emit-select-arms!
              b
              ctx
              pi
              dr
              scr
              t
              mask
              (& (select-arms ctx dr vt vf))
              ccin)]
          [_ false])])))

(define (emit-gep!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& c LeafCtx)]
  [pi : bs.CompilerBackendProgramIndex]
  [dr : i64]
  [scr : i64]
  [rb : (& c ir.CompilerIrValue)]
  [ro : (& c ir.CompilerIrValue)]
  [ety : (& ast.AstType)]) : bool
  (let
    [esz : i64 (bo.compiler-backend-type-size ctx.bases ety)]
    [off : (& c ir.CompilerIrValue) (resolve-val ctx ro)]
    ;; Every element of a zero-size type is at the base.
    (when
      (<= esz 0)
      (let
        [brg : i64 (load-ptr! b ctx pi rb dr)]
        (when (< brg 0) (return false))
        (when (!= brg dr) (rr! b dr brg))
        (return true)))
    (match off
      [(I64 n)
        (let
          [disp : i64 (* n esz)]
          [rvb : (& c ir.CompilerIrValue) (resolve-val ctx rb)]
          [_const : unit
            (when
              (imm32? disp)
              (match (const-val rvb)
                [(Some c)
                  (mov! b mo.mir-op-mov-ri 8 dr 0 0 (+ c disp))
                  (return true)]
                [(None)
                  (match rvb
                    [(String id)
                      (when
                        (=
                          (str.string-length
                            (& (ir.compiler-ir-payload-text id)))
                          0)
                        (mov! b mo.mir-op-mov-ri 8 dr 0 0 disp)
                        (return true))]
                    [_ unit])]))]
          ;; Off an address in a register or deferred: one `lea` of the sum.
          [a : MirAddr (var-addr ctx rb)]
          [_ : unit
            (when
              (and
                a.ok
                (!= disp 0)
                (!= a.base mo.mir-rip-reg)
                (imm32? (+ a.disp disp)))
              (lea-addr!
                b
                dr
                (MirAddr true false a.base a.idx a.scale (+ a.disp disp)))
              (return true))]
          [brg : i64 (load-ptr! b ctx pi rb dr)]
          (when (< brg 0) (return false))
          ;; No displacement field holds it: add it as a register.
          (unless
            (imm32? disp)
            (let
              [r : i64 (pick (= brg dr) scr dr)]
              (when (< r 0) (return false))
              (mov! b mo.mir-op-mov-ri 8 r 0 0 disp)
              (mem! b mo.mir-op-lea-idx 8 dr brg r 0 0 0)
              (return true)))
          (if (= disp 0)
            (when (!= brg dr) (rr! b dr brg))
            (mem! b mo.mir-op-lea-idx 8 dr brg mo.mir-no-reg 0 0 disp))
          true)]
      [(Var _)
        (let
          [sh : i64 (scale-shift esz)]
          [oreg : i64
            (match off
              [(Var oid)
                (if (deferred? ctx oid)
                  -1
                  (array-ref ctx.regs oid))]
              [_ -1])]
          ;; A wider power-of-two stride shifts the index in place when it is
          ;; already in `dr` or dies here without colliding with the base, and
          ;; folds a simple base/deferred-AddrOf into the final `lea`.
          (when
            (< sh 0)
            (let
              [k : i64
                (match (be_prepare.compiler-backend-power-of-two-shift esz)
                  [(Some s) s]
                  [(None) (return false)])]
              [a : MirAddr (var-addr ctx (resolve-val ctx rb))]
              [in-place? : bool
                (and
                  (gp-home-ok? oreg)
                  (or (= oreg dr) (!= (bit-and ctx.dying (reg-bit oreg)) 0))
                  (or (not a.ok) (and (!= a.base oreg) (!= a.idx oreg))))]
              [idx : i64
                (if in-place?
                  oreg
                  (begin
                    (when
                      (or
                        (< scr 0)
                        (= scr dr)
                        (not (load! b ctx pi off 24 scr)))
                      (return false))
                    scr))]
              (when
                (and
                  (not (and ctx.crypto? (not ctx.o2?)))
                  a.ok
                  (= a.idx no-reg)
                  (>= a.base 0)
                  (< a.base 16)
                  (!= a.base idx)
                  (!= idx r-rsp)
                  (imm32? a.disp))
                (alu! b mo.mir-op-shift-imm 8 mo.mir-shift-shl idx 0 k)
                (mem! b mo.mir-op-lea-idx 8 dr a.base idx 0 0 a.disp)
                (return true))
              (let
                [bdst : i64 (pick (= idx dr) scr dr)]
                (when (or (< bdst 0) (= bdst idx)) (return false))
                (let
                  [brg : i64 (load-ptr! b ctx pi rb bdst)]
                  (when (or (< brg 0) (= brg idx)) (return false))
                  (alu! b mo.mir-op-shift-imm 8 mo.mir-shift-shl idx 0 k)
                  (if (and ctx.crypto? (not ctx.o2?))
                    (if (= idx dr)
                      (alu! b mo.mir-op-alu-rr 8 mo.mir-alu-add dr brg 0)
                      (begin
                        (when (!= brg dr) (rr! b dr brg))
                        (alu! b mo.mir-op-alu-rr 8 mo.mir-alu-add dr idx 0)))
                    (mem! b mo.mir-op-lea-idx 8 dr brg idx 0 0 0))
                  (return true)))))
          (if (>= oreg 0)
            (let
              [brg : i64 (load-ptr! b ctx pi rb (pick (= dr oreg) scr dr))]
              (when (< brg 0) (return false))
              (if (and ctx.crypto? (not ctx.o2?) (= sh 0))
                (cond
                  [(= brg dr)
                    (alu! b mo.mir-op-alu-rr 8 mo.mir-alu-add dr oreg 0)]
                  [(= oreg dr)
                    (alu! b mo.mir-op-alu-rr 8 mo.mir-alu-add dr brg 0)]
                  [else
                    (rr! b dr brg)
                    (alu! b mo.mir-op-alu-rr 8 mo.mir-alu-add dr oreg 0)])
                (mem! b mo.mir-op-lea-idx 8 dr brg oreg sh 0 0))
              true)
            (let
              ;; A folded index may read `dr`: form it before the base lands there.
              [first? : bool
                (match off
                  [(Var oid)
                    (let
                      [a : MirAddr (array-ref ctx.daddr oid)]
                      (and a.ok (or (= a.base dr) (= a.idx dr))))]
                  [_ false])]
              (when
                (or (< scr 0) (and first? (not (load! b ctx pi off 8 scr))))
                (return false))
              (let
                [brg : i64 (load-ptr! b ctx pi rb dr)]
                (when
                  (or (< brg 0) (not (or first? (load! b ctx pi off 8 scr))))
                  (return false))
                (if (and ctx.crypto? (not ctx.o2?) (= sh 0))
                  (begin
                    (when (!= brg dr) (rr! b dr brg))
                    (alu! b mo.mir-op-alu-rr 8 mo.mir-alu-add dr scr 0))
                  (mem! b mo.mir-op-lea-idx 8 dr brg scr sh 0 0))
                true))))]
      [_ false])))

(define (try-gep-addr
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& c LeafCtx)]
  [pi : bs.CompilerBackendProgramIndex]
  [rb : (& c ir.CompilerIrValue)]
  [ro : (& c ir.CompilerIrValue)]
  [ety : (& ast.AstType)]) : MirAddr
  (let
    [off : (& c ir.CompilerIrValue) (resolve-val ctx ro)]
    [ba : MirAddr (pointee! b ctx pi rb)]
    ;; A spilled base or index is `reg-spill`, which `reload-addr!` replaces.
    [spilled : MirAddr (MirAddr true false reg-spill no-reg 0 0)]
    (compose-gep
      (if (!= (base-slot ctx pi rb ro) no-slot)
        spilled
        ba)
      off
      (if (!= (spill-slot ctx off) no-slot)
        spilled
        (var-addr ctx off))
      (bo.compiler-backend-type-size ctx.bases ety))))

;; No spill slot: a frameless one may be below %rsp.
(define no-slot : i64
  -9223372036854775807)

;; The slot of `v`, a spilled and not deferred var, or `no-slot`.
(define (spill-slot [ctx : (& c LeafCtx)] [v : (& c ir.CompilerIrValue)]) : i64
  (match (resolve-val ctx v)
    [(Var id)
      (pick
        (and (= (array-ref ctx.regs id) reg-spill) (not (deferred? ctx id)))
        (array-ref ctx.slots id)
        no-slot)]
    [_ no-slot]))

;; The first of `d` (the loaded value's home), `s1` and `s2` that `a` reads not.
(define (free-reg [ctx : (& c LeafCtx)] [d : i64] [a : MirAddr]) : i64
  (cond
    [(and (>= d 0) (< d 16) (!= d a.base) (!= d a.idx)) d]
    [(and (>= ctx.s1 0) (!= ctx.s1 a.base) (!= ctx.s1 a.idx)) ctx.s1]
    [(and (>= ctx.s2 0) (!= ctx.s2 a.base) (!= ctx.s2 a.idx)) ctx.s2]
    [else -1]))

;; A `base-slot` below this names global `addr-slot-base - slot`, whose address
;; the base is.
(define addr-slot-base : i64
  -4611686018427387904)

;; What `reload-addr!` puts in the base register of `gep rb, ro`: a spilled base,
;; or the address of a global indexed by a var, which no `(%rip)` operand holds.
(define (base-slot
  [ctx : (& c LeafCtx)]
  [pi : bs.CompilerBackendProgramIndex]
  [rb : (& c ir.CompilerIrValue)]
  [ro : (& c ir.CompilerIrValue)]) : i64
  (let
    [g : i64 (addr-global (resolve-val ctx rb))]
    [indexed? : bool
      (match (resolve-val ctx ro)
        [(Var _) true]
        [_ false])]
    (if (and (>= g 0) indexed? (not (extern-got-global? pi g)))
      (- addr-slot-base g)
      (spill-slot ctx rb))))

;; `a` with its base (`base-slot` `pre`) and spilled index (slot `ipre`) loaded
;; into `free-reg`s, one scratch kept for the access when `keep?`; none, emitting
;; nothing, when too few are free.
(define (reload-addr!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& c LeafCtx)]
  [pi : bs.CompilerBackendProgramIndex]
  [a : MirAddr]
  [pre : i64]
  [ipre : i64]
  [d : i64]
  [keep? : bool]) : MirAddr
  (let
    [r : MirAddr a]
    (when (!= pre no-slot) (set! r.base (free-reg ctx d r)))
    (when (!= ipre no-slot) (set! r.idx (free-reg ctx d r)))
    (when
      (or (< r.base 0) (< r.idx 0) (and keep? (< (free-reg ctx -1 r) 0)))
      (return (no-addr)))
    (emit-addr-reloads! b pi r pre ipre)
    r))

(define (emit-addr-reloads!
  [b : (&mut mo.MirFnBuilder)]
  [pi : bs.CompilerBackendProgramIndex]
  [r : MirAddr]
  [pre : i64]
  [ipre : i64]) : unit
  (cond
    [(= pre no-slot) unit]
    [(> pre addr-slot-base) (rsp-load! b r.base pre)]
    [else
      (let
        [g : i64 (- addr-slot-base pre)]
        (mov!
          b
          mo.mir-op-lea-sym
          (global-addr-w pi g)
          r.base
          0
          0
          (global-sym! b pi g)))])
  (when (!= ipre no-slot) (rsp-load! b r.idx ipre)))

(define (cmp-mr! [b : (&mut mo.MirFnBuilder)] [w : i64] [r : i64] [a : MirAddr]) : unit
  (mem! b mo.mir-op-cmp-mr w r a.base a.idx a.scale 0 a.disp))

(define (mir-mov-ri! [b : (&mut mo.MirFnBuilder)] [w : i64] [d : i64] [i : i64]) : unit
  (mov! b mo.mir-op-mov-ri w d 0 0 i))

;; `mem-imm!` at an address operand.
(define (mem-imm-addr!
  [b : (&mut mo.MirFnBuilder)]
  [op : i64]
  [w : i64]
  [a : MirAddr]
  [imm : i64]) : unit
  (mem-imm! b op w a.base a.idx a.scale a.disp imm))

;; Memory-destination ALU (`op r, addr`).
(define (rmw-mr! [b : (&mut mo.MirFnBuilder)] [w : i64] [r : i64] [a : MirAddr]) : unit
  (mem! b mo.mir-op-alu-mr w r a.base a.idx a.scale 0 a.disp))

;; 16-byte XMM store at `a + disp`.
(define (store-xmm!
  [b : (&mut mo.MirFnBuilder)]
  [r : i64]
  [a : MirAddr]
  [disp : i64]) : unit
  (mem! b mo.mir-op-store-xmm 16 a.idx a.base r a.scale 0 disp))

(define (load8! [b : (&mut mo.MirFnBuilder)] [d : i64] [a : MirAddr]) : unit
  (mem! b mo.mir-op-load 8 d a.base a.idx a.scale 0 a.disp))

;; `store r, addr` at width `w`.
(define (store-addr-r!
  [b : (&mut mo.MirFnBuilder)]
  [w : i64]
  [a : MirAddr]
  [r : i64]) : unit
  (mem! b mo.mir-op-store-r w a.idx a.base r a.scale 0 a.disp))

(define (store-source
  [ctx : (& c LeafCtx)]
  [t : i64]
  [a : (& MirAddr)]
  [v : (& c ir.CompilerIrValue)]
  [imm : (&mut i64)]) : i64
  (let
    [w : i64 (ty-w t)]
    [r : i64 (var-home ctx v)]
    (cond
      [(grp? t) -1]
      [(ty-f? t)
        (when (xmm-reg? r) (return r))
        (match v
          [(F64 bits)
            (let
              [raw : i64 (cast bits : i64)]
              (when
                (and
                  (!= a.base mo.mir-rip-reg)
                  (or (= w 4) (imm32? raw))
                  (imm-disp? a.base a.disp))
                (set! (deref imm) (mask-w raw w))
                (return no-reg)))]
          [_ unit])
        -1]
      [(>= r 0) r]
      [else
        (match (const-val v)
          [(Some raw)
            (let
              [n : i64 (mask-w raw w)]
              (set! (deref imm) n)
              (pick
                (and (or (< w 8) (imm32? n)) (imm-disp? a.base a.disp))
                no-reg
                -1))]
          [_ -1])])))

(define (emit-store-addr!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& c LeafCtx)]
  [pi : bs.CompilerBackendProgramIndex]
  [addr : MirAddr]
  [rv : (& c ir.CompilerIrValue)]
  [ty : (& ast.AstType)]) : bool
  (let
    [t : i64 (cty ctx pi ty)]
    [v
      (if (grp? t)
        rv
        (resolve-val ctx rv))]
    [imm : i64 0]
    [r : i64 (store-source ctx t (& addr) v (&mut imm))]
    (when (or (= t 0) (< addr.base 0)) (return false))
    (emit-store-source! b ctx pi addr v t r imm)))

(define (emit-store-source!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& c LeafCtx)]
  [pi : bs.CompilerBackendProgramIndex]
  [addr : MirAddr]
  [rv : (& c ir.CompilerIrValue)]
  [t : i64]
  [r : i64]
  [imm : i64]) : bool
  (let
    [w : i64 (ty-w t)]
    [vscr : i64 (free-gp-scr ctx addr.base addr.idx)]
    (when
      (= r no-reg)
      (mem-imm-addr! b mo.mir-op-store-i w addr imm)
      (return true))
    (when
      (ty-f? t)
      (let
        [dx : i64
          (pick (>= r 0) (xmm-idx r) (pick (= (bit-and ctx.used-xmm 2) 0) 1 0))]
        (unless (or (>= r 0) (load-fp! b ctx pi rv t dx)) (return false))
        (fp-store-addr! b w addr dx)
        (return true)))
    (when
      (grp? t)
      (return
        (match rv
          [(Var vid)
            (let
              [vr : i64 (array-ref ctx.regs vid)]
              (for [k (it.range 0 2)]
                (let
                  [r : i64
                    (cond
                      [(< vr 0) vscr]
                      [(= k 0) vr]
                      [else (array-ref ctx.regs1 vid)])]
                  (when (< r 0) (return false))
                  (cond
                    [(= vr reg-remat)
                      (let
                        [wv : ir.CompilerIrValue (gremat-word ctx vid k)]
                        (match (const-val (& wv))
                          [(Some n)
                            (when
                              (and
                                (imm32? n)
                                (imm-disp? addr.base (+ addr.disp (* k 8))))
                              (mem-imm-addr!
                                b
                                mo.mir-op-store-i
                                8
                                (MirAddr
                                  true
                                  addr.extern?
                                  addr.base
                                  addr.idx
                                  addr.scale
                                  (+ addr.disp (* k 8)))
                                n)
                              (continue))]
                          [(None) unit])
                        (match (& wv)
                          [(F64 bits)
                            (let
                              [raw : i64 (cast bits : i64)]
                              (when
                                (and
                                  (imm32? raw)
                                  (imm-disp? addr.base (+ addr.disp (* k 8))))
                                (mem-imm-addr!
                                  b
                                  mo.mir-op-store-i
                                  8
                                  (MirAddr
                                    true
                                    addr.extern?
                                    addr.base
                                    addr.idx
                                    addr.scale
                                    (+ addr.disp (* k 8)))
                                  raw)
                                (continue))
                              (unless
                                (load-fp! b ctx pi (& wv) ty-f64 0)
                                (return false))
                              (fp-store-addr!
                                b
                                8
                                (MirAddr
                                  true
                                  addr.extern?
                                  addr.base
                                  addr.idx
                                  addr.scale
                                  (+ addr.disp (* k 8)))
                                0)
                              (continue))]
                          [_ unit])
                        (unless (load! b ctx pi (& wv) 24 r) (return false)))]
                    [(= vr reg-spill)
                      (rsp-load! b r (+ (array-ref ctx.slots vid) (* k 8)))]
                    [(< vr 0) (return false)]
                    [else unit])
                  (store-addr-r!
                    b
                    8
                    (MirAddr
                      true
                      addr.extern?
                      addr.base
                      addr.idx
                      addr.scale
                      (+ addr.disp (* k 8)))
                    r)))
              true)]
          [_ false])))
    (if (>= r 0)
      (store-addr-r! b w addr r)
      (begin
        (when (or (< vscr 0) (not (load! b ctx pi rv t vscr))) (return false))
        (store-addr-r! b w addr vscr)))
    true))

(define (emit-store!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& c LeafCtx)]
  [pi : bs.CompilerBackendProgramIndex]
  [rp : (& c ir.CompilerIrValue)]
  [rv : (& c ir.CompilerIrValue)]
  [ty : (& ast.AstType)]) : bool
  (let
    [p : MirAddr (pointee! b ctx pi rp)]
    [a : MirAddr
      (if p.ok
        p
        (copy-addr! b ctx pi rp ctx.s1))]
    (and a.ok (emit-store-addr! b ctx pi a rv ty))))

(define (lbl-blk [ctx : (& LeafCtx)] [l : i64]) : i64
  (lbl-of (& ctx.lbls) l))

(define (lbl-of [lbls : (& lmap.Map)] [l : i64]) : i64
  (lmap.lookup-value-or (lmap.get-borrowed lbls l) -1))

;; The MIR block of IR block `bi`.
(define (blk-lbl [ctx : (& LeafCtx)] [bi : i64]) : i64
  (+ (array-ref ctx.pos bi) ctx.boff))

(define (rmw-operand
  [ctx : (& c LeafCtx)]
  [w : i64]
  [a : (& MirAddr)]
  [rhs : (& c ir.CompilerIrValue)]
  [imm : (&mut i64)]) : i64
  (let
    [v (resolve-val ctx rhs)]
    (match v
      [(Var id)
        (let
          [r : i64 (array-ref ctx.regs id)]
          (pick (and (gp-reg? r) (not (deferred? ctx id))) r -1))]
      [_
        (match (const-val v)
          [(Some raw)
            (let
              [n : i64 (mask-w raw w)]
              (set! (deref imm) n)
              (pick
                (and (or (< w 8) (imm32? n)) (imm-disp? a.base a.disp))
                no-reg
                -1))]
          [_ -1])])))

(define (emit-update!
  [b : (&mut mo.MirFnBuilder)]
  [w : i64]
  [ak : i64]
  [a : MirAddr]
  [r : i64]
  [imm : i64]) : unit
  (if (= r no-reg)
    (mem-imm-addr! b mo.mir-op-alu-mi w a imm)
    (rmw-mr! b w r a))
  (set! (array-ref b.instrs.slots (- b.instrs.len 1)).cc (cast ak : u8)))

(define (emit-rmw!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& c LeafCtx)]
  [w : i64]
  [ak : i64]
  [addr : MirAddr]
  [rhs : (& c ir.CompilerIrValue)]) : bool
  (let
    [imm : i64 0]
    [r : i64 (rmw-operand ctx w (& addr) rhs (&mut imm))]
    (when (< r 0) (return false))
    (emit-update! b w ak addr r imm)
    true))

(define (plan-update!
  [g : (&mut ScalarGroup)]
  [ctx : (& c LeafCtx)]
  [end : i64]
  [ak : i64]
  [rhs : (& c ir.CompilerIrValue)]
  [xa : MirAddr]
  [xr : i64]
  [reload : i64]) : bool
  (let
    [imm : i64 0]
    [r : i64 (rmw-operand ctx (ty-w g.t) (& g.addr) rhs (&mut imm))]
    (when (< r 0) (return false))
    (when (and (>= reload 0) (< (array-ref ctx.regs reload) 0)) (need-gp! g 1))
    (set! g.op (ScalarOp.UpdateMem ak r imm xr xa reload))
    (set! g.end end)
    true))

;; `d = load a` of type `lt`.
(define (load-addr!
  [b : (&mut mo.MirFnBuilder)]
  [lt : i64]
  [d : i64]
  [a : MirAddr]) : unit
  (mem! b mo.mir-op-load (ty-w lt) d a.base a.idx a.scale (ty-s lt) a.disp))

;; Whether `v` is variable `id`.
(define (var-is? [v : (& c ir.CompilerIrValue)] [id : i64]) : bool
  (match v
    [(Var i) (= i id)]
    [_ false]))

;; The address of the single-use `Gep` at `k` of `instrs`, composed without
;; code, when the load or store after it takes it as its pointer.
(define (gep-at
  [ctx : (& c LeafCtx)]
  [instrs : (& c ir.CompilerIrInstrSeq)]
  [k : i64]) : MirAddr
  (when (>= (+ k 1) instrs.len) (return (no-addr)))
  (match (& (array-ref instrs.slots k))
    [(Gep g gb go gty)
      (let
        [o (resolve-val ctx go)]
        [ety : ast.AstType (ir-ty gty)]
        (if (and
          (= (array-ref ctx.uses g) 1)
          (match (& (array-ref instrs.slots (+ k 1)))
            [(or (Load _ (Var p) _) (StorePtr (Var p) _ _)
                 (StoreOwned (Var p) _ _))
              (= p g)]
            [_ false]))
          (addr-add-disp
            (compose-gep
              (var-addr ctx gb)
              o
              (var-addr ctx o)
              (bo.compiler-backend-type-size ctx.bases (& ety)))
            (gep-disp-of (& ctx.gep-disp) g))
          (no-addr)))]
    [_ (no-addr)]))

;; `k`, or past a deferred instruction at `k`, which emits nothing: an offset
;; add sunk to its Gep (`sink-at`).
(define (past-deferred
  [ctx : (& LeafCtx)]
  [instrs : (& ir.CompilerIrInstrSeq)]
  [k : i64]) : i64
  (if (and
    (< k instrs.len)
    (let
      [d : i64 (ir.compiler-ir-instr-dst (& (array-ref instrs.slots k)))]
      (and (>= d 0) (deferred? ctx d))))
    (+ k 1)
    k))

;; `t = load a; u = t op x; store a, u` with single-use t and u becomes one
;; memory-destination `op x, a`, as the legacy read-modify-write form; `t`
;; may be either operand of a commutative op. `x` may be `load b` between
;; them, read first into its own register: nothing stores in between, so it
;; reads what it would after `t`, and no register of `a` changes. Each load
;; and the store may take its address from a fused Gep just before it. A cell
;; `store @g, u` also takes a `u` used again, which is then loaded back.
(define (plan-rmw!
  [group : (&mut ScalarGroup)]
  [ctx : (& c LeafCtx)]
  [pi : bs.CompilerBackendProgramIndex]
  [instrs : (& c ir.CompilerIrInstrSeq)]
  [load-ii : i64]
  [ldst : i64]
  [lt : i64]) : bool
  (let
    [addr : MirAddr group.addr]
    [w : i64 (ty-w lt)]
    [k0 : i64 (past-deferred ctx instrs (+ load-ii 1))]
    [k : i64 k0]
    ;; The `load x` before the op, if any.
    [xk : i64 -1]
    (when (>= (+ k 1) instrs.len) (return false))
    (match (& (array-ref instrs.slots k))
      [(Gep _ _ _ _) (+= k 1)]
      [_ unit])
    (match (& (array-ref instrs.slots k))
      [(Load _ _ _)
        (set! xk k)
        (+= k 1)]
      [_ (when (> k k0) (return false))])
    (when (>= (+ k 1) instrs.len) (return false))
    (match (& (array-ref instrs.slots k))
      [(BinOp bdst op lhs rhs _)
        (let
          [ak : i64 (alu-kind op)]
          [l? : bool (var-is? lhs ldst)]
          [x : ir.CompilerIrValue
            (if l?
              rhs
              lhs)]
          [xa : MirAddr (no-addr)]
          [xr : i64 -1]
          (when
            (or
              (< ak 0)
              (> ak mo.mir-alu-xor)
              (not (or l? (and (!= ak mo.mir-alu-sub) (var-is? rhs ldst)))))
            (return false))
          (when
            (>= xk 0)
            (match (& (array-ref instrs.slots xk))
              [(Load d p ty)
                (set! xr (array-ref ctx.regs d))
                (set!
                  xa
                  (if (> xk k0)
                    (gep-at ctx instrs k0)
                    (var-addr ctx p)))
                (when
                  (or
                    (not (var-is? (& x) d))
                    (not xa.ok)
                    (!= (array-ref ctx.uses d) 1)
                    (!= (cty ctx pi ty) lt)
                    (< xr 0)
                    (= xr addr.base)
                    (= xr addr.idx))
                  (return false))]
              [_ (return false)]))
          (let
            [g : i64 (past-deferred ctx instrs (+ k 1))]
            [sa : MirAddr (gep-at ctx instrs g)]
            (set! k (pick sa.ok (+ g 1) g))
            (when (>= k instrs.len) (return false))
            (match (& (array-ref instrs.slots k))
              [(Store sg sv sty)
                (let
                  [dr : i64 (array-ref ctx.regs bdst)]
                  [again? : bool (> (array-ref ctx.uses bdst) 1)]
                  (when
                    (or
                      sa.ok
                      (match (& (array-ref instrs.slots load-ii))
                        [(Load _ p _) (!= (addr-global (resolve-val ctx p)) sg)]
                        [_ true])
                      (!= (ty-w (cty ctx pi sty)) w)
                      (not (var-is? sv bdst))
                      (and again? (< dr 0) (!= dr reg-spill)))
                    (return false))
                  (plan-update!
                    group
                    ctx
                    (+ k 1)
                    ak
                    (& x)
                    xa
                    xr
                    (pick again? bdst -1)))]
              [(or (StorePtr sp sv sty) (StoreOwned sp sv sty))
                (unless sa.ok (set! sa (var-addr ctx sp)))
                (when
                  (or
                    (!= (array-ref ctx.uses bdst) 1)
                    (not sa.ok)
                    (!= sa.base addr.base)
                    (!= sa.idx addr.idx)
                    (!= sa.scale addr.scale)
                    (!= sa.disp addr.disp)
                    (!= (ty-w (cty ctx pi sty)) w)
                    (not (var-is? sv bdst)))
                  (return false))
                (plan-update! group ctx (+ k 1) ak (& x) xa xr -1)]
              [_ false])))]
      [_ false])))

;; Whether `v` is a 64-bit scalar in the spill slot of `dst`.
(define (shared-slot?
  [ctx : (& c LeafCtx)]
  [dst : i64]
  [w : i64]
  [v : (& c ir.CompilerIrValue)]) : bool
  (match v
    [(Var id)
      (and
        (= w 8)
        (not (grp? (array-ref ctx.tys dst)))
        (not (ty-f? (array-ref ctx.tys dst)))
        (= (array-ref ctx.regs id) reg-spill)
        (= (array-ref ctx.regs dst) reg-spill)
        (= (array-ref ctx.slots id) (array-ref ctx.slots dst)))]
    [_ false]))

;; The global whose cell `v` reads, or -1.
(define (cell-of [ctx : (& LeafCtx)] [v : (& ir.CompilerIrValue)]) : i64
  (match v
    [(Var id)
      (pick
        (= (array-ref ctx.regs id) reg-remat-load)
        (array-ref ctx.remat-loads id)
        -1)]
    [_ -1]))

;; `%dst = op x, y` in memory: `x` an `@g` (or `y` when `op` commutes) the next
;; instruction stores `%dst` back to (reloading `%dst` from `g(%rip)` if later
;; uses remain, 2 instructions); or `%dst` shares the 64-bit spill slot of `x`
;; (of `y` when `op` commutes), whose value then is dead (1). 0 when neither.
(define (try-mem-rmw!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& c LeafCtx)]
  [pi : bs.CompilerBackendProgramIndex]
  [next : (& c ir.CompilerIrInstr)]
  [dst : i64]
  [ak : i64]
  [t : i64]
  [lhs : (& c ir.CompilerIrValue)]
  [rhs : (& c ir.CompilerIrValue)]) : i64
  (let
    [w : i64 (ty-w t)]
    (when (or (ty-f? t) (< ak 0) (> ak mo.mir-alu-xor)) (return 0))
    (cond
      [(shared-slot? ctx dst w lhs)
        (pick (emit-rmw! b ctx w ak (value-mem! b ctx pi lhs) rhs) 1 0)]
      [(and (!= ak mo.mir-alu-sub) (shared-slot? ctx dst w rhs))
        (pick (emit-rmw! b ctx w ak (value-mem! b ctx pi rhs) lhs) 1 0)]
      [else
        (match next
          [(Store sg (Var sv) sty)
            (let
              [lhs-g? : bool (= (cell-of ctx lhs) sg)]
              [rhs-g? : bool
                (and
                  (not lhs-g?)
                  (!= ak mo.mir-alu-sub)
                  (= (cell-of ctx rhs) sg))]
              [uses : i64 (array-ref ctx.uses dst)]
              [dr : i64 (array-ref ctx.regs dst)]
              (if (and
                (or lhs-g? rhs-g?)
                (= sv dst)
                (>= uses 1)
                (= (ty-w (cty ctx pi sty)) w)
                (or
                  (= uses 1)
                  (reg-skip? dr)
                  (>= dr 0)
                  (and (= dr reg-spill) (>= ctx.s1 0))))
                (let
                  [gval
                    (if lhs-g?
                      lhs
                      rhs)]
                  [oval
                    (if lhs-g?
                      rhs
                      lhs)]
                  [a : MirAddr (value-mem! b ctx pi gval)]
                  (if (and a.ok (emit-rmw! b ctx w ak a oval))
                    (begin
                      (when
                        (and (> uses 1) (not (reg-skip? dr)))
                        (let
                          [treg : i64 (pick (>= dr 0) dr ctx.s1)]
                          (load-addr! b t treg a)
                          (let
                            [_ok : bool (store-var! b ctx dst treg)]
                            unit)))
                      2)
                    0))
                0))]
          [_ 0])])))

;; Per var, how many of its defs the next instruction branches on.
(define (branch-pairs [vars : i64] [seq : (& ir.CompilerIrBlockSeq)]) : (__tl_dyn-array
    i64)
  (let
    [out : (__tl_dyn-array i64) (__tl_make-array i64 vars)]
    (for [bi (it.range 0 seq.len)]
      (match (& (array-ref seq.slots bi))
        [(Block _ ins)
          (for [i (it.range 1 ins.len)]
            (let
              [d : i64
                (ir.compiler-ir-instr-dst (& (array-ref ins.slots (- i 1))))]
              (when
                (and
                  (var-ok? d vars)
                  (match (& (array-ref ins.slots i))
                    [(or (Branch (Var cid) _ _) (TotalEnumBranch (Var cid) _ _))
                      (= cid d)]
                    [_ false]))
                (+= (array-ref out d) 1))))]))
    out))

(define (plan-branch!
  [g : (&mut ScalarGroup)]
  [ctx : (& LeafCtx)]
  [ii : i64]
  [tl : i64]
  [fl : i64]) : bool
  (let
    [tb : i64 (lbl-blk ctx tl)]
    [fb : i64 (lbl-blk ctx fl)]
    (when (or (< tb 0) (< fb 0)) (return false))
    (set! g.sink (FlagSink.ToBranch tb fb))
    (set! g.end (+ ii 1))
    true))

(define (plan-flags!
  [g : (&mut ScalarGroup)]
  [ctx : (& c LeafCtx)]
  [pi : bs.CompilerBackendProgramIndex]
  [ins : (& c ir.CompilerIrInstrSeq)]
  [ii : i64]
  [d : i64]) : bool
  (let
    [k : i64 (+ ii 1)]
    (when
      (and
        (< k ins.len)
        (or
          (= (array-ref ctx.uses d) 1)
          (and
            (< d (array-length ctx.fbr))
            (= (array-ref ctx.fbr d) (array-ref ctx.uses d)))))
      (match (& (array-ref ins.slots k))
        [(or (Branch (Var id) tl fl) (TotalEnumBranch (Var id) tl fl))
          (when (= id d) (return (plan-branch! g ctx k tl fl)))]
        [(Select sp)
          (when
            (and
              (= (array-ref ctx.uses d) 1)
              (= sp.lanes 0)
              (var-is? (resolve-val ctx (& sp.mask)) d))
            (let
              [dr : i64 (array-ref ctx.regs sp.dst)]
              [t : i64 (cty ctx pi (& sp.ty))]
              (when
                (and
                  (or (gp-reg? dr) (= dr reg-spill))
                  (> t 0)
                  (not (ty-f? t))
                  (not (grp? t)))
                (let
                  [vt (resolve-val ctx (& sp.on-true))]
                  [vf (resolve-val ctx (& sp.on-false))]
                  [arms : SelectArms (select-arms ctx dr vt vf)]
                  (unless
                    (and
                      (or (>= arms.src 0) (gp-input? ctx (& arms.val)))
                      (or arms.invert? (gp-input? ctx (& arms.initial))))
                    (return false))
                  (need-gp!
                    g
                    (+ (pick (gp-reg? dr) 0 1) (pick (< arms.src 0) 1 0)))
                  (set! g.sink (FlagSink.ToSelect sp.dst t d arms))
                  (set! g.end (+ k 1))
                  (return true)))))]
        [_ unit]))
    (set! g.end k)
    (set! g.sink (FlagSink.ToBool d))
    (when (< (array-ref ctx.regs d) 0) (need-gp! g 1))
    true))

(define (emit-bool!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& LeafCtx)]
  [d : i64]
  [cc : i64]) : bool
  (let
    [dr : i64 (array-ref ctx.regs d)]
    [r : i64 (pick (>= dr 0) dr ctx.s1)]
    (when (< r 0) (return false))
    (alu! b mo.mir-op-setcc 1 cc r 0 0)
    (mov! b mo.mir-op-mov-zx 1 r r 0 0)
    (store-var! b ctx d r)))

(define (emit-flags!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& c LeafCtx)]
  [pi : bs.CompilerBackendProgramIndex]
  [seq : (& c ir.CompilerIrBlockSeq)]
  [tramps : (&mut phi_tramps.Vec)]
  [from-lbl : i64]
  [cur : i64]
  [g : (& ScalarGroup)]) : bool
  (match (& g.sink)
    [(ToBool d) (emit-bool! b ctx d g.cc)]
    [(ToBranch tb fb)
      (if (and (or (= g.cc 4) (= g.cc 5)) (ty-f? g.t))
        (emit-fp-equality! b ctx pi seq tramps from-lbl (= g.cc 4) tb fb cur)
        (emit-phi-br! b ctx pi seq tramps from-lbl g.cc tb fb cur))]
    [(ToSelect dst t d arms)
      (let
        [dr : i64 (array-ref ctx.regs dst)]
        [treg : i64 (pick (gp-reg? dr) dr ctx.s1)]
        [scr : i64 (pick (gp-reg? dr) ctx.s1 ctx.s2)]
        [mask : ir.CompilerIrValue (ir.CompilerIrValue.Var d)]
        (and
          (>= treg 0)
          (emit-select-arms! b ctx pi treg scr t (& mask) arms g.cc)
          (store-var! b ctx dst treg)))]))

(define (plan-float-flags!
  [g : (&mut ScalarGroup)]
  [ctx : (& c LeafCtx)]
  [pi : bs.CompilerBackendProgramIndex]
  [ins : (& c ir.CompilerIrInstrSeq)]
  [d : i64]
  [op : (& ir.CompilerIrBinOp)]
  [l : (& c ir.CompilerIrValue)]
  [r : (& c ir.CompilerIrValue)]) : bool
  (when (!= (array-ref ctx.uses d) 1) (return false))
  (let
    [k : i64 (+ g.first 1)]
    [id : i64 d]
    [left (resolve-val ctx l)]
    [right (resolve-val ctx r)]
    (unless
      (and (fp-input? ctx pi left) (fp-input? ctx pi right))
      (return false))
    (match (& (array-ref ins.slots k))
      [(Select sp)
        (return
          (and
            (= sp.lanes 0)
            (var-is? (resolve-val ctx (& sp.mask)) d)
            (plan-float-select! g ctx pi op l r sp)))]
      [(UnOp nd (Not) (Var v) _)
        (when
          (or (!= v d) (!= (array-ref ctx.uses nd) 1) (>= (+ k 1) ins.len))
          (return false))
        (set! id nd)
        (+= k 1)]
      [_ unit])
    (match (& (array-ref ins.slots k))
      [(or (Branch (Var v) tl fl) (TotalEnumBranch (Var v) tl fl))
        (when (!= v id) (return false))
        (let
          [swap? : bool
            (match op
              [(or (Lt) (Le)) true]
              [_ false])]
          [invert? : bool (> k (+ g.first 1))]
          (set!
            g.cc
            (match op
              [(or (Lt) (Gt)) 7]
              [(or (Le) (Ge)) 3]
              [(Eq) 4]
              [(Ne) 5]
              [_ (return false)]))
          (set!
            g.op
            (ScalarOp.FloatCompare
              (if swap?
                (deref right)
                (deref left))
              (if swap?
                (deref left)
                (deref right))))
          (set! g.fixed 0x30000)
          (plan-branch! g ctx k (pick invert? fl tl) (pick invert? tl fl)))]
      [_ false])))

;; `in` is a 64-bit Cast of a value other than `ld` into its own register,
;; which emits nothing: a fold of load `ld` may look past it.
(define (free-cast?
  [ctx : (& c LeafCtx)]
  [pi : bs.CompilerBackendProgramIndex]
  [in : (& c ir.CompilerIrInstr)]
  [ld : i64]) : bool
  (match in
    [(Cast d sv fty tty)
      (match (resolve-val ctx sv)
        [(Var sid)
          (and
            (!= sid ld)
            (!= d ld)
            (not (deferred? ctx sid))
            (>= (array-ref ctx.regs sid) 0)
            (= (array-ref ctx.regs d) (array-ref ctx.regs sid))
            (= (ty-w (cty ctx pi (& (ir-ty fty)))) 8)
            (= (ty-w (cty ctx pi (& (ir-ty tty)))) 8)
            (not (grp? (array-ref ctx.tys sid))))]
        [_ false])]
    [_ false]))

;; Per var, 1 when only Loads write it: its register holds the load extended
;; to 64 bits by its type, so a widening Cast from that type is a copy.
(define (load-vars
  [vars : i64]
  [params : (& ir.CompilerIrParamSeq)]
  [seq : (& c ir.CompilerIrBlockSeq)]) : (__tl_dyn-array i64)
  (let
    [ld : (__tl_dyn-array i64) (__tl_make-array i64 vars)]
    (for [p (it.range 0 params.len)]
      (match (& (array-ref params.slots p))
        [(Param _ _ pid) (when (var-ok? pid vars) (set! (array-ref ld pid) 2))]))
    (for [bi (it.range 0 seq.len)]
      (let
        [ins (blk-instrs seq bi)]
        (for [ii (it.range 0 ins.len)]
          (let
            [in (& (array-ref ins.slots ii))]
            [d : i64 (ir.compiler-ir-instr-dst in)]
            (when
              (var-ok? d vars)
              (set!
                (array-ref ld d)
                (match in
                  [(Load _ _ _) (pick (= (array-ref ld d) 2) 2 1)]
                  [_ 2])))))))
    ld))

(define (recent-xmm-def?
  [ctx : (& LeafCtx)]
  [ins : (& ir.CompilerIrInstrSeq)]
  [ii : i64]
  [id : i64]) : bool
  (let
    [k : i64 (- ii 1)]
    (while (and (>= k 0) (>= k (- ii 4)))
      (let
        [in (& (array-ref ins.slots k))]
        [d : i64 (ir.compiler-ir-instr-dst in)]
        (when
          (= id d)
          (return
            (match in
              [(or (BinOp _ _ _ _ _) (UnOp _ _ _ _) (Load _ _ _) (Cast _ _ _ _)
                   (Bitcast _ _ _ _) (Select _))
                true]
              [_ false])))
        (when
          (and
            (var-ok? d (array-length ctx.regs))
            (xmm-reg? (array-ref ctx.regs d)))
          (return false))
        (match in
          [(or (Call _ _ _ _) (CallIndirect _) (CallIndirectC _)
               (CallCAbiStoreResult _) (CallIndirectCAbiStoreResult _)
               (SpmdCall _))
            (return false)]
          [_ unit])
        (-= k 1)))
    false))

(define (plan-float-load!
  [g : (&mut ScalarGroup)]
  [ctx : (& c LeafCtx)]
  [pi : bs.CompilerBackendProgramIndex]
  [ins : (& c ir.CompilerIrInstrSeq)]
  [ii : i64]
  [ld : i64]) : bool
  (match (& (array-ref ins.slots (+ ii 1)))
    [(Cast d src fty tty)
      (let
        [tt : i64 (cty ctx pi (& (ir-ty tty)))]
        [dr : i64 (array-ref ctx.regs d)]
        (unless
          (and
            (var-is? (resolve-val ctx src) ld)
            (= (cty ctx pi (& (ir-ty fty))) g.t)
            (ty-f? tt)
            (!= (ty-w tt) (ty-w g.t))
            (xmm-reg? dr))
          (return false))
        (set! g.t tt)
        (set! g.op (ScalarOp.ConvertMem (xmm-idx dr)))
        (set! g.end (+ ii 2))
        true)]
    [(BinOp d op lhs rhs ty)
      (let
        [kind : i64 (fp-arith-kind op)]
        [dr : i64 (array-ref ctx.regs d)]
        (unless
          (and (>= kind 0) (xmm-reg? dr) (= (cty ctx pi (& (ir-ty ty))) g.t))
          (return false))
        (let
          [l (resolve-val ctx lhs)]
          [r (resolve-val ctx rhs)]
          [right? : bool (var-is? r ld)]
          [left? : bool
            (and
              (or (= kind 0) (= kind 2))
              (var-is? l ld)
              (fp-val-non-nan? ctx (ty-w g.t) r))]
          [other
            (if right?
              l
              r)]
          [dx : i64 (xmm-idx dr)]
          [ox : i64 (xmm-home ctx other)]
          (when (or (= left? right?) (< ox 0)) (return false))
          (let
            [id : i64
              (match other
                [(Var oid) oid]
                [_ (return false)])]
            (when
              (and
                (!= dx ox)
                (= (array-ref ctx.uses id) 1)
                (= (array-ref ctx.uses d) 1)
                (< (+ ii 2) ins.len)
                (recent-xmm-def? ctx ins ii id))
              (let
                [k : i64 (past-deferred ctx ins (+ ii 2))]
                (when
                  (< k ins.len)
                  (match (& (array-ref ins.slots k))
                    [(or (StorePtr p v st) (StoreOwned p v st))
                      (when
                        (and
                          (= (cty ctx pi st) g.t)
                          (var-is? (resolve-val ctx v) d))
                        (let
                          [a : MirAddr (planned-pointee ctx pi p)]
                          (when
                            a.ok
                            (set!
                              g.op
                              (ScalarOp.AluMem
                                kind
                                ox
                                ox
                                a
                                (deref (resolve-val ctx p))))
                            (set! g.end (+ k 1))
                            (return true))))]
                    [_ unit])))))
          (set!
            g.op
            (ScalarOp.AluMem kind dx ox (no-addr) (ir.CompilerIrValue.Unit)))
          (set! g.end (+ ii 2))
          true))]
    [_ false]))

(define (plan-load-op!
  [g : (&mut ScalarGroup)]
  [ctx : (& c LeafCtx)]
  [pi : bs.CompilerBackendProgramIndex]
  [ins : (& c ir.CompilerIrInstrSeq)]
  [k : i64]
  [v : i64]
  [vt : i64]) : bool
  (when (!= (array-ref ctx.uses v) 1) (return false))
  (match (& (array-ref ins.slots k))
    [(BinOp dst op lhs rhs ty)
      (let
        [l (resolve-val ctx lhs)]
        [r (resolve-val ctx rhs)]
        [left? : bool (var-is? l v)]
        [right? : bool (var-is? r v)]
        [other
          (if left?
            r
            l)]
        [oreg : i64 (var-home ctx other)]
        [w : i64 (ty-w g.t)]
        [vw : i64 (ty-w vt)]
        [a : MirAddr g.addr]
        (when (= left? right?) (return false))
        (when
          (ir.compiler-ir-binop-compare? op)
          (match op
            [(or (BitTestEq) (BitTestNe)) (return false)]
            [_ unit])
          (let
            [ot : i64 (cmp-op-ty ctx pi lhs rhs (& (ir-ty ty)))]
            [cc : i64
              (cmp-cc op (or (ty-u? ot) (and (< w vw) (= (ty-s g.t) 0))))]
            (when (or (= ot 0) (!= (ty-w ot) vw) (< cc 0)) (return false))
            (set!
              g.cc
              (if left?
                cc
                (swap-cc cc)))
            (cond
              [(and (>= oreg 0) (= w vw))
                (compare-form! g mo.mir-op-cmp-mr oreg 0 0)]
              [else
                (match (const-val other)
                  [(Some raw)
                    (let
                      [imm : i64 (mask-w raw w)]
                      (unless
                        (and
                          (or (< w 8) (imm32? imm))
                          (= (mask-w (norm-imm imm g.t) vw) (mask-w raw vw))
                          (imm-disp? a.base a.disp))
                        (return false))
                      (compare-form! g mo.mir-op-cmp-mi 0 0 imm))]
                  [_ (return false)])])
            (return (plan-flags! g ctx pi ins k dst))))
        (let
          [ak : i64 (alu-kind op)]
          [dr : i64 (array-ref ctx.regs dst)]
          (unless
            (and
              (>= ak 0)
              (or (!= ak 5) (> w 1))
              (or right? (!= ak mo.mir-alu-sub))
              (= w vw)
              (= (ty-w (cty ctx pi (& (ir-ty ty)))) w)
              (>= dr 0)
              (>= oreg 0)
              (not (and ctx.crypto? (= w 1)))
              (or (= dr oreg) (and (!= dr a.base) (!= dr a.idx))))
            (return false))
          (set!
            g.op
            (ScalarOp.AluMem
              (pick (= ak 5) mo.mir-alu-imul ak)
              dr
              oreg
              (no-addr)
              (ir.CompilerIrValue.Unit)))
          (set! g.end (+ k 1))
          true))]
    [_ false]))

(define (plan-int-load!
  [g : (&mut ScalarGroup)]
  [ctx : (& c LeafCtx)]
  [pi : bs.CompilerBackendProgramIndex]
  [ins : (& c ir.CompilerIrInstrSeq)]
  [ii : i64]
  [ld : i64]) : bool
  (let
    [k : i64 (+ ii 1)]
    [a : MirAddr g.addr]
    [v : i64 ld]
    [vt : i64 g.t]
    (when (plan-rmw! g ctx pi ins ii ld g.t) (return true))
    (when
      (and
        (< (+ k 1) ins.len)
        (free-cast? ctx pi (& (array-ref ins.slots k)) ld))
      (+= k 1))
    (match (& (array-ref ins.slots k))
      [(Cast d src fty tty)
        (let
          [tt : i64 (cty ctx pi (& (ir-ty tty)))]
          (when
            (and
              (var-is? (resolve-val ctx src) ld)
              (= (cty ctx pi (& (ir-ty fty))) g.t)
              (not (ty-b? tt))
              (not (ty-f? tt))
              (<= (ty-w g.t) (ty-w tt))
              (< (+ k 1) ins.len))
            (set! v d)
            (set! vt tt)
            (+= k 1)))]
      [_ unit])
    (when
      (and
        (!= v ld)
        (= k (+ ii 2))
        (< (+ k 1) ins.len)
        (free-cast? ctx pi (& (array-ref ins.slots k)) v))
      (+= k 1))
    (match (& (array-ref ins.slots k))
      [(or (Branch (Var id) tl fl) (TotalEnumBranch (Var id) tl fl))
        (when
          (and (= id ld) (imm-disp? a.base a.disp))
          (set! g.cc 5)
          (return
            (and
              (compare-form! g mo.mir-op-cmp-mi 0 0 0)
              (plan-branch! g ctx k tl fl))))]
      [(BoundsCheck idx len _)
        (let
          [r : i64 (var-home ctx (resolve-val ctx idx))]
          (when
            (and
              (var-is? (resolve-val ctx len) v)
              (= (array-ref ctx.uses v) 1)
              (= (ty-w g.t) 8)
              (>= r 0)
              (if (= a.base mo.mir-rip-reg)
                (= (bit-and a.disp 0xffff0000) 0)
                (imm32? a.disp)))
            (set! g.op (ScalarOp.CheckLength r))
            (set! g.end (+ k 1))
            (return true)))]
      [(BinOp _ _ _ _ _)
        (when (plan-load-op! g ctx pi ins k v vt) (return true))]
      [_ unit])
    (when
      (and (!= v ld) (gp-reg? (array-ref ctx.regs v)))
      (set! g.op (ScalarOp.ReadMem v))
      (set! g.end k)
      (return true))
    false))

(define (plan-reloads! [g : (&mut ScalarGroup)] [d : i64]) : unit
  (let
    [use-d? : bool (and (gp-reg? d) (!= d g.addr.base) (!= d g.addr.idx))]
    (when
      (!= g.pre no-slot)
      (if use-d?
        (begin
          (set! g.addr.base d)
          (set! use-d? false))
        (+= g.scratch 1)))
    (when
      (!= g.ipre no-slot)
      (if use-d?
        (set! g.addr.idx d)
        (+= g.scratch 1)))))

(define (plan-load!
  [g : (&mut ScalarGroup)]
  [ctx : (& c LeafCtx)]
  [pi : bs.CompilerBackendProgramIndex]
  [ins : (& c ir.CompilerIrInstrSeq)]
  [ii : i64]
  [d : i64]
  [ty : (& ast.AstType)]) : bool
  (let
    [t : i64 (cty ctx pi ty)]
    [r : i64 (array-ref ctx.regs d)]
    (when (= t 0) (return false))
    (set! g.t t)
    (plan-reloads! g (pick (or (grp? t) (ty-f? t)) -1 r))
    (when
      (and
        (not (grp? t))
        (< (+ ii 1) ins.len)
        (= (array-ref ctx.uses d) 1)
        (if (ty-f? t)
          (plan-float-load! g ctx pi ins ii d)
          (plan-int-load! g ctx pi ins ii d)))
      (return true))
    (when (= ii g.first) (return false))
    (let
      [n : i64 (read-scratch ctx d t (& g.addr))]
      (when (< n 0) (return false))
      (if (grp? t)
        (+= g.scratch n)
        (need-gp! g n))
      (when (and (ty-f? t) (= r reg-spill)) (set! g.fixed 0x10000)))
    (set! g.op (ScalarOp.ReadMem d))
    (set! g.end (+ ii 1))
    true))

(define (plan-store!
  [g : (&mut ScalarGroup)]
  [ctx : (& c LeafCtx)]
  [pi : bs.CompilerBackendProgramIndex]
  [ii : i64]
  [val : (& c ir.CompilerIrValue)]
  [ty : (& ast.AstType)]) : bool
  (let
    [t : i64 (cty ctx pi ty)]
    [v
      (if (grp? t)
        val
        (resolve-val ctx val))]
    [imm : i64 0]
    [r : i64 (store-source ctx t (& g.addr) v (&mut imm))]
    (when (= t 0) (return false))
    (plan-reloads! g -1)
    (when
      (< r 0)
      (cond
        [(ty-f? t)
          (unless (fp-input? ctx pi v) (return false))
          (set! g.fixed (pick (= (bit-and ctx.used-xmm 2) 0) 0x20000 0x10000))]
        [(grp? t)
          (match v
            [(Var id)
              (let
                [vr : i64 (array-ref ctx.regs id)]
                (cond
                  [(gp-reg? vr)
                    (unless (gp-reg? (array-ref ctx.regs1 id)) (return false))]
                  [(= vr reg-spill) (+= g.scratch 1)]
                  [(= vr reg-remat)
                    (+= g.scratch 1)
                    (for [k (it.range 0 2)]
                      (match (gremat-word ctx id k)
                        [(F64 _) (set! g.fixed 0x10000)]
                        [_ unit]))]
                  [else (return false)]))]
            [_ (return false)])]
        [else
          (unless (gp-input? ctx v) (return false))
          (+= g.scratch 1)]))
    (set! g.t t)
    (set! g.op (ScalarOp.WriteMem (deref v) r imm))
    (set! g.end (+ ii 1))
    true))

(define (plan-access!
  [g : (&mut ScalarGroup)]
  [ctx : (& c LeafCtx)]
  [pi : bs.CompilerBackendProgramIndex]
  [ins : (& c ir.CompilerIrInstrSeq)]
  [ii : i64]
  [ptr : i64]) : bool
  (when
    (or (not g.addr.ok) (!= (array-ref ctx.uses ptr) 1) (>= ii ins.len))
    (return false))
  (match (& (array-ref ins.slots ii))
    [(Load d p ty)
      (and (var-is? (resolve-val ctx p) ptr) (plan-load! g ctx pi ins ii d ty))]
    [(or (StorePtr p v ty) (StoreOwned p v ty))
      (and (var-is? (resolve-val ctx p) ptr) (plan-store! g ctx pi ii v ty))]
    [_ false]))

(define (plan-gep!
  [g : (&mut ScalarGroup)]
  [ctx : (& c LeafCtx)]
  [pi : bs.CompilerBackendProgramIndex]
  [ins : (& c ir.CompilerIrInstrSeq)]
  [k : i64]
  [d : i64]
  [base : (& c ir.CompilerIrValue)]
  [offset : (& c ir.CompilerIrValue)]
  [ety : (& ast.AstType)]
  [extra : i64]) : bool
  (let
    [off (resolve-val ctx offset)]
    [sz : i64 (bo.compiler-backend-type-size ctx.bases ety)]
    [disp : i64 (gep-disp-of (& ctx.gep-disp) d)]
    [spilled : MirAddr (MirAddr true false reg-spill no-reg 0 0)]
    (set! g.pre (base-slot ctx pi base off))
    (set! g.ipre (spill-slot ctx off))
    (let
      [addr : MirAddr
        (compose-gep
          (if (!= g.pre no-slot)
            spilled
            (planned-pointee ctx pi base))
          off
          (if (!= g.ipre no-slot)
            spilled
            (var-addr ctx off))
          sz)]
      (if (= k g.first)
        (set! g.addr (addr-add-disp addr disp))
        (begin
          (when
            (or (!= disp 0) (not (imm32? (+ addr.disp (* extra sz)))))
            (return false))
          (+= addr.disp (* extra sz))
          (set! g.addr addr))))
    (when
      (= g.addr.base mo.mir-rip-reg)
      (set! g.symbol (deref (resolve-val ctx base))))
    (plan-access! g ctx pi ins (+ k 1) d)))

(define (start-scalar! [g : (&mut ScalarGroup)] [ii : i64]) : unit
  (set! g.first ii)
  (set! g.pre no-slot)
  (set! g.ipre no-slot)
  (set! g.fixed 0)
  (set! g.scratch 0)
  (set! g.save 0)
  (set! g.symbol (ir.CompilerIrValue.Unit)))

(define (plan-index!
  [g : (&mut ScalarGroup)]
  [ctx : (& c LeafCtx)]
  [pi : bs.CompilerBackendProgramIndex]
  [ins : (& c ir.CompilerIrInstrSeq)]
  [dst : i64]
  [op : (& ir.CompilerIrBinOp)]
  [lhs : (& c ir.CompilerIrValue)]
  [rhs : (& c ir.CompilerIrValue)]
  [raw : (& ir.CompilerIrType)]
  [ii : i64]) : bool
  (match (& (array-ref ins.slots (+ ii 1)))
    [(Gep gd base off ety)
      (unless
        (and (= (array-ref ctx.uses dst) 1) (var-is? (resolve-val ctx off) dst))
        (return false))
      (let
        [t : i64 (cty ctx pi (& (ir-ty (deref raw))))]
        (when (or (!= (ty-w t) 8) (ty-f? t)) (return false)))
      (start-scalar! g ii)
      (let
        [x (resolve-val ctx lhs)]
        [n : i64
          (match (const-val (resolve-val ctx rhs))
            [(Some k) k]
            [_ (return false)])]
        [east : ast.AstType (ir-ty ety)]
        (match op
          [(Add)
            (match x
              [(Var _)
                (plan-gep! g ctx pi ins (+ g.first 1) gd base x (& east) n)]
              [_ false])]
          [(Mul)
            (let
              [factor : i64
                (cond
                  [(or (= n 6) (= n 12) (= n 24)) 3]
                  [(or (= n 10) (= n 20) (= n 40)) 5]
                  [(or (= n 18) (= n 36) (= n 72)) 9]
                  [else (return false)])]
              [xr : i64
                (match x
                  [(Var id)
                    (pick (deferred? ctx id) -1 (array-ref ctx.regs id))]
                  [_ -1])]
              [br : i64
                (match (resolve-val ctx base)
                  [(Var id)
                    (pick (deferred? ctx id) -1 (array-ref ctx.regs id))]
                  [_ -1])]
              [dr : i64 (array-ref ctx.regs dst)]
              [tmp : i64
                (pick (and (gp-reg? dr) (!= dr r-rsp) (!= dr br)) dr -1)]
              [out : i64 (array-ref ctx.regs gd)]
              (when
                (or
                  (not (gp-reg? xr))
                  (= xr r-rsp)
                  (not (gp-reg? br))
                  (!= (bo.compiler-backend-type-size ctx.bases (& east)) 1)
                  (!= (gep-disp-of (& ctx.gep-disp) gd) 0)
                  (deferred? ctx gd)
                  (reg-skip? out))
                (return false))
              (set! g.addr (no-addr))
              (set! g.t 8)
              (when (or (< tmp 0) (< out 0)) (need-gp! g 1))
              (set!
                g.op
                (ScalarOp.ScaleGep
                  gd
                  xr
                  br
                  tmp
                  (scale-shift (- factor 1))
                  (scale-shift (/ n factor))))
              (set! g.end (+ g.first 2))
              true)]
          [_ false]))]
    [_ false]))

(define (match-scalar!
  [g : (&mut ScalarGroup)]
  [b : (& mo.MirFnBuilder)]
  [ctx : (& c LeafCtx)]
  [pi : bs.CompilerBackendProgramIndex]
  [ins : (& c ir.CompilerIrInstrSeq)]
  [ii : i64]) : bool
  (let
    [next (& (array-ref ins.slots (+ ii 1)))]
    (match (& (array-ref ins.slots ii))
      [(or (AddrOf d src _) (Lend d (Var src) _))
        (start-scalar! g ii)
        (set! g.addr (rsp-addr (array-ref ctx.slots src)))
        (plan-access! g ctx pi ins (+ ii 1) d)]
      [(Gep d base off ety)
        (when
          (or (deferred? ctx d) (!= (array-ref ctx.uses d) 1))
          (return false))
        (match next
          [(or (Load _ _ _) (StorePtr _ _ _) (StoreOwned _ _ _))
            (start-scalar! g ii)
            (plan-gep! g ctx pi ins ii d base off (& (ir-ty ety)) 0)]
          [_ false])]
      [(Load d p ty)
        (when (!= (array-ref ctx.uses d) 1) (return false))
        (match next
          [(or (BinOp _ _ _ _ _) (Cast _ _ _ _) (Branch _ _ _)
               (TotalEnumBranch _ _ _) (BoundsCheck _ _ _) (Gep _ _ _ _)
               (Load _ _ _) (AddrOf _ _ _) (Lend _ _ _))
            unit]
          [_ (return false)])
        (start-scalar! g ii)
        (set! g.addr (planned-pointee ctx pi p))
        (unless g.addr.ok (return false))
        (when
          (= g.addr.base mo.mir-rip-reg)
          (set! g.symbol (deref (resolve-val ctx p))))
        (plan-load! g ctx pi ins ii d ty)]
      [(BinOp d op l r raw)
        (match next
          [(Gep _ _ _ _)
            (return
              (and
                (match op
                  [(or (Mul) (Add)) true]
                  [_ false])
                (not (reg-skip? (array-ref ctx.regs d)))
                (not (deferred? ctx d))
                (plan-index! g ctx pi ins d op l r raw ii)))]
          [(or (Branch _ _ _) (TotalEnumBranch _ _ _) (Select _)
               (UnOp _ (Not) _ _))
            unit]
          [_ (return false)])
        (unless
          (and
            (ir.compiler-ir-binop-compare? op)
            (not (reg-skip? (array-ref ctx.regs d))))
          (return false))
        (start-scalar! g ii)
        (set! g.addr (no-addr))
        (let
          [t : i64 (cmp-op-ty ctx pi l r (& (ir-ty raw)))]
          (when (= t 0) (return false))
          (set! g.t t)
          (when (ty-f? t) (return (plan-float-flags! g ctx pi ins d op l r)))
          (unless
            (and (plan-flags! g ctx pi ins ii d) (> g.end (+ ii 1)))
            (return false))
          (set! g.cc (sub-flags-cc b ctx ins ii op l r t))
          (if (>= g.cc 0)
            (compare-form! g -1 0 0 0)
            (plan-compare! g b ctx pi op l r t)))]
      [(UnOp d (Not) src _)
        (start-scalar! g ii)
        (set! g.addr (no-addr))
        (when
          (or
            (reg-skip? (array-ref ctx.regs d))
            (not (plan-flags! g ctx pi ins ii d))
            (= g.end (+ ii 1)))
          (return false))
        (match (resolve-val ctx src)
          [(Var id)
            (let
              [r : i64 (array-ref ctx.regs id)]
              (set! g.cc 4)
              (set!
                g.t
                (pick
                  (and (= (array-ref ctx.tys id) 65) (!= r reg-remat-load))
                  8
                  (var-w ctx id)))
              (if (>= r 0)
                (compare-form! g mo.mir-op-test-rr r r 0)
                (and
                  (compare-memory! g ctx pi (resolve-val ctx src))
                  (compare-form! g mo.mir-op-cmp-mi 0 0 0))))]
          [_ false])]
      [_ false])))

(define (read-scratch [ctx : (& LeafCtx)] [d : i64] [t : i64] [a : (& MirAddr)]) : i64
  (let
    [r : i64 (array-ref ctx.regs d)]
    (cond
      [(= t 0) -1]
      [(reg-skip? r) 0]
      [(= r reg-spill) (pick (ty-f? t) 0 1)]
      [(ty-f? t) (pick (xmm-reg? r) 0 -1)]
      [(not (gp-reg? r)) -1]
      [(and (grp? t) (or (= r a.base) (= r a.idx)))
        (let
          [r1 : i64 (array-ref ctx.regs1 d)]
          (pick (or (= r1 a.base) (= r1 a.idx)) -1 0))]
      [else 0])))

(define (emit-read!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& LeafCtx)]
  [d : i64]
  [t : i64]
  [a : MirAddr]) : unit
  (let
    [r : i64 (array-ref ctx.regs d)]
    (cond
      [(reg-skip? r) unit]
      [(grp? t)
        (let
          [hit : bool (or (= r a.base) (= r a.idx))]
          [scr : i64 (free-gp-scr ctx a.base a.idx)]
          (for [j (it.range 0 2)]
            (let
              [k : i64 (pick hit (- 1 j) j)]
              [home : i64 (gdv ctx d k)]
              [out : i64 (pick (= r reg-spill) scr home)]
              (load8!
                b
                out
                (MirAddr true a.extern? a.base a.idx a.scale (+ a.disp (* k 8))))
              (when (= r reg-spill) (rsp-store-r! b scr home)))))]
      [(ty-f? t)
        (let
          [dx : i64 (pick (xmm-reg? r) (xmm-idx r) 0)]
          (fp-load-addr! b (ty-w t) dx a)
          (when
            (= r reg-spill)
            (fp-store-rsp! b (ty-w t) dx (array-ref ctx.slots d))))]
      [else
        (load-addr! b t (pick (= r reg-spill) ctx.s1 r) a)
        (when (= r reg-spill) (rsp-store-r! b ctx.s1 (array-ref ctx.slots d)))])))

(define (single-read!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& LeafCtx)]
  [d : i64]
  [t : i64]
  [a : MirAddr]) : bool
  (let
    [n : i64 (read-scratch ctx d t (& a))]
    (when
      (or
        (< n 0)
        (< a.base 0)
        (and
          (> n 0)
          (<
            (if (grp? t)
              (free-gp-scr ctx a.base a.idx)
              ctx.s1)
            0)))
      (return false))
    (emit-read! b ctx d t a)
    true))

(define (emit-scalar!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& c LeafCtx)]
  [pi : bs.CompilerBackendProgramIndex]
  [seq : (& c ir.CompilerIrBlockSeq)]
  [tramps : (&mut phi_tramps.Vec)]
  [from-lbl : i64]
  [cur : i64]
  [g : (& ScalarGroup)]) : unit
  (let
    [a : MirAddr (bind-addr! b pi (& g.addr) (& g.symbol))]
    [w : i64 (ty-w g.t)]
    (when
      (or (!= g.pre no-slot) (!= g.ipre no-slot))
      (emit-addr-reloads! b pi a g.pre g.ipre))
    (match (& g.op)
      [(ReadMem d) (emit-read! b ctx d g.t a)]
      [(WriteMem v r imm)
        (unless
          (emit-store-source! b ctx pi a v g.t r imm)
          (io.panic "invalid store home"))]
      [(ScaleGep d x base tmp sx sb)
        (let
          [r : i64 (pick (>= tmp 0) tmp ctx.s1)]
          [dr : i64 (array-ref ctx.regs d)]
          [out : i64 (pick (>= dr 0) dr ctx.s1)]
          (mem! b mo.mir-op-lea-idx 8 r x x sx 0 0)
          (mem! b mo.mir-op-lea-idx 8 out base r sb 0 0)
          (when (< dr 0) (rsp-store-r! b out (array-ref ctx.slots d))))]
      [(UpdateMem ak r imm xr xa reload)
        (when
          (>= xr 0)
          (load-addr!
            b
            g.t
            xr
            (MirAddr true xa.extern? xa.base xa.idx xa.scale xa.disp)))
        (emit-update! b w ak a r imm)
        (when (>= reload 0) (emit-read! b ctx reload g.t a))]
      [(AluMem ak dst src sa sym)
        (if (ty-f? g.t)
          (let
            [store : MirAddr (bind-addr! b pi sa sym)]
            (fp-mov! b w dst src)
            (fp-ins!
              b
              w
              mo.mir-fp-arith
              dst
              a.base
              a.idx
              a.scale
              (+ ak 4)
              a.disp)
            (when store.ok (fp-store-addr! b w store dst)))
          (begin
            (when (!= dst src) (rr! b dst src))
            (mo.mir-fn-builder-push-instr!
              b
              mo.mir-op-alu-rm
              w
              ak
              dst
              a.base
              a.idx
              a.scale
              0
              a.disp)))]
      [(ConvertMem dx)
        (fp-ins! b w mo.mir-fp-cvt-ff dx a.base a.idx a.scale 1 a.disp)]
      [(CheckLength r)
        (cmp-mr! b 8 r a)
        (jcc-abort!
          b
          ctx
          tramps
          6
          cur
          (- g.end 1)
          (bit-or
            (bit-or 1 (shl a.base 8))
            (if (= a.base mo.mir-rip-reg)
              (bit-or
                (shl (bit-and a.disp 0xffff) 16)
                (bit-and a.disp (bit-not 0xffffffff)))
              (bit-or
                (bit-or (shl a.idx 16) (shl a.scale 24))
                (shl (bit-and a.disp 0xffffffff) 32)))))]
      [(Compare _ _ _ _ _ _)
        (emit-compare! b ctx pi g a)
        (unless
          (emit-flags! b ctx pi seq tramps from-lbl cur g)
          (io.panic "invalid flags consumer"))]
      [(FloatCompare l r)
        (unless
          (and
            (emit-fp-cmp-flags! b ctx pi l r g.t)
            (emit-flags! b ctx pi seq tramps from-lbl cur g))
          (io.panic "invalid float branch"))]
      [(or (FloatMinMax _ _ _ _ _) (FloatSelect _ _ _ _ _ _ _ _))
        (unless
          (emit-float-select! b ctx pi g)
          (io.panic "invalid float select"))])))

;; The `lea` operand of `ins`, `u = add t, c` or `add t, y`, for `t = x * n`
;; with `x` in `xr`: `c(x,x,n-1)` or `(y,x,n)`.
(define (mul-add-addr
  [ctx : (& c LeafCtx)]
  [pi : bs.CompilerBackendProgramIndex]
  [ins : (& c ir.CompilerIrInstr)]
  [t : i64]
  [xr : i64]
  [n : i64]) : MirAddr
  (match ins
    [(BinOp u op lhs rhs ty)
      (let
        [l (resolve-val ctx (& lhs))]
        [r (resolve-val ctx (& rhs))]
        [o
          (if (var-is? l t)
            r
            l)]
        (when
          (or
            (match op
              [(Add) false]
              [_ true])
            (= (var-is? l t) (var-is? r t))
            (deferred? ctx u)
            (!= (ty-w (cty ctx pi (& (ir-ty ty)))) 8))
          (return (no-addr)))
        (match o
          [(Var y)
            (let
              [yr : i64 (array-ref ctx.regs y)]
              (if (and
                (>= yr 0)
                (< yr 16)
                (not (deferred? ctx y))
                (>= (scale-shift n) 0))
                (MirAddr true false yr xr (scale-shift n) 0)
                (no-addr)))]
          [_
            (match (const-val o)
              [(Some k)
                (cond
                  [(not (imm32? k)) (no-addr)]
                  [(>= (scale-shift (- n 1)) 0)
                    (MirAddr true false xr xr (scale-shift (- n 1)) k)]
                  [(and (>= n 4) (>= (scale-shift n) 0))
                    (MirAddr true false no-reg xr (scale-shift n) k)]
                  [else (no-addr)])]
              [(None) (no-addr)])]))]
    [_ (no-addr)]))

;; `t = mul x, n` (`shl x, k` is `n = 2^k`, `add x, c` is `n = 1` and adds
;; `c`) used only by the next one or two `add`s of `mul-add-addr` is never
;; formed: each sum is one 3-operand `lea`, as legacy pairs them.
(define (try-fold-mul-add!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& c LeafCtx)]
  [pi : bs.CompilerBackendProgramIndex]
  [instrs : (& c ir.CompilerIrInstrSeq)]
  [ii : i64]
  [dst : i64]
  [op : (& ir.CompilerIrBinOp)]
  [lhs : (& c ir.CompilerIrValue)]
  [rhs : (& c ir.CompilerIrValue)]
  [t : i64]) : i64
  (let
    [nu : i64 (array-ref ctx.uses dst)]
    [kv : i64
      (match (const-val (resolve-val ctx rhs))
        [(Some kv) kv]
        [(None) (return -2)])]
    [n : i64
      (match op
        [(Mul) kv]
        [(or (ShlI64) (ShlU64))
          (if (and (>= kv 1) (<= kv 3))
            (shl 1 kv)
            0)]
        [(Add) (pick (imm32? kv) 1 0)]
        [_ 0])]
    [c0 : i64
      (match op
        [(Add) kv]
        [_ 0])]
    [xr : i64
      (match (resolve-val ctx lhs)
        [(Var x) (pick (deferred? ctx x) -1 (array-ref ctx.regs x))]
        [_ -1])]
    [a1 : MirAddr (no-addr)]
    [a2 : MirAddr (no-addr)]
    (when
      (or
        (< n 1)
        (!= (ty-w t) 8)
        (< nu 1)
        (> nu 2)
        (>= (+ ii nu) instrs.len)
        (< xr 0)
        (> xr 15)
        (= xr r-rsp))
      (return -2))
    (set!
      a1
      (mul-add-addr ctx pi (& (array-ref instrs.slots (+ ii 1))) dst xr n))
    (unless a1.ok (return -2))
    (when
      (= nu 2)
      (set!
        a2
        (mul-add-addr ctx pi (& (array-ref instrs.slots (+ ii 2))) dst xr n)))
    (+= a1.disp c0)
    (+= a2.disp c0)
    (unless (and (imm32? a1.disp) (imm32? a2.disp)) (return -2))
    (let
      [u1 : i64
        (ir.compiler-ir-instr-dst (& (array-ref instrs.slots (+ ii 1))))]
      [d1 : i64 (pick (>= u1 0) (array-ref ctx.regs u1) -1)]
      [treg1 : i64 (pick (>= d1 0) d1 ctx.s1)]
      [swap? : bool false]
      ;; The first sum may not overwrite what the second reads; when only the
      ;; first collides, schedule the second sum first so both stay 3-op LEAs.
      (when
        (= nu 2)
        (let
          [u2 : i64
            (ir.compiler-ir-instr-dst (& (array-ref instrs.slots (+ ii 2))))]
          (when
            (or (not a2.ok) (< u1 0) (< u2 0) (= u1 dst) (= u2 dst))
            (return -2))
          (let
            [d2 : i64 (array-ref ctx.regs u2)]
            [treg2 : i64 (pick (>= d2 0) d2 ctx.s1)]
            [col1? : bool
              (and
                (not (reg-skip? d1))
                (or (= treg1 xr) (= treg1 a2.base) (= treg1 a2.idx)))]
            [col2? : bool
              (and
                (not (reg-skip? d2))
                (or (= treg2 xr) (= treg2 a1.base) (= treg2 a1.idx)))]
            [u2-uses-u1? : bool
              (match (& (array-ref instrs.slots (+ ii 2)))
                [(BinOp _ _ l2 r2 _)
                  (or
                    (var-is? (resolve-val ctx l2) u1)
                    (var-is? (resolve-val ctx r2) u1))]
                [_ true])]
            (when
              col1?
              (when
                (or
                  col2?
                  u2-uses-u1?
                  (= u1 u2)
                  (and
                    (not (reg-skip? d1))
                    (not (reg-skip? d2))
                    (>= d1 0)
                    (= d1 d2)))
                (return -2))
              (set! swap? true)))))
      (for [step (it.range 1 (+ nu 1))]
        (let
          [k : i64
            (if swap?
              (- 3 step)
              step)]
          [u : i64
            (ir.compiler-ir-instr-dst (& (array-ref instrs.slots (+ ii k))))]
          [dr : i64 (array-ref ctx.regs u)]
          [treg : i64 (pick (>= dr 0) dr ctx.s1)]
          (unless
            (reg-skip? dr)
            (when (< treg 0) (return -1))
            (lea-addr!
              b
              treg
              (if (= k 1)
                a1
                a2))
            (unless (store-var! b ctx u treg) (return -1)))))
      (+ ii (+ nu 1)))))

;; Float-destination Cast (`f32<->f64`, `int->f32/f64`, `u64->f32/f64`).
(define (emit-fp-cast!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& c LeafCtx)]
  [pi : bs.CompilerBackendProgramIndex]
  [dst : i64]
  [rs : (& c ir.CompilerIrValue)]
  [fty : (& ast.AstType)]
  [tty : (& ast.AstType)]) : bool
  (let
    [ft : i64 (cty ctx pi fty)]
    [tt : i64 (cty ctx pi tty)]
    [fw : i64 (ty-w ft)]
    [tw : i64 (ty-w tt)]
    [dr : i64 (array-ref ctx.regs dst)]
    [dx : i64 (pick (xmm-reg? dr) (xmm-idx dr) 0)]
    [src : (& c ir.CompilerIrValue) (resolve-val ctx rs)]
    (when (reg-skip? dr) (return true))
    (cond
      [(ty-f? ft)
        (if (= fw tw)
          (unless (load-fp! b ctx pi src tt dx) (return false))
          (let
            [sx : i64
              (match src
                [(Var sid)
                  (let
                    [sr : i64 (array-ref ctx.regs sid)]
                    (pick (xmm-reg? sr) (xmm-idx sr) -1))]
                [_ -1])]
            (cond
              [(>= sx 0) (fp-ins! b tw mo.mir-fp-cvt-ff dx sx 0 0 0 0)]
              [else
                (let
                  [sm : MirAddr (fp-mem-operand! b ctx pi src fw)]
                  (if sm.ok
                    (fp-ins!
                      b
                      tw
                      mo.mir-fp-cvt-ff
                      dx
                      sm.base
                      sm.idx
                      sm.scale
                      1
                      sm.disp)
                    (begin
                      (unless (load-fp! b ctx pi src ft dx) (return false))
                      (fp-ins! b tw mo.mir-fp-cvt-ff dx dx 0 0 0 0))))])))
        (store-fp-var! b ctx dst tt dx)]
      ;; u64 -> f32/f64 (round-to-nearest-even for values >= 2^63).
      [(= ft 40)
        (let
          [g1 : i64 ctx.s1]
          [g2 : i64 ctx.s2]
          (when (or (< g1 0) (< g2 0)) (return false))
          (unless (load! b ctx pi src 40 g1) (return false))
          (let
            [lhi : i64 (mo.mir-fn-builder-new-label! b)]
            [ldn : i64 (mo.mir-fn-builder-new-label! b)]
            (cmp! b mo.mir-op-test-rr 8 g1 g1 0)
            (br-fl! b mo.mir-op-jcc-local 8 1 lhi)
            (fp-ins! b tw mo.mir-fp-cvt-i2f dx g1 0 0 1 0)
            (br-fl! b mo.mir-op-jcc-local mo.mir-cc-jmp-local 1 ldn)
            (br-fl! b mo.mir-op-local 0 1 lhi)
            (rr! b g2 g1)
            (alu! b mo.mir-op-alu-ri 8 mo.mir-alu-and g2 0 1)
            (alu! b mo.mir-op-shift-imm 8 1 g1 0 1)
            (alu! b mo.mir-op-alu-rr 8 mo.mir-alu-or g1 g2 0)
            (fp-ins! b tw mo.mir-fp-cvt-i2f dx g1 0 0 1 0)
            (fp-ins! b tw mo.mir-fp-arith dx dx 0 0 0 0)
            (br-fl! b mo.mir-op-local 0 1 ldn))
          (store-fp-var! b ctx dst tt dx))]
      ;; Exact i32 -> f32/f64 uses 32-bit `cvtsi2{ss,sd}l`.
      [(= ft 20)
        (let
          [sr : i64
            (match src
              [(Var sid)
                (let
                  [r : i64 (array-ref ctx.regs sid)]
                  (pick (gp-reg? r) r -1))]
              [_ -1])]
          (if (>= sr 0)
            (fp-ins! b tw mo.mir-fp-cvt-i2f dx sr 0 0 0 0)
            (let
              [g : i64
                (pick
                  (= (bit-and ctx.used (shl 1 abi.compiler-reg-id-r8)) 0)
                  abi.compiler-reg-id-r8
                  ctx.s1)]
              (when (< g 0) (return false))
              (unless (load! b ctx pi src ft g) (return false))
              (fp-ins! b tw mo.mir-fp-cvt-i2f dx g 0 0 0 0)))
          (store-fp-var! b ctx dst tt dx))]
      ;; Signed/unsigned narrow ints (i8/i16/u8/u16/u32/Bool/Char): extend to
      ;; 64-bit into %r8 (when free, matching narrow-int-to-float shape) else s1.
      [(< fw 8)
        (let
          [g : i64
            (pick
              (= (bit-and ctx.used (shl 1 abi.compiler-reg-id-r8)) 0)
              abi.compiler-reg-id-r8
              ctx.s1)]
          [sr : i64
            (match src
              [(Var sid)
                (let
                  [r : i64 (array-ref ctx.regs sid)]
                  (pick (gp-reg? r) r -1))]
              [_ -1])]
          (when (< g 0) (return false))
          (if (>= sr 0)
            (extend! b sr g ft)
            (let
              [load-t : i64
                (match rs
                  [(Var id)
                    (let
                      [vt : i64 (array-ref ctx.tys id)]
                      (pick (and (!= vt 0) (> (ty-w vt) fw)) vt ft))]
                  [_ ft])]
              (unless (load! b ctx pi src load-t g) (return false))
              (extend! b g g ft)))
          (fp-ins! b tw mo.mir-fp-cvt-i2f dx g 0 0 1 0)
          (store-fp-var! b ctx dst tt dx))]
      ;; i64 -> f32/f64.
      [else
        (let
          [sr : i64
            (match src
              [(Var sid)
                (let
                  [r : i64 (array-ref ctx.regs sid)]
                  (pick (gp-reg? r) r -1))]
              [_ -1])]
          (if (>= sr 0)
            (fp-ins! b tw mo.mir-fp-cvt-i2f dx sr 0 0 1 0)
            (begin
              (when (< ctx.s1 0) (return false))
              (unless (load! b ctx pi src ft ctx.s1) (return false))
              (fp-ins! b tw mo.mir-fp-cvt-i2f dx ctx.s1 0 0 1 0)))
          (store-fp-var! b ctx dst tt dx))])))

;; Float-source to integer-destination Cast (`f32/f64 -> i8..i64/u8..u64`).
(define (emit-f2i-cast!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& c LeafCtx)]
  [pi : bs.CompilerBackendProgramIndex]
  [dr : i64]
  [rs : (& c ir.CompilerIrValue)]
  [fty : (& ast.AstType)]
  [tty : (& ast.AstType)]) : bool
  (let
    [ft : i64 (cty ctx pi fty)]
    [tt : i64 (cty ctx pi tty)]
    [fw : i64 (ty-w ft)]
    [src : (& c ir.CompilerIrValue) (resolve-val ctx rs)]
    (if (= tt 40)
      ;; f32/f64 -> u64 via 2^63 threshold compare + sub + cvtt + btsq $63.
      (let
        [tbits : u64 (bs.compiler-backend-float-to-u64-threshold-bits fty)]
        [ta : MirAddr (sym-addr! b (& (float-label-for-w fw tbits)))]
        [lhi : i64 (mo.mir-fn-builder-new-label! b)]
        [ldn : i64 (mo.mir-fn-builder-new-label! b)]
        (unless (load-fp! b ctx pi src ft 0) (return false))
        (fp-ins! b fw mo.mir-fp-cmp 0 ta.base ta.idx ta.scale 1 ta.disp)
        (br-fl! b mo.mir-op-jcc-local 3 2 lhi)
        (fp-ins! b fw mo.mir-fp-cvt-f2i dr 0 0 0 0 0)
        (br-fl! b mo.mir-op-jcc-local mo.mir-cc-jmp-local 2 ldn)
        (br-fl! b mo.mir-op-local 0 2 lhi)
        (fp-ins! b fw mo.mir-fp-arith 0 ta.base ta.idx ta.scale 5 ta.disp)
        (fp-ins! b fw mo.mir-fp-cvt-f2i dr 0 0 0 0 0)
        (fp-ins! b 8 mo.mir-fp-bts-ri dr 0 0 0 0 63)
        (br-fl! b mo.mir-op-local 0 2 ldn)
        true)
      (let
        [sx : i64
          (match src
            [(Var sid)
              (let
                [sr : i64 (array-ref ctx.regs sid)]
                (pick (xmm-reg? sr) (xmm-idx sr) -1))]
            [_ -1])]
        (if (>= sx 0)
          (fp-ins! b fw mo.mir-fp-cvt-f2i dr sx 0 0 0 0)
          (begin
            (unless (load-fp! b ctx pi src ft 0) (return false))
            (fp-ins! b fw mo.mir-fp-cvt-f2i dr 0 0 0 0 0)))
        true))))

(define (emit-cast!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& c LeafCtx)]
  [pi : bs.CompilerBackendProgramIndex]
  [dr : i64]
  [rs : (& c ir.CompilerIrValue)]
  [fty : (& ast.AstType)]
  [tty : (& ast.AstType)]) : bool
  (let
    [ft : i64 (cty ctx pi fty)]
    [tt : i64 (cty ctx pi tty)]
    [src : (& c ir.CompilerIrValue) (resolve-val ctx rs)]
    (cond
      [(and (ty-b? tt) (not (ty-b? ft)))
        (match (const-val src)
          [(Some raw)
            (mir-mov-ri! b 8 dr (pick (= (mask-w raw (ty-w ft)) 0) 0 1))
            true]
          [(None)
            (let
              [tr : i64
                (match src
                  [(Var sid)
                    (let
                      [sr : i64 (array-ref ctx.regs sid)]
                      (if (>= sr 0)
                        sr
                        (begin
                          (unless (load! b ctx pi src ft dr) (return false))
                          dr)))]
                  [_
                    (unless (load! b ctx pi src ft dr) (return false))
                    dr])]
              (cmp! b mo.mir-op-test-rr (ty-w ft) tr tr 0)
              (alu! b mo.mir-op-setcc 1 5 dr 0 0)
              (mov! b mo.mir-op-mov-zx 1 dr dr 0 0)
              true)])]
      [(< (ty-w ft) (ty-w tt))
        (match src
          [(Var sid)
            (let
              [sr : i64 (array-ref ctx.regs sid)]
              (if (>= sr 0)
                (begin
                  (extend!
                    b
                    sr
                    dr
                    (pick
                      (and
                        (= (array-ref ctx.ld sid) 1)
                        (= ft (array-ref ctx.tys sid)))
                      tt
                      ft))
                  true)
                (begin
                  (unless (load! b ctx pi src ft dr) (return false))
                  (extend! b dr dr ft)
                  true)))]
          [_ (load! b ctx pi src ft dr)])]
      [else (load! b ctx pi src tt dr)])))

(define (note-callee-ipra!
  [ctx : (& LeafCtx)]
  [clob : (&mut ClobberAcc)]
  [csym : (& str)]) : unit
  (when (str.eq csym "__chkstk") (return unit))
  (let
    [res : i64
      (x64_ipra.mir-ipra-lookup-callee-clobber ctx.ipra-ctx csym ctx.cur-scc)]
    (if (< res 0)
      (set! clob.fail-closed? true)
      (begin
        (set! clob.gp (bit-or clob.gp (bit-and res 65535)))
        (set! clob.xmm (bit-or clob.xmm (bit-and (shr res 16) 65535)))))))

;; Copy `size` bytes of a SysV memory-class argument from the address held by
;; `arg` into outgoing `[%rsp + dst-off]`, preserving all live GP and XMM homes.
(define (emit-private-memory-call-arg!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& c LeafCtx)]
  [pi : bs.CompilerBackendProgramIndex]
  [arg : (& c ir.CompilerIrValue)]
  [dst-off : i64]
  [size : i64]) : bool
  (when
    (or (<= size 0) (< dst-off 0) (not (imm32? (+ dst-off size))))
    (return false))
  (let
    [rv : (& c ir.CompilerIrValue) (resolve-val ctx arg)]
    [free-gp : i64 (ctx-free-mask ctx)]
    [sa : MirAddr (no-addr)]
    [src-emerg? : bool false]
    [src-emerg-reg : i64 -1]
    (match rv
      [(Var id)
        (let
          [sr : i64 (array-ref ctx.regs id)]
          (cond
            [(deferred? ctx id)
              (let
                [da : MirAddr (array-ref ctx.daddr id)]
                (if (and
                  (not da.extern?)
                  (!= da.base mo.mir-rip-reg)
                  (imm32? (+ da.disp size)))
                  (set! sa da)
                  (let
                    [sreg : i64 (first-free free-gp)]
                    (when
                      (< sreg 0)
                      (when (= ctx.emerg-off no-slot) (return false))
                      (set! sreg r-r10)
                      (set! src-emerg? true)
                      (set! src-emerg-reg sreg)
                      (rsp-store-r! b sreg ctx.emerg-off))
                    (lea-addr! b sreg da)
                    (set! sa (MirAddr true false sreg no-reg 0 0)))))]
            [(gp-reg? sr) (set! sa (MirAddr true false sr no-reg 0 0))]
            [else
              (let
                [sreg : i64 (first-free free-gp)]
                (when
                  (< sreg 0)
                  (when (= ctx.emerg-off no-slot) (return false))
                  (set! sreg r-r10)
                  (set! src-emerg? true)
                  (set! src-emerg-reg sreg)
                  (rsp-store-r! b sreg ctx.emerg-off))
                (unless (load! b ctx pi rv 8 sreg) (return false))
                (set! sa (MirAddr true false sreg no-reg 0 0)))]))]
      [_
        (let
          [sreg : i64 (first-free free-gp)]
          (when
            (< sreg 0)
            (when (= ctx.emerg-off no-slot) (return false))
            (set! sreg r-r10)
            (set! src-emerg? true)
            (set! src-emerg-reg sreg)
            (rsp-store-r! b sreg ctx.emerg-off))
          (unless (load! b ctx pi rv 8 sreg) (return false))
          (set! sa (MirAddr true false sreg no-reg 0 0)))])
    (when (or (not sa.ok) (not (imm32? (+ sa.disp size)))) (return false))
    (let
      [free-xmm : i64
        (bit-and (pick ctx.win? 0x003f 0xffff) (bit-not ctx.used-xmm))]
      [xscr : i64
        (if (!= (bit-and free-xmm (shl 1 15)) 0)
          15
          (pick-copy-xmm free-xmm))]
      [sa-mask : i64 (addr-mask sa)]
      [gscr : i64 (first-free (bit-and free-gp (bit-not sa-mask)))]
      [gp-emerg? : bool false]
      [gp-emerg-reg : i64 -1]
      [gp-emerg-off : i64 (pick src-emerg? (+ ctx.emerg-off 8) ctx.emerg-off)]
      [dst-base : MirAddr (MirAddr true false r-rsp no-reg 0 0)]
      [off : i64 0]
      (when
        (>= xscr 0)
        (while (>= (- size off) 16)
          (mem!
            b
            mo.mir-op-load-xmm
            16
            xscr
            sa.base
            sa.idx
            sa.scale
            0
            (+ sa.disp off))
          (store-xmm! b xscr dst-base (+ dst-off off))
          (+= off 16)))
      (while (< off size)
        (let
          [c : i64 (be_copy.compiler-backend-copy-chunk-size (- size off))]
          (cond
            [(>= gscr 0)
              (mem!
                b
                mo.mir-op-load
                c
                gscr
                sa.base
                sa.idx
                sa.scale
                0
                (+ sa.disp off))
              (mem! b mo.mir-op-store-r c no-reg r-rsp gscr 0 0 (+ dst-off off))
              (+= off c)]
            [(and (>= xscr 0) (or (= c 8) (= c 4)))
              (fp-load-addr!
                b
                c
                xscr
                (MirAddr true false sa.base sa.idx sa.scale (+ sa.disp off)))
              (fp-store-addr!
                b
                c
                (MirAddr true false r-rsp no-reg 0 (+ dst-off off))
                xscr)
              (+= off c)]
            [else
              (when (= ctx.emerg-off no-slot) (return false))
              (set!
                gp-emerg-reg
                (cond
                  [(= (bit-and sa-mask (shl 1 r-r10)) 0) r-r10]
                  [(= (bit-and sa-mask (shl 1 r-r11)) 0) r-r11]
                  [else r-rax]))
              (set! gp-emerg? true)
              (set! gscr gp-emerg-reg)
              (rsp-store-r! b gp-emerg-reg gp-emerg-off)])))
      (when gp-emerg? (rsp-load! b gp-emerg-reg gp-emerg-off)))
    (when src-emerg? (rsp-load! b src-emerg-reg ctx.emerg-off))
    true))

(define (emit-call-args-core!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& c LeafCtx)]
  [fa : abi.CompilerRegTargetAbi]
  [conv : abi.CompilerCallConvention]
  [pi : bs.CompilerBackendProgramIndex]
  [ptypes : (& ast.AstTypeList)]
  [c-abi? : bool]
  [args : (& c ir.CompilerIrCallArgs)]
  [start-reg : i64]
  [stack-base : i64]
  [clob-gp : i64]
  [callee : (& c ir.CompilerIrValue)]
  [load-callee? : bool]
  [base : (& c ir.CompilerIrValue)]
  [save-base-off : i64]) : bool
  (let
    [ac : i64 (ir.compiler-ir-call-args-count args)]
    [sysv? : bool (abi.compiler-abi-aggregate-eightbyte-classes? fa conv)]
    [pm : ParMoves (par-new (+ (* ac 2) 2))]
    [pos : (__tl_dyn-array i64)
      (if (> ac 0)
        (__tl_make-array i64 (* ac 2))
        (__tl_make-array i64 0))]
    (when
      (> ac 0)
      (let
        [_ : i64
          (call-words-from
            ctx.bases
            fa
            conv
            c-abi?
            pi
            ptypes
            args
            (& ctx.tys)
            ac
            start-reg
            (&mut pos))]
        unit))
    (for [i (it.range 0 ac)]
      (let
        [p0 : i64 (array-ref pos (* i 2))]
        [av : ir.CompilerIrValue (call-arg-at args i)]
        (when (= p0 -1) (continue))
        (match (& av)
          [(Var id)
            (when
              (= (array-ref ctx.tys id) 0)
              (set! av (ir.CompilerIrValue.Unit)))]
          [_ unit])
        (when
          (pos-is-mem? p0)
          (let
            [msz : i64
              (if c-abi?
                (c-mem-arg-size sysv? c-abi? args i ac)
                (private-mem-arg-size ctx.bases sysv? c-abi? ptypes i))]
            (unless
              (and
                (> msz 0)
                (emit-private-memory-call-arg!
                  b
                  ctx
                  pi
                  (& av)
                  (+ stack-base (* (pos-mem-idx p0) 8))
                  msz))
              (return false)))
          (continue))
        (when
          (vgrp? (& ctx.tys) (& av))
          (match (& av)
            [(Var sid)
              (for [k (it.range 0 2)]
                (let
                  [ck : i64 (array-ref pos (+ (* i 2) k))]
                  [dk : i64
                    (cond [(pos-is-gp? ck) 0] [(pos-is-xmm? ck) 2] [else 1])]
                  [dv : i64
                    (cond
                      [(pos-is-gp? ck)
                        (abi.compiler-abi-gp-arg-register-id fa conv ck)]
                      [(pos-is-xmm? ck)
                        (let
                          [xr : i64
                            (abi.compiler-abi-float-arg-register-id
                              fa
                              conv
                              (pos-xmm-idx ck))]
                          (pick (>= xr 32) (- xr 32) -1))]
                      [else (+ stack-base (* (pos-stk-idx ck) 8))])]
                  (unless
                    (and
                      (or (= dk 1) (>= dv 0))
                      (par-add-gword! (&mut pm) ctx dk dv sid k))
                    (return false))))]
            [_ (return false)])
          (continue))
        (let
          [arg-t : i64
            (cond
              [(< i ptypes.len)
                (let
                  [pt : ast.AstType
                    (ast.ast-type-segment-bases-get
                      ctx.bases
                      (array-ref ptypes.slots i))]
                  [tt : i64
                    (match (& pt)
                      [(Char) (pick c-abi? 17 33)]
                      [_ (ty-of ctx.bases pi (& pt) false)])]
                  (pick (!= tt 0) tt 24))]
              [c-abi? (c-arg-ty ctx (& av))]
              [else 24])]
          [f32? : bool (and (ty-f? arg-t) (= (ty-w arg-t) 4))]
          [dki : i64
            (cond [(pos-is-gp? p0) 0] [(pos-is-xmm? p0) 2] [f32? 3] [else 1])]
          [dvi : i64
            (cond
              [(pos-is-gp? p0) (abi.compiler-abi-gp-arg-register-id fa conv p0)]
              [(pos-is-xmm? p0)
                (let
                  [xr : i64
                    (abi.compiler-abi-float-arg-register-id
                      fa
                      conv
                      (pos-xmm-idx p0))]
                  (pick (>= xr 32) (- xr 32) -1))]
              [else (+ stack-base (* (pos-stk-idx p0) 8))])]
          (when (and (or (= dki 0) (= dki 2)) (< dvi 0)) (return false))
          (unless
            (par-add-val! (&mut pm) ctx dki dvi arg-t (resolve-val ctx (& av)))
            (return false)))))
    (when
      load-callee?
      (unless
        (par-add-val! (&mut pm) ctx 0 r-r11 8 (resolve-val ctx callee))
        (return false)))
    (when
      (>= save-base-off 0)
      (unless
        (par-add-val! (&mut pm) ctx 1 save-base-off 8 (resolve-val ctx base))
        (return false)))
    (par-flush! b ctx pi (&mut pm) (bit-or clob-gp (ctx-free-mask ctx)))))

(define (emit-call-args!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& c LeafCtx)]
  [fa : abi.CompilerRegTargetAbi]
  [pi : bs.CompilerBackendProgramIndex]
  [name : i64]
  [args : (& c ir.CompilerIrCallArgs)]
  [ret-ty : (& ast.AstType)]
  [stack-base : i64]
  [tail-direct? : bool]) : bool
  (let
    [no-val : ir.CompilerIrValue (ir.CompilerIrValue.Unit)]
    (emit-call-args-base!
      b
      ctx
      fa
      pi
      name
      args
      ret-ty
      stack-base
      tail-direct?
      (& no-val)
      -1)))

;; `emit-call-args!`, with `base` stored at `save-base-off` when that is >= 0.
(define (emit-call-args-base!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& c LeafCtx)]
  [fa : abi.CompilerRegTargetAbi]
  [pi : bs.CompilerBackendProgramIndex]
  [name : i64]
  [args : (& c ir.CompilerIrCallArgs)]
  [ret-ty : (& ast.AstType)]
  [stack-base : i64]
  [tail-direct? : bool]
  [base : (& c ir.CompilerIrValue)]
  [save-base-off : i64]) : bool
  (let
    [conv : abi.CompilerCallConvention
      (regalloc.compiler-reg-direct-call-convention name)]
    [ptypes : ast.AstTypeList
      (direct-call-ptypes pi name (ir.compiler-ir-call-args-count args))]
    [c-abi? : bool
      (bo.compiler-backend-extern-call-info-c-abi?
        (bo.compiler-backend-index-extern-call-info pi name))]
    [clob-gp : i64
      (if tail-direct?
        caller-gp-mask
        (bit-and
          (regalloc.compiler-reg-ipra-call-clobber-packed fa name args ret-ty)
          caller-gp-mask))]
    [no-val : ir.CompilerIrValue (ir.CompilerIrValue.Unit)]
    (emit-call-args-core!
      b
      ctx
      fa
      conv
      pi
      (& ptypes)
      c-abi?
      args
      0
      stack-base
      clob-gp
      (& no-val)
      false
      base
      save-base-off)))

;; What a variadic C callee expects beside its arguments: on SysV, the count of
;; XMM registers used in %al; on Win64, each variadic float in the GP register
;; of its position too.
(define (emit-varargs-pre!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& LeafCtx)]
  [fa : abi.CompilerRegTargetAbi]
  [pi : bs.CompilerBackendProgramIndex]
  [name : i64]
  [args : (& ir.CompilerIrCallArgs)]) : unit
  (let
    [fixed : i64
      (bc.compiler-backend-extern-call-info-fixed-count
        (bo.compiler-backend-index-extern-call-info pi name))]
    (when (< fixed 0) (return unit))
    (let
      [ac : i64 (ir.compiler-ir-call-args-count args)]
      [al? : bool (abi.compiler-abi-varargs-vector-count-in-al? fa (Platform))]
      [pos : (__tl_dyn-array i64) (__tl_make-array i64 (* ac 2))]
      [_ : i64 (call-words ctx.bases fa pi name args (& ctx.tys) ac (&mut pos))]
      [vecs : i64 0]
      (for [i (it.range 0 ac)]
        (let
          [c : i64 (array-ref pos (* i 2))]
          (when
            (pos-is-xmm? c)
            (+= vecs 1)
            (when
              (and (not al?) (>= i fixed))
              (fp-x2g!
                b
                8
                (abi.compiler-abi-gp-arg-register-id
                  fa
                  (Platform)
                  (pos-xmm-idx c))
                (-
                  (abi.compiler-abi-float-arg-register-id
                    fa
                    (Platform)
                    (pos-xmm-idx c))
                  32))))))
      (when al? (mov! b mo.mir-op-mov-ri 4 r-rax 0 0 vecs)))))

;; The registers reading `v` reads: a deferred value's address leaves its home
;; unwritten (as `busy-build` counts it).
(define (read-mask [ctx : (& LeafCtx)] [v : i64]) : i64
  (let
    [a : MirAddr (array-ref ctx.daddr v)]
    (pick a.ok (bit-or (reg-bit a.base) (reg-bit a.idx)) (home-mask ctx v))))

;; Home `v`, used once, as an argument of the call `ci`, in its argument
;; register `a` when the block loads it and nothing from that load through the
;; call reads or writes `a`.
(define (arg-home!
  [ctx : (&mut LeafCtx)]
  [ins : (& ir.CompilerIrInstrSeq)]
  [lo : i64]
  [ci : i64]
  [v : i64]
  [a : i64]) : unit
  (let
    [m : i64 (reg-bit a)]
    [t : i64 (array-ref ctx.tys v)]
    [k : i64 ci]
    (when
      (or
        (not (gp-reg? (array-ref ctx.regs v)))
        (= a ctx.s1)
        (= a ctx.s2)
        (!= (array-ref ctx.uses v) 1)
        (grp? t)
        (ty-f? t)
        (= (ty-w t) 0))
      (return unit))
    (while (>= k lo)
      (let
        [in (& (array-ref ins.slots k))]
        [d : i64 (ir.compiler-ir-instr-dst in)]
        [n : i64 (live.compiler-live-instr-use-ids! in)]
        [ids : (__tl_dyn-array i64) (live.compiler-live-instr-ids)]
        (when
          (= d v)
          (match in
            [(Load _ _ _)
              (set! (array-ref ctx.regs v) a)
              (set! ctx.used (bit-or ctx.used m))]
            [_ unit])
          (return unit))
        ;; Plain code between, which names no register but its homes.
        (when
          (or
            (< n 0)
            (!= (fixed-regs in) 0)
            (match in
              [(or (Load _ _ _) (Gep _ _ _ _) (BinOp _ _ _ _ _)) false]
              [_ (!= k ci)])
            (and
              (>= d 0)
              (not (deferred? ctx d))
              (!= (bit-and m (read-mask ctx d)) 0)))
          (return unit))
        (for [j (it.range 0 n)]
          (when
            (!= (bit-and m (read-mask ctx (array-ref ids j))) 0)
            (return unit)))
        (-= k 1)))))

(define (count-var-defs
  [vars : i64]
  [params : (& ir.CompilerIrParamSeq)]
  [seq : (& ir.CompilerIrBlockSeq)]) : (__tl_dyn-array i64)
  (let
    [defs : (__tl_dyn-array i64) (__tl_make-array i64 vars)]
    (for [p (it.range 0 params.len)]
      (match (& (array-ref params.slots p))
        [(Param _ _ pid) (when (var-ok? pid vars) (+= (array-ref defs pid) 1))]))
    (for [bi (it.range 0 seq.len)]
      (match (& (array-ref seq.slots bi))
        [(Block _ ins)
          (for [i (it.range 0 ins.len)]
            (let
              [d : i64 (ir.compiler-ir-instr-dst (& (array-ref ins.slots i)))]
              (when (var-ok? d vars) (+= (array-ref defs d) 1))))]))
    defs))

;; For a single-def, single-use two-word `Pack` immediately preceding an
;; internal direct call, home a non-coalesced word directly in its caller-saved
;; GP arg reg when free across the other call arguments.
(define (pack-arg-home!
  [ctx : (&mut c LeafCtx)]
  [defs : (& (__tl_dyn-array i64))]
  [ins : (& c ir.CompilerIrInstrSeq)]
  [ci : i64]
  [args : (& ir.CompilerIrCallArgs)]
  [ac : i64]
  [ai : i64]
  [v : i64]
  [p0 : i64]
  [fa : abi.CompilerRegTargetAbi]
  [conv : abi.CompilerCallConvention]) : unit
  (let
    [r0 : i64 (array-ref ctx.regs v)]
    [r1 : i64 (array-ref ctx.regs1 v)]
    (when
      (or
        (<= ci 0)
        (not (gp-reg? r0))
        (not (gp-reg? r1))
        (!= (array-ref ctx.uses v) 1)
        (!= (array-ref defs v) 1)
        (not (grp? (array-ref ctx.tys v)))
        (grp-has-sse? (array-ref ctx.tys v))
        (not (abi.compiler-abi-internal? conv))
        (not (pos-is-gp? p0))
        (>= (+ p0 1) (abi.compiler-abi-gp-arg-register-count fa conv)))
      (return unit))
    (match (& (array-ref ins.slots (- ci 1)))
      [(Pack pd ws _)
        (when (or (!= pd v) (!= ws.len 2)) (return unit))
        (let
          [other : i64 0]
          [w0m : i64
            (match (resolve-val ctx (& (array-ref ws.slots 0)))
              [(Var u) (read-mask ctx u)]
              [_ 0])]
          [w1m : i64
            (match (resolve-val ctx (& (array-ref ws.slots 1)))
              [(Var u) (read-mask ctx u)]
              [_ 0])]
          [w0r : i64
            (match (resolve-val ctx (& (array-ref ws.slots 0)))
              [(Var u) (array-ref ctx.regs u)]
              [_ -1])]
          [w1r : i64
            (match (resolve-val ctx (& (array-ref ws.slots 1)))
              [(Var u) (array-ref ctx.regs u)]
              [_ -1])]
          [a0 : i64 (abi.compiler-abi-gp-arg-register-id fa conv p0)]
          [a1 : i64 (abi.compiler-abi-gp-arg-register-id fa conv (+ p0 1))]
          (for [j (it.range 0 ac)]
            (when
              (!= j ai)
              (match (call-arg-at args j)
                [(Var ov) (set! other (bit-or other (read-mask ctx ov)))]
                [_ unit])))
          (when
            (and
              (!= w0r r0)
              (!= a0 ctx.s1)
              (!= a0 ctx.s2)
              (!= a0 r1)
              (= (bit-and (bit-or other w1m) (reg-bit a0)) 0))
            (set! (array-ref ctx.regs v) a0)
            (set! ctx.used (bit-or ctx.used (reg-bit a0)))
            (set! r0 a0))
          (when
            (and
              (!= w1r r1)
              (!= a1 ctx.s1)
              (!= a1 ctx.s2)
              (!= a1 r0)
              (= (bit-and (bit-or other w0m) (reg-bit a1)) 0))
            (set! (array-ref ctx.regs1 v) a1)
            (set! ctx.used (bit-or ctx.used (reg-bit a1)))))]
      [_ unit])))

;; Call arguments, in order, take their argument registers (`arg-home!`).
(define (arg-homes!
  [ctx : (&mut c LeafCtx)]
  [fa : abi.CompilerRegTargetAbi]
  [pi : bs.CompilerBackendProgramIndex]
  [params : (& ir.CompilerIrParamSeq)]
  [seq : (& c ir.CompilerIrBlockSeq)]) : unit
  (let
    [defs : (__tl_dyn-array i64) (__tl_make-array i64 0)]
    (for [bi (it.range 0 seq.len)]
      (let
        [ins (blk-instrs seq bi)]
        (for [ci (it.range 0 ins.len)]
          (match (& (array-ref ins.slots ci))
            [(Call _ name args _)
              (let
                [conv : abi.CompilerCallConvention
                  (regalloc.compiler-reg-direct-call-convention name)]
                [ac : i64 (ir.compiler-ir-call-args-count args)]
                [pos : (__tl_dyn-array i64) (__tl_make-array i64 (* ac 2))]
                [_ : i64
                  (call-words
                    ctx.bases
                    fa
                    pi
                    name
                    args
                    (& ctx.tys)
                    ac
                    (&mut pos))]
                ;; A bump allocation's size is a constant: no Var to home.
                (for [i (it.range 0 ac)]
                  (match (call-arg-at args i)
                    [(Var v)
                      (let
                        [p0 : i64 (array-ref pos (* i 2))]
                        (if (grp? (array-ref ctx.tys v))
                          (when
                            (and
                              (> ci (array-ref ctx.blk-phi-end bi))
                              (= (array-ref ctx.uses v) 1)
                              (pos-is-gp? p0)
                              (pos-is-gp? (array-ref pos (+ (* i 2) 1))))
                            (when
                              (= (array-length defs) 0)
                              (set!
                                defs
                                (count-var-defs
                                  (array-length ctx.regs)
                                  params
                                  seq)))
                            (pack-arg-home!
                              ctx
                              (& defs)
                              ins
                              ci
                              args
                              ac
                              i
                              v
                              p0
                              fa
                              conv))
                          (when
                            (pos-is-gp? p0)
                            (arg-home!
                              ctx
                              ins
                              (array-ref ctx.blk-phi-end bi)
                              ci
                              v
                              (abi.compiler-abi-gp-arg-register-id fa conv p0)))))]
                    [_ unit])))]
            [_ unit]))))))

;; Positive compile-time slot count for an inline fixed zero fill
;; (`tl_mem_fill8(ptr, count > 0, 0)`, Platform conv), or 0.
(define (fixed-zero-fill-count
  [plan : bs.CompilerBackendRuntimePlan]
  [pi : bs.CompilerBackendProgramIndex]
  [name : i64]
  [args : (& ir.CompilerIrCallArgs)]) : i64
  (if (and
    (cbi.compiler-builtin-backend-tl-mem-fill8-id? name)
    (match (regalloc.compiler-reg-direct-call-convention name)
      [(Platform) true]
      [_ false])
    (= (ir.compiler-ir-call-args-count args) 3)
    (str.eq
      (& (bo.compiler-backend-call-symbol-index name plan pi))
      "tl_mem_fill8"))
    (match args
      [(Array values)
        (match (& (array-ref values 1))
          [(I64 count)
            (if (and
              (> count 0)
              (match (& (array-ref values 2))
                [(I64 0) true]
                [_ false]))
              count
              0)]
          [_ 0])]
      [_ 0])
    0))

(define (lower-zero-fill!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& c LeafCtx)]
  [fa : abi.CompilerRegTargetAbi]
  [pi : bs.CompilerBackendProgramIndex]
  [args : (& c ir.CompilerIrCallArgs)]
  [count : i64]) : bool
  (let
    [ptr-arg : ir.CompilerIrValue (call-arg-at args 0)]
    [size-opt? : bool
      (or
        (bs.compiler-backend-state-optimize-for-size? pi.backend-state)
        (and
          ctx.cold?
          (bs.compiler-backend-state-scalar-registers-enabled? pi.backend-state)))]
    (if (and
      (<= count bc.compiler-backend-fixed-zero-fill-store-max-slots)
      (not size-opt?))
      (let
        [ptr-reg : i64 (abi.compiler-abi-gp-arg-register-id fa (Platform) 0)]
        [base : i64
          (let
            [p : i64 (load-ptr! b ctx pi (& ptr-arg) ptr-reg)]
            (if (>= p 0)
              p
              (if (load! b ctx pi (& ptr-arg) 24 ptr-reg)
                ptr-reg
                -1)))]
        [pairs : i64 (/ count 2)]
        (when (< base 0) (return false))
        (when (> pairs 0) (mov! b mo.mir-op-xorps-zero 16 0 0 0 0))
        (for [i (it.range 0 pairs)]
          (mem! b mo.mir-op-store-xmm 16 no-reg base 0 0 0 (* i 16)))
        (when
          (= (% count 2) 1)
          (mem-imm! b mo.mir-op-store-i 8 base no-reg 0 (* (- count 1) 8) 0))
        true)
      (if ctx.win?
        (begin
          (unless (load! b ctx pi (& ptr-arg) 24 r-rcx) (return false))
          (rr! b r-r11 abi.compiler-reg-id-rdi)
          (rr! b abi.compiler-reg-id-rdi r-rcx)
          (mir-mov-ri! b 8 r-rcx count)
          (mov! b mo.mir-op-mov-ri 8 r-rax 0 0 0)
          (br! b mo.mir-op-rep-stosq 0 0)
          (rr! b abi.compiler-reg-id-rdi r-r11)
          true)
        (begin
          (unless
            (load! b ctx pi (& ptr-arg) 24 abi.compiler-reg-id-rdi)
            (return false))
          (mir-mov-ri! b 8 r-rcx count)
          (mov! b mo.mir-op-mov-ri 8 r-rax 0 0 0)
          (br! b mo.mir-op-rep-stosq 0 0)
          true)))))

;; The atomic or volatile helper `imem` on its operands in the argument
;; registers of `conv`, its result in %rax.
(define (emit-inline-mem-op!
  [b : (&mut mo.MirFnBuilder)]
  [fa : abi.CompilerRegTargetAbi]
  [conv : abi.CompilerCallConvention]
  [imem : (& str)]) : unit
  (let
    [ptr-reg : i64 (abi.compiler-abi-gp-arg-register-id fa conv 0)]
    [val-reg : i64 (abi.compiler-abi-gp-arg-register-id fa conv 1)]
    [new-reg : i64 (abi.compiler-abi-gp-arg-register-id fa conv 2)]
    [atomic? : bool (bf.compiler-backend-atomic-call-name? imem)]
    [w : i64 (inline-mem-width imem)]
    (if atomic?
      (cond
        [(bc.compiler-backend-atomic-op-load? imem)
          (mem! b mo.mir-op-load w r-rax ptr-reg no-reg 0 0 0)]
        [(bc.compiler-backend-atomic-op-store? imem)
          (mo.mir-fn-builder-push-instr!
            b
            mo.mir-op-atomic
            w
            0
            val-reg
            ptr-reg
            no-reg
            0
            0
            0)]
        [(bc.compiler-backend-atomic-op-add? imem)
          (mo.mir-fn-builder-push-instr!
            b
            mo.mir-op-atomic
            w
            1
            val-reg
            ptr-reg
            no-reg
            0
            0
            0)]
        [(bc.compiler-backend-atomic-op-fetch-add? (str.copy imem))
          (mov! b mo.mir-op-mov-rr w r-rax val-reg 0 0)
          (mo.mir-fn-builder-push-instr!
            b
            mo.mir-op-atomic
            w
            2
            r-rax
            ptr-reg
            no-reg
            0
            0
            0)]
        [else
          (mov! b mo.mir-op-mov-rr w r-rax val-reg 0 0)
          (mo.mir-fn-builder-push-instr!
            b
            mo.mir-op-atomic
            w
            3
            new-reg
            ptr-reg
            no-reg
            0
            0
            0)])
      (if (bc.compiler-backend-volatile-op-load? (str.copy imem))
        (mem! b mo.mir-op-load w r-rax ptr-reg no-reg 0 0 0)
        (mem! b mo.mir-op-store-r w no-reg ptr-reg val-reg 0 0 0)))))

(define (inline-mem-width [imem : (& str)]) : i64
  (pick
    (or
      (bc.compiler-backend-atomic-i32-call? imem)
      (bc.compiler-backend-volatile-i32-call? imem))
    4
    8))

;; The definition of helper `imem`: its inline form on the incoming arguments.
;; It takes three argument registers at most, the same in both conventions, and
;; no stack, so C enters the same code: on Win64 under `imem`, without a bridge.
(define (commit-inline-mem-fn!
  [bases : i64]
  [target : bs.CompilerBackendTarget]
  [tp : bs.CompilerBackendTargetPolicy]
  [st : bs.CompilerBackendState]
  [pi : bs.CompilerBackendProgramIndex]
  [fname : i64]
  [sym : (& str)]
  [imem : (& str)]
  [ret-ty : (& ast.AstType)]
  [cold? : bool]
  [spans : (& ir.CompilerSourceSpans)]
  [span-index : (& bs.CompilerBackendSourceSpanIndex)]) : i64
  (let
    [b : mo.MirFnBuilder (mo.mir-fn-builder-with-capacity 4)]
    [sink : mo.MirDataSinkHandle
      (mo.mir-data-sink-from-address
        (bs.compiler-backend-state-mir-data-sink-address st))]
    [dbg? : bool (bs.compiler-backend-state-debug-info? st)]
    [fsrc : ir.CompilerMaybeSourceLocation
      (if dbg?
        (bs.compiler-backend-source-span-index-lookup-location
          spans
          span-index
          (ir.compiler-ir-symbol-typed-id fname))
        (ir.CompilerMaybeSourceLocation.No))]
    [rt : i64 (ty-of bases pi ret-ty true)]
    [sections? : bool (bs.compiler-backend-state-function-sections? st target)]
    [drec : mir_dbg.MirDebugFn (dbg-record st pi fname (& fsrc) false 0)]
    (mo.mir-fn-builder-begin-block! (&mut b))
    (mo.mir-fn-builder-note-loc! (&mut b) (dbg-loc span-index (& fsrc)))
    (emit-inline-mem-op! (&mut b) tp.abi (Internal) imem)
    (when (= (bit-and rt 128) 0) (extend! (&mut b) r-rax r-rax rt))
    (br! (&mut b) mo.mir-op-ret 0 0)
    (set!
      b.optional
      (and
        (bs.compiler-backend-state-closed-executable? st)
        (not (bs.compiler-backend-state-archive-runtime? st))
        (bo.compiler-backend-optional-runtime-function? st fname)))
    (unless
      (str.eq sym imem)
      (set! b.debug-fn (c-entry-debug-fn! st))
      (mo.mir-fn-builder-commit! sink imem sections? cold? 1 (& b)))
    (set! b.debug-fn -1)
    (when
      dbg?
      (set!
        b.debug-fn
        (mir_dbg.mir-debug-sink-push-fn! (mo.mir-data-sink-debug sink) drec)))
    (set!
      b.readable-symbol
      (bo.compiler-backend-function-readable-symbol pi fname))
    (mo.mir-fn-builder-commit! sink sym sections? cold? 1 (& b))
    (bit-and (fx.mir-clobbers (& b) 0 b.instrs.len) caller-gp-mask)))

(define (lower-inline-mem!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& c LeafCtx)]
  [fa : abi.CompilerRegTargetAbi]
  [pi : bs.CompilerBackendProgramIndex]
  [name : i64]
  [imem : (& str)]
  [args : (& c ir.CompilerIrCallArgs)]
  [ty : (& ast.AstType)]) : bool
  (let
    [conv : abi.CompilerCallConvention
      (regalloc.compiler-reg-direct-call-convention name)]
    [val-reg : i64 (abi.compiler-abi-gp-arg-register-id fa conv 1)]
    [atomic? : bool (bf.compiler-backend-atomic-call-name? imem)]
    [w : i64 (inline-mem-width imem)]
    (when
      (and
        (not atomic?)
        (not (bc.compiler-backend-volatile-op-load? (str.copy imem)))
        (= (ir.compiler-ir-call-args-count args) 2))
      (let
        [ptr-arg : ir.CompilerIrValue (call-arg-at args 0)]
        [val-arg : ir.CompilerIrValue (call-arg-at args 1)]
        [a : MirAddr (pointee! b ctx pi (& ptr-arg))]
        (when
          a.ok
          (let
            [vh : i64
              (match (resolve-val ctx (& val-arg))
                [(Var id) (pick (deferred? ctx id) -1 (array-ref ctx.regs id))]
                [_ -1])]
            (when
              (and (>= vh 0) (< vh 16))
              (store-addr-r! b w a vh)
              (return true))
            (let
              [vreg : i64
                (cond
                  [(and (!= val-reg a.base) (!= val-reg a.idx)) val-reg]
                  [(and (!= r-rax a.base) (!= r-rax a.idx)) r-rax]
                  [(and (>= ctx.s1 0) (!= ctx.s1 a.base) (!= ctx.s1 a.idx))
                    ctx.s1]
                  [(and (>= ctx.s2 0) (!= ctx.s2 a.base) (!= ctx.s2 a.idx))
                    ctx.s2]
                  [else -1])]
              (when
                (>= vreg 0)
                (unless
                  (load! b ctx pi (& val-arg) (pick (= w 4) 20 24) vreg)
                  (return false))
                (store-addr-r! b w a vreg)
                (return true)))))))
    (unless (emit-call-args! b ctx fa pi name args ty 0 false) (return false))
    (emit-inline-mem-op! b fa conv imem)
    true))

(define (lower-tls-current-arena!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& c LeafCtx)]
  [fa : abi.CompilerRegTargetAbi]
  [pi : bs.CompilerBackendProgramIndex]
  [name : i64]
  [args : (& c ir.CompilerIrCallArgs)]
  [ty : (& ast.AstType)]) : bool
  (let
    [flags : i64
      (bit-or
        (bit-or
          (pick ctx.win? 1 0)
          (pick
            (bs.compiler-backend-state-external-runtime? pi.backend-state)
            2
            0))
        (pick
          (bs.compiler-backend-state-emission-target-policy pi.backend-state).shared-object
          4
          0))]
    (cond
      [(cbi.compiler-builtin-backend-tls-current-arena-load-id? name)
        (mo.mir-fn-builder-push-instr! b mo.mir-op-sys 8 3 0 0 0 0 flags 0)
        true]
      [(cbi.compiler-builtin-backend-tls-current-arena-store-id? name)
        (let
          [conv : abi.CompilerCallConvention
            (regalloc.compiler-reg-direct-call-convention name)]
          [arg0 : i64 (abi.compiler-abi-gp-arg-register-id fa conv 0)]
          (when (< arg0 0) (return false))
          (unless
            (emit-call-args! b ctx fa pi name args ty 0 false)
            (return false))
          (mo.mir-fn-builder-push-instr! b mo.mir-op-sys 8 4 0 arg0 0 0 flags 0)
          true)]
      [else false])))

;; Home the result of an ordinary call, of type `rt`, in `dst`.
(define (store-call-result!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& c LeafCtx)]
  [pi : bs.CompilerBackendProgramIndex]
  [dst : i64]
  [rt : i64]) : bool
  (cond
    [(grp? rt) (emit-gcopy! b ctx pi dst -1 r-rax abi.compiler-reg-id-rdx)]
    [(ty-f? rt) (store-fp-var! b ctx dst rt 0)]
    [(= (bit-and rt 128) 0)
      (if (reg-skip? (array-ref ctx.regs dst))
        true
        (store-var! b ctx dst r-rax))]
    [else true]))

;; Store the lane mask or varying argument `v` of type `t` at `off`(%rsp).
;; XMM15 or %k0 reloads a spilled one: XMM14 or %k7 may hold a later argument,
;; the vector or opmask defined right before the call
;; (`home-adjacent-vectors!`). An opmask fills the first word of its cell.
(define (spmd-store-cell!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& c LeafCtx)]
  [v : (& c ir.CompilerIrValue)]
  [t : i64]
  [lanes : i64]
  [off : i64]) : bool
  (match v
    [(Bool set?)
      (cond
        [(and set? (ty-vk? t) (= lanes 32))
          ;; An 8-byte store sign-extends its immediate.
          (mem-imm! b mo.mir-op-store-i 4 r-rsp no-reg 0 off -1)
          (mem-imm! b mo.mir-op-store-i 4 r-rsp no-reg 0 (+ off 4) 0)]
        [else
          (let
            [ones : i64
              (pick (and (ty-vk? t) (< lanes 32)) (- (shl 1 lanes) 1) -1)]
            (for [k (it.range 0 (/ (home-bytes t) 8))]
              (rsp-store-i! b (pick set? ones 0) (+ off (* k 8)))))])
      true]
    [_
      (let
        [x : i64 (vin-at! b ctx v (pick (ty-vk? t) 0 15))]
        (when (< x 0) (return false))
        (if (ty-vk? t)
          ;; The other code generator reads the whole word.
          (vec-mem! b mo.mir-fp-evex-width vf.kmovq-store x 0 (rsp-addr off))
          (vec-slot-store! b t x off))
        true)]))

;; The register a varying or mask result of type `t` comes back in: XMM0, or %k1
;; for an opmask.
(define (spmd-ret-reg [t : i64]) : i64
  (pick (ty-vk? t) 1 0))

;; A call of an SPMD helper (`VecAbi`). Its types come from the call: a helper
;; of another package has no signature in the program index.
(define (lower-spmd-call!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& c LeafCtx)]
  [fa : abi.CompilerRegTargetAbi]
  [plan : bs.CompilerBackendRuntimePlan]
  [pi : bs.CompilerBackendProgramIndex]
  [clob : (&mut ClobberAcc)]
  [p : (& c ir.CompilerIrInstrSpmdCallPayload)]) : bool
  (let
    [args : ir.CompilerIrCallArgs (bc.compiler-backend-spmd-internal-args p)]
    [ptypes : ast.AstTypeList (bc.compiler-backend-spmd-internal-arg-types p)]
    [no-val : ir.CompilerIrValue (ir.CompilerIrValue.Unit)]
    [csym : String (bo.compiler-backend-call-symbol-index p.callee plan pi)]
    [width : i64 (spmd-width (& p.backend))]
    [block : i64 0]
    (note-callee-ipra! ctx clob (& csym))
    ;; The vectors go first: an Internal argument's register may be the home of
    ;; one, and the block is no argument's home.
    (when
      (> width 0)
      (let
        [none : (__tl_dyn-array i64) (__tl_make-array i64 0)]
        [st : i64
          (call-words-from
            ctx.bases
            fa
            (Internal)
            false
            pi
            (& ptypes)
            (& args)
            (& ctx.tys)
            ptypes.len
            0
            (&mut none))]
        [off : i64 (spmd-block-off st)]
        (set! block off)
        (unless
          (spmd-store-cell!
            b
            ctx
            (& p.active-mask)
            (spmd-mask-ty p)
            p.lanes
            off)
          (return false))
        (for [i (it.range 0 p.args.len)]
          (let
            [t : i64 (spmd-arg-ty p i)]
            (when (= t 0) (continue))
            (+= off width)
            (match (& (array-ref p.args.slots i))
              [(Arg _ v _)
                (unless (spmd-store-cell! b ctx v t p.lanes off) (return false))])))))
    (unless
      (emit-call-args-core!
        b
        ctx
        fa
        (Internal)
        pi
        (& ptypes)
        false
        (& args)
        0
        0
        caller-gp-mask
        (& no-val)
        false
        (& no-val)
        -1)
      (return false))
    ;; Nothing but the call follows: %r10 brought an argument until here.
    (when (> width 0) (lea-addr! b r-r10 (rsp-addr block)))
    (br! b mo.mir-op-call-sym 0 (mo.mir-fn-builder-intern-sym! b (& csym)))
    (match (& p.result)
      [(Unit) true]
      [(Value dst _ ty)
        (let
          [t : i64 (pick (> width 0) (spmd-result-ty p) 0)]
          [dr : i64 (array-ref ctx.regs dst)]
          (cond
            [(= t 0)
              (store-call-result! b ctx pi dst (ty-of ctx.bases pi ty true))]
            [(reg-skip? dr) true]
            [(or (xmm-reg? dr) (k-reg? dr))
              (vmove!
                b
                t
                (pick (ty-vk? t) (k-idx dr) (xmm-idx dr))
                (spmd-ret-reg t))
              true]
            [(= dr reg-spill)
              (vec-slot-store! b t (spmd-ret-reg t) (array-ref ctx.slots dst))
              true]
            [else false]))])))

(define (lower-call!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& c LeafCtx)]
  [fa : abi.CompilerRegTargetAbi]
  [plan : bs.CompilerBackendRuntimePlan]
  [pi : bs.CompilerBackendProgramIndex]
  [clob : (&mut ClobberAcc)]
  [dst : i64]
  [name : i64]
  [args : (& c ir.CompilerIrCallArgs)]
  [ty : (& ast.AstType)]
  [tail-at : i64]) : bool
  (let
    ;; `tail-at`: the MIR block of a tail call, or -1.
    [tail? : bool (>= tail-at 0)]
    [rt : i64 (ty-of ctx.bases pi ty true)]
    [panic-site : i64
      (if (and
        (not tail?)
        (>= dst 0)
        (bo.compiler-backend-stdlib-io-panic-name? pi.backend-state name))
        (lmap.lookup-value-or
          (lmap.get-borrowed (& ctx.sites) (+ (* dst 2) 1))
          -1)
        -1)]
    (when
      (>= panic-site 0)
      (unless (emit-call-args! b ctx fa pi name args ty 0 false) (return false))
      (rr!
        b
        (abi.compiler-abi-gp-arg-register-id fa (Platform) 1)
        (abi.compiler-abi-gp-arg-register-id fa (Internal) 0))
      (emit-abort-call! b ctx pi panic-site 8)
      (return true))
    (let
      [zf-count : i64 (fixed-zero-fill-count plan pi name args)]
      [tls-extern? : bool (bc.compiler-backend-inline-arena-tls? name pi)]
      [imem : String
        (if (or (> zf-count 0) tls-extern?)
          ""
          (bf.compiler-backend-inline-memory-helper pi name))]
      (when
        (or (> zf-count 0) tls-extern? (not (str.eq (& imem) "")))
        (unless
          (cond
            [(> zf-count 0) (lower-zero-fill! b ctx fa pi args zf-count)]
            [tls-extern? (lower-tls-current-arena! b ctx fa pi name args ty)]
            [else (lower-inline-mem! b ctx fa pi name (& imem) args ty)])
          (return false))
        (return
          (if tail?
            (begin
              (when
                (and
                  (!= (bit-and rt 128) 0)
                  (or (= (bit-and ctx.ret-ty 128) 0) ctx.main?))
                (mov! b mo.mir-op-mov-ri 4 r-rax 0 0 0))
              (emit-epilogue! b ctx)
              (br! b mo.mir-op-ret 0 0)
              true)
            (cond
              [(grp? rt)
                (emit-gcopy! b ctx pi dst -1 r-rax abi.compiler-reg-id-rdx)]
              [(= (bit-and rt 128) 0)
                (if (reg-skip? (array-ref ctx.regs dst))
                  true
                  (store-var! b ctx dst r-rax))]
              [else true])))))
    (let
      [none : (__tl_dyn-array i64) (__tl_make-array i64 0)]
      [st : i64
        (call-words
          ctx.bases
          fa
          pi
          name
          args
          (& ctx.tys)
          (ir.compiler-ir-call-args-count args)
          (&mut none))]
      [csym : String (bo.compiler-backend-call-symbol-index name plan pi)]
      [sid : i64 (mo.mir-fn-builder-intern-sym! b (& csym))]
      ;; What an abort writes never reaches the caller of this function.
      (unless
        (bf.compiler-backend-runtime-abort-call? pi name)
        (note-callee-ipra! ctx clob (& csym)))
      ;; Same stack-slot decision as `scan-fn-with-tail`.
      (when
        (and
          tail?
          (direct-tail-ok?
            ctx.bases
            fa
            pi
            (array-ref
              ctx.tail-frame
              (array-ref ctx.order (- tail-at ctx.boff)))
            ctx.in-stack-args
            ctx.has-mem-param?
            name
            (ir.compiler-ir-call-args-count args)
            st))
        (let
          [in-base : i64
            (if ctx.win-framed?
              (+ 16 ctx.sub-bytes)
              (+ (+ 8 (* ctx.saved-cnt 8)) ctx.sub-bytes))]
          (unless
            (emit-call-args! b ctx fa pi name args ty in-base true)
            (return false))
          (emit-epilogue! b ctx)
          (emit-varargs-pre! b ctx fa pi name args)
          (br! b mo.mir-op-jmp-sym 0 sid)
          (return true)))
      (let
        [conv : abi.CompilerCallConvention
          (regalloc.compiler-reg-direct-call-convention name)]
        [sh : i64 (abi.compiler-abi-outgoing-shadow-space fa conv)]
        [c-ret? : bool
          (bo.compiler-backend-extern-call-info-c-abi?
            (bo.compiler-backend-index-extern-call-info pi name))]
        (unless
          (emit-call-args! b ctx fa pi name args ty sh false)
          (return false))
        (emit-varargs-pre! b ctx fa pi name args)
        ;; `cc`: the register, if not 0, whose value an Internal callee returns in
        ;; %rax: the result address, where that is the first argument.
        (br!
          b
          mo.mir-op-call-sym
          (match args
            [(Sret sret)
              (if (and (= sret.index 0) (abi.compiler-abi-internal? conv))
                (abi.compiler-abi-gp-arg-register-id fa conv 0)
                0)]
            [_ 0])
          sid)
        (when
          (bf.compiler-backend-runtime-abort-call? pi name)
          (br! b mo.mir-op-ud2 0 0)
          (return true))
        (when
          (and c-ret? (ty-b? rt))
          (mov! b mo.mir-op-mov-zx 1 r-rax r-rax 0 0))
        (if tail?
          (begin
            (when
              (and
                (!= (bit-and rt 128) 0)
                (or (= (bit-and ctx.ret-ty 128) 0) ctx.main?))
              (mov! b mo.mir-op-mov-ri 4 r-rax 0 0 0))
            (emit-epilogue! b ctx)
            (br! b mo.mir-op-ret 0 0)
            true)
          (store-call-result! b ctx pi dst rt))))))

(define (note-fail-closed! [clob : (&mut ClobberAcc)] [xmm? : bool]) : unit
  (set! clob.gp (bit-or clob.gp caller-gp-mask))
  (when xmm? (set! clob.xmm 0xffff))
  (set! clob.fail-closed? true))

(define (callee-saved-var-reg
  [ctx : (& c LeafCtx)]
  [v : (& c ir.CompilerIrValue)]) : i64
  (match (resolve-val ctx v)
    [(Var id)
      (let
        [r : i64 (array-ref ctx.regs id)]
        (pick (and (>= r 0) (!= (bit-and callee-gp-mask (shl 1 r)) 0)) r -1))]
    [_ -1]))

(define (c-arg-ty [ctx : (& LeafCtx)] [v : (& ir.CompilerIrValue)]) : i64
  (match v
    [(Var id) (pick (!= (array-ref ctx.tys id) 0) (array-ref ctx.tys id) 24)]
    [(F64 _) ty-f64]
    [(Char _) 17]
    [(Bool _) 65]
    [_ 24]))

(define (lower-call-indirect!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& c LeafCtx)]
  [fa : abi.CompilerRegTargetAbi]
  [pi : bs.CompilerBackendProgramIndex]
  [clob : (&mut ClobberAcc)]
  [dst : i64]
  [callee : (& c ir.CompilerIrValue)]
  [args : (& c ir.CompilerIrCallArgs)]
  [ty : (& ast.AstType)]
  [sig : (& ast.AstType)]
  [tail-at : i64]) : bool
  (let
    [tail? : bool (>= tail-at 0)]
    [ptypes : ast.AstTypeList
      (bc.compiler-backend-closure-call-param-types ctx.bases sig)]
    [env-reg : i64 (abi.compiler-abi-gp-arg-register-id fa (Internal) 0)]
    [none : (__tl_dyn-array i64) (__tl_make-array i64 0)]
    [st : i64
      (call-words-from
        ctx.bases
        fa
        (Internal)
        false
        pi
        (& ptypes)
        args
        (& ctx.tys)
        (ir.compiler-ir-call-args-count args)
        1
        (&mut none))]
    [reg-only? : bool
      (and
        tail?
        (= st 0)
        (not
          (array-ref ctx.tail-frame (array-ref ctx.order (- tail-at ctx.boff)))))]
    [rt : i64 (ty-of ctx.bases pi ty true)]
    [known-fn : i64
      (match callee
        [(Function name) name]
        [_ -1])]
    [no-val : ir.CompilerIrValue (ir.CompilerIrValue.Unit)]
    (when (< env-reg 0) (return false))
    (note-fail-closed! clob true)
    (unless
      (emit-call-args-core!
        b
        ctx
        fa
        (Internal)
        pi
        (& ptypes)
        false
        args
        1
        0
        caller-gp-mask
        callee
        (< known-fn 0)
        (& no-val)
        -1)
      (return false))
    (if (>= known-fn 0)
      (let
        [elbl : String
          (bf.compiler-backend-closure-entry-label
            (bs.compiler-backend-symbol-text-index pi known-fn))]
        [sid : i64 (mo.mir-fn-builder-intern-sym! b (& elbl))]
        (mov! b mo.mir-op-mov-ri 8 env-reg 0 0 0)
        (when
          reg-only?
          (emit-epilogue! b ctx)
          (br! b mo.mir-op-jmp-sym 0 sid)
          (return true))
        (br! b mo.mir-op-call-sym 0 sid))
      (begin
        (mem! b mo.mir-op-load 8 env-reg r-r11 no-reg 0 0 8)
        (when
          reg-only?
          (mem! b mo.mir-op-load 8 r-rax r-r11 no-reg 0 0 0)
          (emit-epilogue! b ctx)
          (alu! b mo.mir-op-jmp-r 8 0 0 r-rax 0)
          (return true))
        (mem! b mo.mir-op-call-m 8 0 r-r11 no-reg 0 0 0)))
    (if tail?
      (begin
        (when
          (and
            (!= (bit-and rt 128) 0)
            (or (= (bit-and ctx.ret-ty 128) 0) ctx.main?))
          (mov! b mo.mir-op-mov-ri 4 r-rax 0 0 0))
        (emit-epilogue! b ctx)
        (br! b mo.mir-op-ret 0 0)
        true)
      (store-call-result! b ctx pi dst rt))))

;; Store the registers of a C struct result into the buffer at `direct-base`,
;; or at the address saved at `save-off` when that is negative.
(define (store-c-result-slots!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& LeafCtx)]
  [pi : bs.CompilerBackendProgramIndex]
  [slots : (& ir.CompilerIrCAbiReturnSlotSeq)]
  [direct-base : i64]
  [save-off : i64]) : unit
  (let
    [breg : i64 (pick (>= direct-base 0) direct-base r-r11)]
    [gp-k : i64 0]
    [fp-k : i64 0]
    (when (< direct-base 0) (rsp-load! b r-r11 save-off))
    (for [k (it.range 0 slots.len)]
      (match (& (array-ref slots.slots k))
        [(Slot sty off)
          (let
            [st-ty : i64 (ty-of ctx.bases pi sty false)]
            (if (ty-f? st-ty)
              (begin
                (fp-ins!
                  b
                  (ty-w st-ty)
                  mo.mir-fp-store
                  no-reg
                  breg
                  fp-k
                  0
                  0
                  off)
                (+= fp-k 1))
              (begin
                (mem!
                  b
                  mo.mir-op-store-r
                  (ty-w st-ty)
                  no-reg
                  breg
                  (pick (= gp-k 0) r-rax abi.compiler-reg-id-rdx)
                  0
                  0
                  off)
                (+= gp-k 1))))]))))

;; A direct C call whose struct result arrives in registers.
(define (lower-c-store-result!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& c LeafCtx)]
  [fa : abi.CompilerRegTargetAbi]
  [plan : bs.CompilerBackendRuntimePlan]
  [pi : bs.CompilerBackendProgramIndex]
  [clob : (&mut ClobberAcc)]
  [p : (& c ir.CompilerIrInstrCallCAbiStoreResultPayload)]) : bool
  (let
    [none : (__tl_dyn-array i64) (__tl_make-array i64 0)]
    [st : i64
      (call-words
        ctx.bases
        fa
        pi
        p.name
        (& p.args)
        (& ctx.tys)
        (ir.compiler-ir-call-args-count (& p.args))
        (&mut none))]
    [save-off : i64 (call-out-bytes-from fa (Platform) st)]
    [direct-base : i64 (callee-saved-var-reg ctx (& p.base))]
    [csym : String (bo.compiler-backend-call-symbol-index p.name plan pi)]
    (note-fail-closed! clob true)
    (unless
      (emit-call-args-base!
        b
        ctx
        fa
        pi
        p.name
        (& p.args)
        (& (ast.AstType.Unit))
        (abi.compiler-abi-outgoing-shadow-space fa (Platform))
        false
        (& p.base)
        (pick (< direct-base 0) save-off -1))
      (return false))
    (emit-varargs-pre! b ctx fa pi p.name (& p.args))
    (br! b mo.mir-op-call-sym 0 (mo.mir-fn-builder-intern-sym! b (& csym)))
    (store-c-result-slots! b ctx pi (& p.slots) direct-base save-off)
    true))

(define (lower-call-indirect-c!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& c LeafCtx)]
  [fa : abi.CompilerRegTargetAbi]
  [pi : bs.CompilerBackendProgramIndex]
  [clob : (&mut ClobberAcc)]
  [dst : i64]
  [base : (& c ir.CompilerIrValue)]
  [callee : (& c ir.CompilerIrValue)]
  [args : (& c ir.CompilerIrCallArgs)]
  [ty : (& ast.AstType)]
  [slots : (& ir.CompilerIrCAbiReturnSlotSeq)]
  [store-result? : bool]) : bool
  (let
    [sh : i64 (abi.compiler-abi-outgoing-shadow-space fa (Platform))]
    [empty-pt : ast.AstTypeList (ast.ast-type-list-new)]
    [none : (__tl_dyn-array i64) (__tl_make-array i64 0)]
    [st : i64
      (call-words-from
        ctx.bases
        fa
        (Platform)
        true
        pi
        (& empty-pt)
        args
        (& ctx.tys)
        (ir.compiler-ir-call-args-count args)
        0
        (&mut none))]
    [save-off : i64 (call-out-bytes-from fa (Platform) st)]
    [direct-callee : i64 (callee-saved-var-reg ctx callee)]
    [direct-base : i64
      (if store-result?
        (callee-saved-var-reg ctx base)
        -1)]
    (note-fail-closed! clob true)
    (unless
      (emit-call-args-core!
        b
        ctx
        fa
        (Platform)
        pi
        (& empty-pt)
        true
        args
        0
        sh
        (pick ctx.win? 0x0f07 caller-gp-mask)
        callee
        (< direct-callee 0)
        base
        (if (and store-result? (< direct-base 0))
          save-off
          -1))
      (return false))
    (alu!
      b
      mo.mir-op-call-r
      8
      0
      0
      (pick (>= direct-callee 0) direct-callee r-r11)
      0)
    (if store-result?
      (begin
        (store-c-result-slots! b ctx pi slots direct-base save-off)
        true)
      (let
        [rt : i64 (ty-of ctx.bases pi ty true)]
        (when (ty-b? rt) (mov! b mo.mir-op-mov-zx 1 r-rax r-rax 0 0))
        (cond
          [(ty-f? rt) (store-fp-var! b ctx dst rt 0)]
          [(or (!= (bit-and rt 128) 0) (reg-skip? (array-ref ctx.regs dst)))
            true]
          [else (store-var! b ctx dst r-rax)])))))

(define (lower-syscall!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& c LeafCtx)]
  [pi : bs.CompilerBackendProgramIndex]
  [clob : (&mut ClobberAcc)]
  [dst : i64]
  [args : (& c ir.CompilerIrCallArgs)]) : bool
  (let
    [ac : i64 (ir.compiler-ir-call-args-count args)]
    [sregs : (Array i64 7)
      (array
        r-rax
        abi.compiler-reg-id-rdi
        abi.compiler-reg-id-rsi
        abi.compiler-reg-id-rdx
        abi.compiler-reg-id-r10
        abi.compiler-reg-id-r8
        abi.compiler-reg-id-r9)]
    [pm : ParMoves (par-new ac)]
    (for [i (it.range 1 ac)]
      (let
        [av : ir.CompilerIrValue (call-arg-at args i)]
        (unless
          (par-add-val!
            (&mut pm)
            ctx
            0
            (array-ref sregs i)
            24
            (resolve-val ctx (& av)))
          (return false))))
    (let
      [num : ir.CompilerIrValue (call-arg-at args 0)]
      (unless
        (par-add-val! (&mut pm) ctx 0 r-rax 24 (resolve-val ctx (& num)))
        (return false)))
    (unless
      (par-flush!
        b
        ctx
        pi
        (&mut pm)
        (bit-or caller-gp-mask (ctx-free-mask ctx)))
      (return false))
    (br! b mo.mir-op-sys 0 0)
    (note-fail-closed! clob false)
    (if (reg-skip? (array-ref ctx.regs dst))
      true
      (store-var! b ctx dst r-rax))))

(define (lower-cpuid!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& c LeafCtx)]
  [pi : bs.CompilerBackendProgramIndex]
  [dst : i64]
  [leaf : (& c ir.CompilerIrValue)]
  [subleaf : (& c ir.CompilerIrValue)]
  [reg-index : i64]) : bool
  (let
    [pm : ParMoves (par-new 2)]
    (unless
      (and
        (par-add-val! (&mut pm) ctx 0 r-rcx 24 (resolve-val ctx subleaf))
        (par-add-val! (&mut pm) ctx 0 r-rax 24 (resolve-val ctx leaf))
        (par-flush!
          b
          ctx
          pi
          (&mut pm)
          (bit-or caller-gp-mask (ctx-free-mask ctx))))
      (return false))
    (rr! b r-r11 abi.compiler-reg-id-rbx)
    (br! b mo.mir-op-sys 1 0)
    (cond
      [(= reg-index 0) unit]
      [(= reg-index 1)
        (mov! b mo.mir-op-mov-rr 4 r-rax abi.compiler-reg-id-rbx 0 0)]
      [(= reg-index 2) (mov! b mo.mir-op-mov-rr 4 r-rax r-rcx 0 0)]
      [(= reg-index 3)
        (mov! b mo.mir-op-mov-rr 4 r-rax abi.compiler-reg-id-rdx 0 0)]
      [else (mov! b mo.mir-op-mov-ri 8 r-rax 0 0 0)])
    (rr! b abi.compiler-reg-id-rbx r-r11)
    (if (reg-skip? (array-ref ctx.regs dst))
      true
      (store-var! b ctx dst r-rax))))

(define (lower-xgetbv!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& c LeafCtx)]
  [pi : bs.CompilerBackendProgramIndex]
  [dst : i64]
  [idx : (& c ir.CompilerIrValue)]) : bool
  (unless (load! b ctx pi idx 24 r-rcx) (return false))
  (br! b mo.mir-op-sys 2 0)
  (alu! b mo.mir-op-shift-imm 8 mo.mir-shift-shl abi.compiler-reg-id-rdx 0 32)
  (alu! b mo.mir-op-alu-rr 8 mo.mir-alu-or r-rax abi.compiler-reg-id-rdx 0)
  (if (reg-skip? (array-ref ctx.regs dst))
    true
    (store-var! b ctx dst r-rax)))

;; Target the same argument-free bump stub as the textual emitter.
(define (lower-fast-alloc!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& c LeafCtx)]
  [pi : bs.CompilerBackendProgramIndex]
  [clob : (&mut ClobberAcc)]
  [dst : i64]
  [size : i64]) : bool
  (let
    [sym : String (bc.compiler-backend-fast-alloc-symbol pi.backend-state size)]
    (note-callee-ipra! ctx clob (& sym))
    (br! b mo.mir-op-call-sym 0 (mo.mir-fn-builder-intern-sym! b (& sym)))
    (if (reg-skip? (array-ref ctx.regs dst))
      true
      (store-var! b ctx dst r-rax))))

(define (alloc-zero-count [seq : (& ir.CompilerIrBlockSeq)]) : i64
  (let
    [n : i64 0]
    (for [bi (it.range 0 seq.len)]
      (match (& (array-ref seq.slots bi))
        [(Block _ instrs)
          (for [j (it.range 1 instrs.len)]
            (when
              (be_prepare.compiler-backend-alloc-zero-pair?
                (& (array-ref instrs.slots (- j 1)))
                (& (array-ref instrs.slots j)))
              (+= n 1)))]))
    n))

;; Whether `ins` shifts by a constant its operand's width rules out, which
;; traps as the same count in a var does.
(define (const-shift-traps? [bases : i64] [ins : (& ir.CompilerIrInstr)]) : bool
  (match ins
    [(BinOp _ op _ (I64 c) ty)
      (and
        (ir.compiler-ir-binop-shift? op)
        (not
          (be_prepare.compiler-backend-shift-count-valid-typed?
            bases
            c
            (ir.compiler-ir-binop-shift-count-type op)
            (& (ir-ty ty)))))]
    [_ false]))

;; Abort sites of `seq`: BoundsCheck label `l` -> key `2l`, Div/Mod, trapping
;; shift, or stdlib.io/panic dst `d` -> `2d+1`; value `path-id << 32 | row location`.
(define (abort-site-key
  [bases : i64]
  [st : bs.CompilerBackendState]
  [ins : (& ir.CompilerIrInstr)]) : i64
  (match ins
    [(BoundsCheck _ _ l) (* l 2)]
    [(VectorShuffle p) (+ (* p.dst 2) 1)]
    [(BinOp d (or (Div) (Mod)) _ _ _) (+ (* d 2) 1)]
    [(BinOp d _ _ (I64 _) _)
      (pick (const-shift-traps? bases ins) (+ (* d 2) 1) -1)]
    [(BinOp d op _ _ _)
      (pick (ir.compiler-ir-binop-shift? op) (+ (* d 2) 1) -1)]
    [(Call d name _ _)
      (if (and (>= d 0) (bo.compiler-backend-stdlib-io-panic-name? st name))
        (+ (* d 2) 1)
        -1)]
    [_ -1]))

;; `path-id << 32 | row location`, or -1 without a file.
(define (abort-location-val [path-id : i64] [span : (& ast.AstSourceSpan)]) : i64
  (if (> path-id 0)
    (bit-or
      (shl path-id 32)
      (be_debug.compiler-backend-abort-row-location
        (ast.ast-source-span-start-line (deref span))
        (ast.ast-source-span-start-col (deref span))))
    -1))

(define (abort-site-val!
  [sites : (&mut lmap.Map)]
  [key : i64]
  [spans : (& ir.CompilerSourceSpans)]
  [ispans : (& ir.CompilerSourceSpansInstrEntryList)]
  [linked? : bool]
  [fname : i64]
  [ins : (& ir.CompilerIrInstr)]) : i64
  (match (if linked?
    (ir.compiler-source-spans-instr-entries-lookup-site
      ispans
      (ir.compiler-ir-symbol-typed-id fname)
      ins)
    (ir.compiler-source-spans-lookup-instr-site
      spans
      (ir.compiler-ir-symbol-typed-id fname)
      ins))
    [(Some loc) (abort-location-val loc.path-id (& loc.span))]
    [(UnsignedIndex loc)
      (lmap.insert-ref! sites (bit-not key) 1)
      (abort-location-val loc.path-id (& loc.span))]
    [(No) -1]))

;; Append the record of the bounds check `label` to `earlier`.
(define (note-earlier-checks!
  [ispans : (& ir.CompilerSourceSpansInstrEntryList)]
  [fname : i64]
  [label : i64]
  [key : i64]
  [sites : (&mut lmap.Map)]
  [earlier : (&mut earlier_checks.Vec)]) : unit
  (let
    [record (ir.compiler-source-spans-record ispans fname label)]
    (for [at (it.range 0 record.len)]
      (let
        [entry (& (array-ref record.slots at))]
        (earlier_checks.push-ref!
          earlier
          (EarlierCheck
            key
            (cast entry.offset : i64)
            (abort-location-val entry.path-id (& entry.span))))
        (when
          entry.unsigned-index?
          (lmap.insert-ref! sites (* -2 earlier.len) 1))))))

(define (abort-sites!
  [bases : i64]
  [st : bs.CompilerBackendState]
  [spans : (& ir.CompilerSourceSpans)]
  [span-index : (& bs.CompilerBackendSourceSpanIndex)]
  [ispans : (& ir.CompilerSourceSpansInstrEntryList)]
  [ispans-ready? : bool]
  [ispan-head : i64]
  [fname : i64]
  [seq : (& ir.CompilerIrBlockSeq)]
  [scan : (&mut ScanInfo)]
  [sb : (& (__tl_dyn-array i64))]
  [win? : bool]
  [earlier : (&mut earlier_checks.Vec)]) : lmap.Map
  (let
    [m : lmap.Map (lmap.with-capacity 4)]
    [linked? : bool (bs.compiler-backend-instr-span-index-linked? span-index)]
    [has-spans? : bool
      (if linked?
        (>= ispan-head 0)
        (> (ir.compiler-source-spans-instr-count spans) 0))]
    (unless (or win? has-spans?) (return m))
    (let
      [lazy-ispans : ir.CompilerSourceSpansInstrEntryList
        (ir.compiler-source-spans-instr-entry-list-empty false)]
      [loaded? : bool ispans-ready?]
      (for [bi (it.range 0 seq.len)]
        (let
          [instrs (blk-instrs seq bi)]
          (for [ii (it.range 0 instrs.len)]
            (let
              [ins (& (array-ref instrs.slots ii))]
              [key (abort-site-key bases st ins)]
              [panic-call? : bool
                (match ins
                  [(Call _ _ _ _) true]
                  [_ false])]
              (when
                (or (< key 0) (and panic-call? (not has-spans?)))
                (continue))
              ;; Include plain calls (-1) for Win64 frame planning. Proven shifts
              ;; and strength-reduced divides do not emit a guard.
              (when
                win?
                (match ins
                  [(BinOp d op _ (Var v) _)
                    (when
                      (and
                        (ir.compiler-ir-binop-shift? op)
                        (shift-proven? sb v (ty-w (array-ref scan.var-tys d))))
                      (continue))]
                  [(BinOp d (or (Div) (Mod)) _ (I64 n) _)
                    (let
                      [t (array-ref scan.var-tys d)]
                      [v (norm-imm n t)]
                      ;; Every non-zero unsigned constant divisor and every
                      ;; signed constant divisor other than 0/-1 is lowered by
                      ;; `emit-const-divmod!` without a guard call.
                      (when
                        (and (!= v 0) (or (= (ty-s t) 0) (!= v -1)))
                        (continue)))]
                  [_ unit]))
              (let
                [v : i64
                  (if (not has-spans?)
                    -1
                    (begin
                      (when
                        (and linked? (not loaded?))
                        (set!
                          lazy-ispans
                          (bs.compiler-backend-function-instr-spans-from-head
                            spans
                            span-index
                            ispan-head))
                        (set! loaded? true))
                      (if ispans-ready?
                        (abort-site-val!
                          (&mut m)
                          key
                          spans
                          ispans
                          linked?
                          fname
                          ins)
                        (abort-site-val!
                          (&mut m)
                          key
                          spans
                          (& lazy-ispans)
                          linked?
                          fname
                          ins))))]
                (match ins
                  [(BoundsCheck _ _ label)
                    (if ispans-ready?
                      (note-earlier-checks!
                        ispans
                        fname
                        label
                        key
                        (&mut m)
                        earlier)
                      (note-earlier-checks!
                        (& lazy-ispans)
                        fname
                        label
                        key
                        (&mut m)
                        earlier))]
                  [_ unit])
                ;; The located lookup reserves its own home area. A plain
                ;; symbol can bind outside this object, so honor Platform.
                (when
                  (and win? (not panic-call?) (< v 0) (< scan.max-out-bytes 32))
                  (set! scan.max-out-bytes 32))
                (when
                  (or (>= v 0) (and win? (not panic-call?)))
                  (lmap.insert-ref! (&mut m) key v))))))))
    m))

;; Symbol name for a shared COMDAT immediate-index bounds-abort thunk:
;; `tl_abort_thunk.o.I<k>_<reg>` (`m<abs>` for negative `k`).
(define (oob-const-thunk-sym [r1 : i64] [k : i64]) : String
  (let
    [rname : String (abi.compiler-abi-register-spelling r1)]
    [rshort : String
      (str.substring (& rname) 1 (- (str.string-length (& rname)) 1))]
    [kstr : String
      (if (< k 0)
        (str.concat "m" (& (str.int->string (- 0 k))))
        (str.int->string k))]
    (str.concat
      (& (str.concat "tl_abort_thunk.o.I" (& kstr)))
      (& (str.concat "_" (& rshort))))))

;; Parse `k` from `tl_abort_thunk.o.I<k>_<reg>` when `sym` names one, else None.
(define (parse-oob-const-thunk-imm [sym : (& str)]) : opt64.Option
  (when
    (not (str.is-string-prefix-at sym "tl_abort_thunk.o.I" 0))
    (return (None)))
  (let
    [n : i64 (str.string-length sym)]
    [i : i64 18]
    [neg? : bool false]
    [val : i64 0]
    [digits : i64 0]
    (when
      (and (< i n) (= (str.string-ref sym i) 'm'))
      (set! neg? true)
      (+= i 1))
    (while (< i n)
      (let
        [ch : char (str.string-ref sym i)]
        (cond
          [(and (>= ch '0') (<= ch '9'))
            (set! val (+ (* val 10) (- (cast ch : i64) 48)))
            (+= digits 1)
            (+= i 1)]
          [(= ch '_') (break)]
          [else (return (None))])))
    (if (and (> digits 0) (< i n) (= (str.string-ref sym i) '_'))
      (Some
        (if neg?
          (- 0 val)
          val))
      (None))))

;; Cold abort stub tail: a located site calls `entry-override` (when non-empty)
;; or the object's `.L_tl_abort_<kind>` entry (first two Platform args already
;; set) and records its row; an unlocated one calls the plain handler with no
;; args.
(define (emit-abort-call-entry!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& LeafCtx)]
  [pi : bs.CompilerBackendProgramIndex]
  [site : i64]
  [kind : i64]
  [entry-override : (& str)]) : unit
  (if (< site 0)
    (let
      [sym : String
        (cond
          [(= kind 1) "tl_oob_abort"]
          [(= kind 2) "tl_div_abort"]
          [else "tl_shift_abort"])]
      (let
        [vz? : bool b.vzeroupper?]
        (set! b.vzeroupper? false)
        (br! b mo.mir-op-call-sym 0 (mo.mir-fn-builder-intern-sym! b (& sym)))
        (set! b.vzeroupper? vz?))
      (br! b mo.mir-op-ud2 0 0))
    (let
      [handler : String
        (cond
          [(= kind 1) "tl_oob_abort_at"]
          [(= kind 2) "tl_div_abort_at"]
          [(= kind 4) "tl_shift_abort_at"]
          [else "tl_panic_at"])]
      [st : bs.CompilerBackendState pi.backend-state]
      [path : String
        (bs.compiler-backend-remap-debug-path
          st
          (ci.intern-compat-state-str
            (bs.compiler-backend-state-intern st)
            (shr site 32)))]
      [entry : String
        (cond
          [(> (str.string-length entry-override) 0) (str.copy entry-override)]
          [(or ctx.crypto? ctx.fsec?)
            (cond
              [(= kind 1) "tl_abort_thunk.o.at"]
              [(= kind 2) "tl_abort_thunk.d.at"]
              [(= kind 4) "tl_abort_thunk.s.at"]
              [else "tl_abort_thunk.p.at"])]
          [else (str.concat ".L_tl_abort_" (& handler))])]
      [vz? : bool b.vzeroupper?]
      ;; An abort does not return: no upper-state duty.
      (set! b.vzeroupper? false)
      (br! b mo.mir-op-call-sym 0 (mo.mir-fn-builder-intern-sym! b (& entry)))
      (set! b.vzeroupper? vz?)
      (mo.mir-fn-builder-add-abort-row!
        b
        kind
        (bit-and site 0xffffffff)
        (&
          (str.concat
            ".L_tl_abort_path_"
            (& (bo.compiler-backend-string-label-suffix (& path)))))
        (& path))
      (mo.mir-fn-builder-intern-sym! b (& handler))
      unit)))

(define (emit-abort-call!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& LeafCtx)]
  [pi : bs.CompilerBackendProgramIndex]
  [site : i64]
  [kind : i64]) : unit
  (emit-abort-call-entry! b ctx pi site kind ""))

;; The first entry of `key` in `earlier`, or its length.
(define (earlier-start [earlier : (& earlier_checks.Vec)] [key : i64]) : i64
  (for [at (it.range 0 earlier.len)]
    (when (= (array-ref earlier.slots at).key key) (return at)))
  earlier.len)

;; How many entries of `key` stand at `start`.
(define (earlier-count
  [earlier : (& earlier_checks.Vec)]
  [key : i64]
  [start : i64]) : i64
  (let
    [at : i64 start]
    (while (and (< at earlier.len) (= (array-ref earlier.slots at).key key))
      (+= at 1))
    (- at start)))

;; A widened check failed, with its index in `r1` and its length in `r2`: rerun
;; the checks that ran before it in the source, so the first one that fails
;; aborts with its own index and position. Each has the same length and this
;; index plus a constant, modulo 2^64. Then `r1` is this check's index again.
(define (emit-earlier-checks!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& LeafCtx)]
  [tramps : (&mut phi_tramps.Vec)]
  [tr : PhiTramp]
  [start : i64]
  [r1 : i64]
  [r2 : i64]) : unit
  (let
    [key : i64 (array-ref ctx.earlier.slots start).key]
    [at : i64 start]
    [bias : i64 0]
    (while (and
      (< at ctx.earlier.len)
      (= (array-ref ctx.earlier.slots at).key key))
      (let
        [offset : i64 (array-ref ctx.earlier.slots at).offset]
        [tid : i64 (+ (+ (array-length ctx.order) ctx.boff) tramps.len)]
        (when
          (!= offset bias)
          (lea-addr! b r1 (MirAddr true false r1 no-reg 0 (- offset bias))))
        (set! bias offset)
        (cmp! b mo.mir-op-cmp-rr 8 r1 r2 0)
        (phi_tramps.push-ref!
          tramps
          (PhiTramp tr.from-lbl tr.dst-bi tid true 0 (+ at 1)))
        (br! b mo.mir-op-jcc 3 tid)
        (+= at 1)))
    (when
      (!= bias 0)
      (lea-addr! b r1 (MirAddr true false r1 no-reg 0 (- 0 bias))))))

;; Bounds stubs pass (index, length); div stubs pass the staged dividend
;; (%rax) and divisor register (`aux & 0xff`), normalized from type `aux >> 8`;
;; shift stubs pass the count staged in %rcx, the operand width in bits and
;; whether the count is unsigned. The stub of a widened check first reruns the
;; checks of its record; each of those has a stub of its own, entered with the
;; arguments in place.
(define (emit-abort-stub!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& c LeafCtx)]
  [fa : abi.CompilerRegTargetAbi]
  [pi : bs.CompilerBackendProgramIndex]
  [seq : (& c ir.CompilerIrBlockSeq)]
  [tramps : (&mut phi_tramps.Vec)]
  [tr : PhiTramp]) : bool
  (when
    (> tr.earlier 0)
    (let
      [check (& (array-ref ctx.earlier.slots (- tr.earlier 1)))]
      (when
        (>= check.site 0)
        (mir-mov-ri!
          b
          4
          (abi.compiler-abi-gp-arg-register-id fa (Platform) 3)
          (pick (lmap.contains? (& ctx.sites) (* -2 tr.earlier)) 1 0)))
      (emit-abort-call! b ctx pi check.site 1))
    (return true))
  (match (& (array-ref seq.slots tr.from-lbl))
    [(Block _ instrs)
      (let
        [ins (& (array-ref instrs.slots tr.dst-bi))]
        [key : i64 (abort-site-key ctx.bases pi.backend-state ins)]
        [kind : i64
          (match ins
            [(or (BoundsCheck _ _ _) (VectorShuffle _)) 1]
            [(BinOp _ op _ _ _)
              (if (ir.compiler-ir-binop-shift? op)
                4
                2)]
            [_ 2])]
        [site : i64
          (lmap.lookup-value-or (lmap.get-borrowed (& ctx.sites) key) -1)]
        [r1 : i64 (abi.compiler-abi-gp-arg-register-id fa (Platform) 1)]
        [r2 : i64 (abi.compiler-abi-gp-arg-register-id fa (Platform) 2)]
        [pm : ParMoves (par-new 2)]
        [call-override : String ""]
        [earlier : i64 (earlier-start (& ctx.earlier) key)]
        [rerun? : bool (< earlier ctx.earlier.len)]
        (when (< key 0) (return false))
        (match ins
          [(BoundsCheck _ _ label)
            (be_prepare.compiler-backend-check-bounds-record!
              label
              (earlier-count (& ctx.earlier) key earlier))]
          ;; As in scalar mode, the message has no position and no selector.
          [(VectorShuffle _)
            (emit-abort-call! b ctx pi -1 kind)
            (return true)]
          [_ unit])
        (when
          (or rerun? (>= site 0))
          (match ins
            [(BinOp _ op _ _ ty)
              (when
                (= kind 4)
                (let
                  [cnt-ty : ast.AstType
                    (ir.compiler-ir-binop-shift-count-type op)]
                  [ct : i64 (ty-of ctx.bases pi (& cnt-ty) false)]
                  [r3 : i64
                    (abi.compiler-abi-gp-arg-register-id fa (Platform) 3)]
                  ;; On SysV the flag's register is %rcx: it is written last.
                  (extend! b abi.compiler-reg-id-rcx r1 ct)
                  (mir-mov-ri! b 8 r2 (* (ty-w (cty ctx pi (& (ir-ty ty)))) 8))
                  (mov! b mo.mir-op-mov-ri 8 r3 0 0 (pick (= (ty-s ct) 0) 1 0))
                  (emit-abort-call! b ctx pi site kind)
                  (return true)))]
            [_ unit])
          (match ins
            [(BoundsCheck idx len _)
              (if (= (bit-and tr.aux 1) 0)
                (unless
                  (par-add-val! (&mut pm) ctx 0 r2 24 (resolve-val ctx len))
                  (return false))
                ;; Fused length: reload it from the compared memory operand.
                (let
                  [base : i64 (bit-and (shr tr.aux 8) 0xff)]
                  [rip? : bool (= base mo.mir-rip-reg)]
                  [ix : i64 (pick rip? no-reg (bit-and (shr tr.aux 16) 0xff))]
                  [ireg : i64
                    (match (resolve-val ctx idx)
                      [(Var iid) (array-ref ctx.regs iid)]
                      [_ -1])]
                  [busy : i64
                    (bit-or
                      (bit-or (shl 1 r1) (shl 1 r2))
                      (bit-or
                        (if rip?
                          0
                          (shl 1 base))
                        (bit-or
                          (if (< ix 16)
                            (shl 1 ix)
                            0)
                          (reg-bit ireg))))]
                  [tmp : i64
                    (first-free (bit-and (ctx-free-mask ctx) (bit-not busy)))]
                  (when
                    (< tmp 0)
                    (set!
                      tmp
                      (first-free (bit-and caller-gp-mask (bit-not busy)))))
                  ;; With no free register the length goes straight into its
                  ;; argument register, unless that holds the index.
                  (when (< tmp 0) (set! tmp (pick (= ireg r2) -1 r2)))
                  (when (< tmp 0) (return false))
                  (load8!
                    b
                    tmp
                    (MirAddr
                      true
                      false
                      base
                      ix
                      (pick rip? 0 (bit-and (shr tr.aux 24) 0xff))
                      (if rip?
                        (bit-or
                          (bit-and tr.aux (bit-not 0xffffffff))
                          (bit-and (shr tr.aux 16) 0xffff))
                        (cast (cast (shr tr.aux 32) : i32) : i64))))
                  (when (!= tmp r2) (par-add-loc! (&mut pm) 0 r2 0 tmp))
                  (set!
                    pm.dst-rm
                    (bit-or pm.dst-rm (bit-or (shl 1 r2) (shl 1 tmp))))))
              (match (const-val (resolve-val ctx idx))
                [(Some k)
                  (if (and (imm32? k) (not rerun?))
                    (set! call-override (oob-const-thunk-sym r1 k))
                    (unless
                      (par-add-val! (&mut pm) ctx 0 r1 24 (resolve-val ctx idx))
                      (return false)))]
                [(None)
                  (unless
                    (par-add-val! (&mut pm) ctx 0 r1 24 (resolve-val ctx idx))
                    (return false))])]
            [_
              (par-add-loc! (&mut pm) 0 r1 0 r-rax)
              (par-add-loc! (&mut pm) 0 r2 0 (bit-and tr.aux 0xff))
              (set! pm.dst-rm (bit-or (shl 1 r1) (shl 1 r2)))])
          (unless
            (par-flush!
              b
              ctx
              pi
              (&mut pm)
              (bit-and (ctx-free-mask ctx) (bit-not pm.dst-rm)))
            (return false))
          (when
            (= kind 2)
            (let
              [dt : i64 (shr tr.aux 8)]
              [r3 : i64 (abi.compiler-abi-gp-arg-register-id fa (Platform) 3)]
              (extend! b r1 r1 dt)
              (extend! b r2 r2 dt)
              (mov! b mo.mir-op-mov-ri 8 r3 0 0 (pick (= (ty-s dt) 0) 1 0))))
          (when rerun? (emit-earlier-checks! b ctx tramps tr earlier r1 r2))
          (when
            (and (= kind 1) (>= site 0))
            (mir-mov-ri!
              b
              4
              (abi.compiler-abi-gp-arg-register-id fa (Platform) 3)
              (pick (lmap.contains? (& ctx.sites) (bit-not key)) 1 0))))
        (emit-abort-call-entry! b ctx pi site kind (& call-override))
        true)]))

;; Stub `blk` (row at `row`, if any), or the first of the same code and row
;; (`seen` by first instruction and row: `row << 32 | blk`), as this one's go;
;; checks sit in the framed body, where %rsp is fixed. Line rows stay unshared.
(define (share-abort-stub!
  [b : (&mut mo.MirFnBuilder)]
  [seen : (&mut lmap.Map)]
  [blk : i64]
  [row : i64]) : i64
  (let
    [at : i64 (array-ref b.block-starts.slots blk)]
    [n : i64 (- b.instrs.len at)]
    [h : i64
      (shrink.mix
        (shrink.token-hash (& b.syms) (array-ref b.instrs.slots at))
        (if (< row b.rows.len)
          (array-ref b.rows.slots row).loc
          0))]
    [v : i64 (lmap.lookup-value-or (lmap.get-borrowed seen h) -1)]
    (when
      (and (>= b.locs.len 2) (>= (array-ref b.locs.slots (- b.locs.len 2)) at))
      (return blk))
    (when
      (lmap.insert-if-absent-ref! seen h (bit-or (shl row 32) blk))
      (return blk))
    (let
      [j : i64 (bit-and v 0xffffffff)]
      [y : i64 (array-ref b.block-starts.slots j)]
      (unless
        (and
          (= (array-ref b.block-starts.slots (+ j 1)) (+ y n))
          (all? [k (it.range 0 n)]
            (shrink.same-token?
              (& b.syms)
              (array-ref b.instrs.slots (+ y k))
              (array-ref b.instrs.slots (+ at k))))
          (or
            (= row b.rows.len)
            (shrink.same-row?
              (& (array-ref b.rows.slots (shr v 32)))
              (& (array-ref b.rows.slots row)))))
        (return blk))
      (set! b.instrs.len at)
      (set! b.rows.len row)
      j)))

;; Whatever enters the block of a tramp (tramp 0's is `first`) enters its
;; `mir-blk` instead: a stub `share-abort-stub!` emptied has no label or bytes,
;; and may end the function. A check may be a `jmp` here (`compact-block-xmm!`).
(define (enter-shared-stubs!
  [b : (&mut mo.MirFnBuilder)]
  [first : i64]
  [tramps : (& phi_tramps.Vec)]) : unit
  (for [i (it.range 0 b.instrs.len)]
    (let
      [t : i64 (- (mo.mir-instr-block (& (array-ref b.instrs.slots i))) first)]
      (when
        (and (>= t 0) (< t tramps.len))
        (mo.mir-instr-set-block!
          (&mut (array-ref b.instrs.slots i))
          (array-ref tramps.slots t).mir-blk)))))

;; Jump to a new cold abort stub for instruction `ii` when `cc` fails.
(define (jcc-abort!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& LeafCtx)]
  [tramps : (&mut phi_tramps.Vec)]
  [cc : i64]
  [cur : i64]
  [ii : i64]
  [aux : i64]) : unit
  (let
    [tid : i64 (+ (+ (array-length ctx.order) ctx.boff) tramps.len)]
    (phi_tramps.push-ref!
      tramps
      (PhiTramp (array-ref ctx.order (- cur ctx.boff)) ii tid true aux 0))
    (br! b mo.mir-op-jcc cc tid)))

;; Forward inline copy: 16-byte `movups` chunks through free volatile XMM
;; scratch(es) disjoint from `ctx.used-xmm`, then an 8/4/2/1-byte GP tail. A
;; deferred pointer is addressed in place.
(define (copy-addr!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& c LeafCtx)]
  [pi : bs.CompilerBackendProgramIndex]
  [v : (& c ir.CompilerIrValue)]
  [scr : i64]) : MirAddr
  (match v
    [(Var id) (when (deferred? ctx id) (return (array-ref ctx.daddr id)))]
    [_ unit])
  (let
    [r : i64 (load-ptr! b ctx pi v scr)]
    (if (< r 0)
      (no-addr)
      (MirAddr true false r no-reg 0 0))))

(define (addr-mask [a : MirAddr]) : i64
  (bit-or
    (shl 1 a.base)
    (if (< a.idx 16)
      (shl 1 a.idx)
      0)))

(define (blk-in-loop?
  [ctx : (& LeafCtx)]
  [seq : (& ir.CompilerIrBlockSeq)]
  [bi : i64]) : bool
  (for [k (it.range bi seq.len)]
    (match (& (array-ref seq.slots k))
      [(Block _ instrs)
        (when
          (> instrs.len 0)
          (let
            [back? : bool
              (match (& (array-ref instrs.slots (- instrs.len 1)))
                [(Jump t) (<= (lbl-blk ctx t) bi)]
                [(or (Branch _ t f) (TotalEnumBranch _ t f))
                  (or (<= (lbl-blk ctx t) bi) (<= (lbl-blk ctx f) bi))]
                [_ false])]
            (when back? (return true))))]))
  false)

;; `src` and `dst` are the base registers the thunk reads; see
;; `compiler-backend-copy-thunk-key-xmm-mask` for the key format.
(define (copy-thunk-key
  [size : i64]
  [src : i64]
  [dst : i64]
  [bias : i64]
  [xmm : (& str)]) : String
  (let
    [buf : text_buf.TextBuf
      (text_buf.append (text_buf.empty) (str.int->string size))]
    (set! buf (text_buf.append buf "|"))
    (set! buf (text_buf.append buf (abi.compiler-abi-register-spelling src)))
    (set! buf (text_buf.append buf "|"))
    (set! buf (text_buf.append buf (abi.compiler-abi-register-spelling dst)))
    (set! buf (text_buf.append buf "|"))
    (set! buf (text_buf.append buf (str.int->string bias)))
    (set! buf (text_buf.append buf "|"))
    (text_buf.render (text_buf.append buf (str.copy xmm)))))

;; Pick a free volatile XMM register from `free-xmm`, preferring %xmm2..
;; (preserving integer-only codegen) before reserved scratches %xmm0/%xmm1.
(define (pick-copy-xmm [free-xmm : i64]) : i64
  (let
    [hi : i64 (bit-and free-xmm (bit-not 3))]
    (if (!= hi 0)
      (first-free hi)
      (first-free free-xmm))))

(define (copy-thunk-known?
  [b : (& mo.MirFnBuilder)]
  [st : bs.CompilerBackendState]
  [key : (& str)]) : bool
  (for [i (it.range 0 b.thunk-keys.len)]
    (when (str.eq (& (array-ref b.thunk-keys.slots i)) key) (return true)))
  (be_copy.compiler-backend-copy-thunk-registered? key st))

;; A copy legacy would route to a shared `tl_copy_chunks_N` thunk (same size
;; thresholds and program-wide site census) calls the same thunk, registered
;; with the legacy key and canonical body; its XMM mask joins the summary.
;; A copy whose registers no thunk reads yet moves its addresses into the
;; canonical scratch pair (%r10, %r11 when free, else ctx.s2, ctx.s1) with
;; bias 0 rather than minting a one-shot thunk per (size, sr, dr, bias).
;; Returns 1 when emitted, 0 when the copy stays inline, -1 on failure.
(define (try-copy-thunk!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& c LeafCtx)]
  [pi : bs.CompilerBackendProgramIndex]
  [seq : (& c ir.CompilerIrBlockSeq)]
  [clob : (&mut ClobberAcc)]
  [cur : i64]
  [dv : (& c ir.CompilerIrValue)]
  [sv : (& c ir.CompilerIrValue)]
  [size : i64]) : i64
  (let
    [st : bs.CompilerBackendState pi.backend-state]
    [o2? : bool (bs.compiler-backend-state-scalar-registers-enabled? st)]
    [os? : bool (bs.compiler-backend-state-optimize-for-size? st)]
    [sites : i64
      (cond
        [(or (>= size 64) os? (and o2? (or ctx.cold? (>= size 56)))) 2]
        [(or (>= size 56) (and o2? (>= size 48))) 8]
        [else 32])]
    [free-rot : i64 (bit-and 0x3c (bit-not ctx.used-xmm))]
    (when
      (or
        (= free-rot 0)
        (not ctx.calls?)
        (!= (% size 4) 0)
        (< size 32)
        (< (be_copy.compiler-backend-copy-thunk-size-count st size) sites)
        (>=
          (be_copy.compiler-backend-state-copy-thunk-count st)
          be_copy.compiler-backend-copy-thunk-capacity)
        (<
          size
          (cond
            [(or os? (and o2? ctx.cold?)) 32]
            [(blk-in-loop? ctx seq (array-ref ctx.order (- cur ctx.boff))) 64]
            [else 48])))
      (return 0))
    (let
      [xmm-tag : String
        (if (= free-rot 0x3c)
          "%xmm2-5"
          (abi.compiler-abi-register-spelling
            (+ abi.compiler-reg-id-xmm-base (first-free free-rot))))]
      [b0 : i64 b.instrs.len]
      ;; Prefer the free %r10/%r11 pair across warm, cold, and -Os copies; fall
      ;; back to the function's two scratch registers when %r10 or %r11 is live.
      [pair? : bool (= (bit-and ctx.used 0xc00) 0)]
      [can-canon? : bool (or pair? (and (>= ctx.s1 0) (>= ctx.s2 0)))]
      [cd : i64 (pick pair? 11 ctx.s1)]
      [cs : i64 (pick pair? 10 ctx.s2)]
      [canon? : bool (and os? can-canon?)]
      [s1 : i64 cd]
      [da : MirAddr (copy-addr! b ctx pi dv s1)]
      ;; A thunk reads no %rsp base (its call moves %rsp) nor %rip. At -Os
      ;; canonicalize into scratch registers with zero displacement so sites
      ;; share one thunk per size.
      [plain? : bool
        (and
          (not canon?)
          da.ok
          (= da.idx no-reg)
          (!= da.base r-rsp)
          (< da.base 16))]
      [dr : i64
        (cond
          [(not da.ok) -1]
          [plain? da.base]
          [(< s1 0) -1]
          [else
            (lea-addr! b s1 da)
            s1])]
      [bias : i64 (pick plain? da.disp 0)]
      [s2 : i64 (cond [can-canon? cs] [(= dr s1) ctx.s2] [else s1])]
      [sa : MirAddr
        (if (>= dr 0)
          (copy-addr! b ctx pi sv s2)
          (no-addr))]
      [sr : i64
        (cond
          [(not sa.ok) -1]
          [(and
              (not canon?)
              (= sa.idx no-reg)
              (= sa.disp 0)
              (!= sa.base r-rsp)
              (< sa.base 16))
            sa.base]
          [(< s2 0) -1]
          [else
            (lea-addr! b s2 sa)
            s2])]
      (when (< sr 0) (return -1))
      (let
        [warm-direct? : bool
          (and
            o2?
            (not os?)
            (not ctx.cold?)
            (= bias 0)
            (<
              (+
                (be_copy.compiler-backend-state-copy-thunk-count st)
                b.thunk-keys.len)
              32))]
        (when
          (and
            can-canon?
            (not warm-direct?)
            (not (and (= dr cs) (= sr cd)))
            (not
              (copy-thunk-known?
                b
                st
                (& (copy-thunk-key size sr dr bias (& xmm-tag))))))
          (if (= dr cs)
            (begin
              (if (!= bias 0)
                (lea-addr! b cd (MirAddr true false dr no-reg 0 bias))
                (rr! b cd dr))
              (rr! b cs sr))
            (begin
              (when (!= sr cs) (rr! b cs sr))
              (if (!= bias 0)
                (lea-addr! b cd (MirAddr true false dr no-reg 0 bias))
                (when (!= dr cd) (rr! b cd dr)))))
          (set! sr cs)
          (set! dr cd)
          (set! bias 0)))
      (let
        [srcs : String (abi.compiler-abi-register-spelling sr)]
        [dsts : String (abi.compiler-abi-register-spelling dr)]
        [key : String (copy-thunk-key size sr dr bias (& xmm-tag))]
        [pend : i64 b.thunk-keys.len]
        [n : i64 -1]
        [mask : i64 0]
        (if (be_copy.compiler-backend-copy-thunk-registered? (& key) st)
          (let
            [sym : String
              (be_copy.compiler-backend-copy-thunk-register
                (str.copy (& key))
                ""
                st)]
            (for [i (it.range 15 (str.string-length (& sym)))]
              (set!
                n
                (+
                  (* (pick (< n 0) 0 n) 10)
                  (- (cast (str.string-ref (& sym) i) : i64) 48))))
            (set! mask (bs.compiler-backend-state-copy-thunk-xmm-mask st n)))
          ;; A new thunk is registered at commit: until then its index is the
          ;; next free one after this function's other pending thunks.
          (begin
            (for [i (it.range 0 pend)]
              (when
                (str.eq (& (array-ref b.thunk-keys.slots i)) (& key))
                (set!
                  n
                  (+ (be_copy.compiler-backend-state-copy-thunk-count st) i))
                (set!
                  mask
                  (be_copy.compiler-backend-copy-thunk-key-xmm-mask
                    (& key)
                    (& (array-ref b.thunk-bodies.slots i))))))
            (when
              (< n 0)
              (when
                (>=
                  (+ (be_copy.compiler-backend-state-copy-thunk-count st) pend)
                  be_copy.compiler-backend-copy-thunk-capacity)
                (set! b.instrs.len b0)
                (return 0))
              (let
                [body : String
                  (be_copy.compiler-backend-emit-copy-bytes-chunks-canonical
                    (& dsts)
                    (& srcs)
                    (& xmm-tag)
                    0
                    size
                    bias)]
                (set!
                  n
                  (+ (be_copy.compiler-backend-state-copy-thunk-count st) pend))
                (set!
                  mask
                  (be_copy.compiler-backend-copy-thunk-key-xmm-mask
                    (& key)
                    (& body)))
                (mo.mir-fn-builder-add-thunk! b (& key) (& body))))))
        (if (< mask 0)
          (set! clob.fail-closed? true)
          (set! clob.xmm (bit-or clob.xmm mask)))
        (br!
          b
          mo.mir-op-call-sym
          0
          (mo.mir-fn-builder-intern-sym!
            b
            (& (str.concat "tl_copy_chunks_" (& (str.int->string n))))))
        1))))

(define (emit-copy-bytes!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& c LeafCtx)]
  [pi : bs.CompilerBackendProgramIndex]
  [seq : (& c ir.CompilerIrBlockSeq)]
  [clob : (&mut ClobberAcc)]
  [cur : i64]
  [dv : (& c ir.CompilerIrValue)]
  [sv : (& c ir.CompilerIrValue)]
  [size : i64]) : bool
  (when (<= size 0) (return true))
  (let
    [th : i64 (try-copy-thunk! b ctx pi seq clob cur dv sv size)]
    (when (!= th 0) (return (> th 0))))
  (let
    [da : MirAddr (copy-addr! b ctx pi dv ctx.s1)]
    [sa : MirAddr
      (if da.ok
        (copy-addr! b ctx pi sv (pick (= da.base ctx.s1) ctx.s2 ctx.s1))
        (no-addr))]
    [gp : i64
      (if sa.ok
        (first-free
          (bit-and
            (ctx-free-mask ctx)
            (bit-not (bit-or (addr-mask da) (addr-mask sa)))))
        -1)]
    [free-xmm : i64
      (bit-and (pick ctx.win? 0x003f 0xffff) (bit-not ctx.used-xmm))]
    [x1 : i64 (pick-copy-xmm free-xmm)]
    [x2 : i64
      (if (>= x1 0)
        (pick-copy-xmm (bit-and free-xmm (bit-not (shl 1 x1))))
        -1)]
    [need-tail-xmm? : bool (and (< gp 0) (> size 16) (!= (% size 16) 0))]
    [off : i64 0]
    (when
      (or
        (not sa.ok)
        (and (!= (% size 16) 0) (< gp 0) (< size 16))
        (and (>= size 16) (< x1 0))
        (and need-tail-xmm? (< x2 0))
        (not (imm32? (+ da.disp size)))
        (not (imm32? (+ sa.disp size))))
      (return false))
    (while (>= (- size off) 16)
      (mem!
        b
        mo.mir-op-load-xmm
        16
        x1
        sa.base
        sa.idx
        sa.scale
        0
        (+ sa.disp off))
      (let
        ;; With no GP register free, the tail is a chunk that overlaps this last
        ;; one. Load it first: this store may overwrite its source bytes.
        [tail? : bool (and (< gp 0) (> (- size off) 16) (< (- size off) 32))]
        (when
          tail?
          (mem!
            b
            mo.mir-op-load-xmm
            16
            x2
            sa.base
            sa.idx
            sa.scale
            0
            (+ sa.disp (- size 16))))
        (store-xmm! b x1 da (+ da.disp off))
        (+= off 16)
        (when
          tail?
          (store-xmm! b x2 da (+ da.disp (- size 16)))
          (set! off size))))
    (while (< off size)
      (let
        [c : i64 (be_copy.compiler-backend-copy-chunk-size (- size off))]
        (mem! b mo.mir-op-load c gp sa.base sa.idx sa.scale 0 (+ sa.disp off))
        (store-addr-r!
          b
          c
          (MirAddr true da.extern? da.base da.idx da.scale (+ da.disp off))
          gp)
        (+= off c)))
    true))

(define (total-trap?
  [ctx : (& LeafCtx)]
  [seq : (& ir.CompilerIrBlockSeq)]
  [label : i64]
  [trap : i64]
  [fuel : i64]) : bool
  (let
    [bi : i64 (lbl-blk ctx label)]
    (when
      (or (<= fuel 0) (< bi 0) (= trap (ir.compiler-ir-label-none)))
      (return false))
    (match (& (array-ref seq.slots bi))
      [(Block _ instrs)
        (if (= label trap)
          (be_prepare.compiler-backend-total-switch-trap-instrs? instrs label)
          (and
            (= instrs.len 1)
            (match (& (array-ref instrs.slots 0))
              [(Jump t)
                (and (!= t label) (total-trap? ctx seq t trap (- fuel 1)))]
              [_ false])))])))

;; Block `bi` computes `id` itself, and not as a copy: nothing that runs the
;; block again reads it, and no other value has its register.
(define (fresh-def? [seq : (& ir.CompilerIrBlockSeq)] [bi : i64] [id : i64]) : bool
  (when (< bi 0) (return false))
  (match (& (array-ref seq.slots bi))
    [(Block _ instrs)
      (for [i (it.range 0 instrs.len)]
        (match (& (array-ref instrs.slots i))
          [(or (BinOp d _ _ _ _) (UnOp d _ _ _) (Load d _ _))
            (when (= d id) (return true))]
          [_ unit]))])
  false)

;; The registers reading `v` reads: its home, a pair word, a deferred base
;; or index.
(define (home-mask [ctx : (& LeafCtx)] [v : i64]) : i64
  (let
    [r : i64 (array-ref ctx.regs v)]
    [a : MirAddr (array-ref ctx.daddr v)]
    (bit-or
      (bit-or
        (reg-bit r)
        (pick a.ok (bit-or (reg-bit a.base) (reg-bit a.idx)) 0))
      (pick
        (and (>= r 0) (grp? (array-ref ctx.tys v)))
        (reg-bit (array-ref ctx.regs1 v))
        0))))

;; Registers read by the Phi inputs of block `t` along the edge from label `kl`.
(define (phi-edge-uses
  [ctx : (& LeafCtx)]
  [seq : (& ir.CompilerIrBlockSeq)]
  [kl : i64]
  [t : i64]) : i64
  (let
    [ins (blk-instrs seq t)]
    [pe : i64 (array-ref ctx.blk-phi-end t)]
    [m : i64 0]
    (for [ii (it.range 0 pe)]
      (match (& (array-ref ins.slots ii))
        [(Phi _ inputs _)
          (for [j (it.range 0 (ir.compiler-ir-phi-input-seq-count inputs))]
            (let
              [inp (& (array-ref inputs.slots (+ (cast inputs.start : i64) j)))]
              (when
                (= inp.label kl)
                (match (& inp.value)
                  [(Var id) (set! m (bit-or m (home-mask ctx id)))]
                  [_ unit]))))]
        [_ unit]))
    m))

;; Per block, the registers read after it before they are set again (a
;; deferred value sets none; live Phis define their homes in parallel on
;; entry and their inputs are live only on each matching incoming edge), by
;; backward passes until none changes; empty without a switch.
;; Per register, so values sharing one (a 64-bit Cast, a parameter set again)
;; count.
(define (busy-out [ctx : (& LeafCtx)] [seq : (& ir.CompilerIrBlockSeq)]) : (__tl_dyn-array
    i64)
  (let
    [nb : i64 seq.len]
    [busy-in : (__tl_dyn-array i64) (__tl_make-array i64 nb)]
    [out : (__tl_dyn-array i64) (__tl_make-array i64 nb)]
    [to : ir.CompilerIrIdList (ir.compiler-ir-id-list-new)]
    [done? : bool false]
    (unless
      (any? [k (it.range 0 nb)]
        (let
          [ins (blk-instrs seq k)]
          (and
            (> ins.len 0)
            (match (& (array-ref ins.slots (- ins.len 1)))
              [(or (Switch _ _ _ _ _) (TotalEnumSwitch _ _ _ _ _)) true]
              [_ false]))))
      (return (__tl_make-array i64 0)))
    (while (not done?)
      (set! done? true)
      (for [q (it.range 0 nb)]
        (let
          [k : i64 (- (- nb 1) q)]
          [kl : i64 (blk-label seq k)]
          [ins (blk-instrs seq k)]
          [pe : i64 (array-ref ctx.blk-phi-end k)]
          [m : i64 0]
          (set! to.len 0)
          (when
            (> ins.len 0)
            (ir.compiler-ir-instr-labels-into!
              (& (array-ref ins.slots (- ins.len 1)))
              (&mut to)))
          (for [e (it.range 0 to.len)]
            (let
              [t : i64 (lbl-blk ctx (array-ref to.slots e))]
              (if (< t 0)
                (set! m -1)
                (set!
                  m
                  (bit-or
                    m
                    (bit-or (array-ref busy-in t) (phi-edge-uses ctx seq kl t)))))))
          (set! (array-ref out k) m)
          (for [i (it.range 0 (- ins.len pe))]
            (let
              [ii : i64 (- (- ins.len 1) i)]
              [d : i64 (ir.compiler-ir-instr-dst (& (array-ref ins.slots ii)))]
              [u : i64
                (live.compiler-live-instr-use-ids! (& (array-ref ins.slots ii)))]
              [ids : (__tl_dyn-array i64) (live.compiler-live-instr-ids)]
              (when
                (and (>= d 0) (not (array-ref ctx.daddr d).ok))
                (set! m (bit-and m (bit-not (home-mask ctx d)))))
              (when (< u 0) (set! m -1))
              (for [j (it.range 0 u)]
                (set! m (bit-or m (home-mask ctx (array-ref ids j)))))))
          (for [ii (it.range 0 pe)]
            (let
              [d : i64 (ir.compiler-ir-instr-dst (& (array-ref ins.slots ii)))]
              (when
                (and
                  (>= d 0)
                  (> (array-ref ctx.uses d) 0)
                  (not (array-ref ctx.daddr d).ok))
                (set! m (bit-and m (bit-not (home-mask ctx d)))))))
          (when (!= m (array-ref busy-in k)) (set! done? false))
          (set! (array-ref busy-in k) m))))
    out))

;; Bind the legacy switch-table label for one case and return its target MIR
;; block (creating a Phi edge trampoline when the case target has Phis), or -1.
(define (switch-case-blk!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& LeafCtx)]
  [tramps : (&mut phi_tramps.Vec)]
  [scope : (& str)]
  [from-lbl : i64]
  [tag : i64]
  [cl : i64]) : i64
  (let
    [tb : i64 (lbl-blk ctx cl)]
    (when (< tb 0) (return -1))
    (let
      [edge? : bool (> (array-ref ctx.blk-phi-end tb) 0)]
      [blk : i64
        (if edge?
          (edge-tramp! ctx tramps from-lbl tb)
          (blk-lbl ctx tb))]
      [nm : String
        (bo.compiler-backend-asm-label
          scope
          (if edge?
            (bf.compiler-backend-switch-case-edge-label from-lbl tag)
            cl))]
      (br!
        b
        mo.mir-op-blk-label
        0
        (bit-or (shl (mo.mir-fn-builder-intern-sym! b (& nm)) 20) blk))
      blk)))

;; Dense-table dispatch through the legacy prefix table
;; (`compiler-backend-emit-switch-tables-functions-into`): its entries name
;; the legacy case labels, which the MIR blocks (or Phi edge blocks) take.
(define (lower-switch!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& c LeafCtx)]
  [pi : bs.CompilerBackendProgramIndex]
  [seq : (& c ir.CompilerIrBlockSeq)]
  [tramps : (&mut phi_tramps.Vec)]
  [from-lbl : i64]
  [idx : (& c ir.CompilerIrValue)]
  [base : i64]
  [cases : (& c ir.CompilerIrSwitchCaseSeq)]
  [dl : i64]
  [trap : i64]) : bool
  (let
    [n : i64 cases.len]
    [s1 : i64 ctx.s1]
    [s2 : i64 ctx.s2]
    [abs? : bool
      (bs.compiler-backend-state-absolute-switch-ok? pi.backend-state)]
    [scope : String (bf.compiler-backend-function-label-scope pi ctx.fname)]
    [rv : (& c ir.CompilerIrValue) (resolve-val ctx idx)]
    [t0 : i64
      (match rv
        [(Var id) (array-ref ctx.tys id)]
        [_ 24])]
    [t : i64 (pick (= (ty-w t0) 0) 24 t0)]
    [vr : i64
      (match rv
        [(Var id) (array-ref ctx.regs id)]
        [_ -1])]
    (when
      (or
        (= n 0)
        (not (imm32? base))
        (not (bf.compiler-backend-switch-cases-contiguous-from? cases base)))
      (return false))
    (let
      ;; An index that this block computes for the dispatch alone, or whose
      ;; register nothing reads after it, is widened, rebased, indexed and
      ;; jumped through in place, as the legacy dying-index form does.
      [bi : i64 (lbl-blk ctx from-lbl)]
      [own? : bool
        (and
          (>= vr 0)
          (match rv
            [(Var id)
              (or
                (and (= (array-ref ctx.uses id) 1) (fresh-def? seq bi id))
                (and
                  (>= bi 0)
                  (< bi (array-length ctx.sw-out))
                  (= (bit-and (array-ref ctx.sw-out bi) (reg-bit vr)) 0)))]
            [_ false]))]
      [sw-free : i64
        (if (and (>= bi 0) (< bi (array-length ctx.sw-out)))
          (bit-and
            (bit-and
              (bit-or caller-gp-mask (bit-and ctx.used callee-gp-mask))
              (bit-not (array-ref ctx.sw-out bi)))
            (bit-not
              (match rv
                [(Var id) (home-mask ctx id)]
                [_ 0])))
          0)]
      [f1 : i64
        (if (>= s1 0)
          s1
          (first-free sw-free))]
      [f2 : i64
        (if (>= s2 0)
          s2
          (first-free (bit-and sw-free (bit-not (reg-bit f1)))))]
      [need-tbl? : bool (or ctx.compact? (not abs?))]
      [ir : i64
        (pick own? vr (pick (and (>= vr 0) (= (ty-w t) 8) (= base 0)) vr f1))]
      [tg : i64 (pick own? vr f1)]
      [tbl-r : i64 (pick own? f1 f2)]
      ;; When every usable GP register is live across the switch and `vr` is
      ;; not dying (or a second table register is unavailable), dispatch via
      ;; zero-scratch compares against the index register or spill slot without
      ;; touching `%rsp`/SEH/frame, while still binding the table labels.
      (when
        (or (< tg 0) (and need-tbl? (< tbl-r 0)))
        (let
          [db : i64 (lbl-blk ctx dl)]
          [w : i64 (ty-w t)]
          [vm : MirAddr
            (if (>= vr 0)
              (no-addr)
              (value-mem! b ctx pi rv))]
          [cv : opt64.Option (const-val rv)]
          [c-hit : i64 -1]
          [has-cmp? : bool
            (or
              (>= vr 0)
              (and vm.ok (imm-disp? vm.base vm.disp))
              (match cv
                [(Some _) true]
                [(None) false]))]
          (when
            (or (< db 0) (not has-cmp?) (not (imm32? (+ base (- n 1)))))
            (return false))
          (when
            ctx.compact?
            (let
              [bl : i64
                (mo.mir-fn-builder-intern-sym!
                  b
                  (&
                    (bf.compiler-backend-switch-base-label
                      (str.copy (& scope))
                      from-lbl)))]
              (br! b mo.mir-op-label 0 bl)))
          (for [k (it.range 0 n)]
            (match (unsafe
              (ptr-read (ptr-offset cases.data k)))
              [(Case tag cl)
                (let
                  [blk : i64
                    (switch-case-blk! b ctx tramps (& scope) from-lbl tag cl)]
                  (when (< blk 0) (return false))
                  (match cv
                    [(Some c) (when (= (norm-imm c t) tag) (set! c-hit blk))]
                    [(None)
                      (when
                        (= (norm-imm tag t) tag)
                        (let
                          [imm : i64 (mask-w tag w)]
                          (cond
                            [(and (>= vr 0) (= imm 0))
                              (cmp! b mo.mir-op-test-rr w vr vr 0)]
                            [(>= vr 0) (cmp! b mo.mir-op-cmp-ri w vr 0 imm)]
                            [else (cmp-mem-imm! b w vm imm)])
                          (br! b mo.mir-op-jcc 4 blk)))]))]))
          (if (>= c-hit 0)
            (begin
              (br! b mo.mir-op-jmp 0 c-hit)
              (return true))
            (if (> (array-ref ctx.blk-phi-end db) 0)
              (begin
                (br! b mo.mir-op-jmp 0 (edge-tramp! ctx tramps from-lbl db))
                (return true))
              (return (emit-jump-or-ret! b ctx pi seq db))))))
      (if own?
        (when (< (ty-w t) 8) (extend! b vr vr t))
        (when
          (= ir f1)
          (if (>= vr 0)
            (extend! b vr f1 t)
            (unless (load! b ctx pi rv t f1) (return false)))
          (when (and (< (ty-w t) 8) (< vr 0)) (extend! b f1 f1 t))))
      (cond
        [(= base 0) unit]
        [(and (not ctx.crypto?) (= base 1)) (alu! b mo.mir-op-dec 8 0 ir 0 0)]
        [(and (not ctx.crypto?) (= base -1)) (alu! b mo.mir-op-inc 8 0 ir 0 0)]
        [else (alu! b mo.mir-op-alu-ri 8 mo.mir-alu-sub ir 0 base)])
      (unless
        (and
          (= base 0)
          (> n 0)
          (bf.compiler-backend-switch-cases-contiguous-from? cases 0)
          (total-trap? ctx seq dl trap 8))
        (let
          [db : i64 (lbl-blk ctx dl)]
          (when (< db 0) (return false))
          (cmp! b mo.mir-op-cmp-ri 8 ir 0 (- n 1))
          (if (> (array-ref ctx.blk-phi-end db) 0)
            (br! b mo.mir-op-jcc 7 (edge-tramp! ctx tramps from-lbl db))
            (br! b mo.mir-op-jcc 7 (blk-lbl ctx db)))))
      (let
        [tbl : i64
          (mo.mir-fn-builder-intern-sym!
            b
            (&
              (bf.compiler-backend-switch-table-label
                (str.copy (& scope))
                from-lbl)))]
        [sc : i64 (pick ctx.compact? 1 2)]
        (cond
          [(and abs? (not ctx.compact?))
            (mem! b mo.mir-op-load-sym-idx 4 tg 0 ir sc 0 tbl)]
          [abs? (mem! b mo.mir-op-load-sym-idx 2 tg 0 ir sc 0 tbl)]
          [else
            (mov! b mo.mir-op-lea-sym 8 tbl-r 0 0 tbl)
            (mem! b mo.mir-op-load (pick ctx.compact? 2 4) tg tbl-r ir sc 1 0)])
        (if ctx.compact?
          (let
            [bl : i64
              (mo.mir-fn-builder-intern-sym!
                b
                (&
                  (bf.compiler-backend-switch-base-label
                    (str.copy (& scope))
                    from-lbl)))]
            (br! b mo.mir-op-label 0 bl)
            (mov! b mo.mir-op-lea-sym 8 tbl-r 0 0 bl)
            (alu! b mo.mir-op-alu-rr 8 mo.mir-alu-add tg tbl-r 0))
          (unless abs? (alu! b mo.mir-op-alu-rr 8 mo.mir-alu-add tg tbl-r 0)))
        (mo.mir-fn-builder-push-instr! b mo.mir-op-jmp-r 8 0 0 tg 0 0 0 0))
      (for [k (it.range 0 n)]
        (match (unsafe
          (ptr-read (ptr-offset cases.data k)))
          [(Case tag cl)
            (when
              (< (switch-case-blk! b ctx tramps (& scope) from-lbl tag cl) 0)
              (return false))]))
      true)))

;; 1 Div, 2 Mod, 3 SafeDiv, 4 SafeMod, else 0.
(define (divmod-kind [op : (& ir.CompilerIrBinOp)]) : i64
  (match op
    [(Div) 1]
    [(Mod) 2]
    [(SafeDiv) 3]
    [(SafeMod) 4]
    [_ 0]))

;; The register home of `v`, else a negative.
(define (var-home [ctx : (& LeafCtx)] [v : (& ir.CompilerIrValue)]) : i64
  (match v
    [(Var id) (array-ref ctx.regs id)]
    [_ -1]))

;; `v`, widened to 64 bits by its type `t`, into register `d`.
(define (load-ext!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& LeafCtx)]
  [pi : bs.CompilerBackendProgramIndex]
  [v : (& ir.CompilerIrValue)]
  [t : i64]
  [d : i64]) : bool
  (let
    [r : i64 (var-home ctx v)]
    (if (>= r 0)
      (extend! b r d t)
      (begin
        (unless (load! b ctx pi v t d) (return false))
        (when (< (ty-w t) 8) (extend! b d d t))))
    true))

;; Keep the low `k` bits of `r`.
(define (low-bits! [b : (&mut mo.MirFnBuilder)] [r : i64] [k : i64]) : unit
  (if (< k 32)
    (alu! b mo.mir-op-alu-ri 4 mo.mir-alu-and r 0 (- (shl 1 k) 1))
    (begin
      (alu! b mo.mir-op-shift-imm 8 mo.mir-shift-shl r 0 (- 64 k))
      (alu! b mo.mir-op-shift-imm 8 mo.mir-shift-shr r 0 (- 64 k)))))

;; `x - q*d` for the dividend in `x`: in `x` itself when that is the result's
;; home `dr`, else as `q*-d + x` beside it. Returns the result register.
(define (emit-rem-from-q!
  [b : (&mut mo.MirFnBuilder)]
  [q : i64]
  [d : i64]
  [x : i64]
  [dr : i64]
  [scr : i64]) : i64
  (let
    [here? : bool (= x dr)]
    [m : i64 (pick here? d (- 0 d))]
    [p : i64 (pick (imm32? m) (pick (or here? (< dr 0)) q dr) scr)]
    (if (imm32? m)
      (alu! b mo.mir-op-imul-ri 8 0 p q m)
      (begin
        (mov! b mo.mir-op-mov-ri 8 scr 0 0 m)
        (alu! b mo.mir-op-imul-rr 8 0 scr q 0)))
    (if here?
      (alu! b mo.mir-op-alu-rr 8 mo.mir-alu-sub x p 0)
      (alu! b mo.mir-op-alu-rr 8 mo.mir-alu-add p x 0))
    (pick here? x p)))

;; `v` divided by the constant `d` (normalized, safe): power-of-two or
;; multiply-high magic over the 64-bit extended dividend. `dr` is the result's
;; home or negative. Only %rax, %rdx, s1, s2 and `dr` are written, so a live
;; dividend keeps its home. One that shares `dr` is read before the write.
;; Returns the result register, -1 to fail the function, -2 for no shape.
(define (emit-const-divmod!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& LeafCtx)]
  [pi : bs.CompilerBackendProgramIndex]
  [v : (& ir.CompilerIrValue)]
  [t : i64]
  [dr : i64]
  [rem? : bool]
  [d : i64]) : i64
  (let
    [s1 : i64 ctx.s1]
    [w : i64 (ty-w t)]
    [sgn : bool (= (ty-s t) 1)]
    [neg? : bool (and sgn (< d 0))]
    [ad : i64 (pick neg? (- 0 d) d)]
    [k : i64 (be_div.compiler-backend-u64-log2 (cast ad : u64))]
    [vr : i64 (var-home ctx v)]
    [out : i64 (pick (>= dr 0) dr r-rax)]
    [x : i64 vr]
    [m : i64 0]
    [sh : i64 0]
    [fix? : bool false]
    (when
      (= ad 1)
      (if rem?
        (mov! b mo.mir-op-mov-ri 8 out 0 0 0)
        (unless (load! b ctx pi v t out) (return -1)))
      (return out))
    (when
      (be_div.compiler-backend-u64-power-of-two? (cast ad : u64))
      (unless
        sgn
        ;; The low bits need no widening, nor does a 32-bit shift.
        (unless
          (if (or rem? (= w 4))
            (load! b ctx pi v t out)
            (load-ext! b ctx pi v t out))
          (return -1))
        (if rem?
          (low-bits! b out k)
          (alu!
            b
            mo.mir-op-shift-imm
            (pick (< w 8) 4 8)
            mo.mir-shift-shr
            out
            0
            k))
        (return out))
      (when (< s1 0) (return -1))
      (when
        (or (< vr 0) (< w 8))
        (unless (load-ext! b ctx pi v t out) (return -1))
        (set! x out))
      ;; s1 = x < 0 ? 2^k-1 : 0, then (x+s1)>>k or ((x+s1) mod 2^k)-s1.
      (rr! b s1 x)
      (when (> k 1) (alu! b mo.mir-op-shift-imm 8 mo.mir-shift-sar s1 0 63))
      (alu! b mo.mir-op-shift-imm 8 mo.mir-shift-shr s1 0 (- 64 k))
      (if (or (= x out) ctx.crypto?)
        (begin
          (when (!= x out) (rr! b out x))
          (alu! b mo.mir-op-alu-rr 8 mo.mir-alu-add out s1 0))
        (mem! b mo.mir-op-lea-idx 8 out x s1 0 0 0))
      (if rem?
        (begin
          (low-bits! b out k)
          (alu! b mo.mir-op-alu-rr 8 mo.mir-alu-sub out s1 0))
        (begin
          (alu! b mo.mir-op-shift-imm 8 mo.mir-shift-sar out 0 k)
          (when neg? (alu! b mo.mir-op-neg 8 0 out 0 0))))
      (return out))
    ;; Cold functions and -Os use compact hardware idiv/div (no movabsq magic)
    ;; while keeping power-of-two shifts above.
    (when
      (or
        ctx.cold?
        (bs.compiler-backend-state-optimize-for-size? pi.backend-state))
      (let
        [dw : i64 (pick (< w 4) 4 w)]
        [dvr : i64
          (cond
            [(and (>= ctx.s2 0) (!= ctx.s2 r-rax) (!= ctx.s2 2)) ctx.s2]
            [(and (>= ctx.s1 0) (!= ctx.s1 r-rax) (!= ctx.s1 2)) ctx.s1]
            [else -1])]
        (when (< dvr 0) (return -1))
        (unless (load-ext! b ctx pi v t r-rax) (return -1))
        (mov! b mo.mir-op-mov-ri dw dvr 0 0 d)
        (if sgn
          (mov! b mo.mir-op-cxt dw 2 0 0 0)
          (mov! b mo.mir-op-mov-ri 8 2 0 0 0))
        (alu! b mo.mir-op-muldiv dw (pick sgn 3 2) r-rax dvr 0)
        (return (pick rem? 2 r-rax))))
    ;; Warm unsigned u64 divisor with bit 63 set (non-power-of-two): quotient is
    ;; 0 or 1 (`cmp/setae`) and remainder is `v >= d ? v - d : v` (`sub/cmovb`).
    (when
      (and (not sgn) (< d 0))
      (if rem?
        (let
          [s : i64 (pick (>= vr 0) vr r-rax)]
          [tmp : i64
            (cond [(and (>= dr 0) (!= dr s)) dr] [(!= r-rax s) r-rax] [else 2])]
          (when (< vr 0) (unless (load! b ctx pi v t s) (return -1)))
          (if (imm32? d)
            (begin
              (rr! b tmp s)
              (alu! b mo.mir-op-alu-ri 8 mo.mir-alu-sub tmp 0 d))
            (let
              [dreg : i64
                (cond
                  [(and (>= s1 0) (!= s1 s) (!= s1 tmp)) s1]
                  [(and (>= ctx.s2 0) (!= ctx.s2 s) (!= ctx.s2 tmp)) ctx.s2]
                  [(and (!= 2 s) (!= 2 tmp)) 2]
                  [(and (!= r-rax s) (!= r-rax tmp)) r-rax]
                  [else -1])]
              (when (< dreg 0) (return -1))
              (mov! b mo.mir-op-mov-ri 8 dreg 0 0 d)
              (rr! b tmp s)
              (alu! b mo.mir-op-alu-rr 8 mo.mir-alu-sub tmp dreg 0)))
          (alu! b mo.mir-op-cmovcc 8 2 tmp s 0)
          (return tmp))
        (let
          [s : i64 (pick (>= vr 0) vr out)]
          (when (< vr 0) (unless (load! b ctx pi v t s) (return -1)))
          (if (imm32? d)
            (cmp! b mo.mir-op-cmp-ri 8 s 0 d)
            (let
              [dreg : i64
                (cond
                  [(and (>= s1 0) (!= s1 s)) s1]
                  [(and (>= ctx.s2 0) (!= ctx.s2 s)) ctx.s2]
                  [(!= 2 s) 2]
                  [(!= r-rax s) r-rax]
                  [else -1])]
              (when (< dreg 0) (return -1))
              (mov! b mo.mir-op-mov-ri 8 dreg 0 0 d)
              (cmp! b mo.mir-op-cmp-rr 8 s dreg 0)))
          (alu! b mo.mir-op-setcc 1 3 out 0 0)
          (mov! b mo.mir-op-mov-zx 1 out out 0 0)
          (return out))))
    ;; `fix?`: the multiply leaves a correction that reads the dividend
    ;; (signed) or the magic (unsigned) again.
    (if sgn
      (let
        [plan : be_div.CompilerBackendSignedDivMagic
          (be_div.compiler-backend-signed-divisor-magic ad)]
        (set! m (cast plan.magic : i64))
        (set! sh plan.shift)
        (set! fix? (be_div.compiler-backend-u64-high-bit? plan.magic)))
      (begin
        ;; An unsigned divisor with bit 63 set has no multiply-high magic (the
        ;; legacy expansion excludes it too): use the hardware divide.
        (when (< d 0) (return -2))
        (match (be_div.compiler-backend-unsigned-divisor-magic (cast d : u64))
          [(RoundUp mg s)
            (set! m (cast mg : i64))
            (set! sh s)]
          [(RoundDown mg s)
            (set! m (cast mg : i64))
            (set! sh s)
            (set! fix? true)]
          [(No) (return -2)])))
    (let
      [down? : bool (and fix? (not sgn))]
      [keep? : bool (or rem? (and fix? sgn))]
      [rem-d : i64 (pick sgn ad d)]
      [need-x? : bool (or (< vr 0) (< w 8) (= vr r-rax) (and keep? (= vr 2)))]
      [x0 : i64
        (if (not need-x?)
          vr
          (cond
            [(not keep?) r-rax]
            [(and (>= dr 0) (!= dr r-rax) (!= dr 2)) dr]
            [(>= ctx.s2 0) ctx.s2]
            [(not down?) s1]
            [else -1]))]
      ;; A dividend still in %rax multiplies a magic in s1, which a later
      ;; site in the block then finds there (`compact-block-xmm!`).
      [mr : i64
        (cond
          [(or down? (= x0 r-rax)) s1]
          [(and (= vr r-rax) (= w 8) (>= s1 0) (!= s1 x0)) s1]
          [else r-rax])]
      [rscr : i64 (pick (= x0 s1) ctx.s2 s1)]
      [need-rscr? : bool
        (and rem? (not (imm32? (pick (= x0 dr) rem-d (- 0 rem-d)))))]
      (when (or (< x0 0) (< mr 0) (and need-rscr? (< rscr 0))) (return -1))
      ;; The product is m*x either way round, so `x` stays where it is unless
      ;; the multiply overwrites it too early.
      (when
        need-x?
        (unless (load-ext! b ctx pi v t x0) (return -1))
        (set! x x0))
      (when (and down? (!= x r-rax)) (rr! b r-rax x))
      (mov! b mo.mir-op-mov-ri 8 mr 0 0 m)
      (alu! b mo.mir-op-muldiv 8 (pick sgn 1 0) r-rax (pick (= mr s1) s1 x) 0)
      (when
        down?
        (alu! b mo.mir-op-alu-rr 8 mo.mir-alu-add r-rax s1 0)
        (alu! b mo.mir-op-alu-ri 8 mo.mir-alu-adc 2 0 0))
      (when
        (not sgn)
        (when (> sh 0) (alu! b mo.mir-op-shift-imm 8 mo.mir-shift-shr 2 0 sh))
        (return
          (if rem?
            (emit-rem-from-q! b 2 d x dr rscr)
            2)))
      (when fix? (alu! b mo.mir-op-alu-rr 8 mo.mir-alu-add 2 x 0))
      ;; The quotient is the shifted high word plus its sign bit.
      (let
        [q : i64 (pick (or rem? (= out 2)) r-rax out)]
        (rr! b q 2)
        (alu! b mo.mir-op-shift-imm 8 mo.mir-shift-shr q 0 63)
        (when (> sh 0) (alu! b mo.mir-op-shift-imm 8 mo.mir-shift-sar 2 0 sh))
        (alu! b mo.mir-op-alu-rr 8 mo.mir-alu-add q 2 0)
        (when rem? (return (emit-rem-from-q! b q ad x dr rscr)))
        (when neg? (alu! b mo.mir-op-neg 8 0 q 0 0))
        q))))

;; Div/Mod/SafeDiv/SafeMod. By a variable: dividend staged in %rax (1/2-byte
;; operands are widened to 32 bits), divisor in a non-%rax/%rdx register, the
;; zero and signed-overflow guards (Div/Mod) jump to cold `tl_div_abort[_at]`
;; stubs.
(define (emit-divmod!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& c LeafCtx)]
  [pi : bs.CompilerBackendProgramIndex]
  [tramps : (&mut phi_tramps.Vec)]
  [cur : i64]
  [ii : i64]
  [dst : i64]
  [kind : i64]
  [lhs : (& c ir.CompilerIrValue)]
  [rhs : (& c ir.CompilerIrValue)]
  [t : i64]) : bool
  (let
    [w : i64 (ty-w t)]
    [sgn : bool (= (ty-s t) 1)]
    [rem? : bool (or (= kind 2) (= kind 4))]
    [dw : i64 (pick (< w 4) 4 w)]
    [rl : (& c ir.CompilerIrValue) (resolve-val ctx lhs)]
    [rr : (& c ir.CompilerIrValue) (resolve-val ctx rhs)]
    [scr : i64 (pick (>= ctx.s2 0) ctx.s2 ctx.s1)]
    (when (= w 0) (return false))
    (match (const-val rr)
      [(Some raw)
        (let
          [d : i64 (norm-imm raw t)]
          (when
            (and (!= d 0) (or (not sgn) (!= d -1)))
            (let
              [res : i64
                (emit-const-divmod!
                  b
                  ctx
                  pi
                  rl
                  t
                  (array-ref ctx.regs dst)
                  rem?
                  d)]
              (when (= res -1) (return false))
              (when (>= res 0) (return (store-var! b ctx dst res))))))]
      [(None) unit])
    (let
      [vr : i64 (var-home ctx rr)]
      [dvr : i64
        (if (and (>= vr 0) (>= w 4) (!= vr r-rax) (!= vr 2))
          vr
          scr)]
      (when
        (and (= dvr scr) (or (< scr 0) (not (load-ext! b ctx pi rr t scr))))
        (return false))
      (unless (load-ext! b ctx pi rl t r-rax) (return false))
      (when
        (< kind 3)
        (cmp! b mo.mir-op-test-rr dw dvr dvr 0)
        (jcc-abort! b ctx tramps 4 cur ii (bit-or dvr (shl t 8)))
        (when
          sgn
          (let
            [lbl : i64 (mo.mir-fn-builder-new-label! b)]
            (cmp! b mo.mir-op-cmp-ri w r-rax 0 1)
            (br! b mo.mir-op-jcc-local 1 lbl)
            (cmp! b mo.mir-op-cmp-ri w dvr 0 -1)
            (jcc-abort! b ctx tramps 4 cur ii (bit-or dvr (shl t 8)))
            (br! b mo.mir-op-local 0 lbl))))
      (if sgn
        (mov! b mo.mir-op-cxt dw 2 0 0 0)
        (mov! b mo.mir-op-mov-ri 8 2 0 0 0))
      (alu! b mo.mir-op-muldiv dw (pick sgn 3 2) r-rax dvr 0)
      (store-var! b ctx dst (pick rem? 2 r-rax)))))

;; The register of `v` when its value dies at this instruction, else -1: a
;; spilled result is computed there rather than in a scratch copy.
(define (dying-reg [ctx : (& c LeafCtx)] [v : (& c ir.CompilerIrValue)]) : i64
  (match (resolve-val ctx v)
    [(Var id)
      (let
        [r : i64 (array-ref ctx.regs id)]
        (pick
          (and
            (>= r 0)
            (not (deferred? ctx id))
            (!= (bit-and ctx.dying (reg-bit r)) 0))
          r
          -1))]
    [_ -1]))

(define (ok-next [ok : bool] [ii : i64]) : i64
  (pick ok (+ ii 1) -1))

;; --- 128-bit SSE2 vectors ----------------------------------------------------
;; Every vector var lives in its XMM home (`assign-o2-from-plan!`); XMM0/XMM1
;; are the scratch registers.
;; The XMM register (0..15) holding vector var `v`, or -1.
(define (vx [ctx : (& c LeafCtx)] [v : (& c ir.CompilerIrValue)]) : i64
  (match v
    [(Var id)
      (let
        [r : i64 (array-ref ctx.regs id)]
        (pick (xmm-reg? r) (xmm-idx r) -1))]
    [_ -1]))

;; `d = s1 op s2` (`d = op(s1)`, `d op= s1`) of table row `row`, `width` bytes
;; wide (`mo.mir-fp-vec`).
(define (vec-ins!
  [b : (&mut mo.MirFnBuilder)]
  [width : i64]
  [row : i64]
  [d : i64]
  [s1 : i64]
  [s2 : i64]
  [imm : i64]) : unit
  (fp-ins!
    b
    width
    mo.mir-fp-vec
    d
    s1
    s2
    (pick (> row 255) 128 0)
    (bit-and row 255)
    imm))

;; Row `row` on `[a]` and register `d`: a load, or a store of `d`. `vv` is a
;; three-operand form's other register, a masked access's mask among them.
(define (vec-mem!
  [b : (&mut mo.MirFnBuilder)]
  [width : i64]
  [row : i64]
  [d : i64]
  [vv : i64]
  [a : MirAddr]) : unit
  (fp-ins!
    b
    width
    mo.mir-fp-vec-mem
    d
    a.base
    a.idx
    (+ a.scale (+ (* 8 vv) (pick (> row 255) 128 0)))
    (bit-and row 255)
    a.disp))

;; Of the SSE2, AVX2 and AVX-512 rows of one operation, the one for `t`.
(define (vec-row [t : i64] [x : i64] [y : i64] [z : i64]) : i64
  (cond [(ty-vz? t) z] [(ty-vy? t) y] [else x]))

;; The frame slot at `off`(%rsp).
(define (rsp-addr [off : i64]) : MirAddr
  (MirAddr true false r-rsp no-reg 0 off))

;; The slot of a spilled vector or opmask var `v`, or `no-slot`.
(define (vec-slot [ctx : (& c LeafCtx)] [v : (& c ir.CompilerIrValue)]) : i64
  (match v
    [(Var id)
      (if (and
        (var-ok? id (array-length ctx.tys))
        (ty-v? (array-ref ctx.tys id))
        (= (array-ref ctx.regs id) reg-spill))
        (array-ref ctx.slots id)
        no-slot)]
    [_ no-slot]))

;; Load vector or opmask register `x` of type `t` from `[a]`, or store it there.
;; No access needs its address aligned.
(define (vec-load-at!
  [b : (&mut mo.MirFnBuilder)]
  [t : i64]
  [x : i64]
  [a : MirAddr]) : unit
  (if (ty-vw? t)
    (vec-mem!
      b
      (vty-bytes t)
      (if (ty-vk? t)
        vf.kmovq-kk
        (vec-load-row t))
      x
      0
      a)
    (fp-ins!
      b
      (ty-w t)
      mo.mir-fp-load
      x
      a.base
      a.idx
      a.scale
      mo.mir-fp-vec-flag
      a.disp)))

(define (vec-store-at!
  [b : (&mut mo.MirFnBuilder)]
  [t : i64]
  [x : i64]
  [a : MirAddr]) : unit
  (if (ty-vw? t)
    (vec-mem!
      b
      (vty-bytes t)
      (if (ty-vk? t)
        vf.kmovq-store
        (vec-store-row t))
      x
      0
      a)
    (fp-ins!
      b
      (ty-w t)
      mo.mir-fp-store
      a.idx
      a.base
      x
      a.scale
      mo.mir-fp-vec-flag
      a.disp)))

;; As `vec-load-at!` and `vec-store-at!`, for the slot at `off`(%rsp).
(define (vec-slot-load!
  [b : (&mut mo.MirFnBuilder)]
  [t : i64]
  [x : i64]
  [off : i64]) : unit
  (vec-load-at! b t x (rsp-addr off)))

(define (vec-slot-store!
  [b : (&mut mo.MirFnBuilder)]
  [t : i64]
  [x : i64]
  [off : i64]) : unit
  (vec-store-at! b t x (rsp-addr off)))

;; `d` of type `t` with each `size`-byte lane its own number. The table has two
;; vectors of 8-byte lanes, then one of 4, 2 and 1.
(define (vec-lane-id!
  [b : (&mut mo.MirFnBuilder)]
  [t : i64]
  [d : i64]
  [size : i64]) : bool
  (let
    [row : i64 (cond [(= size 8) 0] [(= size 4) 2] [(= size 2) 3] [else 4])]
    [label : String
      (if (ty-vz? t)
        (bf.compiler-backend-avx512-i64-lane-id-label)
        (bf.compiler-backend-avx2-i64-lane-id-label))]
    (when (< d 0) (return false))
    ;; An SSE2 function uses the AVX2 table.
    (vec-load-at!
      b
      t
      d
      (addr-add-disp (sym-addr! b (& label)) (* row (pick (ty-vz? t) 64 32))))
    true))

;; Lower the `MaskReduce` `ins`: whether all or any lanes are active.
(define (vec-mask-reduce!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& c LeafCtx)]
  [ins : (& c ir.CompilerIrInstr)]) : bool
  (match ins
    [(MaskReduce d op src lanes)
      (let
        [dr : i64 (array-ref ctx.regs d)]
        [r : i64 (pick (gp-reg? dr) dr ctx.s1)]
        [t : i64 (vec-of (& ctx.tys) src)]
        [k? : bool (ty-vk? t)]
        [m : i64
          (if k?
            (kin! b ctx ins src)
            (vin! b ctx ins src))]
        [all? : bool
          (match op
            [(All) true]
            [(Any) false])]
        (when (or (< r 0) (< m 0)) (return false))
        (cond
          ;; `kortest` sets the carry flag for all ones.
          [k?
            (vec-ins!
              b
              64
              (k-row lanes vf.kortestb vf.kortestw vf.kortestd vf.kortestq)
              m
              m
              0
              0)]
          [(ty-vy? t) (vec-ins! b 32 vf.vpmovmskb r m 0 0)]
          [else (fp-ins! b 4 mo.mir-fp-x2g r m 0 0 mo.mir-fp-vec-flag 0)])
        (cond
          [k? unit]
          [all? (cmp! b mo.mir-op-cmp-ri 4 r 0 (pick (ty-vy? t) -1 65535))]
          [else (cmp! b mo.mir-op-test-rr 4 r r 0)])
        (alu! b mo.mir-op-setcc 1 (cond [(not all?) 5] [k? 2] [else 4]) r 0 0)
        (mov! b mo.mir-op-mov-zx 1 r r 0 0)
        (store-var! b ctx d r))]
    [_ false]))

;; The register holding vector or opmask var `v`: its home, or `x` loaded from
;; its slot. -1 for no such var.
(define (vin-at!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& c LeafCtx)]
  [v : (& c ir.CompilerIrValue)]
  [x : i64]) : i64
  (let
    [t : i64 (vec-of (& ctx.tys) v)]
    [r : i64
      (if (ty-vk? t)
        (kx ctx v)
        (vx ctx v))]
    [slot : i64 (vec-slot ctx v)]
    (when (or (>= r 0) (= slot no-slot)) (return r))
    (vec-slot-load! b t x slot)
    x))

;; `vin-at!` for vector operand `v` of `ins`, in its `vec-reload-home`.
(define (vin!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& c LeafCtx)]
  [ins : (& c ir.CompilerIrInstr)]
  [v : (& c ir.CompilerIrValue)]) : i64
  (vin-at! b ctx v (- (vec-reload-home ins v false) 32)))

;; `d = s1 op v` of 256- or 512-bit row `row`, reading a spilled `v` in place.
(define (vec-op-in!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& c LeafCtx)]
  [t : i64]
  [row : i64]
  [d : i64]
  [s1 : i64]
  [v : (& c ir.CompilerIrValue)]) : bool
  (let
    [x : i64 (vx ctx v)]
    [slot : i64 (vec-slot ctx v)]
    (cond
      [(or (< d 0) (< s1 0) (< row 0)) (return false)]
      [(>= x 0) (vec-ins! b (vty-bytes t) row d s1 x 0)]
      [(!= slot no-slot) (vec-mem! b (vty-bytes t) row d s1 (rsp-addr slot))]
      [else (return false)])
    true))

(define (vop! [b : (&mut mo.MirFnBuilder)] [k : i64] [d : i64] [s : i64]) : unit
  (vec-ins! b 16 k d s 0 0))

(define (vimm!
  [b : (&mut mo.MirFnBuilder)]
  [k : i64]
  [d : i64]
  [s : i64]
  [imm : i64]) : unit
  (vec-ins! b 16 k d s 0 imm))

;; Copy all 128 bits in `t`'s domain (`movaps` / `movdqa`).
(define (vmov! [b : (&mut mo.MirFnBuilder)] [t : i64] [d : i64] [s : i64]) : unit
  (when
    (!= d s)
    (if (ty-vf? t)
      (fp-ins! b 4 mo.mir-fp-mov d s 0 0 0 0)
      (fp-ins! b 8 mo.mir-fp-mov d s 0 0 mo.mir-fp-vec-flag 0))))

;; The address of element `idx` of `base` for an unaligned vector access.
(define (vec-addr!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& c LeafCtx)]
  [pi : bs.CompilerBackendProgramIndex]
  [base : (& c ir.CompilerIrValue)]
  [idx : (& c ir.CompilerIrValue)]
  [ety : (& ast.AstType)]) : MirAddr
  (let
    [a : MirAddr (try-gep-addr b ctx pi base idx ety)]
    (cond
      [a.ok
        (reload-addr!
          b
          ctx
          pi
          a
          (base-slot ctx pi base idx)
          (spill-slot ctx idx)
          -1
          false)]
      [(and (>= ctx.s1 0) (emit-gep! b ctx pi ctx.s1 ctx.s2 base idx ety))
        (MirAddr true false ctx.s1 no-reg 0 0)]
      [else (no-addr)])))

;; Lane-wise operations with an instruction of their own.
(define vop-add : i64
  0)
(define vop-sub : i64
  1)
(define vop-mul : i64
  2)
(define vop-div : i64
  3)
(define vop-and : i64
  4)
(define vop-sqrt : i64
  5)
(define vop-or : i64
  6)
(define vop-xor : i64
  7)

;; An all-ones lane where the operands are equal, or the left one is greater.
(define vop-eq : i64
  8)
(define vop-gt : i64
  9)

;; A compare by an immediate predicate, `compare-code` or a float one.
(define vop-cmp : i64
  10)

;; The 64-bit products of the low halves.
(define vop-mul-half : i64
  11)

;; Shifts by lane counts, a right one by the element's sign, and by an immediate.
(define vop-shl : i64
  12)
(define vop-shr : i64
  13)
(define vop-shl-i : i64
  14)
(define vop-shr-i : i64
  15)

;; Lane 0, or a general register, in every lane.
(define vop-splat : i64
  16)
(define vop-splat-g : i64
  17)

;; 16-bit lanes to unsigned 8-bit ones.
(define vop-pack : i64
  18)
(define vop-min : i64
  19)
(define vop-max : i64
  20)

;; The lanes from an immediate one on of the second operand, then of the first.
(define vop-align : i64
  21)

;; The SSE2, AVX2 and AVX-512 rows of lane-wise `op` for the element types in
;; `elems`, -1 where a mode has none. The first row for a type counts.
(defstruct VecRow
  (op i64)
  (elems i64)
  (x i64)
  (y i64)
  (z i64))

(define vec-rows : (Array VecRow 75)
  (array
    (VecRow vop-add el-8 vf.paddb vf.vpaddb vf.vpaddb-z)
    (VecRow vop-add el-16 vf.paddw vf.vpaddw vf.vpaddw-z)
    (VecRow vop-add el-32 vf.paddd vf.vpaddd vf.vpaddd-z)
    (VecRow vop-add el-64 vf.paddq vf.vpaddq vf.vpaddq-z)
    (VecRow vop-add el-f32 vf.addps vf.vaddps vf.vaddps-z)
    (VecRow vop-add el-f64 vf.addpd vf.vaddpd vf.vaddpd-z)
    (VecRow vop-sub el-8 vf.psubb vf.vpsubb vf.vpsubb-z)
    (VecRow vop-sub el-16 vf.psubw vf.vpsubw vf.vpsubw-z)
    (VecRow vop-sub el-32 vf.psubd vf.vpsubd vf.vpsubd-z)
    (VecRow vop-sub el-64 vf.psubq vf.vpsubq vf.vpsubq-z)
    (VecRow vop-sub el-f32 vf.subps vf.vsubps vf.vsubps-z)
    (VecRow vop-sub el-f64 vf.subpd vf.vsubpd vf.vsubpd-z)
    (VecRow vop-mul el-16 vf.pmullw vf.vpmullw vf.vpmullw-z)
    (VecRow vop-mul el-32 -1 vf.vpmulld vf.vpmulld-z)
    (VecRow vop-mul el-64 -1 -1 vf.vpmullq-z)
    (VecRow vop-mul el-f32 vf.mulps vf.vmulps vf.vmulps-z)
    (VecRow vop-mul el-f64 vf.mulpd vf.vmulpd vf.vmulpd-z)
    (VecRow vop-mul-half el-64 vf.pmuludq vf.vpmuludq -1)
    (VecRow vop-div el-f32 vf.divps -1 -1)
    (VecRow vop-div el-f64 vf.divpd -1 -1)
    (VecRow vop-and el-int vf.pand vf.vpand vf.vpandq-z)
    (VecRow vop-or el-int vf.por vf.vpor vf.vporq-z)
    (VecRow vop-xor el-int vf.pxor vf.vpxor vf.vpxorq-z)
    (VecRow vop-sqrt el-f32 vf.sqrtps vf.vsqrtps vf.vsqrtps-z)
    (VecRow vop-sqrt el-f64 vf.sqrtpd vf.vsqrtpd vf.vsqrtpd-z)
    (VecRow vop-eq el-8 vf.pcmpeqb vf.vpcmpeqb -1)
    (VecRow vop-eq el-16 vf.pcmpeqw vf.vpcmpeqw -1)
    (VecRow vop-eq el-32 vf.pcmpeqd vf.vpcmpeqd -1)
    (VecRow vop-eq el-64 -1 vf.vpcmpeqq -1)
    (VecRow vop-gt el-8 vf.pcmpgtb vf.vpcmpgtb -1)
    (VecRow vop-gt el-16 vf.pcmpgtw vf.vpcmpgtw -1)
    (VecRow vop-gt el-32 vf.pcmpgtd vf.vpcmpgtd -1)
    (VecRow vop-gt el-64 -1 vf.vpcmpgtq -1)
    (VecRow vop-cmp el-i8 -1 -1 vf.vpcmpb-z)
    (VecRow vop-cmp el-8 -1 -1 vf.vpcmpub-z)
    (VecRow vop-cmp el-i16 -1 -1 vf.vpcmpw-z)
    (VecRow vop-cmp el-16 -1 -1 vf.vpcmpuw-z)
    (VecRow vop-cmp el-i32 -1 -1 vf.vpcmpd-z)
    (VecRow vop-cmp el-32 -1 -1 vf.vpcmpud-z)
    (VecRow vop-cmp el-i64 -1 -1 vf.vpcmpq-z)
    (VecRow vop-cmp el-64 -1 -1 vf.vpcmpuq-z)
    (VecRow vop-cmp el-f32 vf.cmpps vf.vcmpps vf.vcmpps-z)
    (VecRow vop-cmp el-f64 vf.cmppd vf.vcmppd vf.vcmppd-z)
    (VecRow vop-shl el-16 -1 -1 vf.vpsllvw-z)
    (VecRow vop-shl el-32 -1 vf.vpsllvd vf.vpsllvd-z)
    (VecRow vop-shl el-64 -1 vf.vpsllvq vf.vpsllvq-z)
    (VecRow vop-shr el-i16 -1 -1 vf.vpsravw-z)
    (VecRow vop-shr el-16 -1 -1 vf.vpsrlvw-z)
    (VecRow vop-shr el-i32 -1 vf.vpsravd vf.vpsravd-z)
    (VecRow vop-shr el-32 -1 vf.vpsrlvd vf.vpsrlvd-z)
    (VecRow vop-shr el-i64 -1 -1 vf.vpsravq-z)
    (VecRow vop-shr 128 -1 vf.vpsrlvq vf.vpsrlvq-z)
    (VecRow vop-shl-i el-16 vf.psllw-i vf.vpsllw-i vf.vpsllw-z-i)
    (VecRow vop-shl-i el-32 vf.pslld-i vf.vpslld-i vf.vpslld-z-i)
    (VecRow vop-shl-i el-64 vf.psllq-i vf.vpsllq-i vf.vpsllq-z-i)
    (VecRow vop-shr-i el-16 vf.psrlw-i vf.vpsrlw-i vf.vpsrlw-z-i)
    (VecRow vop-shr-i el-32 vf.psrld-i vf.vpsrld-i vf.vpsrld-z-i)
    (VecRow vop-shr-i el-64 vf.psrlq-i vf.vpsrlq-i vf.vpsrlq-z-i)
    (VecRow vop-splat el-8 -1 vf.vpbroadcastb vf.vpbroadcastb-z)
    (VecRow vop-splat el-16 -1 vf.vpbroadcastw vf.vpbroadcastw-z)
    (VecRow vop-splat el-32 -1 vf.vpbroadcastd vf.vpbroadcastd-z)
    (VecRow vop-splat el-64 -1 vf.vpbroadcastq vf.vpbroadcastq-z)
    (VecRow vop-splat el-f32 -1 vf.vbroadcastss vf.vbroadcastss-z)
    (VecRow vop-splat el-f64 -1 vf.vbroadcastsd vf.vbroadcastsd-z)
    (VecRow vop-splat-g el-8 -1 -1 vf.vpbroadcastb-z-g)
    (VecRow vop-splat-g el-16 -1 -1 vf.vpbroadcastw-z-g)
    (VecRow vop-splat-g el-32 -1 -1 vf.vpbroadcastd-z-g)
    (VecRow vop-splat-g el-64 -1 -1 vf.vpbroadcastq-z-g)
    (VecRow vop-pack el-16 vf.packuswb vf.vpackuswb -1)
    (VecRow vop-min el-i32 -1 vf.vpminsd vf.vpminsd-z)
    (VecRow vop-min el-i64 -1 -1 vf.vpminsq-z)
    (VecRow vop-max el-i32 -1 vf.vpmaxsd vf.vpmaxsd-z)
    (VecRow vop-max el-i64 -1 -1 vf.vpmaxsq-z)
    (VecRow vop-align el-32 -1 -1 vf.valignd-z)
    (VecRow vop-align el-64 -1 -1 vf.valignq-z)))

;; The row of lane-wise `op` on `e` elements in vectors of type `t`, or -1.
(define (vec-op-row [t : i64] [op : i64] [e : i64]) : i64
  (for [row (& vec-rows)]
    (when
      (and (= row.op op) (el-in? e row.elems))
      (return (vec-row t row.x row.y row.z))))
  -1)

(define (binop-vop [op : (& ir.CompilerIrBinOp)]) : i64
  (match op
    [(Add) vop-add]
    [(Sub) vop-sub]
    [(Mul) vop-mul]
    [(Div) vop-div]
    [(BitAnd) vop-and]
    [(BitOr) vop-or]
    [(BitXor) vop-xor]
    [_
      (cond
        [(ir.compiler-ir-binop-shl? op) vop-shl]
        [(ir.compiler-ir-binop-shr? op) vop-shr]
        [else -1])]))

;; Whether `vec-binop!` has a form for lane-wise `op`: SSE2 has no shifts by lane
;; counts.
(define (vec-binop-ok? [t : i64] [op : i64] [e : i64]) : bool
  (or
    (>= (vec-op-row t op e) 0)
    (and
      (el-in? e el-int)
      (or (= op vop-mul) (and (ty-vw? t) (or (= op vop-shl) (= op vop-shr)))))))

;; Of the rows for an opmask of 8, 16, 32 and 64 bits, the one for `lanes`.
(define (k-row [lanes : i64] [b : i64] [w : i64] [d : i64] [q : i64]) : i64
  (cond [(= lanes 8) b] [(= lanes 16) w] [(= lanes 32) d] [else q]))

;; The predicate of `vpcmp*` for `op`, or -1.
(define (compare-code [op : (& ir.CompilerIrBinOp)]) : i64
  (match op
    [(Eq) 0]
    [(Lt) 1]
    [(Le) 2]
    [(Ne) 4]
    [(Ge) 5]
    [(Gt) 6]
    [_ -1]))

;; Whether the operands of `op` commute: a float op's only when one of them is
;; provably non-NaN (`nn?`), so a NaN in both lanes propagates the left one's
;; payload.
(define (vop-commutes? [op : i64] [e : i64] [nn? : bool]) : bool
  (and
    (or
      (= op vop-add)
      (= op vop-mul)
      (= op vop-and)
      (= op vop-or)
      (= op vop-xor)
      (= op vop-mul-half)
      (= op vop-min)
      (= op vop-max)
      (= op vop-eq))
    (or nn? (not (el-in? e el-float)))))

;; `d = s1 op s2` of row `k` in vectors of type `t`. The legacy SSE2 forms
;; overwrite their first operand: XMM0 stands in for a `d` that is the second one
;; of an op that does not commute.
(define (vec3!
  [b : (&mut mo.MirFnBuilder)]
  [t : i64]
  [k : i64]
  [comm? : bool]
  [d : i64]
  [s1 : i64]
  [s2 : i64]
  [imm : i64]) : unit
  (cond
    [(ty-vw? t) (vec-ins! b (vty-bytes t) k d s1 s2 imm)]
    [(= d s1) (vimm! b k d s2 imm)]
    [(and (= d s2) comm?) (vimm! b k d s1 imm)]
    [(= d s2)
      (vmov! b t 0 s1)
      (vimm! b k 0 s2 imm)
      (vmov! b t d 0)]
    [else
      (vmov! b t d s1)
      (vimm! b k d s2 imm)]))

;; As `vec3!`, for operation `op` on `e` elements.
(define (vop3!
  [b : (&mut mo.MirFnBuilder)]
  [t : i64]
  [op : i64]
  [e : i64]
  [d : i64]
  [s1 : i64]
  [s2 : i64]) : unit
  (vec3! b t (vec-op-row t op e) (vop-commutes? op e false) d s1 s2 0))

;; `d = s` with its 32-bit lanes shuffled by `imm`, in 128 bits.
(define (vshuf! [b : (&mut mo.MirFnBuilder)] [d : i64] [s : i64] [imm : i64]) : unit
  (vimm! b vf.pshufd d s imm))

;; `d = ~s`, in %xmm0.
(define (vec-not! [b : (&mut mo.MirFnBuilder)] [t : i64] [d : i64] [s : i64]) : unit
  (vop3! b t vop-eq el-i32 0 0 0)
  (vop3! b t vop-xor el-i64 d s 0))

;; All-ones 64-bit lanes of `d` where `s1 = s2`, in %xmm0 and %xmm1.
(define (vec-eq!
  [b : (&mut mo.MirFnBuilder)]
  [t : i64]
  [e : i64]
  [d : i64]
  [s1 : i64]
  [s2 : i64]) : unit
  (if (>= (vec-op-row t vop-eq e) 0)
    (vop3! b t vop-eq e d s1 s2)
    ;; Both halves of an SSE2 64-bit lane.
    (begin
      (vop3! b t vop-eq el-i32 0 s1 s2)
      (vshuf! b 1 0 177)
      (vop3! b t vop-and e d 0 1))))

;; `d = s op imm` for a shift `op` of `e` lanes.
(define (vshi!
  [b : (&mut mo.MirFnBuilder)]
  [t : i64]
  [op : i64]
  [e : i64]
  [d : i64]
  [s : i64]
  [imm : i64]) : unit
  (let
    [k : i64 (vec-op-row t op e)]
    (cond
      [(ty-vw? t) (vec-ins! b (vty-bytes t) k d s 0 imm)]
      [else
        (vmov! b t d s)
        (vimm! b k d d imm)])))

;; `d` with only the sign bit of each `e` lane set.
(define (vec-sign-bit!
  [b : (&mut mo.MirFnBuilder)]
  [t : i64]
  [e : i64]
  [d : i64]) : unit
  (vop3! b t vop-eq el-i32 d d d)
  (if (el-in? e el-8)
    (begin
      (vshi! b t vop-shr-i el-16 d d 15)
      (vshi! b t vop-shl-i el-16 d d 7)
      (vop3! b t vop-pack el-16 d d d))
    (vshi! b t vop-shl-i e d d (- (* 8 (elem-bytes e)) 1))))

;; All-ones lanes of `d` where `s1 > s2`, in %xmm0 and %xmm1.
(define (vec-gt!
  [b : (&mut mo.MirFnBuilder)]
  [t : i64]
  [e : i64]
  [d : i64]
  [s1 : i64]
  [s2 : i64]) : unit
  (let
    [unsigned? : bool (el-in? e el-unsigned)]
    ;; SSE2 compares 32-bit lanes at most.
    [halves? : bool (< (vec-op-row t vop-gt e) 0)]
    (cond
      [(and (not halves?) (not unsigned?)) (vop3! b t vop-gt e d s1 s2)]
      [else
        ;; The compares are signed: flip the sign bits of unsigned lanes, and
        ;; those of low halves.
        (cond
          [(not halves?) (vec-sign-bit! b t e 0)]
          [unsigned? (vec-sign-bit! b t el-i32 0)]
          [else
            (vop3! b t vop-eq el-i32 0 0 0)
            (vshi! b t vop-shr-i e 0 0 63)
            (vshi! b t vop-shl-i e 0 0 31)])
        (vop3! b t vop-xor e 1 s2 0)
        (vop3! b t vop-xor e 0 s1 0)
        (vop3! b t vop-gt (pick halves? el-i32 e) d 0 1)
        ;; `hi > hi | hi = hi & lo > lo`.
        (when
          halves?
          (vop3! b t vop-eq el-i32 0 0 1)
          (vshuf! b 1 d 160)
          (vop3! b t vop-and e 0 0 1)
          (vop3! b t vop-or e d d 0)
          (vshuf! b d d 245))])))

;; `d = s1 * s2` for integer lanes without a product of their own, in %xmm0 and
;; %xmm1.
(define (vec-mul!
  [b : (&mut mo.MirFnBuilder)]
  [t : i64]
  [e : i64]
  [d : i64]
  [s1 : i64]
  [s2 : i64]) : unit
  (cond
    ;; The products of the high bytes of 16-bit lanes, then of the low ones.
    [(el-in? e el-8)
      (vshi! b t vop-shr-i el-16 0 s1 8)
      (vshi! b t vop-shr-i el-16 1 s2 8)
      (vop3! b t vop-mul el-16 0 0 1)
      (vshi! b t vop-shl-i el-16 0 0 8)
      (vop3! b t vop-mul el-16 d s1 s2)
      (vshi! b t vop-shl-i el-16 d d 8)
      (vshi! b t vop-shr-i el-16 d d 8)
      (vop3! b t vop-or e d d 0)]
    ;; SSE2 multiplies lanes 0 and 2, then 1 and 3.
    [(el-in? e el-32)
      (vop3! b t vop-mul-half el-i64 0 s1 s2)
      (vshuf! b 0 0 8)
      (vshuf! b 1 s1 245)
      (vshuf! b d s2 245)
      (vop3! b t vop-mul-half el-i64 d d 1)
      (vshuf! b d d 8)
      (vimm! b vf.punpckldq 0 d 0)
      (vmov! b t d 0)]
    ;; `lo * lo + ((hi * lo + lo * hi) << 32)`.
    [else
      (vshi! b t vop-shr-i e 0 s1 32)
      (vop3! b t vop-mul-half e 0 0 s2)
      (vshi! b t vop-shr-i e 1 s2 32)
      (vop3! b t vop-mul-half e 1 1 s1)
      (vop3! b t vop-add e 0 0 1)
      (vshi! b t vop-shl-i e 0 0 32)
      (vop3! b t vop-mul-half e d s1 s2)
      (vop3! b t vop-add e d d 0)]))

;; `d = l op r`, a shift of `e` lanes by lane counts that x86 has none for. A
;; signed 64-bit one is the logical one of `l` with its sign bit flipped, less
;; that of the bit. Lanes of 8 and 16 bits shift in wider ones, one position of
;; those after the other: %xmm0 takes the lane, %xmm1 its count, and XMM14 or
;; XMM15 the lanes done.
(define (vec-shift!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& c LeafCtx)]
  [ins : (& c ir.CompilerIrInstr)]
  [t : i64]
  [op : i64]
  [e : i64]
  [d : i64]
  [l : (& c ir.CompilerIrValue)]
  [r : (& c ir.CompilerIrValue)]) : bool
  (when
    (= e el-i64)
    (let
      [lx : i64 (vin! b ctx ins l)]
      [rx : i64 (vin! b ctx ins r)]
      (when (or (< lx 0) (< rx 0)) (return false))
      (vec-sign-bit! b t e 0)
      (vop3! b t vop-shr 128 1 0 rx)
      (vop3! b t vop-xor e 0 0 lx)
      (vop3! b t vop-shr 128 0 0 rx)
      (vop3! b t vop-sub e d 0 1)
      (return true)))
  (let
    [bits : i64 (* 8 (elem-bytes e))]
    ;; AVX2 shifts 32-bit lanes, AVX-512 16-bit ones too.
    [wide : i64 (pick (ty-vz? t) 16 32)]
    [we : i64
      (if (= wide 16)
        el-16
        el-32)]
    ;; The type by which the wide lanes shift: the sign of `e`'s.
    [se : i64
      (pick (el-in? e el-unsigned) (bit-and we el-unsigned) (bit-and we 85))]
    [top : i64 (- wide bits)]
    ;; An operand without a register is loaded into %xmm0 or %xmm1 each time.
    [l? : bool (>= (vx ctx l) 0)]
    [r? : bool (>= (vx ctx r) 0)]
    [lx : i64 (pick l? (vx ctx l) 0)]
    [rx : i64 (pick r? (vx ctx r) 1)]
    [acc : i64 (pick (or (= lx 15) (= rx 15)) 14 15)]
    (for [p (it.range 0 (/ wide bits))]
      (let
        [at : i64 (* p bits)]
        [up : i64 (- top at)]
        ;; The first position's lanes go to `acc`.
        [out : i64 (pick (= at 0) acc 0)]
        (unless
          (and (or l? (vcopy! b ctx 0 l)) (or r? (vcopy! b ctx 1 r)))
          (return false))
        (when (> up 0) (vshi! b t vop-shl-i we 1 rx up))
        (vshi! b t vop-shr-i we 1 (pick (> up 0) 1 rx) top)
        (if (= op vop-shl)
          ;; Only the lanes below have to go first: those above shift out.
          (begin
            (when (> at 0) (vshi! b t vop-shr-i we 0 lx at))
            (vop3! b t vop-shl we 0 (pick (> at 0) 0 lx) 1)
            (vshi! b t vop-shl-i we 0 0 top)
            (when (> up 0) (vshi! b t vop-shr-i we out 0 up)))
          (begin
            (when (> up 0) (vshi! b t vop-shl-i we 0 lx up))
            (vop3! b t vop-shr se 0 (pick (> up 0) 0 lx) 1)
            (vshi! b t vop-shr-i we out 0 top)
            (when (> at 0) (vshi! b t vop-shl-i we 0 0 at))))
        (when (> at 0) (vop3! b t vop-or e (pick (= up 0) d acc) acc 0))))
    true))

;; Copy vector or opmask `s` of type `t`.
(define (vmove! [b : (&mut mo.MirFnBuilder)] [t : i64] [d : i64] [s : i64]) : unit
  (cond
    [(= d s) unit]
    [(ty-vk? t) (zop! b vf.kmovq-kk d s 0)]
    [(ty-vw? t) (vec-ins! b (vty-bytes t) (vec-load-row t) d s 0 0)]
    [else (vmov! b t d s)]))

;; Copy vector var `v` into register `x`, from its home or its slot.
(define (vcopy!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& c LeafCtx)]
  [x : i64]
  [v : (& c ir.CompilerIrValue)]) : bool
  (let
    [r : i64 (vx ctx v)]
    [slot : i64 (vec-slot ctx v)]
    [t : i64 (vec-of (& ctx.tys) v)]
    (cond
      [(>= r 0) (vmove! b t x r)]
      [(!= slot no-slot) (vec-slot-load! b t x slot)]
      [else (return false)])
    true))

;; Whether `seq` has a `vec-shift!`, a scan with a carry or an AVX2 `vec-reduce!`
;; that wants XMM15. It takes XMM14 instead just for an operand or result in
;; XMM15, and a function with a spilled vector reserves both.
(define (vec-third-temp? [seq : (& ir.CompilerIrBlockSeq)]) : bool
  (any? [bi (it.range 0 seq.len)]
    (match (& (array-ref seq.slots bi))
      [(Block _ ins)
        (any? [i (it.range 0 ins.len)]
          (match (& (array-ref ins.slots i))
            [(VectorBinOp p)
              (and
                (el-in? (elem-of (& p.ty)) (bit-or el-8 el-16))
                (ir.compiler-ir-binop-shift? (& p.op))
                (<
                  (vec-op-row
                    (vec-ty p.lanes (& p.ty))
                    (binop-vop (& p.op))
                    (elem-of (& p.ty)))
                  0))]
            [(VectorReduce _ (or (Min) (Max)) _ lanes ty)
              (and (= lanes 4) (= (elem-of (& (ir-ty ty))) el-i64))]
            [(VectorPrefix p)
              (match (& p.carry)
                [(Unit) false]
                [_ (!= (elem-of (& p.ty)) el-bool)])]
            [_ false]))])))

;; Lower the `VectorBinOp` `ins` into `d`.
(define (vec-binop!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& c LeafCtx)]
  [ins : (& c ir.CompilerIrInstr)]
  [d : i64]) : bool
  (match ins
    [(VectorBinOp p)
      (let
        [t : i64 (vec-ty p.lanes (& p.ty))]
        [e : i64 (elem-of (& p.ty))]
        [op : i64 (binop-vop (& p.op))]
        [k : i64 (vec-op-row t op e)]
        (when (< d 0) (return false))
        (when
          (and (< k 0) (!= op vop-mul))
          (return (vec-shift! b ctx ins t op e d (& p.lhs) (& p.rhs))))
        (let
          [lx : i64 (vin! b ctx ins (& p.lhs))]
          (when (< lx 0) (return false))
          (when
            (and (ty-vw? t) (>= k 0))
            (return (vec-op-in! b ctx t k d lx (& p.rhs))))
          (let
            [rx : i64 (vin! b ctx ins (& p.rhs))]
            (when (< rx 0) (return false))
            (if (< k 0)
              (vec-mul! b t e d lx rx)
              (vec3!
                b
                t
                k
                (vop-commutes?
                  op
                  e
                  (!=
                    (bit-and
                      (bit-or
                        (vec-of (& ctx.tys) (& p.lhs))
                        (vec-of (& ctx.tys) (& p.rhs)))
                      ty-vnn)
                    0))
                d
                lx
                rx
                0))
            true)))]
    [_ false]))

;; Lower the `Splat` `ins` into vector `d`, or opmask `kd`.
(define (vec-splat!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& c LeafCtx)]
  [pi : bs.CompilerBackendProgramIndex]
  [ins : (& c ir.CompilerIrInstr)]
  [d : i64]
  [kd : i64]) : bool
  (match ins
    [(Splat dv v lanes ty)
      (let
        [t : i64 (array-ref ctx.tys dv)]
        [e : i64 (elem-of ty)]
        [rv (resolve-val ctx v)]
        [bool? : bool (= e el-bool)]
        ;; A true `bool` lane is all ones.
        [n : opt64.Option
          (match (const-val rv)
            [(Some n) (Some (pick bool? (- 0 n) n))]
            [(None) (None)])]
        [zero? : bool
          (match rv
            [(F64 bits) (= bits (cast 0 : u64))]
            [_
              (match n
                [(Some n) (= n 0)]
                [(None) false])])]
        [ones? : bool
          (match n
            [(Some n) (= n -1)]
            [(None) false])]
        [le : i64 (pick bool? el-i8 e)]
        [slot : i64 (spill-slot ctx rv)]
        (when (ty-vk? t) (return (k-splat! b ctx pi rv lanes kd)))
        (when (< d 0) (return false))
        (cond
          [zero?
            (vop3! b t vop-xor el-i64 d d d)
            (return true)]
          [(el-in? e el-float)
            (unless (load-fp! b ctx pi rv (elem-fp-ty e) d) (return false))
            (if (ty-vw? t)
              (vec-ins! b (vty-bytes t) (vec-op-row t vop-splat e) d d 0 0)
              ;; Lane 0 of a f32x4, or both halves of a f64x2's.
              (vimm! b vf.shufps d d (pick (= e el-f32) 0 68)))
            (return true)]
          [(and ones? (ty-vz? t))
            (vec-ins! b 64 vf.vpternlogd-z d d d 255)
            (return true)]
          [ones?
            (vop3! b t vop-eq el-i32 d d d)
            (return true)]
          [(and (ty-vw? t) (!= slot no-slot) (not bool?))
            (vec-mem!
              b
              (vty-bytes t)
              (vec-op-row t vop-splat e)
              d
              0
              (rsp-addr slot))
            (return true)]
          [else unit])
        (let
          [g : i64 (pick bool? -1 (gp-of ctx v))]
          (cond
            [(>= g 0) unit]
            [(and (= slot no-slot) (< ctx.s1 0)) (return false)]
            [(and (not (ty-vw? t)) (!= slot no-slot) (not bool?))
              (fp-load-rsp! b 8 d slot)]
            [else
              (set! g (lane-word! b ctx pi rv bool?))
              (when (< g 0) (return false))])
          (cond
            [(ty-vz? t) (vec-ins! b 64 (vec-op-row t vop-splat-g le) d g 0 0)]
            [(ty-vy? t)
              (yg2x! b d g)
              (yop! b (vec-op-row t vop-splat le) d d 0)]
            [else
              (when (>= g 0) (fp-g2x! b 8 d g))
              (when (= (elem-bytes le) 1) (vop! b vf.punpcklbw d d))
              (when (<= (elem-bytes le) 2) (vop! b vf.punpcklwd d d))
              (if (= (elem-bytes le) 8)
                (vop! b vf.punpcklqdq d d)
                (vshuf! b d d 0))]))
        true)]
    [_ false]))

;; Scalar `v` in scratch register `ctx.s1`, a `bool` as 0 or -1; or -1.
(define (lane-word!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& c LeafCtx)]
  [pi : bs.CompilerBackendProgramIndex]
  [v : (& c ir.CompilerIrValue)]
  [bool? : bool]) : i64
  (let
    [r : i64 ctx.s1]
    (cond
      [(< r 0) -1]
      [bool?
        (unless (load-ext! b ctx pi v 65 r) (return -1))
        (alu! b mo.mir-op-neg 8 0 r 0 0)
        r]
      [(load! b ctx pi v 24 r) r]
      [else -1])))

;; Every one of the `lanes` low bits of opmask `kd` set to `bool` `v`.
(define (k-splat!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& c LeafCtx)]
  [pi : bs.CompilerBackendProgramIndex]
  [v : (& c ir.CompilerIrValue)]
  [lanes : i64]
  [kd : i64]) : bool
  (let
    [r : i64 (lane-word! b ctx pi v true)]
    (when (or (< r 0) (< kd 0)) (return false))
    (when (< lanes 64) (low-bits! b r lanes))
    (vec-ins! b 64 vf.kmovq-gk kd r 0 0)
    true))

;; The lanes in which masks `l` and `r` differ, or agree if `eq?`, into mask `d`.
(define (mask-compare!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& c LeafCtx)]
  [ins : (& c ir.CompilerIrInstr)]
  [l : (& c ir.CompilerIrValue)]
  [r : (& c ir.CompilerIrValue)]
  [lanes : i64]
  [eq? : bool]
  [d : i64]) : bool
  (let
    [t : i64 (vec-of (& ctx.tys) l)]
    [k? : bool (ty-vk? t)]
    [lx : i64
      (if k?
        (kin! b ctx ins l)
        (vin! b ctx ins l))]
    [rx : i64
      (if k?
        (kin! b ctx ins r)
        (vin! b ctx ins r))]
    (when (or (< d 0) (< lx 0) (< rx 0)) (return false))
    (if k?
      (zop! b vf.kxorq d lx rx)
      (vop3! b t vop-xor el-i64 d lx rx))
    (cond
      [(not eq?) unit]
      [k? (mask-not-z! b lanes d d)]
      [else (vec-not! b t d d)])
    true))

;; Lower the compare `ins` into the lane mask `d`: an opmask in AVX-512.
(define (vec-compare!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& c LeafCtx)]
  [ins : (& c ir.CompilerIrInstr)]
  [d : i64]) : bool
  (match ins
    [(VectorCompare p)
      (when
        (= (elem-of (& p.ty)) el-bool)
        (return
          (mask-compare!
            b
            ctx
            ins
            (& p.lhs)
            (& p.rhs)
            p.lanes
            (= (compare-code (& p.op)) 0)
            d)))
      (let
        [t : i64 (vec-ty p.lanes (& p.ty))]
        [e : i64 (elem-of (& p.ty))]
        [k : i64 (vec-op-row t vop-cmp e)]
        [cc : i64 (compare-code (& p.op))]
        [lx : i64 (vin! b ctx ins (& p.lhs))]
        [rx : i64 (vin! b ctx ins (& p.rhs))]
        ;; `a > b` as `b < a`, where no form has a greater.
        [swap? : bool
          (if (>= k 0)
            (and (> cc 4) (not (ty-vw? t)))
            (or (= cc 1) (= cc 5)))]
        [s1 : i64 (pick swap? rx lx)]
        [s2 : i64 (pick swap? lx rx)]
        (when (or (< d 0) (< lx 0) (< rx 0)) (return false))
        (cond
          [(>= k 0)
            (vec3!
              b
              t
              k
              (or (= cc 0) (= cc 4))
              d
              s1
              s2
              ;; A float `not less` holds for a NaN too: the ordered greater, 13
              ;; and 14.
              (cond
                [swap? (- 7 cc)]
                [(and (> cc 4) (el-in? e el-float)) (+ cc 8)]
                [else cc]))]
          [else
            (if (or (= cc 0) (= cc 4))
              (vec-eq! b t e d s1 s2)
              (vec-gt! b t e d s1 s2))
            (when (or (= cc 2) (= cc 4) (= cc 5)) (vec-not! b t d d))])
        true)]
    [_ false]))

;; The scale field for elements of `n` bytes, a power of two up to 8.
(define (log2 [n : i64]) : i64
  (cond [(= n 8) 3] [(= n 4) 2] [(= n 2) 1] [else 0]))

;; A mask of type `mt` with the first `n` of `lanes` lanes active into vector or
;; opmask `dx`, by scratch register `ctx.s1`.
(define (first-lanes-mask!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& c LeafCtx)]
  [n : i64]
  [lanes : i64]
  [mt : i64]
  [dx : i64]) : unit
  (let
    [r : i64 ctx.s1]
    [y? : bool (ty-vy? mt)]
    (cond
      [(ty-vk? mt)
        (if (= n 0)
          (zop! b vf.kxorq dx dx dx)
          (let
            [bits : i64 (pick (= n 64) -1 (- (shl 1 (bit-and n 63)) 1))]
            ;; A 32-bit move clears the upper half.
            (mov! b mo.mir-op-mov-ri (pick (> n 32) 8 4) r 0 0 bits)
            (vec-ins! b 64 (pick (> lanes 16) vf.kmovq-gk vf.kmovw-gk) dx r 0 0)))]
      [(or (= n 0) (= n lanes))
        (if y?
          (yop! b (pick (= n 0) vf.vpxor vf.vpcmpeqd) dx dx dx)
          (vop! b (pick (= n 0) vf.pxor vf.pcmpeqd) dx dx))]
      [else
        ;; 32 x 0xff, then as many zeros.
        (let
          [a : MirAddr
            (addr-add-disp
              (sym-addr! b (& (bf.compiler-backend-tail-mask-table-label)))
              (- 32 (* n (/ (pick y? 32 16) lanes))))]
          (if y?
            (vec-mem! b 32 vf.vmovdqu-load dx 0 a)
            (fp-ins!
              b
              8
              mo.mir-fp-load
              dx
              a.base
              no-reg
              0
              mo.mir-fp-vec-flag
              a.disp)))])))

;; The `lanes`-lane tail mask of `end - idx` (mask type `mt`) into vector or
;; opmask `dx`: clamp `end - idx` to `[0, lanes]` and load
;; the 16 or 32 bytes at `table + 32 - rem * lane-bytes` (32 x 0xff, then as many
;; zeros). An opmask takes the sign bits of 16 bytes at `table + 32 - rem`, `rem`
;; ones, or tests all 64 there: the table has 32 x 0xff before it too. Constant
;; bounds need no clamp.
(define (tail-mask!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& c LeafCtx)]
  [pi : bs.CompilerBackendProgramIndex]
  [idx : (& c ir.CompilerIrValue)]
  [end : (& c ir.CompilerIrValue)]
  [lanes : i64]
  [mt : i64]
  [dx : i64]) : bool
  (let
    [rem : i64 ctx.s1]
    [tmp : i64 ctx.s2]
    [ix : i64 (gp-of ctx idx)]
    [slot : i64 (spill-slot ctx idx)]
    [ic : opt64.Option (const-val (resolve-val ctx idx))]
    (when (or (< dx 0) (< rem 0) (< tmp 0)) (return false))
    (match ic
      [(Some first)
        (match (const-val (resolve-val ctx end))
          [(Some past)
            (let
              [n : i64 (- past first)]
              [n : i64 (pick (< n 0) 0 (pick (> n lanes) lanes n))]
              (first-lanes-mask! b ctx n lanes mt dx)
              (return true))]
          [(None) unit])]
      [(None) unit])
    (alu! b mo.mir-op-alu-rr 4 mo.mir-alu-xor tmp tmp 0)
    (unless (load! b ctx pi end 24 rem) (return false))
    (cond
      [(>= ix 0) (alu! b mo.mir-op-alu-rr 8 mo.mir-alu-sub rem ix 0)]
      [(!= slot no-slot) (rsp-alu-rm! b 8 mo.mir-alu-sub rem slot)]
      [else
        (match ic
          [(Some n) (alu! b mo.mir-op-alu-ri 8 mo.mir-alu-sub rem 0 n)]
          [(None) (return false)])])
    (alu! b mo.mir-op-cmovcc 8 14 rem tmp 0)
    (mov! b mo.mir-op-mov-ri 4 tmp 0 0 lanes)
    (cmp! b mo.mir-op-cmp-rr 8 rem tmp 0)
    (alu! b mo.mir-op-cmovcc 8 7 rem tmp 0)
    (alu! b mo.mir-op-neg 8 0 rem 0 0)
    (mov!
      b
      mo.mir-op-lea-sym
      8
      tmp
      0
      0
      (mo.mir-fn-builder-intern-sym!
        b
        (& (bf.compiler-backend-tail-mask-table-label))))
    (cond
      [(and (ty-vk? mt) (> lanes 16))
        (vec-mem!
          b
          64
          vf.vmovdqu64-z-load
          0
          0
          (MirAddr true false tmp rem 0 32))
        (vec-ins! b 64 vf.vpxord-z 1 1 1 0)
        (vec-ins! b 64 vf.vpcmpub-z dx 0 1 4)]
      [(ty-vk? mt)
        (fp-ins! b 8 mo.mir-fp-load 0 tmp rem 0 mo.mir-fp-vec-flag 32)
        (fp-ins! b 4 mo.mir-fp-x2g tmp 0 0 0 mo.mir-fp-vec-flag 0)
        (vec-ins! b 64 vf.kmovw-gk dx tmp 0 0)]
      [(ty-vy? mt)
        (vec-mem!
          b
          32
          vf.vmovdqu-load
          dx
          0
          (MirAddr true false tmp rem (log2 (/ 32 lanes)) 32))]
      [else
        (fp-ins!
          b
          8
          mo.mir-fp-load
          dx
          tmp
          rem
          (log2 (/ 16 lanes))
          mo.mir-fp-vec-flag
          32)])
    true))

;; --- 256-bit AVX2 vectors ----------------------------------------------------
;; As the 128-bit class, homed in XMM2-13 with XMM0/1 scratch, but every
;; instruction is VEX encoded, three-operand, and a single-use vector load
;; lowers with the op it folds into (`vec-load-run!`).
(define (yop!
  [b : (&mut mo.MirFnBuilder)]
  [k : i64]
  [d : i64]
  [s1 : i64]
  [s2 : i64]) : unit
  (vec-ins! b 32 k d s1 s2 0))

(define (yimm!
  [b : (&mut mo.MirFnBuilder)]
  [k : i64]
  [d : i64]
  [s : i64]
  [imm : i64]) : unit
  (vec-ins! b 32 k d s 0 imm))

;; The rows of a 256- or 512-bit load or move, and of a store, in vector type
;; `t`'s domain.
(define (vec-load-row [t : i64]) : i64
  (if (ty-vf? t)
    (vec-row t -1 vf.vmovups-load vf.vmovups-z-load)
    (vec-row t -1 vf.vmovdqu-load vf.vmovdqu64-z-load)))

(define (vec-store-row [t : i64]) : i64
  (if (ty-vf? t)
    (vec-row t -1 vf.vmovups-store vf.vmovups-z-store)
    (vec-row t -1 vf.vmovdqu-store vf.vmovdqu64-z-store)))

;; `vmovq %gp, %xmm(d)`.
(define (yg2x! [b : (&mut mo.MirFnBuilder)] [d : i64] [g : i64]) : unit
  (fp-ins! b 8 mo.mir-fp-g2x d g 0 0 mo.mir-fp-vex-movq-flag 0))

;; Which operand of the 256- or 512-bit binary op at `ii` is the single-use
;; vector load right before it, taken as its memory operand: 1 the right one,
;; 2 the left one of a commutative op (a float op only when its right operand
;; is provably non-NaN, so the NaN that propagates stays the left one's), else
;; 0; also 0 for the and of a planned sign-bit compare, which is not lowered.
(define (y-fold-side
  [ctx : (& c LeafCtx)]
  [instrs : (& c ir.CompilerIrInstrSeq)]
  [ii : i64]) : i64
  (when (>= ii instrs.len) (return 0))
  (match (& (array-ref instrs.slots ii))
    [(VectorUnOp p)
      (match (& (array-ref instrs.slots (- ii 1)))
        [(VectorLoad ld _ _ lanes ty)
          (pick
            (and
              (ty-vw? (vec-ty lanes (& (ir-ty ty))))
              (var-ok? ld (array-length ctx.uses))
              (= (array-ref ctx.uses ld) 1)
              (var-is? (& p.src) ld)
              (match (& p.mask)
                [(No) true]
                [_ false]))
            1
            0)]
        [_ 0])]
    [(VectorBinOp p)
      (match (& (array-ref instrs.slots (- ii 1)))
        [(VectorLoad ld _ _ lanes ty)
          (let
            [t : i64 (vec-ty lanes (& (ir-ty ty)))]
            [lhs? : bool (var-is? (& p.lhs) ld)]
            [rhs? : bool (var-is? (& p.rhs) ld)]
            [e : i64 (elem-of (& p.ty))]
            [op : i64 (binop-vop (& p.op))]
            (cond
              [(or
                  (not (ty-vw? t))
                  (not (var-ok? ld (array-length ctx.uses)))
                  (!= (array-ref ctx.uses ld) 1)
                  (= lhs? rhs?)
                  (sign-bit-and? ctx instrs ii)
                  ;; AVX2 multiplies i64 lanes in several `vpmuludq`s.
                  (< (vec-op-row t op e) 0))
                0]
              [rhs? 1]
              [(vop-commutes?
                  op
                  e
                  (!= (bit-and (vec-of (& ctx.tys) (& p.rhs)) ty-vnn) 0))
                2]
              [else 0]))]
        [_ 0])]
    [_ 0]))

;; Whether `ii` starts `a = load; b = load; c = a + b; d = c + s` (or
;; `s + c`) of single-use 256- or 512-bit i64 vars, which lowers as the text
;; backend's `d = s + [a]; d = d + [b]` (wrapping adds reassociate).
(define (y-reassoc?
  [ctx : (& c LeafCtx)]
  [instrs : (& c ir.CompilerIrInstrSeq)]
  [ii : i64]) : bool
  (when (>= (+ ii 3) instrs.len) (return false))
  (match (& (array-ref instrs.slots ii))
    [(VectorLoad la _ _ lanes ty)
      (match (& (array-ref instrs.slots (+ ii 1)))
        [(VectorLoad lb _ _ lanes-b ty-b)
          (match (& (array-ref instrs.slots (+ ii 2)))
            [(VectorBinOp p)
              (match (& (array-ref instrs.slots (+ ii 3)))
                [(VectorBinOp q)
                  (let
                    [t : i64 (vec-ty lanes (& (ir-ty ty)))]
                    [n : i64 (array-length ctx.uses)]
                    [add? : bool
                      (match p.op
                        [(Add) true]
                        [_ false])]
                    [add2? : bool
                      (match q.op
                        [(Add) true]
                        [_ false])]
                    [c : i64 p.dst]
                    (and
                      add?
                      add2?
                      (ty-vw? t)
                      (el-in? (elem-of (& (ir-ty ty))) el-int)
                      (= (vec-ty lanes-b (& (ir-ty ty-b))) t)
                      (= (vec-ty p.lanes (& p.ty)) t)
                      (= (vec-ty q.lanes (& q.ty)) t)
                      (!= la lb)
                      (var-ok? la n)
                      (var-ok? lb n)
                      (var-ok? c n)
                      (= (array-ref ctx.uses la) 1)
                      (= (array-ref ctx.uses lb) 1)
                      (= (array-ref ctx.uses c) 1)
                      (or
                        (and (var-is? (& p.lhs) la) (var-is? (& p.rhs) lb))
                        (and (var-is? (& p.lhs) lb) (var-is? (& p.rhs) la)))
                      (!= (var-is? (& q.lhs) c) (var-is? (& q.rhs) c))
                      (let
                        [sv : (& c ir.CompilerIrValue)
                          (if (var-is? (& q.lhs) c)
                            (& q.rhs)
                            (& q.lhs))]
                        (and
                          (>= (vx ctx sv) 0)
                          (not (var-is? sv la))
                          (not (var-is? sv lb))))))]
                [_ false])]
            [_ false])]
        [_ false])]
    [_ false]))

;; Lower the `y-reassoc?` run at `ii` into the last add's home, returning as
;; `vec-load-run!`.
(define (y-reassoc!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& c LeafCtx)]
  [pi : bs.CompilerBackendProgramIndex]
  [instrs : (& c ir.CompilerIrInstrSeq)]
  [ii : i64]) : i64
  (match (& (array-ref instrs.slots ii))
    [(VectorLoad _ base-a idx-a _ ty-a)
      (match (& (array-ref instrs.slots (+ ii 1)))
        [(VectorLoad _ base-b idx-b _ ty-b)
          (match (& (array-ref instrs.slots (+ ii 3)))
            [(VectorBinOp q)
              (let
                [dr : i64 (array-ref ctx.regs q.dst)]
                [dx : i64 (pick (xmm-reg? dr) (xmm-idx dr) -1)]
                [sx : i64
                  (vx
                    ctx
                    (if (var-is?
                      (& q.lhs)
                      (match (& (array-ref instrs.slots (+ ii 2)))
                        [(VectorBinOp p) p.dst]
                        [_ -1]))
                      (& q.rhs)
                      (& q.lhs)))]
                [ety-a : ast.AstType (ir-ty ty-a)]
                [ety-b : ast.AstType (ir-ty ty-b)]
                [t : i64 (vec-ty q.lanes (& q.ty))]
                [k : i64 (vec-op-row t vop-add (elem-of (& q.ty)))]
                (when (or (< dx 0) (< sx 0)) (return -2))
                (let
                  [a : MirAddr (vec-addr! b ctx pi base-a idx-a (& ety-a))]
                  (unless a.ok (return -1))
                  (vec-mem! b (vty-bytes t) k dx sx a))
                (let
                  [a : MirAddr (vec-addr! b ctx pi base-b idx-b (& ety-b))]
                  (unless a.ok (return -1))
                  (vec-mem! b (vty-bytes t) k dx dx a))
                (+ ii 4))]
            [_ -2])]
        [_ -2])]
    [_ -2]))

;; Lower the 256- or 512-bit load at `ii` together with the ops that take it as
;; their memory operand: the index after the last of them, -1 when an address
;; finds no scratch, or -2 when the load lowers alone.
(define (vec-load-run!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& c LeafCtx)]
  [pi : bs.CompilerBackendProgramIndex]
  [instrs : (& c ir.CompilerIrInstrSeq)]
  [ii : i64]) : i64
  (when ctx.no-fuse? (return -2))
  (when (y-reassoc? ctx instrs ii) (return (y-reassoc! b ctx pi instrs ii)))
  (let
    [side : i64 (y-fold-side ctx instrs (+ ii 1))]
    (when (= side 0) (return -2))
    (let
      [op : (& c ir.CompilerIrInstr) (& (array-ref instrs.slots (+ ii 1)))]
      [d : i64 (ir.compiler-ir-instr-dst op)]
      [dr : i64 (array-ref ctx.regs d)]
      [t : i64 (array-ref ctx.tys d)]
      [k : i64
        (match op
          [(VectorBinOp p)
            (vec-op-row t (binop-vop (& p.op)) (elem-of (& p.ty)))]
          [(VectorUnOp p) (vec-op-row t vop-sqrt (elem-of (& p.ty)))]
          [_ -1])]
      [ox : i64
        (match op
          [(VectorBinOp p)
            (vx
              ctx
              (if (= side 1)
                (& p.lhs)
                (& p.rhs)))]
          [_ 0])]
      (when (reg-skip? dr) (return (+ ii 2)))
      (when (or (not (xmm-reg? dr)) (< k 0) (< ox 0)) (return -2))
      (match (& (array-ref instrs.slots ii))
        [(VectorLoad _ base idx _ ty)
          (let
            [ety : ast.AstType (ir-ty ty)]
            [a : MirAddr (vec-addr! b ctx pi base idx (& ety))]
            (when a.ok (vec-mem! b (vty-bytes t) k (xmm-idx dr) ox a))
            (pick a.ok (+ ii 2) -1))]
        [_ -2]))))

;; --- 512-bit AVX-512 vectors -------------------------------------------------
;; As the 256-bit class, homed in XMM2-13 (as ZMM) with XMM0/1 scratch, but
;; EVEX encoded (`mo.mir-fp-evex-width`, plus the opmask of a predicated op),
;; and lane masks live in opmask homes (k1-k6).
(define (zop!
  [b : (&mut mo.MirFnBuilder)]
  [k : i64]
  [d : i64]
  [s1 : i64]
  [s2 : i64]) : unit
  (vec-ins! b mo.mir-fp-evex-width k d s1 s2 0))

;; `valignq $imm, %zmm(s2), %zmm(s1), %zmm(d)`: lane `i` of `d` is lane
;; `i + imm` of `s1:s2` (`s2` the low half).
(define (zalign!
  [b : (&mut mo.MirFnBuilder)]
  [d : i64]
  [s1 : i64]
  [s2 : i64]
  [imm : i64]) : unit
  (vec-ins! b mo.mir-fp-evex-width vf.valignq-z d s1 s2 imm))

;; The rows of a 512-bit move, load or store that an opmask masks by lanes of
;; `e` elements.
(define (mask-load-row [e : i64]) : i64
  (let
    [w : i64 (elem-bytes e)]
    (cond
      [(= w 1) vf.vmovdqu8-z-load]
      [(= w 2) vf.vmovdqu16-z-load]
      [(= w 4) vf.vmovups-z-load]
      [else vf.vmovdqu64-z-load])))

(define (mask-store-row [e : i64]) : i64
  (let
    [w : i64 (elem-bytes e)]
    (cond
      [(= w 1) vf.vmovdqu8-z-store]
      [(= w 2) vf.vmovdqu16-z-store]
      [(= w 4) vf.vmovups-z-store]
      [else vf.vmovdqu64-z-store])))

;; As `vin!`, the opmask register holding lane mask operand `v` of `ins`.
(define (kin!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& c LeafCtx)]
  [ins : (& c ir.CompilerIrInstr)]
  [v : (& c ir.CompilerIrValue)]) : i64
  (vin-at! b ctx v (- (vec-reload-home ins v true) 48)))

;; The opmask register (1..7) holding lane mask var `v`, or -1.
(define (kx [ctx : (& c LeafCtx)] [v : (& c ir.CompilerIrValue)]) : i64
  (match v
    [(Var id)
      (let
        [r : i64 (array-ref ctx.regs id)]
        (pick (k-reg? r) (k-idx r) -1))]
    [_ -1]))

;; Lower the AVX-512 predicated access `ins`, a load into `d` or, of `bool`
;; lanes, opmask `kd`. An inactive lane reads no memory and loads zero.
(define (vec-masked-z!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& c LeafCtx)]
  [pi : bs.CompilerBackendProgramIndex]
  [ins : (& c ir.CompilerIrInstr)]
  [d : i64]
  [kd : i64]) : bool
  (let
    [ew : i64 mo.mir-fp-evex-width]
    (match ins
      [(PredicatedLoad p)
        (let
          [km : i64 (kin! b ctx ins (& p.mask))]
          [e : i64 (elem-of (& p.ty))]
          [bool? : bool (= e el-bool)]
          (when (or (< (pick bool? kd d) 0) (< km 0)) (return false))
          (let
            [a : MirAddr (vec-addr! b ctx pi (& p.base) (& p.index) (& p.ty))]
            (unless a.ok (return false))
            (vec-mem! b (+ ew (+ km 8)) (mask-load-row e) (pick bool? 0 d) 0 a)
            ;; The lanes whose byte is not zero.
            (when
              bool?
              (zop! b vf.vpxord-z 1 1 1)
              (vec-ins! b ew vf.vpcmpub-z kd 0 1 4))
            true))]
      [(PredicatedStore p)
        (let
          [e : i64 (elem-of (& p.ty))]
          [bool? : bool (= e el-bool)]
          [sx : i64
            (if bool?
              0
              (vin! b ctx ins (& p.value)))]
          [km : i64 (kin! b ctx ins (& p.mask))]
          (when (or (< sx 0) (< km 0)) (return false))
          ;; Bytes 1 for the lanes that are true. A spilled mask is in %k0, which
          ;; masks nothing, until %k7 is free of the value.
          (when
            bool?
            (let
              [kv : i64 (kin! b ctx ins (& p.value))]
              (when (< kv 0) (return false))
              (vec-ins! b ew vf.vpternlogd-z 1 1 1 255)
              (vec-ins! b (+ ew (+ kv 8)) vf.vpabsb-z 0 1 0 0)
              (when (= km 0) (zop! b vf.kmovq-kk 7 0 0) (set! km 7))))
          (let
            [a : MirAddr (vec-addr! b ctx pi (& p.base) (& p.index) (& p.ty))]
            (unless a.ok (return false))
            (vec-mem! b (+ ew km) (mask-store-row e) sx 0 a)
            true))]
      [_ false])))

;; Lower the `Select` `ins` into vector `d` or, of `bool` lanes in AVX-512,
;; opmask `kd`.
(define (vec-select!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& c LeafCtx)]
  [ins : (& c ir.CompilerIrInstr)]
  [d : i64]
  [kd : i64]) : bool
  (match ins
    [(Select p)
      (let
        [t : i64 (array-ref ctx.tys p.dst)]
        [e : i64 (elem-of (& p.ty))]
        ;; `f ^ (m & (t ^ f))`, for which %k0 and %k7 are enough even when all
        ;; three operands are spilled.
        (when
          (ty-vk? t)
          (let
            [kt : i64 (vin-at! b ctx (& p.on-true) 0)]
            [kf : i64 (vin-at! b ctx (& p.on-false) 7)]
            (when (or (< kd 0) (< kt 0) (< kf 0)) (return false))
            (zop! b vf.kxorq 0 kt kf)
            (let
              [km : i64 (vin-at! b ctx (& p.mask) 7)]
              (when (< km 0) (return false))
              (zop! b vf.kandq 0 0 km))
            (zop! b vf.kxorq kd 0 (vin-at! b ctx (& p.on-false) 7))
            (return true)))
        (let
          [m : i64
            (if (ty-vz? t)
              (kin! b ctx ins (& p.mask))
              (vin! b ctx ins (& p.mask)))]
          [tv : i64 (vin! b ctx ins (& p.on-true))]
          [fv : i64 (vin! b ctx ins (& p.on-false))]
          ;; A sign-bit mask of polarity 2 is set where the compare is false.
          [swap? : bool
            (match (& p.mask)
              [(Var mid) (= (/ (vsb-of ctx mid) 256) 2)]
              [_ false])]
          [tx : i64 (pick swap? fv tv)]
          [fx : i64 (pick swap? tv fv)]
          (when (or (< d 0) (< m 0) (< tv 0) (< fv 0)) (return false))
          (cond
            ;; The false lanes, then the true ones merged under the mask.
            [(ty-vz? t)
              (let
                [r : i64 (pick (and (= d tx) (!= d fx)) 0 d)]
                (vmove! b t r fx)
                (when
                  (!= r tx)
                  (vec-ins!
                    b
                    (+ mo.mir-fp-evex-width m)
                    (mask-load-row e)
                    r
                    tx
                    0
                    0))
                (vmove! b t d r))]
            ;; By the sign of a 64-bit lane, all a sign-bit mask has.
            [(ty-vy? t)
              (vec-ins!
                b
                32
                (pick (= (elem-bytes e) 8) vf.vblendvpd vf.vpblendvb)
                d
                fx
                tx
                m)]
            ;; `(m & t) | (~m & f)`.
            [else
              (let
                [r : i64 (pick (and (= d fx) (!= d m)) 1 d)]
                (vmov! b ty-vi 0 m)
                (vop! b vf.pand 0 tx)
                (vmov! b ty-vi r m)
                (vop! b vf.pandn r fx)
                (vop! b vf.por r 0)
                (vmov! b ty-vi d r))])
          true))]
    [_ false]))

;; Lower one vector instruction (`vec-instr?`) or a move of a vector var.
(define (lower-vec!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& c LeafCtx)]
  [pi : bs.CompilerBackendProgramIndex]
  [instrs : (& c ir.CompilerIrInstrSeq)]
  [ii : i64]) : bool
  (let
    [ins : (& c ir.CompilerIrInstr) (& (array-ref instrs.slots ii))]
    [d : i64 (ir.compiler-ir-instr-dst ins)]
    [t : i64
      (if (>= d 0)
        (array-ref ctx.tys d)
        0)]
    [slot : i64 (vec-slot ctx (& (ir.CompilerIrValue.Var d)))]
    ;; A spilled vector or opmask is computed in XMM14 or %k7, then stored.
    [dr : i64
      (cond
        [(< d 0) reg-dead]
        [(= slot no-slot) (array-ref ctx.regs d)]
        [(ty-vk? t) (+ 48 7)]
        [else (+ 32 14)])]
    ;; The and of a planned sign-bit compare lowers with the compare.
    (when
      (or (and (>= d 0) (reg-skip? dr)) (sign-bit-and? ctx instrs ii))
      (return true))
    (unless
      (lower-vec-ins!
        b
        ctx
        pi
        instrs
        ii
        t
        (pick (xmm-reg? dr) (xmm-idx dr) -1)
        (pick (k-reg? dr) (k-idx dr) -1))
      (return false))
    (when (!= slot no-slot) (vec-slot-store! b t (pick (ty-vk? t) 7 14) slot))
    true))

;; Whether both operands are the same var: a mask of a masked operation inside a
;; branch over the same lanes is combined with itself.
(define (same-var? [l : (& ir.CompilerIrValue)] [r : (& ir.CompilerIrValue)]) : bool
  (match l
    [(Var a) (var-is? r a)]
    [_ false]))

;; Lower vector instruction `ii` of `instrs` into vector register `d` or opmask
;; `kd`, whichever its def is.
(define (lower-vec-ins!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& c LeafCtx)]
  [pi : bs.CompilerBackendProgramIndex]
  [instrs : (& c ir.CompilerIrInstrSeq)]
  [ii : i64]
  [t : i64]
  [d : i64]
  [kd : i64]) : bool
  (let
    [ins : (& c ir.CompilerIrInstr) (& (array-ref instrs.slots ii))]
    [k? : bool (ty-vk? t)]
    (match ins
      [(Mov _ src _)
        (let
          [s : i64
            (if k?
              (kin! b ctx ins src)
              (vin! b ctx ins src))]
          (when (or (< (pick k? kd d) 0) (< s 0)) (return false))
          (vmove! b t (pick k? kd d) s)
          true)]
      [(Splat _ _ _ _) (vec-splat! b ctx pi ins d kd)]
      [(LaneId _ _ ty) (vec-lane-id! b t d (elem-bytes (elem-of ty)))]
      [(VectorLoad _ base idx _ ty)
        (when (< d 0) (return false))
        (let
          [ety : ast.AstType (ir-ty ty)]
          [a : MirAddr (vec-addr! b ctx pi base idx (& ety))]
          (when a.ok (vec-load-at! b t d a))
          a.ok)]
      [(VectorStore p)
        (let
          [sx : i64 (vin! b ctx ins (& p.value))]
          (when (< sx 0) (return false))
          (let
            [a : MirAddr (vec-addr! b ctx pi (& p.base) (& p.index) (& p.ty))]
            (when a.ok (vec-store-at! b (vec-ty p.lanes (& p.ty)) sx a))
            a.ok))]
      [(or (PredicatedLoad _) (PredicatedStore _))
        (if (= ctx.vw 64)
          (vec-masked-z! b ctx pi ins d kd)
          (vec-masked! b ctx pi ins d))]
      [(VectorBinOp _) (vec-binop! b ctx ins d)]
      [(VectorUnOp _) (vec-sqrt! b ctx ins d)]
      [(VectorCompare p)
        (if (> (vsb-of ctx p.dst) 0)
          (vec-sign-bit-mask! b ctx instrs ii d (vsb-of ctx p.dst))
          (vec-compare! b ctx ins (pick k? kd d)))]
      [(MaskBinOp _ op l r _)
        (let
          [vop : i64
            (match op
              [(And) vop-and]
              [(Or) vop-or])]
          [lx : i64
            (if k?
              (kin! b ctx ins l)
              (vin! b ctx ins l))]
          (when (or (< (pick k? kd d) 0) (< lx 0)) (return false))
          (cond
            [(same-var? l r) (vmove! b t (pick k? kd d) lx)]
            [k?
              (let
                [rx : i64 (kin! b ctx ins r)]
                (when (< rx 0) (return false))
                (zop! b (pick (= vop vop-and) vf.kandq vf.korq) kd lx rx))]
            [(ty-vw? t)
              (return (vec-op-in! b ctx t (vec-op-row t vop el-i64) d lx r))]
            [else
              (let
                [rx : i64 (vin! b ctx ins r)]
                (when (< rx 0) (return false))
                (vop3! b t vop el-i64 d lx rx))])
          true)]
      [(MaskNot _ v lanes)
        (let
          [s : i64
            (if k?
              (kin! b ctx ins v)
              (vin! b ctx ins v))]
          (when (or (< (pick k? kd d) 0) (< s 0)) (return false))
          (if k?
            (mask-not-z! b lanes kd s)
            (vec-not! b t d s))
          true)]
      [(Select _) (vec-select! b ctx ins d kd)]
      [(TailMask _ idx end lanes)
        (tail-mask! b ctx pi idx end lanes t (pick k? kd d))]
      [(VectorPrefix _) (vec-prefix! b ctx ins d kd)]
      [(GatherLoad _) (vec-gather! b ctx pi ins d)]
      [(VectorShuffle _) (vec-shuffle! b ctx ins d)]
      [(VectorReduce _ _ _ _ _) (vec-reduce! b ctx ins)]
      [(MaskReduce _ _ _ _) (vec-mask-reduce! b ctx ins)]
      [_ false])))

;; `kd = ~k` in the low `lanes` bits: those past the lanes of an opmask stay
;; clear.
(define (mask-not-z!
  [b : (&mut mo.MirFnBuilder)]
  [lanes : i64]
  [kd : i64]
  [k : i64]) : unit
  (zop! b (k-row lanes vf.knotb vf.knotw vf.knotd vf.knotq) kd k 0))

;; Lower the `Sqrt` `ins` into `d`. A masked one zeroes its inactive lanes;
;; without opmasks before the operation, which spares it theirs.
(define (vec-sqrt!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& c LeafCtx)]
  [ins : (& c ir.CompilerIrInstr)]
  [d : i64]) : bool
  (match ins
    [(VectorUnOp p)
      (let
        [t : i64 (vec-ty p.lanes (& p.ty))]
        [w : i64 (vty-bytes t)]
        [k : i64 (vec-op-row t vop-sqrt (elem-of (& p.ty)))]
        [sx : i64 (vin! b ctx ins (& p.src))]
        (when (or (< d 0) (< sx 0) (< k 0)) (return false))
        (match (& p.mask)
          [(No) (vec-ins! b w k d sx 0 0)]
          [(Some m)
            (let
              [mx : i64
                (if (ty-vz? t)
                  (kin! b ctx ins m)
                  (vin! b ctx ins m))]
              (cond
                [(< mx 0) (return false)]
                [(ty-vz? t) (vec-ins! b (+ w (+ mx 8)) k d sx 0 0)]
                [else
                  (vop3! b t vop-and el-i64 d sx mx)
                  (vec-ins! b w k d d 0 0)]))])
        true)]
    [_ false]))

;; `d = op(a, c)`, a minimum or maximum, of AVX2 or AVX-512 lanes; vector `m`
;; takes a compare that AVX2 needs for 64-bit ones.
(define (vec-minmax!
  [b : (&mut mo.MirFnBuilder)]
  [t : i64]
  [op : i64]
  [e : i64]
  [d : i64]
  [a : i64]
  [c : i64]
  [m : i64]) : unit
  (if (>= (vec-op-row t op e) 0)
    (vop3! b t op e d a c)
    (let
      [min? : bool (= op vop-min)]
      (vop3! b t vop-gt e m a c)
      (vec-ins! b 32 vf.vpblendvb d (pick min? a c) (pick min? c a) m))))

;; The last `e` lane of `s` in lane 0 of `d`, and zeros after it, but not in
;; AVX-512.
(define (vec-last!
  [b : (&mut mo.MirFnBuilder)]
  [t : i64]
  [e : i64]
  [d : i64]
  [s : i64]) : unit
  (let
    [sz : i64 (elem-bytes e)]
    (cond
      [(ty-vz? t)
        (zalign! b d s s 7)
        (when (< sz 8) (vec-ins! b 16 vf.vpsrldq-i d d 0 (- 8 sz)))]
      [(ty-vy? t)
        (yimm! b vf.vextracti128 d s 1)
        (vec-ins! b 16 vf.vpsrldq-i d d 0 (- 16 sz))]
      [else
        (vmov! b ty-vi d s)
        (vimm! b vf.psrldq-i d d (- 16 sz))])))

;; An SSE2 minimum or maximum of lanes, which go through general registers: in
;; the result's home or a scratch register, and in another one.
(define (sse2-minmax-reduce!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& c LeafCtx)]
  [min? : bool]
  [w : i64]
  [d : i64]
  [sx : i64]) : bool
  (let
    [dr : i64 (array-ref ctx.regs d)]
    [r : i64 (pick (gp-reg? dr) dr ctx.s1)]
    [r2 : i64 (pick (gp-reg? dr) ctx.s1 ctx.s2)]
    (when (or (< r 0) (< r2 0)) (return false))
    (fp-x2g! b w r sx)
    (vmov! b ty-vi 0 sx)
    (for [_ (it.range 1 (/ 16 w))]
      (vimm! b vf.psrldq-i 0 0 w)
      (fp-x2g! b w r2 0)
      (cmp! b mo.mir-op-cmp-rr w r2 r 0)
      (alu! b mo.mir-op-cmovcc 8 (pick min? 12 15) r r2 0))
    (store-var! b ctx d r)))

;; Lower the `VectorReduce` `ins`: each step combines the upper half of what is
;; left with the lower one, in %xmm0 and %xmm1, and lane 0 is the result.
(define (vec-reduce!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& c LeafCtx)]
  [ins : (& c ir.CompilerIrInstr)]) : bool
  (match ins
    [(VectorReduce d rop src lanes ity)
      (let
        [ety : ast.AstType (ir-ty ity)]
        [e : i64 (elem-of (& ety))]
        [t : i64 (vec-ty lanes (& ety))]
        [acc : i64 (vin! b ctx ins src)]
        [op : i64
          (match rop
            [(Min) vop-min]
            [(Max) vop-max]
            [_ vop-add])]
        ;; A half of a ZMM register is VEX encoded, if that has the operation.
        [ht : i64
          (cond
            [(not (ty-vw? t)) t]
            [(and (ty-vz? t) (< (vec-op-row ty-vy op e) 0)) t]
            [else (bit-or (vbase t) ty-vy)])]
        [k : i64 (vec-op-row ht op e)]
        (when (< acc 0) (return false))
        (when
          (and (not (ty-vw? t)) (< k 0))
          (return
            (sse2-minmax-reduce! b ctx (= op vop-min) (elem-bytes e) d acc)))
        (match rop
          [(LastLane)
            (vec-last! b t e 0 acc)
            (set! acc 0)]
          [_
            (let
              [half : i64 (vty-bytes t)]
              (while (> half (elem-bytes e))
                (set! half (/ half 2))
                (let
                  [hi : i64 (pick (= acc 0) 1 0)]
                  (cond
                    [(= half 32) (vec-ins! b 64 vf.vextracti64x4-z hi acc 0 1)]
                    [(= half 16) (yimm! b vf.vextracti128 hi acc 1)]
                    [(ty-vw? t) (vec-ins! b 16 vf.vpsrldq-i hi acc 0 half)]
                    [else
                      (vmov! b ty-vi hi acc)
                      (vimm! b vf.psrldq-i hi hi half)])
                  (cond
                    [(ty-vz? ht) (vec-ins! b 64 k hi acc hi 0)]
                    [(< k 0) (vec-minmax! b t op e hi acc hi 15)]
                    [(ty-vw? t)
                      (vec-ins! b (pick (= half 32) 32 16) k hi acc hi 0)]
                    [(vop-commutes? op e false) (vop! b k hi acc)]
                    [else
                      (vmov! b t (- 1 hi) acc)
                      (vop! b k (- 1 hi) hi)
                      (set! hi (- 1 hi))])
                  (set! acc hi))))])
        (cond
          [(el-in? e el-float) (store-fp-var! b ctx d (elem-fp-ty e) acc)]
          [(= (array-ref ctx.regs d) reg-spill)
            (fp-store-rsp! b 8 acc (array-ref ctx.slots d))
            true]
          [(not (gp-reg? (array-ref ctx.regs d))) false]
          [(and (ty-vw? t) (= (elem-bytes e) 8))
            (fp-ins!
              b
              8
              mo.mir-fp-x2g
              (array-ref ctx.regs d)
              acc
              0
              0
              mo.mir-fp-vex-movq-flag
              0)
            true]
          [else
            (fp-x2g! b (elem-bytes e) (array-ref ctx.regs d) acc)
            true]))]
    [_ false]))

;; Every 4- or 8-byte `e` lane of `d` = the last one of `s`, by %xmm0.
(define (vec-splat-last!
  [b : (&mut mo.MirFnBuilder)]
  [t : i64]
  [e : i64]
  [d : i64]
  [s : i64]) : unit
  (cond
    [(ty-vz? t)
      (zalign! b 0 s s 7)
      (when (= (elem-bytes e) 4) (vec-ins! b 16 vf.vpsrldq-i 0 0 0 4))
      (vec-ins! b 64 (vec-op-row t vop-splat e) d 0 0 0)]
    [(= (elem-bytes e) 8) (yimm! b vf.vpermq-i d s 255)]
    [else
      ;; Not `vpermq`, which takes longer on Zen 3; a scan waits for this.
      (vec-ins! b 32 vf.vperm2i128 d s s 17)
      (yimm! b vf.vpshufd-i d d 255)]))

;; Lower the `VectorPrefix` `ins` into vector `d`, or opmask `kd`. Each step
;; combines every lane with the one 1, 2, 4... before it; a carry's last lane goes
;; into every lane at the end.
(define (vec-prefix!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& c LeafCtx)]
  [ins : (& c ir.CompilerIrInstr)]
  [d : i64]
  [kd : i64]) : bool
  (match ins
    [(VectorPrefix p)
      (let
        [t : i64 (array-ref ctx.tys p.dst)]
        [e : i64 (elem-of (& p.ty))]
        [all? : bool
          (match p.op
            [(All) true]
            [_ false])]
        [carry? : bool
          (match (& p.carry)
            [(Unit) false]
            [_ true])]
        (when
          (= e el-bool)
          (return
            (and
              (= p.lanes ctx.vw)
              (if (ty-vz? t)
                (mask-prefix-z! b ctx ins all? (& p.src) (& p.carry) kd)
                (mask-prefix-y! b ctx ins all? (& p.src) (& p.carry) d)))))
        (let
          [sx : i64 (vin! b ctx ins (& p.src))]
          [cx : i64
            (if carry?
              (vin! b ctx ins (& p.carry))
              0)]
          [acc : i64 (pick (= d 15) 14 15)]
          [sz : i64 (elem-bytes e)]
          [ew : i64 mo.mir-fp-evex-width]
          [op : i64
            (match p.op
              [(Min) vop-min]
              [(Max) vop-max]
              [(SplatLast) -1]
              [_ vop-add])]
          (when (or (< d 0) (< sx 0) (< cx 0)) (return false))
          (when (< op 0) (vec-splat-last! b t e d sx) (return true))
          ;; The carry comes in last, so the next vector waits for one operation
          ;; only. `d` can be its register, and `acc` that of `src`.
          (when
            carry?
            (when (= sx acc) (vmove! b t 1 sx))
            (vec-splat-last! b t e acc cx))
          ;; An addition reads `src` where it is; the others change some lanes of
          ;; `d` only.
          (let
            [n : i64 sz]
            [from : i64 (pick (= op vop-add) sx d)]
            (when
              (or (!= op vop-add) (and carry? (= sx acc)))
              (vmove! b t d (pick (and carry? (= sx acc)) 1 sx))
              (set! from d))
            (when (ty-vz? t) (zop! b vf.vpxord-z 1 1 1))
            (while (< n (vty-bytes t))
              ;; Each lane's neighbour `n` bytes before it, or 0.
              (cond
                [(ty-vz? t)
                  (vec-ins!
                    b
                    64
                    (vec-op-row t vop-align e)
                    0
                    from
                    1
                    (/ (- 64 n) sz))]
                [(< n 16) (yimm! b vf.vpslldq-i 0 from n)]
                [else
                  ;; The low half's last lane, in every upper one.
                  (yimm! b vf.vpshufd-i 0 from (pick (= sz 4) 255 238))
                  (vec-ins! b 32 vf.vperm2i128 0 0 0 8)])
              (cond
                [(= op vop-add)
                  (vop3! b t op e d from 0)
                  (set! from d)]
                ;; Only the lanes that have one.
                [(ty-vz? t)
                  (zop! b vf.kxnorw 7 7 7)
                  (vec-ins! b 64 vf.kshiftlw 7 7 0 (/ n sz))
                  (vec-ins! b (+ ew 7) (vec-op-row t op e) d d 0 0)]
                [else
                  (vec-minmax! b t op e 0 d 0 1)
                  (vec-ins!
                    b
                    32
                    vf.vpblendd-i
                    d
                    d
                    0
                    (cond [(= n 4) 238] [(= n 8) 204] [else 240]))])
              (set! n (* n 2))))
          (when carry? (vec-minmax! b t op e d d acc 1))
          true))]
    [_ false]))

;; The prefix of byte lane masks in AVX2: `or` from the carry's last lane on, and
;; for `all?` that of the inverted lanes, inverted.
(define (mask-prefix-y!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& c LeafCtx)]
  [ins : (& c ir.CompilerIrInstr)]
  [all? : bool]
  [src : (& c ir.CompilerIrValue)]
  [carry : (& c ir.CompilerIrValue)]
  [d : i64]) : bool
  (let
    [t : i64 (bit-or ty-vi ty-vy)]
    [sx : i64 (vin! b ctx ins src)]
    [cx : i64 (vin! b ctx ins carry)]
    (when (or (< d 0) (< sx 0) (< cx 0)) (return false))
    (when all? (vec-not! b t 0 cx) (set! cx 0))
    (vec-last! b t el-i8 1 cx)
    (if all?
      (vec-not! b t d sx)
      (vmove! b t d sx))
    (vop3! b t vop-or el-i8 d d 1)
    (for [n (array (cast 1 : i64) 2 4 8)]
      (yimm! b vf.vpslldq-i 0 d n)
      (vop3! b t vop-or el-i8 d d 0))
    ;; The low half's last lane, in every upper one.
    (yimm! b vf.vpsrldq-i 0 d 15)
    (yop! b vf.vpbroadcastb 0 0 0)
    (vec-ins! b 32 vf.vperm2i128 0 0 0 8)
    (vop3! b t vop-or el-i8 d d 0)
    (when all? (vec-not! b t d d))
    true))

;; As `mask-prefix-y!`, of the 64 lanes of an opmask, in the scratch registers,
;; where a shift takes one cycle and not four. The carry comes in last, so the next
;; vector waits for that only.
(define (mask-prefix-z!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& c LeafCtx)]
  [ins : (& c ir.CompilerIrInstr)]
  [all? : bool]
  [src : (& c ir.CompilerIrValue)]
  [carry : (& c ir.CompilerIrValue)]
  [kd : i64]) : bool
  (let
    [ks : i64 (kin! b ctx ins src)]
    [kc : i64 (kin! b ctx ins carry)]
    [r : i64 ctx.s1]
    [tmp : i64 ctx.s2]
    (when (or (< kd 0) (< ks 0) (< kc 0) (< r 0) (< tmp 0)) (return false))
    (vec-ins! b 64 vf.kmovq-kg r ks 0 0)
    (when all? (alu! b mo.mir-op-not 8 0 r 0 0))
    (for [n (array (cast 1 : i64) 2 4 8 16 32)]
      (rr! b tmp r)
      (alu! b mo.mir-op-shift-imm 8 mo.mir-shift-shl tmp 0 n)
      (alu! b mo.mir-op-alu-rr 8 mo.mir-alu-or r tmp 0))
    (when all? (alu! b mo.mir-op-not 8 0 r 0 0))
    ;; The last lane of the carry, in every one.
    (vec-ins! b 64 vf.kmovq-kg tmp kc 0 0)
    (alu! b mo.mir-op-shift-imm 8 mo.mir-shift-sar tmp 0 63)
    (alu! b mo.mir-op-alu-rr 8 (pick all? mo.mir-alu-and mo.mir-alu-or) r tmp 0)
    (vec-ins! b 64 vf.kmovq-gk kd r 0 0)
    true))

;; The sign-bit plan code of mask var `v` (`vec-sign-bits`), or 0.
(define (vsb-of [ctx : (& c LeafCtx)] [v : i64]) : i64
  (if (and (>= v 0) (< v (array-length ctx.vsb)))
    (array-ref ctx.vsb v)
    0))

;; Whether the `vector_bit_and` at `ii` only feeds the planned sign-bit
;; compare right after it, which reads the and's source itself.
(define (sign-bit-and?
  [ctx : (& c LeafCtx)]
  [instrs : (& c ir.CompilerIrInstrSeq)]
  [ii : i64]) : bool
  (and
    (< (+ ii 1) instrs.len)
    (match (& (array-ref instrs.slots ii))
      [(VectorBinOp _) true]
      [_ false])
    (match (& (array-ref instrs.slots (+ ii 1)))
      [(VectorCompare cp) (> (vsb-of ctx cp.dst) 0)]
      [_ false])))

;; The planned compare at `ii` of `bit_and(x, splat(1 << k))` (the and at
;; `ii - 1`): AVX2 moves bit `k` to the lane's sign, which is
;; all `vblendvpd` reads, and SSE2 smears it over the lane.
(define (vec-sign-bit-mask!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& c LeafCtx)]
  [instrs : (& c ir.CompilerIrInstrSeq)]
  [ii : i64]
  [dx : i64]
  [code : i64]) : bool
  (when (= ii 0) (return false))
  (match (& (array-ref instrs.slots (- ii 1)))
    [(VectorBinOp ap)
      (let
        [and-ins (& (array-ref instrs.slots (- ii 1)))]
        [sx : i64
          (if (= (% (/ code 64) 2) 1)
            (vin! b ctx and-ins (& ap.rhs))
            (vin! b ctx and-ins (& ap.lhs)))]
        [k : i64 (% code 64)]
        [shift : i64 (pick (>= k 32) (- 63 k) (- 31 k))]
        (when (or (< dx 0) (< sx 0)) (return false))
        (when
          (= ctx.vw 32)
          (if (= k 63)
            (vmove! b (array-ref ctx.tys ap.dst) dx sx)
            (yimm! b vf.vpsllq-i dx sx (- 63 k)))
          (return true))
        (vimm! b vf.pshufd dx sx (pick (>= k 32) 245 160))
        (when (> shift 0) (vimm! b vf.pslld-i dx dx shift))
        (vimm! b vf.psrad-i dx dx 31)
        true)]
    [_ false]))

;; The GP register holding `v`, or -1.
(define (gp-of [ctx : (& c LeafCtx)] [v : (& c ir.CompilerIrValue)]) : i64
  (match (resolve-val ctx v)
    [(Var id)
      (let
        [r : i64 (array-ref ctx.regs id)]
        (pick (and (gp-reg? r) (not (deferred? ctx id))) r -1))]
    [_ -1]))

;; Lower the SSE2 or AVX2 predicated access `ins`, a load into `d`. An inactive
;; lane reads no memory and loads zero.
(define (vec-masked!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& c LeafCtx)]
  [pi : bs.CompilerBackendProgramIndex]
  [ins : (& c ir.CompilerIrInstr)]
  [d : i64]) : bool
  (match ins
    [(PredicatedLoad p)
      (let
        [mx : i64 (vin! b ctx ins (& p.mask))]
        [e : i64 (elem-of (& p.ty))]
        [t : i64 (array-ref ctx.tys p.dst)]
        (when (or (< d 0) (< mx 0)) (return false))
        (when
          (and (ty-vy? t) (>= (elem-bytes e) 4))
          (let
            [a : MirAddr (vec-addr! b ctx pi (& p.base) (& p.index) (& p.ty))]
            (unless a.ok (return false))
            (vec-mem!
              b
              32
              (pick (= (elem-bytes e) 4) vf.vmaskmovps-load vf.vpmaskmovq-load)
              d
              mx
              a)
            (return true)))
        (let
          [a : MirAddr (pred-addr! b ctx pi (& p.base) (& p.index) (& p.ty) mx)]
          (unless a.ok (return false))
          ;; Zero the lane buffer, copy each active lane
          ;; in, and load it whole.
          (vop3! b t vop-xor el-i64 0 0 0)
          (vec-slot-store! b t 0 ctx.lane-off)
          (lane-loop! b ctx a mx p.lanes e true)
          (vec-slot-load! b t d ctx.lane-off)
          true))]
    [(PredicatedStore p)
      (let
        [sx : i64 (vin! b ctx ins (& p.value))]
        [mx : i64 (vin! b ctx ins (& p.mask))]
        [e : i64 (elem-of (& p.ty))]
        [t : i64 (vec-of (& ctx.tys) (& p.value))]
        (when (or (< sx 0) (< mx 0)) (return false))
        (when
          (and (ty-vy? t) (>= (elem-bytes e) 4))
          (let
            [a : MirAddr (vec-addr! b ctx pi (& p.base) (& p.index) (& p.ty))]
            (unless a.ok (return false))
            (vec-mem!
              b
              32
              (pick
                (= (elem-bytes e) 4)
                vf.vmaskmovps-store
                vf.vpmaskmovq-store)
              sx
              mx
              a)
            (return true)))
        (let
          [a : MirAddr (pred-addr! b ctx pi (& p.base) (& p.index) (& p.ty) mx)]
          (unless a.ok (return false))
          ;; Spill the value to the lane buffer and store each active lane.
          (vec-slot-store! b t sx ctx.lane-off)
          (lane-loop! b ctx a mx p.lanes e false)
          true))]
    [_ false]))

;; Copy the active ones of `lanes` lanes of `e` elements by `ctx.s2`, from memory
;; at `a` to the lane buffer or (not `in?`) back. A `bool` is a byte in memory and
;; all ones or zero in its lane.
(define (lane-loop!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& c LeafCtx)]
  [a : MirAddr]
  [mx : i64]
  [lanes : i64]
  [e : i64]
  [in? : bool]) : unit
  (let
    [r : i64 ctx.s2]
    [mw : i64 (elem-bytes e)]
    [lw : i64 (/ ctx.vw lanes)]
    (for [l (it.range 0 lanes)]
      (let
        [at : i64 (+ ctx.lane-off (* l lw))]
        [disp : i64 (+ a.disp (* l mw))]
        [skip : i64 (pred-lane! b ctx a mx (* l lw))]
        (if in?
          (mem! b mo.mir-op-load mw r a.base a.idx a.scale 0 disp)
          (mem! b mo.mir-op-load lw r r-rsp no-reg 0 0 at))
        (when
          (= e el-bool)
          (if in?
            (alu! b mo.mir-op-neg 8 0 r 0 0)
            (alu! b mo.mir-op-alu-ri 4 mo.mir-alu-and r 0 1)))
        (if in?
          (mem! b mo.mir-op-store-r lw no-reg r-rsp r 0 0 at)
          (mem! b mo.mir-op-store-r mw a.idx a.base r a.scale 0 disp))
        (br! b mo.mir-op-local 0 skip)))))

;; The element address of a predicated access by lanes, which needs its mask in
;; XMM, the lane buffer and both scratch registers: `s2` for the lanes, and `s1`
;; for the mask or the address, if that takes any.
(define (pred-addr!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& c LeafCtx)]
  [pi : bs.CompilerBackendProgramIndex]
  [base : (& c ir.CompilerIrValue)]
  [idx : (& c ir.CompilerIrValue)]
  [ety : (& ast.AstType)]
  [mx : i64]) : MirAddr
  (when
    (or (< mx 0) (< ctx.s1 0) (< ctx.s2 0) (= ctx.lane-off no-slot))
    (return (no-addr)))
  (let
    [a : MirAddr (vec-addr! b ctx pi base idx ety)]
    (when
      (or
        (not a.ok)
        (not
          (or
            (= a.base ctx.s1)
            (= a.base ctx.s2)
            (= a.idx ctx.s1)
            (= a.idx ctx.s2))))
      (return a))
    (lea-addr! b ctx.s1 a)
    (MirAddr true false ctx.s1 no-reg 0 0)))

;; Test the lane at byte `at` of mask `mx` for a predicated access at `a`: `je` to
;; the label it returns skips an inactive one. The mask stays in `s1`, or is read
;; again.
(define (pred-lane!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& c LeafCtx)]
  [a : MirAddr]
  [mx : i64]
  [at : i64]) : i64
  (let
    [shared? : bool (= a.base ctx.s1)]
    [r : i64 (pick shared? ctx.s2 ctx.s1)]
    [skip : i64 (mo.mir-fn-builder-new-label! b)]
    (when
      (or shared? (= at 0))
      (if (= ctx.vw 32)
        (vec-ins! b 32 vf.vpmovmskb r mx 0 0)
        (fp-ins! b 4 mo.mir-fp-x2g r mx 0 0 mo.mir-fp-vec-flag 0)))
    (cmp! b mo.mir-op-test-ri 4 r 0 (pick (= at 31) -2147483648 (shl 1 at)))
    (br! b mo.mir-op-jcc-local 4 skip)
    skip))

;; Lower the `GatherLoad` `ins` into `d`: one load for each lane, blended into
;; its half of the result by scratch XMM1. The bounds checks of all lanes come
;; before it in the IR. With the address of the indexes and the element pointer
;; both spilled, each lane reloads the two.
(define (vec-gather!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& c LeafCtx)]
  [pi : bs.CompilerBackendProgramIndex]
  [ins : (& c ir.CompilerIrInstr)]
  [d : i64]) : bool
  (match ins
    [(GatherLoad p)
      (let
        [r : i64 ctx.s1]
        [size : i64 (elem-bytes (elem-of (& p.ty)))]
        [half : i64 (/ 32 size)]
        [elems : i64 (load-ptr! b ctx pi (& p.base) -1)]
        [at : MirAddr (no-addr)]
        (when (or (< d 0) (< r 0)) (return false))
        ;; `at` stays the address of the first index when both fit.
        (when
          (or (>= elems 0) (gather-homed? ctx p))
          (set! at (gather-indexes! b ctx pi p))
          (unless at.ok (return false))
          (when
            (any? [x (array at.base at.idx)]
              (and (>= x 0) (or (= x r) (= x ctx.s2))))
            (when (< ctx.s2 0) (return false))
            (lea-addr! b ctx.s2 at)
            (set! at (MirAddr (>= elems 0) false ctx.s2 no-reg 0 0)))
          (when
            (and at.ok (< elems 0))
            (set! elems (load-ptr! b ctx pi (& p.base) ctx.s2))
            (when (< elems 0) (return false))))
        (for [lane (it.range 0 p.lanes)]
          (let
            [from : MirAddr at]
            [into : i64 (pick (< lane half) d 0)]
            [k : i64 (% lane half)]
            (unless
              at.ok
              (set! from (gather-indexes! b ctx pi p))
              (unless from.ok (return false)))
            (+= from.disp (* 8 lane))
            (load8! b r from)
            (when
              p.lane-offset
              (unless (gather-logical! b ctx p r) (return false)))
            (let
              [base : i64
                (if at.ok
                  elems
                  (load-ptr! b ctx pi (& p.base) ctx.s2))]
              (when (< base 0) (return false))
              (vec-mem!
                b
                32
                (pick (= size 4) vf.vpbroadcastd vf.vpbroadcastq)
                (pick (= k 0) into 1)
                0
                (MirAddr
                  true
                  false
                  base
                  r
                  (log2 size)
                  (pick p.lane-offset (* lane size) 0))))
            (when
              (> k 0)
              (vec-ins!
                b
                32
                vf.vpblendd-i
                into
                into
                1
                (if (= size 4)
                  (shl 1 k)
                  (shl 3 (* 2 k)))))))
        (when
          (> p.lanes half)
          (vec-ins! b mo.mir-fp-evex-width vf.vinserti64x4-z-i d d 0 1))
        true)]
    [_ false]))

;; The address of the first index of the gather `p`: its table's first element
;; when the elements are lane offsets, else the one at the logical index.
(define (gather-indexes!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& c LeafCtx)]
  [pi : bs.CompilerBackendProgramIndex]
  [p : (& c ir.CompilerIrInstrGatherLoadPayload)]) : MirAddr
  (let
    [first : ir.CompilerIrValue
      (if p.lane-offset
        (ir.CompilerIrValue.I64 0)
        (copy-val (& p.index)))]
    (vec-addr! b ctx pi (& p.index-base) (& first) (& (ast.AstType.I64)))))

;; Whether the address of the gather's indexes needs no scratch register.
(define (gather-homed?
  [ctx : (& c LeafCtx)]
  [p : (& c ir.CompilerIrInstrGatherLoadPayload)]) : bool
  (and
    (>= (gp-of ctx (& p.index-base)) 0)
    (or
      p.lane-offset
      (>= (gp-of ctx (& p.index)) 0)
      (match (const-val (resolve-val ctx (& p.index)))
        [(Some _) true]
        [(None) false]))))

;; Add the gang's first logical index to the lane offset in `r`.
(define (gather-logical!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& c LeafCtx)]
  [p : (& c ir.CompilerIrInstrGatherLoadPayload)]
  [r : i64]) : bool
  (let
    [g : i64 (gp-of ctx (& p.index))]
    [slot : i64 (spill-slot ctx (& p.index))]
    (cond
      [(>= g 0) (alu! b mo.mir-op-alu-rr 8 mo.mir-alu-add r g 0)]
      [(!= slot no-slot) (rsp-alu-rm! b 8 mo.mir-alu-add r slot)]
      [else
        (match (const-val (resolve-val ctx (& p.index)))
          [(Some n)
            (when (not (imm32? n)) (return false))
            (alu! b mo.mir-op-alu-ri 8 mo.mir-alu-add r 0 n)]
          [(None) (return false)])])
    true))

;; Abort unless every selector of the shuffle `ins` names an active lane. An
;; inactive lane's selector is zero.
(define (shuffle-check!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& c LeafCtx)]
  [pi : bs.CompilerBackendProgramIndex]
  [tramps : (&mut phi_tramps.Vec)]
  [ins : (& c ir.CompilerIrInstr)]
  [cur : i64]
  [ii : i64]) : bool
  (match ins
    [(VectorShuffle p)
      (let
        [r : i64 ctx.s1]
        [z? : bool (= ctx.vw 64)]
        [low : i64 (vin! b ctx ins (& p.selector-low))]
        [high : i64
          (match (& p.selector-high)
            [(Some v) (vin! b ctx ins v)]
            [(No) low])]
        (when (or (< r 0) (< low 0) (< high 0)) (return false))
        ;; The last active lane, in every lane of XMM0.
        (match (const-val (resolve-val ctx (& p.active-lanes)))
          [(Some n) (mir-mov-ri! b 8 r (- n 1))]
          [(None)
            (let
              [a : i64 (load-ptr! b ctx pi (& p.active-lanes) r)]
              (when (< a 0) (return false))
              (lea-addr! b r (MirAddr true false a no-reg 0 -1)))])
        (if z?
          (begin
            (zop! b vf.vpbroadcastq-z-g 0 r 0)
            (vec-ins! b 64 vf.vpcmpuq-z 0 low 0 6)
            (when (!= high low) (vec-ins! b 64 vf.vpcmpuq-z 7 high 0 6))
            (zop! b vf.kortestb (pick (= high low) 0 7) 0 0))
          (begin
            (yg2x! b 0 r)
            (yop! b vf.vpbroadcastq 0 0 0)
            ;; `(last - s) | s` is negative just for a selector out of range.
            (yop! b vf.vpsubq 1 0 low)
            (yop! b vf.vpor 1 1 low)
            (when
              (!= high low)
              (yop! b vf.vpsubq 0 0 high)
              (yop! b vf.vpor 0 0 high)
              (yop! b vf.vpor 1 1 0))
            (yop! b vf.vpmovmskb r 1 0)
            (cmp! b mo.mir-op-test-ri 4 r 0 -2139062144)))
        (jcc-abort! b ctx tramps 5 cur ii 0)
        true)]
    [_ false]))

;; Lower the `VectorShuffle` `ins`, whose selectors `shuffle-check!` accepted,
;; into `d`: narrow them to a lane number for each lane of `vpermd`, or for each
;; 64-bit lane of AVX2 the numbers of its two halves.
(define (vec-shuffle!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& c LeafCtx)]
  [ins : (& c ir.CompilerIrInstr)]
  [d : i64]) : bool
  (match ins
    [(VectorShuffle p)
      (let
        [z? : bool (= ctx.vw 64)]
        [low : i64 (vin! b ctx ins (& p.selector-low))]
        [index : i64 0]
        (when (< low 0) (return false))
        (match (& p.selector-high)
          [(Some v)
            (let
              [high : i64 (vin! b ctx ins v)]
              (when (< high 0) (return false))
              (if z?
                (begin
                  (zop! b vf.vpmovqd-z 0 low 0)
                  (zop! b vf.vpmovqd-z 1 high 0)
                  (vec-ins! b mo.mir-fp-evex-width vf.vinserti64x4-z-i 0 0 1 1))
                (begin
                  (vec-ins! b 32 vf.vshufps-i 0 low high 136)
                  (yimm! b vf.vpermq-i 0 0 216))))]
          [(No)
            (if z?
              (set! index low)
              (begin
                (yop! b vf.vpaddq 0 low low)
                (yimm! b vf.vpshufd-i 0 0 160)
                (yop! b vf.vpcmpeqd 1 1 1)
                (yimm! b vf.vpsllq-i 1 1 32)
                (yop! b vf.vpsubd 0 0 1)))])
        (vec-op-in!
          b
          ctx
          (array-ref ctx.tys p.dst)
          (cond
            [(not z?) vf.vpermd]
            [(= (elem-bytes (elem-of (& p.ty))) 4) vf.vpermd-z]
            [else vf.vpermq-z])
          d
          index
          (& p.source)))]
    [_ false]))

(define (lower-ins!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& c LeafCtx)]
  [fa : abi.CompilerRegTargetAbi]
  [plan : bs.CompilerBackendRuntimePlan]
  [pi : bs.CompilerBackendProgramIndex]
  [seq : (& c ir.CompilerIrBlockSeq)]
  [tramps : (&mut phi_tramps.Vec)]
  [clob : (&mut ClobberAcc)]
  [from-lbl : i64]
  [instrs : (& c ir.CompilerIrInstrSeq)]
  [ii : i64]
  [cur : i64]) : i64
  (match (& (array-ref instrs.slots ii))
    [(or (Alloc _ _) (Phi _ _ _)) (+ ii 1)]
    [(VectorLoad _ _ _ _ _)
      (let
        [run : i64 (vec-load-run! b ctx pi instrs ii)]
        (if (= run -2)
          (ok-next (lower-vec! b ctx pi instrs ii) ii)
          run))]
    [(or (Splat _ _ _ _) (VectorStore _) (VectorBinOp _) (VectorUnOp _)
         (VectorReduce _ _ _ _ _) (VectorCompare _) (MaskBinOp _ _ _ _ _)
         (MaskNot _ _ _) (TailMask _ _ _ _) (PredicatedLoad _)
         (PredicatedStore _) (VectorPrefix _) (LaneId _ _ _)
         (MaskReduce _ _ _ _) (GatherLoad _))
      (ok-next (lower-vec! b ctx pi instrs ii) ii)]
    [(VectorShuffle _)
      (ok-next
        (and
          (shuffle-check!
            b
            ctx
            pi
            tramps
            (& (array-ref instrs.slots ii))
            cur
            ii)
          (lower-vec! b ctx pi instrs ii))
        ii)]
    [(or (AddrOf dst src _) (Lend dst (Var src) _))
      (let
        [soff : i64 (array-ref ctx.slots src)]
        (let
          [dr : i64 (array-ref ctx.regs dst)]
          (when (reg-skip? dr) (return (+ ii 1)))
          (let
            [treg : i64 (pick (>= dr 0) dr ctx.s1)]
            (when (< treg 0) (return -1))
            (mem! b mo.mir-op-lea-idx 8 treg r-rsp no-reg 0 0 soff)
            (ok-next (store-var! b ctx dst treg) ii))))]
    [(Pack dst ws _)
      (let
        [dt : i64 (array-ref ctx.tys dst)]
        ;; A pair that is only returned goes straight to its return registers.
        [ret? : bool
          (and
            (not ctx.no-fuse?)
            (< (+ ii 1) instrs.len)
            (match (& (array-ref instrs.slots (+ ii 1)))
              [(Return (Some (Var v))) (= v dst)]
              [_ false]))]
        [dk : i64 (pick ret? 0 (gdk ctx dst))]
        [pm : ParMoves (par-new 2)]
        (when (< dk 0) (return (+ ii 1)))
        (for [k (it.range 0 2)]
          (unless
            (par-add-val!
              (&mut pm)
              ctx
              (if ret?
                (group-ret-kind dt k)
                dk)
              (if ret?
                (group-ret-val dt k)
                (gdv ctx dst k))
              (pick (grp-word-f? dt k) ty-f64 24)
              (resolve-val ctx (& (array-ref ws.slots k))))
            (return -1)))
        (unless (par-flush! b ctx pi (&mut pm) (ctx-free-mask ctx)) (return -1))
        (unless ret? (return (+ ii 1)))
        (emit-epilogue! b ctx)
        (br! b mo.mir-op-ret 0 0)
        (+ ii 2))]
    [(Word dst src idx _)
      (let
        [dr : i64 (array-ref ctx.regs dst)]
        [dt : i64 (array-ref ctx.tys dst)]
        [pm : ParMoves (par-new 1)]
        (when (reg-skip? dr) (return (+ ii 1)))
        (match src
          [(Var sid)
            (unless
              (par-add-gword!
                (&mut pm)
                ctx
                (cond
                  [(gp-reg? dr) 0]
                  [(xmm-reg? dr) 2]
                  [(and (ty-f? dt) (= (ty-w dt) 4)) 3]
                  [else 1])
                (cond
                  [(gp-reg? dr) dr]
                  [(xmm-reg? dr) (xmm-idx dr)]
                  [else (array-ref ctx.slots dst)])
                sid
                idx)
              (return -1))]
          [_ (return -1)])
        (ok-next (par-flush! b ctx pi (&mut pm) (ctx-free-mask ctx)) ii))]
    [(Bitcast dst src fty tty)
      (let
        [dr : i64 (array-ref ctx.regs dst)]
        [ft : i64 (cty ctx pi (& (ir-ty fty)))]
        [tt : i64 (cty ctx pi (& (ir-ty tty)))]
        [fw : i64 (ty-w ft)]
        [tw : i64 (ty-w tt)]
        (when (reg-skip? dr) (return (+ ii 1)))
        (when (or (= ft 0) (= tt 0)) (return -1))
        (cond
          ;; float -> int (`movd` f32 / `movq` f64).
          [(and (ty-f? ft) (not (ty-f? tt)))
            (let
              [treg : i64 (pick (gp-reg? dr) dr ctx.s1)]
              [sx : i64
                (match (resolve-val ctx src)
                  [(Var sid)
                    (let
                      [sr : i64 (array-ref ctx.regs sid)]
                      (pick (xmm-reg? sr) (xmm-idx sr) -1))]
                  [_ -1])]
              (when (< treg 0) (return -1))
              (if (>= sx 0)
                (fp-x2g! b fw treg sx)
                (begin
                  (unless (load-fp! b ctx pi src ft 1) (return -1))
                  (fp-x2g! b fw treg 1)))
              (ok-next (store-var! b ctx dst treg) ii))]
          ;; int -> float (`movd` f32 / `movq` f64).
          [(and (not (ty-f? ft)) (ty-f? tt))
            (let
              [dx : i64 (pick (xmm-reg? dr) (xmm-idx dr) 0)]
              [sr : i64
                (match (resolve-val ctx src)
                  [(Var sid)
                    (let
                      [r : i64 (array-ref ctx.regs sid)]
                      (pick (gp-reg? r) r -1))]
                  [_ -1])]
              (if (>= sr 0)
                (fp-g2x! b tw dx sr)
                (begin
                  (when
                    (or (< ctx.s1 0) (not (load! b ctx pi src ft ctx.s1)))
                    (return -1))
                  (fp-g2x! b tw dx ctx.s1)))
              (ok-next (store-fp-var! b ctx dst tt dx) ii))]
          ;; float -> float (same-width move).
          [(and (ty-f? ft) (ty-f? tt))
            (let
              [dx : i64 (pick (xmm-reg? dr) (xmm-idx dr) 0)]
              (unless (load-fp! b ctx pi src tt dx) (return -1))
              (ok-next (store-fp-var! b ctx dst tt dx) ii))]
          ;; int -> int (existing GP move).
          [else
            (if (gp-reg? dr)
              (ok-next (load! b ctx pi src tt dr) ii)
              (begin
                (when
                  (or (< ctx.s1 0) (not (load! b ctx pi src tt ctx.s1)))
                  (return -1))
                (rsp-store-r! b ctx.s1 (array-ref ctx.slots dst))
                (+ ii 1)))]))]
    [(Mov dst src ty)
      (when
        (match ty
          [(Unit) true]
          [_ false])
        (return (+ ii 1)))
      (let
        [dr : i64 (array-ref ctx.regs dst)]
        [t : i64 (cty ctx pi ty)]
        (when
          (ty-v? (array-ref ctx.tys dst))
          (return (ok-next (lower-vec! b ctx pi instrs ii) ii)))
        (when
          (grp? (array-ref ctx.tys dst))
          (return
            (match src
              [(Var sid) (ok-next (emit-gcopy! b ctx pi dst sid 0 0) ii)]
              [_ -1])))
        (when (reg-skip? dr) (return (+ ii 1)))
        (when (= t 0) (return -1))
        (when
          (ty-f? t)
          (let
            [w : i64 (ty-w t)]
            (when
              (xmm-reg? dr)
              (return (ok-next (load-fp! b ctx pi src t (xmm-idx dr)) ii)))
            (let
              [rv (resolve-val ctx src)]
              [doff : i64 (array-ref ctx.slots dst)]
              (match rv
                [(Var sid)
                  (let
                    [sr : i64 (array-ref ctx.regs sid)]
                    (when
                      (and
                        (= sr reg-spill)
                        (not (deferred? ctx sid))
                        (= (array-ref ctx.slots sid) doff))
                      (return (+ ii 1)))
                    (when
                      (xmm-reg? sr)
                      (fp-store-rsp! b w (xmm-idx sr) doff)
                      (return (+ ii 1))))]
                [(F64 bits)
                  (let
                    [raw : i64 (cast bits : i64)]
                    (when
                      (or (= w 4) (imm32? raw))
                      (mem-imm!
                        b
                        mo.mir-op-store-i
                        w
                        r-rsp
                        no-reg
                        0
                        doff
                        (mask-w raw w))
                      (return (+ ii 1))))]
                [_ unit])
              (unless (load-fp! b ctx pi src t 0) (return -1))
              (fp-store-rsp! b w 0 doff)
              (return (+ ii 1)))))
        (if (gp-reg? dr)
          (ok-next (load! b ctx pi src t dr) ii)
          (let
            [rv (resolve-val ctx src)]
            [doff : i64 (array-ref ctx.slots dst)]
            (match rv
              [(Var sid)
                (let
                  [sr : i64 (array-ref ctx.regs sid)]
                  (when
                    (and
                      (= sr reg-spill)
                      (not (deferred? ctx sid))
                      (= (array-ref ctx.slots sid) doff))
                    (return (+ ii 1)))
                  (when (gp-reg? sr) (rsp-store-r! b sr doff) (return (+ ii 1))))]
              [_
                (match (const-val rv)
                  [(Some raw)
                    (let
                      [imm : i64 (norm-imm raw t)]
                      (when
                        (imm32? imm)
                        (rsp-store-i! b imm doff)
                        (return (+ ii 1))))]
                  [(None) unit])])
            (when
              (or (< ctx.s1 0) (not (load! b ctx pi src t ctx.s1)))
              (return -1))
            (rsp-store-r! b ctx.s1 doff)
            (+ ii 1))))]
    [(Store g val ty)
      (when (unit-ty? ctx.bases ty) (return (+ ii 1)))
      (let
        [t : i64 (cty ctx pi ty)]
        [m : MirAddr (cell-mem! b pi g)]
        (when (= t 0) (return -1))
        (when m.ok (return (ok-next (emit-store-addr! b ctx pi m val ty) ii)))
        (when
          (extern-got-global? pi g)
          (when (< ctx.s1 0) (return -1))
          (let
            [sid : i64 (global-sym! b pi g)]
            (mov! b mo.mir-op-lea-sym 8 ctx.s1 0 0 sid)
            (return
              (ok-next
                (emit-store-addr!
                  b
                  ctx
                  pi
                  (MirAddr true false ctx.s1 no-reg 0 0)
                  val
                  ty)
                ii))))
        (when
          (ty-f? t)
          (let
            [a : MirAddr (global-mem! b pi g)]
            (return (ok-next (emit-store-addr! b ctx pi a val ty) ii))))
        (let
          [sid : i64 (global-sym! b pi g)]
          [vr : i64
            (match (resolve-val ctx val)
              [(Var vid)
                (let
                  [r : i64 (array-ref ctx.regs vid)]
                  (if (gp-reg? r)
                    r
                    (if (and (>= ctx.s1 0) (load! b ctx pi val t ctx.s1))
                      ctx.s1
                      -1)))]
              [_
                (if (and (>= ctx.s1 0) (load! b ctx pi val t ctx.s1))
                  ctx.s1
                  -1)])]
          (when (< vr 0) (return -1))
          (mem! b mo.mir-op-store-sym (ty-w t) 0 0 vr 0 0 sid)
          (+ ii 1)))]
    [(Call dst name args ty)
      (let
        [ty-ast : ast.AstType (ir-ty ty)]
        [fsz : i64 (fast-alloc-size plan pi name args (& ty-ast))]
        (if (> fsz 0)
          (ok-next (lower-fast-alloc! b ctx pi clob dst fsz) ii)
          (ok-next
            (lower-call! b ctx fa plan pi clob dst name args (& ty-ast) -1)
            ii)))]
    [(TailCall name args ty)
      (ok-next (lower-call! b ctx fa plan pi clob -1 name args ty cur) ii)]
    [(CallIndirect p)
      (ok-next
        (lower-call-indirect!
          b
          ctx
          fa
          pi
          clob
          p.dst
          (& p.callee)
          (& p.args)
          (& p.ty)
          (& p.signature)
          -1)
        ii)]
    [(TailCallIndirect func args sig)
      (let
        [s : ast.AstType (ir-ty sig)]
        [rt : ast.AstType (ir.compiler-ir-signature-result s)]
        (ok-next
          (lower-call-indirect! b ctx fa pi clob -1 func args (& rt) (& s) cur)
          ii))]
    [(SpmdCall p) (ok-next (lower-spmd-call! b ctx fa plan pi clob p) ii)]
    [(CallIndirectC p)
      (let
        [no-val : ir.CompilerIrValue (ir.CompilerIrValue.Unit)]
        [empty-slots : ir.CompilerIrCAbiReturnSlotSeq
          (ir.CompilerIrCAbiReturnSlotSeq
            (__tl_make-array ir.CompilerIrCAbiReturnSlot 0)
            0)]
        (ok-next
          (lower-call-indirect-c!
            b
            ctx
            fa
            pi
            clob
            p.dst
            (& no-val)
            (& p.callee)
            (& p.args)
            (& p.ty)
            (& empty-slots)
            false)
          ii))]
    [(CallCAbiStoreResult p)
      (ok-next (lower-c-store-result! b ctx fa plan pi clob p) ii)]
    [(CallIndirectCAbiStoreResult p)
      (let
        [u : ast.AstType (ast.AstType.Unit)]
        (ok-next
          (lower-call-indirect-c!
            b
            ctx
            fa
            pi
            clob
            -1
            (& p.base)
            (& p.callee)
            (& p.args)
            (& u)
            (& p.slots)
            true)
          ii))]
    [(Syscall dst args) (ok-next (lower-syscall! b ctx pi clob dst args) ii)]
    [(or (EntryArgc dst) (EntryArgv dst) (EntryEnvp dst))
      (let
        [dr : i64 (array-ref ctx.regs dst)]
        (when (reg-skip? dr) (return (+ ii 1)))
        (let
          [treg : i64 (pick (>= dr 0) dr ctx.s1)]
          [lib? : bool
            (bs.compiler-backend-state-library-object? pi.backend-state)]
          [sym-name : String
            (match (& (array-ref instrs.slots ii))
              [(EntryArgc _)
                (if lib?
                  "__tl_argc"
                  ".L_tl_argc")]
              [(EntryArgv _)
                (if lib?
                  "__tl_argv"
                  ".L_tl_argv")]
              [_
                (if lib?
                  "__tl_envp"
                  ".L_tl_envp")])]
          (when (< treg 0) (return -1))
          (mem!
            b
            mo.mir-op-load-sym
            8
            treg
            0
            0
            0
            0
            (mo.mir-fn-builder-intern-sym! b (& sym-name)))
          (ok-next (store-var! b ctx dst treg) ii)))]
    [(CpuId dst leaf subleaf reg-index)
      (ok-next (lower-cpuid! b ctx pi dst leaf subleaf reg-index) ii)]
    [(Xgetbv dst idx) (ok-next (lower-xgetbv! b ctx pi dst idx) ii)]
    [(BinOp dst op lhs rhs raw-ty)
      (let
        [ty-ast : ast.AstType (ir-ty raw-ty)]
        [ty (& ty-ast)]
        [dr : i64 (array-ref ctx.regs dst)]
        [t : i64 (cty ctx pi ty)]
        (when (or (reg-skip? dr) (deferred? ctx dst)) (return (+ ii 1)))
        (unless
          (or ctx.no-fuse? (ty-f? t))
          (let
            [fused : i64
              (try-fold-mul-add! b ctx pi instrs ii dst op lhs rhs t)]
            (when (!= fused -2) (return fused)))
          (let
            [n : i64
              (try-mem-rmw!
                b
                ctx
                pi
                (& (array-ref instrs.slots (+ ii 1)))
                dst
                (alu-kind op)
                t
                lhs
                rhs)]
            (when (> n 0) (return (+ ii n)))))
        (cond
          [(ir.compiler-ir-binop-compare? op)
            (let
              [ot : i64 (cmp-op-ty ctx pi lhs rhs ty)]
              (when
                (ty-f? ot)
                (let
                  [treg : i64 (pick (gp-reg? dr) dr ctx.s1)]
                  (when (< treg 0) (return -1))
                  (unless
                    (emit-fp-cmp-bool! b ctx pi op lhs rhs ot treg)
                    (return -1))
                  (return (ok-next (store-var! b ctx dst treg) ii))))
              (let
                [fc : i64
                  (if (!= ot 0)
                    (sub-flags-cc b ctx instrs ii op lhs rhs ot)
                    -1)]
                [cc : i64
                  (cond
                    [(>= fc 0) fc]
                    [(!= ot 0) (emit-cmp! b ctx pi op lhs rhs ot)]
                    [else -1])]
                (when (< cc 0) (return -1))
                (ok-next (emit-bool! b ctx dst cc) ii)))]
          [(ty-f? t)
            (let
              [dx : i64 (pick (xmm-reg? dr) (xmm-idx dr) 0)]
              (unless (emit-fp-arith! b ctx pi op t dx lhs rhs) (return -1))
              (ok-next (store-fp-var! b ctx dst t dx) ii))]
          [(> (divmod-kind op) 0)
            (ok-next
              (and
                (!= t 0)
                (emit-divmod!
                  b
                  ctx
                  pi
                  tramps
                  cur
                  ii
                  dst
                  (divmod-kind op)
                  lhs
                  rhs
                  t))
              ii)]
          [(or
              (ir.compiler-ir-binop-shift? op)
              (match op
                [(Rotr) true]
                [_ false]))
            (let
              [treg : i64
                (if (= t 0)
                  -1
                  (emit-shift! b ctx pi tramps cur ii op ty t dr lhs rhs))]
              (when (< treg 0) (return -1))
              (ok-next (store-var! b ctx dst treg) ii))]
          [else
            (let
              [ak : i64 (alu-kind op)]
              [treg : i64
                (cond
                  [(>= dr 0) dr]
                  [(>= (dying-reg ctx lhs) 0) (dying-reg ctx lhs)]
                  [(!= ak mo.mir-alu-sub)
                    (pick (>= (dying-reg ctx rhs) 0) (dying-reg ctx rhs) ctx.s1)]
                  [else ctx.s1])]
              [iscr : i64 (pick (= treg ctx.s1) ctx.s2 ctx.s1)]
              (when (or (< ak 0) (= t 0) (< treg 0)) (return -1))
              (unless
                (if (and
                  (< dst (array-length ctx.mf))
                  (= (array-ref ctx.mf dst) 1))
                  (load! b ctx pi lhs t treg)
                  (emit-arith!
                    b
                    ctx
                    pi
                    ak
                    t
                    treg
                    iscr
                    lhs
                    rhs
                    (next-reuses-flags? ctx instrs ii dst)))
                (return -1))
              (ok-next (store-var! b ctx dst treg) ii))]))]
    [(FloatMulAdd p)
      (let
        [dr : i64 (array-ref ctx.regs p.dst)]
        [t : i64 (cty ctx pi (& p.ty))]
        [dx : i64 (pick (xmm-reg? dr) (xmm-idx dr) 0)]
        (when (reg-skip? dr) (return (+ ii 1)))
        (ok-next
          (and
            (ty-f? t)
            (emit-fp-mul-add! b ctx pi t dx (& p.a) (& p.b) (& p.c))
            (store-fp-var! b ctx p.dst t dx))
          ii))]
    [(UnOp dst op src ty)
      (let
        [dr : i64 (array-ref ctx.regs dst)]
        [t : i64 (cty ctx pi ty)]
        (when (reg-skip? dr) (return (+ ii 1)))
        (when (= t 0) (return -1))
        (when
          (ty-f? t)
          (let
            [w : i64 (ty-w t)]
            [dx : i64 (pick (xmm-reg? dr) (xmm-idx dr) 0)]
            (match op
              [(Neg)
                (unless (load-fp! b ctx pi src t dx) (return -1))
                (let
                  [sa : MirAddr
                    (sym-addr!
                      b
                      (if (= w 4)
                        ".L_tl_f32_sign_bit"
                        ".L_tl_f64_sign_bit"))]
                  (fp-ins!
                    b
                    w
                    mo.mir-fp-neg
                    dx
                    sa.base
                    sa.idx
                    sa.scale
                    0
                    sa.disp))
                (return (ok-next (store-fp-var! b ctx dst t dx) ii))]
              [(Sqrt)
                (let
                  [sx : i64
                    (match (resolve-val ctx src)
                      [(Var sid)
                        (let
                          [sr : i64 (array-ref ctx.regs sid)]
                          (pick (xmm-reg? sr) (xmm-idx sr) -1))]
                      [_ -1])]
                  (cond
                    [(>= sx 0) (fp-ins! b w mo.mir-fp-sqrt dx sx 0 0 0 0)]
                    [else
                      (let
                        [sm : MirAddr (fp-mem-operand! b ctx pi src w)]
                        (if sm.ok
                          (fp-ins!
                            b
                            w
                            mo.mir-fp-sqrt
                            dx
                            sm.base
                            sm.idx
                            sm.scale
                            1
                            sm.disp)
                          (begin
                            (unless (load-fp! b ctx pi src t dx) (return -1))
                            (fp-ins! b w mo.mir-fp-sqrt dx dx 0 0 0 0))))]))
                (return (ok-next (store-fp-var! b ctx dst t dx) ii))]
              [_ (return -1)])))
        (when
          (match op
            [(BitLength) true]
            [_ false])
          (let
            [treg : i64 (pick (gp-reg? dr) dr ctx.s1)]
            [zcc : i64 (pick (= (ty-s t) 1) 14 4)]
            [sr : i64
              (match (resolve-val ctx src)
                [(Var sid)
                  (let
                    [r : i64 (array-ref ctx.regs sid)]
                    (pick (gp-reg? r) r -1))]
                [_ -1])]
            (when (< treg 0) (return -1))
            (if (and (>= sr 0) (!= sr treg))
              (let
                [ldone : i64 (mo.mir-fn-builder-new-label! b)]
                (mov! b mo.mir-op-mov-ri 4 treg 0 0 0)
                (cmp! b mo.mir-op-test-rr 8 sr sr 0)
                (br! b mo.mir-op-jcc-local zcc ldone)
                (fp-ins! b 8 mo.mir-fp-bsr treg sr 0 0 0 0)
                (alu! b mo.mir-op-alu-ri 8 mo.mir-alu-add treg 0 1)
                (br! b mo.mir-op-local 0 ldone))
              (let
                [lzero : i64 (mo.mir-fn-builder-new-label! b)]
                [ldone : i64 (mo.mir-fn-builder-new-label! b)]
                (unless (load! b ctx pi src t treg) (return -1))
                (cmp! b mo.mir-op-test-rr 8 treg treg 0)
                (br! b mo.mir-op-jcc-local zcc lzero)
                (fp-ins! b 8 mo.mir-fp-bsr treg treg 0 0 0 0)
                (alu! b mo.mir-op-alu-ri 8 mo.mir-alu-add treg 0 1)
                (br! b mo.mir-op-jcc-local mo.mir-cc-jmp-local ldone)
                (br! b mo.mir-op-local 0 lzero)
                (mov! b mo.mir-op-mov-ri 4 treg 0 0 0)
                (br! b mo.mir-op-local 0 ldone)))
            (return (ok-next (store-var! b ctx dst treg) ii))))
        (let
          [treg : i64 (pick (gp-reg? dr) dr ctx.s1)]
          (when
            (or (< treg 0) (= t 0) (not (load! b ctx pi src t treg)))
            (return -1))
          (match op
            [(Neg) (alu! b mo.mir-op-neg 8 0 treg 0 0)]
            [(BitNot) (alu! b mo.mir-op-not 8 0 treg 0 0)]
            [(Not) (alu! b mo.mir-op-alu-ri 4 mo.mir-alu-xor treg 0 1)]
            [_ (return -1)])
          (ok-next (store-var! b ctx dst treg) ii)))]
    [(Select sp)
      (let
        [dr : i64 (array-ref ctx.regs sp.dst)]
        [t : i64 (cty ctx pi (& sp.ty))]
        (when
          (> sp.lanes 0)
          (return (ok-next (lower-vec! b ctx pi instrs ii) ii)))
        (when (reg-skip? dr) (return (+ ii 1)))
        (when (= t 0) (return -1))
        (when
          (ty-f? t)
          (return
            (ok-next
              (emit-fp-sel!
                b
                ctx
                pi
                sp.dst
                t
                (& sp.mask)
                (& sp.on-true)
                (& sp.on-false))
              ii)))
        (let
          [treg : i64 (pick (gp-reg? dr) dr ctx.s1)]
          [iscr : i64 (pick (gp-reg? dr) ctx.s1 ctx.s2)]
          (when (< treg 0) (return -1))
          (unless
            (emit-sel!
              b
              ctx
              pi
              treg
              iscr
              t
              (& sp.mask)
              (& sp.on-true)
              (& sp.on-false)
              -1)
            (return -1))
          (ok-next (store-var! b ctx sp.dst treg) ii)))]
    [(Load dst ptr ty)
      (when (unit-ty? ctx.bases ty) (return (+ ii 1)))
      (let
        [pa : MirAddr (pointee! b ctx pi ptr)]
        (when
          pa.ok
          (return (ok-next (single-read! b ctx dst (cty ctx pi ty) pa) ii))))
      (let
        [dr : i64 (array-ref ctx.regs dst)]
        [t : i64 (cty ctx pi ty)]
        (when (reg-skip? dr) (return (+ ii 1)))
        (when (= t 0) (return -1))
        (when
          (ty-f? t)
          (let
            [brg : i64
              (if (>= ctx.s1 0)
                (load-ptr! b ctx pi ptr ctx.s1)
                -1)]
            [dx : i64 (pick (xmm-reg? dr) (xmm-idx dr) 0)]
            (when (< brg 0) (return -1))
            (fp-ins! b (ty-w t) mo.mir-fp-load dx brg no-reg 0 0 0)
            (return (ok-next (store-fp-var! b ctx dst t dx) ii))))
        (let
          [treg : i64 (pick (gp-reg? dr) dr ctx.s1)]
          [brg : i64
            (if (>= treg 0)
              (load-ptr! b ctx pi ptr treg)
              -1)]
          (when (or (< treg 0) (< brg 0)) (return -1))
          (when
            (grp? t)
            (return
              (ok-next
                (single-read! b ctx dst t (MirAddr true false brg no-reg 0 0))
                ii)))
          (mem! b mo.mir-op-load (ty-w t) treg brg no-reg 0 (ty-s t) 0)
          (ok-next (store-var! b ctx dst treg) ii)))]
    [(or (StorePtr p v ty) (StoreOwned p v ty))
      (when (unit-ty? ctx.bases ty) (return (+ ii 1)))
      (ok-next (emit-store! b ctx pi p v ty) ii)]
    [(Gep dst base off raw-ety)
      (when (deferred? ctx dst) (return (+ ii 1)))
      (let
        [ety-ast : ast.AstType (ir-ty raw-ety)]
        [ety (& ety-ast)]
        [gdisp : i64 (gep-disp-of (& ctx.gep-disp) dst)]
        [addr : MirAddr
          (addr-add-disp (try-gep-addr b ctx pi base off ety) gdisp)]
        (let
          [dr : i64 (array-ref ctx.regs dst)]
          (when (reg-skip? dr) (return (+ ii 1)))
          (let
            [treg : i64 (pick (>= dr 0) dr ctx.s1)]
            [iscr : i64 (pick (>= dr 0) ctx.s1 ctx.s2)]
            (when (< treg 0) (return -1))
            ;; A deferred index or folded displacement is already part of `addr`.
            (if (and
              addr.ok
              (>= addr.base 0)
              (< addr.base 16)
              (or (= addr.idx no-reg) (gp-reg? addr.idx))
              (or
                (!= gdisp 0)
                (match (resolve-val ctx off)
                  [(Var oid) (deferred? ctx oid)]
                  [_ false])))
              (lea-addr! b treg addr)
              (begin
                (unless (emit-gep! b ctx pi treg iscr base off ety) (return -1))
                (when
                  (!= gdisp 0)
                  (alu! b mo.mir-op-alu-ri 8 mo.mir-alu-add treg 0 gdisp))))
            (ok-next (store-var! b ctx dst treg) ii))))]
    [(Cast dst src fty tty)
      (let
        [dr : i64 (array-ref ctx.regs dst)]
        (when (reg-skip? dr) (return (+ ii 1)))
        (let
          [fa-ty : ast.AstType (ir-ty fty)]
          [ta-ty : ast.AstType (ir-ty tty)]
          [ft : i64 (cty ctx pi (& fa-ty))]
          [tt : i64 (cty ctx pi (& ta-ty))]
          (when (or (= ft 0) (= tt 0)) (return -1))
          (when
            (ty-f? tt)
            (return
              (ok-next (emit-fp-cast! b ctx pi dst src (& fa-ty) (& ta-ty)) ii)))
          (let
            [treg : i64 (pick (gp-reg? dr) dr ctx.s1)]
            (when (< treg 0) (return -1))
            (unless
              (if (ty-f? ft)
                (emit-f2i-cast! b ctx pi treg src (& fa-ty) (& ta-ty))
                (emit-cast! b ctx pi treg src (& fa-ty) (& ta-ty)))
              (return -1))
            (ok-next (store-var! b ctx dst treg) ii))))]
    [(CopyBytes dv sv size)
      (ok-next (emit-copy-bytes! b ctx pi seq clob cur dv sv size) ii)]
    [(Switch idx base cases dl _)
      (ok-next
        (lower-switch!
          b
          ctx
          pi
          seq
          tramps
          from-lbl
          idx
          base
          cases
          dl
          (ir.compiler-ir-label-none))
        ii)]
    [(TotalEnumSwitch idx base cases dl trap)
      (ok-next
        (lower-switch! b ctx pi seq tramps from-lbl idx base cases dl trap)
        ii)]
    [(BoundsCheck idx len _)
      (let
        [lt : ir.CompilerIrBinOp (ir.CompilerIrBinOp.Lt)]
        [cc : i64 (emit-cmp! b ctx pi (& lt) idx len 40)]
        (when (< cc 0) (return -1))
        (jcc-abort! b ctx tramps (bit-xor cc 1) cur ii 0)
        (+ ii 1))]
    [(Jump tl)
      (let
        [tb : i64 (lbl-blk ctx tl)]
        (when (< tb 0) (return -1))
        (ok-next (emit-edge! b ctx pi seq from-lbl tb (+ cur 1)) ii))]
    [(or (Branch cond tl fl) (TotalEnumBranch cond tl fl))
      (let
        [tb : i64 (lbl-blk ctx tl)]
        [fb : i64 (lbl-blk ctx fl)]
        [rc (resolve-val ctx (& cond))]
        (when (or (< tb 0) (< fb 0)) (return -1))
        (match (const-val rc)
          [(Some n)
            (let
              [ch : i64 (pick (!= n 0) tb fb)]
              (ok-next (emit-edge! b ctx pi seq from-lbl ch (+ cur 1)) ii))]
          [(None)
            (match rc
              [(Var cid)
                (unless
                  (emit-test-or-emerg!
                    b
                    ctx
                    pi
                    rc
                    24
                    (if (= (array-ref ctx.tys cid) 65)
                      8
                      (var-w ctx cid)))
                  (return -1))
                (ok-next
                  (emit-phi-br! b ctx pi seq tramps from-lbl 5 tb fb cur)
                  ii)]
              [_ -1])]))]
    [(Return mv)
      (ok-next (emit-return! b ctx pi seq (lbl-blk ctx from-lbl) mv) ii)]
    [_ -1]))

;; Give each var that holds a cell's value for one use the cell as its home
;; (compiler-reg-cell-read-at-use?). A var with no reference, an address-taken one and
;; one whose cell is reached through the GOT keep what `assign-o1!` gives them.
(define (read-cells-at-uses!
  [pi : bs.CompilerBackendProgramIndex]
  [params : (& ir.CompilerIrParamSeq)]
  [ret-ty : (& ast.AstType)]
  [blocks : (& ir.CompilerIrBlockList)]
  [scan : (& ScanInfo)]
  [regs : (&mut (__tl_dyn-array i64))]
  [rloads : (&mut (__tl_dyn-array i64))]) : unit
  (when
    (regalloc.compiler-reg-note-cell-reads-at-use! params ret-ty blocks rloads)
    (for [v (it.range 0 (array-length rloads))]
      (when
        (>= (array-ref rloads v) 0)
        (if (and
          (array-ref scan.var-refs v)
          (not (array-ref scan.force-stack v))
          (not (extern-got-global? pi (array-ref rloads v))))
          (set! (array-ref regs v) reg-remat-load)
          (set! (array-ref rloads v) -1))))))

(define (assign-o1!
  [fn-abi : abi.CompilerRegTargetAbi]
  [params : (& ir.CompilerIrParamSeq)]
  [vars : i64]
  [scan : (& ScanInfo)]
  [regs : (&mut (__tl_dyn-array i64))]) : i64
  (let
    [used : i64 0]
    [rcnt : i64 (abi.compiler-abi-gp-arg-register-count fn-abi (Internal))]
    [callee-order : (Array i64 5) (array 3 12 13 14 15)]
    (if (or scan.has-calls? scan.has-sys?)
      (let
        [cc : i64 0]
        (for [p (it.range 0 params.len)]
          (match (& (array-ref params.slots p))
            [(Param _ _ pid)
              (when
                (and
                  (< cc 5)
                  (array-ref scan.var-refs pid)
                  (not (array-ref scan.force-stack pid))
                  (not (grp? (array-ref scan.var-tys pid)))
                  (not (ty-f? (array-ref scan.var-tys pid)))
                  (= (array-ref regs pid) reg-dead))
                (let
                  [r : i64 (array-ref callee-order cc)]
                  (set! (array-ref regs pid) r)
                  (set! used (bit-or used (shl 1 r)))
                  (+= cc 1)))]))
        (for [v (it.range 0 vars)]
          (when
            (and (array-ref scan.var-refs v) (= (array-ref regs v) reg-dead))
            (set! (array-ref regs v) reg-spill)))
        used)
      (let
        [caller-order : (Array i64 9) (array 0 2 10 11 8 9 6 7 1)]
        [non-addr : i64 0]
        (for [v (it.range 0 vars)]
          (when
            (and
              (array-ref scan.var-refs v)
              (not (array-ref scan.force-stack v)))
            (+= non-addr 1)))
        (let
          [small-leaf? : bool
            (and (not scan.has-alloc?) (<= non-addr 8) (= scan.in-words 0))]
          [clim : i64
            (-
              (pick small-leaf? 8 (pick scan.var-shift? 6 7))
              (pick scan.var-div? 2 0))]
          [cnt : i64 0]
          [cc : i64 0]
          (for [p (it.range 0 params.len)]
            (match (& (array-ref params.slots p))
              [(Param _ _ pid)
                (let
                  [p0 : i64 (array-ref scan.ppos (* p 2))]
                  (when
                    (and
                      (< cnt clim)
                      (pos-is-gp? p0)
                      (< p0 rcnt)
                      (array-ref scan.var-refs pid)
                      (not (array-ref scan.force-stack pid))
                      (not (grp? (array-ref scan.var-tys pid)))
                      (not (ty-f? (array-ref scan.var-tys pid)))
                      (= (array-ref regs pid) reg-dead))
                    (let
                      [ar : i64
                        (abi.compiler-abi-gp-arg-register-id
                          fn-abi
                          (Internal)
                          p0)]
                      (when
                        (and
                          (>= ar 0)
                          (!= (bit-and caller-gp-mask (shl 1 ar)) 0)
                          (= (bit-and used (shl 1 ar)) 0)
                          (or
                            (not scan.var-shift?)
                            (!= ar abi.compiler-reg-id-rcx))
                          (or
                            (not scan.var-div?)
                            (= (bit-and ar-div-mask (shl 1 ar)) 0)))
                        (set! (array-ref regs pid) ar)
                        (set! used (bit-or used (shl 1 ar)))
                        (+= cnt 1)))))]))
          (for [v (it.range 0 vars)]
            (when
              (and (array-ref scan.var-refs v) (= (array-ref regs v) reg-dead))
              (cond
                [(or
                    (array-ref scan.force-stack v)
                    (grp? (array-ref scan.var-tys v))
                    (ty-f? (array-ref scan.var-tys v)))
                  (set! (array-ref regs v) reg-spill)]
                [(< cnt clim)
                  (let
                    [r : i64 -1]
                    (for [i (it.range 0 9)]
                      (let
                        [cand : i64 (array-ref caller-order i)]
                        (when
                          (and
                            (= (bit-and used (shl 1 cand)) 0)
                            (or
                              (not scan.var-shift?)
                              (!= cand abi.compiler-reg-id-rcx))
                            (or
                              (not scan.var-div?)
                              (= (bit-and ar-div-mask (shl 1 cand)) 0)))
                          (set! r cand)
                          (break))))
                    (if (>= r 0)
                      (begin
                        (set! (array-ref regs v) r)
                        (set! used (bit-or used (shl 1 r)))
                        (+= cnt 1))
                      (set! (array-ref regs v) reg-spill)))]
                [(and (not small-leaf?) (< cc 5))
                  (let
                    [r : i64 (array-ref callee-order cc)]
                    (set! (array-ref regs v) r)
                    (set! used (bit-or used (shl 1 r)))
                    (+= cc 1))]
                [else (set! (array-ref regs v) reg-spill)])))
          used)))))

;; A function that is only a jump to another, or a call and a return where C
;; allows no jump, keeps its parameters where the caller put them: the argument
;; moves are then its only moves.
;; Returns the new mask of used registers, or `used` when nothing changes.
(define (keep-incoming-params!
  [fa : abi.CompilerRegTargetAbi]
  [pi : bs.CompilerBackendProgramIndex]
  [params : (& ir.CompilerIrParamSeq)]
  [seq : (& ir.CompilerIrBlockSeq)]
  [scan : (& ScanInfo)]
  [used : i64]
  [regs : (&mut (__tl_dyn-array i64))]
  [regs1 : (&mut (__tl_dyn-array i64))]
  [used-xmm : (&mut i64)]) : i64
  (when (!= seq.len 1) (return used))
  (let
    [ins (blk-instrs seq 0)]
    (when (!= ins.len 1) (return used))
    (match (& (array-ref ins.slots 0))
      [(TailCall name _ _)
        (when
          (and
            scan.has-calls?
            (not
              (bo.compiler-backend-extern-call-info-c-abi?
                (bo.compiler-backend-index-extern-call-info pi name))))
          (return used))]
      [_ (return used)]))
  (for [p (it.range 0 params.len)]
    (match (& (array-ref params.slots p))
      [(Param _ _ pid)
        (let
          [c0 : i64 (array-ref scan.ppos (* p 2))]
          [c1 : i64 (array-ref scan.ppos (+ (* p 2) 1))]
          ;; An aggregate in memory, a vector and a group half in a register
          ;; and half on the stack have homes of their own.
          (when
            (or
              (pos-is-mem? c0)
              (pos-is-cell? c0)
              (and
                (grp? (array-ref scan.var-tys pid))
                (!= (pos-is-stk? c0) (pos-is-stk? c1))))
            (return used)))]))
  (let
    [gp : i64 0]
    (set! (deref used-xmm) 0)
    (for [p (it.range 0 params.len)]
      (match (& (array-ref params.slots p))
        [(Param _ _ pid)
          (let
            [c0 : i64 (array-ref scan.ppos (* p 2))]
            [c1 : i64 (array-ref scan.ppos (+ (* p 2) 1))]
            [g? : bool (grp? (array-ref scan.var-tys pid))]
            (unless (array-ref scan.var-refs pid) (continue))
            (set! (array-ref regs pid) reg-spill)
            (when
              (and (pos-is-xmm? c0) (not g?))
              (let
                [r : i64
                  (abi.compiler-abi-float-arg-register-id
                    fa
                    (Internal)
                    (pos-xmm-idx c0))]
                (set! (array-ref regs pid) r)
                (set!
                  (deref used-xmm)
                  (bit-or (deref used-xmm) (shl 1 (xmm-idx r))))))
            (when
              (and (pos-is-gp? c0) (or (not g?) (pos-is-gp? c1)))
              (set!
                (array-ref regs pid)
                (abi.compiler-abi-gp-arg-register-id fa (Internal) c0))
              (set! gp (bit-or gp (shl 1 (array-ref regs pid))))
              (when
                g?
                (set!
                  (array-ref regs1 pid)
                  (abi.compiler-abi-gp-arg-register-id fa (Internal) c1))
                (set! gp (bit-or gp (shl 1 (array-ref regs1 pid)))))))]))
    gp))

;; Added to the slot of a two-word group's first word.
(define color-pair : i64
  0x40000000)

;; The slots legacy stack coloring gives the planned blocks: values live in
;; disjoint ranges, and the copies of one spilled Phi web, share them. A
;; variable with no slot, or a pair with split words, gets -1.
(define (frame-colors-from-plan
  [bases : i64]
  [representations : (& ir.CompilerIrRepresentationIndex)]
  [params : (& ir.CompilerIrParamSeq)]
  [plan : (& regalloc.CompilerRegPlan)]
  [blks : (& ir.CompilerIrBlockList)]
  [origins : (& regalloc.CompilerRegColorOrigins)]
  [vars : i64]) : (__tl_dyn-array i64)
  (let
    [groups : live.CompilerLiveI64Set
      (regalloc.compiler-reg-group-vars-fixpoint
        (&
          (regalloc.compiler-reg-group-vars-from-types
            bases
            (regalloc.compiler-reg-plan-types plan)
            representations
            (&
              (regalloc.compiler-reg-group-vars-blocks
                (live.compiler-live-set-empty)
                blks))))
        blks)]
    (match (regalloc.compiler-reg-color-stack-slots-with-stack-only-with-ep-live
      origins
      bases
      plan
      representations
      (& groups)
      params
      blks
      (regalloc.compiler-reg-plan-var-count plan vars)
      vars
      (& (live.compiler-live-set-empty))
      (& (__tl_make-array i64 0))
      false
      false
      true
      false
      (& (live.compiler-live-function-empty)))
      [(None) (__tl_make-array i64 0)]
      [(Remap remap frame off0 off1 _)
        (for [v (it.range 0 (array-length remap))]
          (let
            [o : i64
              (if (< v (array-length off0))
                (array-ref off0 v)
                0)]
            (cond
              [(= o 0)
                (when
                  (>= (array-ref remap v) frame)
                  (set! (array-ref remap v) -1))]
              [(= (array-ref off1 v) (+ o 8))
                (set! (array-ref remap v) (+ color-pair (- (/ o -8) 1)))]
              [else (set! (array-ref remap v) -1)])))
        remap])))

(define (frame-colors
  [bases : i64]
  [representations : (& ir.CompilerIrRepresentationIndex)]
  [params : (& ir.CompilerIrParamSeq)]
  [splan : regalloc.CompilerRegPlan]
  [cs : (& r regalloc.CompilerRegCallSaveRewrite)]
  [fallback : (& r ir.CompilerIrBlockList)]) : (__tl_dyn-array i64)
  (match cs
    [(Rewrite blks origins vars _ _)
      (let
        [eff-blks
          (if (> (ir.compiler-ir-block-list-count blks) 0)
            blks
            fallback)]
        [plan : regalloc.CompilerRegPlan
          (regalloc.compiler-reg-plan-with-call-save-rewrite splan cs)]
        (frame-colors-from-plan
          bases
          representations
          params
          (& plan)
          eff-blks
          origins
          vars))]))

;; Whether the cold-call split applies to `func`: its one call,
;; alone before a jump, clobbers every caller-saved GP register. A callee whose
;; IPRA mask spares some already keeps those values in their registers.
(define (cold-call-split?
  [bases : i64]
  [fa : abi.CompilerRegTargetAbi]
  [func : (& ir.CompilerIrFunction)]) : bool
  (match func
    [(Function _ _ _ _ (Array seq) _ _)
      (match (regalloc.compiler-reg-cold-call-find-candidate bases seq)
        [(Candidate cb _)
          (match (& (array-ref seq.slots cb))
            [(Block _ instrs)
              (match (& (array-ref instrs.slots 0))
                [(Call _ name args ty)
                  (=
                    (bit-and
                      (regalloc.compiler-reg-ipra-call-clobber-packed
                        fa
                        name
                        args
                        (& (ir-ty ty)))
                      caller-gp-mask)
                    caller-gp-mask)]
                [_ false])])]
        [_ false])]))

;; Extend pre-regalloc `gep-disp` across synthetic vars minted by cold-call
;; splitting (`[n, origins.first)`) and `compiler-reg-caller-save-rewrite-blocks`
;; (`[origins.first, out-vars)`): any shadow var `w` remapped from `src`
;; inherits `disp[src]` so `(Gep w ...)` keeps its folded displacement.
(define (remap-gep-disp
  [disp : (& (__tl_dyn-array i64))]
  [origins : (& regalloc.CompilerRegColorOrigins)]
  [out-vars : i64]) : (__tl_dyn-array i64)
  (let
    [n : i64 (array-length disp)]
    (when (or (= n 0) (<= out-vars 0)) (return (__tl_make-array i64 0)))
    (let
      [out : (__tl_dyn-array i64) (__tl_make-array i64 out-vars)]
      [copy-n : i64 (pick (< n out-vars) n out-vars)]
      [first : i64 origins.first]
      [slen : i64 (array-length origins.sources)]
      (for [v (it.range 0 copy-n)]
        (set! (array-ref out v) (array-ref disp v)))
      (for [w (it.range first out-vars)]
        (let
          [at : i64 (- w first)]
          (when
            (and (>= at 0) (< at slen))
            (let
              [src : i64 (- (array-ref origins.sources at) 1)]
              (when
                (and (>= src 0) (< src w))
                (set! (array-ref out w) (array-ref out src)))))))
      out)))

(define (count-non-dropped-spills
  [asgn : regalloc.CompilerRegAssignmentTable]
  [dropped : (& (__tl_dyn-array bool))]
  [vars : i64]) : i64
  (let
    [n : i64 0]
    (for [v (it.range 0 vars)]
      (when
        (and
          (not (array-ref dropped v))
          (match (regalloc.compiler-reg-assignment-table-lookup asgn v)
            [(or (Some (Spill _)) (Some (SpillPair _ _))) true]
            [_ false]))
        (+= n 1)))
    n))

;; The GP values live through such a call before a loop
;; are carried in stack-only temps on that call's edge alone, so the bypass
;; path keeps them in caller-saved registers.
(define (plan-o2
  [vw : i64]
  [bases : i64]
  [fn-abi : abi.CompilerRegTargetAbi]
  [st : bs.CompilerBackendState]
  [pi : bs.CompilerBackendProgramIndex]
  [func : (& ir.CompilerIrFunction)]
  [gep-disp : (& (__tl_dyn-array i64))]
  [rbp? : bool]
  [crypto? : bool]) : O2Plan
  (when
    (> vw 0)
    (return
      (match func
        [(Function _ _ _ _ blks _ _)
          (if (be_simd.compiler-backend-simd-select-factor-has-candidate? blks)
            (let
              [ff : ir.CompilerIrFunction (vec-factored func)]
              (plan-o2-vec vw bases fn-abi st pi (& ff) gep-disp))
            (plan-o2-vec vw bases fn-abi st pi func gep-disp))])))
  (if (and (not crypto?) (cold-call-split? bases fn-abi func))
    (match (regalloc.compiler-reg-cold-call-rewrite-function-with-representations
      bases
      (ir.clone-compiler-ir-function func)
      (& (bs.compiler-backend-program-index-representations pi)))
      [(Rewrite cf start)
        (let
          [o2p : O2Plan
            (plan-o2-split bases fn-abi st pi (& cf) start gep-disp rbp?)]
          (when
            (match (& o2p.blocks)
              [(Array s) (= s.len 0)])
            (set!
              o2p.blocks
              (match cf
                [(Function _ _ _ _ b _ _) b])))
          o2p)])
    (plan-o2-split bases fn-abi st pi func -1 gep-disp rbp?)))

;; `func` after the pre-regalloc SIMD select-add/sub factoring
;; (be_simd.compiler-backend-simd-select-add-factor-blocks), which may add vars.
(define (vec-factored [func : (& ir.CompilerIrFunction)]) : ir.CompilerIrFunction
  (match func
    [(Function n ps r vars blks fabi c?)
      (let
        [uses : (__tl_dyn-array i64) (__tl_make-array i64 vars)]
        [ids : ir.CompilerIrIdList (ir.compiler-ir-id-list-new)]
        (match blks
          [(Array seq)
            (for [bi (it.range 0 seq.len)]
              (match (& (array-ref seq.slots bi))
                [(Block _ ins)
                  (for [i (it.range 0 ins.len)]
                    (set! ids.len 0)
                    (ir.compiler-ir-instr-use-var-ids-into!
                      (& (array-ref ins.slots i))
                      (&mut ids))
                    (for [u (it.range 0 ids.len)]
                      (let
                        [v : i64 (array-ref ids.slots u)]
                        (when (var-ok? v vars) (+= (array-ref uses v) 1)))))]))])
        (match (be_simd.compiler-backend-simd-select-add-factor-blocks
          vars
          (ir.clone-compiler-ir-block-list blks)
          (& uses))
          [(SelectFactorResult fv fb)
            (ir.CompilerIrFunction.Function
              n
              (ir.clone-compiler-ir-param-seq ps)
              r
              fv
              fb
              (ir.clone-compiler-ir-function-abi fabi)
              c?)]))]))

;; `func` with each vector access's index var that one `mov` of an imm28
;; defines, and each splat's operand var that one `mov` of a float literal
;; defines, replaced by the constant. -O1 IR keeps them in such vars where
;; -O2's IR has the literal: a full-gang access's element offset, which no
;; `disp(base)` address could take otherwise, and a non-NaN splat, which lets
;; a float op commute (`vec-non-nan!`). -O0 IR's unreachable empty blocks go,
;; as in a scalar function.
(define (vec-const-indexes [func : (& ir.CompilerIrFunction)]) : ir.CompilerIrFunction
  (match func
    [(Function n ps r vars blks fabi c?)
      (let
        [defs : (__tl_dyn-array i64) (__tl_make-array i64 vars)]
        [kv : (__tl_dyn-array i64) (__tl_make-array i64 vars)]
        [kc : (__tl_dyn-array bool) (__tl_make-array bool vars)]
        [kf : (__tl_dyn-array u64) (__tl_make-array u64 vars)]
        [kfc : (__tl_dyn-array bool) (__tl_make-array bool vars)]
        [seq : ir.CompilerIrBlockSeq
          (ir.compiler-ir-block-list-seq (ir.clone-compiler-ir-block-list blks))]
        (for [p (it.range 0 ps.len)]
          (match (& (array-ref ps.slots p))
            [(Param _ _ pid)
              (when (var-ok? pid vars) (+= (array-ref defs pid) 2))]))
        (for [bi (it.range 0 seq.len)]
          (match (& (array-ref seq.slots bi))
            [(Block _ ins)
              (for [i (it.range 0 ins.len)]
                (let
                  [d : i64
                    (ir.compiler-ir-instr-dst (& (array-ref ins.slots i)))]
                  (when
                    (var-ok? d vars)
                    (+= (array-ref defs d) 1)
                    (match (& (array-ref ins.slots i))
                      [(Mov _ (I64 k) _)
                        (when
                          (and (>= k (- 0 268435456)) (<= k 268435455))
                          (set! (array-ref kc d) true)
                          (set! (array-ref kv d) k))]
                      [(Mov _ (F64 bits) _)
                        (set! (array-ref kfc d) true)
                        (set! (array-ref kf d) bits)]
                      [_ unit]))))]))
        (for [bi (it.range 0 seq.len)]
          (match (ir.compiler-ir-block-seq-take! (&mut seq) bi)
            [(Block lbl ins0)
              (let
                [ins : ir.CompilerIrInstrSeq ins0]
                (for [i (it.range 0 ins.len)]
                  (let
                    [rw : ir.CompilerIrInstr
                      (match (& (array-ref ins.slots i))
                        [(VectorLoad d base (Var x) lanes ty)
                          (if (and
                            (var-ok? x vars)
                            (array-ref kc x)
                            (= (array-ref defs x) 1))
                            (ir.CompilerIrInstr.VectorLoad
                              d
                              (copy-val (& base))
                              (ir.CompilerIrValue.I64 (array-ref kv x))
                              lanes
                              (ir.clone-compiler-ir-type ty))
                            (ir.CompilerIrInstr.Jump -1))]
                        [(Splat d (Var x) lanes ty)
                          (if (and
                            (var-ok? x vars)
                            (array-ref kfc x)
                            (= (array-ref defs x) 1))
                            (ir.CompilerIrInstr.Splat
                              d
                              (ir.CompilerIrValue.F64 (array-ref kf x))
                              lanes
                              (deref (& ty)))
                            (ir.CompilerIrInstr.Jump -1))]
                        [(VectorStore vp)
                          (match (& vp.index)
                            [(Var x)
                              (if (and
                                (var-ok? x vars)
                                (array-ref kc x)
                                (= (array-ref defs x) 1))
                                (ir.ir-instr-vector-store
                                  (deref (& vp.base))
                                  (ir.CompilerIrValue.I64 (array-ref kv x))
                                  (deref (& vp.value))
                                  vp.lanes
                                  (deref (& vp.ty)))
                                (ir.CompilerIrInstr.Jump -1))]
                            [_ (ir.CompilerIrInstr.Jump -1)])]
                        [_ (ir.CompilerIrInstr.Jump -1)])]
                    ;; A `Jump` marks no rewrite.
                    (match rw
                      [(Jump _) unit]
                      [_ (ir.compiler-ir-instr-seq-set! (&mut ins) i rw)])))
                (set! (array-ref seq.slots bi) (ir.compiler-ir-block lbl ins)))]))
        (ir.CompilerIrFunction.Function
          n
          (ir.clone-compiler-ir-param-seq ps)
          r
          vars
          (if (> (empty-block-count seq) 0)
            (drop-empty-blocks (& (ir.CompilerIrBlockList.Array seq)))
            (ir.CompilerIrBlockList.Array seq))
          (ir.clone-compiler-ir-function-abi fabi)
          c?))]))

;; The SSE2 sign-bit plan: per var, the code of the compare of an adjacent
;; `vector_compare(vector_bit_and(x, splat(1 << k)), splat(c))` pair whose
;; every use is the mask of a 64-bit Select; empty when the function has no
;; such compare.
(define (vec-sign-bits
  [vars : i64]
  [seq : (& ir.CompilerIrBlockSeq)]
  [uses : (& (__tl_dyn-array i64))]
  [lanes : i64]) : (__tl_dyn-array i64)
  (unless
    (any? [bi (it.range 0 seq.len)]
      (match (& (array-ref seq.slots bi))
        [(Block _ ins)
          (any? [i (it.range 0 ins.len)]
            (match (& (array-ref ins.slots i))
              [(VectorCompare p)
                (be_simd.compiler-backend-avx2-sign-bit-compare? p lanes)]
              [_ false]))]))
    (return (__tl_make-array i64 0)))
  (let
    [n : i64 (pick (> (array-length uses) vars) (array-length uses) vars)]
    [facts : (__tl_dyn-array i64) (__tl_make-array i64 (* n 5))]
    [table : (__tl_dyn-array i64) (__tl_make-array i64 n)]
    (for [bi (it.range 0 seq.len)]
      (match (& (array-ref seq.slots bi))
        [(Block _ ins)
          (for [i (it.range 0 ins.len)]
            (be_simd.compiler-backend-avx2-sign-bit-scan-instr!
              (&mut facts)
              ins
              i
              lanes))]))
    (for [bi (it.range 0 seq.len)]
      (match (& (array-ref seq.slots bi))
        [(Block _ ins)
          (be_simd.compiler-backend-avx2-sign-bit-plan-block!
            (&mut table)
            (& facts)
            uses
            ins
            lanes)]))
    table))

;; The bytes of the buffer in which `seq`, of `vw`-byte vectors, stages the lanes
;; of its predicated accesses, or 0: SSE2 ones, and AVX2 ones of lanes under 32
;; bits.
(define (lane-buffer-bytes [seq : (& ir.CompilerIrBlockSeq)] [vw : i64]) : i64
  (when (or (= vw 0) (= vw 64)) (return 0))
  (pick
    (any? [bi (it.range 0 seq.len)]
      (match (& (array-ref seq.slots bi))
        [(Block _ ins)
          (any? [i (it.range 0 ins.len)]
            (match (& (array-ref ins.slots i))
              [(PredicatedLoad p)
                (or (= vw 16) (< (elem-bytes (elem-of (& p.ty))) 4))]
              [(PredicatedStore p)
                (or (= vw 16) (< (elem-bytes (elem-of (& p.ty))) 4))]
              [_ false]))]))
    vw
    0))

;; What a vector SPMD helper takes and returns outside the Internal convention.
;; Its caller stores the active mask and then each varying and mask argument, in
;; order, in a block of `width`-byte cells, and passes the block's address in
;; %r10. An AVX-512 mask is an opmask, the first word of its cell. A varying or
;; mask result comes back in %xmm0 / %ymm0 / %zmm0, an opmask in %k1. Uniform
;; parameters and results are Internal ones. `width` is 0 for any other function.
(defstruct VecAbi
  (width i64)
  ;; The vector type of each parameter in a cell: 0 for a uniform one, -1 for
  ;; one of no type MIR lowers.
  (params (__tl_dyn-array i64))
  ;; The same for the result.
  (ret i64))

(define (vec-abi-param [va : (& VecAbi)] [i : i64]) : i64
  (if (< i (array-length va.params))
    (array-ref va.params i)
    0))

(define (vec-abi-width [fabi : (& ir.CompilerIrFunctionAbi)]) : i64
  (match fabi
    [(SpmdPrivate p) (spmd-width (& (deref p).backend))]
    [_ 0]))

;; The type of a `lanes` x `ty` value of `class` in `width`-byte registers.
(define (spmd-ty
  [class : (& ir.CompilerIrSpmdValueClass)]
  [lanes : i64]
  [ty : (& ast.AstType)]
  [width : i64]) : i64
  (let
    [t : i64
      (match class
        [(Uniform) 0]
        [(Varying) (val-ty lanes ty width)]
        [(Mask) (mask-ty lanes width)])]
    (match class
      [(Uniform) 0]
      [_ (pick (= (vty-bytes t) width) t -1)])))

(define (vec-abi [func : (& ir.CompilerIrFunction)]) : VecAbi
  (match func
    [(Function _ params _ _ _ fabi _)
      (let
        [width : i64 (vec-abi-width fabi)]
        [va : VecAbi (VecAbi width (__tl_make-array i64 0) 0)]
        (match fabi
          [(SpmdPrivate p)
            (when
              (> width 0)
              (let
                [lanes : i64 (deref p).lanes]
                (set! va.params (__tl_make-array i64 params.len))
                (for [i (it.range 0 params.len)]
                  (match (& (array-ref (deref p).params.slots i))
                    [(Param _ role ty)
                      (set!
                        (array-ref va.params i)
                        (match role
                          [(ActiveMask)
                            (spmd-ty
                              (& (ir.CompilerIrSpmdValueClass.Mask))
                              lanes
                              ty
                              width)]
                          [(Source _ class _) (spmd-ty class lanes ty width)]
                          [(IndexBase) 0]))]))
                (match (& (deref p).result)
                  [(Unit) unit]
                  [(Value class ty)
                    (set! va.ret (spmd-ty class lanes ty width))])))]
          [_ unit])
        va)]))

;; A vector function takes the SIMD plan: one pass with
;; separate scalar and vector XMM classes, no call-hole split or
;; caller-save rewrite, and no %rbp home. An AVX-512 function's plan homes its
;; lane masks in opmask registers. The pass returns no loop depths, so any fold
;; gives a spilling SIMD function its second plan (`fold-gep-offsets`).
(define (plan-o2-vec
  [vw : i64]
  [bases : i64]
  [fn-abi : abi.CompilerRegTargetAbi]
  [st : bs.CompilerBackendState]
  [pi : bs.CompilerBackendProgramIndex]
  [func : (& ir.CompilerIrFunction)]
  [gep-disp : (& (__tl_dyn-array i64))]) : O2Plan
  (regalloc.compiler-reg-set-rbp-pool-enabled! false)
  (match func
    [(Function _ params _ vars blks fabi _)
      (let
        [splan : regalloc.CompilerRegPlan
          (match blks
            [(Array seq)
              (if (= vw 64)
                (regalloc.compiler-reg-plan-function-with-type-segment-bases-for-abi-and-representations-and-metrics-and-advisory-sink
                  bases
                  fn-abi
                  func
                  (bs.compiler-backend-program-index-representations-borrow pi)
                  (bs.compiler-backend-state-metrics st)
                  (bs.compiler-backend-state-advisory-sink st))
                (regalloc.compiler-reg-plan-function-avx2-with-type-segment-bases-for-abi-and-representations-and-metrics-and-advisory-sink
                  bases
                  fn-abi
                  func
                  (bs.compiler-backend-program-index-representations-borrow pi)
                  (bs.compiler-backend-state-metrics st)
                  (bs.compiler-backend-state-advisory-sink st)))])]
        [no-orig : regalloc.CompilerRegColorOrigins
          (regalloc.compiler-reg-color-origins vars 0)]
        (O2Plan
          fb-ok
          (ir.clone-compiler-ir-block-list blks)
          vars
          (regalloc.compiler-reg-plan-assignments (& splan))
          (frame-colors-from-plan
            bases
            (bs.compiler-backend-program-index-representations-borrow pi)
            params
            (& splan)
            blks
            (& no-orig)
            vars)
          (empty-params)
          (let
            [n : i64 (array-length gep-disp)]
            [out : (__tl_dyn-array i64) (__tl_make-array i64 n)]
            (for [i (it.range 0 n)]
              (set! (array-ref out i) (array-ref gep-disp i)))
            out)
          (__tl_make-array i64 0)
          vw))]))

(define (plan-o2-split
  [bases : i64]
  [fn-abi : abi.CompilerRegTargetAbi]
  [st : bs.CompilerBackendState]
  [pi : bs.CompilerBackendProgramIndex]
  [func : (& ir.CompilerIrFunction)]
  [temp-start : i64]
  [gep-disp : (& (__tl_dyn-array i64))]
  [rbp? : bool]) : O2Plan
  ;; %rbp is the last register the plan takes.
  (regalloc.compiler-reg-set-rbp-pool-enabled! rbp?)
  (let
    [wt : regalloc.CompilerRegVarTypes
      (regalloc.compiler-reg-function-var-types-with-representations-and-metrics
        func
        (bs.compiler-backend-state-metrics st))]
    [ps : regalloc.CompilerRegPlanAndSplitResult
      (regalloc.compiler-reg-plan-and-split-scalar-with-ep-live
        bases
        fn-abi
        func
        temp-start
        wt
        (bs.compiler-backend-program-index-representations-borrow pi)
        (bs.compiler-backend-state-advisory-sink st))]
    [split : regalloc.CompilerRegCallHoleSplit ps.split]
    [fblks
      (match func
        [(Function _ _ _ _ b _ _) b])]
    [svars : i64 (regalloc.compiler-reg-call-hole-split-vars (& split))]
    [stys : regalloc.CompilerRegVarTypes
      (regalloc.compiler-reg-call-hole-split-types (& split))]
    [cs : regalloc.CompilerRegCallSaveRewrite
      (match (& split)
        [(Split blocks _ splan _ _)
          (match blocks
            [(Unchanged)
              (regalloc.compiler-reg-caller-save-rewrite-blocks
                fblks
                svars
                stys
                splan)]
            [(Rewritten out)
              (regalloc.compiler-reg-caller-save-rewrite-blocks
                out
                svars
                stys
                splan)])])]
    [splan : regalloc.CompilerRegPlan
      (regalloc.compiler-reg-call-hole-split-plan split)]
    [asgn : regalloc.CompilerRegAssignmentTable
      (regalloc.compiler-reg-plan-assignments (& splan))]
    [color : (__tl_dyn-array i64)
      (match func
        [(Function _ params _ _ _ _ _)
          (frame-colors
            bases
            (bs.compiler-backend-program-index-representations-borrow pi)
            params
            splan
            (& cs)
            fblks)])]
    (regalloc.compiler-reg-set-rbp-pool-enabled! false)
    (match cs
      [(Rewrite out-blks origins out-vars extra-asgn _)
        (O2Plan
          fb-ok
          out-blks
          out-vars
          (regalloc.compiler-reg-assignment-table-merge extra-asgn asgn)
          color
          (empty-params)
          (remap-gep-disp gep-disp (& origins) out-vars)
          ps.loop-depths
          0)])))

(define (assign-o2-from-plan!
  [vars : i64]
  [scan : (& ScanInfo)]
  [asgn : regalloc.CompilerRegAssignmentTable]
  [regs : (&mut (__tl_dyn-array i64))]
  [regs1 : (&mut (__tl_dyn-array i64))]
  [remats : (&mut (__tl_dyn-array ir.CompilerIrValue))]
  [rloads : (&mut (__tl_dyn-array i64))]
  [used-xmm : (&mut i64)]) : i64
  (let
    [used : i64 0]
    [vec? : bool false]
    [scalar-xmm : i64 0]
    ;; %rbp costs a push and a pop per call: values that read it less often
    ;; are no dearer in their slots, unless a loop repeats the reads.
    [rbp-uses : i64 (pick scan.loop? 3 0)]
    (for [v (it.range 0 vars)]
      (match (regalloc.compiler-reg-assignment-table-lookup asgn v)
        [(Some (Register r))
          (when (= r r-rbp) (+= rbp-uses (array-ref scan.use-counts v)))]
        [_ unit]))
    (for [v (it.range 0 vars)]
      (when
        (array-ref scan.var-refs v)
        (cond
          [(array-ref scan.force-stack v) (set! (array-ref regs v) reg-spill)]
          ;; An AVX-512 lane mask lives in its opmask home (k1-k6) or a slot:
          ;; the plan homes none that a call spans.
          [(ty-vk? (array-ref scan.var-tys v))
            (set!
              (array-ref regs v)
              (match (regalloc.compiler-reg-assignment-table-lookup asgn v)
                [(Some (Register r))
                  (pick
                    (abi.compiler-abi-mask-register-id? r)
                    (+ 48 (- r abi.compiler-reg-id-mask-base))
                    reg-spill)]
                [_ reg-spill]))]
          ;; A vector lives in its XMM home (XMM2-13) or a slot, which it
          ;; passes through XMM14 or XMM15.
          [(ty-v? (array-ref scan.var-tys v))
            (set! vec? true)
            (let
              [x : i64
                (match (regalloc.compiler-reg-assignment-table-lookup asgn v)
                  [(Some (Register r))
                    (abi.compiler-abi-register-vector-family-index r)]
                  [_ -1])]
              (if (and (>= x 2) (<= x 13))
                (begin
                  (set! (array-ref regs v) (+ 32 x))
                  (set! (deref used-xmm) (bit-or (deref used-xmm) (shl 1 x))))
                (begin
                  (set! (array-ref regs v) reg-spill)
                  (set! (deref used-xmm) (bit-or (deref used-xmm) 0xc000)))))]
          ;; A stack slot takes a value whose planned home MIR has no form of.
          [(grp? (array-ref scan.var-tys v))
            (match (regalloc.compiler-reg-assignment-table-lookup asgn v)
              [(Some (RegisterPair r0 r1))
                (if (or
                  (grp-has-sse? (array-ref scan.var-tys v))
                  (not (gp-home-ok? r0))
                  (not (gp-home-ok? r1))
                  (= r0 r1))
                  (set! (array-ref regs v) reg-spill)
                  (begin
                    (set! (array-ref regs v) r0)
                    (set! (array-ref regs1 v) r1)
                    (set! used (bit-or used (bit-or (shl 1 r0) (shl 1 r1))))))]
              [_ (set! (array-ref regs v) reg-spill)])]
          [else
            (match (regalloc.compiler-reg-assignment-table-lookup asgn v)
              [(Some (Register r))
                (cond
                  [(if (ty-f? (array-ref scan.var-tys v))
                      (not (xmm-reg? r))
                      (or
                        (< r 0)
                        (>= r 16)
                        (= r abi.compiler-reg-id-rsp)
                        (and (= r r-rbp) (< rbp-uses 3))))
                    (set! (array-ref regs v) reg-spill)]
                  [(xmm-reg? r)
                    (set! (array-ref regs v) r)
                    (set! scalar-xmm (bit-or scalar-xmm (shl 1 (xmm-idx r))))]
                  [else
                    (set! (array-ref regs v) r)
                    (set! used (bit-or used (shl 1 r)))])]
              [(Some (Remat inner))
                (if (remat-word? (& inner))
                  (begin
                    (set! (array-ref regs v) reg-remat)
                    (set! (array-ref remats v) inner))
                  (set! (array-ref regs v) reg-spill))]
              [(Some (RematLoad gname))
                (set! (array-ref regs v) reg-remat-load)
                (set! (array-ref rloads v) gname)]
              [_ (set! (array-ref regs v) reg-spill)])])))
    ;; The plan of a vector function leaves XMM14 and XMM15 to its lowering.
    (when (and vec? (!= (bit-and scalar-xmm 0xc000) 0)) (return -1))
    (set! (deref used-xmm) (bit-or (deref used-xmm) scalar-xmm))
    used))

;; The scratch home (`regs` form) that vector instruction `ins` reloads its
;; spilled operand `v` into, an opmask for `k?`. Its operands need registers of
;; their own: XMM14, XMM15 and, for a select's third, XMM1; %k7 and %k0.
(define (vec-reload-home
  [ins : (& ir.CompilerIrInstr)]
  [v : (& ir.CompilerIrValue)]
  [k? : bool]) : i64
  (let
    [id : i64
      (match v
        [(Var id) id]
        [_ -1])]
    ;; The operand's place: 0 the first, 1 the second, 2 the third.
    [at : i64
      (match ins
        [(VectorBinOp p) (pick (var-is? (& p.lhs) id) 0 1)]
        [(VectorCompare p) (pick (var-is? (& p.lhs) id) 0 1)]
        [(MaskBinOp _ _ l _ _) (pick (var-is? l id) 0 1)]
        [(PredicatedStore p) (pick (var-is? (& p.value) id) 0 1)]
        [(PredicatedLoad _) 1]
        [(VectorShuffle p)
          (cond
            [(var-is? (& p.selector-low) id) 0]
            [(match (& p.selector-high)
                [(Some h) (var-is? h id)]
                [(No) false])
              1]
            [else 2])]
        [(VectorUnOp p) (pick (var-is? (& p.src) id) 0 1)]
        [(VectorPrefix p) (pick (var-is? (& p.src) id) 0 1)]
        [(Select p)
          (cond
            [(var-is? (& p.mask) id) 0]
            [(var-is? (& p.on-true) id) 1]
            [else 2])]
        [_ 0])]
    ;; An opmask operand beside another one. A `bool` select loads its three
    ;; itself (`vin-at!`).
    [k-second? : bool
      (match ins
        [(or (MaskBinOp _ _ _ _ _) (VectorCompare _)) (= at 1)]
        [(PredicatedStore p) (and (= at 1) (= (elem-of (& p.ty)) el-bool))]
        [(VectorPrefix _) (= at 1)]
        [(Select p) (= (elem-of (& p.ty)) el-bool)]
        [_ false])]
    (cond
      [k? (pick k-second? 48 (+ 48 7))]
      [(= at 2) (+ 32 1)]
      [else (+ 32 (+ 14 at))])))

;; Whether the instruction after another finds its operand in reload home `r`:
;; XMM1 and %k0 are scratch registers of the first too.
(define (reload-home-keeps? [r : i64]) : bool
  (or (= r (+ 32 14)) (= r (+ 32 15)) (= r (+ 48 7))))

;; A spilled vector or opmask whose one use is the next instruction stays in the
;; register that would reload it, and needs no slot: nothing between the two
;; writes a scratch register.
(define (home-adjacent-vectors!
  [seq : (& ir.CompilerIrBlockSeq)]
  [scan : (& ScanInfo)]
  [regs : (&mut (__tl_dyn-array i64))]) : unit
  (for [bi (it.range 0 seq.len)]
    (let
      [ins (blk-instrs seq bi)]
      [ids : ir.CompilerIrIdList (ir.compiler-ir-id-list-new)]
      (for [i (it.range 0 (- ins.len 1))]
        (let
          [d : i64 (ir.compiler-ir-instr-dst (& (array-ref ins.slots i)))]
          (when
            (and
              (var-ok? d (array-length regs))
              (ty-v? (array-ref scan.var-tys d))
              (= (array-ref regs d) reg-spill)
              (= (array-ref scan.use-counts d) 1)
              ;; A planned sign-bit compare reads its and's source instead.
              (not
                (and
                  (< (+ i 2) ins.len)
                  (match (& (array-ref ins.slots (+ i 2)))
                    [(VectorCompare _) true]
                    [_ false]))))
            (let
              [r : i64
                (vec-reload-home
                  (& (array-ref ins.slots (+ i 1)))
                  (& (ir.CompilerIrValue.Var d))
                  (ty-vk? (array-ref scan.var-tys d)))]
              (when
                (and
                  (reload-home-keeps? r)
                  (begin
                    (set! ids.len 0)
                    (ir.compiler-ir-instr-use-var-ids-into!
                      (& (array-ref ins.slots (+ i 1)))
                      (&mut ids))
                    (any? [u (it.range 0 ids.len)]
                      (= (array-ref ids.slots u) d))))
                (set! (array-ref regs d) r)))))))))

(define (shift-bounds-for
  [vars : i64]
  [params : (& ir.CompilerIrParamSeq)]
  [raw-blocks : (& ir.CompilerIrBlockList)]) : (__tl_dyn-array i64)
  (let
    [pb : ir.CompilerIrParamBuilder
      (ir.compiler-ir-param-builder-with-capacity params.len)]
    (for [p (it.range 0 params.len)]
      (match (& (array-ref params.slots p))
        [(Param _ _ pid)
          (ir.compiler-ir-param-builder-push!
            (&mut pb)
            (ir.CompilerIrParam.Param "" (ast.AstType.I64) pid))]))
    (be_prepare.compiler-backend-shift-count-bounds
      vars
      (& (ir.compiler-ir-param-builder-to-seq pb))
      raw-blocks)))

;; When the frame outgrows the slots `[rsp + disp8]` reaches above the
;; outgoing-argument area, the most-used spilled scalars take them first
;; (one pass keeping the best `room`); returns the bytes placed.
(define (place-hot-spills!
  [vars : i64]
  [scan : (& ScanInfo)]
  [regs : (& (__tl_dyn-array i64))]
  [slots : (&mut (__tl_dyn-array i64))]
  [done : (&mut (__tl_dyn-array bool))]) : i64
  (let
    [room : i64 (/ (- 128 scan.max-out-bytes) 8)]
    [top : (Array i64 16) (array 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0)]
    [ntop : i64 0]
    [bytes : i64 0]
    (when (<= room 0) (return 0))
    (when (> room 16) (set! room 16))
    (for [v (it.range 0 vars)]
      (when
        (and (= (array-ref regs v) reg-spill) (not (array-ref done v)))
        (+= bytes (home-bytes (array-ref scan.var-tys v)))
        (let
          [c : i64 (array-ref scan.use-counts v)]
          (when
            (and
              (> c 0)
              (or
                (< ntop room)
                (> c (array-ref scan.use-counts (array-ref top (- ntop 1)))))
              (not (array-ref scan.force-stack v))
              (not (grp? (array-ref scan.var-tys v)))
              (not (ty-v? (array-ref scan.var-tys v))))
            (let
              [k : i64 (pick (< ntop room) ntop (- ntop 1))]
              (while (and
                (> k 0)
                (> c (array-ref scan.use-counts (array-ref top (- k 1)))))
                (set! (array-ref top k) (array-ref top (- k 1)))
                (-= k 1))
              (set! (array-ref top k) v)
              (when (< ntop room) (+= ntop 1)))))))
    (when (<= bytes (* room 8)) (return 0))
    (for [k (it.range 0 ntop)]
      (set! (array-ref slots (array-ref top k)) (* k 8))
      (set! (array-ref done (array-ref top k)) true))
    (* ntop 8)))

;; The copies into `v` all come from a variable that only copies of `v` set.
(define (copy-twins?
  [twin : (& (__tl_dyn-array i64))]
  [defs : (& (__tl_dyn-array i64))]
  [v : i64]) : bool
  (let
    [w : i64 (array-ref twin v)]
    (and
      (var-ok? w (array-length twin))
      (= (array-ref defs w) 0)
      (= (array-ref twin w) v))))

;; The saved registers that home one variable word alone, of a variable at most
;; two calls take: formed anew at each, it costs less than a push and a pop.
(define (lone-saved-homes
  [seq : (& ir.CompilerIrBlockSeq)]
  [regs : (& (__tl_dyn-array i64))]
  [regs1 : (& (__tl_dyn-array i64))]) : i64
  (let
    [cargs : (__tl_dyn-array i64) (__tl_make-array i64 (array-length regs))]
    [once : i64 0]
    [many : i64 0]
    (for [bi (it.range 0 seq.len)]
      (let
        [ins (blk-instrs seq bi)]
        (for [i (it.range 0 ins.len)]
          (match (& (array-ref ins.slots i))
            [(Call _ _ args _)
              (for [k (it.range 0 (ir.compiler-ir-call-args-count args))]
                (match (call-arg-at args k)
                  [(Var a) (+= (array-ref cargs a) 1)]
                  [_ unit]))]
            [_ unit]))))
    ;; A word in `regs1` of a variable that is no pair only adds a holder.
    (for [v (it.range 0 (array-length regs))]
      (let
        [m : i64
          (bit-or (reg-bit (array-ref regs v)) (reg-bit (array-ref regs1 v)))]
        (set!
          many
          (bit-or
            many
            (bit-or (bit-and once m) (pick (> (array-ref cargs v) 2) m 0))))
        (set! once (bit-or once m))))
    (bit-and
      (bit-and once (bit-not many))
      (bit-or callee-gp-mask (shl 1 r-rbp)))))

;; A spilled address inside a frame object, whose only def is an `AddrOf` or a
;; constant `Gep` off such an address, needs no slot: every use addresses the
;; object off %rsp, which holds still wherever a reload of that slot could
;; stand. Nor does the spilled copy the caller-save rewrite makes of such an
;; address: `w = v` ahead of a call, `v = w` behind it, and no other def. The
;; second copy forms the address anew. So is one in a callee-saved register
;; no other variable homes in: the push and pop of it cost more than the `lea`
;; at a use, and `used` loses it. So is one every use of which an access or a
;; constant `Gep` takes as its address: those read the object off %rsp.
;; Takes such variables out of `regs`;
;; returns their addresses, with the object's variable as `idx`. An offset
;; outside the object is left alone: it could reach another slot or overflow
;; the displacement.
(define (frame-addrs!
  [bases : i64]
  [params : (& ir.CompilerIrParamSeq)]
  [seq : (& ir.CompilerIrBlockSeq)]
  [scan : (& ScanInfo)]
  [crypto? : bool]
  [regs : (&mut (__tl_dyn-array i64))]
  [regs1 : (& (__tl_dyn-array i64))]
  [used : (&mut i64)]) : (__tl_dyn-array MirAddr)
  (when (not scan.has-addrof?) (return (__tl_make-array MirAddr 0)))
  (let
    [vars : i64 (array-length (deref regs))]
    [da : (__tl_dyn-array MirAddr) (__tl_make-array MirAddr vars)]
    [defs : (__tl_dyn-array i64) (__tl_make-array i64 vars)]
    ;; The one variable `v` is copied from, or -1; such copies are no `defs`.
    [twin : (__tl_dyn-array i64) (__tl_make-array i64 vars)]
    [lone : i64 0]
    ;; Per variable, its uses as the address of an access or constant `Gep`.
    [fu : (__tl_dyn-array i64) (__tl_make-array i64 vars)]
    ;; Frame addresses compared in a loop keep their register home instead of
    ;; rematerializing `lea` on every iteration.
    [loop-cmp : (__tl_dyn-array bool) (__tl_make-array bool vars)]
    ;; Block where `AddrOf`/`Gep` defines `v`, and same-block `Call` arg uses.
    [dblk : (__tl_dyn-array i64) (__tl_make-array i64 vars)]
    [csame : (__tl_dyn-array i64) (__tl_make-array i64 vars)]
    (for [v (it.range 0 vars)]
      (set! (array-ref twin v) -1)
      (set! (array-ref da v) (no-addr))
      (set! (array-ref defs v) 0)
      (set! (array-ref dblk v) -1))
    (for [p (it.range 0 params.len)]
      (match (& (array-ref params.slots p))
        [(Param _ _ pid) (+= (array-ref defs pid) 1)]))
    (for [bi (it.range 0 seq.len)]
      (match (& (array-ref seq.slots bi))
        [(Block _ ins)
          (for [i (it.range 0 ins.len)]
            (let
              [d : i64 (ir.compiler-ir-instr-dst (& (array-ref ins.slots i)))]
              (match (& (array-ref ins.slots i))
                [(or (Load _ (Var a) _) (StorePtr (Var a) _ _)
                     (Gep _ (Var a) (I64 _) _))
                  (when (var-ok? a vars) (+= (array-ref fu a) 1))]
                [(BinOp _ op l r _)
                  (when
                    (and scan.loop? (ir.compiler-ir-binop-compare? op))
                    (match l
                      [(Var a)
                        (when
                          (var-ok? a vars)
                          (set! (array-ref loop-cmp a) true))]
                      [_ unit])
                    (match r
                      [(Var a)
                        (when
                          (var-ok? a vars)
                          (set! (array-ref loop-cmp a) true))]
                      [_ unit]))]
                [(Call _ _ args _)
                  (for [ai (it.range 0 (ir.compiler-ir-call-args-count args))]
                    (match (call-arg-at args ai)
                      [(Var a)
                        (when
                          (and (var-ok? a vars) (= (array-ref dblk a) bi))
                          (+= (array-ref csame a) 1))]
                      [_ unit]))]
                [_ unit])
              (when
                (var-ok? d vars)
                (+= (array-ref defs d) 1)
                (match (& (array-ref ins.slots i))
                  [(Mov _ (Var src) _)
                    (when
                      (or (= (array-ref twin d) -1) (= (array-ref twin d) src))
                      (set! (array-ref twin d) src)
                      (-= (array-ref defs d) 1))]
                  [(or (AddrOf _ src _) (Lend _ (Var src) _))
                    (set! (array-ref dblk d) bi)
                    (set! (array-ref da d) (MirAddr true false no-reg src 0 0))]
                  [(Gep _ (Var base) (I64 k) ety)
                    (set! (array-ref dblk d) bi)
                    (set!
                      (array-ref da d)
                      (MirAddr
                        (imm32? k)
                        false
                        base
                        -1
                        0
                        (*
                          k
                          (bo.compiler-backend-type-size bases (& (ir-ty ety))))))]
                  [_ unit]))))]))
    ;; A `Gep`'s base has the lower id: it is settled first.
    (for [v (it.range 0 vars)]
      (let
        [a : MirAddr (array-ref da v)]
        (when
          (and a.ok (= a.idx -1))
          (let
            [up : MirAddr
              (if (< a.base v)
                (array-ref da a.base)
                (no-addr))]
            (set! a (MirAddr up.ok false no-reg up.idx 0 (+ up.disp a.disp)))))
        (unless
          (and
            a.ok
            (var-ok? a.idx vars)
            (>= a.disp 0)
            (<=
              a.disp
              (*
                (array-ref scan.addr-words a.idx)
                (pick (grp? (array-ref scan.var-tys a.idx)) 16 8)))
            (= (array-ref defs v) 1)
            (or (= (array-ref twin v) -1) (copy-twins? (& twin) (& defs) v))
            (= (array-ref regs a.idx) reg-spill)
            (array-ref scan.force-stack a.idx)
            (not (array-ref scan.force-stack v))
            (= (array-ref scan.addr-words v) 0))
          (set! a (no-addr)))
        (set! (array-ref da v) a)))
    (when
      (any? [v (it.range 0 vars)]
        (and (array-ref da v).ok (>= (array-ref regs v) 0)))
      (set! lone (lone-saved-homes seq regs regs1)))
    ;; A copy has the higher id.
    (for [k (it.range 1 (+ vars 1))]
      (let
        [v : i64 (- vars k)]
        [w : i64 (array-ref twin v)]
        (when
          (and (= (array-ref defs v) 0) (var-ok? w v) (array-ref da w).ok)
          (set! (array-ref da v) (array-ref da w)))
        (if (and
          (array-ref da v).ok
          (not
            (and
              crypto?
              (>= (array-ref regs v) 0)
              (!=
                (bit-and
                  (bit-or callee-gp-mask (shl 1 r-rbp))
                  (shl 1 (array-ref regs v)))
                0)))
          (or
            (= (array-ref regs v) reg-spill)
            (and
              (!= (bit-and lone (reg-bit (array-ref regs v))) 0)
              (not (array-ref loop-cmp v)))
            (= (array-ref fu v) (array-ref scan.use-counts v))
            (and
              (= (+ (array-ref fu v) 1) (array-ref scan.use-counts v))
              (= (array-ref csame v) 1)))
          (not (array-ref scan.force-stack v))
          (= (array-ref scan.addr-words v) 0))
          (begin
            (set!
              (deref used)
              (bit-and
                (deref used)
                (bit-not (bit-and lone (reg-bit (array-ref regs v))))))
            (set! (array-ref regs v) reg-dead))
          (set! (array-ref da v) (no-addr)))))
    da))

;; The legacy slot of `v`'s lowest word, or -1.
(define (color-slot
  [color : (& (__tl_dyn-array i64))]
  [scan : (& ScanInfo)]
  [v : i64]) : i64
  (let
    [c : i64 (array-ref color v)]
    (cond
      ;; A vector or opmask has a slot of its own width past the colored ones.
      [(ty-v? (array-ref scan.var-tys v)) -1]
      [(not (grp? (array-ref scan.var-tys v))) (pick (< c color-pair) c -1)]
      [(>= c color-pair) (- c color-pair)]
      [else -1])))

;; Give the variables that live in the frame their legacy slots, less the ones
;; none of them uses; a higher slot is a lower address. Lone words come first,
;; nearest %rsp. One sweep places the rest, so pairs and objects stay whole.
;; Returns the next free offset.
(define (place-colored!
  [vars : i64]
  [scan : (& ScanInfo)]
  [color : (& (__tl_dyn-array i64))]
  [in-range : (& (__tl_dyn-array bool))]
  [regs : (& (__tl_dyn-array i64))]
  [slots : (&mut (__tl_dyn-array i64))]
  [done : (&mut (__tl_dyn-array bool))]) : i64
  (when (= (array-length color) 0) (return 0))
  (let
    [n : i64 0]
    [next : i64 0]
    (for [v (it.range 0 vars)]
      (let
        [c : i64 (color-slot color scan v)]
        (when (>= c n) (set! n (+ c 1)))
        (for [k (it.range 0 (array-ref scan.addr-words v))]
          (when
            (or (< c k) (!= (color-slot color scan (- v k)) (- c k)))
            (return 0)))))
    (let
      ;; 1 for a slot of lone words, 2 for one of a pair or object.
      [kind : (__tl_dyn-array i64) (__tl_make-array i64 n)]
      [off : (__tl_dyn-array i64) (__tl_make-array i64 n)]
      [homed : (__tl_dyn-array bool) (__tl_make-array bool vars)]
      (for [s (it.range 0 n)]
        (set! (array-ref kind s) 0))
      (for [v (it.range 0 vars)]
        (let
          [c : i64 (color-slot color scan v)]
          [pair? : bool (grp? (array-ref scan.var-tys v))]
          (set!
            (array-ref homed v)
            (and
              (>= c 0)
              (or (array-ref in-range v) (= (array-ref regs v) reg-spill))
              (not (array-ref done v))))
          (when
            (array-ref homed v)
            (if (or pair? (array-ref in-range v))
              (set! (array-ref kind c) 2)
              (when (= (array-ref kind c) 0) (set! (array-ref kind c) 1)))
            (when pair? (set! (array-ref kind (- c 1)) 2)))))
      (for [want (it.range 1 3)]
        (for [k (it.range 1 (+ n 1))]
          (when
            (= (array-ref kind (- n k)) want)
            (set! (array-ref off (- n k)) next)
            (+= next 8))))
      (for [v (it.range 0 vars)]
        (when
          (array-ref homed v)
          (set! (array-ref slots v) (array-ref off (color-slot color scan v)))
          (set! (array-ref done v) true)))
      next)))

(define (assign-local-slots!
  [vars : i64]
  [params : (& ir.CompilerIrParamSeq)]
  [seq : (& ir.CompilerIrBlockSeq)]
  [_in-reg-cnt : i64]
  [scan : (& ScanInfo)]
  [regs : (& (__tl_dyn-array i64))]
  [color : (& (__tl_dyn-array i64))]
  [slots : (&mut (__tl_dyn-array i64))]
  [dparam : (&mut (__tl_dyn-array i64))]
  [c-export? : bool]) : i64
  (let
    [done : (__tl_dyn-array bool) (__tl_make-array bool vars)]
    [cur-off : i64 0]
    (for [v (it.range 0 vars)]
      (set! (array-ref slots v) -1)
      (set! (array-ref dparam v) -1))
    (for [p (it.range 0 params.len)]
      (match (& (array-ref params.slots p))
        [(Param _ _ pid)
          (let
            [c0 : i64 (array-ref scan.ppos (* p 2))]
            [c1 : i64 (array-ref scan.ppos (+ (* p 2) 1))]
            [g? : bool (grp? (array-ref scan.var-tys pid))]
            (when
              (and
                (pos-is-stk? c0)
                (or
                  (not g?)
                  (and
                    (pos-is-stk? c1)
                    (= (pos-stk-idx c1) (+ (pos-stk-idx c0) 1))))
                (= (array-ref regs pid) reg-spill)
                (not (array-ref scan.force-stack pid))
                (not (array-ref scan.var-written pid))
                (not (and c-export? (= (array-ref scan.var-tys pid) 65))))
              (set! (array-ref dparam pid) (pos-stk-idx c0))
              (set! (array-ref done pid) true)))]))
    (let
      [in-range : (__tl_dyn-array bool) (__tl_make-array bool vars)]
      (for [v (it.range 0 vars)]
        (let
          [w : i64 (array-ref scan.addr-words v)]
          (when
            (> w 0)
            (for [k (it.range (+ (- v w) 1) (+ v 1))]
              (set! (array-ref in-range k) true)))))
      (when
        (any? [v (it.range 0 vars)]
          (and (>= (array-ref dparam v) 0) (grp? (array-ref scan.var-tys v))))
        (let
          [defs : (__tl_dyn-array i64) (count-var-defs vars params seq)]
          (for [bi (it.range 0 seq.len)]
            (match (& (array-ref seq.slots bi))
              [(Block _ ins)
                (for [i (it.range 0 ins.len)]
                  (match (& (array-ref ins.slots i))
                    [(Word dst (Var src) idx _)
                      (when
                        (and
                          (var-ok? dst vars)
                          (var-ok? src vars)
                          (= (array-ref defs dst) 1)
                          (= (array-ref regs dst) reg-spill)
                          (not (grp? (array-ref scan.var-tys dst)))
                          (not (array-ref scan.force-stack dst))
                          (not (array-ref in-range dst))
                          (< (array-ref dparam dst) 0)
                          (>= (array-ref dparam src) 0)
                          (grp? (array-ref scan.var-tys src))
                          (or (= idx 0) (= idx 1)))
                        (set!
                          (array-ref dparam dst)
                          (+ (array-ref dparam src) idx))
                        (set! (array-ref done dst) true))]
                    [_ unit]))]))))
      (set!
        cur-off
        (place-colored! vars scan color (& in-range) regs slots (&mut done)))
      (when
        (= cur-off 0)
        (set! cur-off (place-hot-spills! vars scan regs slots (&mut done))))
      (let
        [i : i64 0]
        (while (< i vars)
          (if (and (array-ref in-range i) (not (array-ref done i)))
            (let
              [lo : i64 i]
              [hi : i64 i]
              (while (and
                (< (+ hi 1) vars)
                (array-ref in-range (+ hi 1))
                (not (array-ref done (+ hi 1)))
                (not (grp? (array-ref scan.var-tys hi)))
                (not (grp? (array-ref scan.var-tys (+ hi 1)))))
                (+= hi 1))
              (let
                [w : i64 (+ (- hi lo) 1)]
                (for [k (it.range 0 w)]
                  (let
                    [vid : i64 (- hi k)]
                    (set! (array-ref slots vid) (+ cur-off (* k 8)))
                    (set! (array-ref done vid) true)))
                (+=
                  cur-off
                  (* w (pick (grp? (array-ref scan.var-tys lo)) 16 8)))
                (set! i (+ hi 1))))
            (+= i 1)))))
    (for [v (it.range 0 vars)]
      (when
        (and (not (array-ref done v)) (= (array-ref regs v) reg-spill))
        (set! (array-ref slots v) cur-off)
        (+= cur-off (home-bytes (array-ref scan.var-tys v)))))
    cur-off))

(define (emit-prologue-core!
  [b : (&mut mo.MirFnBuilder)]
  [win? : bool]
  [saved-regs : (& (Array i64 8))]
  [saved-cnt : i64]
  [saved-xmms : (& (Array i64 10))]
  [saved-xmm-cnt : i64]
  [xmm-save-off : i64]
  [gp-save-off : i64]
  [win-framed? : bool]
  [fp? : bool]
  [sub-bytes : i64]
  [has-calls? : bool]
  [linux-probe-limit : i64]) : unit
  (if win-framed?
    (begin
      (push-reg! b r-rbp)
      (rr! b r-rbp r-rsp))
    (for [ci (it.range 0 saved-cnt)]
      (push-reg! b (array-ref saved-regs ci))
      (when (and fp? (= ci 0)) (rr! b r-rbp r-rsp))))
  (cond
    [(<= sub-bytes 0) unit]
    [(and win? (>= sub-bytes 4096))
      (let
        [chk : i64 (mo.mir-fn-builder-intern-sym! b "__chkstk")]
        ;; The prologue's stack probe runs before the body writes a YMM
        ;; register: no upper-state duty.
        [vz? : bool b.vzeroupper?]
        (mov! b mo.mir-op-mov-ri 8 r-rax 0 0 sub-bytes)
        (set! b.vzeroupper? false)
        (br! b mo.mir-op-call-sym 0 chk)
        (set! b.vzeroupper? vz?)
        (alu! b mo.mir-op-alu-rr 8 mo.mir-alu-sub r-rsp r-rax 0))]
    [(and (not win?) (> sub-bytes linux-probe-limit))
      (let
        [tail : i64 (% sub-bytes 4096)]
        [pages : i64 (- sub-bytes tail)]
        [lblk : i64 b.block-starts.len]
        (mem! b mo.mir-op-lea-idx 8 r-r11 r-rsp no-reg 0 0 (- 0 pages))
        (mo.mir-fn-builder-begin-block! b)
        (rsp-sub-i! b 4096)
        (rsp-touch! b)
        (cmp! b mo.mir-op-cmp-rr 8 r-rsp r-r11 0)
        (br! b mo.mir-op-jcc 5 lblk)
        (mo.mir-fn-builder-begin-block! b)
        (when (> tail 0) (rsp-sub-i! b tail) (rsp-touch! b)))]
    [else (rsp-sub-i! b sub-bytes)])
  (for [xi (it.range 0 saved-xmm-cnt)]
    (mem!
      b
      mo.mir-op-store-xmm
      16
      no-reg
      r-rsp
      (array-ref saved-xmms xi)
      0
      0
      (+ xmm-save-off (* xi 16))))
  (when
    win-framed?
    (for [ci (it.range 0 saved-cnt)]
      (rsp-store-r! b (array-ref saved-regs ci) (+ gp-save-off (* ci 8)))))
  (when
    (and
      win?
      (or (> saved-cnt 0) (> saved-xmm-cnt 0) (> sub-bytes 0) has-calls?))
    (mo.mir-fn-builder-set-seh!
      b
      (pick win-framed? 1 saved-cnt)
      sub-bytes
      b.instrs.len)))

(define (emit-prologue!
  [b : (&mut mo.MirFnBuilder)]
  [win? : bool]
  [saved-regs : (& (Array i64 8))]
  [saved-cnt : i64]
  [fp? : bool]
  [sub-bytes : i64]
  [has-calls? : bool]) : unit
  (let
    [no-xmms : (Array i64 10) (make-array i64 10)]
    (emit-prologue-core!
      b
      win?
      saved-regs
      saved-cnt
      (& no-xmms)
      0
      0
      0
      false
      fp?
      sub-bytes
      has-calls?
      4096)))

;; The prologue, then the parameters in `refs` from where the caller put them
;; to their homes.
(define (emit-frame!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& LeafCtx)]
  [tp : bs.CompilerBackendTargetPolicy]
  [st : bs.CompilerBackendState]
  [pi : bs.CompilerBackendProgramIndex]
  [globals : (& ir.CompilerIrGlobalSeq)]
  [emit-entry : bool]
  [crt-entry : bool]
  [params : (& ir.CompilerIrParamSeq)]
  [ppos : (& (__tl_dyn-array i64))]
  [refs : (& (__tl_dyn-array bool))]
  [chain? : bool]
  [wrapped? : bool]) : i64
  (emit-prologue-core!
    b
    ctx.win?
    (& ctx.saved-regs)
    ctx.saved-cnt
    (& ctx.saved-xmms)
    ctx.saved-xmm-cnt
    ctx.xmm-save-off
    ctx.gp-save-off
    ctx.win-framed?
    chain?
    ctx.sub-bytes
    ctx.calls?
    (pick ctx.crypto? 32768 4096))
  (when
    ctx.anchor?
    (lea-addr! b r-rbp (MirAddr true false r-rsp no-reg 0 frame-anchor))
    (when
      (and ctx.win? (>= b.seh-push-count 0))
      (mo.mir-fn-builder-set-seh! b ctx.saved-cnt ctx.sub-bytes b.instrs.len)))
  (when
    ctx.main?
    (emit-main-prologue-body! b ctx.bases tp st pi globals emit-entry crt-entry))
  (let
    [es : i64 b.instrs.len]
    [in-base : i64
      (if ctx.win-framed?
        (+ 16 ctx.sub-bytes)
        (+ (+ 8 (* ctx.saved-cnt 8)) ctx.sub-bytes))]
    (if (emit-entry-moves-emerg!
      b
      tp.abi
      params
      refs
      (& ctx.regs)
      (& ctx.slots)
      (& ctx.regs1)
      (& ctx.tys)
      ppos
      in-base
      (pick wrapped? ctx.used 0)
      ctx.emerg-off
      ctx.c-export?)
      es
      -1)))

(define (zero-store-ok? [ins : mo.MirInstr]) : bool
  (and
    (= (cast ins.op : i64) mo.mir-op-store-i)
    (= (cast ins.dst : i64) mo.mir-no-reg)
    (!= (cast ins.src1 : i64) mo.mir-rip-reg)
    (if (!= (cast ins.flags : i64) 0)
      (= (mo.mir-unpack-imm ins.imm (cast ins.width : i64)) 0)
      (= ins.imm 0))))

(define (zero-tail-count [bytes : i64]) : i64
  (let
    [n8 : i64 (/ bytes 8)]
    [r8 : i64 (% bytes 8)]
    [n4 : i64 (/ r8 4)]
    [r4 : i64 (% r8 4)]
    (+ n8 (+ n4 (+ (/ r4 2) (% r4 2))))))

(define (emit-zero-tail!
  [slots : (&mut (__tl_dyn-array mo.MirInstr))]
  [wp : i64]
  [base : i64]
  [off : i64]
  [rem : i64]) : i64
  (let
    [p : i64 wp]
    [cur : i64 off]
    [left : i64 rem]
    (while (> left 0)
      (let
        [w : i64
          (cond [(>= left 8) 8] [(>= left 4) 4] [(>= left 2) 2] [else 1])]
        (set!
          (array-ref slots p)
          (mk-ins
            mo.mir-op-store-i
            w
            no-reg
            base
            0
            (pick (= cur 0) 0 1)
            (if (= cur 0)
              0
              (mo.mir-pack-disp-imm cur 0))))
        (+= p 1)
        (+= cur w)
        (-= left w)))
    p))

(define (spill-load? [ld : mo.MirInstr]) : bool
  (and
    (= (cast ld.op : i64) mo.mir-op-load)
    (= (cast ld.width : i64) 8)
    (= (cast ld.src1 : i64) r-rsp)
    (= (cast ld.src2 : i64) no-reg)
    (< (cast ld.dst : i64) 16)))

;; The register spill load `ld` reads its slot from when `h` stored it there
;; or loaded it from there, else -1.
(define (slot-holder [h : mo.MirInstr] [ld : mo.MirInstr]) : i64
  (cond
    [(!= h.imm ld.imm) -1]
    [(spill-load? h) (cast h.dst : i64)]
    [(and
        (= (cast h.op : i64) mo.mir-op-store-r)
        (= (cast h.width : i64) 8)
        (= (cast h.src1 : i64) r-rsp)
        (= (cast h.dst : i64) no-reg)
        (< (cast h.src2 : i64) 16))
      (cast h.src2 : i64)]
    [else -1]))

(define (find-const-reg [kmask : i64] [kval : (& (Array i64 16))] [imm : i64]) : i64
  (for [r (it.range 0 16)]
    (when (= (shr kmask r) 0) (break))
    (when
      (and (!= (bit-and kmask (shl 1 r)) 0) (= (array-ref kval r) imm))
      (return r)))
  -1)

;; What `reg-dead-in-blk?` and the reload scan look past: loads, moves and
;; arithmetic into registers. A choice, not an effect: more would change code.
(define (plain-op? [op : i64]) : bool
  (or
    (= op mo.mir-op-mov-rr)
    (= op mo.mir-op-mov-ri)
    (= op mo.mir-op-load)
    (= op mo.mir-op-load-sym)
    (= op mo.mir-op-lea-sym)
    (= op mo.mir-op-lea-idx)
    (= op mo.mir-op-alu-rr)
    (= op mo.mir-op-alu-ri)
    (= op mo.mir-op-alu-rm)
    (= op mo.mir-op-alu-rm-sym)
    (= op mo.mir-op-imul-rr)
    (= op mo.mir-op-imul-rm-sym)
    (= op mo.mir-op-shift-imm)
    (= op mo.mir-op-muldiv)))

;; True when register `s` is unconditionally overwritten in `b.instrs[from..end)`
;; before any instruction reads it.
(define (reg-dead-in-blk?
  [b : (& mo.MirFnBuilder)]
  [from : i64]
  [end : i64]
  [s : i64]) : bool
  (for [j (it.range from end)]
    (let
      [ins (& (array-ref b.instrs.slots j))]
      (when
        (or
          (not (plain-op? (cast ins.op : i64)))
          (!= (bit-and (fx.mir-instr-reads ins) (shl 1 s)) 0))
        (return false))
      (when (!= (bit-and (fx.mir-instr-writes ins) (shl 1 s)) 0) (return true))))
  false)

;; When a 64-bit `mov s, d` kills `s` inside the block, rename `s` to `d` in
;; the short straight-line def-use chain just above it so the copy vanishes.
(define (rename-dead-copies! [b : (&mut mo.MirFnBuilder)] [start : i64]) : unit
  (let
    [end : i64 b.instrs.len]
    (for [i (it.range (+ start 1) end)]
      (let
        [cp : mo.MirInstr (array-ref b.instrs.slots i)]
        [s : i64 (cast cp.src1 : i64)]
        [d : i64 (cast cp.dst : i64)]
        (when
          (and
            (= (cast cp.op : i64) mo.mir-op-mov-rr)
            (= (cast cp.width : i64) 8)
            (!= s d)
            (< s 16)
            (< d 16)
            (!= s r-rsp)
            (!= d r-rsp)
            (reg-dead-in-blk? (& (deref b)) (+ i 1) end s))
          (let
            [lo : i64 (pick (> (- i 4) start) (- i 4) start)]
            [k : i64 (- i 1)]
            [def : i64 -1]
            (while (>= k lo)
              (let
                [ins : mo.MirInstr (array-ref b.instrs.slots k)]
                [op : i64 (cast ins.op : i64)]
                [w : i64 (cast ins.width : i64)]
                [id : i64 (cast ins.dst : i64)]
                [s1 : i64 (cast ins.src1 : i64)]
                [s2 : i64 (cast ins.src2 : i64)]
                (when
                  (and (= op mo.mir-op-mov-rr) (= w 8) (= id s1))
                  (-= k 1)
                  (continue))
                (when (or (= id d) (= s1 d) (= s2 d)) (break))
                (cond
                  [(and
                    (= id s)
                    (or
                      (= op mo.mir-op-lea-idx)
                      (= op mo.mir-op-lea-sym)
                      ;; A narrower load writes all of `s` too, but renaming it
                      ;; would change code.
                      (and
                        (>= w 4)
                        (or
                          (= op mo.mir-op-load)
                          (= op mo.mir-op-mov-rr)
                          (= op mo.mir-op-mov-ri)
                          (= op mo.mir-op-load-sym)))))
                    (set! def k)
                    (break)]
                  [(and
                      (= id s)
                      (= w 8)
                      (!= s1 s)
                      (!= s2 s)
                      (or
                        (= op mo.mir-op-alu-rm)
                        (= op mo.mir-op-alu-rm-sym)
                        (= op mo.mir-op-alu-rr)
                        (= op mo.mir-op-imul-rr)
                        (= op mo.mir-op-imul-rm-sym)
                        (= op mo.mir-op-alu-ri)))
                    (-= k 1)]
                  [else (break)])))
            (when
              (>= def 0)
              (for [m (it.range def i)]
                (let
                  [ins : mo.MirInstr (array-ref b.instrs.slots m)]
                  (when
                    (and
                      (= (cast ins.dst : i64) s)
                      (not
                        (and
                          (= (cast ins.op : i64) mo.mir-op-mov-rr)
                          (= (cast ins.width : i64) 8)
                          (= (cast ins.src1 : i64) s))))
                    (set! ins.dst (cast d : u8))
                    (set! (array-ref b.instrs.slots m) ins))))
              (set!
                (array-ref b.instrs.slots i)
                (mk-ins mo.mir-op-mov-rr 8 d d 0 0 0)))))))))

(define (jcc-at? [b : (& mo.MirFnBuilder)] [i : i64]) : bool
  (let
    [ins : mo.MirInstr (array-ref b.instrs.slots i)]
    [op : i64 (cast ins.op : i64)]
    (or
      (= op mo.mir-op-jcc)
      (and
        (= op mo.mir-op-jcc-local)
        (< (cast ins.cc : i64) mo.mir-cc-jmp-local)))))

(define (reg-compare? [op : i64]) : bool
  (or
    (= op mo.mir-op-cmp-rr)
    (= op mo.mir-op-cmp-ri)
    (= op mo.mir-op-test-rr)
    (= op mo.mir-op-test-ri)))

;; Fold forwarded `mov d, r` into a following memory use when `d` is dead/overwritten;
;; returns `d` (self-move to drop) if folded, else `r`.
(define (fold-addr-use!
  [b : (&mut mo.MirFnBuilder)]
  [at : i64]
  [d : i64]
  [r : i64]) : i64
  (when (or (>= at b.instrs.len) (= d r) (= d r-rsp) (= r r-rsp)) (return r))
  (let
    [nxt : mo.MirInstr (array-ref b.instrs.slots at)]
    [op : i64 (cast nxt.op : i64)]
    [s1 : i64 (cast nxt.src1 : i64)]
    [s2 : i64 (cast nxt.src2 : i64)]
    [nd : i64 (cast nxt.dst : i64)]
    (when
      (and
        (or
          (= op mo.mir-op-load)
          (= op mo.mir-op-lea-idx)
          (and (= op mo.mir-op-alu-rm) (!= nd d)))
        (or (= s1 d) (= s2 d))
        (or
          (and (!= op mo.mir-op-alu-rm) (= nd d))
          (reg-dead-in-blk? (& (deref b)) (+ at 1) b.instrs.len d)))
      (when (= s1 d) (set! nxt.src1 (cast r : u8)))
      (when (= s2 d) (set! nxt.src2 (cast r : u8)))
      (set! (array-ref b.instrs.slots at) nxt)
      (return d))
    r))

;; An adjacent movl d,d discards the sign bits of a dword read. Use the
;; zero-extending form at the read and let z32 drop redundant self-moves.
(define (fold-dword-extension!
  [ins : (&mut mo.MirInstr)]
  [next : (& mo.MirInstr)]) : bool
  (let
    [d : i64 (cast ins.dst : i64)]
    [op : i64 (cast ins.op : i64)]
    [s : i64 (cast ins.src1 : i64)]
    [idx : i64 (cast ins.src2 : i64)]
    (unless
      (and
        (< d 16)
        (!= d r-rsp)
        (= (cast next.op : i64) mo.mir-op-mov-rr)
        (= next.width 4)
        (= next.dst ins.dst)
        (= next.src1 ins.dst))
      (return false))
    (cond
      [(and (= op mo.mir-op-mov-sx) (< s 16))
        (set! ins.op (cast mo.mir-op-mov-rr : u8))]
      [(and
          (= ins.flags 1)
          (or
            (= op mo.mir-op-load-sym)
            (and
              (= op mo.mir-op-load)
              (< s 16)
              (or
                (= idx no-reg)
                (and (< idx 16) (!= idx r-rsp) (< ins.scale 4))))))
        (set! ins.flags 0)]
      [else (return false)])
    true))

;; The volatile vector register to zero 16 bytes at a time with, or -1: no home of
;; `used`, and not used by the block, now in [start, wp) and [i, len).
(define (zero-xmm
  [b : (& mo.MirFnBuilder)]
  [start : i64]
  [wp : i64]
  [i : i64]
  [used : i64]
  [win? : bool]) : i64
  (let
    [busy : i64 used]
    (for [k (it.range start b.instrs.len)]
      (when
        (or (< k wp) (>= k i))
        (set!
          busy
          (bit-or
            busy
            (shr (fx.mir-instr-uses (& (array-ref b.instrs.slots k))) 16)))))
    (for [x (array (cast 4 : i64) 5 6 7 8 9 10 11 12 13 14 15 0 1 2 3)]
      (when
        (and (= (bit-and busy (shl 1 x)) 0) (not (and win? (> x 5))))
        (return x)))
    -1))

(define (compact-block-xmm!
  [b : (&mut mo.MirFnBuilder)]
  [start : i64]
  [scan-start : i64]
  [used-xmm : i64]
  [win? : bool]
  [tails : (&mut TailEnds)]) : unit
  ;; A spill reload of a slot a register still holds, having stored it there
  ;; or loaded it from there with only loads and register arithmetic since, is
  ;; that register: a copy, or nothing when it lands back in it (dropped below).
  ;; %rsp holds still in between. When the next load overwrote the holder
  ;; through it, the slot is reloaded once into this reload's register instead,
  ;; if nothing in between touches that register.
  (for [i (it.range start b.instrs.len)]
    (let
      [ld : mo.MirInstr (array-ref b.instrs.slots i)]
      [d : i64 (cast ld.dst : i64)]
      [wr : i64 (shl 1 r-rsp)]
      [used : i64 0]
      [p : i64 (- i 1)]
      (while (and (spill-load? ld) (>= p scan-start) (> p (- i 64)))
        (let
          [h : mo.MirInstr (array-ref b.instrs.slots p)]
          [r : i64 (slot-holder h ld)]
          [op : i64 (cast h.op : i64)]
          [c : mo.MirInstr (array-ref b.instrs.slots (+ p 1))]
          (when
            (and (>= r 0) (= (bit-and wr (shl 1 r)) 0))
            (set!
              (array-ref b.instrs.slots i)
              (mk-ins mo.mir-op-mov-rr 8 d (fold-addr-use! b (+ i 1) d r) 0 0 0))
            (break))
          (when
            (and
              (>= p start)
              (< (+ p 1) i)
              (>= r 0)
              (spill-load? h)
              (= (cast c.op : i64) mo.mir-op-load)
              (= (cast c.dst : i64) r)
              (= (cast c.src1 : i64) r)
              (!= (cast c.src2 : i64) r)
              (!= (cast c.src2 : i64) d)
              (= (bit-and used (shl 1 d)) 0))
            (set! h.dst ld.dst)
            (set! c.src1 ld.dst)
            (set! (array-ref b.instrs.slots p) h)
            (set! (array-ref b.instrs.slots (+ p 1)) c)
            (set!
              (array-ref b.instrs.slots i)
              (mk-ins mo.mir-op-mov-rr 8 d d 0 0 0))
            (break))
          (cond
            [(and
                (or (= op mo.mir-op-store-r) (= op mo.mir-op-store-i))
                (= (cast h.src1 : i64) r-rsp)
                (= (cast h.dst : i64) no-reg))
              (let
                [hdisp : i64 (mo.mir-instr-disp h)]
                [hw : i64 (cast h.width : i64)]
                (unless
                  (or (>= hdisp (+ ld.imm 8)) (<= (+ hdisp hw) ld.imm))
                  (break))
                (set! used (bit-or used (fx.mir-instr-uses (& h))))
                (-= p 1))]
            [(or
              (plain-op? op)
              (reg-compare? op)
              (= op mo.mir-op-cmp-mr)
              (= op mo.mir-op-cmp-mi)
              (= op mo.mir-op-test-mi)
              (= op mo.mir-op-mov-zx)
              (= op mo.mir-op-mov-sx)
              (= op mo.mir-op-setcc)
              (= op mo.mir-op-imul-ri)
              (= op mo.mir-op-inc)
              (= op mo.mir-op-dec)
              (= op mo.mir-op-neg)
              (= op mo.mir-op-not))
              (let
                [writes : i64 (fx.mir-instr-writes (& h))]
                (when (!= (bit-and writes (shl 1 r-rsp)) 0) (break))
                (set! wr (bit-or wr writes))
                (set!
                  used
                  (bit-or used (bit-or writes (fx.mir-instr-reads (& h)))))
                ;; A field `h` ignores is 0, and counts as %rax: without that a
                ;; few more reloads would go, so code would change.
                (when
                  (or
                    (= (cast h.src1 : i64) r-rax)
                    (= (cast h.src2 : i64) r-rax)
                    (and (= (cast h.dst : i64) r-rax) (not (reg-compare? op))))
                  (set! used (bit-or used (shl 1 r-rax)))))
              (-= p 1)]
            [else (break)])))))
  (rename-dead-copies! b start)
  (let
    [end : i64 b.instrs.len]
    [wp : i64 start]
    [z32 : i64 0]
    [s32 : i64 0]
    [kmask : i64 0]
    [kval : (Array i64 16) (make-array i64 16)]
    ;; The two registers the last kept 64-bit copy made equal, while both
    ;; still are: a copy between them again is dropped.
    [same : i64 0]
    [lc : i64 (mo.mir-fn-builder-loc-cursor b start)]
    [remap? : bool (< lc b.locs.len)]
    (for [i (it.range start end)]
      (when remap? (set! lc (mo.mir-fn-builder-remap-locs! b lc i wp)))
      (let
        [ins : mo.MirInstr (array-ref b.instrs.slots i)]
        [w : i64 (cast ins.width : i64)]
        [folded? : bool
          (and
            (= w 4)
            (< (+ i 1) end)
            (fold-dword-extension!
              (&mut ins)
              (& (array-ref b.instrs.slots (+ i 1)))))]
        [op : i64 (cast ins.op : i64)]
        [d : i64 (cast ins.dst : i64)]
        [s1 : i64 (cast ins.src1 : i64)]
        [copy? : bool (and (= op mo.mir-op-mov-rr) (= w 8))]
        [pair : i64
          (if copy?
            (bit-or (shl 1 d) (shl 1 s1))
            -1)]
        ;; A `test` of a register known to hold 0 or 1 that takes the `je` or
        ;; `jne` after it: that becomes a `jmp`, and what follows is dead.
        [kn? : bool
          (and
            (= op mo.mir-op-test-rr)
            (< s1 16)
            (= s1 (cast ins.src2 : i64))
            (!= (bit-and kmask (shl 1 s1)) 0)
            (< (+ i 1) end)
            (= (cast (array-ref b.instrs.slots (+ i 1)).op : i64) mo.mir-op-jcc)
            (let
              [cc : i64 (cast (array-ref b.instrs.slots (+ i 1)).cc : i64)]
              (and (or (= cc 4) (= cc 5)) (= (array-ref kval s1) (- cc 4)))))]
        [drop : bool
          (or
            kn?
            (and copy? (or (= d s1) (= pair same)))
            (and
              (= op mo.mir-op-mov-rr)
              (= w 4)
              (= d s1)
              (< d 16)
              (!= (bit-and z32 (shl 1 d)) 0))
            (and
              (= op mo.mir-op-mov-sx)
              (= w 4)
              (= d s1)
              (< d 16)
              (!= (bit-and s32 (shl 1 d)) 0))
            (and (= op mo.mir-op-mov-zx) (> wp start) (ins=? b i (- wp 1)))
            (and
              (= op mo.mir-op-fp)
              (= (cast ins.cc : i64) mo.mir-fp-mov)
              (= d s1))
            (and
              (= op mo.mir-op-mov-ri)
              (< d 16)
              (!= (bit-and kmask (shl 1 d)) 0)
              (= (array-ref kval d) ins.imm)))]
        [ksrc : i64
          (if (and
            (not drop)
            (= op mo.mir-op-mov-ri)
            (< d 16)
            (!= d r-rsp)
            (or (< ins.imm (- 0 2147483648)) (> ins.imm 0xffffffff)))
            (find-const-reg kmask (& kval) ins.imm)
            -1)]
        (when
          kn?
          (set!
            (array-ref b.instrs.slots (+ i 1))
            (mk-ins
              mo.mir-op-jmp
              0
              0
              0
              0
              0
              (array-ref b.instrs.slots (+ i 1)).imm)))
        (unless
          drop
          (when
            (>= ksrc 0)
            (set! ins (mk-ins mo.mir-op-mov-rr 8 d ksrc 0 0 0))
            (set! op mo.mir-op-mov-rr)
            (set! w 8)
            (set! s1 ksrc))
          (when
            (or (!= wp i) folded? (>= ksrc 0))
            (set! (array-ref b.instrs.slots wp) ins))
          (+= wp 1)
          (let
            [writes : i64 (bit-and (fx.mir-instr-writes (& ins)) 0xffff)]
            [reset? : bool
              (or
                (>= op mo.mir-op-count)
                (!= (bit-and const-reset-ops (shl 1 op)) 0))]
            ;; A multiply or divide keeps the constants it does not overwrite.
            (when
              reset?
              (set!
                kmask
                (pick
                  (= op mo.mir-op-muldiv)
                  (bit-and kmask (bit-not writes))
                  0)))
            (set!
              same
              (cond
                [copy? pair]
                [(or reset? (!= (bit-and same writes) 0)) 0]
                [else same]))
            (if (or
              (= op mo.mir-op-local)
              (= op mo.mir-op-label)
              (= op mo.mir-op-blk-label)
              (= op mo.mir-op-call-sym)
              (= op mo.mir-op-call-helper)
              (= op mo.mir-op-call-r)
              (= op mo.mir-op-call-m))
              (begin
                (set! z32 0)
                (set! s32 0))
              ;; Of what is left, all that adds a fact writes `dst` alone.
              (when
                (!= writes 0)
                (let
                  [bit : i64 writes]
                  [nb : i64 (bit-not bit)]
                  [prev-k : i64 kmask]
                  (set! z32 (bit-and z32 nb))
                  (set! s32 (bit-and s32 nb))
                  (set! kmask (bit-and kmask nb))
                  (cond
                    [(and (= op mo.mir-op-mov-rr) (= w 8))
                      (when
                        (!= (bit-and z32 (shl 1 s1)) 0)
                        (set! z32 (bit-or z32 bit)))
                      (when
                        (!= (bit-and s32 (shl 1 s1)) 0)
                        (set! s32 (bit-or s32 bit)))
                      (when
                        (and
                          (< s1 16)
                          (!= d r-rsp)
                          (!= (bit-and prev-k (shl 1 s1)) 0))
                        (set! kmask (bit-or kmask bit))
                        (set! (array-ref kval d) (array-ref kval s1)))]
                    ;; Masked below bit 31: both extensions of the low half.
                    [(and
                      (= op mo.mir-op-alu-ri)
                      (= (cast ins.cc : i64) mo.mir-alu-and)
                      (>= w 4)
                      (>= ins.imm 0)
                      (<= ins.imm 0x7fffffff))
                      (set! z32 (bit-or z32 bit))
                      (set! s32 (bit-or s32 bit))]
                    [(or
                        (and (= op mo.mir-op-mov-rr) (= w 4))
                        (= op mo.mir-op-mov-zx)
                        (and
                          (or (= op mo.mir-op-load) (= op mo.mir-op-load-sym))
                          (= (cast ins.flags : i64) 0)
                          (<= w 4))
                        (and
                          (= op mo.mir-op-fp)
                          (= (cast ins.cc : i64) mo.mir-fp-x2g)
                          (= w 4))
                        (and
                          (or
                            (= op mo.mir-op-alu-rr)
                            (= op mo.mir-op-alu-ri)
                            (= op mo.mir-op-alu-rm)
                            (= op mo.mir-op-alu-rm-sym)
                            (= op mo.mir-op-imul-rr)
                            (= op mo.mir-op-imul-ri)
                            (= op mo.mir-op-shift-imm)
                            (= op mo.mir-op-shift-cl)
                            (= op mo.mir-op-inc)
                            (= op mo.mir-op-dec)
                            (= op mo.mir-op-lea-idx))
                          (= w 4)))
                      (set! z32 (bit-or z32 bit))]
                    [(or
                        (= op mo.mir-op-mov-sx)
                        (and
                          (or (= op mo.mir-op-load) (= op mo.mir-op-load-sym))
                          (!= (cast ins.flags : i64) 0)
                          (<= w 4)))
                      (set! s32 (bit-or s32 bit))]
                    [(= op mo.mir-op-mov-ri)
                      (when
                        (!= d r-rsp)
                        (set! kmask (bit-or kmask bit))
                        (set! (array-ref kval d) ins.imm))
                      (when
                        (and (>= ins.imm 0) (<= ins.imm 0xffffffff))
                        (set! z32 (bit-or z32 bit)))
                      (when (imm32? ins.imm) (set! s32 (bit-or s32 bit)))]
                    [else unit]))))))))
    (when remap? (set! lc (mo.mir-fn-builder-remap-locs! b lc end wp)))
    (set! b.instrs.len wp))
  (let
    [end : i64 b.instrs.len]
    [wp : i64 start]
    [i : i64 start]
    [xmm-zero? : bool false]
    ;; `zero-xmm` of the block once a run of zero stores needs it, before: -2.
    [zxmm : i64 -2]
    [lc : i64 (mo.mir-fn-builder-loc-cursor b start)]
    [remap? : bool (< lc b.locs.len)]
    (while (< i end)
      (when remap? (set! lc (mo.mir-fn-builder-remap-locs! b lc i wp)))
      (let
        [ins : mo.MirInstr (array-ref b.instrs.slots i)]
        (if (zero-store-ok? ins)
          (let
            [base : i64 (cast ins.src1 : i64)]
            [sdisp : i64 (mo.mir-instr-disp ins)]
            [edisp : i64 (+ sdisp (cast ins.width : i64))]
            [j : i64 (+ i 1)]
            (while (< j end)
              (let
                [nxt : mo.MirInstr (array-ref b.instrs.slots j)]
                (if (and
                  (zero-store-ok? nxt)
                  (= (cast nxt.src1 : i64) base)
                  (= (mo.mir-instr-disp nxt) edisp))
                  (begin
                    (+= edisp (cast nxt.width : i64))
                    (+= j 1))
                  (break))))
            (let
              [orig : i64 (- j i)]
              [bytes : i64 (- edisp sdisp)]
              [gp-cost : i64 (zero-tail-count bytes)]
              [n16 : i64 (/ bytes 16)]
              [_ : unit
                (when
                  (and (= zxmm -2) (>= n16 1))
                  (set! zxmm (zero-xmm (& (deref b)) start wp i used-xmm win?)))]
              [xmm-cost : i64
                (if (and (>= zxmm 0) (>= n16 1))
                  (+
                    (pick xmm-zero? 0 1)
                    (+ n16 (zero-tail-count (% bytes 16))))
                  orig)]
              (cond
                ;; At the same count %xmm stores are the shorter ones.
                [(and
                  (>= zxmm 0)
                  (>= n16 1)
                  (<= xmm-cost orig)
                  (<= xmm-cost gp-cost))
                  (unless
                    xmm-zero?
                    (set!
                      (array-ref b.instrs.slots wp)
                      (mk-ins mo.mir-op-xorps-zero 16 zxmm 0 0 0 0))
                    (+= wp 1)
                    (set! xmm-zero? true))
                  (let
                    [cur : i64 sdisp]
                    (for [_ (it.range 0 n16)]
                      (set!
                        (array-ref b.instrs.slots wp)
                        (mk-ins mo.mir-op-store-xmm 16 no-reg base zxmm 0 cur))
                      (+= wp 1)
                      (+= cur 16))
                    (set!
                      wp
                      (emit-zero-tail!
                        (&mut b.instrs.slots)
                        wp
                        base
                        cur
                        (% bytes 16))))]
                [(< gp-cost orig)
                  (set!
                    wp
                    (emit-zero-tail! (&mut b.instrs.slots) wp base sdisp bytes))]
                [else
                  (for [k (it.range i j)]
                    (when
                      (!= wp k)
                      (set!
                        (array-ref b.instrs.slots wp)
                        (array-ref b.instrs.slots k)))
                    (+= wp 1))])
              (set! i j)))
          (begin
            (when
              (let
                [op : i64 (cast ins.op : i64)]
                (or
                  (= op mo.mir-op-call-sym)
                  (= op mo.mir-op-call-r)
                  (= op mo.mir-op-call-m)
                  (= op mo.mir-op-sys)))
              (set! xmm-zero? false))
            (when
              (or
                (= (cast ins.op : i64) mo.mir-op-ret)
                (= (cast ins.op : i64) mo.mir-op-jmp-sym))
              (tail_ends.push-ref! (&mut tails.at) wp)
              (tail_ends.push-ref! (&mut tails.lo) start))
            (when (!= wp i) (set! (array-ref b.instrs.slots wp) ins))
            (+= wp 1)
            (+= i 1)))))
    (when remap? (set! lc (mo.mir-fn-builder-remap-locs! b lc end wp)))
    (set! b.instrs.len wp)))

;; Linux: a callee-saved register the body never names (an unused scratch)
;; needs no push/pop; its 8 bytes fold into the existing rsp adjustment, so
;; slot and incoming-argument offsets and call alignment are unchanged.
;; Without that adjustment the saves themselves align %rsp: an odd number goes
;; only if nothing is called but `tl_oob_abort`, which takes any alignment, and
;; none if the function reads arguments behind them. A located abort realigns
;; in `tl_abort_lookup`. With no other call and nothing addressed off %rsp, the
;; adjustment goes too.
(define (abort-call? [sym : (& str)]) : bool
  (or
    (str.eq sym "tl_oob_abort")
    (str.is-string-prefix-at sym ".L_tl_abort_" 0)
    (str.is-string-prefix-at sym "tl_abort_thunk." 0)))

(define (saves? [ins : (& mo.MirInstr)]) : bool
  (or
    (= (cast ins.op : i64) mo.mir-op-push-r)
    (= (cast ins.op : i64) mo.mir-op-pop-r)))

;; On Win64 (where SEH unwind codes pin `ctx.saved-regs`), if `%rbx` is already
;; saved and completely unused in the body while `%r12` is used, rewrite body
;; uses of `%r12` to low register `%rbx` (avoiding REX.B/SIB on base/32b ops).
(define (prefer-idle-saved-rbx!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (& LeafCtx)]) : unit
  (let
    [has-rbx? : bool false]
    [has-r12? : bool false]
    (for [ci (it.range 0 ctx.saved-cnt)]
      (let
        [r : i64 (array-ref ctx.saved-regs ci)]
        (when (= r abi.compiler-reg-id-rbx) (set! has-rbx? true))
        (when (= r abi.compiler-reg-id-r12) (set! has-r12? true))))
    (unless (and has-rbx? has-r12?) (return unit))
    (let
      [n : i64 b.instrs.len]
      [rbx : i64 (shl 1 abi.compiler-reg-id-rbx)]
      [r12 : i64 (shl 1 abi.compiler-reg-id-r12)]
      [used : i64 0]
      (for [i (it.range 0 n)]
        (let
          [ins (& (array-ref b.instrs.slots i))]
          (when (= (cast ins.op : i64) mo.mir-op-sys) (return unit))
          (unless
            (saves? ins)
            (set! used (bit-or used (fx.mir-instr-uses ins)))
            (when (!= (bit-and used rbx) 0) (return unit)))))
      (when (= (bit-and used r12) 0) (return unit))
      (for [i (it.range 0 n)]
        (let
          [ins : mo.MirInstr (array-ref b.instrs.slots i)]
          (unless
            (saves? (& ins))
            (when
              (and
                (= (cast ins.dst : i64) abi.compiler-reg-id-r12)
                (fx.mir-field-gp? (& ins) 2))
              (set!
                (array-ref b.instrs.slots i).dst
                (cast abi.compiler-reg-id-rbx : u8)))
            (when
              (and
                (= (cast ins.src1 : i64) abi.compiler-reg-id-r12)
                (fx.mir-field-gp? (& ins) 1))
              (set!
                (array-ref b.instrs.slots i).src1
                (cast abi.compiler-reg-id-rbx : u8)))
            (when
              (and
                (= (cast ins.src2 : i64) abi.compiler-reg-id-r12)
                (fx.mir-field-gp? (& ins) 0))
              (set!
                (array-ref b.instrs.slots i).src2
                (cast abi.compiler-reg-id-rbx : u8)))))))))

(define (drop-idle-saves! [b : (&mut mo.MirFnBuilder)] [ctx : (& LeafCtx)]) : unit
  (when ctx.win? (prefer-idle-saved-rbx! b ctx) (return unit))
  (when
    (or
      (fp? ctx)
      (and (= ctx.sub-bytes 0) (> ctx.in-stack-args 0))
      (> (+ ctx.sub-bytes 64) 4096))
    (return unit))
  (let
    [n : i64 b.instrs.len]
    [drop : i64 0]
    [extra : i64 0]
    [calls? : bool false]
    [frame? : bool false]
    (for [ci (it.range 0 ctx.saved-cnt)]
      (set! drop (bit-or drop (shl 1 (array-ref ctx.saved-regs ci)))))
    (for [i (it.range 0 n)]
      (let
        [ins : mo.MirInstr (array-ref b.instrs.slots i)]
        [op : i64 (cast ins.op : i64)]
        (when
          (and (!= drop 0) (not (saves? (& ins))))
          (set! drop (bit-and drop (bit-not (fx.mir-instr-uses (& ins))))))
        (when
          (and (= (cast ins.src1 : i64) r-rsp) (fx.mir-instr-mem? (& ins)))
          (set! frame? true))
        (when
          (or
            (= op mo.mir-op-call-r)
            (= op mo.mir-op-call-m)
            (and
              (= op mo.mir-op-call-sym)
              (not (abort-call? (& (array-ref b.syms.slots ins.imm))))))
          (set! calls? true))))
    (for [ci (it.range 0 ctx.saved-cnt)]
      (when
        (!= (bit-and drop (shl 1 (array-ref ctx.saved-regs ci))) 0)
        (+= extra 8)))
    (when
      (or
        (and (= drop 0) (or calls? frame? (= ctx.sub-bytes 0)))
        (and (= ctx.sub-bytes 0) calls? (!= (bit-and extra 8) 0)))
      (return unit))
    (let
      [wp : i64 0]
      [bi : i64 0]
      (for [i (it.range 0 n)]
        (while (and
          (< bi b.block-starts.len)
          (= (array-ref b.block-starts.slots bi) i))
          (set! (array-ref b.block-starts.slots bi) wp)
          (+= bi 1))
        (let
          [ins : mo.MirInstr (array-ref b.instrs.slots i)]
          [op : i64 (cast ins.op : i64)]
          [adj? : bool
            (and
              (= op mo.mir-op-alu-ri)
              (= (cast ins.dst : i64) r-rsp)
              (= ins.imm ctx.sub-bytes))]
          (unless
            (or
              (and (not calls?) (not frame?) adj?)
              (and
                (or (= op mo.mir-op-push-r) (= op mo.mir-op-pop-r))
                (!=
                  (bit-and
                    drop
                    (shl
                      1
                      (if (= op mo.mir-op-push-r)
                        (cast ins.src1 : i64)
                        (cast ins.dst : i64))))
                  0)))
            (set!
              (array-ref b.instrs.slots wp)
              (if adj?
                (mo.MirInstr
                  ins.op
                  ins.width
                  ins.cc
                  ins.dst
                  ins.src1
                  ins.src2
                  ins.scale
                  ins.flags
                  (+ ins.imm extra))
                ins))
            (+= wp 1))))
      (while (< bi b.block-starts.len)
        (set! (array-ref b.block-starts.slots bi) wp)
        (+= bi 1))
      (set! b.instrs.len wp))))

;; A larger cold frame saves %rbp and sets it to %rsp + `frame-anchor`: an
;; operand off it needs no SIB byte, and disp8 reaches %rsp - 16 up to
;; %rsp + 240. Hot frames stay on %rsp: it costs three instructions per call.
(define frame-anchor : i64
  112)

;; Bytes that depend on the base in an operand `disp(base)` of width `w`: SIB,
;; displacement, and a REX prefix only the base needs. An index takes the SIB
;; byte with any base: then the base chosen may save nothing, but costs nothing.
(define (base-bytes [base : i64] [disp : i64] [w : i64]) : i64
  (+
    (+ (pick (= (bit-and base 7) 4) 1 0) (pick (and (>= base 8) (!= w 8)) 1 0))
    (cond
      [(and (= disp 0) (!= (bit-and base 7) 5)) 0]
      [(and (>= disp -128) (< disp 128)) 1]
      [else 4])))

;; Net-byte check for anchoring a cold frame at `%rbp = %rsp + frame-anchor`:
;; counts base-byte savings on spilled locals and incoming stack params against
;; `pushq %rbp` (1) + `leaq 112(%rsp), %rbp` (5) + `popq %rbp` (1) + 9B margin.
(define (cold-anchor-profitable?
  [use-vars : i64]
  [saved-cnt : i64]
  [local-bytes : i64]
  [scan : (& ScanInfo)]
  [slots : (& (__tl_dyn-array i64))]
  [dparam : (& (__tl_dyn-array i64))]) : bool
  (let
    [raw-sub : i64 (+ scan.max-out-bytes local-bytes)]
    (when (<= raw-sub 0) (return false))
    (let
      [sc : i64 (+ saved-cnt 1)]
      [sub-a : i64 (+ raw-sub (bit-and (- (- 8 (* sc 8)) raw-sub) 15))]
      [in-base : i64 (+ (+ 8 (* sc 8)) sub-a)]
      [save : i64 0]
      (for [v (it.range 0 use-vars)]
        (let
          [dp : i64 (array-ref dparam v)]
          [sl : i64 (array-ref slots v)]
          [disp : i64
            (cond
              [(>= dp 0) (+ in-base (* dp 8))]
              [(>= sl 0) (+ sl scan.max-out-bytes)]
              [else -1])]
          (when
            (>= disp 0)
            (let
              [uses : i64
                (+
                  (array-ref scan.use-counts v)
                  (pick (and (< dp 0) (array-ref scan.var-written v)) 1 0))]
              [gain : i64
                (-
                  (base-bytes r-rsp disp 8)
                  (base-bytes r-rbp (- disp frame-anchor) 8))]
              (when (and (> uses 0) (> gain 0)) (+= save (* uses gain)))
              (when
                (and (> uses 0) (grp? (array-ref scan.var-tys v)))
                (let
                  [gain1 : i64
                    (-
                      (base-bytes r-rsp (+ disp 8) 8)
                      (base-bytes r-rbp (- (+ disp 8) frame-anchor) 8))]
                  (when (> gain1 0) (+= save (* uses gain1)))))))))
      (>= save 16))))

;; Address the frame off a register that holds an address in it, where that is
;; shorter than off %rsp: until the register or %rsp changes, or a jump may
;; enter. The anchor in %rbp holds from the prologue to the end (`keep`). Last:
;; the other passes know the frame by its %rsp operands.
;; A Win64 callee-saved XMM save or restore (an XMM of `csx`) keeps its %rsp
;; slot, which its unwind record and the save/restore pairing name.
(define (csx-slot? [ins : mo.MirInstr] [csx : i64]) : bool
  (let
    [op : i64 (cast ins.op : i64)]
    (cond
      [(= op mo.mir-op-store-xmm)
        (!= (bit-and csx (shl 1 (cast ins.src2 : i64))) 0)]
      [(= op mo.mir-op-load-xmm)
        (!= (bit-and csx (shl 1 (cast ins.dst : i64))) 0)]
      [else false])))

(define (reuse-bases!
  [b : (&mut mo.MirFnBuilder)]
  [keep : i64]
  [flags? : bool]
  [csx : i64]) : unit
  (let
    ;; The registers that hold one, and its %rsp offset.
    [known : i64 0]
    [at : (Array i64 16) (make-array i64 16)]
    [nb : i64 b.block-starts.len]
    [hit : (__tl_dyn-array bool) (blk-targets b nb)]
    [bk : i64 0]
    [entry : i64 0]
    [n : i64 b.instrs.len]
    [from : i64 0]
    [wp : i64 0]
    [bj : i64 0]
    [lc : i64 0]
    (for [i (it.range 0 n)]
      (while (and (< bk nb) (<= (array-ref b.block-starts.slots bk) i))
        (when
          (array-ref hit bk)
          (set! known (bit-and known keep))
          (set! entry i))
        (+= bk 1))
      ;; cmp; jcc; cmp; jcc. No jump or table entry, even via an empty
      ;; block, enters at the first jcc or the second cmp. Local labels
      ;; break adjacency. The jcc preserves both the registers and flags.
      (when
        (and
          flags?
          (reg-compare? (cast (array-ref b.instrs.slots i).op : i64))
          (>= (- i 2) entry)
          (< (+ i 1) n)
          (jcc-at? b (- i 1))
          (jcc-at? b (+ i 1))
          ;; Leave a repeated condition for branch simplification. Dropping
          ;; only its compare leaves a never-taken branch and changes layout.
          (!=
            (array-ref b.instrs.slots (- i 1)).cc
            (array-ref b.instrs.slots (+ i 1)).cc)
          (ins=? b (- i 2) i))
        ;; Move only completed spans. A dropped compare's block starts
        ;; and line rows land on the branch that takes its flags.
        (set! bj (shift-down! (&mut b.block-starts) bj 1 i (- from wp)))
        (set! lc (shift-down! (&mut b.locs) lc 2 i (- from wp)))
        (set! wp (move-span! b from i wp))
        (set! from (+ i 1))
        (continue))
      ;; With no base known, only a `lea` matters.
      (when
        (and
          (= known 0)
          (!= (cast (array-ref b.instrs.slots i).op : i64) mo.mir-op-lea-idx))
        (continue))
      (let
        [ins : mo.MirInstr (array-ref b.instrs.slots i)]
        [op : i64 (cast ins.op : i64)]
        [src : i64 (cast ins.src1 : i64)]
        [dst : i64 (cast ins.dst : i64)]
        ;; The offset of the address it leaves in `dst`, or -1.
        [off : i64 -1]
        [lost : i64
          (cond
            [(or
                (= op mo.mir-op-call-sym)
                (= op mo.mir-op-call-r)
                (= op mo.mir-op-call-m))
              caller-gp-mask]
            [(= op mo.mir-op-local) 0xffff]
            [else
              (let
                [writes : i64 (bit-and (fx.mir-instr-writes (& ins)) 0xffff)]
                (if (!= (bit-and writes (shl 1 r-rsp)) 0)
                  0xffff
                  writes))])]
        (cond
          [(and
              (= src r-rsp)
              (fx.mir-instr-mem? (& ins))
              (!= op mo.mir-op-atomic)
              (>= (mo.mir-instr-disp ins) 0)
              (not (csx-slot? ins csx)))
            (let
              ;; %rbp also wins a tie, so an anchored frame leaves %rsp alone.
              [disp : i64 (mo.mir-instr-disp ins)]
              [w : i64 (cast ins.width : i64)]
              [least : i64
                (+
                  (base-bytes r-rsp disp w)
                  (pick (!= (bit-and known keep) 0) 1 0))]
              [base : i64 -1]
              (when
                (and
                  (= op mo.mir-op-lea-idx)
                  (= w 8)
                  (= (cast ins.src2 : i64) no-reg))
                (when
                  (and
                    (!= (bit-and known (shl 1 dst)) 0)
                    (= (array-ref at dst) disp))
                  (set!
                    bj
                    (shift-down! (&mut b.block-starts) bj 1 i (- from wp)))
                  (set! lc (shift-down! (&mut b.locs) lc 2 i (- from wp)))
                  (set! wp (move-span! b from i wp))
                  (set! from (+ i 1))
                  (set! entry (+ i 1))
                  (continue))
                (set! off disp))
              (for [r (it.range 0 16)]
                (when (= (shr known r) 0) (break))
                (when
                  (!= (bit-and known (shl 1 r)) 0)
                  (let
                    [n : i64 (base-bytes r (- disp (array-ref at r)) w)]
                    (when (< n least) (set! least n) (set! base r)))))
              (when
                (>= base 0)
                (set!
                  (array-ref b.instrs.slots i)
                  (mo.mir-instr-rebase ins base (- 0 (array-ref at base))))))]
          [(and
              (= op mo.mir-op-mov-rr)
              (= (cast ins.width : i64) 8)
              (!= (bit-and known (shl 1 src)) 0))
            (set! off (array-ref at src))]
          [(and
            (= op mo.mir-op-call-sym)
            (!= (cast ins.cc : i64) 0)
            (!= (bit-and known (shl 1 (cast ins.cc : i64))) 0))
            (set! dst r-rax)
            (set! off (array-ref at (cast ins.cc : i64)))]
          [else unit])
        (set! known (bit-and known (bit-or keep (bit-not lost))))
        (when
          (and (>= off 0) (!= dst r-rsp))
          (set! known (bit-or known (shl 1 dst)))
          (set! (array-ref at dst) off))))
    (when (= from 0) (return unit))
    (shift-down! (&mut b.block-starts) bj 1 n (- from wp))
    (shift-down! (&mut b.locs) lc 2 n (- from wp))
    (set! b.instrs.len (move-span! b from n wp))
    (mo.mir-fn-builder-unique-locs! b 0)))

(define (anchor-lea? [ins : (& mo.MirInstr)]) : bool
  (and (= (cast ins.op : i64) mo.mir-op-lea-idx) (= (cast ins.dst : i64) r-rbp)))

;; ---------------------------------------------------------------------------
;; Tail merging (cross-jumping): straight-line runs that end alike in `ret`
;; or a tail `jmp sym` keep one copy of their common suffix, the last one.
;; Returns are lowered in place (each `Return`, and each return-only block at
;; a branch, gets its own epilogue), so an earlier copy usually sits right
;; behind the `jcc` that skips it: `jcc X; <copy>; X:` becomes `j!cc` to the
;; kept copy, which drops the copy and adds no instruction on either path.
;; Only such copies merge (any other would add a `jmp` to its path), and only
;; when they drop at least `tail-merge-min-bytes`. Runs are hashed by their
;; last two instructions.
;; Control flow and labels: a run of straight-line code ends there.
(define run-stop-ops : i64
  (bit-or
    (bit-or
      (bit-or
        (bit-or (shl 1 mo.mir-op-jmp) (shl 1 mo.mir-op-jcc))
        (shl 1 mo.mir-op-jcc-local))
      (bit-or
        (bit-or (shl 1 mo.mir-op-ret) (shl 1 mo.mir-op-jmp-sym))
        (bit-or (shl 1 mo.mir-op-jmp-r) (shl 1 mo.mir-op-ud2))))
    (bit-or
      (bit-or (shl 1 mo.mir-op-local) (shl 1 mo.mir-op-label))
      (shl 1 mo.mir-op-blk-label))))

;; Control flow, labels, calls, stack ops, and implicit-clobber ops reset
;; block-local GP constant tracking.
(define const-reset-ops : i64
  (bit-or
    run-stop-ops
    (bit-or
      (bit-or
        (bit-or
          (bit-or (shl 1 mo.mir-op-call-sym) (shl 1 mo.mir-op-call-helper))
          (bit-or
            (shl 1 mo.mir-op-call-r)
            (bit-or
              (bit-or (shl 1 mo.mir-op-call-m) (shl 1 mo.mir-op-sys))
              (bit-or (shl 1 mo.mir-op-rep-stosq) (shl 1 mo.mir-op-atomic)))))
        (bit-or (shl 1 mo.mir-op-muldiv) (shl 1 mo.mir-op-cxt)))
      (bit-or
        (bit-or (shl 1 mo.mir-op-push-r) (shl 1 mo.mir-op-pop-r))
        (shl 1 mo.mir-op-leave)))))

;; Every `ret` and tail `jmp sym` of a framed function, by position (`at`)
;; and the start of its block (`lo`), as `compact-block-xmm!` leaves them.
(defstruct TailEnds
  (at tail_ends.Vec)
  (lo tail_ends.Vec))

(define (tail-ends-new) : TailEnds
  (TailEnds (tail_ends.new) (tail_ends.new)))

(define tail-merge-min-bytes : i64
  6)

;; Each run is compared with at most this many later runs.
(define tail-merge-window : i64
  8)

;; Suffixes are shared up to this many instructions deep.
(define tail-merge-max-depth : i64
  64)

;; Straight-line, position-free code: no control flow, no label, and no abort
;; call (its row follows call order).
(define (tail-body? [ins : (& mo.MirInstr)]) : bool
  (let
    [op : i64 (cast ins.op : i64)]
    (not
      (or
        (!= (bit-and run-stop-ops (shl 1 op)) 0)
        (and (= op mo.mir-op-call-sym) (!= (cast ins.flags : i64) 0))))))

;; A symbol's hash: its length and last bytes.
(define (sym-key [name : (& str)]) : i64
  (let
    [len : i64 (str.string-length name)]
    [key : i64 len]
    (for [k (it.range (pick (> len 8) (- len 8) 0) len)]
      (set! key (+ (* key 31) (cast (str.string-ref name k) : i64))))
    key))

;; Each use of a symbol interns its own `imm` index, so symbols are hashed and
;; compared by name.
(define (ins-key [b : (& mo.MirFnBuilder)] [i : i64]) : i64
  (let
    [ins : mo.MirInstr (array-ref b.instrs.slots i)]
    [sym : i64 (mo.mir-instr-sym (& ins))]
    (bit-xor
      (bit-or
        (bit-or (cast ins.op : i64) (shl (cast ins.dst : i64) 8))
        (shl (cast ins.src1 : i64) 16))
      (shl
        (+
          (mo.mir-instr-number (& ins))
          (if (>= sym 0)
            (sym-key (& (array-ref b.syms.slots sym)))
            0))
        24))))

;; Whether instructions `i` and `j` encode alike.
(define (ins=? [b : (& mo.MirFnBuilder)] [i : i64] [j : i64]) : bool
  (let
    [x (& (array-ref b.instrs.slots i))]
    [y (& (array-ref b.instrs.slots j))]
    (and
      (= x.op y.op)
      (= x.width y.width)
      (= x.cc y.cc)
      (= x.dst y.dst)
      (= x.src1 y.src1)
      (= x.src2 y.src2)
      (= x.scale y.scale)
      (= x.flags y.flags)
      (mo.mir-same-imm? (& b.syms) x y))))

;; Open-addressed table slot for `key` in a table of `mask + 1` slots.
(define (hash-slot [key : i64] [mask : i64]) : i64
  (bit-and (bit-xor key (shr key 17)) mask))

;; Merge the runs that end at `tails` (positions still current).
(define (merge-tails! [b : (&mut mo.MirFnBuilder)] [tails : (& TailEnds)]) : unit
  (when (< tails.at.len 2) (return unit))
  (let
    [n : i64 b.instrs.len]
    [ends : i64 tails.at.len]
    ;; Run t is instructions [lo, hi] ending at hi. A merged run drops its
    ;; [cut, hi] (cut >= 0): the `jcc` before it, inverted, goes to label
    ;; `tlbl`; a kept run has a label at depth d (position hi - d) for each
    ;; bit d of `lmask`.
    [lo : (__tl_dyn-array i64) (__tl_make-array i64 ends)]
    [hi : (__tl_dyn-array i64) (__tl_make-array i64 ends)]
    [cut : (__tl_dyn-array i64) (__tl_make-array i64 ends)]
    [tlbl : (__tl_dyn-array i64) (__tl_make-array i64 ends)]
    [lmask : (__tl_dyn-array i64) (__tl_make-array i64 ends)]
    [cnt : i64 0]
    (for [j (it.range 0 ends)]
      (let
        [i : i64 (array-ref tails.at.slots j)]
        [l0 : i64 (array-ref tails.lo.slots j)]
        ;; Runs of one instruction never pay for a jump: leave them out.
        (when
          (and (> i l0) (tail-body? (& (array-ref b.instrs.slots (- i 1)))))
          (set! (array-ref lo cnt) l0)
          (set! (array-ref hi cnt) i)
          (set! (array-ref cut cnt) -1)
          (set! (array-ref lmask cnt) 0)
          (+= cnt 1))))
    (when (< cnt 2) (return unit))
    (let
      [tmask : i64
        (let
          [m : i64 4]
          (while (< m (* 2 cnt))
            (set! m (* m 2)))
          (- m 1))]
      ;; Runs by their last two instructions: `head` has the latest run
      ;; seen (each run links to the one seen before it); labels by position.
      [head : (__tl_dyn-array i64) (__tl_make-array i64 (+ tmask 1))]
      [link : (__tl_dyn-array i64) (__tl_make-array i64 cnt)]
      [via : (__tl_dyn-array i64) (__tl_make-array i64 cnt)]
      [lpos : (__tl_dyn-array i64) (__tl_make-array i64 (+ tmask 1))]
      [lid : (__tl_dyn-array i64) (__tl_make-array i64 (+ tmask 1))]
      [low : i64 n]
      [hit : (__tl_dyn-array bool) (__tl_make-array bool 0)]
      [t : i64 (- cnt 1)]
      (for [s (it.range 0 (+ tmask 1))]
        (set! (array-ref head s) -1)
        (set! (array-ref lpos s) -1))
      ;; Later runs first: each is compared with the nearest later runs that
      ;; end the same way and jumps into the longest common suffix.
      (while (>= t 0)
        (let
          [th : i64 (array-ref hi t)]
          [s : i64
            (hash-slot
              (bit-xor (ins-key b th) (* (ins-key b (- th 1)) 31))
              tmask)]
          (while (and
            (>= (array-ref head s) 0)
            (not
              (and
                (ins=? b (array-ref hi (array-ref head s)) th)
                (ins=? b (- (array-ref hi (array-ref head s)) 1) (- th 1)))))
            (set! s (bit-and (+ s 1) tmask)))
          (let
            [v : i64 (array-ref head s)]
            [tries : i64 tail-merge-window]
            [best : i64 0]
            [u : i64 -1]
            (while (and (>= v 0) (> tries 0))
              (let
                [vh : i64 (array-ref hi v)]
                [l : i64 2]
                (while (and
                  (< l tail-merge-max-depth)
                  (>= (- th l) (array-ref lo t))
                  (>= (- vh l) (array-ref lo v))
                  (tail-body? (& (array-ref b.instrs.slots (- th l))))
                  (ins=? b (- th l) (- vh l)))
                  (+= l 1))
                (when (> l best) (set! best l) (set! u v)))
              (set! v (array-ref link v))
              (-= tries 1))
            (when
              (and (>= u 0) (fold-ok? b (+ (- th best) 1) th (&mut hit)))
              (let
                [bytes : i64 0]
                (for [i (it.range (+ (- th best) 1) (+ th 1))]
                  (+=
                    bytes
                    (mo.mir-instr-bytes (& (array-ref b.instrs.slots i)))))
                (when
                  (>= bytes tail-merge-min-bytes)
                  ;; A suffix that run u itself jumps away to lives on in u's
                  ;; target.
                  (while (and
                    (>= (array-ref cut u) 0)
                    (>= (+ (- (array-ref hi u) best) 1) (array-ref cut u)))
                    (set! u (array-ref via u)))
                  (let
                    [p : i64 (+ (- (array-ref hi u) best) 1)]
                    [ps : i64 (hash-slot p tmask)]
                    (while (and
                      (>= (array-ref lpos ps) 0)
                      (!= (array-ref lpos ps) p))
                      (set! ps (bit-and (+ ps 1) tmask)))
                    (when
                      (< (array-ref lpos ps) 0)
                      (set! (array-ref lpos ps) p)
                      (set! (array-ref lid ps) (mo.mir-fn-builder-new-label! b))
                      (set!
                        (array-ref lmask u)
                        (bit-or (array-ref lmask u) (shl 1 (- best 1)))))
                    (set! (array-ref cut t) (+ (- th best) 1))
                    (set! (array-ref via t) u)
                    (set! (array-ref tlbl t) (array-ref lid ps))
                    (set! low (+ (- th best) 1)))))))
          (set! (array-ref link t) (array-ref head s))
          (set! (array-ref head s) t))
        (-= t 1))
      (when (= low n) (return unit))
      ;; Rewrite [low, n) in place, front to back, moving the stretches
      ;; between edits: each label's first merge lies before it and drops at
      ;; least two instructions, so writes never overtake reads. Block starts
      ;; and --debug line rows move with their instruction, or onto the label
      ;; now in front of it. Rows of a dropped run land on what follows it.
      (let
        [wp : i64 low]
        [i : i64 low]
        [bj : i64 (shift-down! (&mut b.block-starts) 0 1 (- low 1) 0)]
        [lc0 : i64 (mo.mir-fn-builder-loc-cursor b low)]
        [lc : i64 lc0]
        (for [r (it.range 0 cnt)]
          (let
            [m : i64 (array-ref lmask r)]
            [d : i64 (- tail-merge-max-depth 1)]
            (while (and (!= m 0) (>= d 0))
              (when
                (!= (bit-and m (shl 1 d)) 0)
                (let
                  [p : i64 (- (array-ref hi r) d)]
                  [ps : i64 (hash-slot p tmask)]
                  (while (!= (array-ref lpos ps) p)
                    (set! ps (bit-and (+ ps 1) tmask)))
                  (set! bj (shift-down! (&mut b.block-starts) bj 1 p (- i wp)))
                  (set! lc (shift-down! (&mut b.locs) lc 2 p (- i wp)))
                  (set! wp (move-span! b i p wp))
                  (set! i p)
                  (set!
                    (array-ref b.instrs.slots wp)
                    (mk-ins mo.mir-op-local 0 0 0 0 0 (array-ref lid ps)))
                  (+= wp 1)
                  (set! m (bit-and m (bit-not (shl 1 d))))))
              (-= d 1))
            (when
              (>= (array-ref cut r) 0)
              (let
                [c : i64 (array-ref cut r)]
                [h : i64 (array-ref hi r)]
                ;; A block of its own starts at `c`, none later in the run.
                (set! bj (shift-down! (&mut b.block-starts) bj 1 c (- i wp)))
                (set! lc (shift-down! (&mut b.locs) lc 2 c (- i wp)))
                (set! wp (move-span! b i c wp))
                (set! lc (mo.mir-fn-builder-remap-locs! b lc h wp))
                ;; `jcc X; <run>; X:` -> `j!cc <kept copy>`.
                (let
                  [jc : mo.MirInstr (array-ref b.instrs.slots (- wp 1))]
                  (set!
                    (array-ref b.instrs.slots (- wp 1))
                    (mo.MirInstr
                      (cast mo.mir-op-jcc-local : u8)
                      jc.width
                      (cast (bit-xor (cast jc.cc : i64) 1) : u8)
                      jc.dst
                      jc.src1
                      jc.src2
                      jc.scale
                      jc.flags
                      (array-ref tlbl r))))
                (set! i (+ h 1))))))
        (shift-down! (&mut b.block-starts) bj 1 n (- i wp))
        (shift-down! (&mut b.locs) lc 2 n (- i wp))
        (set! b.instrs.len (move-span! b i n wp))
        (mo.mir-fn-builder-unique-locs! b lc0)))))

;; Whether the run [c, h] can fold into the `jcc` right before it: that
;; `jcc` skips exactly the run, and nothing else enters it (when it is a
;; block of its own, no branch names that block; `hit` caches the targets).
(define (fold-ok?
  [b : (& mo.MirFnBuilder)]
  [c : i64]
  [h : i64]
  [hit : (&mut (__tl_dyn-array bool))]) : bool
  (when (< c 1) (return false))
  (let
    [nb : i64 b.block-starts.len]
    [jc : mo.MirInstr (array-ref b.instrs.slots (- c 1))]
    [lo : i64 0]
    [hi : i64 nb]
    (unless
      (and
        (= (cast jc.op : i64) mo.mir-op-jcc)
        (>= jc.imm 0)
        (< jc.imm nb)
        (= (array-ref b.block-starts.slots jc.imm) (+ h 1)))
      (return false))
    ;; The first block starting at or after `c`.
    (while (< lo hi)
      (let
        [mid : i64 (/ (+ lo hi) 2)]
        (if (< (array-ref b.block-starts.slots mid) c)
          (set! lo (+ mid 1))
          (set! hi mid))))
    (cond
      [(or (>= lo nb) (> (array-ref b.block-starts.slots lo) c)) true]
      [(and (< (+ lo 1) nb) (<= (array-ref b.block-starts.slots (+ lo 1)) c))
        false]
      [else
        (when
          (= (array-length (deref hit)) 0)
          (set! (deref hit) (blk-targets b nb)))
        (not (array-ref (deref hit) lo))])))

;; Move instructions [from, to) down to `wp`; returns the index after them.
(define (move-span!
  [b : (&mut mo.MirFnBuilder)]
  [from : i64]
  [to : i64]
  [wp : i64]) : i64
  (when
    (!= wp from)
    (for [k (it.range from to)]
      (set!
        (array-ref b.instrs.slots (+ wp (- k from)))
        (array-ref b.instrs.slots k))))
  (+ wp (- to from)))

;; ---------------------------------------------------------------------------
;; Block layout: the order MIR emits a function's IR blocks in. The entry
;; stays first (the prologue, its SEH description and the block-0 split
;; anchor there). A block that leaves the function from inside a loop's IR
;; span sinks, in order, to the end, out of the loop's way. Then every loop
;; laid out as one run, header first, whose bottom block jumps back to the
;; header, is rotated to end at an exiting block X whose other arm stays in
;; the loop at X's layout successor (the last one that exits to the block
;; after the run, else the last one): the latch falls into the header and
;; the back edge is X's `jcc`, for one `jmp` per loop entry instead of one
;; per iteration (LLVM `rotateLoop`). A loop whose header can leave on a slot
;; it loads there (a hash probe) stays as is: such a search often stops at its
;; first probe, before any back edge, so the entry `jmp` costs more than it
;; saves. Then a loop that another branch jumps past moves out of line
;; (`out-of-line-loops!`). Last, a block that jumps back to a block whose
;; layout predecessor jumps elsewhere moves in front of it. Phi edges,
;; trampolines and branch inversion all follow from MIR block ids, so they need
;; nothing here. A block without a terminator falls into its IR successor: such
;; a function keeps IR order. A block ending in a `never` call leaves the
;; function too, so it sinks as cold.
;; -1 falls through (no terminator), 1 leaves the function, else 0.
(define (layout-class [instrs : (& ir.CompilerIrInstrSeq)]) : i64
  (when (= instrs.len 0) (return -1))
  (let
    [last (& (array-ref instrs.slots (- instrs.len 1)))]
    (cond
      [(match last
          [(or (Return _) (TailCall _ _ _) (TailCallIndirect _ _ _)) true]
          [(Call _ _ _ ty) (ir.ir-type-never? ty)]
          [(CallIndirect p)
            (match (& p.ty)
              [(Never) true]
              [_ false])]
          [(CallIndirectC p)
            (match (& p.ty)
              [(Never) true]
              [_ false])]
          [_ false])
        1]
      [(not (ir.compiler-ir-instr-terminator? last)) -1]
      [else 0])))

;; Whether the terminator of block `bi` (`instrs`) has a backward edge; mark
;; in `span` (a difference array, `n + 1` long) the blocks strictly between
;; its lowest target and `bi`.
(define (mark-back-span!
  [lbls : (& lmap.Map)]
  [instrs : (& ir.CompilerIrInstrSeq)]
  [bi : i64]
  [span : (&mut (__tl_dyn-array i64))]) : bool
  (let
    [t1 : i64 -1]
    [t2 : i64 -1]
    (match (& (array-ref instrs.slots (- instrs.len 1)))
      [(Jump t) (set! t1 (lbl-of lbls t))]
      [(or (Branch _ t f) (TotalEnumBranch _ t f))
        (set! t1 (lbl-of lbls t))
        (set! t2 (lbl-of lbls f))]
      [_ unit])
    (let
      [t : i64 (pick (and (>= t2 0) (or (< t1 0) (< t2 t1))) t2 t1)]
      [back? : bool (and (>= t 0) (<= t bi))]
      (when
        (and back? (< t bi))
        (set! (array-ref span (+ t 1)) (+ (array-ref span (+ t 1)) 1))
        (set! (array-ref span bi) (- (array-ref span bi) 1)))
      back?)))

;; The block the two-arm terminator of `instrs` leaves the loop stamped `gen`
;; for, when its other arm continues the loop at layout successor `nb`; else
;; -1.
(define (loop-exit
  [nest : (& regalloc.CompilerRegLoopNest)]
  [lbls : (& lmap.Map)]
  [instrs : (& ir.CompilerIrInstrSeq)]
  [nb : i64]
  [gen : i64]) : i64
  (match (& (array-ref instrs.slots (- instrs.len 1)))
    [(or (Branch _ tl fl) (TotalEnumBranch _ tl fl))
      (let
        [tb : i64 (lbl-of lbls tl)]
        [fb : i64 (lbl-of lbls fl)]
        [tin : bool (regalloc.compiler-reg-loop-nest-member? nest tb gen)]
        [fin : bool (regalloc.compiler-reg-loop-nest-member? nest fb gen)]
        (cond
          [(and tin (not fin) (= tb nb)) fb]
          [(and fin (not tin) (= fb nb)) tb]
          [else -1]))]
    [_ -1]))

(define (blk-label [seq : (& ir.CompilerIrBlockSeq)] [bi : i64]) : i64
  (match (& (array-ref seq.slots bi))
    [(Block l _) l]))

(define (blk-instrs [seq : (& s ir.CompilerIrBlockSeq)] [bi : i64]) : (&
    s
    ir.CompilerIrInstrSeq)
  (match (& (array-ref seq.slots bi))
    [(Block _ instrs) instrs]))

;; Whether the branch ending `instrs` tests a value they load through an
;; address they compute.
(define (probe-test? [instrs : (& ir.CompilerIrInstrSeq)]) : bool
  (let
    [c : i64
      (match (& (array-ref instrs.slots (- instrs.len 1)))
        [(Branch (Var c) _ _) c]
        [_ -1])]
    [ga : i64 -1]
    [ld : i64 -1]
    (for [k (it.range 0 instrs.len)]
      (match (& (array-ref instrs.slots k))
        [(Gep d _ _ _) (set! ga d)]
        [(Load d (Var a) _) (when (= a ga) (set! ld d))]
        [(BinOp d _ l r _)
          (when
            (= d c)
            (return
              (or
                (match l
                  [(Var v) (= v ld)]
                  [_ false])
                (match r
                  [(Var v) (= v ld)]
                  [_ false]))))]
        [_ unit]))
    false))

;; Rotate the loop headed by `h` (see the block layout note), ignoring sunk
;; cold/sentinel loop members that were placed out of line.
(define (rotate-loop!
  [nest : (&mut nest regalloc.CompilerRegLoopNest)]
  [seq : (& ir.CompilerIrBlockSeq)]
  [lbls : (& lmap.Map)]
  [sunk : (& (__tl_dyn-array bool))]
  [order : (&mut (__tl_dyn-array i64))]
  [pos : (&mut (__tl_dyn-array i64))]
  [h : i64]
  [gen : i64]) : unit
  (let
    [total : i64 (regalloc.compiler-reg-loop-nest-header-members! nest h gen)]
    [lo : i64 (array-ref pos h)]
    [hi : i64 lo]
    [in-body : i64 0]
    [x : i64 (- lo 1)]
    [ex : i64 -1]
    [after : i64 -1]
    (for [k (it.range 0 total)]
      (let
        [m : i64 (array-ref nest.members k)]
        (unless
          (array-ref sunk m)
          (let
            [p : i64 (array-ref pos m)]
            (when (< p lo) (return unit))
            (when (> p hi) (set! hi p))
            (+= in-body 1)))))
    (when (or (= lo 0) (= in-body 0) (!= (- hi lo) in-body)) (return unit))
    (when (< (+ hi 1) seq.len) (set! after (array-ref order (+ hi 1))))
    (let
      [bot (blk-instrs seq (array-ref order hi))]
      (match (& (array-ref bot.slots (- bot.len 1)))
        [(Jump t) (when (!= (lbl-of lbls t) h) (return unit))]
        [_ (return unit)]))
    (for [p (it.range lo hi)]
      (let
        [e : i64
          (loop-exit
            nest
            lbls
            (blk-instrs seq (array-ref order p))
            (array-ref order (+ p 1))
            gen)]
        (when
          (and (= p lo) (>= e 0) (probe-test? (blk-instrs seq h)))
          (return unit))
        (when
          (and (>= e 0) (or (< x lo) (!= ex after) (= e after)))
          (set! x p)
          (set! ex e))))
    (when (< x lo) (return unit))
    (let
      [run : (__tl_dyn-array i64) (__tl_make-array i64 (+ (- hi lo) 1))]
      [w : i64 0]
      (for [p (it.range (+ x 1) (+ hi 1))]
        (set! (array-ref run w) (array-ref order p))
        (+= w 1))
      (for [p (it.range lo (+ x 1))]
        (set! (array-ref run w) (array-ref order p))
        (+= w 1))
      (for [k (it.range 0 w)]
        (set! (array-ref order (+ lo k)) (array-ref run k))
        (set! (array-ref pos (array-ref run k)) (+ lo k))))))

;; The first layout position from which every block sinks: those blocks
;; branch nowhere, so once it is reached every branch into them is emitted.
(define (sunk-tail [ctx : (& LeafCtx)] [seq : (& ir.CompilerIrBlockSeq)]) : i64
  (let
    [p : i64 (array-length ctx.order)]
    (while (and
      (> p 1)
      (> (layout-class (blk-instrs seq (array-ref ctx.order (- p 1)))) 0))
      (-= p 1))
    p))

;; Per MIR block below `n`: some emitted `jmp`, `jcc` or switch entry names it.
(define (blk-targets [b : (& mo.MirFnBuilder)] [n : i64]) : (__tl_dyn-array
    bool)
  (let
    [hit : (__tl_dyn-array bool) (__tl_make-array bool n)]
    (for [k (it.range 0 n)]
      (set! (array-ref hit k) false))
    (for [i (it.range 0 b.instrs.len)]
      (let
        [t : i64 (mo.mir-instr-block (& (array-ref b.instrs.slots i)))]
        (when (and (>= t 0) (< t n)) (set! (array-ref hit t) true))))
    hit))

;; The last instruction emitted may run on into the next block.
(define (falls-in? [b : (& mo.MirFnBuilder)]) : bool
  (or
    (= b.instrs.len 0)
    (let
      [op : i64 (cast (array-ref b.instrs.slots (- b.instrs.len 1)).op : i64)]
      (not
        (or
          (= op mo.mir-op-jmp)
          (= op mo.mir-op-ret)
          (= op mo.mir-op-jmp-sym)
          (= op mo.mir-op-jmp-r))))))

;; Whether the Ball-Larus opcode heuristics of the legacy layout predict the
;; branch on `c` at the end of `instrs` taken into its true arm (`to-true?`)
;; or its false arm: a branch on a bool or an inequality, or one that finds a
;; value above zero (`jne`, `jg`, `jge`).
(define (hot-edge?
  [instrs : (& ir.CompilerIrInstrSeq)]
  [c : (& ir.CompilerIrValue)]
  [to-true? : bool]) : bool
  (match c
    [(Var cid)
      (for [k (it.range 0 instrs.len)]
        (match (& (array-ref instrs.slots (- (- instrs.len 1) k)))
          [(BinOp d op _ r _)
            (when
              (= d cid)
              (let
                [zero? : bool
                  (match r
                    [(I64 0) true]
                    [_ false])]
                (return
                  (match op
                    [(or (Eq) (BitTestEq)) (not to-true?)]
                    [(or (Ne) (BitTestNe)) to-true?]
                    [(or (Lt) (Le)) (and zero? (not to-true?))]
                    [(or (Gt) (Ge)) (and zero? to-true?)]
                    [_ false]))))]
          [_ unit]))
      to-true?]
    [_ false]))

;; Mark the block of label `l` in `hot`.
(define (mark-hot!
  [lbls : (& lmap.Map)]
  [hot : (&mut (__tl_dyn-array bool))]
  [l : i64]) : unit
  (let
    [t : i64 (lbl-of lbls l)]
    (when (>= t 0) (set! (array-ref hot t) true))))

;; Mark in `hot` the blocks of `seq` a jump, a switch or a branch predicted
;; taken enters.
(define (mark-hot-entries!
  [seq : (& ir.CompilerIrBlockSeq)]
  [lbls : (& lmap.Map)]
  [hot : (&mut (__tl_dyn-array bool))]) : unit
  (for [k (it.range 0 seq.len)]
    (set! (array-ref hot k) false))
  (for [k (it.range 0 seq.len)]
    (let
      [bk (blk-instrs seq k)]
      (when
        (> bk.len 0)
        (match (& (array-ref bk.slots (- bk.len 1)))
          [(Jump t) (mark-hot! lbls hot t)]
          [(or (Branch c t f) (TotalEnumBranch c t f))
            (when (hot-edge? bk (& c) true) (mark-hot! lbls hot t))
            (when
              (and (!= f t) (hot-edge? bk (& c) false))
              (mark-hot! lbls hot f))]
          [(or (Switch _ _ cases dl _) (TotalEnumSwitch _ _ cases dl _))
            (mark-hot! lbls hot dl)
            (for [c (it.range 0 cases.len)]
              (match (ir.compiler-ir-switch-case-seq-borrow cases c)
                [(Case _ cl) (mark-hot! lbls hot cl)]))]
          [_ unit])))))

;; Whether block `bi` is a sentinel arm (the legacy layout's
;; `region-sentinel`): only a `jump` to its IR successor, a Phi join that
;; takes at most two literals from it (restricted to negative sentinels like
;; `-1` when `in-loop?` so positive clamp arms stay inline), entered by
;; branches alone (not `hot`), after an arm that jumps to that join too.
(define (sentinel-arm?
  [seq : (& ir.CompilerIrBlockSeq)]
  [hot : (& (__tl_dyn-array bool))]
  [bi : i64]
  [in-loop? : bool]) : bool
  (when (or (< bi 2) (>= (+ bi 1) seq.len)) (return false))
  (let
    [ins (blk-instrs seq bi)]
    [prev (blk-instrs seq (- bi 1))]
    [join (blk-instrs seq (+ bi 1))]
    [lbl : i64
      (match (& (array-ref seq.slots bi))
        [(Block l _) l])]
    [jl : i64
      (match (& (array-ref seq.slots (+ bi 1)))
        [(Block l _) l])]
    [phis : i64 0]
    (unless
      (and
        (not (array-ref hot bi))
        (= ins.len 1)
        (> prev.len 0)
        (match (& (array-ref ins.slots 0))
          [(Jump t) (= t jl)]
          [_ false])
        (match (& (array-ref prev.slots (- prev.len 1)))
          [(Jump t) (= t jl)]
          [_ false]))
      (return false))
    (for [k (it.range 0 join.len)]
      (match (& (array-ref join.slots k))
        [(Phi _ inputs _)
          (+= phis 1)
          (for [m (it.range 0 (ir.compiler-ir-phi-input-seq-count inputs))]
            (let
              [inp (& (array-ref inputs.slots (+ (cast inputs.start : i64) m)))]
              (when
                (= inp.label lbl)
                (match (& inp.value)
                  [(I64 v) (when (and in-loop? (>= v 0)) (return false))]
                  [(Bool _) (when in-loop? (return false))]
                  [_ (return false)]))))]
        [_ (break)]))
    (and (> phis 0) (<= phis 2))))

;; Whether callee `cname` is a `:cold` function or fatal abort callee.
(define (cold-callee? [pi : bs.CompilerBackendProgramIndex] [cname : i64]) : bool
  (or
    (ir.compiler-ir-cold-abort-callee? cname)
    (let
      [sink-addr : i64
        (bs.compiler-backend-state-mir-data-sink-address pi.backend-state)]
      (and
        (mo.mir-data-sink-has-cold? sink-addr)
        (bo.compiler-backend-index-function-defines? pi cname)
        (mo.mir-data-sink-cold-symbol?
          sink-addr
          (& (bo.compiler-backend-function-symbol-index pi cname)))))))

;; Whether block `ins` contains a direct call to a `:cold` callee.
(define (cold-call-block?
  [pi : bs.CompilerBackendProgramIndex]
  [ins : (& ir.CompilerIrInstrSeq)]) : bool
  (for [j (it.range 0 ins.len)]
    (let
      [hit? : bool
        (match (& (array-ref ins.slots j))
          [(Call _ cname _ _) (cold-callee? pi cname)]
          [(TailCall cname _ _) (cold-callee? pi cname)]
          [(CallCAbiStoreResult p) (cold-callee? pi (deref p).name)]
          [_ false])]
      (when hit? (return true))))
  false)

;; Ball-Larus branch prediction for cold-hammock sinking: 1 predicts true arm,
;; -1 predicts false arm, 0 says nothing.
(define (hammock-branch-predict [ins : (& ir.CompilerIrInstrSeq)]) : i64
  (let
    [c : i64
      (match (& (array-ref ins.slots (- ins.len 1)))
        [(or (Branch (Var v) _ _) (TotalEnumBranch (Var v) _ _)) v]
        [_ -1])]
    (when (< c 0) (return 0))
    (let
      [i : i64 (- ins.len 2)]
      (while (>= i 0)
        (match (& (array-ref ins.slots i))
          [(BinOp dst op lhs rhs _)
            (when
              (= dst c)
              (let
                [rhs-const? : bool
                  (match rhs
                    [(or (I64 _) (Bool _) (Char _)) true]
                    [_ false])]
                [rhs-zero? : bool
                  (match rhs
                    [(I64 0) true]
                    [_ false])]
                [lhs-zero? : bool
                  (match lhs
                    [(I64 0) true]
                    [_ false])]
                (return
                  (match op
                    [(Eq) (pick rhs-const? -1 0)]
                    [(Ne) (pick rhs-const? 1 0)]
                    [(or (Lt) (Le))
                      (cond [rhs-zero? -1] [lhs-zero? 1] [else 0])]
                    [(or (Gt) (Ge))
                      (cond [rhs-zero? 1] [lhs-zero? -1] [else 0])]
                    [_ 0]))))]
          [_
            (when
              (= (ir.compiler-ir-instr-dst (& (array-ref ins.slots i))) c)
              (return 0))])
        (-= i 1)))
    0))

;; Sink large (>=16 IR instrs) cold-predicted closed hammocks inside a loop
;; past `cut` (after the hot loop body and exit) so the hot loop path stays
;; contiguous.
(define (sink-cold-hammocks!
  [nest : (&mut regalloc.CompilerRegLoopNest)]
  [seq : (& s ir.CompilerIrBlockSeq)]
  [lbls : (& lmap.Map)]
  [order : (&mut (__tl_dyn-array i64))]
  [pos : (&mut (__tl_dyn-array i64))]
  [cut : i64]) : unit
  (let
    [n : i64 seq.len]
    [inner : (__tl_dyn-array i64) (__tl_make-array i64 n)]
    [inner-sz : (__tl_dyn-array i64) (__tl_make-array i64 n)]
    [lim : i64 cut]
    [p : i64 1]
    (for [i (it.range 0 n)]
      (set! (array-ref inner i) -1)
      (set! (array-ref inner-sz i) (+ n 1)))
    (for [k (it.range 0 nest.header-count)]
      (let
        [h : i64 (array-ref nest.headers k)]
        [total : i64
          (regalloc.compiler-reg-loop-nest-header-members!
            nest
            h
            (+ nest.header-count (+ k 2)))]
        (when
          (< total (array-ref inner-sz h))
          (set! (array-ref inner h) h)
          (set! (array-ref inner-sz h) total))
        (for [m (it.range 0 total)]
          (let
            [b : i64 (array-ref nest.members m)]
            (when
              (< total (array-ref inner-sz b))
              (set! (array-ref inner b) h)
              (set! (array-ref inner-sz b) total))))))
    (while (< p lim)
      (let
        [bef : i64 (array-ref order (- p 1))]
        [h : i64 (array-ref inner bef)]
        [fst : i64 (array-ref order p)]
        [bins (blk-instrs seq bef)]
        [stop : i64 -1]
        (when
          (>= h 0)
          (match (& (array-ref bins.slots (- bins.len 1)))
            [(or (Branch _ tl fl) (TotalEnumBranch _ tl fl))
              (let
                [tb : i64 (lbl-of lbls tl)]
                [fb : i64 (lbl-of lbls fl)]
                [oth : i64
                  (cond
                    [(and (= tb fst) (!= fb fst)) fb]
                    [(and (= fb fst) (!= tb fst)) tb]
                    [else -1])]
                (when
                  (>= oth 0)
                  (let
                    [cand : i64 (array-ref pos oth)]
                    [oins (blk-instrs seq oth)]
                    [bare-jmp? : bool
                      (and
                        (= oins.len 1)
                        (match (& (array-ref oins.slots 0))
                          [(Jump _) true]
                          [_ false]))]
                    (when
                      (and
                        (>= cand (+ p 2))
                        (< cand lim)
                        (= (array-ref inner oth) h)
                        (not bare-jmp?))
                      (let
                        [ls : i64 (array-ref order (- cand 1))]
                        [lins (blk-instrs seq ls)]
                        [falls? : bool
                          (match (& (array-ref lins.slots (- lins.len 1)))
                            [(Jump jt) (= (lbl-of lbls jt) oth)]
                            [(or (Branch _ bt bf) (TotalEnumBranch _ bt bf))
                              (or
                                (= (lbl-of lbls bt) oth)
                                (= (lbl-of lbls bf) oth))]
                            [_ false])]
                        [ok : bool (not falls?)]
                        [ic : i64 0]
                        (when
                          ok
                          (for [k (it.range p cand)]
                            (let
                              [q : i64 (array-ref order k)]
                              [qi : i64 (array-ref inner q)]
                              (when
                                (or (= q h) (and (>= qi 0) (!= qi h)))
                                (set! ok false)
                                (break))
                              (for [pe
                                (it.range
                                  (array-ref nest.pred-offsets q)
                                  (array-ref nest.pred-offsets (+ q 1)))]
                                (let
                                  [pp : i64
                                    (array-ref
                                      pos
                                      (array-ref nest.pred-sources pe))]
                                  (unless
                                    (or
                                      (and (>= pp p) (< pp cand))
                                      (and (= k p) (= pp (- p 1))))
                                    (set! ok false)
                                    (break))))
                              (unless ok (break))
                              (+= ic (blk-instrs seq q).len))))
                        (when
                          (and ok (>= ic 16))
                          (let
                            [pr : i64 (hammock-branch-predict bins)]
                            (when
                              (= pr (pick (= tb fst) -1 1))
                              (set! stop cand))))
                        unit)))))]
            [_ unit]))
        (if (> stop p)
          (let
            [d : i64 (- stop p)]
            [len : i64 (- cut p)]
            [tmp : (__tl_dyn-array i64) (__tl_make-array i64 len)]
            (for [j (it.range 0 len)]
              (set! (array-ref tmp j) (array-ref order (+ p (% (+ j d) len)))))
            (for [j (it.range 0 len)]
              (set! (array-ref order (+ p j)) (array-ref tmp j))
              (set! (array-ref pos (array-ref tmp j)) (+ p j)))
            (-= lim d))
          (+= p 1))))))

;; Fill `order` (and its inverse `pos`) with the layout of `seq`: frameless
;; blocks first, then the framed ones. The Win64 unwind range covers those,
;; and --debug rows and an anchored frame hold from the prologue on.
(define (layout-blocks-core!
  [seq : (& ir.CompilerIrBlockSeq)]
  [group : (& (__tl_dyn-array i64))]
  [entry : i64]
  [lbls : (& lmap.Map)]
  [cold-arm : (& (__tl_dyn-array bool))]
  [rotate? : bool]
  [order : (&mut (__tl_dyn-array i64))]
  [pos : (&mut (__tl_dyn-array i64))]) : unit
  (let
    [n : i64 seq.len]
    [wrapped? : bool (> (array-length group) 0)]
    [has-cold? : bool (= (array-length cold-arm) n)]
    [w : i64 0]
    [cut : i64 0]
    [back? : bool false]
    [span : (__tl_dyn-array i64) (__tl_make-array i64 (+ n 1))]
    [sunk : (__tl_dyn-array bool) (__tl_make-array bool n)]
    [hot : (__tl_dyn-array bool) (__tl_make-array bool n)]
    (for [bi (it.range 0 (+ n 1))]
      (set! (array-ref span bi) 0))
    ;; IR order first: a block without a terminator keeps it whole.
    (for [bi (it.range 0 n)]
      (set! (array-ref order bi) bi)
      (set! (array-ref pos bi) bi))
    (for [bi (it.range 0 n)]
      (let
        [instrs (blk-instrs seq bi)]
        (when (< (layout-class instrs) 0) (return unit))
        (when (mark-back-span! lbls instrs bi (&mut span)) (set! back? true))))
    (for [bi (it.range 1 n)]
      (set!
        (array-ref span bi)
        (+ (array-ref span bi) (array-ref span (- bi 1)))))
    (mark-hot-entries! seq lbls (&mut hot))
    (for [bi (it.range 0 n)]
      (let
        [is-sent : bool
          (sentinel-arm? seq (& hot) bi (> (array-ref span bi) 0))]
        [is-cold : bool (and has-cold? (array-ref cold-arm bi))]
        (set! (array-ref sunk bi) (or is-sent is-cold))))
    ;; Wrapped, a frameless block that jumps to the prologue's block comes
    ;; last of the frameless ones and that block first of the framed ones, so
    ;; it falls in.
    (for [pass (it.range 0 (pick wrapped? 6 2))]
      (for [bi (it.range 0 n)]
        (let
          [ins (blk-instrs seq bi)]
          [sink? : i64
            (if (or
              (array-ref sunk bi)
              (and (> (array-ref span bi) 0) (> bi 0) (= (layout-class ins) 1)))
              1
              0)]
          (when
            (=
              (cond
                [(not wrapped?) sink?]
                [(= bi entry) 3]
                [(> (array-ref group bi) 0) (+ 4 sink?)]
                [(and
                    (> bi 0)
                    (match (& (array-ref ins.slots (- ins.len 1)))
                      [(Jump t) (= (lbl-of lbls t) entry)]
                      [_ false]))
                  2]
                [else sink?])
              pass)
            (set! (array-ref order w) bi)
            (set! (array-ref pos bi) w)
            (+= w 1))))
      (when (= pass 0) (set! cut w)))
    (when
      (and back? rotate?)
      (let
        [nest : regalloc.CompilerRegLoopNest
          (regalloc.compiler-reg-loop-nest-build-seq seq)]
        (for [k (it.range 0 nest.header-count)]
          (rotate-loop!
            (&mut nest)
            seq
            lbls
            (& sunk)
            order
            pos
            (array-ref nest.headers k)
            (+ k 1)))
        (unless
          wrapped?
          (out-of-line-loops! seq lbls order pos cut)
          (sink-cold-hammocks! (&mut nest) seq lbls order pos cut))))
    ;; A block jumping back to a block laid out after one that jumps elsewhere
    ;; moves in between to fall into it, when nothing fell into it either.
    (for [q (it.range 1 (pick wrapped? 0 n))]
      (let
        [e : i64 (array-ref order q)]
        [t : i64 (jump-dest lbls seq e)]
        [pt : i64
          (if (>= t 0)
            (array-ref pos t)
            0)]
        [a : i64 (jump-dest lbls seq (array-ref order (- q 1)))]
        [c : i64
          (if (> pt 0)
            (jump-dest lbls seq (array-ref order (- pt 1)))
            -1)]
        (when
          (and
            (not (array-ref sunk e))
            (> pt 0)
            (< pt q)
            (= (layout-class (blk-instrs seq t)) 0)
            (>= a 0)
            (!= a e)
            (>= c 0)
            (!= c t))
          (for [j (it.range 0 (- q pt))]
            (let
              [m : i64 (array-ref order (- (- q j) 1))]
              (set! (array-ref order (- q j)) m)
              (set! (array-ref pos m) (- q j))))
          (set! (array-ref order pt) e)
          (set! (array-ref pos e) pt))))))

(define (layout-blocks-for-fn!
  [pi : bs.CompilerBackendProgramIndex]
  [fn-cold? : bool]
  [rotate? : bool]
  [seq : (& ir.CompilerIrBlockSeq)]
  [group : (& (__tl_dyn-array i64))]
  [entry : i64]
  [lbls : (& lmap.Map)]
  [order : (&mut (__tl_dyn-array i64))]
  [pos : (&mut (__tl_dyn-array i64))]) : unit
  (let
    [cold-arm : (__tl_dyn-array bool)
      (if fn-cold?
        (__tl_make-array bool 0)
        (let
          [a : (__tl_dyn-array bool) (__tl_make-array bool seq.len)]
          (for [bi (it.range 0 seq.len)]
            (set!
              (array-ref a bi)
              (and (> bi 0) (cold-call-block? pi (blk-instrs seq bi)))))
          a))]
    (layout-blocks-core! seq group entry lbls (& cold-arm) rotate? order pos)))

;; The block that block `bi` ends jumping to, else -1.
(define (jump-dest
  [lbls : (& lmap.Map)]
  [seq : (& ir.CompilerIrBlockSeq)]
  [bi : i64]) : i64
  (let
    [ins (blk-instrs seq bi)]
    (match (& (array-ref ins.slots (- ins.len 1)))
      [(Jump t) (lbl-of lbls t)]
      [_ -1])))

;; Where an edge from layout position `q` enters block `t`, for the blocks laid
;; out at [s, e): 2 before them, 1 back among them, 4 at `e`, else 0.
(define (run-edge
  [pos : (& (__tl_dyn-array i64))]
  [t : i64]
  [s : i64]
  [q : i64]
  [e : i64]) : i64
  (cond
    [(< t 0) 0]
    [(< (array-ref pos t) s) 2]
    [(<= (array-ref pos t) q) 1]
    [(= (array-ref pos t) e) 4]
    [else 0]))

;; Whether the blocks laid out at [s, e) hold a loop and branch to no block
;; laid out before them, while the last of them enters the block at `e` only
;; when it ends that loop (that edge pays the `jmp` once they move away).
(define (loop-run?
  [seq : (& ir.CompilerIrBlockSeq)]
  [lbls : (& lmap.Map)]
  [order : (& (__tl_dyn-array i64))]
  [pos : (& (__tl_dyn-array i64))]
  [s : i64]
  [e : i64]) : bool
  (let
    [back? : bool false]
    (for [q (it.range s e)]
      (let
        [ins (blk-instrs seq (array-ref order q))]
        [k : i64
          (match (& (array-ref ins.slots (- ins.len 1)))
            [(Jump t) (run-edge pos (lbl-of lbls t) s q e)]
            [(or (Branch _ t f) (TotalEnumBranch _ t f))
              (bit-or
                (run-edge pos (lbl-of lbls t) s q e)
                (run-edge pos (lbl-of lbls f) s q e))]
            [(or (Return _) (TailCall _ _ _) (TailCallIndirect _ _ _)) 0]
            [_ 2])]
        (when
          (or (= (bit-and k 2) 2) (and (= q (- e 1)) (= (bit-and k 5) 4)))
          (return false))
        (when (= (bit-and k 1) 1) (set! back? true))))
    back?))

;; The layout position of the nearer later arm of the branch ending `instrs`
;; at position `p`, when it falls into neither arm; else -1.
(define (far-arm
  [lbls : (& lmap.Map)]
  [pos : (& (__tl_dyn-array i64))]
  [instrs : (& ir.CompilerIrInstrSeq)]
  [p : i64]) : i64
  (match (& (array-ref instrs.slots (- instrs.len 1)))
    [(or (Branch _ t f) (TotalEnumBranch _ t f))
      (let
        [tb : i64 (lbl-of lbls t)]
        [fb : i64 (lbl-of lbls f)]
        (when (or (< tb 0) (< fb 0)) (return -1))
        (let
          [a : i64 (array-ref pos tb)]
          [c : i64 (array-ref pos fb)]
          (cond
            [(or (= a (+ p 1)) (= c (+ p 1))) -1]
            [(and (> a p) (or (<= c p) (< a c))) a]
            [(> c p) c]
            [else -1])))]
    [_ -1]))

;; A branch that falls into neither arm while the blocks up to its nearer
;; later arm hold a loop of their own (the bounds-checked copy of a loop the
;; branch leaves, say) moves those blocks out of line, after the others below
;; position `cut`, so it falls into that arm and only that loop's exit jumps.
(define (out-of-line-loops!
  [seq : (& ir.CompilerIrBlockSeq)]
  [lbls : (& lmap.Map)]
  [order : (&mut (__tl_dyn-array i64))]
  [pos : (&mut (__tl_dyn-array i64))]
  [cut : i64]) : unit
  (let
    [lim : i64 cut]
    [p : i64 0]
    (while (< (+ p 2) lim)
      (let
        [e : i64 (far-arm lbls pos (blk-instrs seq (array-ref order p)) p)]
        (when
          (and (> e (+ p 1)) (< e lim) (loop-run? seq lbls order pos (+ p 1) e))
          (let
            [len : i64 (- lim (+ p 1))]
            [k : i64 (- e (+ p 1))]
            [run : (__tl_dyn-array i64) (__tl_make-array i64 len)]
            (for [j (it.range 0 len)]
              (set! (array-ref run j) (array-ref order (+ p 1 (% (+ j k) len)))))
            (for [j (it.range 0 len)]
              (set! (array-ref order (+ p 1 j)) (array-ref run j))
              (set! (array-ref pos (array-ref run j)) (+ p 1 j)))
            (-= lim k))))
      (+= p 1))))

;; Lay out just before each loop header `h` with Phis a block for the moves of
;; the back edge `jcc` from the last block X laid out at or after it whose
;; other arm is its layout successor, so they fall into `h` while its other
;; entries `jmp` past them (the legacy layout's copy block); `ctx.order` holds
;; -1 minus X's label there. Shrink-wrapped functions do this only where the
;; block before `h` has the frame.
(define (head-edges!
  [ctx : (&mut c LeafCtx)]
  [pi : bs.CompilerBackendProgramIndex]
  [seq : (& c ir.CompilerIrBlockSeq)]) : unit
  (let
    [n : i64 seq.len]
    [src : (__tl_dyn-array i64) (__tl_make-array i64 n)]
    [w : i64 n]
    (when
      (any? [bi (it.range 0 n)]
        (< (layout-class (blk-instrs seq bi)) 0))
      (return unit))
    (for [p (it.range 1 n)]
      (match (& (array-ref seq.slots (array-ref ctx.order p)))
        [(Block xl ins)
          (match (& (array-ref ins.slots (- ins.len 1)))
            [(or (Branch _ t f) (TotalEnumBranch _ t f))
              (for [k (it.range 0 (pick (= t f) 0 2))]
                (let
                  [h : i64 (lbl-blk ctx (pick (= k 0) t f))]
                  [ob : i64 (lbl-blk ctx (pick (= k 0) f t))]
                  (when
                    (and
                      (>= h 0)
                      (<= (array-ref ctx.pos h) p)
                      ;; A back edge in IR order too: not one out of line.
                      (<= h (array-ref ctx.order p))
                      (or
                        (and (< (+ p 1) n) (= ob (array-ref ctx.order (+ p 1))))
                        (and
                          (= h (array-ref ctx.order p))
                          (>= ob 0)
                          (not (phi-edge-moves? ctx pi seq xl ob))))
                      (> (array-ref ctx.blk-phi-end h) 0)
                      (or
                        (= (array-length ctx.wr.group) 0)
                        (=
                          (array-ref
                            ctx.wr.group
                            (array-ref ctx.order (- (array-ref ctx.pos h) 1)))
                          1))
                      (phi-edge-moves? ctx pi seq xl h))
                    (when (= (array-ref src h) 0) (+= w 1))
                    (set! (array-ref src h) (+ xl 1)))))]
            [_ unit])]))
    (let
      [order : (__tl_dyn-array i64) (__tl_make-array i64 w)]
      (set! w 0)
      (for [p (it.range 0 n)]
        (let
          [bi : i64 (array-ref ctx.order p)]
          (set! (array-ref order w) (- 0 (array-ref src bi)))
          (+= w (pick (> (array-ref src bi) 0) 1 0))
          (set! (array-ref order w) bi)
          (set! (array-ref ctx.pos bi) w)
          (+= w 1)))
      (set! ctx.order order))))

;; Whether `ins` calls, can abort, or takes fixed registers: the plan keeps
;; those clear of homes, not of the arguments frameless code still reads.
(define (frame-instr?
  [bases : i64]
  [fa : abi.CompilerRegTargetAbi]
  [pi : bs.CompilerBackendProgramIndex]
  [scan : (& ScanInfo)]
  [bi : i64]
  [ins : (& ir.CompilerIrInstr)]) : bool
  (match ins
    [(or (Call _ _ _ _) (CallIndirect _) (TailCallIndirect _ _ _)
         (CallIndirectC _) (CallCAbiStoreResult _)
         (CallIndirectCAbiStoreResult _) (SpmdCall _) (Syscall _ _)
         (CpuId _ _ _ _) (Xgetbv _ _) (CopyBytes _ _ _) (Alloc _ _)
         (AddrOf _ _ _) (Lend _ _ _) (BoundsCheck _ _ _) (VectorShuffle _))
      true]
    [(TailCall name args _)
      (let
        [none : (__tl_dyn-array i64) (__tl_make-array i64 0)]
        [ac : i64 (ir.compiler-ir-call-args-count args)]
        (not
          (direct-tail-ok?
            bases
            fa
            pi
            (array-ref scan.tail-frame bi)
            0
            scan.has-mem-param?
            name
            ac
            (call-words bases fa pi name args (& scan.var-tys) ac (&mut none)))))]
    [(BinOp _ op _ (I64 _) _)
      (or (> (divmod-kind op) 0) (const-shift-traps? bases ins))]
    [(BinOp _ op _ _ _)
      (or
        (> (divmod-kind op) 0)
        (ir.compiler-ir-binop-shift? op)
        (match op
          [(Rotr) true]
          [_ false]))]
    [_ false]))

;; The comparison before the branch that ends `ins`, when only its flags are
;; taken and its variable is never written, or -1.
(define (flags-only [scan : (& ScanInfo)] [ins : (& ir.CompilerIrInstrSeq)]) : i64
  (when (< ins.len 2) (return -1))
  (match (& (array-ref ins.slots (- ins.len 2)))
    [(BinOp d op _ _ _)
      (pick
        (and
          (ir.compiler-ir-binop-compare? op)
          (= (array-ref scan.use-counts d) 1)
          (match (& (array-ref ins.slots (- ins.len 1)))
            [(or (Branch (Var c) _ _) (TotalEnumBranch (Var c) _ _)) (= c d)]
            [_ false]))
        d
        -1)]
    [_ -1]))

;; The frameless blocks of a framed function (compiler_x64_mir_wrap). There a
;; parameter stays where the caller put it; any other variable keeps its
;; register, if it has one that is not saved. `bare` takes these homes.
(define (plan-wrap
  [b : (&mut mo.MirFnBuilder)]
  [bases : i64]
  [fa : abi.CompilerRegTargetAbi]
  [pi : bs.CompilerBackendProgramIndex]
  [seq : (& ir.CompilerIrBlockSeq)]
  [params : (& ir.CompilerIrParamSeq)]
  [scan : (& ScanInfo)]
  [regs : (& (__tl_dyn-array i64))]
  [regs1 : (& (__tl_dyn-array i64))]
  [frame : (& (__tl_dyn-array MirAddr))]
  [gdisp : (& (__tl_dyn-array i64))]
  [bare : (&mut Homes)]) : wrap.Wrap
  (let
    [n : i64 (array-length regs)]
    [w : wrap.Wrap (wrap.wrap-new n)]
    [home : (__tl_dyn-array i64) (__tl_make-array i64 n)]
    [need : (__tl_dyn-array bool) (__tl_make-array bool seq.len)]
    (for [bi (it.range 0 seq.len)]
      (let
        [ins (blk-instrs seq bi)]
        (when (< (layout-class ins) 0) (return w))
        (set!
          (array-ref need bi)
          (any? [i (it.range 0 ins.len)]
            (frame-instr? bases fa pi scan bi (& (array-ref ins.slots i)))))
        ;; The entry needs the frame, so no exit can go without.
        (when (array-ref need 0) (return w))))
    (for [v (it.range 0 n)]
      (let
        [r : i64 (array-ref regs v)]
        [vt : i64 (array-ref scan.var-tys v)]
        (when
          (or (ty-f? vt) (ty-v? vt) (grp-has-sse? vt) (xmm-reg? r))
          (return w))
        (let
          [m : i64
            (if (gp-reg? r)
              (shl 1 r)
              0)]
          (when
            (and (gp-reg? r) (grp? vt))
            (set! m (bit-or m (shl 1 (array-ref regs1 v)))))
          (set! (array-ref bare.regs v) r)
          (set! (array-ref bare.regs1 v) (array-ref regs1 v))
          (set!
            (array-ref home v)
            (pick
              (or
                (= r reg-spill)
                (and (> (array-length (deref frame)) 0) (array-ref frame v).ok)
                (!= (bit-and m (bit-not caller-gp-mask)) 0))
              -1
              m)))))
    (for [p (it.range 0 params.len)]
      (match (& (array-ref params.slots p))
        [(Param _ _ v)
          (let
            [c0 : i64 (array-ref scan.ppos (* p 2))]
            [c1 : i64 (array-ref scan.ppos (+ (* p 2) 1))]
            [g? : bool (grp? (array-ref scan.var-tys v))]
            (when (= (array-ref regs v) reg-dead) (continue))
            ;; Frameless code only reads it.
            (set! (array-ref home v) -1)
            (when
              (or
                (pos-is-mem? c0)
                (pos-is-xmm? c0)
                (and g? (pos-is-xmm? c1))
                (and
                  (array-ref scan.force-stack v)
                  (!= (array-ref scan.addr-words v) 1))
                (and g? (pos-is-gp? c0) (pos-is-stk? c1))
                (and (pos-is-stk? c0) (> (pos-stk-idx c0) 39)))
              (return w))
            (if (pos-is-stk? c0)
              (let
                [si : i64 (pos-stk-idx c0)]
                (set! (array-ref bare.regs v) reg-spill)
                (set! (array-ref bare.slots v) (+ 8 (* 8 si)))
                (set! (array-ref w.args v) (shl 1 (+ 16 si))))
              (begin
                (set!
                  (array-ref bare.regs v)
                  (abi.compiler-abi-gp-arg-register-id fa (Internal) c0))
                (set!
                  (array-ref bare.regs1 v)
                  (abi.compiler-abi-gp-arg-register-id
                    fa
                    (Internal)
                    (pick g? c1 c0)))
                (set!
                  (array-ref w.args v)
                  (bit-or
                    (shl 1 (array-ref bare.regs v))
                    (shl 1 (array-ref bare.regs1 v)))))))]))
    (for [bi (it.range 0 seq.len)]
      (let
        [d : i64 (flags-only scan (blk-instrs seq bi))]
        (when (>= d 0) (set! (array-ref home d) 0))))
    (wrap.plan! (&mut w) seq (& scan.lbl-to-blk) (&mut need) (& home))
    (when
      (> (array-length w.group) 0)
      (let
        [free : i64 (bit-and caller-gp-mask (bit-not w.used))]
        [none : (__tl_dyn-array MirAddr) (__tl_make-array MirAddr n)]
        (for [v (it.range 0 n)]
          (set! (array-ref none v) (no-addr)))
        (set! bare.used w.used)
        (set! bare.s1 (first-free free))
        ;; Without a scratch register frameless code may not lower: keep the
        ;; frame then rather than lose the function to text.
        (when (< bare.s1 0) (return (wrap.wrap-new 0)))
        (set! bare.s2 (first-free (bit-and free (- free 1))))
        (set!
          bare.daddr
          (defer-scan
            b
            pi
            bases
            seq
            n
            true
            (& bare.regs)
            (& (word1-regs (& scan.var-tys) (& bare.regs) (& bare.regs1)))
            (& scan.use-counts)
            (& none)
            (& bare.slots)
            gdisp))))
    w))

;; `regs[bi][ii]`: the registers busy at instruction `ii` of block `bi`, the
;; homes of every value live into or defined there (both words of a pair, the
;; address registers of a deferred value) and, at a block's end, those of the
;; phis its edges write; `fixed-regs` above bit 16. A -O2 plan gives one
;; register to values never live together: the walk counts per register.
;; Empty when the whole function has two scratch registers.
(defstruct Busy
  (regs (__tl_dyn-array (__tl_dyn-array i64)))
  ;; The homes of the whole function.
  (used i64))

(define (busy-none) : Busy
  (Busy (__tl_make-array (__tl_dyn-array i64) 0) 0))

(define fuse-span : i64
  5)

(define (reg-bit [r : i64]) : i64
  (if (and (>= r 0) (< r 16))
    (shl 1 r)
    0))

;; Registers `r0` and `r1` a byte each, one above the register; 0 for none.
(define (reg-pair [r0 : i64] [r1 : i64]) : i64
  (bit-or
    (pick (= (reg-bit r0) 0) 0 (+ r0 1))
    (shl (pick (= (reg-bit r1) 0) 0 (+ r1 1)) 8)))

(define (pair-mask [p : i64]) : i64
  (bit-or (reg-bit (- (bit-and p 0xff) 1)) (reg-bit (- (shr p 8) 1))))

;; Add `d` to the live count of the registers of pair `p`: `live` with those
;; whose count is above zero.
(define (busy-count!
  [cnt : (&mut (__tl_dyn-array i64))]
  [p : i64]
  [d : i64]
  [live : i64]) : i64
  (let
    [l : i64 live]
    (for [k (it.range 0 2)]
      (let
        [r : i64 (- (bit-and (shr p (* k 8)) 0xff) 1)]
        (when
          (>= r 0)
          (set! (array-ref cnt r) (+ (array-ref cnt r) d))
          (set!
            l
            (if (> (array-ref cnt r) 0)
              (bit-or l (shl 1 r))
              (bit-and l (bit-not (shl 1 r))))))))
    l))

(define (busy-build
  [ctx : (& LeafCtx)]
  [seq : (& ir.CompilerIrBlockSeq)]
  [blocks : (& ir.CompilerIrBlockList)]
  [vars : i64]) : Busy
  (when (>= ctx.s2 0) (return (busy-none)))
  (let
    [lv : live.CompilerFunctionLiveness
      (live.compiler-live-analyze-blocks-edge-precise blocks vars)]
    [g1 : (__tl_dyn-array i64)
      (word1-regs (& ctx.tys) (& ctx.regs) (& ctx.regs1))]
    [hm : (__tl_dyn-array i64) (__tl_make-array i64 vars)]
    [wb : i64 (live.compiler-live-set-word-bits)]
    ;; `bi + 1` while live in the walk of block `bi`.
    [on : (__tl_dyn-array i64) (__tl_make-array i64 vars)]
    [out : (__tl_dyn-array (__tl_dyn-array i64))
      (__tl_make-array (__tl_dyn-array i64) seq.len)]
    (for [v (it.range 0 vars)]
      (let
        [a : MirAddr (array-ref ctx.daddr v)]
        (set!
          (array-ref hm v)
          (if a.ok
            (reg-pair a.base a.idx)
            (reg-pair (array-ref ctx.regs v) (array-ref g1 v))))))
    (for [bi (it.range 0 seq.len)]
      (let
        [ins (blk-instrs seq bi)]
        [regs : (__tl_dyn-array i64) (__tl_make-array i64 ins.len)]
        [lo (live.compiler-live-function-block-live-out-borrow (& lv) bi)]
        [k : i64 (- ins.len 1)]
        [m : i64 0]
        [lm : i64 0]
        [cnt : (__tl_dyn-array i64) (__tl_make-array i64 16)]
        [to : ir.CompilerIrIdList (ir.compiler-ir-id-list-new)]
        (for [wi (it.range 0 (array-length lo.words))]
          (for [j (it.range 0 (pick (= (array-ref lo.words wi) 0) 0 wb))]
            (let
              [v : i64 (+ (* wi wb) j)]
              (when
                (!= (bit-and (array-ref lo.words wi) (shl 1 j)) 0)
                (set! (array-ref on v) (+ bi 1))
                (set! lm (busy-count! (&mut cnt) (array-ref hm v) 1 lm))))))
        (ir.compiler-ir-instr-labels-into!
          (& (array-ref ins.slots k))
          (&mut to))
        (for [e (it.range 0 to.len)]
          (let
            [d : i64 (lbl-blk ctx (array-ref to.slots e))]
            (for [p
              (it.range 0 (pick (>= d 0) (array-ref ctx.blk-phi-end d) 0))]
              (let
                [di (blk-instrs seq d)]
                [pd : i64 (ir.compiler-ir-instr-dst (& (array-ref di.slots p)))]
                (when
                  (>= pd 0)
                  (set! m (bit-or m (pair-mask (array-ref hm pd)))))))))
        ;; What is live out of an instruction is live into it or defined there.
        (while (>= k 0)
          (let
            [in (& (array-ref ins.slots k))]
            [d : i64 (ir.compiler-ir-instr-dst in)]
            [n : i64 (live.compiler-live-instr-use-ids-nophi! in)]
            [ids : (__tl_dyn-array i64) (live.compiler-live-instr-ids)]
            (when (< n 0) (return (busy-none)))
            (when
              (>= d 0)
              (set! m (bit-or m (pair-mask (array-ref hm d))))
              (when
                (= (array-ref on d) (+ bi 1))
                (set! (array-ref on d) 0)
                (set! lm (busy-count! (&mut cnt) (array-ref hm d) -1 lm))))
            (for [u (it.range 0 n)]
              (let
                [v : i64 (array-ref ids u)]
                (unless
                  (= (array-ref on v) (+ bi 1))
                  (set! (array-ref on v) (+ bi 1))
                  (set! lm (busy-count! (&mut cnt) (array-ref hm v) 1 lm)))))
            (set!
              (array-ref regs k)
              (bit-or (bit-or m lm) (shl (fixed-regs in) 16)))
            (set! m 0)
            (-= k 1)))
        (set! (array-ref out bi) regs)))
    (Busy out ctx.used)))

;; Registers the lowering of `ins` names besides its homes, kept from scratch.
(define (fixed-regs [ins : (& ir.CompilerIrInstr)]) : i64
  (match ins
    [(BinOp _ op _ _ _)
      (pick
        (> (divmod-kind op) 0)
        ar-div-mask
        (pick (ir.compiler-ir-binop-shift? op) (shl 1 r-rcx) 0))]
    [(or (CallIndirect _) (TailCallIndirect _ _ _) (CallIndirectC _)
         (CallCAbiStoreResult _) (CallIndirectCAbiStoreResult _) (SpmdCall _)
         (Syscall _ _) (CpuId _ _ _ _) (Xgetbv _ _))
      caller-gp-mask]
    [_ 0]))

;; What is busy at instructions `lo` until `hi` of block `bi`.
(define (busy-at [busy : (& Busy)] [bi : i64] [lo : i64] [hi : i64]) : i64
  (let
    [regs (& (array-ref busy.regs bi))]
    [m : i64 0]
    (for [k
      (it.range lo (pick (< hi (array-length regs)) hi (array-length regs)))]
      (set! m (bit-or m (array-ref regs k))))
    m))

;; Scratch for the code of instructions `lo` until `hi` of block `bi`: what no
;; home there holds and no instruction there names, caller-saved or saved
;; already.
(define (scratch-at!
  [ctx : (&mut LeafCtx)]
  [busy : (& Busy)]
  [bi : i64]
  [lo : i64]
  [hi : i64]) : unit
  (let
    [regs (& (array-ref busy.regs bi))]
    [m : i64 (busy-at busy bi lo hi)]
    [saved : i64 (bit-and busy.used callee-gp-mask)]
    [free : i64
      (bit-and (bit-or caller-gp-mask saved) (bit-not (bit-or m (shr m 16))))]
    (set! ctx.used (bit-or (bit-and m 0xffff) saved))
    ;; Busy at `lo` but not after it (nothing past a block's last instruction).
    (set!
      ctx.dying
      (if (< (+ lo 1) (array-length regs))
        (bit-and
          (bit-and (array-ref regs lo) (bit-not (array-ref regs (+ lo 1))))
          0xffff)
        0))
    (set! ctx.s1 (first-free free))
    (set! ctx.s2 (first-free (bit-and free (- free 1))))))

(define (phi-cycle? [pm : (& ParMoves)] [start : i64]) : bool
  (let
    [at : i64 start]
    (for [_ (it.range 0 pm.lcnt)]
      (let
        [k : i64 (array-ref pm.loc (+ at 2))]
        [v : i64 (array-ref pm.loc (+ at 3))]
        [next : i64 -1]
        (for [j (it.range 0 pm.lcnt)]
          (let
            [b : i64 (* j 4)]
            (when
              (loc-same? k v (array-ref pm.loc b) (array-ref pm.loc (+ b 1)))
              (set! next b)
              (break))))
        (when (or (< next 0) (= next at)) (return false))
        (when (= next start) (return true))
        (set! at next)))
    false))

(define (return-swap?
  [ctx : (& c LeafCtx)]
  [pi : bs.CompilerBackendProgramIndex]
  [seq : (& c ir.CompilerIrBlockSeq)]
  [to : i64]) : bool
  (let
    [at : i64 (thread-jump ctx pi seq to)]
    (and
      (ret-blk? ctx seq at)
      (match (blk-only seq ctx at)
        [(Return (Some (Var id)))
          (and
            (= (array-ref ctx.regs id) abi.compiler-reg-id-rdx)
            (= (array-ref ctx.regs1 id) r-rax))]
        [_ false]))))

(define (phi-scratch
  [ctx : (& c LeafCtx)]
  [pi : bs.CompilerBackendProgramIndex]
  [seq : (& c ir.CompilerIrBlockSeq)]
  [from : i64]
  [to : i64]) : i64
  (let
    [n : i64 (array-ref ctx.blk-phi-end to)]
    (when (or (= n 0) (>= (head-edge ctx from to) 0)) (return 0))
    (let
      [pm : ParMoves (par-new (* 2 n))]
      [need : i64 0]
      (unless (collect-phi-moves! (&mut pm) ctx pi seq from to) (return 3))
      (for [i (it.range 0 pm.ccnt)]
        (let
          [k : i64 (* i 3)]
          [dk : i64 (array-ref pm.cmeta k)]
          (when
            (or (= dk 1) (= dk 3))
            (match (const-val (& (array-ref pm.cval i)))
              [(Some v)
                (unless
                  (imm32? (norm-imm v (array-ref pm.cmeta (+ k 2))))
                  (set! need 1))]
              [_ (set! need 1)]))))
      (for [i (it.range 0 pm.lcnt)]
        (let
          [k : i64 (* i 4)]
          [dk : i64 (array-ref pm.loc k)]
          [sk : i64 (array-ref pm.loc (+ k 2))]
          [slot-copy? : bool
            (and (or (= dk 1) (= dk 3)) (or (= sk 1) (= sk 3)))]
          (unless
            (loc-same?
              dk
              (array-ref pm.loc (+ k 1))
              sk
              (array-ref pm.loc (+ k 3)))
            (cond
              [(and
                (or slot-copy? (= need 0))
                (> pm.lcnt 1)
                (phi-cycle? (& pm) k))
                (when slot-copy? (return 2))
                (set! need 1)]
              [slot-copy? (set! need 1)]
              [else unit]))))
      need)))

(define (plan-store-save!
  [g : (&mut ScalarGroup)]
  [ctx : (& LeafCtx)]
  [ins : (& ir.CompilerIrInstrSeq)]
  [s1 : (&mut i64)]
  [s2 : (&mut i64)]) : bool
  (when (or (= ctx.emerg-off no-slot) (!= g.end (+ g.first 2))) (return false))
  (match (& g.op)
    [(WriteMem v _ _)
      (let
        [d : i64 (ir.compiler-ir-instr-dst (& (array-ref ins.slots g.first)))]
        [dr : i64 (array-ref ctx.regs d)]
        [separate? : bool
          (or (!= g.ipre no-slot) (and (!= g.pre no-slot) (= dr g.addr.idx)))]
        [avoid : i64 (bit-or (reg-bit g.addr.base) (reg-bit g.addr.idx))]
        [source : i64
          (match v
            [(Var id) (home-mask ctx id)]
            [_ 0])]
        [pool : i64
          (bit-and
            caller-gp-mask
            (bit-not
              (bit-or
                (bit-or avoid source)
                (bit-or (home-mask ctx d) (reg-bit (deref s1))))))]
        (when
          (if separate?
            (and (>= dr 0) (>= (deref s1) 0))
            (or (>= dr 0) (>= (deref s1) 0)))
          (return false))
        (when
          (< (deref s1) 0)
          (set! (deref s1) (first-free pool))
          (set! g.save (reg-bit (deref s1)))
          (set! pool (bit-and pool (- pool 1))))
        (when
          (> g.scratch 1)
          (set! (deref s2) (first-free pool))
          (set! g.save (bit-or g.save (reg-bit (deref s2)))))
        (and (>= (deref s1) 0) (or (= g.scratch 1) (>= (deref s2) 0))))]
    [_ false]))

(define (reserve-scalar!
  [g : (&mut ScalarGroup)]
  [ctx : (&mut c LeafCtx)]
  [pi : bs.CompilerBackendProgramIndex]
  [seq : (& c ir.CompilerIrBlockSeq)]
  [busy : (& Busy)]
  [bi : i64]
  [local? : bool]
  [later : i64]) : bool
  (let
    [s1 : i64 ctx.s1]
    [s2 : i64 ctx.s2]
    [used : i64 ctx.used]
    [branch? : bool
      (match (& g.op)
        [(or (Compare _ _ _ _ _ _) (FloatCompare _ _))
          (match (& g.sink)
            [(ToBranch _ _) true]
            [_ false])]
        [_ false])]
    (when
      (or (> g.scratch 2) (!= (bit-and (shr g.fixed 16) ctx.used-xmm) 0))
      (return false))
    (when
      (and local? (or branch? (> g.scratch 0)))
      (let
        [m : i64 (busy-at busy bi g.first g.end)]
        [saved : i64 (bit-and busy.used callee-gp-mask)]
        [free : i64
          (bit-and
            (bit-or caller-gp-mask saved)
            (bit-not (bit-or m (shr m 16))))]
        (set! used (bit-or (bit-and m 0xffff) saved))
        (when
          (and
            (!= (bit-and g.fixed (shl 1 r-r9)) 0)
            (= (bit-and free (shl 1 r-r9)) 0))
          (set! g.fixed 0))
        (when
          (!= later 0)
          (let
            [preferred : i64
              (bit-and free (bit-not (bit-or later (shr later 16))))]
            (when (and (!= free 0) (= preferred 0)) (return false))
            (set! free preferred)))
        (set! s1 (first-free free))
        (set! s2 (first-free (bit-and free (- free 1))))))
    (when
      (and
        branch?
        (= ctx.emerg-off no-slot)
        (or
          (< s2 0)
          (and (grp? ctx.ret-ty) (= s1 r-rax) (= s2 abi.compiler-reg-id-rdx))))
      (match (& g.sink)
        [(ToBranch tb fb)
          (let
            [from : i64 (blk-label seq bi)]
            (when
              (and
                (grp? ctx.ret-ty)
                (= (group-ret-kind ctx.ret-ty 0) 0)
                (= (group-ret-kind ctx.ret-ty 1) 0)
                (or (< s1 0) (= s1 r-rax) (= s1 abi.compiler-reg-id-rdx))
                (or (return-swap? ctx pi seq tb) (return-swap? ctx pi seq fb)))
              (return false))
            (when
              (< s2 0)
              (need-gp! g (phi-scratch ctx pi seq from tb))
              (need-gp! g (phi-scratch ctx pi seq from fb))))]
        [_ unit]))
    (when (> g.scratch 2) (return false))
    (when
      (or (and (> g.scratch 0) (< s1 0)) (and (> g.scratch 1) (< s2 0)))
      (unless
        (plan-store-save! g ctx (blk-instrs seq bi) (&mut s1) (&mut s2))
        (return false)))
    (when (= g.addr.base reg-spill) (set! g.addr.base s1))
    (when
      (= g.addr.idx reg-spill)
      (set! g.addr.idx (pick (= g.addr.base s1) s2 s1)))
    (when
      (and
        (not local?)
        (!= (bit-and g.fixed (shl 1 r-r9)) 0)
        (= (bit-and (ctx-free-mask ctx) (shl 1 r-r9)) 0))
      (set! g.fixed 0))
    (set! ctx.used used)
    (set! ctx.s1 s1)
    (set! ctx.s2 s2)
    true))

(defmacro (swap! [a : Expr] [b : Expr]) : Expr
  `(let
    [old ,a]
    (set! ,a ,b)
    (set! ,b old)))

(define (emerg-ins-ok? [ctx : (& LeafCtx)] [ins : (& ir.CompilerIrInstr)]) : bool
  (match ins
    [(or (AddrOf _ _ _) (Lend _ _ _) (Store _ _ _) (EntryArgc _) (EntryArgv _)
         (EntryEnvp _) (BinOp _ _ _ _ _) (UnOp _ _ _ _) (Select _) (Load _ _ _)
         (StorePtr _ _ _) (StoreOwned _ _ _) (Gep _ _ _ _) (Cast _ _ _ _)
         (CopyBytes _ _ _) (BoundsCheck _ _ _) (VectorLoad _ _ _ _ _)
         (VectorStore _) (Splat _ _ _ _) (TailMask _ _ _ _) (LaneId _ _ _)
         (MaskReduce _ _ _ _) (VectorReduce _ _ _ _ _) (VectorPrefix _)
         (GatherLoad _) (VectorShuffle _))
      true]
    ;; Not while its lane buffer is the emergency bytes.
    [(or (PredicatedLoad _) (PredicatedStore _))
      (!= ctx.lane-off ctx.emerg-off)]
    [(or (Mov dst _ _) (Bitcast dst _ _ _))
      (not (grp? (array-ref ctx.tys dst)))]
    [_ false]))

(define (emerg-avoid [ctx : (& LeafCtx)] [ins : (& ir.CompilerIrInstr)]) : i64
  (let
    [n : i64 (live.compiler-live-instr-use-ids-nophi! ins)]
    (when (< n 0) (return -1))
    (let
      [ids : (__tl_dyn-array i64) (live.compiler-live-instr-ids)]
      [dst : i64 (ir.compiler-ir-instr-dst ins)]
      [m : i64
        (bit-or
          (bit-or (fixed-regs ins) (bit-or (shl 1 r-rsp) (shl 1 r-rbp)))
          (if (>= dst 0)
            (home-mask ctx dst)
            0))]
      (for [u (it.range 0 n)]
        (let
          [v : i64 (array-ref ids u)]
          (when (>= v 0) (set! m (bit-or m (home-mask ctx v))))))
      m)))

;; After an emergency retry succeeds, drop any adjacent restore/save pairs at
;; `i0` where `ii-1` just restored `reg` from `off(%rsp)` and `ii` immediately
;; saved the same `reg` back to `off(%rsp)`. Never mutates below `i0` during
;; speculative retries, so an aborted `t=0` cannot overwrite `b.instrs[i0-1]`.
(define (emerg-coalesce-at!
  [b : (&mut mo.MirFnBuilder)]
  [blk-start : i64]
  [i0 : i64]
  [saves : i64]) : unit
  (let
    [drop : i64 0]
    (while (and (< drop saves) (> (- i0 drop) blk-start))
      (let
        [prev : mo.MirInstr (array-ref b.instrs.slots (- i0 (+ drop 1)))]
        [save : mo.MirInstr (array-ref b.instrs.slots (+ i0 drop))]
        (if (and
          (= (cast prev.op : i64) mo.mir-op-load)
          (= (cast prev.width : i64) 8)
          (= (cast prev.flags : i64) 0)
          (= (cast prev.src1 : i64) r-rsp)
          (= (cast prev.src2 : i64) no-reg)
          (= (cast save.op : i64) mo.mir-op-store-r)
          (= (cast save.width : i64) 8)
          (= (cast save.src1 : i64) r-rsp)
          (= (cast save.src2 : i64) (cast prev.dst : i64))
          (= save.imm prev.imm))
          (+= drop 1)
          (break))))
    (when
      (> drop 0)
      (let
        [dst0 : i64 (- i0 drop)]
        [src0 : i64 (+ i0 drop)]
        [cnt : i64 (- b.instrs.len src0)]
        (for [k (it.range 0 cnt)]
          (set!
            (array-ref b.instrs.slots (+ dst0 k))
            (array-ref b.instrs.slots (+ src0 k))))
        (-= b.instrs.len (* 2 drop))
        (let
          [lc : i64 (mo.mir-fn-builder-loc-cursor b dst0)]
          (when
            (< lc b.locs.len)
            (let
              [_end : i64 (mo.mir-fn-builder-remap-locs! b lc i0 dst0)]
              (mo.mir-fn-builder-unique-locs! b lc))))))))

(define (try-lower-emerg!
  [b : (&mut mo.MirFnBuilder)]
  [ctx : (&mut c LeafCtx)]
  [fa : abi.CompilerRegTargetAbi]
  [plan : bs.CompilerBackendRuntimePlan]
  [pi : bs.CompilerBackendProgramIndex]
  [seq : (& c ir.CompilerIrBlockSeq)]
  [tramps : (&mut phi_tramps.Vec)]
  [clob : (&mut ClobberAcc)]
  [dlbl : i64]
  [ins : (& c ir.CompilerIrInstrSeq)]
  [ii : i64]
  [cur : i64]
  [blk-start : i64]
  [i0 : i64]
  [r0 : i64]
  [k0 : i64]
  [tr0 : i64]
  [cl0 : ClobberAcc]) : i64
  (let
    [ir-ins (& (array-ref ins.slots ii))]
    (when
      (or
        (= ctx.emerg-off no-slot)
        (>= ctx.s2 0)
        (not (emerg-ins-ok? (& (deref ctx)) ir-ins)))
      (return -1))
    (let
      [avoid : i64 (emerg-avoid (& (deref ctx)) ir-ins)]
      (when (< avoid 0) (return -1))
      (let
        [os1 : i64 ctx.s1]
        [os2 : i64 ctx.s2]
        [pool : i64
          (bit-and caller-gp-mask (bit-not (bit-or avoid (reg-bit os1))))]
        [e1 : i64 (first-free pool)]
        [e2 : i64
          (if (>= e1 0)
            (first-free (bit-and pool (bit-not (reg-bit e1))))
            -1)]
        [tries : i64
          (if (< os1 0)
            2
            1)]
        (for [t (it.range 0 tries)]
          (let
            [b1 : i64
              (if (< os1 0)
                e1
                -1)]
            [b2 : i64
              (if (< os1 0)
                (pick (= t 1) e2 -1)
                e1)]
            (when (or (and (< os1 0) (< b1 0)) (and (= t 1) (< b2 0))) (break))
            (when (and (>= os1 0) (< b2 0)) (break))
            (set! b.instrs.len i0)
            (set! b.rows.len r0)
            (set! b.thunk-keys.len k0)
            (set! b.thunk-bodies.len k0)
            (set! tramps.len tr0)
            (set! (deref clob) cl0)
            (let
              [off1 : i64 ctx.emerg-off]
              [off2 : i64 (+ ctx.emerg-off (pick (>= b1 0) 8 0))]
              [saves : i64 (+ (pick (>= b1 0) 1 0) (pick (>= b2 0) 1 0))]
              (when (>= b1 0) (rsp-store-r! b b1 off1) (set! ctx.s1 b1))
              (when (>= b2 0) (rsp-store-r! b b2 off2) (set! ctx.s2 b2))
              (set! ctx.no-fuse? true)
              (let
                [nxt : i64
                  (lower-ins!
                    b
                    (& (deref ctx))
                    fa
                    plan
                    pi
                    seq
                    tramps
                    clob
                    dlbl
                    ins
                    ii
                    cur)]
                (set! ctx.no-fuse? false)
                (set! ctx.s1 os1)
                (set! ctx.s2 os2)
                (when
                  (= nxt (+ ii 1))
                  (when (>= b2 0) (rsp-load! b b2 off2))
                  (when (>= b1 0) (rsp-load! b b1 off1))
                  (emerg-coalesce-at! b blk-start i0 saves)
                  (return nxt))))))
        -1))))

;; Lower block instructions from `dbi0` starting at `ii0`, replacing up to
;; `dups0` trailing jumps into small target blocks (`dup-target`) with copies.
;; At -O0 (`o0?`) an instruction without a location of its own leaves the line
;; of one that emitted no code (a constant, a folded load) to the code it emits,
;; and one fused with later instructions takes the first location these have.
(define (lower-blk-loop!
  [b : (&mut mo.MirFnBuilder)]
  [group : (&mut ScalarGroup)]
  [ctx : (&mut c LeafCtx)]
  [busy : (& Busy)]
  [per-ins? : bool]
  [bare? : bool]
  [dbg? : bool]
  [o0? : bool]
  [fa : abi.CompilerRegTargetAbi]
  [plan : bs.CompilerBackendRuntimePlan]
  [pi : bs.CompilerBackendProgramIndex]
  [seq : (& c ir.CompilerIrBlockSeq)]
  [tramps : (&mut phi_tramps.Vec)]
  [clob : (&mut ClobberAcc)]
  [ispans : (& ir.CompilerSourceSpansInstrEntryList)]
  [span-index : (& bs.CompilerBackendSourceSpanIndex)]
  [floc : i64]
  [blk-start : i64]
  [cur : i64]
  [cur-p : i64]
  [dbi0 : i64]
  [ii0 : i64]
  [dups0 : i64]
  [seen0 : i64]
  [seen1-in : i64]
  [need-emerg : (&mut bool)]
  [fail-reason : (&mut i64)]) : bool
  (let
    [dbi : i64 dbi0]
    [dlbl : i64 (blk-label seq dbi0)]
    [ii : i64 ii0]
    [dups : i64 dups0]
    [seen1 : i64 seen1-in]
    [loc-mark : i64 b.locs.len]
    [local? : bool (and per-ins? (not bare?))]
    [di (blk-instrs seq dbi)]
    (while (< ii di.len)
      (when
        dbg?
        (let
          [loc : i64
            (dbg-instr-loc
              span-index
              ispans
              ctx.fname
              floc
              (& (array-ref di.slots ii)))]
          (unless
            (and o0? (= loc floc) (mo.mir-fn-builder-loc-open? b loc-mark))
            (mo.mir-fn-builder-note-loc! b loc))))
      (let
        [nxt : i64 -2]
        [i0 : i64 b.instrs.len]
        (when
          (and (< (+ ii 1) di.len) (match-scalar! group b ctx pi di ii))
          (when
            (reserve-scalar!
              group
              ctx
              pi
              seq
              busy
              dbi
              local?
              (if (and
                local?
                (> group.scratch 0)
                (< group.end (+ ii fuse-span)))
                (busy-at busy dbi group.end (+ ii fuse-span))
                0))
            (if (= group.save 0)
              (emit-scalar! b ctx pi seq tramps dlbl cur group)
              (let
                [save1? : bool (!= (bit-and group.save (reg-bit ctx.s1)) 0)]
                [save2? : bool (!= (bit-and group.save (reg-bit ctx.s2)) 0)]
                [off2 : i64 (+ ctx.emerg-off (pick save1? 8 0))]
                (when save1? (rsp-store-r! b ctx.s1 ctx.emerg-off))
                (when save2? (rsp-store-r! b ctx.s2 off2))
                (emit-scalar! b ctx pi seq tramps dlbl cur group)
                (when save2? (rsp-load! b ctx.s2 off2))
                (when save1? (rsp-load! b ctx.s1 ctx.emerg-off))
                (emerg-coalesce-at!
                  b
                  blk-start
                  i0
                  (+ (pick save1? 1 0) (pick save2? 1 0)))))
            (set! nxt group.end)))
        (when
          (= nxt -2)
          (let
            [tk : i64 (bt-tail ctx di ii)]
            [base-hi : i64
              (if (and local? (!= (fixed-regs (& (array-ref di.slots ii))) 0))
                (+ ii 1)
                (+ ii fuse-span))]
            [hi : i64
              (if (>= tk 0)
                (bt-end di tk)
                base-hi)]
            [r0 : i64 b.rows.len]
            [k0 : i64 b.thunk-keys.len]
            [tr0 : i64 tramps.len]
            [cl0 : ClobberAcc (deref clob)]
            (when local? (scratch-at! ctx busy dbi ii hi))
            (when
              (>= tk 0)
              (set! nxt (try-bt! b ctx pi seq tramps dlbl di ii tk cur))
              (when
                (= nxt -2)
                (set! hi base-hi)
                (when local? (scratch-at! ctx busy dbi ii hi))))
            (when
              (= nxt -2)
              (set!
                nxt
                (lower-ins! b ctx fa plan pi seq tramps clob dlbl di ii cur)))
            ;; Narrow an over-wide fusion window to exact single-instruction liveness
            ;; before asking for an emergency scratch slot.
            (when
              (and (< nxt 0) local? (> hi (+ ii 1)))
              (set! b.instrs.len i0)
              (set! b.rows.len r0)
              (set! b.thunk-keys.len k0)
              (set! b.thunk-bodies.len k0)
              (set! tramps.len tr0)
              (set! (deref clob) cl0)
              (set! hi (+ ii 1))
              (scratch-at! ctx busy dbi ii hi)
              (set! ctx.no-fuse? true)
              (set!
                nxt
                (lower-ins! b ctx fa plan pi seq tramps clob dlbl di ii cur))
              (set! ctx.no-fuse? false))
            ;; The retry with an emergency slot plans no frameless blocks.
            (when
              (< nxt 0)
              (if (= ctx.emerg-off no-slot)
                (set! (deref need-emerg) true)
                (set!
                  nxt
                  (try-lower-emerg!
                    b
                    ctx
                    fa
                    plan
                    pi
                    seq
                    tramps
                    clob
                    dlbl
                    di
                    ii
                    cur
                    blk-start
                    i0
                    r0
                    k0
                    tr0
                    cl0))))
            (when
              (< nxt 0)
              (when
                (= ctx.emerg-off ctx.lane-off)
                (set! (deref need-emerg) true))
              (set!
                (deref fail-reason)
                (at-instr fb-lower-scratch-guard dbi ii))
              (return false))))
        (when
          (and dbg? o0? (> nxt (+ ii 1)))
          (for [k (it.range ii nxt)]
            (let
              [loc : i64
                (dbg-instr-loc
                  span-index
                  ispans
                  ctx.fname
                  floc
                  (& (array-ref di.slots k)))]
              (when
                (!= loc floc)
                (when (> k ii) (mo.mir-fn-builder-relocate! b i0 floc loc))
                (break)))))
        (set! ii nxt))
      (when
        (and (> dups 0) (= ii di.len))
        (let
          [t : i64 (dup-target ctx pi seq b blk-start cur-p dbi)]
          (when
            (and (>= t 0) (!= t seen0) (!= t seen1))
            (-= dups 1)
            (set! seen1 dbi)
            (-= b.instrs.len 1)
            (set! dbi t)
            (set! di (blk-instrs seq t))
            (set! dlbl (blk-label seq t))
            (set! ii (array-ref ctx.blk-phi-end t))
            (set! ctx.in-hoist? (= t ctx.hoist-loop))))))
    true))

;; Hoist wide 64-bit BinOp immediates out of a single-block leaf self-loop
;; entered through one dedicated Jump preheader, using registers unused in the
;; loop (leaving two scratches free) and pinning them in `busy.regs[bi]`.
(define (hoist-loop-consts!
  [ctx : (&mut c LeafCtx)]
  [busy : (&mut Busy)]
  [seq : (& c ir.CompilerIrBlockSeq)]) : unit
  (when (or ctx.cold? (> (array-length ctx.wr.group) 0)) (return unit))
  (let
    [per-ins? : bool (> (array-length busy.regs) 0)]
    [best-bi : i64 -1]
    [best-cnt : i64 0]
    [best-mask : i64 0]
    [best-regs : (Array i64 4) (array 0 0 0 0)]
    [best-vals : (Array i64 4) (array 0 0 0 0)]
    [saved : i64
      (bit-and
        (if per-ins?
          busy.used
          ctx.used)
        callee-gp-mask)]
    [to : ir.CompilerIrIdList (ir.compiler-ir-id-list-new)]
    (for [bi (it.range 1 seq.len)]
      (match (& (array-ref seq.slots bi))
        [(Block blbl ins)
          (when (< ins.len 2) (continue))
          (let
            [self? : bool
              (match (& (array-ref ins.slots (- ins.len 1)))
                [(or (Branch _ t f) (TotalEnumBranch _ t f))
                  (and (!= t f) (or (= t blbl) (= f blbl)))]
                [_ false])]
            (unless self? (continue))
            (let
              [ok? : bool true]
              [vals : (Array i64 4) (array 0 0 0 0)]
              [vcnt : i64 0]
              [fixed : i64 0]
              (for [k (it.range 0 ins.len)]
                (let
                  [in (& (array-ref ins.slots k))]
                  (when
                    (match in
                      [(or (Call _ _ _ _) (TailCall _ _ _) (CallIndirect _)
                           (TailCallIndirect _ _ _) (CallIndirectC _)
                           (CallCAbiStoreResult _)
                           (CallIndirectCAbiStoreResult _) (SpmdCall _)
                           (Syscall _ _) (CpuId _ _ _ _) (Xgetbv _ _)
                           (BoundsCheck _ _ _) (CopyBytes _ _ _) (Alloc _ _)
                           (AddrOf _ _ _) (Lend _ _ _) (VectorShuffle _))
                        true]
                      [_ false])
                    (set! ok? false)
                    (break))
                  (set! fixed (bit-or fixed (fixed-regs in)))
                  (match in
                    [(BinOp d op _ rhs _)
                      (when
                        (and
                          (< vcnt 4)
                          (>= (alu-kind op) 0)
                          (= (ty-w (array-ref ctx.tys d)) 8))
                        (match (const-val (resolve-val ctx rhs))
                          [(Some raw)
                            (when
                              (not (imm32? raw))
                              (let
                                [seen? : bool false]
                                (for [j (it.range 0 vcnt)]
                                  (when
                                    (= (array-ref vals j) raw)
                                    (set! seen? true)))
                                (unless
                                  seen?
                                  (set! (array-ref vals vcnt) raw)
                                  (+= vcnt 1))))]
                          [(None) unit]))]
                    [_ unit])))
              (when (or (not ok?) (<= vcnt best-cnt)) (continue))
              ;; Require a single outside predecessor ending in a Jump or Branch.
              (let
                [preds : i64 0]
                [pre-ok? : bool false]
                (for [k (it.range 0 seq.len)]
                  (when (= k bi) (continue))
                  (let
                    [kins (blk-instrs seq k)]
                    [term (& (array-ref kins.slots (- kins.len 1)))]
                    (set! to.len 0)
                    (ir.compiler-ir-instr-labels-into! term (&mut to))
                    (for [e (it.range 0 to.len)]
                      (when
                        (= (array-ref to.slots e) blbl)
                        (+= preds 1)
                        (set!
                          pre-ok?
                          (match term
                            [(Jump tl) (= tl blbl)]
                            [(or (Branch _ t f) (TotalEnumBranch _ t f))
                              (and (!= t f) (or (= t blbl) (= f blbl)))]
                            [_ false]))))))
                (unless (and (= preds 1) pre-ok?) (continue)))
              (let
                [m : i64
                  (if per-ins?
                    (busy-at busy bi 0 ins.len)
                    (bit-or ctx.used (bit-or (reg-bit ctx.s1) (reg-bit ctx.s2))))]
                [avail0 : i64
                  (bit-and
                    (bit-or caller-gp-mask saved)
                    (bit-not (bit-or fixed (bit-or m (shr m 16)))))]
                ;; Keep two scratch registers free for `ctx.s1` / `ctx.s2` when
                ;; per-instruction scratch is active (otherwise s1/s2 are in m).
                [avail1 : i64
                  (if per-ins?
                    (bit-and avail0 (- avail0 1))
                    avail0)]
                [avail : i64
                  (if per-ins?
                    (bit-and avail1 (- avail1 1))
                    avail1)]
                [regs : (Array i64 4) (array 0 0 0 0)]
                [rcnt : i64 0]
                [mask : i64 0]
                (while (and (< rcnt vcnt) (!= avail 0))
                  (let
                    [r : i64 (first-free avail)]
                    (set! (array-ref regs rcnt) r)
                    (set! mask (bit-or mask (shl 1 r)))
                    (set! avail (bit-and avail (bit-not (shl 1 r))))
                    (+= rcnt 1)))
                (when
                  (> rcnt best-cnt)
                  (set! best-bi bi)
                  (set! best-cnt rcnt)
                  (set! best-mask mask)
                  (set! best-regs regs)
                  (set! best-vals vals)))))]))
    (when
      (> best-cnt 0)
      (set! ctx.hoist-loop best-bi)
      (set! ctx.hoist-cnt best-cnt)
      (set! ctx.hoist-regs best-regs)
      (set! ctx.hoist-vals best-vals)
      (if per-ins?
        (let
          [pin : i64 (bit-or best-mask (shl best-mask 16))]
          [blen : i64 (array-length (array-ref busy.regs best-bi))]
          (for [k (it.range 0 blen)]
            (set!
              (array-ref (array-ref busy.regs best-bi) k)
              (bit-or (array-ref (array-ref busy.regs best-bi) k) pin)))
          unit)
        (set! ctx.used (bit-or ctx.used best-mask))))))

(define (emit-fn-body!
  [b : (&mut mo.MirFnBuilder)]
  [ctx-in : LeafCtx]
  [busy : (& Busy)]
  [bare-in : Homes]
  [target : bs.CompilerBackendTarget]
  [tp : bs.CompilerBackendTargetPolicy]
  [st : bs.CompilerBackendState]
  [plan : bs.CompilerBackendRuntimePlan]
  [pi : bs.CompilerBackendProgramIndex]
  [globals : (& ir.CompilerIrGlobalSeq)]
  [emit-entry : bool]
  [crt-entry : bool]
  [main-inits? : bool]
  [seq : (& c ir.CompilerIrBlockSeq)]
  [cold? : bool]
  [sym : (& str)]
  [dse : (&mut DseSlots)]
  [ispans : (& ir.CompilerSourceSpansInstrEntryList)]
  [span-index : (& bs.CompilerBackendSourceSpanIndex)]
  [floc : i64]
  [drec : (& mir_dbg.MirDebugFn)]
  [formals : (& fm dbg_params.Vec)]
  [params : (& ir.CompilerIrParamSeq)]
  [ppos : (& (__tl_dyn-array i64))]
  [refs : (&mut (__tl_dyn-array bool))]
  [b0-hit? : bool]
  [need-emerg : (&mut bool)]
  [fail-reason : (&mut i64)]) : opt64.Option
  (let
    [ctx : LeafCtx ctx-in]
    [fa : abi.CompilerRegTargetAbi tp.abi]
    [_heads : unit (head-edges! (&mut ctx) pi seq)]
    [per-ins? : bool (> (array-length busy.regs) 0)]
    [group : ScalarGroup (scalar-group 0)]
    [bare : Homes bare-in]
    [bare? : bool false]
    [tramps : phi_tramps.Vec (phi_tramps.new)]
    [seen : lmap.Map (lmap.with-capacity 4)]
    [tails : TailEnds (tail-ends-new)]
    [clob : ClobberAcc (ClobberAcc 0 0 false)]
    ;; What reaches a caller: `mir-clobbers`, less general registers of aborts.
    [written : i64 0]
    [dbg? : bool (bs.compiler-backend-state-debug-info? st)]
    ;; -O0 --debug: code after the body keeps lines of its own too.
    [lines? : bool (and dbg? (bs.compiler-backend-state-unoptimized? st))]
    [merge-ud2? : bool
      (and
        (not dbg?)
        (or
          (bs.compiler-backend-state-scalar-registers-enabled? st)
          (bs.compiler-backend-state-optimize-for-size? st)))]
    [tail : i64 (sunk-tail (& ctx) seq)]
    [hit : (__tl_dyn-array bool) (__tl_make-array bool 0)]
    [open? : bool true]
    [wrapped? : bool (> (array-length ctx.wr.group) 0)]
    [dup? : bool
      (not
        (or
          ctx.cold?
          ctx.crypto?
          (bs.compiler-backend-state-optimize-for-size? st)))]
    (unless wrapped? (set! ctx.sw-out (busy-out (& ctx) seq)))
    (for [p (it.range 0 (array-length ctx.order))]
      ;; A head block (`head-edges!`): its edge's moves fall into the header.
      (when
        (< (array-ref ctx.order p) 0)
        (set! ctx.in-hoist? false)
        (mo.mir-fn-builder-begin-block! b)
        (let
          [xl : i64 (- -1 (array-ref ctx.order p))]
          [x : i64 (lbl-blk (& ctx) xl)]
          (when
            (and
              ctx.o2?
              (not (bs.compiler-backend-state-optimize-for-size? st)))
            (let
              [bt : String (ir.compiler-ir-label-text xl)]
              [bl : i64
                (ir.compiler-ir-label (& (str.concat (& bt) ".backphi")))]
              (mo.mir-fn-builder-set-block-label!
                b
                (- b.block-starts.len 1)
                (mo.mir-encode-block-label bl false))))
          (when
            per-ins?
            (let
              [fi : i64 (- (array-length (array-ref busy.regs x)) 1)]
              (scratch-at! (&mut ctx) busy x fi (+ fi 1))))
          (unless
            (emit-phi-edge! b (& ctx) pi seq xl (array-ref ctx.order (+ p 1)))
            (when (= ctx.emerg-off no-slot) (set! (deref need-emerg) true))
            (set! (deref fail-reason) fb-lower-scratch-guard)
            (return (None)))
          (when
            (and
              (= (array-ref ctx.order (+ p 1)) ctx.hoist-loop)
              (!= xl (blk-label seq (array-ref ctx.order (+ p 1)))))
            (emit-hoist-loads! b (& ctx)))
          (set! open? true)
          (continue)))
      (when
        (and
          wrapped?
          (!= bare? (= (array-ref ctx.wr.group (array-ref ctx.order p)) 0)))
        (swap! ctx.regs bare.regs)
        (swap! ctx.regs1 bare.regs1)
        (swap! ctx.slots bare.slots)
        (swap! ctx.daddr bare.daddr)
        (swap! ctx.used bare.used)
        (swap! ctx.s1 bare.s1)
        (swap! ctx.s2 bare.s2)
        (swap! ctx.sub-bytes bare.sub-bytes)
        (swap! ctx.saved-cnt bare.saved-cnt)
        (set! ctx.dying 0)
        (set! bare? (not bare?)))
      (when (> p 0) (mo.mir-fn-builder-begin-block! b))
      (when
        (= p tail)
        (set! hit (blk-targets b (+ (array-length ctx.order) ctx.boff))))
      (match (& (array-ref seq.slots (array-ref ctx.order p)))
        [(Block blbl instrs)
          (let
            [bi : i64 (array-ref ctx.order p)]
            [_hoist : unit (set! ctx.in-hoist? (= bi ctx.hoist-loop))]
            [es : i64 -1]
            [_prologue : unit
              (when
                (if wrapped?
                  (= bi ctx.wr.entry)
                  (= p 0))
                (when
                  wrapped?
                  (for [v (it.range 0 (array-length ctx.wr.args))]
                    (set!
                      (array-ref refs v)
                      (!= (bit-and (array-ref ctx.wr.args v) ctx.wr.ahead) 0))))
                (when per-ins? (set! ctx.used busy.used))
                (set!
                  es
                  (emit-frame!
                    b
                    (& ctx)
                    tp
                    st
                    pi
                    globals
                    emit-entry
                    crt-entry
                    params
                    ppos
                    refs
                    (and dbg? (fp? (& ctx)))
                    wrapped?))
                (when
                  (< es 0)
                  (when
                    (= ctx.emerg-off no-slot)
                    (set! (deref need-emerg) true))
                  (set! (deref fail-reason) fb-lower-scratch-guard)
                  (return (None)))
                (unless (or wrapped? (not b0-hit?)) (set! es -1))
                ;; No store to a home may sink past this row, so the body
                ;; is compacted on its own.
                (when
                  (> drec.decl-file 0)
                  (mo.mir-fn-builder-note-home! b)
                  (set! es -1))
                (unless
                  wrapped?
                  (when
                    (>
                      b.instrs.len
                      (array-ref b.block-starts.slots (- b.block-starts.len 1)))
                    (mo.mir-fn-builder-begin-block! b))
                  (set! ctx.boff (- b.block-starts.len 1))))]
            [blk-start : i64 b.instrs.len]
            [scan-start : i64 (pick (>= es 0) es blk-start)]
            [cur : i64 (+ p ctx.boff)]
            [skip? : bool
              (or
                (be_prepare.compiler-backend-dead-total-switch-trap-block?
                  seq
                  bi
                  blbl
                  instrs)
                (and
                  (>= p tail)
                  (ret-blk? (& ctx) seq bi)
                  (not (array-ref hit cur))
                  (not open?)))]
            [ii : i64 (pick skip? instrs.len 0)]
            (unless
              skip?
              (mo.mir-fn-builder-set-block-label!
                b
                cur
                (mo.mir-encode-block-label blbl false)))
            (unless
              (lower-blk-loop!
                b
                (&mut group)
                (&mut ctx)
                busy
                per-ins?
                bare?
                dbg?
                (bs.compiler-backend-state-unoptimized? st)
                fa
                plan
                pi
                seq
                (&mut tramps)
                (&mut clob)
                ispans
                span-index
                floc
                blk-start
                cur
                p
                bi
                ii
                (pick dup? 2 0)
                bi
                -1
                need-emerg
                fail-reason)
              (return (None)))
            (compact-block-xmm!
              b
              blk-start
              scan-start
              ctx.used-xmm
              ctx.win?
              (&mut tails))
            (when
              (and
                merge-ud2?
                (> b.instrs.len blk-start)
                (=
                  (cast (array-ref b.instrs.slots (- b.instrs.len 1)).op : i64)
                  mo.mir-op-ud2))
              (tail_ends.push-ref! (&mut tails.at) (- b.instrs.len 1))
              (tail_ends.push-ref! (&mut tails.lo) blk-start))
            (unless
              skip?
              (set! open? (or (= b.instrs.len blk-start) (falls-in? b)))))]))
    ;; Writes on a cold abort path never reach a caller: summarize the body
    ;; and the Phi edges only, as the legacy IPRA skips noreturn aborts.
    (set! written (fx.mir-clobbers (& (deref b)) 0 b.instrs.len))
    (set! ctx.in-hoist? false)
    (let
      [orig-tramps : i64 tramps.len]
      [ti : i64 0]
      (while (< ti tramps.len)
        (let
          [tr : PhiTramp (array-ref tramps.slots ti)]
          [t0 : i64 b.instrs.len]
          [r0 : i64 b.rows.len]
          (mo.mir-fn-builder-begin-block! b)
          (let
            [tstart : i64 b.instrs.len]
            [fb : i64
              (pick tr.abort? tr.from-lbl (lbl-blk (& ctx) tr.from-lbl))]
            ;; Frameless code leaves such blocks only if nothing has a frame.
            (when
              (and per-ins? (not bare?))
              (let
                [fi : i64
                  (pick
                    tr.abort?
                    tr.dst-bi
                    (- (array-length (array-ref busy.regs fb)) 1))]
                (scratch-at! (&mut ctx) busy fb fi (+ fi 1))))
            ;; A stub has the line of its failed check, as in the message; an
            ;; edge must not take the line of the stub before it.
            (when
              lines?
              (mo.mir-fn-builder-note-loc!
                b
                (if tr.abort?
                  (let
                    [checks (blk-instrs seq tr.from-lbl)]
                    (dbg-instr-loc
                      span-index
                      ispans
                      ctx.fname
                      floc
                      (& (array-ref checks.slots tr.dst-bi))))
                  floc)))
            (unless
              (if tr.abort?
                (emit-abort-stub! b (& ctx) fa pi seq (&mut tramps) tr)
                (emit-edge! b (& ctx) pi seq tr.from-lbl tr.dst-bi -1))
              (when (= ctx.emerg-off no-slot) (set! (deref need-emerg) true))
              (set! (deref fail-reason) fb-lower-scratch-guard)
              (return (None)))
            (when
              (and
                dup?
                (not tr.abort?)
                (< ti orig-tramps)
                (or
                  (not wrapped?)
                  (= (array-ref ctx.wr.group fb) (pick bare? 0 1))))
              (let
                [t : i64 (dup-target (& ctx) pi seq b tstart -1 fb)]
                (when
                  (>= t 0)
                  (-= b.instrs.len 1)
                  (unless
                    (lower-blk-loop!
                      b
                      (&mut group)
                      (&mut ctx)
                      busy
                      per-ins?
                      bare?
                      dbg?
                      (bs.compiler-backend-state-unoptimized? st)
                      fa
                      plan
                      pi
                      seq
                      (&mut tramps)
                      (&mut clob)
                      ispans
                      span-index
                      floc
                      tstart
                      tr.mir-blk
                      -1
                      t
                      (array-ref ctx.blk-phi-end t)
                      1
                      fb
                      t
                      need-emerg
                      fail-reason)
                    (return (None))))))
            (compact-block-xmm!
              b
              tstart
              tstart
              ctx.used-xmm
              ctx.win?
              (&mut tails))
            (if tr.abort?
              (let
                [shared : i64
                  (if lines?
                    tr.mir-blk
                    (share-abort-stub! b (&mut seen) tr.mir-blk r0))]
                (set! (array-ref tramps.slots ti).mir-blk shared)
                (if (= shared tr.mir-blk)
                  (begin
                    (when
                      (and
                        merge-ud2?
                        (= b.rows.len r0)
                        (> b.instrs.len tstart)
                        (=
                          (cast
                            (array-ref b.instrs.slots (- b.instrs.len 1)).op
                            : i64)
                          mo.mir-op-ud2))
                      (tail_ends.push-ref! (&mut tails.at) (- b.instrs.len 1))
                      (tail_ends.push-ref! (&mut tails.lo) tstart))
                    (match (& (array-ref seq.slots tr.from-lbl))
                      [(Block flbl finstrs)
                        (let
                          [ab-lbl : i64
                            (match (& (array-ref finstrs.slots tr.dst-bi))
                              [(BoundsCheck _ _ ok-lbl) ok-lbl]
                              [_ flbl])]
                          (mo.mir-fn-builder-set-block-label!
                            b
                            tr.mir-blk
                            (mo.mir-encode-block-label ab-lbl true)))]))
                  (mo.mir-fn-builder-set-block-label! b tr.mir-blk 0)))
              (when
                (and
                  merge-ud2?
                  (> b.instrs.len tstart)
                  (=
                    (cast
                      (array-ref b.instrs.slots (- b.instrs.len 1)).op
                      : i64)
                    mo.mir-op-ud2))
                (tail_ends.push-ref! (&mut tails.at) (- b.instrs.len 1))
                (tail_ends.push-ref! (&mut tails.lo) tstart)))
            (set!
              written
              (bit-or
                written
                (bit-and
                  (fx.mir-clobbers (& (deref b)) t0 b.instrs.len)
                  (pick tr.abort? -65536 -1))))))
        (+= ti 1)))
    (enter-shared-stubs! b (+ (array-length ctx.order) ctx.boff) (& tramps))
    ;; Keep `.word` case offsets of a compact table within 16 bits: a longer
    ;; function takes the wide table.
    (when
      (and ctx.compact? (> b.instrs.len 2000))
      (set! (deref fail-reason) fb-lower-compact-switch)
      (return (None)))
    ;; The function is final: register its new copy thunks, in the order
    ;; their indices were predicted.
    (for [i (it.range 0 b.thunk-keys.len)]
      (in-arena
        (be_copy.compiler-backend-copy-thunk-arena-ensure! st)
        (be_copy.compiler-backend-copy-thunk-register
          (str.copy (& (array-ref b.thunk-keys.slots i)))
          (str.copy (& (array-ref b.thunk-bodies.slots i)))
          st)))
    ;; Dead stores go first: copies of one return may store to slots of their
    ;; own. `drop-idle-saves!` moves instructions, so `tails` holds until then.
    (drop-dead-spill-stores! b dse (&mut tails) ctx.anchor?)
    ;; At -O0 each copy of a tail keeps its own lines.
    (unless lines? (merge-tails! b (& tails)))
    (drop-idle-saves! b (& ctx))
    (reuse-bases!
      b
      (pick ctx.anchor? (shl 1 r-rbp) 0)
      (and dup? (bs.compiler-backend-state-scalar-registers-enabled? st))
      (let
        [m : i64 0]
        (for [xi (it.range 0 ctx.saved-xmm-cnt)]
          (set! m (bit-or m (shl 1 (array-ref ctx.saved-xmms xi)))))
        m))
    ;; Legacy Win64 lowering closes a body that ends in a (noreturn) call with
    ;; `ud2`, keeping the return address inside the function's unwind range.
    (when
      (and
        ctx.win?
        (> b.instrs.len 0)
        (let
          [lop : i64
            (cast (array-ref b.instrs.slots (- b.instrs.len 1)).op : i64)]
          (or
            (= lop mo.mir-op-call-sym)
            (= lop mo.mir-op-call-r)
            (= lop mo.mir-op-call-m))))
      (br! b mo.mir-op-ud2 0 0))
    (when
      dbg?
      (let
        [sink : mir_dbg.MirDebugSinkHandle
          (mo.mir-data-sink-debug
            (mo.mir-data-sink-from-address
              (bs.compiler-backend-state-mir-data-sink-address st)))]
        (set! b.debug-fn (mir_dbg.mir-debug-sink-push-fn! sink drec))
        (when
          (> drec.decl-file 0)
          (for [i (it.range 0 formals.len)]
            (let
              [f : (& fm mir_dbg.MirDebugParam) (& (array-ref formals.slots i))]
              (mir_dbg.mir-debug-sink-push-param!
                sink
                f.type
                f.first
                f.second
                f.indirect
                (& f.name)))))))
    (when main-inits? (note-fail-closed! (&mut clob) true))
    (set!
      b.optional
      (and
        (bs.compiler-backend-state-closed-executable? st)
        (not (bs.compiler-backend-state-archive-runtime? st))
        (bo.compiler-backend-optional-runtime-function? st ctx.fname)))
    (set!
      b.readable-symbol
      (bo.compiler-backend-function-readable-symbol pi ctx.fname))
    (set! b.crypto? ctx.crypto?)
    (let
      [sink-handle : mo.MirDataSinkHandle
        (mo.mir-data-sink-from-address
          (bs.compiler-backend-state-mir-data-sink-address st))]
      (mo.mir-fn-builder-commit!
        sink-handle
        sym
        (bs.compiler-backend-state-function-sections? st target)
        cold?
        (if (and (not cold?) (bs.compiler-backend-state-loop-align-enabled? st))
          16
          1)
        b)
      (let
        [r1 : i64 (abi.compiler-abi-gp-arg-register-id tp.abi (Platform) 1)]
        (for [k (it.range 0 b.instrs.len)]
          (let
            [ins : mo.MirInstr (array-ref b.instrs.slots k)]
            (when
              (and
                (= (cast ins.op : i64) mo.mir-op-call-sym)
                (>= ins.imm 0)
                (< ins.imm b.syms.len))
              (match (parse-oob-const-thunk-imm
                (& (array-ref b.syms.slots ins.imm)))
                [(Some imm)
                  (mo.mir-data-sink-ensure-oob-const-thunk!
                    sink-handle
                    (& (array-ref b.syms.slots ins.imm))
                    r1
                    imm)]
                [(None)
                  (cond
                    [(str.eq
                        (& (array-ref b.syms.slots ins.imm))
                        "tl_abort_thunk.o.at")
                      (mo.mir-data-sink-ensure-abort-jmp-thunk!
                        sink-handle
                        "tl_abort_thunk.o.at"
                        "tl_site_tl_oob_abort_at")]
                    [(str.eq
                        (& (array-ref b.syms.slots ins.imm))
                        "tl_abort_thunk.d.at")
                      (mo.mir-data-sink-ensure-abort-jmp-thunk!
                        sink-handle
                        "tl_abort_thunk.d.at"
                        "tl_site_tl_div_abort_at")]
                    [(str.eq
                        (& (array-ref b.syms.slots ins.imm))
                        "tl_abort_thunk.s.at")
                      (mo.mir-data-sink-ensure-abort-jmp-thunk!
                        sink-handle
                        "tl_abort_thunk.s.at"
                        "tl_site_tl_shift_abort_at")]
                    [(str.eq
                        (& (array-ref b.syms.slots ins.imm))
                        "tl_abort_thunk.p.at")
                      (mo.mir-data-sink-ensure-abort-jmp-thunk!
                        sink-handle
                        "tl_abort_thunk.p.at"
                        "tl_site_tl_panic_at")]
                    [else unit])]))))))
    (when
      (and ctx.c-export? tp.windows)
      (emit-win64-c-export-entry!
        ctx.bases
        target
        tp
        st
        pi
        ctx.fname
        params
        sym
        b.optional))
    (let
      [tot-gp : i64 (bit-and (bit-or written clob.gp) caller-gp-mask)]
      [tot-xmm : i64 (bit-and (bit-or (shr written 16) clob.xmm) 0xffff)]
      (Some
        (bit-or
          (bit-or tot-gp (shl tot-xmm 16))
          (pick clob.fail-closed? (shl 1 32) 0))))))

;; Match legacy -O1 colored-slot compare-branch fusion eligibility for crypto:
;; when a colored stack slot is shared by any var with a non-adjacent-branch
;; use, do not fuse single-use bool compares assigned to that slot.
(define (mark-crypto-o1-slot-nonfuse!
  [vars : i64]
  [seq : (& ir.CompilerIrBlockSeq)]
  [color : (& (__tl_dyn-array i64))]
  [regs : (& (__tl_dyn-array i64))]
  [tys : (& (__tl_dyn-array i64))]
  [uses : (&mut (__tl_dyn-array i64))]) : unit
  (when (= (array-length color) 0) (return unit))
  (let
    [n : i64 0]
    (for [v (it.range 0 vars)]
      (let
        [c : i64 (array-ref color v)]
        (when (and (>= c 0) (< c color-pair) (>= c n)) (set! n (+ c 1)))))
    (when (<= n 0) (return unit))
    (let
      [s-uses : (__tl_dyn-array i64) (__tl_make-array i64 n)]
      [s-free : (__tl_dyn-array i64) (__tl_make-array i64 n)]
      (for [v (it.range 0 vars)]
        (let
          [c : i64 (array-ref color v)]
          (when
            (and (>= c 0) (< c n) (= (array-ref regs v) reg-spill))
            (+= (array-ref s-uses c) (array-ref uses v)))))
      (for [bi (it.range 0 seq.len)]
        (match (& (array-ref seq.slots bi))
          [(Block _ ins)
            (for [j (it.range 1 ins.len)]
              (match (& (array-ref ins.slots j))
                [(or (Branch (Var cid) _ _) (TotalEnumBranch (Var cid) _ _))
                  (when
                    (and (var-ok? cid vars) (= (array-ref regs cid) reg-spill))
                    (let
                      [c : i64 (array-ref color cid)]
                      (when
                        (and
                          (>= c 0)
                          (< c n)
                          (match (& (array-ref ins.slots (- j 1)))
                            [(BinOp d op _ _ _)
                              (and
                                (= d cid)
                                (ir.compiler-ir-binop-compare? (& op)))]
                            [(UnOp d (Not) _ (Bool)) (= d cid)]
                            [_ false]))
                        (+= (array-ref s-free c) 1))))]
                [_ unit]))]))
      (for [v (it.range 0 vars)]
        (let
          [c : i64 (array-ref color v)]
          (when
            (and
              (>= c 0)
              (< c n)
              (= (array-ref regs v) reg-spill)
              (= (array-ref tys v) 65)
              (= (array-ref uses v) 1)
              (!= (array-ref s-uses c) (array-ref s-free c)))
            (set! (array-ref uses v) 2)))))))

;; Record that typed MIR refuses function `sym` for `reason`, which may hold the
;; position of an instruction in `blocks`.
(define (refuse!
  [bases : i64]
  [st : bs.CompilerBackendState]
  [sym : (& str)]
  [blocks : (& ir.CompilerIrBlockList)]
  [reason : i64])
  (:cold) : opt64.Option
  (let
    [code : i64 (pick (= reason fb-ok) fb-lower-other reason)]
    (record-fallback! st sym code (& (refused-instr bases blocks code)))
    (None)))

(define (lower-blocks-and-commit!
  [vw : i64]
  [bases : i64]
  [target : bs.CompilerBackendTarget]
  [tp : bs.CompilerBackendTargetPolicy]
  [st : bs.CompilerBackendState]
  [plan : bs.CompilerBackendRuntimePlan]
  [pi : bs.CompilerBackendProgramIndex]
  [params : (& ir.CompilerIrParamSeq)]
  [va : (& VecAbi)]
  [ret-ty : (& ast.AstType)]
  [cold? : bool]
  [o2? : bool]
  [o2-asgn : regalloc.CompilerRegAssignmentTable]
  [color : (& (__tl_dyn-array i64))]
  [use-vars : i64]
  [use-blocks : (& blk ir.CompilerIrBlockList)]
  [sym : (& str)]
  [globals : (& ir.CompilerIrGlobalSeq)]
  [emit-entry : bool]
  [crt-entry : bool]
  [spans : (& ir.CompilerSourceSpans)]
  [span-index : (& bs.CompilerBackendSourceSpanIndex)]
  [fname : i64]
  [compact? : bool]
  [ipra-ctx : i64]
  [cur-scc : i64]
  [gep-disp : (& (__tl_dyn-array i64))]
  [fail-reason : (&mut i64)]) : opt64.Option
  (match use-blocks
    [(Array seq)
      (when
        (<= seq.len 0)
        (return (refuse! bases st sym use-blocks fb-lower-empty-seq)))
      (let
        [imem : String (bf.compiler-backend-inline-memory-helper pi fname)]
        ;; -O0 --debug: an ordinary function around the inline form, so that a
        ;; debugger finds its frame, its lines and its parameters.
        (unless
          (or
            (str.eq (& imem) "")
            (and
              (bs.compiler-backend-state-debug-info? st)
              (bs.compiler-backend-state-unoptimized? st)))
          (return
            (Some
              (commit-inline-mem-fn!
                bases
                target
                tp
                st
                pi
                fname
                sym
                (& imem)
                ret-ty
                cold?
                spans
                span-index)))))
      (let
        [main? : bool (main-fn? fname sym)]
        [c-export? : bool (bo.compiler-backend-index-c-export? pi fname)]
        [raw-name : String (bs.compiler-backend-symbol-text-index pi fname)]
        [crypto? : bool (crypto-sym? sym (& raw-name))]
        [main-inits? : bool
          (and
            main?
            (or tp.windows (and crt-entry tp.linux))
            (main-has-inits? st globals))]
        [rt-packed : i64 (ty-of bases pi ret-ty true)]
        ;; A predicated vector access stages its lanes from the emergency bytes
        ;; on, and has bytes of its own when it needs a scratch register too.
        [lane-buf : i64 (lane-buffer-bytes seq vw)]
        [emerg-bytes : i64 lane-buf]
        [compact-table? : bool compact?]
        (while (<= emerg-bytes 48)
          (let
            [need-emerg : bool false]
            [scan : ScanInfo
              (scan-fn-with-tail
                vw
                bases
                tp
                pi
                use-vars
                params
                va
                rt-packed
                (and main? (!= (bit-and rt-packed 128) 0))
                seq)]
            [_main-calls : unit (when main-inits? (set! scan.has-calls? true))]
            [regs : (__tl_dyn-array i64) (__tl_make-array i64 use-vars)]
            [regs1 : (__tl_dyn-array i64) (__tl_make-array i64 use-vars)]
            [slots : (__tl_dyn-array i64) (__tl_make-array i64 use-vars)]
            [dparam : (__tl_dyn-array i64) (__tl_make-array i64 use-vars)]
            [remats : (__tl_dyn-array ir.CompilerIrValue)
              (__tl_make-array ir.CompilerIrValue use-vars)]
            [remats1 : (__tl_dyn-array ir.CompilerIrValue)
              (__tl_make-array ir.CompilerIrValue use-vars)]
            [rloads : (__tl_dyn-array i64) (__tl_make-array i64 use-vars)]
            [dwarf? : bool
              (be_debug.compiler-backend-dwarf-unit? target span-index)]
            [formals : dbg_params.Vec
              (if (and dwarf? scan.ok)
                (debug-formals! st fname params use-blocks (&mut scan))
                (dbg_params.new))]
            (unless
              scan.ok
              (return
                (refuse!
                  bases
                  st
                  sym
                  use-blocks
                  (bit-or fb-lower-scan-fail scan.bad))))
            (for [v (it.range 0 use-vars)]
              (set! (array-ref regs v) reg-dead)
              (set! (array-ref remats v) (ir.CompilerIrValue.Unit))
              (set! (array-ref remats1 v) (ir.CompilerIrValue.Unit))
              (set! (array-ref rloads v) -1))
            (let
              [used-xmm : i64 0]
              [used : i64
                (if o2?
                  (assign-o2-from-plan!
                    use-vars
                    (& scan)
                    o2-asgn
                    (&mut regs)
                    (&mut regs1)
                    (&mut remats)
                    (&mut rloads)
                    (&mut used-xmm))
                  (begin
                    ;; The slots of a crypto function are shared. This holds with debug
                    ;; info too, where only a parameter has a location.
                    (unless
                      crypto?
                      (read-cells-at-uses!
                        pi
                        params
                        ret-ty
                        use-blocks
                        (& scan)
                        (&mut regs)
                        (&mut rloads)))
                    (assign-o1! tp.abi params use-vars (& scan) (&mut regs))))]
              (when
                (< used 0)
                (return (refuse! bases st sym use-blocks fb-lower-regalloc)))
              (unless
                (or
                  crypto?
                  c-export?
                  main?
                  (bs.compiler-backend-state-debug-info? st))
                (set!
                  used
                  (keep-incoming-params!
                    tp.abi
                    pi
                    params
                    seq
                    (& scan)
                    used
                    (&mut regs)
                    (&mut regs1)
                    (&mut used-xmm))))
              (when
                (!= (bit-and used-xmm 0xc000) 0)
                (home-adjacent-vectors! seq (& scan) (&mut regs)))
              (when
                (and (> vw 16) (vec-third-temp? seq))
                (set! used-xmm (bit-or used-xmm 0x8000)))
              (when
                (and crypto? (not o2?) (> (array-length color) 0))
                (mark-crypto-o1-slot-nonfuse!
                  use-vars
                  seq
                  color
                  (& regs)
                  (& scan.var-tys)
                  (&mut scan.use-counts)))
              (const-packs!
                seq
                params
                (& scan.var-tys)
                (& scan.force-stack)
                (&mut regs)
                (&mut remats)
                (&mut remats1))
              (let
                [in-reg-cnt : i64
                  (abi.compiler-abi-gp-arg-register-count tp.abi (Internal))]
                [_pairs : unit
                  (call-pair-homes! seq (& scan) (&mut regs) (&mut regs1))]
                [frame : (__tl_dyn-array MirAddr)
                  (frame-addrs!
                    bases
                    params
                    seq
                    (& scan)
                    crypto?
                    (&mut regs)
                    (& regs1)
                    (&mut used))]
                [in-stack-args : i64 scan.in-words]
                [orig-local : i64
                  (assign-local-slots!
                    use-vars
                    params
                    seq
                    in-reg-cnt
                    (& scan)
                    (& regs)
                    color
                    (&mut slots)
                    (&mut dparam)
                    c-export?)]
                [local-bytes : i64 (+ orig-local emerg-bytes)]
                [crypto-o1-atomic? : bool
                  (and
                    crypto?
                    (not o2?)
                    scan.has-atomic?
                    (not scan.has-real-calls?))]
                [free-caller : i64
                  (bit-and
                    (bit-and caller-gp-mask (bit-not used))
                    (bit-not (pick scan.var-div? ar-div-mask 0)))]
                [s1 : i64
                  (if (and
                    crypto-o1-atomic?
                    (!= (bit-and free-caller (shl 1 r-r8)) 0))
                    r-r8
                    (first-free free-caller))]
                [s2 : i64
                  (if (>= s1 0)
                    (first-free (bit-and free-caller (bit-not (shl 1 s1))))
                    -1)]
                [_extra-saved : unit
                  (when
                    (and (> emerg-bytes 0) (< s2 0))
                    (let
                      [add : i64 0]
                      (for [ci
                        (it.range
                          0
                          (abi.compiler-abi-callee-saved-gp-register-count
                            tp.abi
                            (Internal)))]
                        (let
                          [cr : i64
                            (abi.compiler-abi-callee-saved-gp-register-id
                              tp.abi
                              (Internal)
                              ci)]
                          (when
                            (and
                              (< add 2)
                              (!= cr r-rbp)
                              (= (bit-and used (shl 1 cr)) 0))
                            (set! used (bit-or used (shl 1 cr)))
                            (+= add 1))))))]
                [saved-mask : i64 (bit-and used callee-gp-mask)]
                [dbg? : bool (bs.compiler-backend-state-debug-info? st)]
                ;; A Linux debug build keeps the %rbp frame chain (saved first).
                [fp : bool (and dbg? (not tp.windows))]
                [saved-regs : (Array i64 8)
                  (array (pick fp r-rbp 0) 0 0 0 0 0 0 0)]
                [saved-cnt : i64 (pick fp 1 0)]
                [saved-xmms : (Array i64 10) (make-array i64 10)]
                [saved-xmm-cnt : i64 0]
                [red-zone? : bool
                  (and
                    (not main?)
                    (not tp.windows)
                    (or (not scan.has-calls?) crypto-o1-atomic?)
                    ;; An abort stub's `call` would push over the homes a
                    ;; debugger reads in the aborting frame.
                    (not
                      (any? [i (it.range 0 formals.len)]
                        (!= (array-ref formals.slots i).first 0)))
                    (> local-bytes 0)
                    (<= local-bytes 128))]
                [anchor? : bool false]
                (when
                  tp.windows
                  (for [xr (it.range 6 16)]
                    (when
                      (!= (bit-and used-xmm (shl 1 xr)) 0)
                      (set! (array-ref saved-xmms saved-xmm-cnt) xr)
                      (+= saved-xmm-cnt 1))))
                (for [ci
                  (it.range
                    0
                    (abi.compiler-abi-callee-saved-gp-register-count
                      tp.abi
                      (Internal)))]
                  (let
                    [cr : i64
                      (abi.compiler-abi-callee-saved-gp-register-id
                        tp.abi
                        (Internal)
                        ci)]
                    (when
                      (!= (bit-and saved-mask (shl 1 cr)) 0)
                      (set! (array-ref saved-regs saved-cnt) cr)
                      (+= saved-cnt 1))))
                (let
                  [win-framed? : bool
                    (and
                      tp.windows
                      (> saved-xmm-cnt 0)
                      (> saved-cnt 0)
                      (= (% saved-cnt 2) 0)
                      (not fp)
                      (= (bit-and used (shl 1 r-rbp)) 0))]
                  (set!
                    anchor?
                    (and
                      (not dbg?)
                      (not red-zone?)
                      (not (and tp.windows (> saved-xmm-cnt 0)))
                      (= (bit-and used (shl 1 r-rbp)) 0)
                      (or
                        (and
                          cold?
                          scan.has-calls?
                          (or
                            (>= local-bytes 80)
                            (cold-anchor-profitable?
                              use-vars
                              saved-cnt
                              local-bytes
                              (& scan)
                              (& slots)
                              (& dparam))))
                        (and
                          (not cold?)
                          (bs.compiler-backend-state-scalar-registers-enabled?
                            st)
                          (not crypto?)
                          (>=
                            (+ scan.max-out-bytes local-bytes)
                            (if (bs.compiler-backend-state-optimize-for-size?
                              st)
                              128
                              1024))))))
                  ;; A planned %rbp (warm, no --debug) excludes the anchor; it is
                  ;; saved last like any other register.
                  (when
                    (and
                      (not win-framed?)
                      (or anchor? (!= (bit-and used (shl 1 r-rbp)) 0)))
                    (set! (array-ref saved-regs saved-cnt) r-rbp)
                    (+= saved-cnt 1))
                  (when
                    scan.has-addrof?
                    (for [v (it.range 0 use-vars)]
                      (when
                        (and
                          (array-ref scan.force-stack v)
                          (> (array-ref scan.use-counts v) 0))
                        (+= (array-ref scan.use-counts v) 1))))
                  (let
                    [sb : (__tl_dyn-array i64)
                      (if scan.var-shift?
                        (shift-bounds-for use-vars params use-blocks)
                        (__tl_make-array i64 0))]
                    [mf : (__tl_dyn-array i64)
                      (if scan.var-shift?
                        (be_prepare.compiler-backend-shift-count-mask-free
                          use-vars
                          use-blocks
                          (& scan.use-counts))
                        (__tl_make-array i64 0))]
                    [vsb : (__tl_dyn-array i64)
                      (vec-sign-bits
                        use-vars
                        seq
                        (& scan.use-counts)
                        ;; AVX-512 compares write opmasks: no sign-bit plan.
                        (cond [(= vw 16) 2] [(= vw 32) 4] [else 0]))]
                    [b : mo.MirFnBuilder
                      (mo.mir-fn-builder-with-capacity (mir-capacity-hint seq))]
                    [_vz : unit (set! b.vzeroupper? (= vw 32))]
                    [fsrc : ir.CompilerMaybeSourceLocation
                      (if dbg?
                        (bs.compiler-backend-source-span-index-lookup-location
                          spans
                          span-index
                          (ir.compiler-ir-symbol-typed-id fname))
                        (ir.CompilerMaybeSourceLocation.No))]
                    [floc : i64 (dbg-loc span-index (& fsrc))]
                    [ispan-head : i64
                      (bs.compiler-backend-function-instr-span-head
                        span-index
                        fname)]
                    [ispans : ir.CompilerSourceSpansInstrEntryList
                      (if dbg?
                        (bs.compiler-backend-function-instr-spans-from-head
                          spans
                          span-index
                          ispan-head)
                        (ir.compiler-source-spans-instr-entry-list-empty false))]
                    [drec : mir_dbg.MirDebugFn
                      (dbg-record
                        st
                        pi
                        fname
                        (& fsrc)
                        (and dbg? fp)
                        (pick dwarf? (shr floc 40) 0))]
                    [win? : bool tp.windows]
                    [earlier : earlier_checks.Vec (earlier_checks.new)]
                    [sites
                      (abort-sites!
                        bases
                        st
                        spans
                        span-index
                        (& ispans)
                        dbg?
                        ispan-head
                        fname
                        seq
                        (&mut scan)
                        (& sb)
                        win?
                        (&mut earlier))]
                    [out-bytes : i64
                      (if (and
                        crypto?
                        (not red-zone?)
                        scan.has-real-calls?
                        (< scan.max-out-bytes 16))
                        16
                        scan.max-out-bytes)]
                    [loc-bias : i64
                      (if red-zone?
                        (- 0 local-bytes)
                        out-bytes)]
                    [base-raw : i64 (+ out-bytes local-bytes)]
                    [xmm-save-off : i64
                      (if (> saved-xmm-cnt 0)
                        (bit-and (+ base-raw 15) (bit-not 15))
                        0)]
                    [gp-save-off : i64
                      (if win-framed?
                        (+ xmm-save-off (* saved-xmm-cnt 16))
                        0)]
                    [raw-sub : i64
                      (cond
                        [win-framed? (+ gp-save-off (* saved-cnt 8))]
                        [(> saved-xmm-cnt 0)
                          (+ xmm-save-off (* saved-xmm-cnt 16))]
                        [else base-raw])]
                    [push-cnt : i64 (pick win-framed? 1 saved-cnt)]
                    [sub-bytes : i64
                      (if (or
                        red-zone?
                        (and
                          (= raw-sub 0)
                          (= saved-xmm-cnt 0)
                          (not scan.has-calls?)
                          (or (not win?) (= (lmap.len (& sites)) 0))))
                        0
                        (+
                          raw-sub
                          (bit-and (- (- 8 (* push-cnt 8)) raw-sub) 15)))]
                    [in-base : i64 (+ (+ 8 (* push-cnt 8)) sub-bytes)]
                    [bare : Homes (homes-new use-vars)]
                    [wr : wrap.Wrap
                      (if (and
                        (= emerg-bytes 0)
                        (= saved-xmm-cnt 0)
                        (not main?)
                        ;; Frameless blocks would leave the parameters' homes.
                        (not dwarf?)
                        ;; The entry reads the argument block at once.
                        (= va.width 0)
                        (not
                          (and
                            c-export?
                            (c-export-bool-params? bases pi params)))
                        (> (+ sub-bytes saved-cnt) 0)
                        (< sub-bytes 4096))
                        (plan-wrap
                          (&mut b)
                          bases
                          tp.abi
                          pi
                          seq
                          params
                          (& scan)
                          (& regs)
                          (& regs1)
                          (& frame)
                          gep-disp
                          (&mut bare))
                        (wrap.wrap-new 0))]
                    [reverse-crypto-slots? : bool
                      (and
                        crypto-o1-atomic?
                        (>= orig-local 8)
                        (not scan.has-addrof?)
                        (= (array-length color) 0)
                        (all? [v (it.range 0 use-vars)]
                          (or
                            (>= (array-ref dparam v) 0)
                            (< (array-ref slots v) 0)
                            (and
                              (not (grp? (array-ref scan.var-tys v)))
                              (<= (array-ref scan.addr-words v) 1)))))]
                    (when
                      (> sub-bytes 2147483640)
                      (return
                        (refuse! bases st sym use-blocks fb-lower-frame-limit)))
                    (for [v (it.range 0 use-vars)]
                      (if (>= (array-ref dparam v) 0)
                        (set!
                          (array-ref slots v)
                          (+ in-base (* (array-ref dparam v) 8)))
                        (when
                          (>= (array-ref slots v) 0)
                          (let
                            [so : i64
                              (if reverse-crypto-slots?
                                (- (- orig-local 8) (array-ref slots v))
                                (array-ref slots v))]
                            (set! (array-ref slots v) (+ so loc-bias))))))
                    (place-debug-formals!
                      params
                      (& scan.var-tys)
                      (& slots)
                      in-base
                      (&mut formals))
                    (mo.mir-fn-builder-begin-block! (&mut b))
                    (mo.mir-fn-builder-note-loc! (&mut b) floc)
                    (let
                      [order : (__tl_dyn-array i64)
                        (__tl_make-array i64 seq.len)]
                      [pos : (__tl_dyn-array i64) (__tl_make-array i64 seq.len)]
                      (layout-blocks-for-fn!
                        pi
                        cold?
                        (not crypto?)
                        seq
                        (& wr.group)
                        wr.entry
                        (& scan.lbl-to-blk)
                        (&mut order)
                        (&mut pos))
                      (let
                        [da0 : (__tl_dyn-array MirAddr)
                          (defer-scan
                            (&mut b)
                            pi
                            bases
                            seq
                            use-vars
                            (or o2? (not crypto?))
                            (& regs)
                            (& (word1-regs (& scan.var-tys) (& regs) (& regs1)))
                            (& scan.use-counts)
                            (& frame)
                            (& slots)
                            gep-disp)]
                        [dse : DseSlots
                          (dse-slots
                            use-vars
                            (& regs)
                            (& slots)
                            (& dparam)
                            (& scan)
                            loc-bias
                            orig-local)]
                        [emerg-off : i64
                          (if (> emerg-bytes 0)
                            (+ loc-bias orig-local)
                            no-slot)]
                        [ctx : LeafCtx
                          (LeafCtx
                            bases
                            tp.windows
                            regs
                            regs1
                            slots
                            remats
                            remats1
                            rloads
                            scan.var-tys
                            scan.use-counts
                            sb
                            mf
                            vsb
                            (if (> vw 0)
                              (branch-pairs use-vars seq)
                              (__tl_make-array i64 0))
                            scan.blk-phi-end
                            scan.lbl-to-blk
                            (pick (> va.ret 0) va.ret rt-packed)
                            used
                            s1
                            s2
                            0
                            sub-bytes
                            saved-regs
                            saved-cnt
                            anchor?
                            in-stack-args
                            scan.has-mem-param?
                            scan.tail-frame
                            ipra-ctx
                            cur-scc
                            sites
                            (bs.compiler-backend-state-function-sections?
                              st
                              target)
                            fname
                            compact-table?
                            cold?
                            da0
                            (and scan.has-calls? (not red-zone?))
                            pos
                            order
                            wr
                            (__tl_make-array i64 0)
                            0
                            (load-vars use-vars params seq)
                            -1
                            0
                            (array 0 0 0 0)
                            (array 0 0 0 0)
                            false
                            emerg-off
                            (if (> lane-buf 0)
                              (+
                                loc-bias
                                (+ orig-local (- emerg-bytes lane-buf)))
                              no-slot)
                            false
                            main?
                            c-export?
                            used-xmm
                            saved-xmms
                            saved-xmm-cnt
                            xmm-save-off
                            gp-save-off
                            win-framed?
                            (let
                              [gd : (__tl_dyn-array i64)
                                (__tl_make-array i64 (array-length gep-disp))]
                              (for [i (it.range 0 (array-length gd))]
                                (set! (array-ref gd i) (array-ref gep-disp i)))
                              gd)
                            crypto?
                            o2?
                            vw
                            earlier)]
                        [_ : unit (arg-homes! (&mut ctx) tp.abi pi params seq)]
                        [busy : Busy
                          (busy-build (& ctx) seq use-blocks use-vars)]
                        [_hoist : unit
                          (when
                            (and
                              o2?
                              (not
                                (bs.compiler-backend-state-optimize-for-size?
                                  st)))
                            (hoist-loop-consts! (&mut ctx) (&mut busy) seq))]
                        (match (emit-fn-body!
                          (&mut b)
                          ctx
                          (& busy)
                          bare
                          target
                          tp
                          st
                          plan
                          pi
                          globals
                          emit-entry
                          crt-entry
                          main-inits?
                          seq
                          cold?
                          sym
                          (&mut dse)
                          (& ispans)
                          span-index
                          floc
                          (& drec)
                          (& formals)
                          params
                          (& scan.ppos)
                          (&mut scan.var-refs)
                          scan.b0-hit?
                          (&mut need-emerg)
                          fail-reason)
                          [(Some res) (return (Some res))]
                          [(None) unit])))))))
            (cond
              [(= (deref fail-reason) fb-lower-compact-switch)
                (set! compact-table? false)]
              [(and need-emerg (< emerg-bytes (+ lane-buf 16)))
                (+= emerg-bytes 16)]
              [else
                (return (refuse! bases st sym use-blocks (deref fail-reason)))])
            (set! (deref fail-reason) fb-ok)))
        (refuse! bases st sym use-blocks (deref fail-reason)))]))

;; Spill words relative to `bias` (the rsp displacement of local byte 0):
;; `cand` marks each 8-byte spill slot only lone words live in, none with its
;; address taken, so only rsp-based loads and stores in the function's own
;; stream reach it.
(defstruct DseSlots
  (bias i64)
  (cand (__tl_dyn-array bool)))

(define (dse-slots
  [vars : i64]
  [regs : (& (__tl_dyn-array i64))]
  [slots : (& (__tl_dyn-array i64))]
  [dparam : (& (__tl_dyn-array i64))]
  [scan : (& ScanInfo)]
  [bias : i64]
  [local-bytes : i64]) : DseSlots
  (let
    [cand : (__tl_dyn-array bool) (__tl_make-array bool (shr local-bytes 3))]
    (for [v (it.range 0 vars)]
      (when
        (and
          (= (array-ref regs v) reg-spill)
          (< (array-ref dparam v) 0)
          (not (array-ref scan.force-stack v))
          (not (grp? (array-ref scan.var-tys v)))
          (not (ty-v? (array-ref scan.var-tys v))))
        (set! (array-ref cand (shr (- (array-ref slots v) bias) 3)) true)))
    ;; Values that share a slot have one home: a pair or object may be another.
    (for [v (it.range 0 vars)]
      (let
        [k : i64 (shr (- (array-ref slots v) bias) 3)]
        [pair? : bool (grp? (array-ref scan.var-tys v))]
        (when
          (and
            (>= (array-ref slots v) bias)
            (or pair? (array-ref scan.force-stack v)))
          (for [w
            (it.range
              k
              (+
                k
                (*
                  (pick pair? 2 1)
                  (pick
                    (> (array-ref scan.addr-words v) 1)
                    (array-ref scan.addr-words v)
                    1))))]
            (when (< w (array-length cand)) (set! (array-ref cand w) false))))))
    (DseSlots bias cand)))

;; The candidate spill word holding all of [d, d + w), or -1.
(define (dse-word [ds : (& DseSlots)] [d : i64] [w : i64]) : i64
  (let
    [off : i64 (- d ds.bias)]
    [k : i64 (shr off 3)]
    (if (and
      (>= off 0)
      (< k (array-length ds.cand))
      (array-ref ds.cand k)
      (<= (+ off w) (+ (* k 8) 8)))
      k
      -1)))

;; The rsp store `ins` to a candidate spill word, as that word, or -1.
(define (dse-store-word [ds : (& DseSlots)] [ins : mo.MirInstr]) : i64
  (let
    [op : i64 (cast ins.op : i64)]
    (if (and
      (or (= op mo.mir-op-store-r) (= op mo.mir-op-store-i))
      (= (cast ins.src1 : i64) r-rsp)
      (= (cast ins.dst : i64) no-reg))
      (dse-word ds (mo.mir-instr-disp ins) (cast ins.width : i64))
      -1)))

;; Subtract `by` from the ascending positions `v[from]`, `v[from + step]`, ...
;; that are <= `last`; returns the index after them.
(define (shift-down!
  [v : (&mut tail_ends.Vec)]
  [from : i64]
  [step : i64]
  [last : i64]
  [by : i64]) : i64
  (let
    [j : i64 from]
    (if (> by 0)
      (while (and (< j v.len) (<= (array-ref v.slots j) last))
        (-= (array-ref v.slots j) by)
        (+= j step))
      (while (and (< j v.len) (<= (array-ref v.slots j) last))
        (+= j step)))
    j))

;; Drop spill stores to a candidate word nothing reads back: their reload became
;; a register copy in `compact-block-xmm!`, or the value was used only in place.
;; `rep stosq`, whose `mem-bytes` is any number, is no reason to keep one: it
;; reads no memory, and %rdi holds no address of a candidate.
;; Any %rsp use this does not model as a plain access keeps every store (so a
;; Linux --debug %rbp frame skips this); --debug line rows move with the code.
(define (drop-dead-spill-stores!
  [b : (&mut mo.MirFnBuilder)]
  [ds : (&mut DseSlots)]
  [tails : (&mut TailEnds)]
  [anchor? : bool]) : unit
  (let
    [words : i64 (array-length ds.cand)]
    (when (= words 0) (return unit))
    (let
      [n : i64 b.instrs.len]
      [dead : i64 0]
      (for [i (it.range 0 n)]
        (let
          [ins : mo.MirInstr (array-ref b.instrs.slots i)]
          [op : i64 (cast ins.op : i64)]
          (when
            (or
              (= op mo.mir-op-leave)
              (and (= (cast ins.src2 : i64) r-rsp) (fx.mir-field-gp? (& ins) 0))
              (and
                (= (cast ins.dst : i64) r-rsp)
                (!= op mo.mir-op-alu-ri)
                (fx.mir-field-gp? (& ins) 2)))
            (return unit))
          (when
            (and (= (cast ins.src1 : i64) r-rsp) (fx.mir-field-gp? (& ins) 1))
            (cond
              ;; It names the frame, not a word of it.
              [(and anchor? (anchor-lea? (& ins))) unit]
              [(or (= op mo.mir-op-store-r) (= op mo.mir-op-store-i))
                (when (>= (dse-store-word ds ins) 0) (+= dead 1))]
              [(fx.mir-instr-mem? (& ins))
                ;; A read (or a partial or wide write: kept, and its word too).
                (let
                  [d0 : i64 (- (mo.mir-instr-disp ins) ds.bias)]
                  ;; At least 8, so a narrow read keeps the word after it too.
                  [d1 : i64 (+ d0 (fx.mir-instr-mem-bytes (& ins)))]
                  [lo : i64 (pick (< d0 0) 0 d0)]
                  [hi : i64 (pick (> d1 (* words 8)) (* words 8) d1)]
                  (when
                    (< lo hi)
                    (for [k (it.range (shr lo 3) (+ (shr (- hi 1) 3) 1))]
                      (set! (array-ref ds.cand k) false))))]
              ;; The prologue's page-probe loop bound.
              [(= op mo.mir-op-cmp-rr) unit]
              [else (return unit)]))))
      (when (= dead 0) (return unit))
      (let
        [any : bool false]
        (for [k (it.range 0 words)]
          (when (array-ref ds.cand k) (set! any true) (break)))
        (unless any (return unit)))
      (let
        [wp : i64 0]
        [bi : i64 0]
        [ai : i64 0]
        [li : i64 0]
        [lc : i64 0]
        ;; Positions up to each dropped store move by the drops before it.
        (for [i (it.range 0 n)]
          (let
            [ins : mo.MirInstr (array-ref b.instrs.slots i)]
            (if (>= (dse-store-word ds ins) 0)
              (let
                [by : i64 (- i wp)]
                (when
                  (< bi b.block-starts.len)
                  (set! bi (shift-down! (&mut b.block-starts) bi 1 i by)))
                (when
                  (< ai tails.at.len)
                  (set! ai (shift-down! (&mut tails.at) ai 1 i by)))
                (when
                  (< li tails.lo.len)
                  (set! li (shift-down! (&mut tails.lo) li 1 i by)))
                (when
                  (< lc b.locs.len)
                  (set! lc (shift-down! (&mut b.locs) lc 2 i by))))
              (begin
                (when (!= wp i) (set! (array-ref b.instrs.slots wp) ins))
                (+= wp 1)))))
        (when
          (< wp n)
          (let
            [by : i64 (- n wp)]
            (when
              (< bi b.block-starts.len)
              (set! bi (shift-down! (&mut b.block-starts) bi 1 n by)))
            (when
              (< ai tails.at.len)
              (set! ai (shift-down! (&mut tails.at) ai 1 n by)))
            (when
              (< li tails.lo.len)
              (set! li (shift-down! (&mut tails.lo) li 1 n by)))
            (when
              (< lc b.locs.len)
              (set! lc (shift-down! (&mut b.locs) lc 2 n by)))
            (set! b.instrs.len wp)))))))

(defstruct MirO2Wave
  (arena-handle i64)
  (lo i64)
  (hi i64)
  (plans (__tl_dyn-array O2Plan)))

(define (empty-blocks) : ir.CompilerIrBlockList
  (ir.CompilerIrBlockList.Array
    (ir.CompilerIrBlockSeq (__tl_make-array ir.CompilerIrBlock 0) 0)))

(define (empty-params) : ir.CompilerIrParamSeq
  (ir.CompilerIrParamSeq (__tl_make-array ir.CompilerIrParam 0) 0))

;; Pre-plan alloc/zero fusion, entry-word split, O2 regalloc, and wave escape.
(define (prepare-o2-plan
  ;; The function's vector width in bytes, or 0 (`precheck?`).
  [vw : i64]
  [bases : i64]
  [target : bs.CompilerBackendTarget]
  [pi : bs.CompilerBackendProgramIndex]
  [func : (& fn ir.CompilerIrFunction)]
  [dst-arena : i64]
  [dst-slot : u64]) : O2Plan
  (match func
    [(Function orig-fname _ _ _ (Array oseq) fabi0 _)
      (let
        [st pi.backend-state]
        [tp (bs.compiler-backend-state-emission-target-policy st)]
        [orig-sym : String
          (bo.compiler-backend-function-symbol-index pi orig-fname)]
        [orig-raw : String
          (bs.compiler-backend-symbol-text-index pi orig-fname)]
        [crypto? : bool (crypto-sym? (& orig-sym) (& orig-raw))]
        [zero? (> (alloc-zero-count oseq) 0)]
        [words
          (if (and
            (not crypto?)
            (not (bo.compiler-backend-index-c-export? pi orig-fname))
            (not (bs.compiler-backend-state-debug-info? st))
            (= (vec-abi-width fabi0) 0))
            (bc.compiler-backend-entry-word-params bases target pi func)
            (__tl_make-array i64 0))]
        [p-owned? (> (array-length words) 0)]
        [pre? (or zero? p-owned? crypto?)]
        [pre-fn
          (if pre?
            (let
              [c
                (match (ir.clone-compiler-ir-function func)
                  [(Function n ps r v blks fabi c?)
                    (let
                      [b0 : ir.CompilerIrBlockList
                        (if zero?
                          (be_prepare.compiler-backend-fuse-alloc-zero-blocks
                            pi
                            blks)
                          blks)]
                      [b1 : ir.CompilerIrBlockList
                        (if crypto?
                          (be_prepare.compiler-backend-sret-reuse-blocks
                            pi
                            (& ps)
                            v
                            b0)
                          b0)]
                      (ir.CompilerIrFunction.Function n ps r v b1 fabi c?))])]
              (if p-owned?
                (regalloc.compiler-reg-project-entry-words c words)
                c))
            (ir.CompilerIrFunction.Function
              0
              (empty-params)
              (ast.AstType.Unit)
              0
              (empty-blocks)
              (ir.CompilerIrFunctionAbi.Ordinary)
              false))]
        (match (if pre?
          (& pre-fn)
          func)
          [(Function fname params ret-ty orig-vars orig-blocks fabi cold?)
            (let
              [sunk : ir.CompilerIrBlockList
                (if crypto?
                  (empty-blocks)
                  (sink-offset-adds orig-blocks))]
              [moved? : bool
                (match (& sunk)
                  [(Array sseq) (> sseq.len 0)])]
              [sfn : ir.CompilerIrFunction
                (ir.CompilerIrFunction.Function
                  fname
                  (ir.clone-compiler-ir-param-seq params)
                  ret-ty
                  orig-vars
                  sunk
                  (ir.clone-compiler-ir-function-abi fabi)
                  cold?)]
              [pf
                (if moved?
                  (& sfn)
                  (if pre?
                    (& pre-fn)
                    func))]
              [rbp? : bool
                (and
                  (not cold?)
                  (not (bs.compiler-backend-state-debug-info? st))
                  (or
                    (< orig-vars 32)
                    (not (bs.compiler-backend-state-optimize-for-size? st))))]
              [no-disp : (__tl_dyn-array i64) (__tl_make-array i64 0)]
              [o2p : O2Plan
                (plan-o2 vw bases tp.abi st pi pf (& no-disp) rbp? crypto?)]
              (when (!= o2p.fail-reason fb-ok) (return o2p))
              ;; Only keep pre-regalloc `fold-gep-offsets` when `plan-o2`
              ;; actually spills and folding eliminates at least one spill of a
              ;; live variable; otherwise `sink-offset-adds` + `defer-scan`
              ;; already folds displacements without perturbing regalloc. Where
              ;; the first plan's loop depths are known (every plan keeps the
              ;; block order), only a nested loop's fold in a function that is
              ;; not cold is worth the second plan.
              (when
                (and
                  (not crypto?)
                  (or (not cold?) (= (array-length o2p.loop-depths) 0))
                  (regalloc.compiler-reg-assignment-table-has-spill? o2p.asgn))
                (let
                  [fg : FoldedGepBlocks
                    (fold-gep-offsets
                      bases
                      orig-vars
                      params
                      orig-blocks
                      (& o2p.loop-depths))]
                  (when
                    fg.any
                    (let
                      [fsunk : ir.CompilerIrBlockList
                        (sink-offset-adds (& fg.blocks))]
                      [fsunk? : bool
                        (match (& fsunk)
                          [(Array sseq) (> sseq.len 0)])]
                      [fsfn : ir.CompilerIrFunction
                        (ir.CompilerIrFunction.Function
                          fname
                          (ir.clone-compiler-ir-param-seq params)
                          ret-ty
                          orig-vars
                          (if fsunk?
                            fsunk
                            fg.blocks)
                          (ir.clone-compiler-ir-function-abi fabi)
                          cold?)]
                      [fo2p : O2Plan
                        (plan-o2
                          vw
                          bases
                          tp.abi
                          st
                          pi
                          (& fsfn)
                          (& fg.disp)
                          rbp?
                          crypto?)]
                      (when
                        (and
                          (= fo2p.fail-reason fb-ok)
                          (<
                            (count-non-dropped-spills
                              fo2p.asgn
                              (& fg.dropped)
                              orig-vars)
                            (count-non-dropped-spills
                              o2p.asgn
                              (& fg.dropped)
                              orig-vars)))
                        (when
                          (match (& fo2p.blocks)
                            [(Array s) (= s.len 0)])
                          (set!
                            fo2p.blocks
                            (match fsfn
                              [(Function _ _ _ _ fb _ _) fb])))
                        (set! o2p fo2p))))))
              (if (= dst-arena 0)
                (begin
                  (when
                    p-owned?
                    (set! o2p.params (ir.clone-compiler-ir-param-seq params)))
                  (when
                    (match (& o2p.blocks)
                      [(Array s) (= s.len 0)])
                    (if moved?
                      (set!
                        o2p.blocks
                        (match sfn
                          [(Function _ _ _ _ sb _ _) sb]))
                      (when
                        pre?
                        (set!
                          o2p.blocks
                          (match (& pre-fn)
                            [(Function _ _ _ _ pb _ _)
                              (ir.clone-compiler-ir-block-list pb)]))))))
                (let
                  [cb?
                    (match (& o2p.blocks)
                      [(Array s)
                        (and
                          (> s.len 0)
                          (unsafe
                            (!=
                              (ptr->int (__tl_array-data s.slots))
                              (ptr->int (__tl_array-data oseq.slots)))))])]
                  (in-arena
                    (unsafe
                      (arena.from-raw-handle dst-arena))
                    (let
                      [col (__tl_make-array i64 (array-length o2p.color))]
                      [gd (__tl_make-array i64 (array-length o2p.gep-disp))]
                      (for [i (it.range 0 (array-length col))]
                        (set! (array-ref col i) (array-ref o2p.color i)))
                      (for [i (it.range 0 (array-length gd))]
                        (set! (array-ref gd i) (array-ref o2p.gep-disp i)))
                      (unsafe
                        (ptr-write!
                          (int->ptr dst-slot : (MutPtr O2Plan))
                          (O2Plan
                            fb-ok
                            (cond
                              [cb?
                                (ir.clone-compiler-ir-block-list (& o2p.blocks))]
                              [moved?
                                (match (& sfn)
                                  [(Function _ _ _ _ sb _ _)
                                    (ir.clone-compiler-ir-block-list sb)])]
                              [pre?
                                (match (& pre-fn)
                                  [(Function _ _ _ _ pb _ _)
                                    (ir.clone-compiler-ir-block-list pb)])]
                              [else (empty-blocks)])
                            o2p.vars
                            (regalloc.compiler-reg-assignment-table-copy-with-capacity
                              o2p.asgn
                              0)
                            col
                            (if p-owned?
                              (ir.clone-compiler-ir-param-seq params)
                              (empty-params))
                            gd
                            (__tl_make-array i64 0)
                            o2p.vec-bytes)))))))
              o2p)]))]))

;; --debug (-O1, as the legacy optimized emitter): `.loc`/`.cv_loc` rows per
;; IR instruction, the Linux %rbp frame chain (saved first, described by CFI
;; and walked by the runtime backtrace) and the backtrace-map row. A packed
;; location is `file << 40 | line << 16 | column`, 0 for none.
(define (fp? [ctx : (& LeafCtx)]) : bool
  (and (> ctx.saved-cnt 0) (= (array-ref ctx.saved-regs 0) r-rbp)))

(define (dbg-loc
  [span-index : (& bs.CompilerBackendSourceSpanIndex)]
  [location : (& ir.CompilerMaybeSourceLocation)]) : i64
  (match location
    [(No) 0]
    [(Some loc)
      (let
        [file : i64
          (bs.compiler-backend-debug-file-number span-index loc.path-id)]
        [line : i64 (ast.ast-source-span-start-line loc.span)]
        [col : i64 (ast.ast-source-span-start-col loc.span)]
        (if (or (<= file 0) (> file 0x7fffff) (<= line 0) (> line 0xffffff))
          0
          (bit-or
            (shl file 40)
            (bit-or (shl line 16) (pick (or (< col 0) (> col 0xffff)) 0 col)))))]))

;; An instruction without its own location takes its function's.
(define (dbg-instr-loc
  [span-index : (& bs.CompilerBackendSourceSpanIndex)]
  [ispans : (& ir.CompilerSourceSpansInstrEntryList)]
  [fname : i64]
  [floc : i64]
  [ins : (& ir.CompilerIrInstr)]) : i64
  (let
    [loc : i64
      (dbg-loc
        span-index
        (&
          (ir.compiler-source-spans-instr-entries-lookup-location
            ispans
            (ir.compiler-ir-symbol-typed-id fname)
            ins)))]
    (pick (= loc 0) floc loc)))

;; The function's debug record.
(define (dbg-record
  [st : bs.CompilerBackendState]
  [pi : bs.CompilerBackendProgramIndex]
  [fname : i64]
  [fsrc : (& ir.CompilerMaybeSourceLocation)]
  [frame? : bool]
  [decl-file : i64]) : mir_dbg.MirDebugFn
  (unless
    (bs.compiler-backend-state-debug-info? st)
    (return (mir_dbg.MirDebugFn -1 "" "" 0 0 false 0 0 0 "" 0 0)))
  (mir_dbg.MirDebugFn
    (match (bo.compiler-backend-index-function-slot pi fname)
      [(LookupFound id) id]
      [(LookupMissing) -1])
    (tli.tli-package-display-name
      (bs.compiler-backend-symbol-text-index pi fname))
    (match fsrc
      [(No) ""]
      [(Some loc)
        (bs.compiler-backend-remap-debug-path
          st
          (ci.intern-compat-state-str
            (bs.compiler-backend-state-intern st)
            loc.path-id))])
    (match fsrc
      [(No) 0]
      [(Some loc) (ast.ast-source-span-start-line loc.span)])
    (match fsrc
      [(No) 0]
      [(Some loc) (ast.ast-source-span-start-col loc.span)])
    frame?
    0
    0
    decl-file
    (if (> decl-file 0)
      (str.copy (bs.compiler-backend-symbol-text-index pi fname))
      "")
    0
    0))

;; The DWARF5 rows of the formals. A formal nothing writes or takes the
;; address of, and whose type a debugger can read, lives in a stack home of
;; its own: `first` is 1 here and `place-debug-formals!` sets its offsets.
(define (debug-formals!
  [st : bs.CompilerBackendState]
  [fname : i64]
  [params : (& ir.CompilerIrParamSeq)]
  [blocks : (& ir.CompilerIrBlockList)]
  [scan : (&mut ScanInfo)]) : dbg_params.Vec
  (let
    [out : dbg_params.Vec (dbg_params.new)]
    [types : (__tl_dyn-array i64)
      (bs.compiler-backend-state-debug-formals st fname)]
    [graph (bs.compiler-backend-state-debug-types st)]
    [uncertain : (__tl_dyn-array bool)
      (__tl_make-array bool (array-length scan.var-tys))]
    (when
      (> params.len 0)
      (be_debug.compiler-backend-dwarf-uncertain-formals!
        blocks
        (&mut uncertain)))
    (for [i (it.range 0 params.len)]
      (match (& (array-ref params.slots i))
        [(Param name _ pid)
          (let
            [type-id : i64
              (be_debug.compiler-backend-dwarf-parameter-type (& types) i name)]
            [indirect : i64
              (match (& graph)
                [(Graph g)
                  (if (or
                    (< type-id 0)
                    (array-ref uncertain pid)
                    (pos-is-cell? (array-ref scan.ppos (* i 2))))
                    -1
                    (be_debug.compiler-backend-dwarf-parameter-indirect
                      g
                      type-id
                      (grp? (array-ref scan.var-tys pid))))]
                [(None) -1])]
            (when
              (>= indirect 0)
              (set! (array-ref scan.force-stack pid) true)
              (set! (array-ref scan.var-refs pid) true))
            (dbg_params.push-ref!
              (&mut out)
              (mir_dbg.MirDebugParam
                type-id
                (pick (>= indirect 0) 1 0)
                0
                (pick (> indirect 0) 1 0)
                (str.copy name))))]))
    out))

;; The %rbp offsets of the homes: %rsp + `in-base` is the CFA, %rbp + 16.
(define (place-debug-formals!
  [params : (& ir.CompilerIrParamSeq)]
  [tys : (& (__tl_dyn-array i64))]
  [slots : (& (__tl_dyn-array i64))]
  [in-base : i64]
  [formals : (&mut dbg_params.Vec)]) : unit
  (for [i (it.range 0 formals.len)]
    (when
      (!= (array-ref formals.slots i).first 0)
      (match (& (array-ref params.slots i))
        [(Param _ _ pid)
          (let
            [at : i64
              (+ (- (array-ref slots pid) in-base) mir_dbg.mir-debug-home-cfa)]
            (set! (array-ref formals.slots i).first at)
            (when
              (grp? (array-ref tys pid))
              (set! (array-ref formals.slots i).second (+ at 8))))]))))

(define (mir-leaf-active? [st : bs.CompilerBackendState]) : bool
  (!= (bs.compiler-backend-state-mir-data-sink-address st) 0))

(define (mir-try-emit-leaf-function-for-mode!
  [w : (&mut MirO2Wave)]
  [functions : (& fs ir.CompilerIrFunctionSeq)]
  [order : (& (__tl_dyn-array i64))]
  [pos : i64]
  [batch-pos-hi : i64]
  [bases : i64]
  [target : bs.CompilerBackendTarget]
  [avx2? : bool]
  [sse2? : bool]
  [avx512? : bool]
  [plan : bs.CompilerBackendRuntimePlan]
  [pi : bs.CompilerBackendProgramIndex]
  [func : (& ir.CompilerIrFunction)]
  [globals : (& ir.CompilerIrGlobalSeq)]
  [emit-entry : bool]
  [crt-entry : bool]
  [scratch-handle : i64]
  [ipra-ctx : i64]
  [cur-scc : i64]
  [spans : (& ir.CompilerSourceSpans)]
  [span-index : (& bs.CompilerBackendSourceSpanIndex)]) : opt64.Option
  (when
    (= (bs.compiler-backend-state-mir-data-sink-address pi.backend-state) 0)
    (return (None)))
  (let
    [st : bs.CompilerBackendState pi.backend-state]
    [tp : bs.CompilerBackendTargetPolicy
      (bs.compiler-backend-state-emission-target-policy st)]
    [o2? : bool (bs.compiler-backend-state-scalar-registers-enabled? st)]
    ;; The vector register width of the mode: 16 SSE2, 32 AVX2, 64 AVX-512,
    ;; 0 none.
    [vw : i64 (cond [sse2? 16] [avx2? 32] [avx512? 64] [else 0])]
    [scratch : arena.Arena
      (unsafe
        (arena.from-raw-handle scratch-handle))]
    (when
      (and
        (!= w.arena-handle 0)
        o2?
        (or (< pos w.lo) (>= pos w.hi))
        (> (- batch-pos-hi pos) 1))
      (let
        [whi : i64 (pick (< (+ pos 32) batch-pos-hi) (+ pos 32) batch-pos-hi)]
        (set! w.lo pos)
        (set! w.hi whi)
        (for [wp-pos (it.range pos whi)]
          (let
            [wf (& (array-ref functions.slots (array-ref order wp-pos)))]
            [slot (- wp-pos pos)]
            [slot-addr
              (unsafe
                (ptr->int (ptr-offset (__tl_array-data w.plans) slot)))]
            (set! (array-ref w.plans slot).fail-reason fb-lower-other)
            (let
              [fvw : i64 0]
              [wave-fail : i64
                (with-escape
                  scratch
                  (unsafe
                    (let
                      [pre : i64
                        (precheck? bases tp st plan pi wf vw (&mut fvw))]
                      (if (= pre fb-ok)
                        (let
                          [p : O2Plan
                            (prepare-o2-plan
                              fvw
                              bases
                              target
                              pi
                              wf
                              w.arena-handle
                              slot-addr)]
                          p.fail-reason)
                        pre))))]
              (when
                (!= wave-fail fb-ok)
                (set! (array-ref w.plans slot).fail-reason wave-fail)))))))
    (match func
      [(Function fname orig-params ret-ty orig-vars orig-blocks _ cold?)
        (let
          [va : VecAbi (vec-abi func)]
          [planned? : bool (and (>= pos w.lo) (< pos w.hi))]
          [none : O2Plan
            (O2Plan
              fb-lower-other
              (empty-blocks)
              0
              (regalloc.CompilerRegAssignmentTable 0)
              (__tl_make-array i64 0)
              (empty-params)
              (__tl_make-array i64 0)
              (__tl_make-array i64 0)
              0)]
          [taken : O2Plan
            (if planned?
              (replace! (array-ref w.plans (- pos w.lo)) none)
              none)]
          [sym : String (bo.compiler-backend-function-symbol-index pi fname)]
          [fvw : i64 0]
          (when
            (and planned? (!= taken.fail-reason fb-ok))
            (record-fallback!
              st
              (& sym)
              taken.fail-reason
              (& (refused-instr bases orig-blocks taken.fail-reason)))
            (return (None)))
          (unless
            planned?
            (let
              [pre : i64 (precheck? bases tp st plan pi func vw (&mut fvw))]
              (when
                (!= pre fb-ok)
                (record-fallback!
                  st
                  (& sym)
                  pre
                  (& (refused-instr bases orig-blocks pre)))
                (return (None)))))
          (let
            [fail-reason : i64 fb-ok]
            ;; -O2 planning, which a vector function takes at every level: its
            ;; vectors need the SIMD plan's homes.
            [vo2? : bool (or o2? (> fvw 0))]
            (match (with-escape
              scratch
              (unsafe
                (let
                  [wp : O2Plan
                    (cond
                      [planned? taken]
                      [o2? (prepare-o2-plan fvw bases target pi func 0 0)]
                      [vo2?
                        (prepare-o2-plan
                          fvw
                          bases
                          target
                          pi
                          (& (vec-const-indexes func))
                          0
                          0)]
                      [else taken])]
                  (if (and vo2? (!= wp.fail-reason fb-ok))
                    (begin
                      (record-fallback! st (& sym) wp.fail-reason "")
                      (opt64.Option.None))
                    (match orig-blocks
                      [(Array seq)
                        (when
                          (and (not vo2?) (> (alloc-zero-count seq) 0))
                          (set!
                            wp.blocks
                            (be_prepare.compiler-backend-fuse-alloc-zero-blocks
                              pi
                              (ir.clone-compiler-ir-block-list orig-blocks))))
                        (when
                          (and (not vo2?) (> (empty-block-count seq) 0))
                          (set!
                            wp.blocks
                            (if (match (& wp.blocks)
                              [(Array s) (> s.len 0)])
                              (drop-empty-blocks (& wp.blocks))
                              (drop-empty-blocks orig-blocks))))
                        (when
                          (and
                            (not vo2?)
                            (bs.compiler-backend-state-unoptimized? st))
                          (let
                            [fwd : ir.CompilerIrBlockList
                              (if (match (& wp.blocks)
                                [(Array s) (> s.len 0)])
                                (match (& wp.blocks)
                                  [(Array s)
                                    (forward-literal-divisors
                                      bases
                                      pi
                                      s
                                      orig-vars)])
                                (forward-literal-divisors
                                  bases
                                  pi
                                  seq
                                  orig-vars))]
                            (when
                              (match (& fwd)
                                [(Array s) (> s.len 0)])
                              (set! wp.blocks fwd))))
                        (when
                          (and
                            (not vo2?)
                            (> orig-vars 16)
                            (not (bs.compiler-backend-state-debug-info? st))
                            (let
                              [raw-n : String
                                (bs.compiler-backend-symbol-text-index pi fname)]
                              (crypto-sym? (& sym) (& raw-n))))
                          (let
                            [fused? : bool
                              (match (& wp.blocks)
                                [(Array s) (> s.len 0)])]
                            [no-orig : regalloc.CompilerRegColorOrigins
                              (regalloc.compiler-reg-color-origins 0 0)]
                            (if fused?
                              (let
                                [cfunc : ir.CompilerIrFunction
                                  (match (ir.clone-compiler-ir-function func)
                                    [(Function fn-n fn-p fn-r fn-v _ fn-a fn-c)
                                      (ir.CompilerIrFunction.Function
                                        fn-n
                                        fn-p
                                        fn-r
                                        fn-v
                                        (ir.clone-compiler-ir-block-list
                                          (& wp.blocks))
                                        fn-a
                                        fn-c)])]
                                [o1-plan : regalloc.CompilerRegPlan
                                  (regalloc.compiler-reg-plan-function-stack-only-with-representations-and-metrics
                                    (& cfunc)
                                    (bs.compiler-backend-state-metrics st)
                                    true)]
                                (set!
                                  wp.color
                                  (frame-colors-from-plan
                                    bases
                                    (bs.compiler-backend-program-index-representations-borrow
                                      pi)
                                    orig-params
                                    (& o1-plan)
                                    (& wp.blocks)
                                    (& no-orig)
                                    orig-vars)))
                              (let
                                [o1-plan : regalloc.CompilerRegPlan
                                  (regalloc.compiler-reg-plan-function-stack-only-with-representations-and-metrics
                                    func
                                    (bs.compiler-backend-state-metrics st)
                                    true)]
                                (set!
                                  wp.color
                                  (frame-colors-from-plan
                                    bases
                                    (bs.compiler-backend-program-index-representations-borrow
                                      pi)
                                    orig-params
                                    (& o1-plan)
                                    orig-blocks
                                    (& no-orig)
                                    orig-vars))))
                            unit))
                        (lower-blocks-and-commit!
                          wp.vec-bytes
                          bases
                          target
                          tp
                          st
                          plan
                          pi
                          (if (> wp.params.len 0)
                            (& wp.params)
                            orig-params)
                          (& va)
                          ret-ty
                          cold?
                          vo2?
                          wp.asgn
                          (& wp.color)
                          (pick vo2? wp.vars orig-vars)
                          (if (match (& wp.blocks)
                            [(Array s) (> s.len 0)])
                            (& wp.blocks)
                            orig-blocks)
                          (& sym)
                          globals
                          emit-entry
                          crt-entry
                          spans
                          span-index
                          fname
                          (bf.compiler-backend-compact-switch-blocks?
                            bases
                            pi
                            fname
                            seq
                            cold?)
                          ipra-ctx
                          cur-scc
                          (& wp.gep-disp)
                          (&mut fail-reason))])))))
              [(Some v) (Some v)]
              [(None) (None)])))])))