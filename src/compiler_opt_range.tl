;; compiler_opt_range.tl - Dominator-scoped Value-Range + KnownBits / CVP pass.
;;
;; Forward dominator-tree abstract interpretation tracking:
;;   1. Strictly wrapping-safe signed 64-bit closed intervals [lo, hi]
;;      (never assumes nsw; any arithmetic overflow falls back to Top).
;;   2. Per-bit (known_zero, known_one) masks tightened bidirectionally
;;      against [lo, hi].
;;   3. Scoped relational upper-bound facts (v < u, v <= u, passed checks).
;;
;; Rewrites preserve block labels and CFG edges (decided branches rewrite their
;; condition to a Bool literal rather than changing terminators), so the
;; caller's OptCfgContext stays valid for downstream sccp/cfg passes.
(import compiler_ast_types as ast)
(import compiler_backend_div_magic as be_div)
(import compiler_ir_types as ir)

(defmacro (ir-ty [t : Expr]) : Expr
  `(ir.ir-type-unpack ,t))

(import stdlib.arena)
(import stdlib.hashmap)
(import (hashmap.hashmap i64 i64) as opt_i64_i64_map)
(import stdlib.iterator)
(import stdlib.option)
(import (option.option i64) as option_i64)

(define opt-range-i64-max : i64
  9223372036854775807)
(define opt-range-i64-min : i64
  (- (- 0 9223372036854775807) 1))
(define opt-range-u64-all-ones : u64
  (cast (- 0 1) : u64))
(define opt-range-u64-sign-bit : u64
  (shl (cast 1 : u64) 63))
(define opt-range-kind-top : i64
  0)
(define opt-range-kind-known : i64
  1)
(define opt-range-kind-bottom : i64
  2)
(define opt-range-max-loop-blocks : i64
  256)

;; How many unique-predecessor edges above a latch refine its phi inputs.
(define opt-range-back-chain-fuel : i64
  6)

(defstruct OptRangeVal
  (lo i64)
  (hi i64)
  (kz u64)
  (ko u64)
  (kind i64))

(defenum OptRangeResult
  ;; The rewritten blocks and the frame size after any vars the rewrite added.
  (Result ir.CompilerIrBlockList i64))

(defstruct OptRangeTrailEntry
  (var i64)
  (lo i64)
  (hi i64)
  (kz u64)
  (ko u64)
  (kind i64))

;; Scoped relational fact: lhs + offset < rhs (strict? = true) or <= rhs.
;; For a passed bounds check `bounds_check idx, len`: when `len` is a runtime
;; length (<= INT64_MAX), `idx` is in [0, len - 1] so we record `idx < len`.
;; `kind = 0`: `lhs < rhs` (signed, with `lhs >= 0` tracked separately or checked)
;; `kind = 1`: `lhs <= rhs` (signed)
;; `kind = 2`: passed `bounds_check (lhs + offset), rhs` (offset >= 0)
;; `kind = 3`: `lhs != offset`
;; `kind = 64 + w`: the low `w` bits of `lhs` are not those of `offset`
;; `kind = 128 + w`: the signed low `w` bits of `lhs` are `>= offset`
;; `kind = 192 + w`: the signed low `w` bits of `lhs` are `<= offset`
(defstruct OptRangeRelFact
  (kind i64)
  (lhs i64)
  (rhs i64)
  (offset i64))

;; Compact per-var definition metadata collected in one pre-scan over the
;; function's blocks (allocated in the per-function scratch arena).
;; `def-kind`:
;;   0 = none / unsupported / multi-def
;;   1 = Mov (arg0 = src var, or -1)
;;   2 = BinOp (block = block-id, pos = instr-pos)
;;   3 = UnOp (block = block-id, pos = instr-pos)
;;   4 = Cast (block = block-id, pos = instr-pos)
;;   5 = Phi (block = block-id, pos = instr-pos)
;;   6 = Word (block = block-id, pos = instr-pos)
;;   7 = Select (block = block-id, pos = instr-pos)
;;   8 = Load (block = block-id, pos = instr-pos)
;;   9 = Gep (block = block-id, pos = instr-pos)
;; `var-flags` bits: 1=desc-handle 2=len-slot-ptr 4=shift-count-var 8=loop-header-phi 32=signed-int 64=unsigned-int
(defstruct OptRangeVarMeta
  ;; bits 0..6: flags, 8..11: def-kind, 12..19: width, 20..21: sat def-count
  (packed u32)
  (def-block i32)
  (def-pos i32)
  (copy-src-plus1 i32))

(defenum OptRangeBlockPlan
  (Keep)
  (Rewrite (__tl_dyn-array i64)))

(defstruct OptRangeState
  (outer-arena arena.Arena)
  (type-segment-bases i64)
  (frame i64)
  (block-count i64)
  (vals (__tl_dyn-array OptRangeVal))
  (meta (__tl_dyn-array OptRangeVarMeta))
  (trail (__tl_dyn-array OptRangeTrailEntry))
  (trail-len i64)
  (trail-cap i64)
  (rels (__tl_dyn-array OptRangeRelFact))
  (rel-len i64)
  (rel-cap i64)
  (block-dead (__tl_dyn-array bool))
  (dom-child-off (__tl_dyn-array i32))
  (dom-child-ids (__tl_dyn-array i32))
  (out-plans (__tl_dyn-array OptRangeBlockPlan))
  (any-changed bool)
  ;; The next free var id: action 14 adds one var per rewritten shift.
  (next-var i64)
  ;; Reusable per-function visited marks for `opt-range-collect-loop-blocks`.
  (loop-seen (__tl_dyn-array i32))
  (loop-epoch i64)
  ;; The vars a simulation of the current loop evaluates, in visiting order
  ;; (`opt-range-collect-need!`), and their marks for `loop-epoch`.
  (need (__tl_dyn-array i64))
  (need-len i64)
  (need-seen (__tl_dyn-array i32)))

(defstruct OptRangeNonneg
  (:lifetimes g)
  (iv (& g (__tl_dyn-array i64)))
  (rv (& g (__tl_dyn-array i64)))
  (fb (& g opt_i64_i64_map.Map)))

;; The function's read-only CFG view, borrowed from the caller for one pass.
(defstruct OptRangeCfg
  (:lifetimes b c g)
  (block-dense (& b (Slice ir.CompilerIrBlock)))
  (block-labels (& c (__tl_dyn-array i64)))
  (block-id-map (& c (__tl_dyn-array i64)))
  (reachable (& c (__tl_dyn-array bool)))
  (rpo-num (& c (__tl_dyn-array i32)))
  (tin (& c (__tl_dyn-array i32)))
  (tout (& c (__tl_dyn-array i32)))
  (pred-off (& c (__tl_dyn-array i32)))
  (pred-edges (& c (__tl_dyn-array i32)))
  (nonneg-globals (OptRangeNonneg g))
  ;; Only mark proven divides (`opt-divide-proofs-final`), rewrite nothing else.
  (divides-only? bool))

(define (opt-range-i64-arr [n : i64]) : (__tl_dyn-array i64)
  (__tl_make-array i64 n))

(define (opt-range-bool-arr [n : i64]) : (__tl_dyn-array bool)
  (__tl_make-array bool n))

(define (opt-range-val-arr [n : i64]) : (__tl_dyn-array OptRangeVal)
  (__tl_make-array OptRangeVal n))

(define (opt-range-val-copy [v : (& OptRangeVal)]) : OptRangeVal
  (OptRangeVal v.lo v.hi v.kz v.ko v.kind))

(define (opt-range-trail-copy [te : (& OptRangeTrailEntry)]) : OptRangeTrailEntry
  (OptRangeTrailEntry te.var te.lo te.hi te.kz te.ko te.kind))

(define (opt-range-trail-value [te : (& OptRangeTrailEntry)]) : OptRangeVal
  (OptRangeVal te.lo te.hi te.kz te.ko te.kind))

(define (opt-range-rel-copy [rf : (& OptRangeRelFact)]) : OptRangeRelFact
  (OptRangeRelFact rf.kind rf.lhs rf.rhs rf.offset))

(define (opt-r32 [a : (& (__tl_dyn-array i32))] [i : i64]) : i64
  (cast (array-ref a i) : i64))

(define (opt-rm-bits [st : (& OptRangeState)] [var : i64] [s : i64] [m : i64]) : i64
  (bit-and (shr (cast (array-ref st.meta var).packed : i64) s) m))

(define (opt-rm-set!
  [st : (&mut OptRangeState)]
  [var : i64]
  [s : i64]
  [m : i64]
  [v : i64]) : unit
  (let
    [p : i64 (cast (array-ref st.meta var).packed : i64)]
    (set!
      (array-ref st.meta var).packed
      (cast
        (bit-or (bit-and p (bit-not (shl m s))) (shl (bit-and v m) s))
        : u32))))

(define (opt-rm-kind [st : (& OptRangeState)] [var : i64]) : i64
  (opt-rm-bits st var 8 15))

(define (opt-rm-blk [st : (& OptRangeState)] [var : i64]) : i64
  (cast (array-ref st.meta var).def-block : i64))

(define (opt-rm-pos [st : (& OptRangeState)] [var : i64]) : i64
  (cast (array-ref st.meta var).def-pos : i64))

(define (opt-range-flag? [st : (& OptRangeState)] [var : i64] [bit : i64]) : bool
  (and
    (>= var 0)
    (< var st.frame)
    (!= (bit-and (cast (array-ref st.meta var).packed : i64) bit) 0)))

(define (opt-range-flag-set!
  [st : (&mut OptRangeState)]
  [var : i64]
  [bit : i64]) : unit
  (when
    (and (>= var 0) (< var st.frame))
    (set!
      (array-ref st.meta var).packed
      (cast
        (bit-or (cast (array-ref st.meta var).packed : i64) (bit-and bit 127))
        : u32))))

;; --- Wrapping-safe arithmetic helpers ----------------------------------------
(define (opt-range-min-i64 [a : i64] [b : i64]) : i64
  (if (< a b)
    a
    b))

(define (opt-range-max-i64 [a : i64] [b : i64]) : i64
  (if (> a b)
    a
    b))

(define (opt-range-safe-add [a : i64] [b : i64]) : option_i64.Option
  (cond
    [(and (> b 0) (> a (- opt-range-i64-max b))) (None)]
    [(and (< b 0) (< a (- opt-range-i64-min b))) (None)]
    [else (Some (+ a b))]))

(define (opt-range-safe-sub [a : i64] [b : i64]) : option_i64.Option
  (cond
    [(and (< b 0) (> a (+ opt-range-i64-max b))) (None)]
    [(and (> b 0) (< a (+ opt-range-i64-min b))) (None)]
    [else (Some (- a b))]))

(define (opt-range-safe-mul [a : i64] [b : i64]) : option_i64.Option
  (cond
    [(or (= a 0) (= b 0)) (Some 0)]
    [(= a 1) (Some b)]
    [(= b 1) (Some a)]
    [(and (= a opt-range-i64-min) (= b -1)) (None)]
    [(and (= b opt-range-i64-min) (= a -1)) (None)]
    [(or (= a opt-range-i64-min) (= b opt-range-i64-min)) (None)]
    [else
      (let
        [neg? : bool (not (= (< a 0) (< b 0)))]
        [aa : i64
          (if (< a 0)
            (- 0 a)
            a)]
        [bb : i64
          (if (< b 0)
            (- 0 b)
            b)]
        (if (<= aa (/ opt-range-i64-max bb))
          (Some (* a b))
          (if (and
            neg?
            (= (* (cast aa : u64) (cast bb : u64)) opt-range-u64-sign-bit))
            (Some opt-range-i64-min)
            (None))))]))

(define (opt-range-u64-fill-right [x : u64]) : u64
  (let
    [v : u64 x]
    (set! v (bit-or v (shr v 1)))
    (set! v (bit-or v (shr v 2)))
    (set! v (bit-or v (shr v 4)))
    (set! v (bit-or v (shr v 8)))
    (set! v (bit-or v (shr v 16)))
    (set! v (bit-or v (shr v 32)))
    v))

(define (opt-range-u64-low-mask [bits : i64]) : u64
  (cond
    [(<= bits 0) (cast 0 : u64)]
    [(>= bits 64) opt-range-u64-all-ones]
    [else (- (shl (cast 1 : u64) bits) (cast 1 : u64))]))

;; Low bit mask preserved by adding `step > 0`: for `step` divisible by `2^k`,
;; returns `(1 << k) - 1`, else 0.
(define (opt-range-step-low-mask [step : i64]) : u64
  (if (<= step 0)
    (cast 0 : u64)
    (let
      [su : u64 (cast step : u64)]
      (- (bit-and su (- (cast 0 : u64) su)) (cast 1 : u64)))))

;; --- Range constructors & cross-tightening -----------------------------------
(define (opt-range-top) : OptRangeVal
  (OptRangeVal
    opt-range-i64-min
    opt-range-i64-max
    (cast 0 : u64)
    (cast 0 : u64)
    opt-range-kind-top))

(define (opt-range-bottom) : OptRangeVal
  (OptRangeVal
    0
    -1
    opt-range-u64-all-ones
    opt-range-u64-all-ones
    opt-range-kind-bottom))

(define (opt-range-const [c : i64]) : OptRangeVal
  (let
    [u : u64 (cast c : u64)]
    (OptRangeVal c c (bit-not u) u opt-range-kind-known)))

(define (opt-range-tighten
  [lo-in : i64]
  [hi-in : i64]
  [kz-in : u64]
  [ko-in : u64]) : OptRangeVal
  (if (or (> lo-in hi-in) (not (= (bit-and kz-in ko-in) (cast 0 : u64))))
    (opt-range-bottom)
    (let
      [lo : i64 lo-in]
      [hi : i64 hi-in]
      [kz : u64 kz-in]
      [ko : u64 ko-in]
      ;; Derive known prefix bits when [lo, hi] stays in one sign half.
      (when
        (or (>= lo 0) (< hi 0))
        (let
          [lu : u64 (cast lo : u64)]
          [hu : u64 (cast hi : u64)]
          [diff : u64 (bit-xor lu hu)]
          [same-mask : u64 (bit-not (opt-range-u64-fill-right diff))]
          (set! kz (bit-or kz (bit-and same-mask (bit-not lu))))
          (set! ko (bit-or ko (bit-and same-mask lu)))))
      (when
        (not (= (bit-and kz ko) (cast 0 : u64)))
        (return (opt-range-bottom)))
      ;; Tighten [lo, hi] from known sign bit and known zero/one masks.
      (when
        (or
          (not (= (bit-and kz opt-range-u64-sign-bit) (cast 0 : u64)))
          (not (= (bit-and ko opt-range-u64-sign-bit) (cast 0 : u64))))
        (let
          [bit-lo : i64 (cast ko : i64)]
          [bit-hi : i64 (cast (bit-not kz) : i64)]
          (when (> bit-lo lo) (set! lo bit-lo))
          (when (< bit-hi hi) (set! hi bit-hi))))
      (if (> lo hi)
        (opt-range-bottom)
        (if (and
          (= lo opt-range-i64-min)
          (= hi opt-range-i64-max)
          (= kz (cast 0 : u64))
          (= ko (cast 0 : u64)))
          (opt-range-top)
          (OptRangeVal lo hi kz ko opt-range-kind-known))))))

(define (opt-range-interval [lo : i64] [hi : i64]) : OptRangeVal
  (opt-range-tighten lo hi (cast 0 : u64) (cast 0 : u64)))

(define (opt-range-bits [kz : u64] [ko : u64]) : OptRangeVal
  (opt-range-tighten opt-range-i64-min opt-range-i64-max kz ko))

(define (opt-range-is-const? [r : (& OptRangeVal)]) : bool
  (and (= r.kind opt-range-kind-known) (= r.lo r.hi)))

(define (opt-range-meet [a : (& OptRangeVal)] [b : (& OptRangeVal)]) : OptRangeVal
  (cond
    [(or (= a.kind opt-range-kind-bottom) (= b.kind opt-range-kind-bottom))
      (opt-range-bottom)]
    [(= a.kind opt-range-kind-top) (OptRangeVal b.lo b.hi b.kz b.ko b.kind)]
    [(= b.kind opt-range-kind-top) (OptRangeVal a.lo a.hi a.kz a.ko a.kind)]
    [else
      (opt-range-tighten
        (opt-range-max-i64 a.lo b.lo)
        (opt-range-min-i64 a.hi b.hi)
        (bit-or a.kz b.kz)
        (bit-or a.ko b.ko))]))

(define (opt-range-join [a : (& OptRangeVal)] [b : (& OptRangeVal)]) : OptRangeVal
  (cond
    [(= a.kind opt-range-kind-bottom) (OptRangeVal b.lo b.hi b.kz b.ko b.kind)]
    [(= b.kind opt-range-kind-bottom) (OptRangeVal a.lo a.hi a.kz a.ko a.kind)]
    [(or (= a.kind opt-range-kind-top) (= b.kind opt-range-kind-top))
      (opt-range-top)]
    [else
      (opt-range-tighten
        (opt-range-min-i64 a.lo b.lo)
        (opt-range-max-i64 a.hi b.hi)
        (bit-and a.kz b.kz)
        (bit-and a.ko b.ko))]))

(define (opt-range-subset? [sub : (& OptRangeVal)] [sup : (& OptRangeVal)]) : bool
  (cond
    [(= sub.kind opt-range-kind-bottom) true]
    [(= sup.kind opt-range-kind-top) true]
    [(or (= sub.kind opt-range-kind-top) (= sup.kind opt-range-kind-bottom))
      false]
    [else
      (and
        (>= sub.lo sup.lo)
        (<= sub.hi sup.hi)
        (= (bit-and sup.kz (bit-not sub.kz)) (cast 0 : u64))
        (= (bit-and sup.ko (bit-not sub.ko)) (cast 0 : u64)))]))

;; --- Type classification helpers ---------------------------------------------
(define (opt-range-ir-int-width [ty : ir.CompilerIrType]) : i64
  (if (ir.ir-type-bool? ty)
    1
    (ir.ir-type-int-width ty)))

(define (opt-range-type-signed? [ty : (& ast.AstType)]) : bool
  (match ty
    [(or (I64) (I32) (I16) (I8)) true]
    [_ false]))

(define (opt-range-type-unsigned? [ty : (& ast.AstType)]) : bool
  (match ty
    [(or (Bool) (Char)) true]
    [_ (ir.ir-type-ref-unsigned? ty)]))

(define (opt-range-type-int-width [ty : (& ast.AstType)]) : i64
  (match ty
    [(Bool) 1]
    [_ (ir.ir-type-ref-int-width ty)]))

(define (opt-range-type-is-i64? [ty : (& ast.AstType)]) : bool
  (match ty
    [(I64) true]
    [_ false]))

(define (opt-range-range-for-type [ty : (& ast.AstType)]) : OptRangeVal
  (match ty
    [(Bool) (opt-range-interval 0 1)]
    [(or (U8) (Char)) (opt-range-interval 0 255)]
    [(U16) (opt-range-interval 0 65535)]
    [(U32) (opt-range-interval 0 4294967295)]
    [(I8) (opt-range-interval -128 127)]
    [(I16) (opt-range-interval -32768 32767)]
    [(I32) (opt-range-interval -2147483648 2147483647)]
    [_ (opt-range-top)]))

(define (opt-range-descriptor-handle-type?
  [type-segment-bases : i64]
  [ty : (& ast.AstType)]) : bool
  (match ty
    [(or (String) (Str) (Bytes) (DynArray _) (Slice _)) true]
    [(or (Ref _ inner) (MutRef _ inner))
      (or
        (ast.ast-type-segment-bases-fat-referent? type-segment-bases inner)
        (opt-range-descriptor-handle-type?
          type-segment-bases
          (& (ast.ast-type-segment-bases-get type-segment-bases inner))))]
    [(Region _ inner)
      (opt-range-descriptor-handle-type?
        type-segment-bases
        (& (ast.ast-type-segment-bases-get type-segment-bases inner)))]
    [_ false]))

;; --- Scoped state & undo trail -----------------------------------------------
(define (opt-range-var-trackable? [st : (& OptRangeState)] [var : i64]) : bool
  (and (>= var 0) (< var st.frame) (<= (opt-rm-bits st var 20 3) 1)))

(define (opt-range-var-get [st : (& OptRangeState)] [var : i64]) : OptRangeVal
  (if (not (opt-range-var-trackable? st var))
    (opt-range-top)
    (opt-range-val-copy (& (array-ref st.vals var)))))

(define (opt-range-trail-grow! [st : (&mut OptRangeState)]) : unit
  (let
    [old-cap : i64 st.trail-cap]
    [new-cap : i64
      (if (< old-cap 64)
        64
        (* old-cap 2))]
    [nt : (__tl_dyn-array OptRangeTrailEntry)
      (unsafe
        (__tl_make-array-uninit OptRangeTrailEntry new-cap))]
    (for [i (iterator.range 0 st.trail-len)]
      (set! (array-ref nt i) (opt-range-trail-copy (& (array-ref st.trail i)))))
    (set! st.trail nt)
    (set! st.trail-cap new-cap)))

(define (opt-range-var-set!
  [st : (&mut OptRangeState)]
  [var : i64]
  [val : (& OptRangeVal)]) : unit
  (when
    (opt-range-var-trackable? st var)
    (let
      [old : OptRangeVal (opt-range-val-copy (& (array-ref st.vals var)))]
      (when
        (or
          (!= old.kind val.kind)
          (!= old.lo val.lo)
          (!= old.hi val.hi)
          (!= old.kz val.kz)
          (!= old.ko val.ko))
        (when (>= st.trail-len st.trail-cap) (opt-range-trail-grow! st))
        (let
          [idx : i64 st.trail-len]
          (set!
            (array-ref st.trail idx)
            (OptRangeTrailEntry var old.lo old.hi old.kz old.ko old.kind))
          (set! st.trail-len (+ idx 1)))
        (set! (array-ref st.vals var) (opt-range-val-copy val))))))

(define (opt-range-var-refine!
  [st : (&mut OptRangeState)]
  [var : i64]
  [bound : (& OptRangeVal)]) : unit
  (when
    (opt-range-var-trackable? st var)
    (let
      [cur : OptRangeVal (opt-range-var-get st var)]
      [next : OptRangeVal (opt-range-meet (& cur) bound)]
      (opt-range-var-set! st var (& next)))))

(define (opt-range-trail-rollback! [st : (&mut st OptRangeState)] [mark : i64]) : unit
  (while (> st.trail-len mark)
    (let
      [idx : i64 (- st.trail-len 1)]
      [te : (& st OptRangeTrailEntry) (& (array-ref st.trail idx))]
      (set! (array-ref st.vals te.var) (opt-range-trail-value te))
      (set! st.trail-len idx))))

(define (opt-range-rel-push!
  [st : (&mut OptRangeState)]
  [kind : i64]
  [lhs : i64]
  [rhs : i64]
  [offset : i64]) : unit
  (when
    (and
      (>= lhs 0)
      (>= rhs 0)
      (opt-range-var-trackable? st lhs)
      (opt-range-var-trackable? st rhs))
    (when
      (>= st.rel-len st.rel-cap)
      (let
        [old-cap : i64 st.rel-cap]
        [new-cap : i64
          (if (< old-cap 32)
            32
            (* old-cap 2))]
        [nr : (__tl_dyn-array OptRangeRelFact)
          (unsafe
            (__tl_make-array-uninit OptRangeRelFact new-cap))]
        (for [i (iterator.range 0 st.rel-len)]
          (set! (array-ref nr i) (opt-range-rel-copy (& (array-ref st.rels i)))))
        (set! st.rels nr)
        (set! st.rel-cap new-cap)))
    (let
      [idx : i64 st.rel-len]
      (set! (array-ref st.rels idx) (OptRangeRelFact kind lhs rhs offset))
      (set! st.rel-len (+ idx 1)))))

(define (opt-range-resolve-copy [st : (& OptRangeState)] [var : i64]) : i64
  (let
    [cur : i64 var]
    [steps : i64 0]
    (while (and (>= cur 0) (< cur st.frame) (< steps 16))
      (let
        [src : i64 (- (cast (array-ref st.meta cur).copy-src-plus1 : i64) 1)]
        (if (and (>= src 0) (opt-range-var-trackable? st cur))
          (begin
            (set! cur src)
            (+= steps 1))
          (set! steps 16))))
    cur))

;; Whether the program proved global `sym` non-negative at every point.
(define (opt-range-nonneg-global? [ng : (OptRangeNonneg g)] [sym : i64]) : bool
  (or
    (if (< (cast sym : u64) (cast (array-length ng.iv) : u64))
      (!= (array-ref ng.iv sym) 0)
      (let
        [rel : i64 (- sym (ir.compiler-ir-symbol-base))]
        (and
          (< (cast rel : u64) (cast (array-length ng.rv) : u64))
          (!= (array-ref ng.rv rel) 0))))
    (and (> ng.fb.len 0) (opt_i64_i64_map.contains? ng.fb sym))))

(define (opt-range-value-get
  [st : (& OptRangeState)]
  [val : (& ir.CompilerIrValue)]) : OptRangeVal
  (match val
    [(I64 c) (opt-range-const c)]
    [(Bool b)
      (opt-range-const
        (if b
          1
          0))]
    [(Char ch) (opt-range-const (cast ch : i64))]
    [(Var v)
      (let
        [r1 : OptRangeVal (opt-range-var-get st v)]
        [root : i64 (opt-range-resolve-copy st v)]
        (if (= root v)
          r1
          (let
            [r2 : OptRangeVal (opt-range-var-get st root)]
            (opt-range-meet (& r1) (& r2)))))]
    [_ (opt-range-top)]))

;; --- Transfer functions (strictly wrapping-safe) -----------------------------
(define (opt-range-u64-bounds [r : (& OptRangeVal)]) : OptRangeVal
  ;; Reuse OptRangeVal.lo / hi bits to carry unsigned [ulo, uhi] as kz/ko:
  ;; kz = ulo, ko = uhi.
  (cond
    [(= r.kind opt-range-kind-bottom)
      (OptRangeVal
        0
        0
        opt-range-u64-all-ones
        (cast 0 : u64)
        opt-range-kind-bottom)]
    [(= r.kind opt-range-kind-top)
      (OptRangeVal 0 0 (cast 0 : u64) opt-range-u64-all-ones opt-range-kind-top)]
    [(or (>= r.lo 0) (< r.hi 0))
      (let
        [ulo : u64 (cast r.lo : u64)]
        [uhi : u64 (cast r.hi : u64)]
        (OptRangeVal 0 0 ulo uhi opt-range-kind-known))]
    [else
      (let
        [ulo : u64 r.ko]
        [uhi : u64 (bit-not r.kz)]
        (OptRangeVal 0 0 ulo uhi opt-range-kind-known))]))

(define (opt-range-clamp-unsigned [r : (& OptRangeVal)] [w : i64]) : OptRangeVal
  (let
    [mask : u64 (opt-range-u64-low-mask w)]
    [kz : u64 (bit-or r.kz (bit-not mask))]
    [ko : u64 (bit-and r.ko mask)]
    [max-u : i64 (cast mask : i64)]
    (if (and (= r.kind opt-range-kind-known) (>= r.lo 0) (<= r.hi max-u))
      (opt-range-tighten r.lo r.hi kz ko)
      (opt-range-tighten 0 max-u kz ko))))

(define (opt-range-var-matches-type?
  [st : (& OptRangeState)]
  [var : i64]
  [ty : (& ast.AstType)]) : bool
  (let
    [w : i64 (opt-range-type-int-width ty)]
    (and
      (>= var 0)
      (< var st.frame)
      (> w 0)
      (= (opt-rm-bits st var 12 255) w)
      (or
        (= w 64)
        (and
          (= (opt-range-flag? st var 32) (opt-range-type-signed? ty))
          (= (opt-range-flag? st var 64) (opt-range-type-unsigned? ty)))))))

(define (opt-range-val-matches-type?
  [st : (& OptRangeState)]
  [val : (& ir.CompilerIrValue)]
  [ty : (& ast.AstType)]) : bool
  (match val
    [(Var v) (opt-range-var-matches-type? st v ty)]
    [_ true]))

(define (opt-range-clamp-signed [r : (& OptRangeVal)] [ty : (& ast.AstType)]) : OptRangeVal
  (let
    [type-r : OptRangeVal (opt-range-range-for-type ty)]
    (if (and
      (= r.kind opt-range-kind-known)
      (>= r.lo type-r.lo)
      (<= r.hi type-r.hi))
      (opt-range-val-copy r)
      type-r)))

;; Project an abstract value `r` onto the truncated/modular semantics of `ty`.
;; 64-bit types keep `r` verbatim; narrower unsigned/char types mask to low `w`
;; bits; narrower signed types keep `r` only when already in range, else widen
;; to the full signed interval of `ty`.
(define (opt-range-clamp-to-type [r : (& OptRangeVal)] [ty : (& ast.AstType)]) : OptRangeVal
  (let
    [w : i64 (opt-range-type-int-width ty)]
    (cond
      [(= r.kind opt-range-kind-bottom) (opt-range-bottom)]
      [(or (= w 0) (= w 64)) (opt-range-val-copy r)]
      [(= w 1)
        (if (and (= r.kind opt-range-kind-known) (>= r.lo 0) (<= r.hi 1))
          (opt-range-val-copy r)
          (opt-range-interval 0 1))]
      [(opt-range-type-unsigned? ty) (opt-range-clamp-unsigned r w)]
      [(opt-range-type-signed? ty) (opt-range-clamp-signed r ty)]
      [else (opt-range-val-copy r)])))

(define (opt-range-eval-cast
  [r : (& OptRangeVal)]
  [from-ty : (& ast.AstType)]
  [to-ty : (& ast.AstType)]) : OptRangeVal
  (let
    [fw : i64 (opt-range-type-int-width from-ty)]
    [tw : i64 (opt-range-type-int-width to-ty)]
    (cond
      [(or (= fw 0) (= tw 0)) (opt-range-top)]
      [(= r.kind opt-range-kind-bottom) (opt-range-bottom)]
      [(and (= fw 64) (= tw 64)) (opt-range-val-copy r)]
      ;; Casting to Bool tests `!= 0`, not bit 0.
      [(= tw 1) (opt-range-range-for-type to-ty)]
      ;; Widening keeps the value only when the target can represent every
      ;; source value: unsigned into wider or unsigned, signed into signed,
      ;; or signed into u64 (whose range is stored in the 64-bit signed view).
      [(and
          (< fw 64)
          (>= tw fw)
          (opt-range-type-unsigned? from-ty)
          (or (> tw fw) (opt-range-type-unsigned? to-ty)))
        (opt-range-clamp-unsigned r fw)]
      [(and
          (< fw 64)
          (>= tw fw)
          (opt-range-type-signed? from-ty)
          (or (= tw 64) (opt-range-type-signed? to-ty)))
        (opt-range-clamp-signed r from-ty)]
      [(and (< tw 64) (opt-range-type-unsigned? to-ty))
        (opt-range-clamp-unsigned r tw)]
      [(and (< tw 64) (opt-range-type-signed? to-ty))
        (opt-range-clamp-signed r to-ty)]
      [else (opt-range-range-for-type to-ty)])))

(define (opt-range-eval-add [a : (& OptRangeVal)] [b : (& OptRangeVal)]) : OptRangeVal
  (if (or (= a.kind opt-range-kind-bottom) (= b.kind opt-range-kind-bottom))
    (opt-range-bottom)
    (let
      ;; Wrapping-safe known-bits addition: every concrete sum bit i is known
      ;; iff neither operand is unknown at bit i and min/max carry-ins agree.
      [a-min : u64 a.ko]
      [a-max : u64 (bit-not a.kz)]
      [b-min : u64 b.ko]
      [b-max : u64 (bit-not b.kz)]
      [sum-min : u64 (+ a-min b-min)]
      [sum-max : u64 (+ a-max b-max)]
      [a-unk : u64 (bit-not (bit-or a.kz a.ko))]
      [b-unk : u64 (bit-not (bit-or b.kz b.ko))]
      [known : u64
        (bit-not (bit-or (bit-or a-unk b-unk) (bit-xor sum-min sum-max)))]
      [res-kz : u64 (bit-and known (bit-not sum-min))]
      [res-ko : u64 (bit-and known sum-min)]
      (match (opt-range-safe-add a.lo b.lo)
        [(Some lo)
          (match (opt-range-safe-add a.hi b.hi)
            [(Some hi) (opt-range-tighten lo hi res-kz res-ko)]
            [(None) (opt-range-bits res-kz res-ko)])]
        [(None) (opt-range-bits res-kz res-ko)]))))

(define (opt-range-eval-sub [a : (& OptRangeVal)] [b : (& OptRangeVal)]) : OptRangeVal
  (if (or (= a.kind opt-range-kind-bottom) (= b.kind opt-range-kind-bottom))
    (opt-range-bottom)
    (match (opt-range-safe-sub a.lo b.hi)
      [(Some lo)
        (match (opt-range-safe-sub a.hi b.lo)
          [(Some hi) (opt-range-interval lo hi)]
          [(None) (opt-range-top)])]
      [(None) (opt-range-top)])))

(define (opt-range-eval-mul [a : (& OptRangeVal)] [b : (& OptRangeVal)]) : OptRangeVal
  (if (or (= a.kind opt-range-kind-bottom) (= b.kind opt-range-kind-bottom))
    (opt-range-bottom)
    (match (opt-range-safe-mul a.lo b.lo)
      [(None) (opt-range-top)]
      [(Some p1)
        (match (opt-range-safe-mul a.lo b.hi)
          [(None) (opt-range-top)]
          [(Some p2)
            (match (opt-range-safe-mul a.hi b.lo)
              [(None) (opt-range-top)]
              [(Some p3)
                (match (opt-range-safe-mul a.hi b.hi)
                  [(None) (opt-range-top)]
                  [(Some p4)
                    (let
                      [lo : i64
                        (opt-range-min-i64
                          (opt-range-min-i64 p1 p2)
                          (opt-range-min-i64 p3 p4))]
                      [hi : i64
                        (opt-range-max-i64
                          (opt-range-max-i64 p1 p2)
                          (opt-range-max-i64 p3 p4))]
                      (opt-range-interval lo hi))])])])])))

(define (opt-range-eval-div
  [a : (& OptRangeVal)]
  [b : (& OptRangeVal)]
  [ty : (& ast.AstType)]) : OptRangeVal
  (cond
    [(or (= a.kind opt-range-kind-bottom) (= b.kind opt-range-kind-bottom))
      (opt-range-bottom)]
    [(opt-range-type-signed? ty)
      (if (> b.lo 0)
        (let
          [lo : i64
            (if (>= a.lo 0)
              (/ a.lo b.hi)
              (/ a.lo b.lo))]
          [hi : i64
            (if (>= a.hi 0)
              (/ a.hi b.lo)
              (/ a.hi b.hi))]
          (opt-range-interval lo hi))
        (opt-range-top))]
    [(ir.ir-type-ref-u64? ty)
      (let
        [ua : OptRangeVal (opt-range-u64-bounds a)]
        [ub : OptRangeVal (opt-range-u64-bounds b)]
        [ublo : u64 ub.kz]
        [ubhi : u64 ub.ko]
        (if (>= ublo (cast 2 : u64))
          (opt-range-interval
            (cast (/ ua.kz ubhi) : i64)
            (cast (/ ua.ko ublo) : i64))
          (if (and (= ublo (cast 1 : u64)) (>= a.lo 0))
            (opt-range-interval (cast (/ ua.kz ubhi) : i64) a.hi)
            (opt-range-top))))]
    [else (opt-range-top)]))

(define (opt-range-eval-mod
  [a : (& OptRangeVal)]
  [b : (& OptRangeVal)]
  [ty : (& ast.AstType)]) : OptRangeVal
  (cond
    [(or (= a.kind opt-range-kind-bottom) (= b.kind opt-range-kind-bottom))
      (opt-range-bottom)]
    [(opt-range-type-signed? ty)
      (cond
        [(and (> b.lo 0) (opt-range-is-const? a) (opt-range-is-const? b))
          (opt-range-const (% a.lo b.lo))]
        [(and (> b.lo 0) (>= a.lo 0) (< a.hi b.lo)) (opt-range-val-copy a)]
        [(or (> b.lo 0) (and (< b.hi 0) (> b.lo opt-range-i64-min)))
          (let
            [max-r : i64
              (if (> b.lo 0)
                (- b.hi 1)
                (- (- 0 b.lo) 1))]
            [lo : i64
              (if (>= a.lo 0)
                0
                (opt-range-max-i64 a.lo (- 0 max-r)))]
            [hi : i64
              (if (<= a.hi 0)
                0
                (opt-range-min-i64 a.hi max-r))]
            (opt-range-interval lo hi))]
        [else (opt-range-top)])]
    [(ir.ir-type-ref-u64? ty)
      (if (> b.lo 0)
        (let
          [max-r : i64 (- b.hi 1)]
          [hi : i64
            (if (>= a.lo 0)
              (opt-range-min-i64 a.hi max-r)
              max-r)]
          (opt-range-interval 0 hi))
        (opt-range-top))]
    [else (opt-range-top)]))

(define (opt-range-eval-bitand [a : (& OptRangeVal)] [b : (& OptRangeVal)]) : OptRangeVal
  (if (or (= a.kind opt-range-kind-bottom) (= b.kind opt-range-kind-bottom))
    (opt-range-bottom)
    (let
      [kz : u64 (bit-or a.kz b.kz)]
      [ko : u64 (bit-and a.ko b.ko)]
      [lo : i64 opt-range-i64-min]
      [hi : i64 opt-range-i64-max]
      (when
        (or (>= a.lo 0) (>= b.lo 0))
        (set! lo 0)
        (when (>= a.lo 0) (set! hi (opt-range-min-i64 hi a.hi)))
        (when (>= b.lo 0) (set! hi (opt-range-min-i64 hi b.hi))))
      (opt-range-tighten lo hi kz ko))))

(define (opt-range-eval-bitor [a : (& OptRangeVal)] [b : (& OptRangeVal)]) : OptRangeVal
  (if (or (= a.kind opt-range-kind-bottom) (= b.kind opt-range-kind-bottom))
    (opt-range-bottom)
    (let
      [kz : u64 (bit-and a.kz b.kz)]
      [ko : u64 (bit-or a.ko b.ko)]
      [lo : i64
        (if (and (>= a.lo 0) (>= b.lo 0))
          (opt-range-max-i64 a.lo b.lo)
          opt-range-i64-min)]
      (opt-range-tighten lo opt-range-i64-max kz ko))))

(define (opt-range-eval-bitxor [a : (& OptRangeVal)] [b : (& OptRangeVal)]) : OptRangeVal
  (if (or (= a.kind opt-range-kind-bottom) (= b.kind opt-range-kind-bottom))
    (opt-range-bottom)
    (let
      [kz : u64 (bit-or (bit-and a.kz b.kz) (bit-and a.ko b.ko))]
      [ko : u64 (bit-or (bit-and a.kz b.ko) (bit-and a.ko b.kz))]
      (opt-range-bits kz ko))))

(define (opt-range-eval-shl
  [a : (& OptRangeVal)]
  [b : (& OptRangeVal)]
  [ty : (& ast.AstType)]) : OptRangeVal
  (let
    [w : i64 (opt-range-type-int-width ty)]
    (cond
      [(or (= a.kind opt-range-kind-bottom) (= b.kind opt-range-kind-bottom))
        (opt-range-bottom)]
      [(and (= w 64) (opt-range-is-const? b) (>= b.lo 0) (< b.lo 64))
        (let
          [s : i64 b.lo]
          [kz : u64 (bit-or (shl a.kz s) (opt-range-u64-low-mask s))]
          [ko : u64 (shl a.ko s)]
          (if (= s 0)
            (OptRangeVal a.lo a.hi a.kz a.ko a.kind)
            (if (and (>= a.lo 0) (<= a.hi (shr opt-range-i64-max s)))
              (opt-range-tighten (shl a.lo s) (shl a.hi s) kz ko)
              (opt-range-bits kz ko))))]
      [(and (= w 64) (= b.kind opt-range-kind-known) (>= b.lo 0) (< b.hi 64))
        (let
          [kz : u64 (opt-range-u64-low-mask b.lo)]
          (if (and (>= a.lo 0) (<= a.hi (shr opt-range-i64-max b.hi)))
            (opt-range-tighten
              (shl a.lo b.lo)
              (shl a.hi b.hi)
              kz
              (cast 0 : u64))
            (opt-range-bits kz (cast 0 : u64))))]
      [else (opt-range-range-for-type ty)])))

(define (opt-range-eval-shr
  [a : (& OptRangeVal)]
  [b : (& OptRangeVal)]
  [ty : (& ast.AstType)]) : OptRangeVal
  (let
    [w : i64 (opt-range-type-int-width ty)]
    (cond
      [(or (= a.kind opt-range-kind-bottom) (= b.kind opt-range-kind-bottom))
        (opt-range-bottom)]
      [(and (opt-range-is-const? b) (>= b.lo 0) (< b.lo w))
        (let
          [s : i64 b.lo]
          (if (opt-range-type-signed? ty)
            ;; Arithmetic right shift: never wraps on signed integers.
            (let
              [top-mask : u64
                (if (= s 0)
                  (cast 0 : u64)
                  (bit-not (opt-range-u64-low-mask (- 64 s))))]
              [kz : u64
                (bit-or
                  (shr a.kz s)
                  (if (not
                    (= (bit-and a.kz opt-range-u64-sign-bit) (cast 0 : u64)))
                    top-mask
                    (cast 0 : u64)))]
              [ko : u64
                (bit-or
                  (shr a.ko s)
                  (if (not
                    (= (bit-and a.ko opt-range-u64-sign-bit) (cast 0 : u64)))
                    top-mask
                    (cast 0 : u64)))]
              (opt-range-tighten (shr a.lo s) (shr a.hi s) kz ko))
            ;; Logical right shift on unsigned width w.
            (let
              [wmask : u64 (opt-range-u64-low-mask w)]
              [akz : u64 (bit-or a.kz (bit-not wmask))]
              [ako : u64 (bit-and a.ko wmask)]
              [top-mask : u64
                (if (= s 0)
                  (bit-not wmask)
                  (bit-not (opt-range-u64-low-mask (- 64 s))))]
              [kz : u64 (bit-or (shr akz s) top-mask)]
              [ko : u64 (shr ako s)]
              (if (and (= w 64) (>= a.lo 0))
                (opt-range-tighten (shr a.lo s) (shr a.hi s) kz ko)
                (opt-range-bits kz ko)))))]
      [else (opt-range-range-for-type ty)])))

;; --- Comparison evaluation (returns -1 unknown, 0 false, 1 true) -------------
(define (opt-range-rel-holds?
  [st : (& st OptRangeState)]
  [want-strict? : bool]
  [lhs-v : i64]
  [rhs-v : i64]) : bool
  (let
    [cl : i64 (opt-range-resolve-copy st lhs-v)]
    [cr : i64 (opt-range-resolve-copy st rhs-v)]
    [i : i64 (- st.rel-len 1)]
    [found : bool false]
    (while (and (>= i 0) (not found))
      (let
        [rf : (& st OptRangeRelFact) (& (array-ref st.rels i))]
        (when
          (and (= rf.lhs cl) (= rf.rhs cr))
          (cond
            [(and (= rf.kind 0) (= rf.offset 0)) (set! found true)]
            [(and (= rf.kind 1) (= rf.offset 0) (not want-strict?))
              (set! found true)]
            [(and
                (= rf.kind 2)
                (>= rf.offset 0)
                (>= (array-ref st.vals cl).lo 0))
              (set! found true)]
            [else unit])))
      (-= i 1))
    found))

(define (opt-range-val-rel?
  [st : (& OptRangeState)]
  [strict? : bool]
  [lhs : (& ir.CompilerIrValue)]
  [rhs : (& ir.CompilerIrValue)]) : bool
  (match lhs
    [(Var lv)
      (match rhs
        [(Var rv) (opt-range-rel-holds? st strict? lv rv)]
        [_ false])]
    [_ false]))

;; Both operands name one value: the same var after copy resolution, and that
;; var is a tracked single-definition value. A storage-backed root is no value
;; fact.
(define (opt-range-same-var?
  [st : (& OptRangeState)]
  [lhs : (& ir.CompilerIrValue)]
  [rhs : (& ir.CompilerIrValue)]) : bool
  (match lhs
    [(Var a)
      (match rhs
        [(Var b)
          (let
            [root : i64 (opt-range-resolve-copy st a)]
            (and
              (= root (opt-range-resolve-copy st b))
              (opt-range-var-trackable? st root)))]
        [_ false])]
    [_ false]))

;; A `x != K` a dominating edge established (relational kind 3, recorded on
;; x itself): an interval cannot hold a hole, and a u64's interval is the whole
;; line, so a divisor tested against zero needs the fact spelled out. A fact about
;; the low bits only (`opt-range-note-low-bits-ne!`) answers for a `ty` of
;; exactly that width.
(define (opt-range-ne-literal-holds?
  [st : (& st OptRangeState)]
  [val : (& ir.CompilerIrValue)]
  [ty : (& ast.AstType)]
  [k : i64]) : bool
  (match val
    [(Var v)
      (let
        [root : i64 (opt-range-resolve-copy st v)]
        [low-kind : i64 (+ 64 (opt-range-type-int-width ty))]
        [whole? : bool (opt-range-var-matches-type? st v ty)]
        (for [i (iterator.range 0 st.rel-len)]
          (let
            [rf : (& st OptRangeRelFact) (& (array-ref st.rels i))]
            (when
              (and
                (or (= rf.kind low-kind) (and whole? (= rf.kind 3)))
                (= rf.lhs root)
                (= rf.offset k))
              (return true))))
        false)]
    [_ false]))

(define (opt-range-note-ne!
  [st : (&mut OptRangeState)]
  [val : (& ir.CompilerIrValue)]
  [other : (& OptRangeVal)]) : unit
  (match val
    [(Var v)
      (when
        (opt-range-is-const? other)
        (let
          [root : i64 (opt-range-resolve-copy st v)]
          (opt-range-rel-push! st 3 root root other.lo)))]
    [_ unit]))

;; An integer Div/Mod whose divisor excludes 0 cannot fault on a zero divisor.
;; A signed one also needs the divisor to exclude -1, unless (64-bit) the
;; dividend's range excludes MIN: only `MIN / -1` overflows. Either way the
;; backend may then drop its trap guard (`SafeDiv`/`SafeMod`). The proof holds
;; only where the divide stands, so the marks are made after the last pass that
;; can move it.
(define (opt-range-divmod-safe?
  [st : (& st OptRangeState)]
  [a-in : (& OptRangeVal)]
  [b-in : (& OptRangeVal)]
  [rhs : (& ir.CompilerIrValue)]
  [ty : (& ast.AstType)]) : bool
  (let
    [a : OptRangeVal (opt-range-clamp-to-type a-in ty)]
    [b : OptRangeVal (opt-range-clamp-to-type b-in ty)]
    (cond
      [(or (= a.kind opt-range-kind-bottom) (= b.kind opt-range-kind-bottom))
        false]
      [(opt-range-type-is-i64? ty)
        (and
          (or (> b.lo 0) (< b.hi 0) (opt-range-ne-literal-holds? st rhs ty 0))
          (or
            (> b.lo (- 0 1))
            (< b.hi (- 0 1))
            (opt-range-ne-literal-holds? st rhs ty (- 0 1))
            (> a.lo opt-range-i64-min)))]
      [(ir.ir-type-ref-u64? ty)
        (let
          [ub : OptRangeVal (opt-range-u64-bounds (& b))]
          (or
            (>= ub.kz (cast 1 : u64))
            (opt-range-ne-literal-holds? st rhs ty 0)))]
      ;; Narrower integers: no MIN exception, and an unsigned value's interval
      ;; is its own non-negative range.
      [(opt-range-type-signed? ty)
        (and
          (or (> b.lo 0) (< b.hi 0) (opt-range-ne-literal-holds? st rhs ty 0))
          (or
            (> b.lo (- 0 1))
            (< b.hi (- 0 1))
            (opt-range-ne-literal-holds? st rhs ty (- 0 1))))]
      [(> (opt-range-type-int-width ty) 1)
        (or (> b.lo 0) (opt-range-ne-literal-holds? st rhs ty 0))]
      [else false])))

(define (opt-range-eval-compare
  [st : (& OptRangeState)]
  [nonneg-globals : (OptRangeNonneg g)]
  [op : (& ir.CompilerIrBinOp)]
  [lhs : (& ir.CompilerIrValue)]
  [rhs : (& ir.CompilerIrValue)]
  [ty : (& ast.AstType)]) : i64
  (let
    [raw-a : OptRangeVal (opt-range-value-get st lhs)]
    [raw-b : OptRangeVal (opt-range-value-get st rhs)]
    [a : OptRangeVal (opt-range-clamp-to-type (& raw-a) ty)]
    [b : OptRangeVal (opt-range-clamp-to-type (& raw-b) ty)]
    [signed? : bool (opt-range-type-signed? ty)]
    [unsigned? : bool (opt-range-type-unsigned? ty)]
    [w : i64 (opt-range-type-int-width ty)]
    [wmask : u64 (opt-range-u64-low-mask w)]
    [rel-ok? : bool
      (and
        (opt-range-val-matches-type? st lhs ty)
        (opt-range-val-matches-type? st rhs ty))]
    (cond
      [(or (= a.kind opt-range-kind-bottom) (= b.kind opt-range-kind-bottom))
        -1]
      [(not (or signed? unsigned?)) -1]
      ;; An integer compared with itself: `x <= x` holds whatever x is.
      [(opt-range-same-var? st lhs rhs)
        (match op
          [(or (Eq) (Le) (Ge)) 1]
          [(or (Ne) (Lt) (Gt)) 0]
          [_ -1])]
      [else
        (match op
          [(Eq)
            (cond
              [(and (opt-range-is-const? (& a)) (opt-range-is-const? (& b)))
                (if (= a.lo b.lo)
                  1
                  0)]
              [(or
                  (< a.hi b.lo)
                  (< b.hi a.lo)
                  (not (= (bit-and a.ko b.kz) (cast 0 : u64)))
                  (not (= (bit-and a.kz b.ko) (cast 0 : u64))))
                0]
              [else -1])]
          [(Ne)
            (let
              [r : i64
                (opt-range-eval-compare st nonneg-globals (& (Eq)) lhs rhs ty)]
              (if (< r 0)
                -1
                (- 1 r)))]
          [(BitTestEq)
            (cond
              [(=
                  (bit-and wmask (bit-and (bit-not a.kz) (bit-not b.kz)))
                  (cast 0 : u64))
                1]
              [(!= (bit-and wmask (bit-and a.ko b.ko)) (cast 0 : u64)) 0]
              [else -1])]
          [(BitTestNe)
            (let
              [r : i64
                (opt-range-eval-compare
                  st
                  nonneg-globals
                  (& (BitTestEq))
                  lhs
                  rhs
                  ty)]
              (if (< r 0)
                -1
                (- 1 r)))]
          [(or (Lt) (Le))
            (let
              [strict? : bool
                (match op
                  [(Lt) true]
                  [_ false])]
              (if signed?
                (cond
                  [(if strict?
                      (< a.hi b.lo)
                      (<= a.hi b.lo))
                    1]
                  [(if strict?
                      (>= a.lo b.hi)
                      (> a.lo b.hi))
                    0]
                  [(and rel-ok? (opt-range-val-rel? st strict? lhs rhs)) 1]
                  [(and rel-ok? (opt-range-val-rel? st (not strict?) rhs lhs))
                    0]
                  [else -1])
                (let
                  [ua : OptRangeVal (opt-range-u64-bounds (& a))]
                  [ub : OptRangeVal (opt-range-u64-bounds (& b))]
                  (cond
                    [(if strict?
                        (< ua.ko ub.kz)
                        (<= ua.ko ub.kz))
                      1]
                    [(if strict?
                        (>= ua.kz ub.ko)
                        (> ua.kz ub.ko))
                      0]
                    [else -1]))))]
          [(Gt) (opt-range-eval-compare st nonneg-globals (& (Lt)) rhs lhs ty)]
          [(Ge) (opt-range-eval-compare st nonneg-globals (& (Le)) rhs lhs ty)]
          [_ -1])])))

;; `lhs op rhs` holds at the narrow type `ty`: note on each side whether its low
;; bits can still be 0 or all ones there, and for signed narrow types record the
;; signed low-bit bounds so narrowed loop phis keep the guard. `fold` drops a
;; narrowing cast, so a guard and the divide below it may both read a wider value
;; at `ty`, whose interval says nothing about its low bits. Only the divide marks
;; ask.
(define (opt-range-note-low-bits-ne!
  [st : (&mut OptRangeState)]
  [nonneg-globals : (OptRangeNonneg g)]
  [op : (& ir.CompilerIrBinOp)]
  [lhs : (& ir.CompilerIrValue)]
  [rhs : (& ir.CompilerIrValue)]
  [ty : (& ast.AstType)]) : unit
  (let
    [w : i64 (opt-range-type-int-width ty)]
    (when
      (and (> w 1) (< w 64))
      (for [k (iterator.range -1 1)]
        (let
          [lit : ir.CompilerIrValue (I64 k)]
          (when
            (= (opt-range-eval-compare st nonneg-globals op (& lit) rhs ty) 0)
            (opt-range-push-low-bits-ne! st lhs w k))
          (when
            (= (opt-range-eval-compare st nonneg-globals op lhs (& lit) ty) 0)
            (opt-range-push-low-bits-ne! st rhs w k))))
      (when
        (opt-range-type-signed? ty)
        (opt-range-note-low-bits-signed-bounds! st op lhs rhs ty w)))))

(define (opt-range-push-low-bits-ne!
  [st : (&mut OptRangeState)]
  [val : (& ir.CompilerIrValue)]
  [w : i64]
  [k : i64]) : unit
  (match val
    [(Var v)
      (let
        [root : i64 (opt-range-resolve-copy st v)]
        ;; A copy keeps only the bits of its own type.
        (when
          (>= (opt-range-val-width st (& (Var root))) w)
          (opt-range-rel-push! st (+ 64 w) root root k)))]
    [_ unit]))

(define (opt-range-push-low-bits-bound!
  [st : (&mut OptRangeState)]
  [kind : i64]
  [val : (& ir.CompilerIrValue)]
  [w : i64]
  [bound : i64]) : unit
  (match val
    [(Var v)
      (let
        [root : i64 (opt-range-resolve-copy st v)]
        (when
          (and
            (opt-range-var-trackable? st root)
            (>= (opt-range-val-width st (& (Var root))) w))
          (opt-range-rel-push! st kind root root bound)))]
    [_ unit]))

(define (opt-range-note-low-bits-signed-bounds!
  [st : (&mut OptRangeState)]
  [op : (& ir.CompilerIrBinOp)]
  [lhs : (& ir.CompilerIrValue)]
  [rhs : (& ir.CompilerIrValue)]
  [ty : (& ast.AstType)]
  [w : i64]) : unit
  (let
    [raw-a : OptRangeVal (opt-range-value-get st lhs)]
    [raw-b : OptRangeVal (opt-range-value-get st rhs)]
    [a : OptRangeVal (opt-range-clamp-to-type (& raw-a) ty)]
    [b : OptRangeVal (opt-range-clamp-to-type (& raw-b) ty)]
    [tr : OptRangeVal (opt-range-range-for-type ty)]
    (unless
      (or (= a.kind opt-range-kind-bottom) (= b.kind opt-range-kind-bottom))
      (match op
        [(or (Lt) (Le))
          (let
            [delta : i64
              (match op
                [(Lt) 1]
                [_ 0])]
            ;; `w < 64`, so `b.hi - delta` and `a.lo + delta` stay inside `i64`.
            ;; Impossible boundary compares (`x < INT_MIN` or `x > INT_MAX`) push
            ;; a bound outside `[tr.lo, tr.hi]`, which turns the edge into bottom.
            (opt-range-push-low-bits-bound! st (+ 192 w) lhs w (- b.hi delta))
            (opt-range-push-low-bits-bound! st (+ 128 w) rhs w (+ a.lo delta)))]
        [(Gt) (opt-range-note-low-bits-signed-bounds! st (& (Lt)) rhs lhs ty w)]
        [(Ge) (opt-range-note-low-bits-signed-bounds! st (& (Le)) rhs lhs ty w)]
        [(Eq)
          (let
            [m : OptRangeVal (opt-range-meet (& a) (& b))]
            (if (= m.kind opt-range-kind-bottom)
              (begin
                (opt-range-push-low-bits-bound! st (+ 128 w) lhs w (+ tr.hi 1))
                (opt-range-push-low-bits-bound! st (+ 128 w) rhs w (+ tr.hi 1)))
              (begin
                (opt-range-push-low-bits-bound! st (+ 128 w) lhs w m.lo)
                (opt-range-push-low-bits-bound! st (+ 192 w) lhs w m.hi)
                (opt-range-push-low-bits-bound! st (+ 128 w) rhs w m.lo)
                (opt-range-push-low-bits-bound! st (+ 192 w) rhs w m.hi))))]
        [(Ne)
          (when
            (opt-range-is-const? (& b))
            (when
              (= b.lo tr.lo)
              (opt-range-push-low-bits-bound! st (+ 128 w) lhs w (+ tr.lo 1)))
            (when
              (= b.lo tr.hi)
              (opt-range-push-low-bits-bound! st (+ 192 w) lhs w (- tr.hi 1))))
          (when
            (opt-range-is-const? (& a))
            (when
              (= a.lo tr.lo)
              (opt-range-push-low-bits-bound! st (+ 128 w) rhs w (+ tr.lo 1)))
            (when
              (= a.lo tr.hi)
              (opt-range-push-low-bits-bound! st (+ 192 w) rhs w (- tr.hi 1))))]
        [_ unit]))))

(define (opt-range-apply-low-bits-phi-bounds
  [st : (& st OptRangeState)]
  [val : (& ir.CompilerIrValue)]
  [v : OptRangeVal]
  [ty : (& ast.AstType)]) : OptRangeVal
  (let
    [w : i64 (opt-range-type-int-width ty)]
    (if (or (= v.kind opt-range-kind-bottom) (<= w 1) (>= w 64))
      v
      (cond
        [(opt-range-type-unsigned? ty)
          (if (and (= v.lo 0) (opt-range-ne-literal-holds? st val ty 0))
            (opt-range-tighten 1 v.hi v.kz v.ko)
            v)]
        [(opt-range-type-signed? ty)
          (match val
            [(Var raw-v)
              (let
                [root : i64 (opt-range-resolve-copy st raw-v)]
                (if (and
                  (opt-range-var-trackable? st root)
                  (>= (opt-range-val-width st (& (Var root))) w))
                  (let
                    [lo : i64 v.lo]
                    [hi : i64 v.hi]
                    [ge-kind : i64 (+ 128 w)]
                    [le-kind : i64 (+ 192 w)]
                    (for [i (iterator.range 0 st.rel-len)]
                      (let
                        [rf : (& st OptRangeRelFact) (& (array-ref st.rels i))]
                        (when
                          (= rf.lhs root)
                          (cond
                            [(and (= rf.kind ge-kind) (> rf.offset lo))
                              (set! lo rf.offset)]
                            [(and (= rf.kind le-kind) (< rf.offset hi))
                              (set! hi rf.offset)]
                            [else unit]))))
                    (when
                      (and
                        (= lo (- 0 1))
                        (opt-range-ne-literal-holds? st val ty (- 0 1)))
                      (set! lo 0))
                    (when
                      (and (= lo 0) (opt-range-ne-literal-holds? st val ty 0))
                      (set! lo 1))
                    (when
                      (and (= hi 0) (opt-range-ne-literal-holds? st val ty 0))
                      (set! hi (- 0 1)))
                    (when
                      (and
                        (= hi (- 0 1))
                        (opt-range-ne-literal-holds? st val ty (- 0 1)))
                      (set! hi (- 0 2)))
                    (if (> lo hi)
                      (opt-range-bottom)
                      (opt-range-meet (& v) (& (opt-range-interval lo hi)))))
                  v))]
            [_ v])]
        [else v]))))

;; --- Mask simplification queries ---------------------------------------------
;; Returns 0 = no fold, 1 = fold to lhs, 2 = fold to rhs, 3 = fold to 0.
(define (opt-range-mask-fold-kind
  [op : (& ir.CompilerIrBinOp)]
  [a-in : (& OptRangeVal)]
  [b-in : (& OptRangeVal)]
  [ty : (& ast.AstType)]) : i64
  (let
    [w : i64 (opt-range-type-int-width ty)]
    [a : OptRangeVal (opt-range-clamp-to-type a-in ty)]
    [b : OptRangeVal (opt-range-clamp-to-type b-in ty)]
    (if (or
      (= w 0)
      (= a.kind opt-range-kind-bottom)
      (= b.kind opt-range-kind-bottom))
      0
      (let
        [wmask : u64 (opt-range-u64-low-mask w)]
        (match op
          [(BitAnd)
            (cond
              [(=
                  (bit-and wmask (bit-and (bit-not a.kz) (bit-not b.kz)))
                  (cast 0 : u64))
                3]
              [(=
                  (bit-and wmask (bit-and (bit-not b.ko) (bit-not a.kz)))
                  (cast 0 : u64))
                1]
              [(=
                  (bit-and wmask (bit-and (bit-not a.ko) (bit-not b.kz)))
                  (cast 0 : u64))
                2]
              [else 0])]
          [(BitOr)
            (cond
              [(=
                  (bit-and wmask (bit-and (bit-not b.kz) (bit-not a.ko)))
                  (cast 0 : u64))
                1]
              [(=
                  (bit-and wmask (bit-and (bit-not a.kz) (bit-not b.ko)))
                  (cast 0 : u64))
                2]
              [else 0])]
          [(BitXor)
            (cond
              [(= (bit-and wmask (bit-not b.kz)) (cast 0 : u64)) 1]
              [(= (bit-and wmask (bit-not a.kz)) (cast 0 : u64)) 2]
              [else 0])]
          [_ 0])))))

;; --- Instruction evaluation (pure read of state) -----------------------------
(define (opt-range-val-eq-var? [val : (& ir.CompilerIrValue)] [var : i64]) : bool
  (match val
    [(Var v) (= v var)]
    [_ false]))

(define (opt-range-val-same?
  [st : (& OptRangeState)]
  [a : (& ir.CompilerIrValue)]
  [b : (& ir.CompilerIrValue)]) : bool
  (match a
    [(Var av)
      (match b
        [(Var bv)
          (= (opt-range-resolve-copy st av) (opt-range-resolve-copy st bv))]
        [_ false])]
    [(I64 ac)
      (match b
        [(I64 bc) (= ac bc)]
        [_ false])]
    [_ false]))

(define (opt-range-eval-select
  [st : (& OptRangeState)]
  [cfg : (& (OptRangeCfg b c g))]
  [mask : (& ir.CompilerIrValue)]
  [on-true : (& ir.CompilerIrValue)]
  [on-false : (& ir.CompilerIrValue)]
  [ty : (& ast.AstType)]) : OptRangeVal
  (let
    [mr : OptRangeVal (opt-range-value-get st mask)]
    [raw-tr : OptRangeVal (opt-range-value-get st on-true)]
    [raw-fr : OptRangeVal (opt-range-value-get st on-false)]
    [tr : OptRangeVal (opt-range-clamp-to-type (& raw-tr) ty)]
    [fr : OptRangeVal (opt-range-clamp-to-type (& raw-fr) ty)]
    [res : OptRangeVal
      (cond
        [(and (opt-range-is-const? (& mr)) (!= mr.lo 0)) tr]
        [(and (opt-range-is-const? (& mr)) (= mr.lo 0)) fr]
        [else
          ;; Check scalar min/max select idiom: `select (lt/le x y) x y` -> min(x, y),
          ;; `select (gt/ge x y) x y` -> max(x, y).
          (let
            [special : OptRangeVal (opt-range-join (& tr) (& fr))]
            (match mask
              [(Var mv)
                (let
                  [rmv : i64 (opt-range-resolve-copy st mv)]
                  (if (and
                    (>= rmv 0)
                    (< rmv st.frame)
                    (= (opt-rm-kind st rmv) 2))
                    (let
                      [db : i64 (opt-rm-blk st rmv)]
                      [dp : i64 (opt-rm-pos st rmv)]
                      (match (& (array-ref cfg.block-dense db))
                        [(Block _ instrs)
                          (match (ir.compiler-ir-instr-seq-borrow instrs dp)
                            [(BinOp _ cop cl cr raw-cty)
                              (let
                                [cty : ast.AstType (ir-ty raw-cty)]
                                (if (and
                                  (opt-range-type-signed? (& cty))
                                  (opt-range-type-signed? ty)
                                  (=
                                    (opt-range-type-int-width (& cty))
                                    (opt-range-type-int-width ty))
                                  (opt-range-val-matches-type?
                                    st
                                    on-true
                                    (& cty))
                                  (opt-range-val-matches-type?
                                    st
                                    on-false
                                    (& cty))
                                  (!= tr.kind opt-range-kind-bottom)
                                  (!= fr.kind opt-range-kind-bottom))
                                  (let
                                    [is-lt? : bool
                                      (match (& cop)
                                        [(or (Lt) (Le)) true]
                                        [_ false])]
                                    [is-gt? : bool
                                      (match (& cop)
                                        [(or (Gt) (Ge)) true]
                                        [_ false])]
                                    [same-dir? : bool
                                      (and
                                        (opt-range-val-same? st (& cl) on-true)
                                        (opt-range-val-same? st (& cr) on-false))]
                                    [swap-dir? : bool
                                      (and
                                        (opt-range-val-same? st (& cl) on-false)
                                        (opt-range-val-same? st (& cr) on-true))]
                                    (cond
                                      [(or
                                          (and is-lt? same-dir?)
                                          (and is-gt? swap-dir?))
                                        (opt-range-interval
                                          (opt-range-min-i64 tr.lo fr.lo)
                                          (opt-range-min-i64 tr.hi fr.hi))]
                                      [(or
                                          (and is-gt? same-dir?)
                                          (and is-lt? swap-dir?))
                                        (opt-range-interval
                                          (opt-range-max-i64 tr.lo fr.lo)
                                          (opt-range-max-i64 tr.hi fr.hi))]
                                      [else special]))
                                  special))]
                            [_ special])]))
                    special))]
              [_ special]))])]
    (opt-range-clamp-to-type (& res) ty)))

(define (opt-range-eval-instr
  [st : (& OptRangeState)]
  [cfg : (& (OptRangeCfg b c g))]
  [instr : (& ir.CompilerIrInstr)]) : OptRangeVal
  (match instr
    [(Mov _ src ty)
      (let
        [r : OptRangeVal (opt-range-value-get st (& src))]
        (opt-range-clamp-to-type (& r) (& ty)))]
    [(Cast _ src from-ty to-ty)
      (let
        [r : OptRangeVal (opt-range-value-get st (& src))]
        [f-ast : ast.AstType (ir-ty from-ty)]
        [t-ast : ast.AstType (ir-ty to-ty)]
        (opt-range-eval-cast (& r) (& f-ast) (& t-ast)))]
    [(Word _ src idx ty)
      (if (and
        (= idx 1)
        (opt-range-type-is-i64? (& ty))
        (match (& src)
          [(Var sv) (opt-range-flag? st (opt-range-resolve-copy st sv) 1)]
          [_ false]))
        (opt-range-interval 0 opt-range-i64-max)
        (opt-range-range-for-type (& ty)))]
    [(Load _ ptr ty)
      (if (and
        (opt-range-type-is-i64? (& ty))
        (match (& ptr)
          [(Var pv) (opt-range-flag? st (opt-range-resolve-copy st pv) 2)]
          [(GlobalAddr sym) (opt-range-nonneg-global? cfg.nonneg-globals sym)]
          [_ false]))
        (opt-range-interval 0 opt-range-i64-max)
        (opt-range-range-for-type (& ty)))]
    [(UnOp _ op src ty)
      (let
        [r : OptRangeVal (opt-range-value-get st (& src))]
        (match (& op)
          [(Neg)
            (if (opt-range-type-is-i64? (& ty))
              (opt-range-eval-sub (& (opt-range-const 0)) (& r))
              (opt-range-range-for-type (& ty)))]
          [(Not)
            (if (and (= r.kind opt-range-kind-known) (>= r.lo 0) (<= r.hi 1))
              (opt-range-interval (- 1 r.hi) (- 1 r.lo))
              (opt-range-interval 0 1))]
          [(BitNot)
            (if (and
              (= (opt-range-type-int-width (& ty)) 64)
              (= r.kind opt-range-kind-known))
              (opt-range-tighten (- -1 r.hi) (- -1 r.lo) r.ko r.kz)
              (opt-range-range-for-type (& ty)))]
          [(BitLength) (opt-range-interval 0 64)]
          [_ (opt-range-range-for-type (& ty))]))]
    [(BinOp _ op lhs rhs raw-ty)
      (cond
        [(and
            (ir.ir-type-i64-or-u64? raw-ty)
            (match (& op)
              [(or (Add) (Sub) (Mul)) true]
              [_ false]))
          (let
            [a : OptRangeVal (opt-range-value-get st (& lhs))]
            [b : OptRangeVal (opt-range-value-get st (& rhs))]
            (match (& op)
              [(Add) (opt-range-eval-add (& a) (& b))]
              [(Sub) (opt-range-eval-sub (& a) (& b))]
              [_ (opt-range-eval-mul (& a) (& b))]))]
        [else
          (let
            [ty : ast.AstType (ir-ty raw-ty)]
            (if (ir.compiler-ir-binop-compare? (& op))
              (let
                [cmp : i64
                  (opt-range-eval-compare
                    st
                    cfg.nonneg-globals
                    (& op)
                    (& lhs)
                    (& rhs)
                    (& ty))]
                (cond
                  [(= cmp 1) (opt-range-const 1)]
                  [(= cmp 0) (opt-range-const 0)]
                  [else (opt-range-interval 0 1)]))
              (let
                [a : OptRangeVal (opt-range-value-get st (& lhs))]
                [b : OptRangeVal (opt-range-value-get st (& rhs))]
                [tr : OptRangeVal (opt-range-range-for-type (& ty))]
                (match (& op)
                  [(or (Add) (Sub) (Mul)) tr]
                  [(Div)
                    (let
                      [ca : OptRangeVal (opt-range-clamp-to-type (& a) (& ty))]
                      [cb : OptRangeVal (opt-range-clamp-to-type (& b) (& ty))]
                      (opt-range-eval-div (& ca) (& cb) (& ty)))]
                  [(Mod)
                    (let
                      [ca : OptRangeVal (opt-range-clamp-to-type (& a) (& ty))]
                      [cb : OptRangeVal (opt-range-clamp-to-type (& b) (& ty))]
                      (opt-range-eval-mod (& ca) (& cb) (& ty)))]
                  [(or (BitAnd) (BitOr) (BitXor))
                    (let
                      [ca : OptRangeVal (opt-range-clamp-to-type (& a) (& ty))]
                      [cb : OptRangeVal (opt-range-clamp-to-type (& b) (& ty))]
                      [r : OptRangeVal
                        (match (& op)
                          [(BitAnd) (opt-range-eval-bitand (& ca) (& cb))]
                          [(BitOr) (opt-range-eval-bitor (& ca) (& cb))]
                          [_ (opt-range-eval-bitxor (& ca) (& cb))])]
                      (opt-range-clamp-to-type (& r) (& ty)))]
                  [(or (ShlI8) (ShlI16) (ShlI32) (ShlI64) (ShlU8) (ShlU16)
                       (ShlU32) (ShlU64) (ShlOther))
                    (let
                      [count-ty : ast.AstType
                        (ir.compiler-ir-binop-shift-count-type (& op))]
                      [ca : OptRangeVal (opt-range-clamp-to-type (& a) (& ty))]
                      [cb : OptRangeVal
                        (opt-range-clamp-to-type (& b) (& count-ty))]
                      (opt-range-eval-shl (& ca) (& cb) (& ty)))]
                  [(or (ShrI8) (ShrI16) (ShrI32) (ShrI64) (ShrU8) (ShrU16)
                       (ShrU32) (ShrU64) (ShrOther))
                    (let
                      [count-ty : ast.AstType
                        (ir.compiler-ir-binop-shift-count-type (& op))]
                      [ca : OptRangeVal (opt-range-clamp-to-type (& a) (& ty))]
                      [cb : OptRangeVal
                        (opt-range-clamp-to-type (& b) (& count-ty))]
                      (opt-range-eval-shr (& ca) (& cb) (& ty)))]
                  [(or (And) (Or))
                    (let
                      [is-and? : bool
                        (match (& op)
                          [(And) true]
                          [_ false])]
                      [ac : bool (opt-range-is-const? (& a))]
                      [bc : bool (opt-range-is-const? (& b))]
                      [a-abs : bool
                        (and
                          ac
                          (if is-and?
                            (= a.lo 0)
                            (!= a.lo 0)))]
                      [b-abs : bool
                        (and
                          bc
                          (if is-and?
                            (= b.lo 0)
                            (!= b.lo 0)))]
                      (cond
                        [(or a-abs b-abs)
                          (opt-range-const
                            (if is-and?
                              0
                              1))]
                        [(and ac bc)
                          (opt-range-const
                            (if is-and?
                              1
                              0))]
                        [else (opt-range-interval 0 1)]))]
                  [_ tr]))))])]
    [(Select payload)
      (if (= payload.lanes 0)
        (opt-range-eval-select
          st
          cfg
          (& payload.mask)
          (& payload.on-true)
          (& payload.on-false)
          (& payload.ty))
        (opt-range-top))]
    [_ (opt-range-top)]))

;; --- Edge refinement (Branch, Switch, and backward def refinement) -----------
(define (opt-range-refine-var-both!
  [st : (&mut OptRangeState)]
  [var : i64]
  [bound : (& OptRangeVal)]) : unit
  (opt-range-var-refine! st var bound)
  (let
    [root : i64 (opt-range-resolve-copy st var)]
    (when (!= root var) (opt-range-var-refine! st root bound))))

;; Backward refinement through defining expressions when a variable is refined:
;;   - `u = cast x : i64 to u64` (or u64 to i64): 64-bit bit-identical reinterpret
;;     => refine `x` with `u`'s range (recovers `0 <= x < N` from `u <u N` range checks)
;;   - `q = div N, w` (N > 0, w >= 1) and `q >= c` (c >= 1) => `w <= N / c`
;;   - `d = sub x, k` (k > 0) and `d in [dlo, dhi]` with `d <= x` or `x >= 0`
;;     => `x in [dlo + k, dhi + k]` (when addition does not wrap)
(define (opt-range-back-refine!
  [st : (&mut OptRangeState)]
  [cfg : (& (OptRangeCfg b c g))]
  [var : i64]) : unit
  (let
    [rvar : i64 (opt-range-resolve-copy st var)]
    (when
      (and (>= rvar 0) (< rvar st.frame))
      (let
        [dk : i64 (opt-rm-kind st rvar)]
        [rv : OptRangeVal (opt-range-var-get st rvar)]
        (when
          (and (= rv.kind opt-range-kind-known) (or (= dk 4) (= dk 2)))
          (let
            [db : i64 (opt-rm-blk st rvar)]
            [dp : i64 (opt-rm-pos st rvar)]
            (match (& (array-ref cfg.block-dense db))
              [(Block _ instrs)
                (match (ir.compiler-ir-instr-seq-borrow instrs dp)
                  [(Cast _ src from-ty to-ty)
                    (when
                      (and
                        (= (opt-range-ir-int-width from-ty) 64)
                        (= (opt-range-ir-int-width to-ty) 64))
                      (match (& src)
                        [(Var sv) (opt-range-refine-var-both! st sv (& rv))]
                        [_ unit]))]
                  [(BinOp _ op lhs rhs ty)
                    (when
                      (ir.ir-type-i64? ty)
                      (match (& op)
                        [(Div)
                          (when
                            (>= rv.lo 1)
                            (match (& lhs)
                              [(I64 n)
                                (when
                                  (> n 0)
                                  (match (& rhs)
                                    [(Var wv)
                                      (let
                                        [wr : OptRangeVal
                                          (opt-range-value-get st (& rhs))]
                                        (when
                                          (>= wr.lo 1)
                                          (opt-range-refine-var-both!
                                            st
                                            wv
                                            (&
                                              (opt-range-interval 1 (/ n rv.lo))))))]
                                    [_ unit]))]
                              [_ unit]))]
                        [(Sub)
                          (match (& lhs)
                            [(Var xv)
                              (match (& rhs)
                                [(I64 k)
                                  (when
                                    (> k 0)
                                    (let
                                      [xr : OptRangeVal
                                        (opt-range-value-get st (& lhs))]
                                      (when
                                        (or
                                          (>= xr.lo 0)
                                          (opt-range-rel-holds?
                                            st
                                            false
                                            rvar
                                            xv))
                                        (match (opt-range-safe-add rv.lo k)
                                          [(Some xlo)
                                            (match (opt-range-safe-add rv.hi k)
                                              [(Some xhi)
                                                (opt-range-refine-var-both!
                                                  st
                                                  xv
                                                  (&
                                                    (opt-range-interval xlo xhi)))]
                                              [(None) unit])]
                                          [(None) unit]))))]
                                [_ unit])]
                            [_ unit])]
                        [_ unit]))]
                  [_ unit])])))))))

(define (opt-range-refine-ne-var!
  [st : (&mut OptRangeState)]
  [cfg : (& (OptRangeCfg b c g))]
  [val : (& ir.CompilerIrValue)]
  [r : (& OptRangeVal)]
  [c : (& OptRangeVal)]) : unit
  (when
    (opt-range-is-const? c)
    (match val
      [(Var v)
        (when
          (and (= r.lo c.lo) (< r.lo opt-range-i64-max))
          (opt-range-refine-var-both!
            st
            v
            (& (opt-range-interval (+ r.lo 1) r.hi)))
          (opt-range-back-refine! st cfg v))
        (when
          (and (= r.hi c.lo) (> r.hi opt-range-i64-min))
          (opt-range-refine-var-both!
            st
            v
            (& (opt-range-interval r.lo (- r.hi 1))))
          (opt-range-back-refine! st cfg v))]
      [_ unit])))

(define (opt-range-refine-cmp-signed!
  [st : (&mut OptRangeState)]
  [cfg : (& (OptRangeCfg b c g))]
  [op : (& ir.CompilerIrBinOp)]
  [lhs : (& ir.CompilerIrValue)]
  [rhs : (& ir.CompilerIrValue)]
  [ty : (& ast.AstType)]) : unit
  (let
    [raw-a : OptRangeVal (opt-range-value-get st lhs)]
    [raw-b : OptRangeVal (opt-range-value-get st rhs)]
    [a : OptRangeVal (opt-range-clamp-to-type (& raw-a) ty)]
    [b : OptRangeVal (opt-range-clamp-to-type (& raw-b) ty)]
    (match op
      [(or (Lt) (Le))
        (let
          [strict? : bool
            (match op
              [(Lt) true]
              [_ false])]
          [delta : i64
            (if strict?
              1
              0)]
          (match lhs
            [(Var lv)
              (when
                (opt-range-var-matches-type? st lv ty)
                (when
                  (or (not strict?) (> b.hi opt-range-i64-min))
                  (opt-range-refine-var-both!
                    st
                    lv
                    (& (opt-range-interval opt-range-i64-min (- b.hi delta))))
                  (opt-range-back-refine! st cfg lv))
                (match rhs
                  [(Var rv)
                    (when
                      (opt-range-var-matches-type? st rv ty)
                      (opt-range-rel-push!
                        st
                        (if strict?
                          0
                          1)
                        (opt-range-resolve-copy st lv)
                        (opt-range-resolve-copy st rv)
                        0))]
                  [_ unit]))]
            [_ unit])
          (match rhs
            [(Var rv)
              (when
                (and
                  (opt-range-var-matches-type? st rv ty)
                  (or (not strict?) (< a.lo opt-range-i64-max)))
                (opt-range-refine-var-both!
                  st
                  rv
                  (& (opt-range-interval (+ a.lo delta) opt-range-i64-max)))
                (opt-range-back-refine! st cfg rv))]
            [_ unit]))]
      [(Gt) (opt-range-refine-cmp-signed! st cfg (& (Lt)) rhs lhs ty)]
      [(Ge) (opt-range-refine-cmp-signed! st cfg (& (Le)) rhs lhs ty)]
      [(Eq)
        (let
          [m : OptRangeVal (opt-range-meet (& a) (& b))]
          (match lhs
            [(Var lv)
              (when
                (opt-range-var-matches-type? st lv ty)
                (opt-range-refine-var-both! st lv (& m))
                (opt-range-back-refine! st cfg lv))]
            [_ unit])
          (match rhs
            [(Var rv)
              (when
                (opt-range-var-matches-type? st rv ty)
                (opt-range-refine-var-both! st rv (& m))
                (opt-range-back-refine! st cfg rv))]
            [_ unit]))]
      [(Ne)
        (when
          (opt-range-val-matches-type? st lhs ty)
          (opt-range-refine-ne-var! st cfg lhs (& a) (& b))
          (opt-range-note-ne! st lhs (& b)))
        (when
          (opt-range-val-matches-type? st rhs ty)
          (opt-range-refine-ne-var! st cfg rhs (& b) (& a))
          (opt-range-note-ne! st rhs (& a)))]
      [_ unit])))

(define (opt-range-refine-cmp-unsigned!
  [st : (&mut OptRangeState)]
  [cfg : (& (OptRangeCfg b c g))]
  [op : (& ir.CompilerIrBinOp)]
  [lhs : (& ir.CompilerIrValue)]
  [rhs : (& ir.CompilerIrValue)]
  [ty : (& ast.AstType)]) : unit
  (let
    [raw-b : OptRangeVal (opt-range-value-get st rhs)]
    [b : OptRangeVal (opt-range-clamp-to-type (& raw-b) ty)]
    (match op
      [(or (Lt) (Le))
        (let
          [strict? : bool
            (match op
              [(Lt) true]
              [_ false])]
          (when
            (and (>= b.lo 0) (or (not strict?) (> b.hi 0)))
            (match lhs
              [(Var lv)
                (when
                  (opt-range-var-matches-type? st lv ty)
                  (opt-range-refine-var-both!
                    st
                    lv
                    (&
                      (opt-range-interval
                        0
                        (if strict?
                          (- b.hi 1)
                          b.hi))))
                  (opt-range-back-refine! st cfg lv)
                  (match rhs
                    [(Var rv)
                      (when
                        (opt-range-var-matches-type? st rv ty)
                        (opt-range-rel-push!
                          st
                          (if strict?
                            0
                            1)
                          (opt-range-resolve-copy st lv)
                          (opt-range-resolve-copy st rv)
                          0))]
                    [_ unit]))]
              [_ unit])
            (when
              strict?
              (match rhs
                [(Var rv)
                  (when
                    (opt-range-var-matches-type? st rv ty)
                    (opt-range-refine-var-both!
                      st
                      rv
                      (& (opt-range-interval 1 b.hi))))]
                [_ unit]))))]
      [(Gt) (opt-range-refine-cmp-unsigned! st cfg (& (Lt)) rhs lhs ty)]
      [(Ge) (opt-range-refine-cmp-unsigned! st cfg (& (Le)) rhs lhs ty)]
      [(or (Eq) (Ne)) (opt-range-refine-cmp-signed! st cfg op lhs rhs ty)]
      [_ unit])))

(define (opt-range-flip-cmp [op : (& ir.CompilerIrBinOp)]) : ir.CompilerIrBinOp
  (match op
    [(Lt) (Ge)]
    [(Le) (Gt)]
    [(Gt) (Le)]
    [(Ge) (Lt)]
    [(Eq) (Ne)]
    [(Ne) (Eq)]
    [(BitTestEq) (BitTestNe)]
    [(BitTestNe) (BitTestEq)]
    [_ (Eq)]))

(define (opt-range-refine-cond!
  [st : (&mut OptRangeState)]
  [cfg : (& (OptRangeCfg b c g))]
  [cond-val : (& ir.CompilerIrValue)]
  [taken : bool]
  [depth : i64]) : unit
  (when
    (> depth 0)
    (match cond-val
      [(Var cv)
        (opt-range-refine-var-both!
          st
          cv
          (&
            (opt-range-const
              (if taken
                1
                0))))
        (let
          [rv : i64 (opt-range-resolve-copy st cv)]
          (when
            (and (>= rv 0) (< rv st.frame))
            (let
              [dk : i64 (opt-rm-kind st rv)]
              (when
                (or (= dk 2) (= dk 3))
                (let
                  [db : i64 (opt-rm-blk st rv)]
                  [dp : i64 (opt-rm-pos st rv)]
                  (match (& (array-ref cfg.block-dense db))
                    [(Block _ instrs)
                      (match (ir.compiler-ir-instr-seq-borrow instrs dp)
                        [(UnOp _ (Not) inner _)
                          (opt-range-refine-cond!
                            st
                            cfg
                            (& inner)
                            (not taken)
                            (- depth 1))]
                        [(BinOp _ op lhs rhs ty)
                          (match (& op)
                            [(or (And) (Or))
                              (let
                                [is-and? : bool
                                  (match (& op)
                                    [(And) true]
                                    [_ false])]
                                (when
                                  (= is-and? taken)
                                  (opt-range-refine-cond!
                                    st
                                    cfg
                                    (& lhs)
                                    taken
                                    (- depth 1))
                                  (opt-range-refine-cond!
                                    st
                                    cfg
                                    (& rhs)
                                    taken
                                    (- depth 1))))]
                            [(or (Lt) (Le) (Gt) (Ge) (Eq) (Ne))
                              (let
                                [fop : ir.CompilerIrBinOp
                                  (opt-range-flip-cmp (& op))]
                                [eff : ir.CompilerIrBinOp
                                  (if taken
                                    (opt-range-flip-cmp (& fop))
                                    fop)]
                                [ty-ast : ast.AstType (ir-ty ty)]
                                (when
                                  cfg.divides-only?
                                  (opt-range-note-low-bits-ne!
                                    st
                                    cfg.nonneg-globals
                                    (& eff)
                                    (& lhs)
                                    (& rhs)
                                    (& ty-ast)))
                                (cond
                                  [(opt-range-type-signed? (& ty-ast))
                                    (opt-range-refine-cmp-signed!
                                      st
                                      cfg
                                      (& eff)
                                      (& lhs)
                                      (& rhs)
                                      (& ty-ast))]
                                  [(opt-range-type-unsigned? (& ty-ast))
                                    (opt-range-refine-cmp-unsigned!
                                      st
                                      cfg
                                      (& eff)
                                      (& lhs)
                                      (& rhs)
                                      (& ty-ast))]
                                  [else unit]))]
                            [(or (BitTestEq) (BitTestNe))
                              (let
                                [want-zero? : bool
                                  (match (& op)
                                    [(BitTestEq) taken]
                                    [_ (not taken)])]
                                [ty-ast : ast.AstType (ir-ty ty)]
                                [wmask : u64
                                  (opt-range-u64-low-mask
                                    (opt-range-type-int-width (& ty-ast)))]
                                (match (& lhs)
                                  [(Var lv)
                                    (when
                                      (opt-range-var-matches-type?
                                        st
                                        lv
                                        (& ty-ast))
                                      (match (& rhs)
                                        [(I64 m)
                                          (let
                                            [mu : u64
                                              (bit-and (cast m : u64) wmask)]
                                            (if want-zero?
                                              (opt-range-refine-var-both!
                                                st
                                                lv
                                                (&
                                                  (opt-range-bits
                                                    mu
                                                    (cast 0 : u64))))
                                              (when
                                                (and
                                                  (!= mu (cast 0 : u64))
                                                  (=
                                                    (bit-and
                                                      mu
                                                      (- mu (cast 1 : u64)))
                                                    (cast 0 : u64)))
                                                (opt-range-refine-var-both!
                                                  st
                                                  lv
                                                  (&
                                                    (opt-range-bits
                                                      (cast 0 : u64)
                                                      mu))))))]
                                        [_ unit]))]
                                  [_ unit]))]
                            [_ unit])]
                        [_ unit])]))))))]
      [_ unit])))

(define (opt-range-refine-edge!
  [st : (&mut OptRangeState)]
  [cfg : (& (OptRangeCfg b c g))]
  [pred-id : i64]
  [succ-id : i64]) : unit
  (let
    [succ-label : i64 (array-ref cfg.block-labels succ-id)]
    (match (& (array-ref cfg.block-dense pred-id))
      [(Block _ instrs)
        (let
          [n : i64 (ir.compiler-ir-instr-seq-count instrs)]
          (when
            (> n 0)
            (match (ir.compiler-ir-instr-seq-borrow instrs (- n 1))
              [(or (Branch cond-v t-lbl f-lbl)
                   (TotalEnumBranch cond-v t-lbl f-lbl))
                (when
                  (!= t-lbl f-lbl)
                  (cond
                    [(= succ-label t-lbl)
                      (opt-range-refine-cond! st cfg (& cond-v) true 4)]
                    [(= succ-label f-lbl)
                      (opt-range-refine-cond! st cfg (& cond-v) false 4)]
                    [else unit]))]
              [(or (Switch discr _ cases def-lbl _)
                   (TotalEnumSwitch discr _ cases def-lbl _))
                (match (& discr)
                  [(Var dv)
                    (let
                      [ncases : i64
                        (ir.compiler-ir-switch-case-seq-count (& cases))]
                      [hits : i64 0]
                      [hit-val : i64 0]
                      [is-def? : bool (= succ-label def-lbl)]
                      (for [ci (iterator.range 0 ncases)]
                        (match (ir.compiler-ir-switch-case-seq-borrow
                          (& cases)
                          ci)
                          [(Case cval clbl)
                            (when
                              (= clbl succ-label)
                              (+= hits 1)
                              (set! hit-val cval))]))
                      (cond
                        [(and (= hits 1) (not is-def?))
                          (opt-range-refine-var-both!
                            st
                            dv
                            (& (opt-range-const hit-val)))]
                        [(and (= hits 0) is-def?)
                          ;; Default arm: trim endpoints that match excluded cases.
                          (for [ci (iterator.range 0 ncases)]
                            (match (ir.compiler-ir-switch-case-seq-borrow
                              (& cases)
                              ci)
                              [(Case cval _)
                                (opt-range-refine-cmp-signed!
                                  st
                                  cfg
                                  (& (Ne))
                                  (& discr)
                                  (& (I64 cval))
                                  (& (ast.AstType.I64)))]))]
                        [else unit]))]
                  [_ unit])]
              [_ unit])))])))

;; --- Dominance & predecessor helpers -----------------------------------------
(define (opt-range-dominates?
  [cfg : (& (OptRangeCfg b c g))]
  [a : i64]
  [b : i64]) : bool
  (and
    (>= a 0)
    (>= b 0)
    (<= (array-ref cfg.tin a) (array-ref cfg.tin b))
    (<= (array-ref cfg.tout b) (array-ref cfg.tout a))))

;; Find the unique non-dead, non-backedge predecessor of `bid` if one exists,
;; else -1.
(define (opt-range-unique-live-entry-pred
  [st : (& OptRangeState)]
  [cfg : (& (OptRangeCfg b c g))]
  [bid : i64]) : i64
  (let
    [start : i64 (opt-r32 cfg.pred-off bid)]
    [end : i64 (opt-r32 cfg.pred-off (+ bid 1))]
    [found : i64 -1]
    [count : i64 0]
    (for [e (iterator.range start end)]
      (let
        [pid : i64 (opt-r32 cfg.pred-edges e)]
        (when
          (and
            (array-ref cfg.reachable pid)
            (not (array-ref st.block-dead pid))
            (not (opt-range-dominates? cfg bid pid)))
          (set! found pid)
          (+= count 1))))
    (if (= count 1)
      found
      -1)))

;; Walk up unique live entry edges from `bid` to `stop-id` (idom(bid)),
;; collecting the chain so we can apply edge refinements top-down.
(define (opt-range-apply-entry-chain!
  [st : (&mut OptRangeState)]
  [cfg : (& (OptRangeCfg b c g))]
  [stop-id : i64]
  [bid : i64]
  [fuel : i64]) : unit
  (when
    (and (> fuel 0) (!= bid stop-id))
    (let
      [pid : i64 (opt-range-unique-live-entry-pred st cfg bid)]
      (when
        (>= pid 0)
        (when
          (!= pid stop-id)
          (opt-range-apply-entry-chain! st cfg stop-id pid (- fuel 1)))
        (opt-range-refine-edge! st cfg pid bid)))))

;; A loop phi's back-edge input, read on the latch -> header edge, also obeys
;; every branch on the latch's unique-predecessor chain inside the loop: the
;; latch is reached only through those edges. `while (...) { s += 7; if (s >= 64)
;; panic; }` leaves its bound one block above the latch, which jumps back
;; unconditionally. The chain stops at the header (its back edges are excluded
;; as dominated predecessors) or at the first merge.
(define (opt-range-refine-back-chain!
  [st : (&mut OptRangeState)]
  [cfg : (& (OptRangeCfg b c g))]
  [header-id : i64]
  [latch : i64]) : unit
  (when
    (!= latch header-id)
    (opt-range-apply-entry-chain!
      st
      cfg
      header-id
      latch
      opt-range-back-chain-fuel)))

;; --- BoundsCheck discharge & recording ---------------------------------------
;; Decompose `v` as `(base-var, +k)` with `k >= 0` when `v = add base, k`
;; (or `v = base + 0`). Returns base-var in `out-base[0]`, offset in `out-off[0]`.
(define (opt-range-decompose-add-const
  [st : (& OptRangeState)]
  [block-dense : (& (Slice ir.CompilerIrBlock))]
  [val : (& ir.CompilerIrValue)]
  [out-base : (&mut (__tl_dyn-array i64))]
  [out-off : (&mut (__tl_dyn-array i64))]) : bool
  (match val
    [(Var raw-v)
      (let
        [v : i64 (opt-range-resolve-copy st raw-v)]
        (set! (array-ref out-base 0) v)
        (set! (array-ref out-off 0) 0)
        (when
          (and (>= v 0) (< v st.frame) (= (opt-rm-kind st v) 2))
          (let
            [db : i64 (opt-rm-blk st v)]
            [dp : i64 (opt-rm-pos st v)]
            (match (& (array-ref block-dense db))
              [(Block _ instrs)
                (match (ir.compiler-ir-instr-seq-borrow instrs dp)
                  [(BinOp _ (Add) lhs rhs ty)
                    (when
                      (ir.ir-type-i64? ty)
                      (match (& lhs)
                        [(Var bv)
                          (match (& rhs)
                            [(I64 k)
                              (when
                                (> k 0)
                                (set!
                                  (array-ref out-base 0)
                                  (opt-range-resolve-copy st bv))
                                (set! (array-ref out-off 0) k))]
                            [_ unit])]
                        [(I64 k)
                          (match (& rhs)
                            [(Var bv)
                              (when
                                (> k 0)
                                (set!
                                  (array-ref out-base 0)
                                  (opt-range-resolve-copy st bv))
                                (set! (array-ref out-off 0) k))]
                            [_ unit])]
                        [_ unit]))]
                  [_ unit])])))
        true)]
    [_ false]))

;; Check `idx = x & (len - 1)` when `len >= 1`.
(define (opt-range-mask-len-minus-one?
  [st : (& OptRangeState)]
  [block-dense : (& (Slice ir.CompilerIrBlock))]
  [idx : (& ir.CompilerIrValue)]
  [len : (& ir.CompilerIrValue)]
  [len-r : (& OptRangeVal)]) : bool
  (if (< len-r.lo 1)
    false
    (match idx
      [(Var raw-iv)
        (let
          [iv : i64 (opt-range-resolve-copy st raw-iv)]
          (if (and (>= iv 0) (< iv st.frame) (= (opt-rm-kind st iv) 2))
            (let
              [db : i64 (opt-rm-blk st iv)]
              [dp : i64 (opt-rm-pos st iv)]
              (match (& (array-ref block-dense db))
                [(Block _ instrs)
                  (match (ir.compiler-ir-instr-seq-borrow instrs dp)
                    [(BinOp _ (BitAnd) lhs rhs _)
                      (or
                        (opt-range-is-len-minus-one? st block-dense (& lhs) len)
                        (opt-range-is-len-minus-one? st block-dense (& rhs) len))]
                    [(BinOp _ (Mod) lhs rhs ty)
                      (and
                        (= len-r.kind opt-range-kind-known)
                        (opt-range-val-same? st rhs len)
                        (let
                          [b-r (opt-range-value-get st rhs)]
                          (and (= b-r.kind opt-range-kind-known) (>= b-r.lo 1)))
                        (cond
                          [(ir.ir-type-unsigned-int? ty) true]
                          [(ir.ir-type-signed-int? ty)
                            (let
                              [a-r (opt-range-value-get st lhs)]
                              (and
                                (= a-r.kind opt-range-kind-known)
                                (>= a-r.lo 0)))]
                          [else false]))]
                    [_ false])]))
            false))]
      [_ false])))

(define (opt-range-is-len-minus-one?
  [st : (& OptRangeState)]
  [block-dense : (& (Slice ir.CompilerIrBlock))]
  [mask : (& ir.CompilerIrValue)]
  [len : (& ir.CompilerIrValue)]) : bool
  (match mask
    [(Var raw-mv)
      (let
        [mv : i64 (opt-range-resolve-copy st raw-mv)]
        (if (and (>= mv 0) (< mv st.frame) (= (opt-rm-kind st mv) 2))
          (let
            [db : i64 (opt-rm-blk st mv)]
            [dp : i64 (opt-rm-pos st mv)]
            (match (& (array-ref block-dense db))
              [(Block _ instrs)
                (match (ir.compiler-ir-instr-seq-borrow instrs dp)
                  [(BinOp _ (Sub) a (I64 1) _)
                    (opt-range-val-same? st (& a) len)]
                  [(BinOp _ (Add) a (I64 -1) _)
                    (opt-range-val-same? st (& a) len)]
                  [(BinOp _ (Add) (I64 -1) a _)
                    (opt-range-val-same? st (& a) len)]
                  [_ false])]))
          false))]
    [_ false]))

;; Check if a dominating passed BoundsCheck (base + k2, len) covers (base + k1, len)
;; where 0 <= k1 <= k2 and base >= 0 (so base + k2 cannot wrap into [0, len)
;; because len <= I64_MAX and k2 < 2^63).
(define (opt-range-check-coalesced?
  [st : (& st OptRangeState)]
  [block-dense : (& (Slice ir.CompilerIrBlock))]
  [idx : (& ir.CompilerIrValue)]
  [len-v : i64]
  [len-r : (& OptRangeVal)]) : bool
  (if (< len-r.lo 0)
    false
    (let
      [base-box : (__tl_dyn-array i64) (opt-range-i64-arr 1)]
      [off-box : (__tl_dyn-array i64) (opt-range-i64-arr 1)]
      (if (not
        (opt-range-decompose-add-const
          st
          block-dense
          idx
          (&mut base-box)
          (&mut off-box)))
        false
        (let
          [base : i64 (array-ref base-box 0)]
          [off : i64 (array-ref off-box 0)]
          [base-r : OptRangeVal (opt-range-var-get st base)]
          [clen : i64 (opt-range-resolve-copy st len-v)]
          (if (< base-r.lo 0)
            false
            (let
              [i : i64 (- st.rel-len 1)]
              [found : bool false]
              (while (and (>= i 0) (not found))
                (let
                  [rf : (& st OptRangeRelFact) (& (array-ref st.rels i))]
                  (when
                    (and
                      (= rf.kind 2)
                      (= rf.lhs base)
                      (= rf.rhs clen)
                      (>= rf.offset off))
                    (set! found true)))
                (-= i 1))
              found)))))))

(define (opt-range-bounds-check-always-traps?
  [idx-r : (& OptRangeVal)]
  [len-r : (& OptRangeVal)]) : bool
  (cond
    [(and (= len-r.kind opt-range-kind-known) (<= len-r.hi 0) (>= len-r.lo 0))
      ;; len == 0: unsigned idx <u 0 is impossible.
      true]
    [(and
        (= idx-r.kind opt-range-kind-known)
        (= len-r.kind opt-range-kind-known)
        (>= len-r.lo 0)
        (or (< idx-r.hi 0) (>= idx-r.lo len-r.hi)))
      true]
    [else false]))

(define (opt-range-is-loop-header-phi?
  [st : (& OptRangeState)]
  [val : (& ir.CompilerIrValue)]) : bool
  (match val
    [(Var iv) (opt-range-flag? st (opt-range-resolve-copy st iv) 8)]
    [_ false]))

(define (opt-range-dec-parent
  [st : (& st OptRangeState)]
  [bd : (& (Slice ir.CompilerIrBlock))]
  [raw : i64]
  [phi : i64]
  [plo : i64]) : i64
  (let
    [v : i64 (opt-range-resolve-copy st raw)]
    (when (or (< v 0) (>= v st.frame) (!= (opt-rm-kind st v) 2)) (return -1))
    (match (& (array-ref bd (opt-rm-blk st v)))
      [(Block _ is)
        (match (ir.compiler-ir-instr-seq-borrow is (opt-rm-pos st v))
          [(BinOp _ op (Var x) (I64 k) ty)
            (if (not (or (<= ty.bits 1) (= ty.bits 9)))
              -1
              (let
                [rx : i64 (opt-range-resolve-copy st x)]
                [lo : i64
                  (if (= rx phi)
                    plo
                    (opt-range-var-get st rx).lo)]
                (match op
                  [(Sub)
                    (if (and (>= k 1) (>= lo k))
                      rx
                      -1)]
                  [(Div)
                    (if (and (>= k 2) (or (>= phi 0) (>= lo 0)))
                      rx
                      -1)]
                  [_ -1])))]
          [_ -1])])))

(define (opt-range-dec-rel-holds?
  [st : (& st OptRangeState)]
  [bd : (& (Slice ir.CompilerIrBlock))]
  [iv : i64]
  [lv : i64]) : bool
  (let
    [cur : i64 (opt-range-resolve-copy st iv)]
    [clv : i64 (opt-range-resolve-copy st lv)]
    (for [_ (iterator.range 0 4)]
      (when (< cur 0) (return false))
      (when (opt-range-rel-holds? st true cur clv) (return true))
      (for [i (iterator.range 0 st.rel-len)]
        (let
          [rf (& (array-ref st.rels i))]
          (when (and (= rf.kind 4) (= rf.lhs cur) (= rf.rhs clv)) (return true))
          (when
            (and (= rf.kind 1) (= rf.offset 0) (= rf.lhs cur))
            (when (opt-range-rel-holds? st true rf.rhs clv) (return true))
            (for [j (iterator.range 0 st.rel-len)]
              (let
                [rg (& (array-ref st.rels j))]
                (when
                  (and (= rg.kind 4) (= rg.lhs rf.rhs) (= rg.rhs clv))
                  (return true)))))))
      (set! cur (opt-range-dec-parent st bd cur -1 0)))
    false))

(define (opt-range-bounds-check-provable?
  [st : (& OptRangeState)]
  [block-dense : (& (Slice ir.CompilerIrBlock))]
  [idx : (& ir.CompilerIrValue)]
  [len : (& ir.CompilerIrValue)]
  [idx-r : (& OptRangeVal)]
  [len-r : (& OptRangeVal)]) : bool
  (cond
    ;; 1. Interval proof: 0 <= idx.lo <= idx.hi < len.lo (covers (x&0xFFFFFFFF)>>27 < 32).
    ;;    Defer counted-loop header Phi indices so the versioner, fill_call and
    ;;    copy_call keep seeing their guarded loop check.
    [(and
        (= idx-r.kind opt-range-kind-known)
        (= len-r.kind opt-range-kind-known)
        (>= idx-r.lo 0)
        (< idx-r.hi len-r.lo)
        (not (opt-range-is-loop-header-phi? st idx)))
      true]
    ;; 2. Mask by (len - 1) or remainder `a % b` (a >= 0, b >= 1, b == len).
    [(opt-range-mask-len-minus-one? st block-dense idx len len-r) true]
    ;; 3. Dominating relational `idx < len` with `idx >= 0` (defer counted-loop
    ;;    header Phi indices so the versioner, fill_call and copy_call see the
    ;;    check first).
    [(and
        (>= idx-r.lo 0)
        (not (opt-range-is-loop-header-phi? st idx))
        (match idx
          [(Var iv)
            (match len
              [(Var lv) (opt-range-dec-rel-holds? st block-dense iv lv)]
              [_ false])]
          [_ false]))
      true]
    ;; 4. Coalesced dominating check `bounds_check (b + k), len` covering `b`.
    [(match len
        [(Var lv) (opt-range-check-coalesced? st block-dense idx lv len-r)]
        [_ false])
      true]
    [else false]))

(define (opt-range-record-passed-check!
  [st : (&mut OptRangeState)]
  [block-dense : (& (Slice ir.CompilerIrBlock))]
  [idx : (& ir.CompilerIrValue)]
  [len : (& ir.CompilerIrValue)]
  [len-r : (& OptRangeVal)]) : unit
  ;; Runtime container lengths satisfy len <= INT64_MAX; after BoundsCheck passes,
  ;; if len >= 0 then 0 <= idx < len and len >= 1.
  (when
    (>= len-r.lo 0)
    (match len
      [(Var lv)
        (opt-range-refine-var-both!
          st
          lv
          (& (opt-range-interval 1 opt-range-i64-max)))
        (let
          [base-box : (__tl_dyn-array i64) (opt-range-i64-arr 1)]
          [off-box : (__tl_dyn-array i64) (opt-range-i64-arr 1)]
          (when
            (opt-range-decompose-add-const
              st
              block-dense
              idx
              (&mut base-box)
              (&mut off-box))
            (opt-range-rel-push!
              st
              2
              (array-ref base-box 0)
              (opt-range-resolve-copy st lv)
              (array-ref off-box 0))))]
      [_ unit]))
  (match idx
    [(Var iv)
      (when
        (and (>= len-r.lo 0) (> len-r.hi 0))
        (opt-range-refine-var-both!
          st
          iv
          (& (opt-range-interval 0 (- len-r.hi 1)))))
      (match len
        [(Var lv)
          (opt-range-rel-push!
            st
            (if (>= len-r.lo 0)
              0
              4)
            (opt-range-resolve-copy st iv)
            (opt-range-resolve-copy st lv)
            0)]
        [_ unit])]
    [_ unit]))

;; --- Loop-header Phi fixpoint (1-step widening + coupled-IV + verify) --------
(define (opt-range-block-is-loop-header?
  [cfg : (& (OptRangeCfg b c g))]
  [bid : i64]) : bool
  (let
    [start : i64 (opt-r32 cfg.pred-off bid)]
    [end : i64 (opt-r32 cfg.pred-off (+ bid 1))]
    [found : bool false]
    (for [e (iterator.range start end)]
      (let
        [pid : i64 (opt-r32 cfg.pred-edges e)]
        (when
          (and (array-ref cfg.reachable pid) (opt-range-dominates? cfg bid pid))
          (set! found true))))
    found))

;; Evaluate a single Phi's joined value over selected predecessors
;; (`only-entry?` = true skips backedges; `only-back?` = true takes ONLY backedges).
(define (opt-range-eval-phi-inputs
  [st : (&mut OptRangeState)]
  [cfg : (& (OptRangeCfg b c g))]
  [header-id : i64]
  [inputs : (& inputs ir.CompilerIrPhiInputSeq)]
  [ty : (& ast.AstType)]
  [only-entry? : bool]
  [only-back? : bool]) : OptRangeVal
  (let
    [n : i64 (ir.compiler-ir-phi-input-seq-count inputs)]
    [acc : OptRangeVal (opt-range-bottom)]
    (for [i (iterator.range 0 n)]
      (let
        [inp (ir.compiler-ir-phi-input-seq-borrow inputs i)]
        [pid : i64
          (ir.compiler-ir-label-id-find
            cfg.block-id-map
            cfg.block-labels
            inp.label)]
        (when
          (and
            (>= pid 0)
            (array-ref cfg.reachable pid)
            (not (array-ref st.block-dead pid)))
          (let
            [is-back? : bool (opt-range-dominates? cfg header-id pid)]
            (when
              (and
                (or (not only-entry?) (not is-back?))
                (or (not only-back?) is-back?))
              (let
                [tmark : i64 st.trail-len]
                [rmark : i64 st.rel-len]
                [ps : i64 (opt-r32 cfg.pred-off pid)]
                [_chain : unit
                  (if is-back?
                    (opt-range-refine-back-chain! st cfg header-id pid)
                    (when
                      (= (- (opt-r32 cfg.pred-off (+ pid 1)) ps) 1)
                      (opt-range-refine-edge!
                        st
                        cfg
                        (opt-r32 cfg.pred-edges ps)
                        pid)))]
                [_ref : unit (opt-range-refine-edge! st cfg pid header-id)]
                [raw-v : OptRangeVal (opt-range-value-get st (& inp.value))]
                [v : OptRangeVal (opt-range-clamp-to-type (& raw-v) ty)]
                ;; A guard on the low bits of a wider input tightens the narrow phi.
                [v : OptRangeVal
                  (if cfg.divides-only?
                    (opt-range-apply-low-bits-phi-bounds st (& inp.value) v ty)
                    v)]
                (opt-range-trail-rollback! st tmark)
                (set! st.rel-len rmark)
                (set! acc (opt-range-join (& acc) (& v)))))))))
    (if (= acc.kind opt-range-kind-bottom)
      (opt-range-top)
      (opt-range-clamp-to-type (& acc) ty))))

;; Mark the natural loop blocks of header `hid` in `st.loop-seen`. False if they
;; are more than `opt-range-max-loop-blocks`.
(define (opt-range-collect-loop-blocks
  [st : (&mut OptRangeState)]
  [cfg : (& (OptRangeCfg b c g))]
  [hid : i64]) : bool
  (when
    (< (array-length st.loop-seen) st.block-count)
    (set! st.loop-seen (__tl_make-array i32 st.block-count)))
  (+= st.loop-epoch 1)
  (let
    [epoch : i32 (cast st.loop-epoch : i32)]
    [loop-ids : (__tl_dyn-array i64)
      (opt-range-i64-arr opt-range-max-loop-blocks)]
    [cnt : i64 1]
    [overflow? : bool false]
    (set! (array-ref st.loop-seen hid) epoch)
    (set! (array-ref loop-ids 0) hid)
    (let
      [ps : i64 (opt-r32 cfg.pred-off hid)]
      [pe : i64 (opt-r32 cfg.pred-off (+ hid 1))]
      (for [e (iterator.range ps pe)]
        (let
          [pid : i64 (opt-r32 cfg.pred-edges e)]
          (when
            (and
              (array-ref cfg.reachable pid)
              (opt-range-dominates? cfg hid pid)
              (!= (array-ref st.loop-seen pid) epoch))
            (set! (array-ref st.loop-seen pid) epoch)
            (if (< cnt opt-range-max-loop-blocks)
              (begin
                (set! (array-ref loop-ids cnt) pid)
                (+= cnt 1))
              (set! overflow? true))))))
    (let
      [wi : i64 1]
      (while (and (< wi cnt) (not overflow?))
        (let
          [cur : i64 (array-ref loop-ids wi)]
          [ps : i64 (opt-r32 cfg.pred-off cur)]
          [pe : i64 (opt-r32 cfg.pred-off (+ cur 1))]
          (for [e (iterator.range ps pe)]
            (let
              [pid : i64 (opt-r32 cfg.pred-edges e)]
              (when
                (and
                  (array-ref cfg.reachable pid)
                  (opt-range-dominates? cfg hid pid)
                  (!= (array-ref st.loop-seen pid) epoch))
                (set! (array-ref st.loop-seen pid) epoch)
                (if (< cnt opt-range-max-loop-blocks)
                  (begin
                    (set! (array-ref loop-ids cnt) pid)
                    (+= cnt 1))
                  (set! overflow? true))))))
        (+= wi 1)))
    (not overflow?)))

;; --- The values a loop simulation evaluates ----------------------------------
;; A simulation is rolled back, and the solver reads only the header phis'
;; back-edge inputs from it. So it evaluates `st.need`: those inputs, the
;; conditions of every edge refined on the way to a needed value or to the
;; header, and all operands of these. That covers what a refinement reads and
;; writes: from the condition it only steps to operands of definitions
;; (`opt-range-refine-cond!`, `opt-range-back-refine!`) and to copied values,
;; which are operands too. Every other value would be evaluated and dropped.
;; A value left out reads as top, like any value of the loop before its block is
;; visited, so a gap here can lose a range but never make a wrong one.
(define (opt-range-need-value!
  [st : (&mut OptRangeState)]
  [val : (& ir.CompilerIrValue)]) : unit
  (match val
    [(Var v)
      (when
        (and
          (>= v 0)
          (< v st.frame)
          (!= (cast (array-ref st.need-seen v) : i64) st.loop-epoch))
        (set! (array-ref st.need-seen v) (cast st.loop-epoch : i32))
        (let
          [kind : i64 (opt-rm-kind st v)]
          ;; Without a kind, or as an address, a definition evaluates to top,
          ;; which the var already is. The header's own phis are the seeds.
          (when
            (and
              (> kind 0)
              (!= kind 9)
              (=
                (cast (array-ref st.loop-seen (opt-rm-blk st v)) : i64)
                st.loop-epoch)
              (not (opt-range-flag? st v 8)))
            (set! (array-ref st.need st.need-len) v)
            (+= st.need-len 1))))]
    [_ unit]))

;; The condition `opt-range-refine-edge!` reads on the edges out of `pred-id`.
(define (opt-range-need-edge!
  [st : (&mut OptRangeState)]
  [cfg : (& (OptRangeCfg b c g))]
  [pred-id : i64]) : unit
  (match (& (array-ref cfg.block-dense pred-id))
    [(Block _ instrs)
      (let
        [n : i64 (ir.compiler-ir-instr-seq-count instrs)]
        (when
          (> n 0)
          (match (ir.compiler-ir-instr-seq-borrow instrs (- n 1))
            [(or (Branch val _ _) (TotalEnumBranch val _ _) (Switch val _ _ _ _)
                 (TotalEnumSwitch val _ _ _ _))
              (opt-range-need-value! st (& val))]
            [_ unit])))]))

;; The inputs `opt-range-eval-phi-inputs` reads for a phi of `bid`, and the
;; conditions on the edges it refines for them: the one into `bid` and `chain`
;; unique-predecessor edges above it.
(define (opt-range-need-phi-inputs!
  [st : (&mut OptRangeState)]
  [cfg : (& (OptRangeCfg b c g))]
  [bid : i64]
  [inputs : (& inputs ir.CompilerIrPhiInputSeq)]
  [chain : i64]) : unit
  (for [i (iterator.range 0 (ir.compiler-ir-phi-input-seq-count inputs))]
    (let
      [inp (ir.compiler-ir-phi-input-seq-borrow inputs i)]
      [cur : i64
        (ir.compiler-ir-label-id-find
          cfg.block-id-map
          cfg.block-labels
          inp.label)]
      [fuel : i64 chain]
      (opt-range-need-value! st (& inp.value))
      (while (and (>= cur 0) (array-ref cfg.reachable cur))
        (opt-range-need-edge! st cfg cur)
        (set!
          cur
          (if (or (= fuel 0) (= cur bid))
            -1
            (opt-range-unique-live-entry-pred st cfg cur)))
        (-= fuel 1)))))

;; What evaluating `var` in its block reads: its operands, narrowed by the
;; block's entry edge. A Word or Load reads only its type and static flags.
(define (opt-range-need-operands!
  [st : (&mut OptRangeState)]
  [cfg : (& (OptRangeCfg b c g))]
  [hid : i64]
  [var : i64]) : unit
  (let
    [bid : i64 (opt-rm-blk st var)]
    (match (& (array-ref cfg.block-dense bid))
      [(Block _ instrs)
        (match (ir.compiler-ir-instr-seq-borrow instrs (opt-rm-pos st var))
          [(or (Word _ _ _ _) (Load _ _ _)) (return unit)]
          [(or (Mov _ src _) (UnOp _ _ src _) (Cast _ src _ _))
            (opt-range-need-value! st (& src))]
          [(BinOp _ _ lhs rhs _)
            (opt-range-need-value! st (& lhs))
            (opt-range-need-value! st (& rhs))]
          [(Select payload)
            (opt-range-need-value! st (& payload.mask))
            (opt-range-need-value! st (& payload.on-true))
            (opt-range-need-value! st (& payload.on-false))]
          [(Phi _ inputs _)
            ;; An inner loop's phi is taken at its type range.
            (when (opt-range-block-is-loop-header? cfg bid) (return unit))
            (opt-range-need-phi-inputs! st cfg bid inputs 1)]
          ;; Nothing else gets into `st.need`: it evaluates to top.
          [_ unit])])
    (when
      (!= bid hid)
      (let
        [pid : i64 (opt-range-unique-live-entry-pred st cfg bid)]
        (when (>= pid 0) (opt-range-need-edge! st cfg pid))))))

(define (opt-range-need-key
  [st : (& OptRangeState)]
  [cfg : (& (OptRangeCfg b c g))]
  [var : i64]) : i64
  (+ (shl (opt-r32 cfg.rpo-num (opt-rm-blk st var)) 32) (opt-rm-pos st var)))

;; Collect `st.need` for the loop `opt-range-collect-loop-blocks` marked last, in
;; the order a simulation visits it: blocks in RPO, then by position.
(define (opt-range-collect-need!
  [st : (&mut OptRangeState)]
  [cfg : (& (OptRangeCfg b c g))]
  [hid : i64]
  [instrs : (& ir.CompilerIrInstrSeq)]
  [phi-cnt : i64]) : unit
  (when
    (< (array-length st.need) st.frame)
    (set! st.need-seen (__tl_make-array i32 st.frame))
    (set!
      st.need
      (unsafe
        (__tl_make-array-uninit i64 st.frame))))
  (set! st.need-len 0)
  (for [pi (iterator.range 0 phi-cnt)]
    (match (ir.compiler-ir-instr-seq-borrow instrs pi)
      [(Phi _ inputs _)
        (opt-range-need-phi-inputs! st cfg hid inputs opt-range-back-chain-fuel)]
      [_ unit]))
  (let
    [next : i64 0]
    (while (< next st.need-len)
      (opt-range-need-operands! st cfg hid (array-ref st.need next))
      (+= next 1)))
  ;; Shell sort. An even gap would leave the odd and even places, often two
  ;; independent chains, for the last pass to merge in quadratic time.
  (let
    [gap : i64 (bit-or (/ st.need-len 2) 1)]
    (while (> gap 0)
      (for [i (iterator.range gap st.need-len)]
        (let
          [var : i64 (array-ref st.need i)]
          [key : i64 (opt-range-need-key st cfg var)]
          [j : i64 (- i gap)]
          (while (and
            (>= j 0)
            (> (opt-range-need-key st cfg (array-ref st.need j)) key))
            (set! (array-ref st.need (+ j gap)) (array-ref st.need j))
            (-= j gap))
          (set! (array-ref st.need (+ j gap)) var)))
      (set!
        gap
        (if (= gap 1)
          0
          (bit-or (/ gap 2) 1))))))

;; Simulate the needed values of the loop at `hid` (read-only: no IR rewrites).
;; Edge refinements applied upon entering a body block `bid != hid` are rolled
;; back immediately after simulating `bid`, while SSA definitions produced by
;; `bid` stay live for downstream blocks until the caller rolls back the phase.
(define (opt-range-sim-loop-blocks!
  [st : (&mut st OptRangeState)]
  [cfg : (& (OptRangeCfg b c g))]
  [hid : i64]) : unit
  (let
    [next : i64 0]
    (while (< next st.need-len)
      (let
        [bid : i64 (opt-rm-blk st (array-ref st.need next))]
        [edge-mark : i64 st.trail-len]
        [rmark : i64 st.rel-len]
        [inner-header? : bool
          (and (!= bid hid) (opt-range-block-is-loop-header? cfg bid))]
        (when
          (!= bid hid)
          (let
            [pid : i64 (opt-range-unique-live-entry-pred st cfg bid)]
            (when (>= pid 0) (opt-range-refine-edge! st cfg pid bid))))
        (let
          [post-edge-mark : i64 st.trail-len]
          (match (& (array-ref cfg.block-dense bid))
            [(Block _ instrs)
              (while (and
                (< next st.need-len)
                (= (opt-rm-blk st (array-ref st.need next)) bid))
                (let
                  [dst : i64 (array-ref st.need next)]
                  [instr
                    (ir.compiler-ir-instr-seq-borrow instrs (opt-rm-pos st dst))]
                  [r : OptRangeVal
                    (match instr
                      [(Phi _ inputs ty)
                        (if inner-header?
                          (opt-range-range-for-type (& ty))
                          (opt-range-eval-phi-inputs
                            st
                            cfg
                            bid
                            (& inputs)
                            (& ty)
                            false
                            false))]
                      [_ (opt-range-eval-instr st cfg instr)])]
                  (opt-range-var-set! st dst (& r)))
                (+= next 1))])
          ;; Undo edge refinements [edge-mark .. post-edge-mark) so facts from
          ;; branch arms never leak into sibling or post-merge blocks in RPO.
          (when
            (!= bid hid)
            (let
              [ti : i64 (- post-edge-mark 1)]
              (while (>= ti edge-mark)
                (let
                  [te : (& st OptRangeTrailEntry) (& (array-ref st.trail ti))]
                  (when
                    (!= (opt-rm-blk st te.var) bid)
                    (set! (array-ref st.vals te.var) (opt-range-trail-value te))))
                (-= ti 1)))
            (set! st.rel-len rmark)))))))

;; Query the upper bound enforced on a positive linear IV's backedge input
;; by the backedge branch guard (e.g. `cmp_lt next_i, ngroup` where `ngroup`
;; is bounded by a dominating precondition). Returns `I64_MAX` if unguarded.
(define (opt-range-phi-backedge-guard-hi
  [st : (&mut OptRangeState)]
  [cfg : (& (OptRangeCfg b c g))]
  [hid : i64]
  [inputs : (& inputs ir.CompilerIrPhiInputSeq)]
  [min-lo : i64]) : i64
  (let
    [n : i64 (ir.compiler-ir-phi-input-seq-count inputs)]
    [back-cnt : i64 0]
    [back-pid : i64 -1]
    [back-var : i64 -1]
    (for [i (iterator.range 0 n)]
      (let
        [inp (ir.compiler-ir-phi-input-seq-borrow inputs i)]
        [pid : i64
          (ir.compiler-ir-label-id-find
            cfg.block-id-map
            cfg.block-labels
            inp.label)]
        (when
          (and
            (>= pid 0)
            (array-ref cfg.reachable pid)
            (not (array-ref st.block-dead pid))
            (opt-range-dominates? cfg hid pid))
          (+= back-cnt 1)
          (set! back-pid pid)
          (match (& inp.value)
            [(Var v) (set! back-var v)]
            [_ (set! back-var -1)]))))
    (if (or (!= back-cnt 1) (< back-pid 0) (< back-var 0))
      opt-range-i64-max
      (let
        [gmark : i64 st.trail-len]
        [grmark : i64 st.rel-len]
        [rvar : i64 (opt-range-resolve-copy st back-var)]
        [wide : OptRangeVal (opt-range-interval min-lo opt-range-i64-max)]
        (opt-range-var-set! st back-var (& wide))
        (when (!= rvar back-var) (opt-range-var-set! st rvar (& wide)))
        (opt-range-refine-back-chain! st cfg hid back-pid)
        (opt-range-refine-edge! st cfg back-pid hid)
        (let
          [gr1 : OptRangeVal (opt-range-var-get st back-var)]
          [gr2 : OptRangeVal (opt-range-var-get st rvar)]
          [gr : OptRangeVal (opt-range-meet (& gr1) (& gr2))]
          (opt-range-trail-rollback! st gmark)
          (set! st.rel-len grmark)
          (if (= gr.kind opt-range-kind-known)
            gr.hi
            opt-range-i64-max))))))

;; Detect whether a header phi `p` has a single backedge input `b = add p, step`
;; with constant `step > 0`. Returns `step` (> 0) or 0 if not a positive linear IV.
(define (opt-range-phi-positive-step
  [st : (& OptRangeState)]
  [cfg : (& (OptRangeCfg b c g))]
  [hid : i64]
  [phi-dst : i64]
  [inputs : (& inputs ir.CompilerIrPhiInputSeq)]) : i64
  (let
    [n : i64 (ir.compiler-ir-phi-input-seq-count inputs)]
    [back-cnt : i64 0]
    [back-var : i64 -1]
    (for [i (iterator.range 0 n)]
      (let
        [inp (ir.compiler-ir-phi-input-seq-borrow inputs i)]
        [pid : i64
          (ir.compiler-ir-label-id-find
            cfg.block-id-map
            cfg.block-labels
            inp.label)]
        (when
          (and
            (>= pid 0)
            (array-ref cfg.reachable pid)
            (opt-range-dominates? cfg hid pid))
          (+= back-cnt 1)
          (match (& inp.value)
            [(Var v) (set! back-var (opt-range-resolve-copy st v))]
            [_ (set! back-var -1)]))))
    (if (or
      (!= back-cnt 1)
      (< back-var 0)
      (!= (opt-rm-kind st phi-dst) 5)
      (!= (opt-rm-bits st phi-dst 12 255) 64)
      (!= (opt-rm-kind st back-var) 2))
      0
      (let
        [db : i64 (opt-rm-blk st back-var)]
        [dp : i64 (opt-rm-pos st back-var)]
        (match (& (array-ref cfg.block-dense db))
          [(Block _ instrs)
            (match (ir.compiler-ir-instr-seq-borrow instrs dp)
              ;; A u64 counter qualifies too: every bound derived from the
              ;; step is a non-negative i64, the same bits in either reading.
              [(BinOp _ (Add) lhs rhs ty)
                (if (not (or (<= ty.bits 1) (= ty.bits 9)))
                  0
                  (cond
                    [(and
                        (opt-range-val-eq-var? (& lhs) phi-dst)
                        (match (& rhs)
                          [(I64 k) (> k 0)]
                          [_ false]))
                      (match (& rhs)
                        [(I64 k) k]
                        [_ 0])]
                    [(and
                        (opt-range-val-eq-var? (& rhs) phi-dst)
                        (match (& lhs)
                          [(I64 k) (> k 0)]
                          [_ false]))
                      (match (& lhs)
                        [(I64 k) k]
                        [_ 0])]
                    [else 0]))]
              [_ 0])])))))

;; Solve all phis at loop header `hid` using 1-step exact join + widening +
;; coupled linear-IV bounds + sound post-fixpoint verification.
(define (opt-range-sim-backedges!
  [st : (&mut OptRangeState)]
  [cfg : (& (OptRangeCfg b c g))]
  [hid : i64]
  [instrs : (& ir.CompilerIrInstrSeq)]
  [phi-cnt : i64]
  [phi-dsts : (& (__tl_dyn-array i64))]
  [seed-vals : (& (__tl_dyn-array OptRangeVal))]
  [out-back : (&mut (__tl_dyn-array OptRangeVal))]) : unit
  (let
    [mark : i64 st.trail-len]
    [rmark : i64 st.rel-len]
    (for [pi (iterator.range 0 phi-cnt)]
      (opt-range-var-set!
        st
        (array-ref phi-dsts pi)
        (& (array-ref seed-vals pi))))
    (opt-range-sim-loop-blocks! st cfg hid)
    (for [pi (iterator.range 0 phi-cnt)]
      (match (ir.compiler-ir-instr-seq-borrow instrs pi)
        [(Phi _ inputs ty)
          (set!
            (array-ref out-back pi)
            (opt-range-eval-phi-inputs st cfg hid (& inputs) (& ty) false true))]
        [_ unit]))
    (opt-range-trail-rollback! st mark)
    (set! st.rel-len rmark)))

;; Build the tightened candidate for a wrapping-safe positive stepped linear IV
;; `iv = phi [ev], [iv + step]` bounded by `guard-hi`: align `hi` down to the
;; exact stride-aligned ceiling `c + step * ((guard-hi - c) / step)` when `ev`
;; is a constant `c <= guard-hi`, and preserve low bits divisible by `2^k | step`.
(define (opt-range-stepped-iv-cand
  [ev : (& OptRangeVal)]
  [step : i64]
  [guard-hi : i64]) : OptRangeVal
  (let
    [low-mask : u64 (opt-range-step-low-mask step)]
    [kz-low : u64 (bit-and ev.kz low-mask)]
    [ko-low : u64 (bit-and ev.ko low-mask)]
    [hi : i64
      (if (and (opt-range-is-const? ev) (>= guard-hi ev.lo))
        (+ ev.lo (* step (/ (- guard-hi ev.lo) step)))
        (opt-range-max-i64 ev.hi guard-hi))]
    (opt-range-tighten ev.lo hi kz-low ko-low)))

;; Sound congruence tightening of a simulated backedge value `bv` for a
;; wrapping-safe positive stepped linear IV `iv = phi [c], [iv + step]` during
;; Phase 3 post-fixpoint verification: because every concrete value of `iv + step`
;; satisfies `x >= c + step`, `x <= cand.hi + step <= I64_MAX`, and `x == c (mod step)`,
;; any concrete backedge value in `bv` also lies below `c + step * ((bv.hi - c) / step)`
;; and preserves `c`'s low bits for any `2^k | step`.
(define (opt-range-stepped-iv-back-tighten
  [ev : (& OptRangeVal)]
  [cand : (& OptRangeVal)]
  [bv : (& OptRangeVal)]
  [step : i64]) : OptRangeVal
  (if (and
    (> step 0)
    (opt-range-is-const? ev)
    (>= ev.lo 0)
    (= cand.kind opt-range-kind-known)
    (= cand.lo ev.lo)
    (>= cand.hi ev.lo)
    (<= cand.hi (- opt-range-i64-max step))
    (opt-range-subset? ev cand)
    (= bv.kind opt-range-kind-known))
    (if (< bv.hi ev.lo)
      (opt-range-bottom)
      (if (>= bv.lo ev.lo)
        (let
          [c : i64 ev.lo]
          [low-mask : u64 (opt-range-step-low-mask step)]
          [aligned-hi : i64 (+ c (* step (/ (- bv.hi c) step)))]
          (opt-range-tighten
            bv.lo
            aligned-hi
            (bit-or bv.kz (bit-and ev.kz low-mask))
            (bit-or bv.ko (bit-and ev.ko low-mask))))
        (opt-range-val-copy bv)))
    (opt-range-val-copy bv)))

(define (opt-range-record-dec-phi!
  [st : (&mut OptRangeState)]
  [cfg : (& (OptRangeCfg b c g))]
  [hid : i64]
  [dst : i64]
  [cv : (& OptRangeVal)]
  [instr : (& ir.CompilerIrInstr)]) : unit
  (when (or (!= cv.kind opt-range-kind-known) (< cv.lo 0)) (return unit))
  (match instr
    [(Phi _ inputs _)
      (when (!= inputs.len 2) (return unit))
      (let
        [i0 (ir.compiler-ir-phi-input-seq-ref inputs 0)]
        [i1 (ir.compiler-ir-phi-input-seq-ref inputs 1)]
        [p0
          (ir.compiler-ir-label-id-find
            cfg.block-id-map
            cfg.block-labels
            i0.label)]
        [b0? (and (>= p0 0) (opt-range-dominates? cfg hid p0))]
        [sv
          (match (if b0?
            i1.value
            i0.value)
            [(Var v) v]
            [_ (return unit)])]
        [c : i64
          (match (if b0?
            i0.value
            i1.value)
            [(Var v) (opt-range-resolve-copy st v)]
            [_ (return unit)])]
        (for [_ (iterator.range 0 3)]
          (set! c (opt-range-dec-parent st cfg.block-dense c dst cv.lo))
          (when
            (= c dst)
            (opt-range-rel-push! st 1 dst (opt-range-resolve-copy st sv) 0)
            (return unit))))]
    [_ unit]))

(define (opt-range-solve-loop-header!
  [st : (&mut OptRangeState)]
  [cfg : (& (OptRangeCfg b c g))]
  [hid : i64]) : unit
  (match (& (array-ref cfg.block-dense hid))
    [(Block _ instrs)
      (let
        [n : i64 (ir.compiler-ir-instr-seq-count instrs)]
        [phi-cnt : i64 0]
        (while (and
          (< phi-cnt n)
          (match (ir.compiler-ir-instr-seq-borrow instrs phi-cnt)
            [(Phi dst _ _)
              (opt-range-flag-set! st dst 8)
              true]
            [_ false]))
          (+= phi-cnt 1))
        (when (= phi-cnt 0) (return unit))
        (when
          (not (opt-range-collect-loop-blocks st cfg hid))
          (for [pi (iterator.range 0 phi-cnt)]
            (match (ir.compiler-ir-instr-seq-borrow instrs pi)
              [(Phi dst _ ty)
                (opt-range-var-set!
                  st
                  dst
                  (& (opt-range-range-for-type (& ty))))]
              [_ unit]))
          (return unit))
        (let
          [phi-dsts : (__tl_dyn-array i64) (opt-range-i64-arr phi-cnt)]
          [phi-top : (__tl_dyn-array OptRangeVal) (opt-range-val-arr phi-cnt)]
          [entry-vals : (__tl_dyn-array OptRangeVal)
            (opt-range-val-arr phi-cnt)]
          [step1-vals : (__tl_dyn-array OptRangeVal)
            (opt-range-val-arr phi-cnt)]
          [cand-vals : (__tl_dyn-array OptRangeVal) (opt-range-val-arr phi-cnt)]
          [back-vals : (__tl_dyn-array OptRangeVal) (opt-range-val-arr phi-cnt)]
          [iv-steps : (__tl_dyn-array i64) (opt-range-i64-arr phi-cnt)]
          [coupled : (__tl_dyn-array bool) (opt-range-bool-arr phi-cnt)]
          [back-edge-cnt : i64 0]
          (for [e
            (iterator.range
              (opt-r32 cfg.pred-off hid)
              (opt-r32 cfg.pred-off (+ hid 1)))]
            (let
              [pid : i64 (opt-r32 cfg.pred-edges e)]
              (when
                (and
                  (array-ref cfg.reachable pid)
                  (opt-range-dominates? cfg hid pid))
                (+= back-edge-cnt 1))))
          ;; Phase 0: seed each header phi from live entry edges only.
          (for [pi (iterator.range 0 phi-cnt)]
            (match (ir.compiler-ir-instr-seq-borrow instrs pi)
              [(Phi dst inputs ty)
                (set! (array-ref phi-dsts pi) dst)
                (set! (array-ref phi-top pi) (opt-range-range-for-type (& ty)))
                (set!
                  (array-ref iv-steps pi)
                  (opt-range-phi-positive-step st cfg hid dst inputs))
                (set!
                  (array-ref entry-vals pi)
                  (opt-range-eval-phi-inputs
                    st
                    cfg
                    hid
                    inputs
                    (& ty)
                    true
                    false))]
              [_ unit]))
          (opt-range-collect-need! st cfg hid instrs phi-cnt)
          ;; Phase 1: simulate with entry seeds to get 1st backedge values.
          (opt-range-sim-backedges!
            st
            cfg
            hid
            instrs
            phi-cnt
            (& phi-dsts)
            (& entry-vals)
            (&mut back-vals))
          (for [pi (iterator.range 0 phi-cnt)]
            (set!
              (array-ref step1-vals pi)
              (opt-range-join
                (& (array-ref entry-vals pi))
                (& (array-ref back-vals pi)))))
          ;; Phase 2: simulate with 1-step joined values & widen candidates.
          (opt-range-sim-backedges!
            st
            cfg
            hid
            instrs
            phi-cnt
            (& phi-dsts)
            (& step1-vals)
            (&mut back-vals))
          (for [pi (iterator.range 0 phi-cnt)]
            (let
              [bv2 : OptRangeVal (array-ref back-vals pi)]
              [s1 : OptRangeVal (array-ref step1-vals pi)]
              [ev : OptRangeVal (array-ref entry-vals pi)]
              [tr : OptRangeVal (array-ref phi-top pi)]
              (if (opt-range-subset? (& bv2) (& s1))
                (set! (array-ref cand-vals pi) s1)
                (let
                  [step : i64 (array-ref iv-steps pi)]
                  [guard-hi : i64
                    (if (and (> step 0) (= back-edge-cnt 1) (>= ev.lo 0))
                      (match (ir.compiler-ir-instr-seq-borrow instrs pi)
                        [(Phi _ inputs _)
                          (opt-range-phi-backedge-guard-hi
                            st
                            cfg
                            hid
                            inputs
                            ev.lo)]
                        [_ opt-range-i64-max])
                      opt-range-i64-max)]
                  [cand : OptRangeVal
                    (cond
                      [(and
                          (> step 0)
                          (= back-edge-cnt 1)
                          (= ev.kind opt-range-kind-known)
                          (>= ev.lo 0)
                          (<= ev.hi (- opt-range-i64-max step))
                          (< guard-hi opt-range-i64-max)
                          (<= guard-hi (- opt-range-i64-max step)))
                        (opt-range-stepped-iv-cand (& ev) step guard-hi)]
                      [(and
                          (= step 0)
                          (= bv2.kind opt-range-kind-known)
                          (or (> bv2.lo tr.lo) (< bv2.hi tr.hi)))
                        (opt-range-join (& s1) (& bv2))]
                      [else
                        (let
                          [low-mask : u64
                            (if (and
                              (> step 0)
                              (= back-edge-cnt 1)
                              (= ev.kind opt-range-kind-known))
                              (opt-range-step-low-mask step)
                              (cast 0 : u64))]
                          (opt-range-tighten
                            (if (< bv2.lo s1.lo)
                              (opt-range-max-i64 tr.lo opt-range-i64-min)
                              s1.lo)
                            (if (> bv2.hi s1.hi)
                              (opt-range-min-i64 tr.hi opt-range-i64-max)
                              s1.hi)
                            (bit-and ev.kz low-mask)
                            (bit-and ev.ko low-mask)))])]
                  (set! (array-ref cand-vals pi) cand)))))
          ;; Coupled linear-IV refinement (sound when back-edge-cnt == 1).
          (when
            (= back-edge-cnt 1)
            (let
              [best-k : i64 -1]
              (for [pi (iterator.range 0 phi-cnt)]
                (let
                  [sp : i64 (array-ref iv-steps pi)]
                  [ev : OptRangeVal (array-ref entry-vals pi)]
                  [cv : OptRangeVal (array-ref cand-vals pi)]
                  (when
                    (and
                      (> sp 0)
                      (opt-range-is-const? (& ev))
                      (>= ev.lo 0)
                      (= cv.kind opt-range-kind-known)
                      (>= cv.lo ev.lo)
                      (<= cv.hi (- opt-range-i64-max sp)))
                    (let
                      [kmax : i64 (/ (- cv.hi ev.lo) sp)]
                      (when
                        (or (< best-k 0) (< kmax best-k))
                        (set! best-k kmax))))))
              (when
                (>= best-k 0)
                (for [qi (iterator.range 0 phi-cnt)]
                  (let
                    [sq : i64 (array-ref iv-steps qi)]
                    [eq : OptRangeVal (array-ref entry-vals qi)]
                    [cq : OptRangeVal (array-ref cand-vals qi)]
                    (when
                      (and
                        (> sq 0)
                        (= eq.kind opt-range-kind-known)
                        (>= eq.lo 0)
                        (> cq.hi (- opt-range-i64-max sq)))
                      (match (opt-range-safe-mul best-k sq)
                        [(Some delta)
                          (match (opt-range-safe-add eq.hi delta)
                            [(Some qhi)
                              (when
                                (< qhi cq.hi)
                                (let
                                  [qmask : u64 (opt-range-step-low-mask sq)]
                                  (set!
                                    (array-ref cand-vals qi)
                                    (opt-range-tighten
                                      eq.lo
                                      qhi
                                      (bit-and eq.kz qmask)
                                      (bit-and eq.ko qmask))))
                                (set! (array-ref coupled qi) true))]
                            [(None) unit])]
                        [(None) unit])))))))
          ;; Phase 3: sound post-fixpoint verification pass.
          (for [_round (iterator.range 0 2)]
            (let
              [all-ok? : bool true]
              (opt-range-sim-backedges!
                st
                cfg
                hid
                instrs
                phi-cnt
                (& phi-dsts)
                (& cand-vals)
                (&mut back-vals))
              (for [pi (iterator.range 0 phi-cnt)]
                (when
                  (and
                    (not (array-ref coupled pi))
                    (let
                      [bv-chk : OptRangeVal
                        (if (= back-edge-cnt 1)
                          (opt-range-stepped-iv-back-tighten
                            (& (array-ref entry-vals pi))
                            (& (array-ref cand-vals pi))
                            (& (array-ref back-vals pi))
                            (array-ref iv-steps pi))
                          (opt-range-val-copy (& (array-ref back-vals pi))))]
                      (not
                        (opt-range-subset?
                          (& bv-chk)
                          (& (array-ref cand-vals pi))))))
                  (set! all-ok? false)
                  (set!
                    (array-ref cand-vals pi)
                    (opt-range-val-copy (& (array-ref phi-top pi))))))
              ;; A clean round needs no second check.
              (when all-ok? (break))
              (for [qi (iterator.range 0 phi-cnt)]
                (when
                  (= (array-ref coupled qi) (= _round 0))
                  (set! (array-ref coupled qi) false)
                  (set!
                    (array-ref cand-vals qi)
                    (opt-range-val-copy (& (array-ref phi-top qi))))))))
          (for [pi (iterator.range 0 phi-cnt)]
            (let
              [dst : i64 (array-ref phi-dsts pi)]
              [cv (& (array-ref cand-vals pi))]
              (opt-range-var-set! st dst cv)
              (when
                (= back-edge-cnt 1)
                (opt-range-record-dec-phi!
                  st
                  cfg
                  hid
                  dst
                  cv
                  (ir.compiler-ir-instr-seq-borrow instrs pi)))))))]))

(define (opt-range-val-width
  [st : (& OptRangeState)]
  [val : (& ir.CompilerIrValue)]) : i64
  (match val
    [(I64 _) 64]
    [(Bool _) 1]
    [(Char _) 8]
    [(Var v)
      (if (and (>= v 0) (< v st.frame))
        (opt-rm-bits st v 12 255)
        0)]
    [_ 0]))

;; --- Block instruction walk & rewrites ---------------------------------------
(define (opt-range-divmod-op? [op : (& ir.CompilerIrBinOp)]) : bool
  (match op
    [(or (Div) (Mod)) true]
    [_ false]))

;; A branch on a compare defined above the facts the branch's own block has
;; learned: the compare re-read where the branch stands, since a dominating edge
;; may decide what nothing decided at the definition (a value numbered copy of a
;; guard's test, say). Its operands are single-definition values, so they name
;; the same values here. 1 true, 0 false, -1 undecided.
(define (opt-range-cond-recheck
  [st : (& OptRangeState)]
  [cfg : (& (OptRangeCfg b c g))]
  [cond-v : (& ir.CompilerIrValue)]) : i64
  (match cond-v
    [(Var v)
      (let
        [root : i64 (opt-range-resolve-copy st v)]
        (if (and (>= root 0) (< root st.frame) (= (opt-rm-kind st root) 2))
          (match (& (array-ref cfg.block-dense (opt-rm-blk st root)))
            [(Block _ instrs)
              (match (ir.compiler-ir-instr-seq-borrow
                instrs
                (opt-rm-pos st root))
                [(BinOp _ op lhs rhs ty)
                  (if (ir.compiler-ir-binop-compare? (& op))
                    (opt-range-eval-compare
                      st
                      cfg.nonneg-globals
                      (& op)
                      (& lhs)
                      (& rhs)
                      (& (ir-ty ty)))
                    -1)]
                [_ -1])])
          -1))]
    [_ -1]))

(define (opt-range-process-block!
  [st : (&mut OptRangeState)]
  [cfg : (& (OptRangeCfg b c g))]
  [bid : i64]) : unit
  (let
    [is-header? : bool (opt-range-block-is-loop-header? cfg bid)]
    (when is-header? (opt-range-solve-loop-header! st cfg bid))
    (match (& (array-ref cfg.block-dense bid))
      [(Block label instrs)
        (let
          [n : i64 (ir.compiler-ir-instr-seq-count instrs)]
          ;; First evaluate + decide per-instruction action in scratch arena:
          ;;   0 = keep as-is
          ;;   1 = drop (discharged BoundsCheck)
          ;;   2 = fold compare -> Mov dst (Bool true)
          ;;   3 = fold compare -> Mov dst (Bool false)
          ;;   4 = fold branch cond -> true
          ;;   5 = fold branch cond -> false
          ;;   6 = fold select -> Mov dst on-true
          ;;   7 = fold select -> Mov dst on-false
          ;;   8 = fold mask -> Mov dst lhs
          ;;   9 = fold mask -> Mov dst rhs
          ;;  10 = fold mask -> Mov dst (I64 0)
          ;;  11 = retype signed Div/Mod -> U64
          ;;  12 = Div/Mod -> SafeDiv/SafeMod (opt-range-divmod-safe?)
          ;;  14 = shift count proven in [0, width) -> mask it (see
          ;;       opt-range-shift-count-maskable?)
          [actions : (__tl_dyn-array i64) (opt-range-i64-arr n)]
          [changed? : bool false]
          (for [pos (iterator.range 0 n)]
            (match (ir.compiler-ir-instr-seq-borrow instrs pos)
              [(Phi dst inputs ty)
                (when
                  (not is-header?)
                  (let
                    [r : OptRangeVal
                      (opt-range-eval-phi-inputs
                        st
                        cfg
                        bid
                        (& inputs)
                        (& ty)
                        false
                        false)]
                    (opt-range-var-set! st dst (& r))))]
              [(BoundsCheck idx len _)
                (let
                  [ir-v : OptRangeVal (opt-range-value-get st (& idx))]
                  [lr-v : OptRangeVal (opt-range-value-get st (& len))]
                  (cond
                    [(opt-range-bounds-check-always-traps? (& ir-v) (& lr-v))
                      (set! (array-ref st.block-dead bid) true)]
                    [(opt-range-bounds-check-provable?
                      st
                      cfg.block-dense
                      (& idx)
                      (& len)
                      (& ir-v)
                      (& lr-v))
                      (set! (array-ref actions pos) 1)
                      (set! changed? true)]
                    [else
                      (opt-range-record-passed-check!
                        st
                        cfg.block-dense
                        (& idx)
                        (& len)
                        (& lr-v))]))]
              [(BinOp dst op lhs rhs raw-ty)
                (let
                  [r : OptRangeVal
                    (opt-range-eval-instr
                      st
                      cfg
                      (ir.compiler-ir-instr-seq-borrow instrs pos))]
                  (opt-range-var-set! st dst (& r))
                  (cond
                    [(and
                      (ir.compiler-ir-binop-shift? (& op))
                      (opt-range-shift-count-maskable?
                        st
                        cfg
                        (& op)
                        (& rhs)
                        (& (ir-ty raw-ty))))
                      (set! (array-ref actions pos) 14)
                      (set! changed? true)]
                    [(ir.compiler-ir-binop-compare? (& op))
                      (when
                        (opt-range-is-const? (& r))
                        (set!
                          (array-ref actions pos)
                          (if (!= r.lo 0)
                            2
                            3))
                        (set! changed? true))]
                    [(opt-range-divmod-op? (& op))
                      (let
                        [lr : OptRangeVal (opt-range-value-get st (& lhs))]
                        [retype? : bool
                          (and
                            (ir.ir-type-i64? raw-ty)
                            (>= lr.lo 0)
                            (match (& rhs)
                              [(I64 divisor)
                                (be_div.compiler-backend-unsigned-divmod-profitable?
                                  divisor)]
                              [_ false]))]
                        [safe? : bool
                          (and
                            cfg.divides-only?
                            (not
                              (ir.compiler-ir-literal-divisor-safe?
                                (& rhs)
                                raw-ty))
                            (opt-range-divmod-safe?
                              st
                              (& lr)
                              (& (opt-range-value-get st (& rhs)))
                              (& rhs)
                              (& (ir-ty raw-ty))))]
                        (when
                          (or retype? safe?)
                          (set!
                            (array-ref actions pos)
                            (if safe?
                              12
                              11))
                          (set! changed? true)))]
                    [(and
                        (not (opt-range-flag? st dst 4))
                        (match (& op)
                          [(or (BitAnd) (BitOr) (BitXor)) true]
                          [_ false]))
                      (let
                        [ar : OptRangeVal (opt-range-value-get st (& lhs))]
                        [br : OptRangeVal (opt-range-value-get st (& rhs))]
                        [mk : i64
                          (opt-range-mask-fold-kind
                            (& op)
                            (& ar)
                            (& br)
                            (& (ir-ty raw-ty)))]
                        [tw : i64 (opt-range-ir-int-width raw-ty)]
                        ;; Preserve operand width: never replace a widening
                        ;; `bit_and %bool, 255 : u64` with `mov %bool : u64`,
                        ;; which would let copy-prop feed a 1-byte var into a
                        ;; 64-bit backend op.
                        (cond
                          [(and
                            (= mk 1)
                            (> tw 0)
                            (= (opt-range-val-width st (& lhs)) tw))
                            (set! (array-ref actions pos) 8)
                            (set! changed? true)]
                          [(and
                            (= mk 2)
                            (> tw 0)
                            (= (opt-range-val-width st (& rhs)) tw))
                            (set! (array-ref actions pos) 9)
                            (set! changed? true)]
                          [(and (= mk 3) (= tw 64))
                            (set! (array-ref actions pos) 10)
                            (set! changed? true)]
                          [else unit]))]
                    [else unit]))]
              [(Select payload)
                (let
                  [r : OptRangeVal
                    (opt-range-eval-instr
                      st
                      cfg
                      (ir.compiler-ir-instr-seq-borrow instrs pos))]
                  (opt-range-var-set! st payload.dst (& r))
                  (when
                    (= payload.lanes 0)
                    (let
                      [mr : OptRangeVal
                        (opt-range-value-get st (& payload.mask))]
                      (when
                        (opt-range-is-const? (& mr))
                        (set!
                          (array-ref actions pos)
                          (if (!= mr.lo 0)
                            6
                            7))
                        (set! changed? true)))))]
              [(or (Branch cond-v _ _) (TotalEnumBranch cond-v _ _))
                (match (& cond-v)
                  [(Var _)
                    (let
                      [cr : OptRangeVal (opt-range-value-get st (& cond-v))]
                      [verdict : i64
                        (if (opt-range-is-const? (& cr))
                          (if (!= cr.lo 0)
                            1
                            0)
                          (opt-range-cond-recheck st cfg (& cond-v)))]
                      (when
                        (>= verdict 0)
                        (set!
                          (array-ref actions pos)
                          (if (= verdict 1)
                            4
                            5))
                        (set! changed? true)))]
                  [_ unit])]
              [_
                (let
                  [dst : i64
                    (ir.compiler-ir-instr-dst
                      (ir.compiler-ir-instr-seq-borrow instrs pos))]
                  (when
                    (>= dst 0)
                    (let
                      [r : OptRangeVal
                        (opt-range-eval-instr
                          st
                          cfg
                          (ir.compiler-ir-instr-seq-borrow instrs pos))]
                      (opt-range-var-set! st dst (& r)))))]))
          ;; Record the per-instruction rewrite plan in the caller's outer
          ;; arena ONLY when changed; the final pass consumes the owned block
          ;; sequence in place rather than copying from its borrowed view.
          (when
            cfg.divides-only?
            (set! changed? false)
            (for [pos (iterator.range 0 n)]
              (if (= (array-ref actions pos) 12)
                (set! changed? true)
                (set! (array-ref actions pos) 0))))
          (when
            changed?
            (in-arena
              st.outer-arena
              (let
                [saved : (__tl_dyn-array i64) (__tl_make-array i64 (* 2 n))]
                (for [pos (iterator.range 0 n)]
                  (let
                    [act : i64 (array-ref actions pos)]
                    (set! (array-ref saved (* 2 pos)) act)
                    (when
                      (= act 14)
                      (set! (array-ref saved (+ (* 2 pos) 1)) st.next-var)
                      (set! st.next-var (+ st.next-var 1)))))
                (set!
                  (array-ref st.out-plans bid)
                  (OptRangeBlockPlan.Rewrite saved))
                (set! st.any-changed true)))))])))

;; A checked shift (it aborts on a count outside [0, width)) whose count var the
;; range facts place inside [0, width) can never abort. The backend proves that
;; only for a count defined by `bit_and c, <literal>`, or by a same-width cast
;; of one, so the rewrite masks the count with `width - 1`: the same value,
;; since the count is already in range, and a form the backend's guard elision
;; reads. A count already in either form is left alone, which also keeps the
;; rewrite from repeating.
(define (opt-range-shift-count-maskable?
  [st : (& OptRangeState)]
  [cfg : (& (OptRangeCfg b c g))]
  [op : (& ir.CompilerIrBinOp)]
  [rhs : (& ir.CompilerIrValue)]
  [ty : (& ast.AstType)]) : bool
  (let
    [width : i64 (opt-range-type-int-width ty)]
    (match rhs
      [(Var v)
        (and
          (ir.compiler-ir-binop-shift? op)
          (> width 1)
          (>
            (opt-range-type-int-width
              (& (ir.compiler-ir-binop-shift-count-type op)))
            0)
          (not (opt-range-count-literal-masked? st cfg.block-dense v))
          (let
            [count-ty : ast.AstType (ir.compiler-ir-binop-shift-count-type op)]
            [raw-r : OptRangeVal (opt-range-value-get st rhs)]
            [r : OptRangeVal (opt-range-clamp-to-type (& raw-r) (& count-ty))]
            (and (= r.kind opt-range-kind-known) (>= r.lo 0) (< r.hi width))))]
      [_ false])))

(define (opt-range-count-literal-masked?
  [st : (& OptRangeState)]
  [block-dense : (& (Slice ir.CompilerIrBlock))]
  [v : i64]) : bool
  (if (and
    (>= v 0)
    (< v st.frame)
    (= (opt-rm-bits st v 20 3) 1)
    (= (opt-rm-kind st v) 4)
    (> (array-ref st.meta v).copy-src-plus1 (cast 0 : i32)))
    ;; A 64-bit to 64-bit cast (the prescan records its source as a copy).
    (opt-range-count-literal-masked-def?
      st
      block-dense
      (- (cast (array-ref st.meta v).copy-src-plus1 : i64) 1))
    (opt-range-count-literal-masked-def? st block-dense v)))

(define (opt-range-count-literal-masked-def?
  [st : (& OptRangeState)]
  [block-dense : (& (Slice ir.CompilerIrBlock))]
  [v : i64]) : bool
  (and
    (>= v 0)
    (< v st.frame)
    (= (opt-rm-bits st v 20 3) 1)
    (= (opt-rm-kind st v) 2)
    (match (& (array-ref block-dense (opt-rm-blk st v)))
      [(Block _ instrs)
        (match (ir.compiler-ir-instr-seq-borrow instrs (opt-rm-pos st v))
          [(BinOp _ (BitAnd) lhs rhs _)
            (or
              (match (& lhs)
                [(I64 _) true]
                [_ false])
              (match (& rhs)
                [(I64 _) true]
                [_ false]))]
          [_ false])])))

(define (opt-range-push-masked-shift!
  [builder : (&mut ir.CompilerIrInstrBuilder)]
  [masked : i64]
  [instr : ir.CompilerIrInstr]) : unit
  (match (& instr)
    [(BinOp dst op lhs rhs ty)
      (let
        [count-ty : ast.AstType (ir.compiler-ir-binop-shift-count-type (& op))]
        [width : i64 (opt-range-ir-int-width ty)]
        (ir.compiler-ir-instr-builder-push!
          builder
          (ir.ir-binop masked (BitAnd) rhs (I64 (- width 1)) count-ty))
        (ir.compiler-ir-instr-builder-push!
          builder
          (BinOp dst op lhs (Var masked) ty)))]
    [_ (ir.compiler-ir-instr-builder-push! builder instr)]))

(define (opt-range-rewrite-instr [act : i64] [instr : ir.CompilerIrInstr]) : ir.CompilerIrInstr
  (match instr
    [(BinOp dst op lhs rhs ty)
      (cond
        [(= act 2) (ir.CompilerIrInstr.Mov dst (Bool true) (Bool))]
        [(= act 3) (ir.CompilerIrInstr.Mov dst (Bool false) (Bool))]
        [(= act 8) (ir.CompilerIrInstr.Mov dst lhs (ir-ty ty))]
        [(= act 9) (ir.CompilerIrInstr.Mov dst rhs (ir-ty ty))]
        [(= act 10) (ir.CompilerIrInstr.Mov dst (I64 0) (ir-ty ty))]
        [(= act 11) (ir.ir-binop dst op lhs rhs (U64))]
        [(= act 12)
          (ir.CompilerIrInstr.BinOp
            dst
            (match op
              [(Div) (SafeDiv)]
              [(Mod) (SafeMod)]
              [_ op])
            lhs
            rhs
            ty)]
        [else (ir.CompilerIrInstr.BinOp dst op lhs rhs ty)])]
    [(Branch c t f)
      (cond
        [(= act 4) (ir.CompilerIrInstr.Branch (Bool true) t f)]
        [(= act 5) (ir.CompilerIrInstr.Branch (Bool false) t f)]
        [else (ir.CompilerIrInstr.Branch c t f)])]
    [(TotalEnumBranch c t f)
      (cond
        [(= act 4) (ir.CompilerIrInstr.TotalEnumBranch (Bool true) t f)]
        [(= act 5) (ir.CompilerIrInstr.TotalEnumBranch (Bool false) t f)]
        [else (ir.CompilerIrInstr.TotalEnumBranch c t f)])]
    [(Select payload)
      (let
        [sel : ir.CompilerIrInstrSelectPayload (deref payload)]
        (cond
          [(= act 6) (ir.CompilerIrInstr.Mov sel.dst sel.on-true sel.ty)]
          [(= act 7) (ir.CompilerIrInstr.Mov sel.dst sel.on-false sel.ty)]
          [else (ir.CompilerIrInstr.Select (box sel))]))]
    [_ instr]))

;; --- Dominator-tree DFS walk -------------------------------------------------
(define (opt-range-dfs!
  [st : (&mut OptRangeState)]
  [cfg : (& (OptRangeCfg b c g))]
  [bid : i64]) : unit
  (opt-range-process-block! st cfg bid)
  (let
    [cs : i64 (opt-r32 st.dom-child-off bid)]
    [ce : i64 (opt-r32 st.dom-child-off (+ bid 1))]
    (for [ci (iterator.range cs ce)]
      (let
        [cid : i64 (opt-r32 st.dom-child-ids ci)]
        [tmark : i64 st.trail-len]
        [rmark : i64 st.rel-len]
        (opt-range-apply-entry-chain! st cfg bid cid 6)
        (opt-range-dfs! st cfg cid)
        (opt-range-trail-rollback! st tmark)
        (set! st.rel-len rmark)))))

;; --- Pre-scan & dom-child order --------------------------------------------
;; Sort each parent's dom children (the optimizer's `opt-dom-children-csr`) by
;; rpo-num so diamond arms run before their merge block.
(define (opt-range-sort-dom-children!
  [st : (&mut OptRangeState)]
  [rpo-num : (& (__tl_dyn-array i32))]) : unit
  (for [p (iterator.range 0 st.block-count)]
    (let
      [cs : i64 (opt-r32 st.dom-child-off p)]
      [ce : i64 (opt-r32 st.dom-child-off (+ p 1))]
      (for [i (iterator.range (+ cs 1) ce)]
        (let
          [key : i32 (array-ref st.dom-child-ids i)]
          [kr : i32 (array-ref rpo-num (cast key : i64))]
          [j : i64 (- i 1)]
          (while (and
            (>= j cs)
            (> (array-ref rpo-num (opt-r32 st.dom-child-ids j)) kr))
            (set!
              (array-ref st.dom-child-ids (+ j 1))
              (array-ref st.dom-child-ids j))
            (-= j 1))
          (set! (array-ref st.dom-child-ids (+ j 1)) key))))))

(define (opt-range-prescan-set-ir-int-meta!
  [st : (&mut OptRangeState)]
  [dst : i64]
  [ty : ir.CompilerIrType]) : unit
  (opt-rm-set! st dst 12 255 (opt-range-ir-int-width ty))
  (when (ir.ir-type-signed-int? ty) (opt-range-flag-set! st dst 32))
  (when
    (or (ir.ir-type-unsigned-int? ty) (ir.ir-type-bool? ty) (= ty.bits 23))
    (opt-range-flag-set! st dst 64)))

(define (opt-range-prescan-def-ir-ty!
  [st : (&mut OptRangeState)]
  [dst : i64]
  [ty : ir.CompilerIrType]) : unit
  (opt-range-prescan-set-ir-int-meta! st dst ty)
  (when
    (cond
      [(or (= ty.bits 25) (= ty.bits 27) (= ty.bits 29)) true]
      [(ir.ir-type-primitive? ty) false]
      [else
        (opt-range-descriptor-handle-type? st.type-segment-bases (& (ir-ty ty)))])
    (opt-range-flag-set! st dst 1)))

(define (opt-range-prescan-set-int-meta!
  [st : (&mut OptRangeState)]
  [dst : i64]
  [ty : (& ast.AstType)]) : unit
  (opt-range-prescan-set-ir-int-meta! st dst (ir.ir-type-pack-primitive-ref ty)))

(define (opt-range-prescan-def-ty!
  [st : (&mut OptRangeState)]
  [dst : i64]
  [kind : i64]
  [ty : (& ast.AstType)]
  [set-width? : bool]) : unit
  (when (> kind 0) (opt-rm-set! st dst 8 15 kind))
  (when set-width? (opt-range-prescan-set-int-meta! st dst ty))
  (when
    (opt-range-descriptor-handle-type? st.type-segment-bases ty)
    (opt-range-flag-set! st dst 1)))

(define (opt-range-prescan!
  [st : (&mut OptRangeState)]
  [params : (& ir.CompilerIrParamSeq)]
  [cfg : (& (OptRangeCfg b c g))]) : unit
  (let
    [pcount : i64 (ir.compiler-ir-param-seq-count params)]
    (for [pi (iterator.range 0 pcount)]
      (match (ir.compiler-ir-param-seq-borrow params pi)
        [(Param _ ty var)
          (when
            (and (>= var 0) (< var st.frame))
            (let
              [dc : i64 (opt-rm-bits (& (deref st)) var 20 3)]
              (when (< dc 2) (opt-rm-set! st var 20 3 (+ dc 1))))
            (opt-range-prescan-def-ty! st var 0 (& ty) true)
            (set! (array-ref st.vals var) (opt-range-range-for-type (& ty))))])))
  (for [bid (iterator.range 0 st.block-count)]
    (when
      (array-ref cfg.reachable bid)
      (match (& (array-ref cfg.block-dense bid))
        [(Block _ instrs)
          (let
            [n : i64 (ir.compiler-ir-instr-seq-count instrs)]
            (for [pos (iterator.range 0 n)]
              (let
                [dst : i64
                  (ir.compiler-ir-instr-dst
                    (ir.compiler-ir-instr-seq-borrow instrs pos))]
                (when
                  (and (>= dst 0) (< dst st.frame))
                  (let
                    [dc : i64 (opt-rm-bits (& (deref st)) dst 20 3)]
                    (when (< dc 2) (opt-rm-set! st dst 20 3 (+ dc 1))))
                  (set! (array-ref st.meta dst).def-block (cast bid : i32))
                  (set! (array-ref st.meta dst).def-pos (cast pos : i32))
                  (match (ir.compiler-ir-instr-seq-borrow instrs pos)
                    [(Mov _ src ty)
                      (opt-range-prescan-def-ty! st dst 1 (& ty) true)
                      (match (& src)
                        [(Var sv)
                          (set!
                            (array-ref st.meta dst).copy-src-plus1
                            (cast (+ sv 1) : i32))]
                        [_ unit])]
                    [(BinOp _ op _ rhs ty)
                      (opt-rm-set! st dst 8 15 2)
                      (if (ir.compiler-ir-binop-compare? (& op))
                        (begin
                          (opt-rm-set! st dst 12 255 1)
                          (opt-range-flag-set! st dst 64))
                        (opt-range-prescan-set-ir-int-meta! st dst ty))
                      (when
                        (ir.compiler-ir-binop-shift? (& op))
                        (match (& rhs)
                          [(Var rv) (opt-range-flag-set! st rv 4)]
                          [_ unit]))]
                    [(UnOp _ op _ ty)
                      (opt-rm-set! st dst 8 15 3)
                      (match (& op)
                        [(Not)
                          (opt-rm-set! st dst 12 255 1)
                          (opt-range-flag-set! st dst 64)]
                        [_ (opt-range-prescan-set-int-meta! st dst (& ty))])]
                    [(Cast _ src from-ty to-ty)
                      (opt-rm-set! st dst 8 15 4)
                      (let
                        [tw : i64 (opt-range-ir-int-width to-ty)]
                        (opt-range-prescan-set-ir-int-meta! st dst to-ty)
                        (when
                          (and
                            (= (opt-range-ir-int-width from-ty) 64)
                            (= tw 64))
                          (match (& src)
                            [(Var sv)
                              (set!
                                (array-ref st.meta dst).copy-src-plus1
                                (cast (+ sv 1) : i32))]
                            [_ unit])))]
                    [(Phi _ _ ty)
                      (opt-range-prescan-def-ty! st dst 5 (& ty) true)]
                    [(Word _ _ _ ty)
                      (opt-range-prescan-def-ty! st dst 6 (& ty) true)]
                    [(Select payload)
                      (opt-rm-set! st dst 8 15 7)
                      (opt-range-prescan-set-int-meta! st dst (& payload.ty))]
                    [(Load _ _ ty)
                      (opt-range-prescan-def-ty! st dst 8 (& ty) true)]
                    [(Gep _ _ _ _) (opt-rm-set! st dst 8 15 9)]
                    [(Pack _ _ ty)
                      (opt-range-prescan-def-ty! st dst 0 (& ty) false)]
                    [(Call _ _ _ ty) (opt-range-prescan-def-ir-ty! st dst ty)]
                    [(CallIndirect payload)
                      (opt-range-prescan-def-ty! st dst 0 (& payload.ty) true)]
                    [_ unit])))))])))
  ;; Invalidate metadata for any multi-def variable.
  (for [v (iterator.range 0 st.frame)]
    (when
      (> (opt-rm-bits st v 20 3) 1)
      (let
        [p : i64 (cast (array-ref st.meta v).packed : i64)]
        (set!
          (array-ref st.meta v).packed
          (cast (bit-or (bit-and p (shl 3 20)) (bit-and p 28)) : u32))
        (set! (array-ref st.meta v).copy-src-plus1 (cast 0 : i32)))))
  ;; Drop copy-src edges across mismatched integer widths or narrow signedness
  ;; so narrow Movs never alias a wider source's range or refine it backward.
  (for [v (iterator.range 0 st.frame)]
    (let
      [sv : i64 (- (cast (array-ref st.meta v).copy-src-plus1 : i64) 1)]
      (when
        (>= sv 0)
        (let
          [vw : i64 (opt-rm-bits st v 12 255)]
          [sw : i64
            (if (< sv st.frame)
              (opt-rm-bits st sv 12 255)
              0)]
          [ok? : bool
            (and
              (< sv st.frame)
              (= vw sw)
              (or
                (= vw 0)
                (= vw 64)
                (and
                  (= (opt-range-flag? st v 32) (opt-range-flag? st sv 32))
                  (= (opt-range-flag? st v 64) (opt-range-flag? st sv 64)))))]
          (unless
            ok?
            (set! (array-ref st.meta v).copy-src-plus1 (cast 0 : i32)))))))
  ;; Second pass: mark descriptor length-slot GEPs via def-block/def-pos.
  (for [v (iterator.range 0 st.frame)]
    (when
      (= (opt-rm-kind st v) 9)
      (match (& (array-ref cfg.block-dense (opt-rm-blk st v)))
        [(Block _ instrs)
          (match (ir.compiler-ir-instr-seq-borrow instrs (opt-rm-pos st v))
            [(Gep dst base offset elem-ty)
              (match (& base)
                [(Var bv)
                  (when
                    (and
                      (opt-range-flag? st (opt-range-resolve-copy st bv) 1)
                      (match (& offset)
                        [(I64 k)
                          (or
                            (and
                              (= k 1)
                              (or (<= elem-ty.bits 1) (= elem-ty.bits 9)))
                            (and
                              (= k 8)
                              (or (= elem-ty.bits 7) (= elem-ty.bits 15))))]
                        [_ false]))
                    (opt-range-flag-set! st dst 2))]
                [_ unit])]
            [_ unit])]))))

;; --- Public entry point ------------------------------------------------------
(define (opt-range-cvp-blocks
  [type-segment-bases : i64]
  [params : (& ir.CompilerIrParamSeq)]
  [frame : i64]
  [entry-id : i64]
  [block-count : i64]
  [block-labels : (& c (__tl_dyn-array i64))]
  [block-id-map : (& c (__tl_dyn-array i64))]
  [reachable : (& c (__tl_dyn-array bool))]
  [rpo-num : (& c (__tl_dyn-array i32))]
  [tin : (& c (__tl_dyn-array i32))]
  [tout : (& c (__tl_dyn-array i32))]
  [dom-child-off : (__tl_dyn-array i32)]
  [dom-child-ids : (__tl_dyn-array i32)]
  [pred-off : (& c (__tl_dyn-array i32))]
  [pred-edges : (& c (__tl_dyn-array i32))]
  [nonneg-globals : (OptRangeNonneg g)]
  [scratch-handle : i64]
  [divides-only? : bool]
  [blocks : ir.CompilerIrBlockList]) : OptRangeResult
  (when
    (or
      (<= frame 0)
      (<= block-count 0)
      (< entry-id 0)
      (>= entry-id block-count)
      (not (array-ref reachable entry-id)))
    (return (Result blocks frame)))
  (when
    (= scratch-handle 0)
    (let
      [scratch : arena.Arena (arena.make)]
      [res : OptRangeResult
        (opt-range-cvp-blocks
          type-segment-bases
          params
          frame
          entry-id
          block-count
          block-labels
          block-id-map
          reachable
          rpo-num
          tin
          tout
          dom-child-off
          dom-child-ids
          pred-off
          pred-edges
          nonneg-globals
          (arena.raw-handle scratch)
          divides-only?
          blocks)]
      (arena.destroy-safe! scratch)
      (return res)))
  (let
    [cfg-view
      (OptRangeCfg
        (ir.compiler-ir-block-list-view (& blocks))
        block-labels
        block-id-map
        reachable
        rpo-num
        tin
        tout
        pred-off
        pred-edges
        nonneg-globals
        divides-only?)]
    [cfg (& cfg-view)]
    [outer : arena.Arena
      (unsafe
        (arena.from-raw-handle (arena.raw-handle (arena.current))))]
    [out-plans : (__tl_dyn-array OptRangeBlockPlan)
      (let
        [plans : (__tl_dyn-array OptRangeBlockPlan)
          (__tl_make-array OptRangeBlockPlan block-count)]
        (for [bid (iterator.range 0 block-count)]
          (set! (array-ref plans bid) (OptRangeBlockPlan.Keep)))
        plans)]
    [out-frame : i64 frame]
    [any-changed : bool
      (in-arena
        (unsafe
          (arena.from-raw-handle scratch-handle))
        (let
          [scratch-mark : i64 (arena.tl_region_mark)]
          [vals-arr : (__tl_dyn-array OptRangeVal)
            (unsafe
              (__tl_make-array-uninit OptRangeVal frame))]
          [meta-arr : (__tl_dyn-array OptRangeVarMeta)
            (__tl_make-array OptRangeVarMeta frame)]
          [top-v : OptRangeVal (opt-range-top)]
          [_init-vars : unit
            (for [v (iterator.range 0 frame)]
              (set! (array-ref vals-arr v) (opt-range-val-copy (& top-v))))]
          [st : OptRangeState
            (OptRangeState
              outer
              type-segment-bases
              frame
              block-count
              vals-arr
              meta-arr
              (unsafe
                (__tl_make-array-uninit OptRangeTrailEntry 64))
              0
              64
              (unsafe
                (__tl_make-array-uninit OptRangeRelFact 32))
              0
              32
              (opt-range-bool-arr block-count)
              dom-child-off
              dom-child-ids
              out-plans
              false
              frame
              (__tl_make-array i32 0)
              0
              (__tl_make-array i64 0)
              0
              (__tl_make-array i32 0))]
          (opt-range-prescan! (&mut st) params cfg)
          (opt-range-sort-dom-children! (&mut st) rpo-num)
          (opt-range-dfs! (&mut st) cfg entry-id)
          (set! out-plans st.out-plans)
          (set! out-frame st.next-var)
          (let
            [changed : bool st.any-changed]
            (unsafe
              ;; lint-allow: raw-arena-op -- rewind transient range scratch after DFS; all outputs live in outer arena.
              (arena.tl_region_reset scratch-mark))
            changed)))]
    (if (not any-changed)
      (Result blocks frame)
      (match blocks
        [(Array bseq)
          (let
            [nblocks : i64 (ir.compiler-ir-block-seq-count (& bseq))]
            [out : ir.CompilerIrBlockBuilder
              (ir.compiler-ir-block-builder-with-capacity nblocks)]
            (for [i (iterator.range 0 nblocks)]
              (match (ir.compiler-ir-block-seq-take! (&mut bseq) i)
                [(Block lbl instrs)
                  (let
                    [bid : i64
                      (ir.compiler-ir-label-id-find
                        block-id-map
                        block-labels
                        lbl)]
                    [block : ir.CompilerIrBlock
                      (if (and (>= bid 0) (< bid block-count))
                        (match (replace!
                          (array-ref out-plans bid)
                          (OptRangeBlockPlan.Keep))
                          [(OptRangeBlockPlan.Rewrite actions)
                            (let
                              [n : i64 instrs.len]
                              [ibuilder : ir.CompilerIrInstrBuilder
                                (ir.compiler-ir-instr-builder-with-capacity n)]
                              (for [pos (iterator.range 0 n)]
                                (let
                                  [act : i64 (array-ref actions (* 2 pos))]
                                  (unless
                                    (= act 1)
                                    (let
                                      [instr
                                        (ir.compiler-ir-instr-seq-take!
                                          (&mut instrs)
                                          pos)]
                                      (cond
                                        [(= act 14)
                                          (opt-range-push-masked-shift!
                                            (&mut ibuilder)
                                            (array-ref actions (+ (* 2 pos) 1))
                                            instr)]
                                        [(= act 0)
                                          (ir.compiler-ir-instr-builder-push!
                                            (&mut ibuilder)
                                            instr)]
                                        [else
                                          (ir.compiler-ir-instr-builder-push!
                                            (&mut ibuilder)
                                            (opt-range-rewrite-instr act instr))])))))
                              (ir.CompilerIrBlock.Block
                                lbl
                                (ir.compiler-ir-instr-builder-to-seq ibuilder)))]
                          [(OptRangeBlockPlan.Keep)
                            (ir.CompilerIrBlock.Block lbl instrs)])
                        (ir.CompilerIrBlock.Block lbl instrs))]
                    (ir.compiler-ir-block-builder-push! (&mut out) block))]))
            (Result (ir.compiler-ir-block-builder-to-list out) out-frame))]))))