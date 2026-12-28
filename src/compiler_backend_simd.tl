;; compiler_backend_simd.tl - The SIMD mode of a function and its vector plans.
(import compiler_backend_operands as be_operand)
(import compiler_backend_state as be_state)
(import stdlib.iterator)
(import compiler_ir_types)
(import compiler_ast_types)

;; The SIMD mode of a vector helper of `backend`, or `mode` for a scalar one.
(define (compiler-backend-spmd-mode
  [backend : (& compiler_ir_types.CompilerIrSpmdBackend)]
  [mode : be_state.CompilerBackendMode])
  (:cold) : be_state.CompilerBackendMode
  (match backend
    [(Scalar) mode]
    [(Sse2) (Sse2)]
    [(Avx2) (Avx2)]
    [(Avx512) (Avx512)]))

(define (compiler-backend-mode-holds-lanes?
  [mode : (& be_state.CompilerBackendMode)]
  [lanes : i64])
  (:cold) : bool
  (match mode
    [(Scalar) false]
    [(Sse2) (<= lanes 16)]
    [(Avx2) (and (>= lanes 4) (<= lanes 32))]
    [(Avx512) (>= lanes 8)]))

;; The SIMD mode of the function with `abi` and `blocks` in a build for `mode`.
;; Lowering gives a `defdispatch` variant, the helpers it calls and the closures
;; in it the variant's mode, which need not be the build's. An SPMD helper and
;; its callers pass vectors, so they go by the helper's ABI. Lowering fills whole
;; registers, so lanes with a size tell the mode as well. Masks and `bool` lanes
;; fit several modes; as they cross no call, any that holds them is right: the
;; build's, or else the narrowest, which every CPU that runs the code has. A
;; function without vectors follows the build.
(define (compiler-backend-function-mode
  [mode : be_state.CompilerBackendMode]
  [abi : (& compiler_ir_types.CompilerIrFunctionAbi)]
  [blocks : (& compiler_ir_types.CompilerIrBlockList)])
  (:cold) : be_state.CompilerBackendMode
  (match abi
    [(SpmdPrivate p)
      (match (deref p).backend
        [(Scalar) unit]
        [_ (return (compiler-backend-spmd-mode (& (deref p).backend) mode))])]
    [_ unit])
  (match blocks
    [(Array block-seq)
      (let
        [mask-lanes : i64 0]
        (for [bi (iterator.range 0 block-seq.len)]
          (match (& (array-ref block-seq.slots bi))
            [(Block _ instrs)
              (for [ii (iterator.range 0 instrs.len)]
                (let
                  [instr (& (array-ref instrs.slots ii))]
                  [gang (compiler_ir_types.compiler-ir-instr-gang instr)]
                  (match instr
                    [(SpmdCall p)
                      (match p.backend
                        [(Scalar) unit]
                        [_
                          (return
                            (compiler-backend-spmd-mode (& p.backend) mode))])]
                    [_ unit])
                  (match (* gang.lanes gang.bytes)
                    [16 (return (Sse2))]
                    [32 (return (Avx2))]
                    [64 (return (Avx512))]
                    [_ unit])
                  (when (> gang.lanes mask-lanes) (set! mask-lanes gang.lanes))))]))
        (cond
          [(= mask-lanes 0) mode]
          [(compiler-backend-mode-holds-lanes? (& mode) mask-lanes) mode]
          [(<= mask-lanes 16) (Sse2)]
          [(= mask-lanes 32) (Avx2)]
          [else (Avx512)]))]))

(define (compiler-backend-copy-int-ast-type
  [ty : (& ty compiler_ast_types.AstType)]) : compiler_ast_types.AstType
  (match ty
    [(I8) (I8)]
    [(U8) (U8)]
    [(I16) (I16)]
    [(U16) (U16)]
    [(I32) (I32)]
    [(U32) (U32)]
    [(I64) (I64)]
    [(U64) (U64)]
    [_ (I64)]))

(defenum CompilerBackendSelectFactorResult
  (SelectFactorResult i64 compiler_ir_types.CompilerIrBlockList))

(define (compiler-backend-simd-int-type-tag
  [ty : (& ty compiler_ast_types.AstType)]) : i64
  (match ty
    [(I8) 1]
    [(U8) 2]
    [(I16) 3]
    [(U16) 4]
    [(I32) 5]
    [(U32) 6]
    [(I64) 7]
    [(U64) 8]
    [_ 0]))

(define (compiler-backend-simd-ir-value-copy
  [value : (& value compiler_ir_types.CompilerIrValue)]) : compiler_ir_types.CompilerIrValue
  (match value
    [(Var id) (Var id)]
    [(I64 n) (I64 n)]
    [(F64 bits) (F64 bits)]
    [(Bool b) (Bool b)]
    [(Char c) (Char c)]
    [(Unit) Unit]
    [_ Unit]))

(define (compiler-backend-simd-ir-value-eq?
  [a : (& a compiler_ir_types.CompilerIrValue)]
  [b : (& b compiler_ir_types.CompilerIrValue)]) : bool
  (match a
    [(Var aid)
      (match b
        [(Var bid) (= aid bid)]
        [_ false])]
    [(I64 av)
      (match b
        [(I64 bv) (= av bv)]
        [_ false])]
    [_ false]))

(define (compiler-backend-simd-select-factor-has-candidate?
  [blocks : (& blocks compiler_ir_types.CompilerIrBlockList)]) : bool
  (match blocks
    [(Array seq)
      (let
        [bcount : i64 (compiler_ir_types.compiler-ir-block-seq-count seq)]
        [b : i64 0]
        [found : bool false]
        (while (and (< b bcount) (not found))
          (match (compiler_ir_types.compiler-ir-block-seq-borrow seq b)
            [(Block _ instrs)
              (let
                [i : i64 0]
                [icount : i64 instrs.len]
                (while (and (< i icount) (not found))
                  (match (compiler_ir_types.compiler-ir-instr-seq-borrow
                    instrs
                    i)
                    [(Select sp)
                      (when
                        (> (compiler-backend-simd-int-type-tag (& sp.ty)) 0)
                        (set! found true))]
                    [_ unit])
                  (set! i (+ i 1))))])
          (set! b (+ b 1)))
        found)]))

(define (compiler-backend-simd-op-add-sub-code
  [op : (& op compiler_ir_types.CompilerIrBinOp)]) : i64
  (match op
    [(Add) 1]
    [(Sub) 2]
    [_ 0]))

;; The select-factor pass's per-var facts, one row of nine per var:
;; 0 defs, 1 uses (the backend's shared operand walk), 2 splat-ok, 3 splat-is-const, 4 splat-val (constant or
;; source var), 5 splat-lanes, 6 splat-ty-tag, 7 neg-splat-var,
;; 8 neg-scalar-var (-1 until allocated).
(define (compiler-backend-simd-select-factor-fact
  [facts : (& facts (__tl_dyn-array i64))]
  [var : i64]
  [field : i64]) : i64
  (array-ref facts (+ (* var 9) field)))

(define (compiler-backend-simd-select-factor-var?
  [facts : (& facts (__tl_dyn-array i64))]
  [var : i64]) : bool
  (and (>= var 0) (< var (/ (array-length facts) 9))))

;; VAR has one def and one use, so the factor pass may drop it.
(define (compiler-backend-simd-select-factor-single?
  [facts : (& facts (__tl_dyn-array i64))]
  [var : i64]) : bool
  (and
    (compiler-backend-simd-select-factor-var? facts var)
    (= (compiler-backend-simd-select-factor-fact facts var 0) 1)
    (= (compiler-backend-simd-select-factor-fact facts var 1) 1)))

(define (compiler-backend-simd-int-tag-type [tag : i64]) : compiler_ast_types.AstType
  (cond
    [(= tag 1) (I8)]
    [(= tag 2) (U8)]
    [(= tag 3) (I16)]
    [(= tag 4) (U16)]
    [(= tag 5) (I32)]
    [(= tag 6) (U32)]
    [(= tag 8) (U64)]
    [else (I64)]))

;; Pass 1 of the select-factor pass for one instruction: def counts and
;; single-def integer Splats.
(define (compiler-backend-simd-select-factor-scan-instr!
  [facts : (&mut facts (__tl_dyn-array i64))]
  [instrs : (& instrs compiler_ir_types.CompilerIrInstrSeq)]
  [i : i64]) : unit
  (let
    [vars : i64 (/ (array-length facts) 9)]
    [instr (compiler_ir_types.compiler-ir-instr-seq-borrow instrs i)]
    [dst : i64 (compiler_ir_types.compiler-ir-instr-dst instr)]
    (when
      (and (>= dst 0) (< dst vars))
      (set! (array-ref facts (* dst 9)) (+ (array-ref facts (* dst 9)) 1)))
    (match instr
      [(Splat sdst svalue slanes sty)
        (let
          [ttag : i64 (compiler-backend-simd-int-type-tag (& sty))]
          [val : i64
            (match (& svalue)
              [(I64 c) c]
              [(Var vid) vid]
              [_ -1])]
          [is-const : i64
            (match (& svalue)
              [(I64 _) 1]
              [_ 0])]
          (when
            (and
              (> ttag 0)
              (>= sdst 0)
              (< sdst vars)
              (or (= is-const 1) (and (>= val 0) (< val vars))))
            (set! (array-ref facts (+ (* sdst 9) 2)) 1)
            (set! (array-ref facts (+ (* sdst 9) 3)) is-const)
            (set! (array-ref facts (+ (* sdst 9) 4)) val)
            (set! (array-ref facts (+ (* sdst 9) 5)) slanes)
            (set! (array-ref facts (+ (* sdst 9) 6)) ttag)))]
      [_ unit])))

;; True when `var` is a single-def Splat whose negation can stand for it in a
;; factored `lanes`-wide select of integer type tag `tag`.
(define (compiler-backend-simd-select-factor-neg-splat?
  [facts : (& facts (__tl_dyn-array i64))]
  [var : i64]
  [lanes : i64]
  [tag : i64]) : bool
  (and
    (compiler-backend-simd-select-factor-var? facts var)
    (= (compiler-backend-simd-select-factor-fact facts var 0) 1)
    (= (compiler-backend-simd-select-factor-fact facts var 2) 1)
    (= (compiler-backend-simd-select-factor-fact facts var 5) lanes)
    (= (compiler-backend-simd-select-factor-fact facts var 6) tag)))

;; How `select(m, tl t-op tr, fl f-op fr)` factors, as kind * 4 + t-side * 2
;; + f-side (0 when it does not): kind 1 Add, 2 Sub, 3 Add with negated fr,
;; 4 Add with negated tr; a side names the operand (0 left, 1 right) shared
;; as the common `x`.
(define (compiler-backend-simd-select-factor-kind
  [facts : (& facts (__tl_dyn-array i64))]
  [t-op : i64]
  [f-op : i64]
  [tl : (& tl compiler_ir_types.CompilerIrValue)]
  [tr : (& tr compiler_ir_types.CompilerIrValue)]
  [fl : (& fl compiler_ir_types.CompilerIrValue)]
  [fr : (& fr compiler_ir_types.CompilerIrValue)]
  [lanes : i64]
  [tag : i64]) : i64
  (cond
    [(and (= t-op 1) (= f-op 1))
      (cond
        [(compiler-backend-simd-ir-value-eq? tl fl) 4]
        [(compiler-backend-simd-ir-value-eq? tl fr) 5]
        [(compiler-backend-simd-ir-value-eq? tr fl) 6]
        [(compiler-backend-simd-ir-value-eq? tr fr) 7]
        [else 0])]
    [(and (= t-op 2) (= f-op 2))
      (if (compiler-backend-simd-ir-value-eq? tl fl)
        8
        0)]
    [(and (= t-op 1) (= f-op 2))
      (cond
        [(not
            (compiler-backend-simd-select-factor-neg-splat?
              facts
              (compiler-backend-avx2-sign-bit-var-id fr)
              lanes
              tag))
          0]
        [(compiler-backend-simd-ir-value-eq? tl fl) 12]
        [(compiler-backend-simd-ir-value-eq? tr fl) 14]
        [else 0])]
    [(and (= t-op 2) (= f-op 1))
      (cond
        [(not
            (compiler-backend-simd-select-factor-neg-splat?
              facts
              (compiler-backend-avx2-sign-bit-var-id tr)
              lanes
              tag))
          0]
        [(compiler-backend-simd-ir-value-eq? tl fl) 16]
        [(compiler-backend-simd-ir-value-eq? tl fr) 17]
        [else 0])]
    [else 0]))

;; The negated-splat var shared by every factored select of `neg-id`,
;; allocated from `next-var` on first use. Returns the next free var.
(define (compiler-backend-simd-select-factor-neg-var!
  [facts : (&mut facts (__tl_dyn-array i64))]
  [neg-id : i64]
  [next-var : i64]) : i64
  (if (>= (array-ref facts (+ (* neg-id 9) 7)) 0)
    next-var
    (if (= (array-ref facts (+ (* neg-id 9) 3)) 0)
      (begin
        (set! (array-ref facts (+ (* neg-id 9) 8)) next-var)
        (set! (array-ref facts (+ (* neg-id 9) 7)) (+ next-var 1))
        (+ next-var 2))
      (begin
        (set! (array-ref facts (+ (* neg-id 9) 7)) next-var)
        (+ next-var 1)))))

;; Emit the factored `d1 = select(m, sel-t, sel-f); ds = common op d1` for
;; factor code `code` (see compiler-backend-simd-select-factor-kind). Returns
;; the next free var.
(define (compiler-backend-simd-select-factor-emit!
  [facts : (&mut facts (__tl_dyn-array i64))]
  [builder : (&mut builder compiler_ir_types.CompilerIrInstrBuilder)]
  [code : i64]
  [tl : compiler_ir_types.CompilerIrValue]
  [tr : compiler_ir_types.CompilerIrValue]
  [fl : compiler_ir_types.CompilerIrValue]
  [fr : compiler_ir_types.CompilerIrValue]
  [d1 : i64]
  [ds : i64]
  [mask : compiler_ir_types.CompilerIrValue]
  [lanes : i64]
  [ty : (& ty compiler_ast_types.AstType)]
  [next-var : i64]) : i64
  (let
    [kind : i64 (/ code 4)]
    [t-side : i64 (bit-and (/ code 2) 1)]
    [f-side : i64 (bit-and code 1)]
    [neg-id : i64
      (cond
        [(= kind 3) (compiler-backend-avx2-sign-bit-var-id (& fr))]
        [(= kind 4) (compiler-backend-avx2-sign-bit-var-id (& tr))]
        [else -1])]
    [after : i64
      (if (>= neg-id 0)
        (compiler-backend-simd-select-factor-neg-var! facts neg-id next-var)
        next-var)]
    [common : compiler_ir_types.CompilerIrValue
      (compiler-backend-simd-ir-value-copy
        (if (= t-side 1)
          (& tr)
          (& tl)))]
    [sel-t : compiler_ir_types.CompilerIrValue
      (cond
        [(= kind 4) (Var (array-ref facts (+ (* neg-id 9) 7)))]
        [(= t-side 1) (compiler-backend-simd-ir-value-copy (& tl))]
        [else (compiler-backend-simd-ir-value-copy (& tr))])]
    [sel-f : compiler_ir_types.CompilerIrValue
      (cond
        [(= kind 3) (Var (array-ref facts (+ (* neg-id 9) 7)))]
        [(= f-side 1) (compiler-backend-simd-ir-value-copy (& fl))]
        [else (compiler-backend-simd-ir-value-copy (& fr))])]
    (compiler_ir_types.compiler-ir-instr-builder-push!
      builder
      (Select
        (box
          (compiler_ir_types.CompilerIrInstrSelectPayload
            d1
            mask
            sel-t
            sel-f
            lanes
            (compiler-backend-copy-int-ast-type ty)))))
    (compiler_ir_types.compiler-ir-instr-builder-push!
      builder
      (VectorBinOp
        (box
          (compiler_ir_types.CompilerIrInstrVectorBinOpPayload
            ds
            (if (= kind 2)
              (Sub)
              (Add))
            common
            (Var d1)
            lanes
            (compiler-backend-copy-int-ast-type ty)))))
    after))

;; Pass 2 of the select-factor pass at instruction `i`: when an adjacent
;; (VectorBinOp, VectorBinOp, Select) triple there factors, push its rewrite
;; and return the next free var; otherwise return -1 and push nothing.
(define (compiler-backend-simd-select-factor-try!
  [facts : (&mut facts (__tl_dyn-array i64))]
  [builder : (&mut builder compiler_ir_types.CompilerIrInstrBuilder)]
  [instrs : (& instrs compiler_ir_types.CompilerIrInstrSeq)]
  [i : i64]
  [next-var : i64]) : i64
  (if (> (+ i 2) (- instrs.len 1))
    -1
    (match (compiler_ir_types.compiler-ir-instr-seq-borrow instrs i)
      [(VectorBinOp p1)
        (match (compiler_ir_types.compiler-ir-instr-seq-borrow instrs (+ i 1))
          [(VectorBinOp p2)
            (match (compiler_ir_types.compiler-ir-instr-seq-borrow
              instrs
              (+ i 2))
              [(Select sp)
                (let
                  [d1 : i64 p1.dst]
                  [d2 : i64 p2.dst]
                  [tag : i64 (compiler-backend-simd-int-type-tag (& p1.ty))]
                  [tl-id : i64
                    (compiler-backend-avx2-sign-bit-var-id (& sp.on-true))]
                  [fl-id : i64
                    (compiler-backend-avx2-sign-bit-var-id (& sp.on-false))]
                  [direct? : bool (and (= tl-id d1) (= fl-id d2))]
                  [tp
                    (if direct?
                      p1
                      p2)]
                  [fp
                    (if direct?
                      p2
                      p1)]
                  [t-op : i64 (compiler-backend-simd-op-add-sub-code (& tp.op))]
                  [f-op : i64 (compiler-backend-simd-op-add-sub-code (& fp.op))]
                  [code : i64
                    (if (and
                      (> t-op 0)
                      (> f-op 0)
                      (> tag 0)
                      (= tag (compiler-backend-simd-int-type-tag (& p2.ty)))
                      (= tag (compiler-backend-simd-int-type-tag (& sp.ty)))
                      (= p1.lanes p2.lanes)
                      (= p1.lanes sp.lanes)
                      (!= d1 d2)
                      (!= sp.dst d1)
                      (!= sp.dst d2)
                      (compiler-backend-simd-select-factor-single? (& facts) d1)
                      (compiler-backend-simd-select-factor-single? (& facts) d2)
                      (or direct? (and (= tl-id d2) (= fl-id d1))))
                      (compiler-backend-simd-select-factor-kind
                        (& facts)
                        t-op
                        f-op
                        (& tp.lhs)
                        (& tp.rhs)
                        (& fp.lhs)
                        (& fp.rhs)
                        sp.lanes
                        tag)
                      0)]
                  (if (= code 0)
                    -1
                    (compiler-backend-simd-select-factor-emit!
                      facts
                      builder
                      code
                      (compiler-backend-simd-ir-value-copy (& tp.lhs))
                      (compiler-backend-simd-ir-value-copy (& tp.rhs))
                      (compiler-backend-simd-ir-value-copy (& fp.lhs))
                      (compiler-backend-simd-ir-value-copy (& fp.rhs))
                      d1
                      sp.dst
                      (compiler-backend-simd-ir-value-copy (& sp.mask))
                      sp.lanes
                      (& sp.ty)
                      next-var)))]
              [_ -1])]
          [_ -1])]
      [_ -1])))

;; Pass 3 of the select-factor pass for one instruction: copy it, and splice a
;; negated splat allocated for it right after it.
(define (compiler-backend-simd-select-factor-splice-instr!
  [facts : (& facts (__tl_dyn-array i64))]
  [builder : (&mut builder compiler_ir_types.CompilerIrInstrBuilder)]
  [instrs : (&mut instrs compiler_ir_types.CompilerIrInstrSeq)]
  [i : i64]) : unit
  (let
    [sdst : i64
      (match (compiler_ir_types.compiler-ir-instr-seq-borrow instrs i)
        [(Splat sdst _ _ _) sdst]
        [_ -1])]
    (compiler_ir_types.compiler-ir-instr-builder-push!
      builder
      (compiler_ir_types.compiler-ir-instr-seq-take! instrs i))
    (when
      (and
        (compiler-backend-simd-select-factor-var? facts sdst)
        (>= (compiler-backend-simd-select-factor-fact facts sdst 7) 0))
      (let
        [ns-var : i64 (compiler-backend-simd-select-factor-fact facts sdst 7)]
        [slanes : i64 (compiler-backend-simd-select-factor-fact facts sdst 5)]
        [val : i64 (compiler-backend-simd-select-factor-fact facts sdst 4)]
        [ttag : i64 (compiler-backend-simd-select-factor-fact facts sdst 6)]
        (if (= (compiler-backend-simd-select-factor-fact facts sdst 3) 1)
          (compiler_ir_types.compiler-ir-instr-builder-push!
            builder
            (Splat
              ns-var
              (I64 (- 0 val))
              slanes
              (compiler-backend-simd-int-tag-type ttag)))
          (let
            [nsc-var : i64
              (compiler-backend-simd-select-factor-fact facts sdst 8)]
            (compiler_ir_types.compiler-ir-instr-builder-push!
              builder
              (UnOp
                nsc-var
                (Neg)
                (Var val)
                (compiler-backend-simd-int-tag-type ttag)))
            (compiler_ir_types.compiler-ir-instr-builder-push!
              builder
              (Splat
                ns-var
                (Var nsc-var)
                slanes
                (compiler-backend-simd-int-tag-type ttag)))))))))

(define (compiler-backend-simd-select-factor-splice
  [facts : (& facts (__tl_dyn-array i64))]
  [rebuilt-seq : compiler_ir_types.CompilerIrBlockSeq]) : compiler_ir_types.CompilerIrBlockSeq
  (let
    [bcount : i64
      (compiler_ir_types.compiler-ir-block-seq-count (& rebuilt-seq))]
    [final-blocks : (__tl_dyn-array compiler_ir_types.CompilerIrBlock)
      (__tl_make-array compiler_ir_types.CompilerIrBlock 0)]
    (for [b (iterator.range 0 bcount)]
      (match (compiler_ir_types.compiler-ir-block-seq-take!
        (&mut rebuilt-seq)
        b)
        [(Block label instrs)
          (let
            [builder : compiler_ir_types.CompilerIrInstrBuilder
              (compiler_ir_types.compiler-ir-instr-builder-with-capacity
                instrs.len)]
            (for [i (iterator.range 0 instrs.len)]
              (compiler-backend-simd-select-factor-splice-instr!
                facts
                (&mut builder)
                (&mut instrs)
                i))
            (__tl_array-push!
              final-blocks
              (Block
                label
                (compiler_ir_types.compiler-ir-instr-builder-to-seq builder))))]))
    (compiler_ir_types.CompilerIrBlockSeq final-blocks bcount)))

;; Pre-regalloc SIMD algebraic select-add/sub factoring:
;;   select(m, x + a, x + b) -> x + select(m, a, b)
;;   select(m, x - a, x - b) -> x - select(m, a, b)
;;   select(m, x + a, x - b) -> x + select(m, a, -b)  when b is a single-def Splat
;;   select(m, x - a, x + b) -> x + select(m, -a, b)  when a is a single-def Splat
;; Negated splats are inserted right after the original Splat (so preheader
;; splats stay hoisted out of loops) and shared across unrolled copies.
;; `uses` holds the function's use counts; the caller runs this only when
;; vars > 0 and compiler-backend-simd-select-factor-has-candidate? holds.
(define (compiler-backend-simd-select-add-factor-blocks
  [vars : i64]
  [blocks : compiler_ir_types.CompilerIrBlockList]
  [uses : (& uses (__tl_dyn-array i64))]) : CompilerBackendSelectFactorResult
  (match blocks
    [(Array seq)
      (let
        [bcount : i64 (compiler_ir_types.compiler-ir-block-seq-count seq)]
        [facts : (__tl_dyn-array i64) (__tl_make-array i64 (* vars 9))]
        [next-var : i64 vars]
        [rebuilt-blocks : (__tl_dyn-array compiler_ir_types.CompilerIrBlock)
          (__tl_make-array compiler_ir_types.CompilerIrBlock 0)]
        (for [v (iterator.range 0 vars)]
          (when
            (< v (array-length uses))
            (set! (array-ref facts (+ (* v 9) 1)) (array-ref uses v)))
          (set! (array-ref facts (+ (* v 9) 7)) -1)
          (set! (array-ref facts (+ (* v 9) 8)) -1))
        (for [b (iterator.range 0 bcount)]
          (match (compiler_ir_types.compiler-ir-block-seq-borrow seq b)
            [(Block _ instrs)
              (for [i (iterator.range 0 instrs.len)]
                (compiler-backend-simd-select-factor-scan-instr!
                  (&mut facts)
                  instrs
                  i))]))
        (for [b (iterator.range 0 bcount)]
          (match (compiler_ir_types.compiler-ir-block-seq-take! (&mut seq) b)
            [(Block label instrs)
              (let
                [builder : compiler_ir_types.CompilerIrInstrBuilder
                  (compiler_ir_types.compiler-ir-instr-builder-with-capacity
                    instrs.len)]
                [i : i64 0]
                (while (< i instrs.len)
                  (let
                    [after : i64
                      (compiler-backend-simd-select-factor-try!
                        (&mut facts)
                        (&mut builder)
                        (& instrs)
                        i
                        next-var)]
                    (if (>= after 0)
                      (begin
                        (set! next-var after)
                        (set! i (+ i 3)))
                      (begin
                        (compiler_ir_types.compiler-ir-instr-builder-push!
                          (&mut builder)
                          (compiler_ir_types.compiler-ir-instr-seq-take!
                            (&mut instrs)
                            i))
                        (set! i (+ i 1))))))
                (__tl_array-push!
                  rebuilt-blocks
                  (Block
                    label
                    (compiler_ir_types.compiler-ir-instr-builder-to-seq builder))))]))
        (cond
          [(= next-var vars)
            (SelectFactorResult
              next-var
              (Array
                (compiler_ir_types.CompilerIrBlockSeq rebuilt-blocks bcount)))]
          [else
            (SelectFactorResult
              next-var
              (Array
                (compiler-backend-simd-select-factor-splice
                  (& facts)
                  (compiler_ir_types.CompilerIrBlockSeq rebuilt-blocks bcount))))]))]))

(define (compiler-backend-avx2-single-bit-index [value : i64]) : i64
  (if (or (= value 0) (!= (bit-and value (- value 1)) 0))
    -1
    (if (< value 0)
      63
      (let
        [k : i64 0]
        [v : i64 value]
        (while (> v 1)
          (set! v (/ v 2))
          (set! k (+ k 1)))
        k))))

(define (compiler-backend-avx2-sign-bit-int64-ty?
  [ty : (& ty compiler_ast_types.AstType)]) : bool
  (match ty
    [(or (I64) (U64)) true]
    [_ false]))

(define (compiler-backend-avx2-sign-bit-select-ty?
  [ty : (& ty compiler_ast_types.AstType)]) : bool
  (match ty
    [(or (I64) (U64) (F64)) true]
    [_ false]))

;; The sign-bit plan's per-var facts, one row of five per var:
;; 0 defs, 1 has-splat, 2 splat-val, 3 select-only, 4 uses as the mask of a
;; 64-bit 4-lane Select.
(define (compiler-backend-avx2-sign-bit-fact
  [facts : (& facts (__tl_dyn-array i64))]
  [var : i64]
  [field : i64]) : i64
  (array-ref facts (+ (* var 5) field)))

;; A 64-bit Eq/Ne compare with `target-lanes` (4 in AVX2, 2 in SSE2), the only
;; kind the sign-bit plan rewrites.
(define (compiler-backend-avx2-sign-bit-compare?
  [p : (& p compiler_ir_types.CompilerIrInstrVectorComparePayload)]
  [target-lanes : i64]) : bool
  (and
    (= p.lanes target-lanes)
    (compiler-backend-avx2-sign-bit-int64-ty? (& p.ty))
    (match (& p.op)
      [(or (Eq) (Ne)) true]
      [_ false])))

(define (compiler-backend-avx2-sign-bit-single-def?
  [facts : (& facts (__tl_dyn-array i64))]
  [var : i64]) : bool
  (and
    (>= var 0)
    (< var (/ (array-length facts) 5))
    (= (array-ref facts (* var 5)) 1)))

(define (compiler-backend-avx2-sign-bit-single-bit-splat?
  [facts : (& facts (__tl_dyn-array i64))]
  [var : i64]) : bool
  (and
    (compiler-backend-avx2-sign-bit-single-def? facts var)
    (= (compiler-backend-avx2-sign-bit-fact facts var 1) 1)
    (>=
      (compiler-backend-avx2-single-bit-index
        (compiler-backend-avx2-sign-bit-fact facts var 2))
      0)))

;; Pass 1 of the sign-bit plan for one instruction: def counts, single-def
;; `target-lanes`-lane 64-bit constant splats, Eq/Ne compares, and mask uses by
;; 64-bit `target-lanes`-lane Selects.
(define (compiler-backend-avx2-sign-bit-scan-instr!
  [facts : (&mut facts (__tl_dyn-array i64))]
  [instrs : (& instrs compiler_ir_types.CompilerIrInstrSeq)]
  [i : i64]
  [target-lanes : i64]) : unit
  (let
    [var-count : i64 (/ (array-length facts) 5)]
    [instr (compiler_ir_types.compiler-ir-instr-seq-borrow instrs i)]
    [dst : i64 (compiler_ir_types.compiler-ir-instr-dst instr)]
    (when
      (and (>= dst 0) (< dst var-count))
      (set! (array-ref facts (* dst 5)) (+ (array-ref facts (* dst 5)) 1)))
    (match instr
      [(Splat sdst svalue slanes sty)
        (when
          (and
            (= slanes target-lanes)
            (>= sdst 0)
            (< sdst var-count)
            (compiler-backend-avx2-sign-bit-int64-ty? (& sty)))
          (match (& svalue)
            [(I64 c)
              (set! (array-ref facts (+ (* sdst 5) 1)) 1)
              (set! (array-ref facts (+ (* sdst 5) 2)) c)]
            [_ unit]))]
      [(VectorCompare p)
        (when
          (and
            (>= p.dst 0)
            (< p.dst var-count)
            (compiler-backend-avx2-sign-bit-compare? p target-lanes))
          (set! (array-ref facts (+ (* p.dst 5) 3)) 1))]
      [(Select p)
        (let
          [mask-id : i64 (compiler-backend-avx2-sign-bit-var-id (& p.mask))]
          (when
            (and
              (= p.lanes target-lanes)
              (compiler-backend-avx2-sign-bit-select-ty? (& p.ty))
              (>= mask-id 0)
              (< mask-id var-count))
            (set!
              (array-ref facts (+ (* mask-id 5) 4))
              (+ (array-ref facts (+ (* mask-id 5) 4)) 1))))]
      [_ unit])))

(define (compiler-backend-avx2-sign-bit-var-id
  [value : (& value compiler_ir_types.CompilerIrValue)]) : i64
  (match value
    [(Var id) id]
    [_ -1]))

;; The sign-bit table entry for `and-dst = bit_and(lhs, rhs)` followed by
;; `cmp-dst = compare_{eq,ne}(cl, cr)` (cmp-op 1 Eq, 2 Ne), or 0 when the
;; pair does not qualify: polarity * 256 + lhs-is-splat * 64 + k.
(define (compiler-backend-avx2-sign-bit-pair-code
  [facts : (& facts (__tl_dyn-array i64))]
  [use-counts : (& use-counts (__tl_dyn-array i64))]
  [and-dst : i64]
  [lhs-id : i64]
  [rhs-id : i64]
  [cmp-dst : i64]
  [cl-id : i64]
  [cr-id : i64]
  [cmp-op : i64]) : i64
  (let
    [rhs-ok : bool
      (compiler-backend-avx2-sign-bit-single-bit-splat? facts rhs-id)]
    [lhs-ok : bool
      (and
        (not rhs-ok)
        (compiler-backend-avx2-sign-bit-single-bit-splat? facts lhs-id))]
    [other-id : i64
      (if (= cl-id and-dst)
        cr-id
        (if (= cr-id and-dst)
          cl-id
          -1))]
    (if (and
      (compiler-backend-avx2-sign-bit-single-def? facts and-dst)
      (compiler-backend-var-single-use? use-counts and-dst)
      (compiler-backend-avx2-sign-bit-single-def? facts cmp-dst)
      (= (compiler-backend-avx2-sign-bit-fact facts cmp-dst 3) 1)
      (< cmp-dst (array-length use-counts))
      (>= (array-ref use-counts cmp-dst) 1)
      ;; Every use of the compare is the mask of a 64-bit 4-lane Select.
      (=
        (array-ref use-counts cmp-dst)
        (compiler-backend-avx2-sign-bit-fact facts cmp-dst 4))
      (or rhs-ok lhs-ok)
      (compiler-backend-avx2-sign-bit-single-def? facts other-id)
      (= (compiler-backend-avx2-sign-bit-fact facts other-id 1) 1))
      (let
        [bit-const : i64
          (compiler-backend-avx2-sign-bit-fact
            facts
            (if rhs-ok
              rhs-id
              lhs-id)
            2)]
        [cmp-const : i64 (compiler-backend-avx2-sign-bit-fact facts other-id 2)]
        [polarity : i64
          (cond
            [(= cmp-op 1)
              (if (= cmp-const bit-const)
                1
                (if (= cmp-const 0)
                  2
                  0))]
            [(= cmp-op 2)
              (if (= cmp-const 0)
                1
                (if (= cmp-const bit-const)
                  2
                  0))]
            [else 0])]
        (if (> polarity 0)
          (+
            (+
              (* polarity 256)
              (if rhs-ok
                0
                64))
            (compiler-backend-avx2-single-bit-index bit-const))
          0))
      0)))

;; Pass 2 of the sign-bit plan for one block: record each qualifying adjacent
;; 64-bit `target-lanes`-lane (bit_and, compare) pair in `table`; true when one
;; was found.
(define (compiler-backend-avx2-sign-bit-plan-block!
  [table : (&mut table (__tl_dyn-array i64))]
  [facts : (& facts (__tl_dyn-array i64))]
  [use-counts : (& use-counts (__tl_dyn-array i64))]
  [instrs : (& instrs compiler_ir_types.CompilerIrInstrSeq)]
  [target-lanes : i64]) : bool
  (let
    [found : bool false]
    (for [i (iterator.range 0 (- instrs.len 1))]
      (match (compiler_ir_types.compiler-ir-instr-seq-borrow instrs i)
        [(VectorBinOp ap)
          (when
            (and
              (= ap.lanes target-lanes)
              (match (& ap.op)
                [(BitAnd) true]
                [_ false])
              (compiler-backend-avx2-sign-bit-int64-ty? (& ap.ty)))
            (match (compiler_ir_types.compiler-ir-instr-seq-borrow
              instrs
              (+ i 1))
              [(VectorCompare cp)
                (when
                  (and
                    (= cp.lanes target-lanes)
                    (compiler-backend-avx2-sign-bit-int64-ty? (& cp.ty)))
                  (let
                    [code : i64
                      (compiler-backend-avx2-sign-bit-pair-code
                        facts
                        use-counts
                        ap.dst
                        (compiler-backend-avx2-sign-bit-var-id (& ap.lhs))
                        (compiler-backend-avx2-sign-bit-var-id (& ap.rhs))
                        cp.dst
                        (compiler-backend-avx2-sign-bit-var-id (& cp.lhs))
                        (compiler-backend-avx2-sign-bit-var-id (& cp.rhs))
                        (match (& cp.op)
                          [(Eq) 1]
                          [(Ne) 2]
                          [_ 0]))]
                    (when
                      (> code 0)
                      (set! (array-ref table cp.dst) code)
                      (set! found true))))]
              [_ unit]))]
        [_ unit]))
    found))

(define (compiler-backend-var-single-use?
  [counts : (& counts (__tl_dyn-array i64))]
  [var : i64]) : bool
  (if (< var 0)
    false
    (if (>= var (array-length counts))
      false
      (= (array-ref counts var) 1))))

(define (compiler-backend-spmd-symbol-prefix?
  [backend-state : be_state.CompilerBackendState]
  [name : i64]
  [prefix : String]) : bool
  (be_operand.compiler-backend-string-prefix-at?
    (be_state.compiler-backend-symbol-text-state backend-state name)
    prefix
    0))

(define (compiler-backend-spmd-varying-return-function?
  [backend-state : be_state.CompilerBackendState]
  [name : i64]) : bool
  (compiler-backend-spmd-symbol-prefix?
    backend-state
    name
    "__tl_spmd_ret_varying_"))

(define (compiler-backend-spmd-mask-return-function?
  [backend-state : be_state.CompilerBackendState]
  [name : i64]) : bool
  (compiler-backend-spmd-symbol-prefix?
    backend-state
    name
    "__tl_spmd_ret_mask_"))