;; compiler_opt_counted_loop.tl - One description of a counted loop.
;;
;; A counted loop leaves through its only latch, which compares the counter's next
;; value with a limit. `counted-loop` recognises one, and the accessors are the only
;; way to read it, so every loop pass gets the same answer from one place.
;;
;; The description states what the instructions say and nothing more. The step has
;; either sign, any order comparison is reported, and the first trip runs whatever the
;; limit is. A caller must still prove that the limit and the seed read the same value
;; on every trip (`opt-loop-value-fixed?`), that the counter does not wrap, and that
;; the loop is entered as it needs.
(module compiler_opt_counted_loop)

(import compiler_ir_types as ir)
(import compiler_ast_types as ast)
(import stdlib.iterator)

;; Where each var is defined: 0 nowhere, -1 more than once, -2 a parameter, else
;; `(block + 1) << 32 | instruction`, both as positions in the block list.
(defstruct LoopDefs
  (slots (__tl_dyn-array i64) (:opaque)))

(define (loop-defs
  [frame : i64]
  [params : (& ir.CompilerIrParamSeq)]
  [blocks : (& (Slice ir.CompilerIrBlock))]) : LoopDefs
  (let
    [slots : (__tl_dyn-array i64) (__tl_make-array i64 frame)]
    (for [at (iterator.range 0 (ir.compiler-ir-param-seq-count params))]
      (match (ir.compiler-ir-param-seq-borrow params at)
        [(Param _ _ id)
          (when (and (>= id 0) (< id frame)) (set! (array-ref slots id) -2))]))
    (for [block (iterator.range 0 (array-length blocks))]
      (match (& (array-ref blocks block))
        [(Block _ instrs)
          (for [at (iterator.range 0 (ir.compiler-ir-instr-seq-count instrs))]
            (let
              [dst : i64
                (ir.compiler-ir-instr-dst
                  (ir.compiler-ir-instr-seq-borrow instrs at))]
              (when
                (and (>= dst 0) (< dst frame))
                (set!
                  (array-ref slots dst)
                  (if (= (array-ref slots dst) 0)
                    (bit-or (shl (+ block 1) 32) at)
                    -1)))))]))
    (LoopDefs slots)))

;; What every question about one loop reads: the function's blocks, their definitions,
;; and a mark for each block of the loop.
(defstruct LoopBody
  (:lifetimes blocks defs members)
  (blocks (& blocks (Slice ir.CompilerIrBlock)))
  (defs (& defs LoopDefs))
  (members (& members (__tl_dyn-array bool))))

;; The position of the block that holds VAR's only definition; the entry block for a
;; parameter; -1 when the var has no definition or several.
(define (loop-def-block [body : (& (LoopBody blocks defs members))] [var : i64]) : i64
  (if (or (< var 0) (>= var (array-length body.defs.slots)))
    -1
    (let
      [slot : i64 (array-ref body.defs.slots var)]
      (cond [(= slot -2) 0] [(<= slot 0) -1] [else (- (shr slot 32) 1)]))))

;; Whether a block of the loop holds the var's definition, or one of several.
(define (loop-defines? [body : (& (LoopBody blocks defs members))] [var : i64]) : bool
  (let
    [block : i64 (loop-def-block body var)]
    (cond
      [(and (>= block 0) (< block (array-length body.members)))
        (and
          (!= (array-ref body.defs.slots var) -2)
          (array-ref body.members block))]
      [else true])))

(defenum LoopDef
  (:lifetimes blocks)
  (No)
  ;; The block's position and the instruction.
  (Some i64 (& blocks ir.CompilerIrInstr)))

;; VAR's only definition; `No` for a parameter.
(define (loop-def-of [body : (& (LoopBody blocks defs members))] [var : i64]) : (LoopDef
    blocks)
  (let
    [at : i64 (loop-def-block body var)]
    (if (or (< at 0) (= (array-ref body.defs.slots var) -2))
      (No)
      (match (& (array-ref body.blocks at))
        [(Block _ instrs)
          (Some
            at
            (ir.compiler-ir-instr-seq-borrow
              instrs
              (bit-and (array-ref body.defs.slots var) 4294967295)))]))))

;; The loop's own definition of VALUE, `No` for anything defined outside it.
(define (loop-def
  [body : (& (LoopBody blocks defs members))]
  [value : (& value ir.CompilerIrValue)]) : (LoopDef blocks)
  (match value
    [(Var var)
      (if (loop-defines? body var)
        (loop-def-of body var)
        (No))]
    [_ (No)]))

;; VALUE behind the copies and the i64/u64 casts that the loop makes of it. A copy
;; made outside the loop stays: it can be the snapshot of a cell written since.
(define (loop-value
  [body : (& (LoopBody blocks defs members))]
  [value : ir.CompilerIrValue]) : ir.CompilerIrValue
  (let
    [current : ir.CompilerIrValue value]
    (for [_ (iterator.range 0 16)]
      (match (loop-def body (& current))
        [(Some _ instr)
          (match instr
            [(Mov _ source _)
              (match source
                [(or (Var _) (I64 _)) (set! current source)]
                [_ (return current)])]
            [(Cast _ source from to)
              (if (and
                (ir.ir-type-i64-or-u64? from)
                (ir.ir-type-i64-or-u64? to))
                (set! current source)
                (return current))]
            [_ (return current)])]
        [(No) (return current)]))
    current))

(defstruct CountedLoop
  (header i64 (:opaque))
  (latch i64 (:opaque))
  (preheader i64 (:opaque))
  (counter i64 (:opaque))
  (seed ir.CompilerIrValue (:opaque))
  (limit ir.CompilerIrValue (:opaque))
  (step i64 (:opaque))
  (order ir.CompilerIrBinOp (:opaque))
  (order-type ir.CompilerIrType (:opaque)))

(defenum MaybeCountedLoop
  (No)
  (Some CountedLoop))

(define (loop-header [loop : (& loop CountedLoop)]) : i64
  loop.header)

(define (loop-latch [loop : (& loop CountedLoop)]) : i64
  loop.latch)

(define (loop-preheader [loop : (& loop CountedLoop)]) : i64
  loop.preheader)

(define (loop-counter [loop : (& loop CountedLoop)]) : i64
  loop.counter)

(define (loop-seed [loop : (& loop CountedLoop)]) : (& loop ir.CompilerIrValue)
  (& loop.seed))

(define (loop-limit [loop : (& loop CountedLoop)]) : (& loop ir.CompilerIrValue)
  (& loop.limit))

(define (loop-step [loop : (& loop CountedLoop)]) : i64
  loop.step)

;; The loop goes round while `counter + step ORDER limit`, compared as this type. A compare with
;; the limit on its left is not recognised.
(define (loop-order [loop : (& loop CountedLoop)]) : (& loop ir.CompilerIrBinOp)
  (& loop.order))

(define (loop-order-type [loop : (& loop CountedLoop)]) : (&
    loop
    ir.CompilerIrType)
  (& loop.order-type))

;; The order that holds exactly when ORDER does not. Total for integers.
(define (loop-order-negate [order : ir.CompilerIrBinOp]) : ir.CompilerIrBinOp
  (match order
    [(Lt) (Ge)]
    [(Le) (Gt)]
    [(Gt) (Le)]
    [(Ge) (Lt)]
    [_ order]))

;; The two inputs of a loop phi: from the preheader and from the latch.
(defenum LoopPhi
  (No)
  (Some ir.CompilerIrValue ir.CompilerIrValue))

(define (loop-phi
  [inputs : (& inputs ir.CompilerIrPhiInputSeq)]
  [preheader : i64]
  [latch : i64]) : LoopPhi
  (if (!= (ir.compiler-ir-phi-input-seq-count inputs) 2)
    (No)
    (let
      [first (ir.compiler-ir-phi-input-seq-borrow inputs 0)]
      [second (ir.compiler-ir-phi-input-seq-borrow inputs 1)]
      (cond
        [(and (= first.label preheader) (= second.label latch))
          (Some (deref (& first.value)) (deref (& second.value)))]
        [(and (= first.label latch) (= second.label preheader))
          (Some (deref (& second.value)) (deref (& first.value)))]
        [else (No)]))))

(define (loop-block-label [block : (& block ir.CompilerIrBlock)]) : i64
  (match block
    [(Block label _) label]))

;; Recognise the loop of BODY, which has one latch. HEADER-AT and LATCH-AT are the
;; positions of two of its blocks.
(define (counted-loop
  [body : (& (LoopBody blocks defs members))]
  [header-at : i64]
  [latch-at : i64]
  [preheader : i64]) : MaybeCountedLoop
  (let
    [header : i64 (loop-block-label (& (array-ref body.blocks header-at)))]
    (match (& (array-ref body.blocks latch-at))
      [(Block latch instrs)
        (let
          [count : i64 (ir.compiler-ir-instr-seq-count instrs)]
          (when (< count 1) (return (No)))
          (match (ir.compiler-ir-instr-seq-borrow instrs (- count 1))
            [(Branch cond then-label else-label)
              (let
                [again? : bool (= then-label header)]
                [exit : i64
                  (if again?
                    else-label
                    then-label)]
                (when (and (not again?) (!= else-label header)) (return (No)))
                (for [at (iterator.range 0 (array-length body.blocks))]
                  (when
                    (and
                      (array-ref body.members at)
                      (= (loop-block-label (& (array-ref body.blocks at))) exit))
                    (return (No))))
                (match (loop-def body (& (loop-value body cond)))
                  [(Some _ compare)
                    (match compare
                      [(BinOp _ order lhs rhs ty)
                        (when (not (ir.ir-type-i64-or-u64? ty)) (return (No)))
                        (let
                          [order : ir.CompilerIrBinOp
                            (match order
                              [(or (Lt) (Le) (Gt) (Ge))
                                (if again?
                                  order
                                  (loop-order-negate order))]
                              [_ (return (No))])]
                          (match (loop-counter-of
                            body
                            header-at
                            latch
                            preheader
                            (& (loop-value body lhs)))
                            [(Some counter seed step)
                              (Some
                                (CountedLoop
                                  header
                                  latch
                                  preheader
                                  counter
                                  seed
                                  (loop-value body rhs)
                                  step
                                  order
                                  ty))]
                            [(No) (No)]))]
                      [_ (No)])]
                  [(No) (No)]))]
            [_ (No)]))])))

;; The counter phi, its seed and the literal step.
(defenum LoopCounter
  (No)
  (Some i64 ir.CompilerIrValue i64))

;; NEXT as `counter + step`, where the counter is a header phi that takes exactly this
;; value round the back edge.
(define (loop-counter-of
  [body : (& (LoopBody blocks defs members))]
  [header-at : i64]
  [latch : i64]
  [preheader : i64]
  [next : (& next ir.CompilerIrValue)]) : LoopCounter
  (match (loop-def body next)
    [(Some _ update)
      (match update
        [(BinOp next-var (Add) lhs rhs ty)
          (match (loop-value body rhs)
            [(I64 amount)
              (if (or (= amount 0) (not (ir.ir-type-i64-or-u64? ty)))
                (No)
                (match (loop-def body (& (loop-value body lhs)))
                  [(Some at phi)
                    (match phi
                      [(Phi counter inputs _)
                        (match (loop-phi inputs preheader latch)
                          [(Some seed back)
                            (match (loop-value body back)
                              [(Var again)
                                (if (and (= again next-var) (= at header-at))
                                  (Some counter seed amount)
                                  (No))]
                              [_ (No)])]
                          [(No) (No)])]
                      [_ (No)])]
                  [(No) (No)]))]
            [_ (No)])]
        [_ (No)])]
    [(No) (No)]))

(define (block-def-index
  [slots : (& (__tl_dyn-array ir.CompilerIrInstr))]
  [first : i64]
  [last : i64]
  [var : i64]) : i64
  (for [at (iterator.range first last)]
    (when
      (= (ir.compiler-ir-instr-array-loop-dst-or slots at -1) var)
      (return at)))
  -1)

(define (block-copy-source
  [instrs : (& ir.CompilerIrInstrSeq)]
  [first : i64]
  [last : i64]
  [var : i64]) : i64
  (for [_ (iterator.range 0 16)]
    (let
      [at : i64 (block-def-index (& instrs.slots) first last var)]
      (when (< at 0) (return var))
      (match (ir.compiler-ir-instr-seq-borrow instrs at)
        [(Mov _ (Var src) ty)
          (match ty
            [(or (I8) (U8) (I16) (U16) (I32) (U32) (Char)) (return var)]
            [_ (set! var src)])]
        [_ (return var)])))
  var)

(define (self-loop-invariant?
  [instrs : (& ir.CompilerIrInstrSeq)]
  [last : i64]
  [value : (& ir.CompilerIrValue)]) : bool
  (match value
    [(I64 _) true]
    [(Var id)
      (or
        (< id 0)
        (all? [at (iterator.range 0 last)]
          (!=
            (ir.compiler-ir-instr-dst
              (ir.compiler-ir-instr-seq-borrow instrs at))
            id)))]
    [_ false]))

(define (loop-phi-entry [inputs : (& ir.CompilerIrPhiInputSeq)] [latch : i64]) : i64
  (unless (= (ir.compiler-ir-phi-input-seq-count inputs) 2) (return latch))
  (let
    [first (ir.compiler-ir-phi-input-seq-borrow inputs 0)]
    (if (= first.label latch)
      (let
        [second (ir.compiler-ir-phi-input-seq-borrow inputs 1)]
        second.label)
      first.label)))

(define (self-loop-mode [order : (& ir.CompilerIrBinOp)]) : i64
  (match order
    [(Lt) 0]
    [(Ge) 1]
    [_ 2]))

(defstruct UnitSelfLoop
  (loop CountedLoop)
  (inext i64)
  (step-index i64)
  (cond-index i64)
  (iphi-ty ast.AstType)
  (ity ast.AstType))

(defenum SelfLoopRefusal
  (LatchForm)
  (VariantBound)
  (StepForm)
  (NonUnit)
  (Direction)
  (CounterType)
  (CounterPhi))

(defenum SelfLoopResult
  (No i64 SelfLoopRefusal)
  (Some UnitSelfLoop))

(define (unit-self-loop
  [label : i64]
  [instrs : (& ir.CompilerIrInstrSeq)]
  [phi-count : i64]
  [cond-var : i64]) : SelfLoopResult
  (let
    [last : i64 (- (ir.compiler-ir-instr-seq-count instrs) 1)]
    [ci : i64 (block-def-index (& instrs.slots) phi-count last cond-var)]
    (when (< ci 0) (return (No -1 (LatchForm))))
    (match (ir.compiler-ir-instr-seq-borrow instrs ci)
      [(BinOp _ op lhs rhs ty)
        (unless
          (or (= (ir.ir-type-int-width ty) 64) (ir.ir-type-bool? ty))
          (return (No -1 (LatchForm))))
        (let
          [reverse? : bool
            (match op
              [(Lt) (not (self-loop-invariant? instrs last rhs))]
              [(Le) true]
              [(or (Ge) (Gt)) false]
              [_ (return (No -1 (LatchForm)))])]
          [order : ir.CompilerIrBinOp
            (if reverse?
              (match op
                [(Le) (Ge)]
                [_ (Gt)])
              op)]
          [mode : i64 (self-loop-mode (& order))]
          [source : i64
            (match (if reverse?
              rhs
              lhs)
              [(Var id) id]
              [_ (return (No mode (LatchForm)))])]
          [limit : ir.CompilerIrValue
            (if reverse?
              lhs
              rhs)]
          (unless
            (or (= mode 0) (self-loop-invariant? instrs last (& limit)))
            (return (No mode (VariantBound))))
          (let
            [next : i64 (block-copy-source instrs phi-count last source)]
            (unit-loop-update label instrs phi-count next ci order ty limit)))]
      [_ (No -1 (LatchForm))])))

(define (unit-loop-update
  [label : i64]
  [instrs : (& ir.CompilerIrInstrSeq)]
  [phi-count : i64]
  [next : i64]
  [ci : i64]
  [order : ir.CompilerIrBinOp]
  [ty : ir.CompilerIrType]
  [limit : ir.CompilerIrValue]) : SelfLoopResult
  (let
    [last : i64 (- (ir.compiler-ir-instr-seq-count instrs) 1)]
    [mode : i64 (self-loop-mode (& order))]
    [at : i64 (block-def-index (& instrs.slots) phi-count last next)]
    (when (< at 0) (return (No mode (StepForm))))
    (match (ir.compiler-ir-instr-seq-borrow instrs at)
      [(BinOp _ update base offset step-ty)
        (let
          [sub? : bool
            (match update
              [(Add) false]
              [(Sub)
                (when (= mode 0) (return (No mode (Direction))))
                true]
              [_ (return (No mode (StepForm)))])]
          [src : i64
            (match base
              [(Var id) id]
              [_ (return (No mode (StepForm)))])]
          [step : i64
            (match offset
              [(I64 n)
                (if sub?
                  (- 0 n)
                  n)]
              [_ (return (No mode (StepForm)))])]
          [ity : ast.AstType (ir.ir-type-unpack step-ty)]
          (unless (or (= step 1) (= step -1)) (return (No mode (NonUnit))))
          (unless
            (=
              step
              (if (= mode 0)
                1
                -1))
            (return (No mode (Direction))))
          (unless
            (and
              (ir.ir-type-ref-integer? (& ity))
              (or (= mode 0) (not (ir.ir-type-ref-unsigned? (& ity)))))
            (return (No mode (CounterType))))
          (let
            [phi : i64 (block-copy-source instrs phi-count last src)]
            [pi : i64 (block-def-index (& instrs.slots) 0 phi-count phi)]
            (when (< pi 0) (return (No mode (CounterPhi))))
            (match (ir.compiler-ir-instr-seq-borrow instrs pi)
              [(Phi _ inputs pty)
                (let
                  [pred : i64 (loop-phi-entry inputs label)]
                  (when (= pred label) (return (No mode (CounterPhi))))
                  (match (loop-phi inputs pred label)
                    [(Some seed (Var back))
                      (unless
                        (= (block-copy-source instrs phi-count last back) next)
                        (return (No mode (CounterPhi))))
                      (Some
                        (UnitSelfLoop
                          (CountedLoop
                            label
                            label
                            pred
                            phi
                            seed
                            limit
                            step
                            order
                            ty)
                          next
                          at
                          ci
                          pty
                          ity))]
                    [_ (No mode (CounterPhi))]))]
              [_ (No mode (CounterPhi))])))]
      [_ (No mode (StepForm))])))