;; compiler_opt_counted_loop.tl - One description of a counted loop.
;;
;; A counted loop leaves through its only latch, which compares the counter's next
;; value with a limit. `counted-loop` recognises one, and the accessors are the only
;; way to read it, so every loop pass gets the same answer from one place.
;;
;; The description states what the instructions say and nothing more. The step has
;; either sign, any order comparison is reported, and the first trip runs whatever the
;; limit is. A caller must still prove that the limit and the seed read the same value
;; on every trip (`opt-counted-operand-ok?`), that the counter does not wrap, and that
;; the loop is entered as it needs.
(module compiler_opt_counted_loop)

(import compiler_ir_types as ir)
(import compiler_ast_types as ast)
(import stdlib.iterator)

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
          (when
            (and (>= id 0) (< id frame))
            (set!
              (array-ref slots id)
              (if (= (array-ref slots id) 0)
                (- -2 at)
                -1)))]))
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

(defstruct LoopDefPosition
  (block i64)
  (at i64)
  (param i64))

(define (loop-def-position [defs : (& LoopDefs)] [var : i64]) : LoopDefPosition
  (if (or (< var 0) (>= var (array-length defs.slots)))
    (LoopDefPosition -1 -1 -1)
    (let
      [slot : i64 (array-ref defs.slots var)]
      (cond
        [(<= slot -2) (LoopDefPosition 0 -1 (- -2 slot))]
        [(<= slot 0) (LoopDefPosition -1 -1 -1)]
        [else
          (LoopDefPosition (- (shr slot 32) 1) (bit-and slot 4294967295) -1)]))))

;; The position of the block that holds VAR's only definition; the entry block for a
;; parameter; -1 when the var has no definition or several.
(define (loop-def-block [body : (& (LoopBody blocks defs members))] [var : i64]) : i64
  (loop-def-position body.defs var).block)

;; Whether a block of the loop holds the var's definition, or one of several.
(define (loop-defines? [body : (& (LoopBody blocks defs members))] [var : i64]) : bool
  (let
    [pos (loop-def-position body.defs var)]
    (cond
      [(and (>= pos.block 0) (< pos.block (array-length body.members)))
        (and (>= pos.at 0) (array-ref body.members pos.block))]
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
    [pos (loop-def-position body.defs var)]
    (if (< pos.at 0)
      (No)
      (match (& (array-ref body.blocks pos.block))
        [(Block _ instrs)
          (Some pos.block (ir.compiler-ir-instr-seq-borrow instrs pos.at))]))))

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

(defenum LoopOffset
  (No)
  (Some i64 i64))

(define (loop-offset
  [op : ir.CompilerIrBinOp]
  [lhs : (& ir.CompilerIrValue)]
  [rhs : (& ir.CompilerIrValue)]
  [ty : ir.CompilerIrType]) : LoopOffset
  (unless (ir.ir-type-i64-or-u64? ty) (return (No)))
  (match lhs
    [(Var base)
      (match rhs
        [(I64 k)
          (match op
            [(Add) (Some base k)]
            [(Sub)
              (if (= k -9223372036854775808)
                (No)
                (Some base (- 0 k)))]
            [_ (No)])]
        [_ (No)])]
    [_ (No)]))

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
          (match (loop-offset (Add) lhs (& (loop-value body rhs)) ty)
            [(Some base amount)
              (if (= amount 0)
                (No)
                (match (loop-def body (& (loop-value body (Var base))))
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
      (= (ir.compiler-ir-instr-dst (& (array-ref slots at))) var)
      (return at)))
  -1)

(define (block-copy-source
  [instrs : (& ir.CompilerIrInstrSeq)]
  [first : i64]
  [last : i64]
  [var : i64]
  [fuel : i64]
  [preserves? : (-> (& ast.AstType) bool)]) : i64
  (for [_ (iterator.range 0 fuel)]
    (let
      [at : i64 (block-def-index (& instrs.slots) first last var)]
      (when (< at 0) (return var))
      (match (ir.compiler-ir-instr-seq-borrow instrs at)
        [(Mov _ (Var src) ty)
          (unless (preserves? ty) (return var))
          (set! var src)]
        [_ (return var)])))
  var)

(define (counter-source
  [instrs : (& ir.CompilerIrInstrSeq)]
  [phi-count : i64]
  [last : i64]
  [var : i64]) : i64
  (block-copy-source instrs phi-count last var 16 ir.ir-type-ref-int64?))

(define (self-loop-invariant?
  [instrs : (& ir.CompilerIrInstrSeq)]
  [last : i64]
  [value : (& ir.CompilerIrValue)]) : bool
  (match value
    [(I64 _) true]
    [(Var id) (or (< id 0) (< (block-def-index (& instrs.slots) 0 last id) 0))]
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

(defenum SelfLoopPhi
  (No)
  (Some i64 ir.CompilerIrValue i64 ast.AstType))

(define (self-loop-phi
  [label : i64]
  [instrs : (& ir.CompilerIrInstrSeq)]
  [phi-count : i64]
  [last : i64]
  [phi : i64]) : SelfLoopPhi
  (let
    [pi : i64 (block-def-index (& instrs.slots) 0 phi-count phi)]
    (when (< pi 0) (return (No)))
    (match (ir.compiler-ir-instr-seq-borrow instrs pi)
      [(Phi _ inputs pty)
        (let
          [pred : i64 (loop-phi-entry inputs label)]
          (when (= pred label) (return (No)))
          (match (loop-phi inputs pred label)
            [(Some seed (Var back))
              (Some pred seed (counter-source instrs phi-count last back) pty)]
            [_ (No)]))]
      [_ (No)])))

(define (self-loop-mode [order : (& ir.CompilerIrBinOp)]) : i64
  (match order
    [(Lt) 0]
    [(Ge) 1]
    [_ 2]))

(defstruct SelfLoop
  (loop CountedLoop)
  (inext i64)
  (step-index i64)
  (cond-index i64)
  (iphi-ty ast.AstType)
  (ity ast.AstType)
  (on-next? bool))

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
  (Some SelfLoop))

(define (self-loop
  [label : i64]
  [instrs : (& ir.CompilerIrInstrSeq)]
  [phi-count : i64]
  [cond-var : i64]
  [literal? : bool]) : SelfLoopResult
  (let
    [last : i64 (- (ir.compiler-ir-instr-seq-count instrs) 1)]
    [ci : i64 (block-def-index (& instrs.slots) phi-count last cond-var)]
    (when (< ci 0) (return (No -1 (LatchForm))))
    (match (ir.compiler-ir-instr-seq-borrow instrs ci)
      [(BinOp _ op lhs rhs ty)
        (unless
          (if literal?
            (ir.ir-type-integer? ty)
            (or (= (ir.ir-type-int-width ty) 64) (ir.ir-type-bool? ty)))
          (return (No -1 (LatchForm))))
        (let
          [reverse? : bool
            (if literal?
              (match lhs
                [(I64 _) true]
                [_ false])
              (match op
                [(Lt) (not (self-loop-invariant? instrs last rhs))]
                [(Le) true]
                [_ false]))]
          [order : ir.CompilerIrBinOp
            (match op
              [(Lt)
                (if reverse?
                  (Gt)
                  (Lt))]
              [(Le)
                (if reverse?
                  (Ge)
                  (Le))]
              [(Ge)
                (if reverse?
                  (Le)
                  (Ge))]
              [(Gt)
                (if reverse?
                  (Lt)
                  (Gt))]
              [_ (return (No -1 (LatchForm)))])]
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
            (if literal?
              (match limit
                [(I64 _) true]
                [_ false])
              (or (= mode 0) (self-loop-invariant? instrs last (& limit))))
            (return (No mode (VariantBound))))
          (self-loop-update
            label
            instrs
            phi-count
            (counter-source instrs phi-count last source)
            ci
            order
            ty
            limit
            literal?))]
      [_ (No -1 (LatchForm))])))

(define (self-loop-update
  [label : i64]
  [instrs : (& ir.CompilerIrInstrSeq)]
  [phi-count : i64]
  [observed : i64]
  [ci : i64]
  [order : ir.CompilerIrBinOp]
  [ty : ir.CompilerIrType]
  [limit : ir.CompilerIrValue]
  [literal? : bool]) : SelfLoopResult
  (let
    [last : i64 (- (ir.compiler-ir-instr-seq-count instrs) 1)]
    [mode : i64 (self-loop-mode (& order))]
    [at : i64 (block-def-index (& instrs.slots) phi-count last observed)]
    [on-next? : bool (>= at 0)]
    [current : SelfLoopPhi
      (if on-next?
        (No)
        (if literal?
          (self-loop-phi label instrs phi-count last observed)
          (return (No mode (StepForm)))))]
    [next : i64
      (match (& current)
        [(Some _ _ back _)
          (set! at (block-def-index (& instrs.slots) phi-count last back))
          back]
        [(No) observed])]
    (when (< at 0) (return (No mode (StepForm))))
    (match (ir.compiler-ir-instr-seq-borrow instrs at)
      [(BinOp _ update lhs rhs step-ty)
        (let
          [sub? : bool
            (match update
              [(Add) false]
              [(Sub)
                (when
                  (and (not literal?) (= mode 0))
                  (return (No mode (Direction))))
                true]
              [_ (return (No mode (StepForm)))])]
          [commuted? : bool
            (and
              literal?
              (not sub?)
              (match lhs
                [(I64 _) true]
                [_ false]))]
          [src : i64
            (match (if commuted?
              rhs
              lhs)
              [(Var id) id]
              [_ (return (No mode (StepForm)))])]
          [step : i64
            (match (if commuted?
              lhs
              rhs)
              [(I64 n)
                (if sub?
                  (- 0 n)
                  n)]
              [_ (return (No mode (StepForm)))])]
          [ity : ast.AstType (ir.ir-type-unpack step-ty)]
          (unless
            literal?
            (unless (or (= step 1) (= step -1)) (return (No mode (NonUnit))))
            (unless
              (=
                step
                (if (= mode 0)
                  1
                  -1))
              (return (No mode (Direction))))
            (unless
              (ir.ir-type-ref-int64? (& ity))
              (return (No mode (CounterType)))))
          (let
            [phi : i64 (counter-source instrs phi-count last src)]
            (unless
              (or on-next? (= observed phi))
              (return (No mode (CounterPhi))))
            (match (if on-next?
              (self-loop-phi label instrs phi-count last phi)
              current)
              [(Some pred seed back pty)
                (unless (= back next) (return (No mode (CounterPhi))))
                (Some
                  (SelfLoop
                    (CountedLoop label label pred phi seed limit step order ty)
                    next
                    at
                    ci
                    pty
                    ity
                    on-next?))]
              [(No) (No mode (CounterPhi))])))]
      [_ (No mode (StepForm))])))