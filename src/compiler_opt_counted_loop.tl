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

;; The position of the block that holds VAR's only definition; the entry block for a
;; parameter; -1 when the var has no definition or several.
(define (loop-def-block [defs : (& defs LoopDefs)] [var : i64]) : i64
  (if (or (< var 0) (>= var (array-length defs.slots)))
    -1
    (let
      [slot : i64 (array-ref defs.slots var)]
      (cond [(= slot -2) 0] [(<= slot 0) -1] [else (- (shr slot 32) 1)]))))

;; Whether a block of the loop holds the var's definition, or one of several.
(define (loop-defines?
  [defs : (& defs LoopDefs)]
  [members : (& members (__tl_dyn-array bool))]
  [var : i64]) : bool
  (let
    [block : i64 (loop-def-block defs var)]
    (cond
      [(and (>= block 0) (< block (array-length members)))
        (and (!= (array-ref defs.slots var) -2) (array-ref members block))]
      [else true])))

(defenum LoopDef
  (:lifetimes blocks)
  (No)
  ;; The block's position and the instruction.
  (Some i64 (& blocks ir.CompilerIrInstr)))

;; VAR's only definition; `No` for a parameter.
(define (loop-def-of
  [blocks : (& blocks (Slice ir.CompilerIrBlock))]
  [defs : (& defs LoopDefs)]
  [var : i64]) : (LoopDef blocks)
  (let
    [at : i64 (loop-def-block defs var)]
    (if (or (< at 0) (= (array-ref defs.slots var) -2))
      (No)
      (match (& (array-ref blocks at))
        [(Block _ instrs)
          (Some
            at
            (ir.compiler-ir-instr-seq-borrow
              instrs
              (bit-and (array-ref defs.slots var) 4294967295)))]))))

;; The loop's own definition of VALUE, `No` for anything defined outside it.
(define (loop-def
  [blocks : (& blocks (Slice ir.CompilerIrBlock))]
  [defs : (& defs LoopDefs)]
  [members : (& members (__tl_dyn-array bool))]
  [value : (& value ir.CompilerIrValue)]) : (LoopDef blocks)
  (match value
    [(Var var)
      (if (loop-defines? defs members var)
        (loop-def-of blocks defs var)
        (No))]
    [_ (No)]))

;; VALUE behind the copies and the i64/u64 casts that the loop makes of it. A copy
;; made outside the loop stays: it can be the snapshot of a cell written since.
(define (loop-value
  [blocks : (& blocks (Slice ir.CompilerIrBlock))]
  [defs : (& defs LoopDefs)]
  [members : (& members (__tl_dyn-array bool))]
  [value : ir.CompilerIrValue]) : ir.CompilerIrValue
  (let
    [current : ir.CompilerIrValue value]
    (for [_ (iterator.range 0 16)]
      (match (loop-def blocks defs members (& current))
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
  (exit i64 (:opaque))
  (counter i64 (:opaque))
  (seed ir.CompilerIrValue (:opaque))
  (next i64 (:opaque))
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

;; Where the latch leaves to. The body can have other exits.
(define (loop-exit [loop : (& loop CountedLoop)]) : i64
  loop.exit)

(define (loop-counter [loop : (& loop CountedLoop)]) : i64
  loop.counter)

(define (loop-seed [loop : (& loop CountedLoop)]) : (& loop ir.CompilerIrValue)
  (& loop.seed))

(define (loop-next [loop : (& loop CountedLoop)]) : i64
  loop.next)

(define (loop-limit [loop : (& loop CountedLoop)]) : (& loop ir.CompilerIrValue)
  (& loop.limit))

(define (loop-step [loop : (& loop CountedLoop)]) : i64
  loop.step)

;; The loop goes round while `next ORDER limit`, compared as this type.
(define (loop-order [loop : (& loop CountedLoop)]) : (& loop ir.CompilerIrBinOp)
  (& loop.order))

(define (loop-order-type [loop : (& loop CountedLoop)]) : (&
    loop
    ir.CompilerIrType)
  (& loop.order-type))

;; ORDER with its operands exchanged, or its answer negated. Total for integers.
(define (loop-order-swap [order : ir.CompilerIrBinOp]) : ir.CompilerIrBinOp
  (match order
    [(Lt) (Gt)]
    [(Le) (Ge)]
    [(Gt) (Lt)]
    [(Ge) (Le)]
    [_ order]))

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

;; Recognise the loop of the blocks marked in MEMBERS, which has one latch. HEADER-AT
;; and LATCH-AT are positions in BLOCKS, as in DEFS.
(define (counted-loop
  [blocks : (& blocks (Slice ir.CompilerIrBlock))]
  [defs : (& defs LoopDefs)]
  [members : (& members (__tl_dyn-array bool))]
  [header-at : i64]
  [latch-at : i64]
  [preheader : i64]) : MaybeCountedLoop
  (let
    [header : i64 (loop-block-label (& (array-ref blocks header-at)))]
    (match (& (array-ref blocks latch-at))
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
                (for [at (iterator.range 0 (array-length blocks))]
                  (when
                    (and
                      (array-ref members at)
                      (= (loop-block-label (& (array-ref blocks at))) exit))
                    (return (No))))
                (match (loop-def
                  blocks
                  defs
                  members
                  (& (loop-value blocks defs members cond)))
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
                          [left : ir.CompilerIrValue
                            (loop-value blocks defs members lhs)]
                          [right : ir.CompilerIrValue
                            (loop-value blocks defs members rhs)]
                          (match (loop-counter-of
                            blocks
                            defs
                            members
                            header-at
                            latch
                            preheader
                            (& left))
                            [(Some counter seed next step)
                              (Some
                                (CountedLoop
                                  header
                                  latch
                                  preheader
                                  exit
                                  counter
                                  seed
                                  next
                                  right
                                  step
                                  order
                                  ty))]
                            [(No)
                              (match (loop-counter-of
                                blocks
                                defs
                                members
                                header-at
                                latch
                                preheader
                                (& right))
                                [(Some counter seed next step)
                                  (Some
                                    (CountedLoop
                                      header
                                      latch
                                      preheader
                                      exit
                                      counter
                                      seed
                                      next
                                      left
                                      step
                                      (loop-order-swap order)
                                      ty))]
                                [(No) (No)])]))]
                      [_ (No)])]
                  [(No) (No)]))]
            [_ (No)]))])))

;; The counter phi, its seed, its next value and the literal step.
(defenum LoopCounter
  (No)
  (Some i64 ir.CompilerIrValue i64 i64))

;; NEXT as `counter + step`, where the counter is a header phi that takes exactly this
;; value round the back edge.
(define (loop-counter-of
  [blocks : (& blocks (Slice ir.CompilerIrBlock))]
  [defs : (& defs LoopDefs)]
  [members : (& members (__tl_dyn-array bool))]
  [header-at : i64]
  [latch : i64]
  [preheader : i64]
  [next : (& next ir.CompilerIrValue)]) : LoopCounter
  (match (loop-def blocks defs members next)
    [(Some _ update)
      (match update
        [(BinOp next-var (Add) lhs rhs ty)
          (match (loop-value blocks defs members rhs)
            [(I64 amount)
              (if (or (= amount 0) (not (ir.ir-type-i64-or-u64? ty)))
                (No)
                (match (loop-def
                  blocks
                  defs
                  members
                  (& (loop-value blocks defs members lhs)))
                  [(Some at phi)
                    (match phi
                      [(Phi counter inputs _)
                        (match (loop-phi inputs preheader latch)
                          [(Some seed back)
                            (match (loop-value blocks defs members back)
                              [(Var again)
                                (if (and (= again next-var) (= at header-at))
                                  (Some counter seed next-var amount)
                                  (No))]
                              [_ (No)])]
                          [(No) (No)])]
                      [_ (No)])]
                  [(No) (No)]))]
            [_ (No)])]
        [_ (No)])]
    [(No) (No)]))