;; Turns the scalar loop of a rank-1 `foreach` into a gang loop in front of it.
;;
;; The input is the loop that scalar lowering emits: names, casts and evaluation order
;; are settled there. A gang runs each instruction for all of its lanes before the next
;; one. The scalar loop stays behind the gang loop. It runs what the gangs leave, and
;; any gang with a check that fails: the gang puts back what it stored and jumps to the
;; scalar loop, which meets the fault at its own source, index and length.
;;
;; Gangs reorder accesses, so any two need a proof that they are apart. An array has a
;; home: the variable from outside the loop, or the global, that its header is reached
;; from, and the bytes to it. A fixed array has no header, and its home is the array
;; itself. Two arrays with different homes have no element in common if one of them is
;; stored to: the borrow checker rejects every other live name of what a store needs,
;; and a call that reaches a global by its name while a borrow of it is live. An array
;; whose header is read out of memory that the loop reaches in any other way (an
;; element, a box, a value the body makes) has no known home. It could be any array, so
;; the loop is not covered, and neither is one with a raw pointer, which the caller
;; sorts out. The caller may not put slices that the checker has not seen in front of
;; the loop.
;;
;; A loop this module does not cover is `Unsupported`, and nothing of it is emitted.
(import stdlib.hashmap)
(import stdlib.iterator)
(import stdlib.string)
(import stdlib.vector)
(import compiler_ast_types as ast)
(import compiler_checked_access as checked)
(import compiler_ir_types as ir)
(import compiler_owned_view as owned_view)
(import compiler_spmd_logical_gang as spmd_gang)
(import compiler_spmd_numeric_policy as numeric)
(import (hashmap.hashmap i64 i64) as key_map)

;; What the iterations of a `spmd-reduce` make: its last block does ACC = OP(ACC, VALUE)
;; with the value of type TY that the blocks before it leave in the variable VALUE.
(defstruct Fold
  (op ast.AstReduceOp)
  (acc i64)
  (value i64)
  (ty ast.AstType))

(defenum MaybeFold
  (No)
  (Some Fold))

;; BLOCKS are the loop's header and its body in textual order, INDEX its variable, and
;; FIRST-VAR the first variable that lowering the loop made. TAIL-MASKS says whether the
;; backend runs the last lanes as a masked gang. HELPERS are the functions with a known
;; body that the loop calls, and those that they call.
(defstruct ScalarLoop
  (blocks (__tl_dyn-array ir.CompilerIrBlock))
  (index i64)
  (start ir.CompilerIrValue)
  (end ir.CompilerIrValue)
  (exit-label i64)
  (first-var i64)
  (next-var i64)
  (next-label i64)
  (backend numeric.CompilerSpmdNumericBackend)
  (tail-masks bool)
  (pools ast.AstNodePoolContext)
  (helpers ir.CompilerIrFunctionBuilder)
  (fold MaybeFold)
  ;; How many lanes the gangs must have, as the body asks for its lane, or 0.
  (gang i64)
  ;; Whether the scalar loop alone gives the same, so that it may run without gangs.
  (alone bool))

;; ENTRY ends the block that jumped to the scalar loop's header. BLOCKS follow it: the
;; gangs and then the scalar loop.
(defstruct GangLoop
  (entry ir.CompilerIrInstrBuilder)
  (blocks ir.CompilerIrBlockBuilder)
  (lanes i64)
  (masked bool)
  (frame-words i64)
  (next-var i64)
  (next-label i64))

;; HELPER-SIZE: the loop's helpers are past `helper-budget`.
(defenum GangResult
  (Unsupported String)
  (HelperSize)
  (Vectorized (Box GangLoop)))

;; What a variable of the region holds.
(defenum Fact
  (Unknown)
  ;; The same value in every lane.
  (Uniform ir.CompilerIrValue)
  ;; The gang's index plus a variable (-1 for none) and a constant.
  (Linear i64 i64)
  ;; The address of such an element behind the data pointer in the first variable.
  (Element i64 i64 i64)
  ;; The address of the element of some bytes behind the data pointer in the first
  ;; variable, at an index that is the same in every lane.
  (One i64 ir.CompilerIrValue i64)
  ;; One value per lane, of a type at least as wide as the gang's: registers in VALUES
  ;; from the index on. A type of twice the width takes two, the lower lanes first.
  (Lanes i64 ast.AstType)
  ;; One value per lane, of a type narrower than the gang's: a scalar for each in VALUES.
  (Each i64 ast.AstType)
  ;; Such lanes of the first type, extended to the second, which is wider.
  (Extended i64 ast.AstType ast.AstType)
  ;; The address of the element of some bytes behind the data pointer in the first
  ;; variable, at an index that is such lanes of a type, extended to 64 bits.
  (Scattered i64 i64 ast.AstType i64)
  ;; One `bool` per lane.
  (Mask ir.CompilerIrValue)
  ;; The lane's number plus a variable (-1 for none) and a constant.
  (Lane i64 i64)
  ;; The index of the gang's first lane plus such a variable and a constant.
  (Base i64 i64)
  ;; The same plus the number of one lane.
  (Picked i64 i64 ir.CompilerIrValue)
  ;; The same plus the number of a lane for each lane: 64-bit registers in VALUES.
  (Chosen i64 i64 i64)
  ;; The addresses of such elements, of some bytes, behind the data pointer in the first
  ;; variable.
  (PickedElement i64 i64 i64 ir.CompilerIrValue i64)
  (ChosenElement i64 i64 i64 i64 i64)
  ;; The address of the element of some bytes behind the data pointer in the first variable,
  ;; at the lane's number plus a constant.
  (LaneElement i64 i64 i64)
  ;; How many lanes there are from the gang's first one to the end of the range.
  (Left))

;; An instruction whose result is the same in every gang. It runs once before the loop,
;; if something needs it. ALWAYS says that every iteration runs it. OLDER is the
;; definition before it with the same operands, or -1.
(defstruct UniformDef
  (instr ir.CompilerIrInstr)
  (var i64)
  (always bool)
  (used bool)
  (emitted bool)
  ;; The variable that has the value again in the masked tail, or -1.
  (tail i64)
  (older i64))

;; Element SHIFT + OFFSET from the index is compared with LENGTH. If UNIFORM, the
;; variable or constant INDEX is, instead.
(defstruct Check
  (length ir.CompilerIrValue)
  (uniform bool)
  (index ir.CompilerIrValue)
  (shift i64)
  (offset i64))

;; Where a uniform address leads: BYTES from BASE, over constant steps of a known size.
(defstruct Place
  (base ir.CompilerIrValue)
  (bytes i64))

;; An access of a gang body, in the order of the text. MASKED: under a branch. DATA is
;; -1 for a load from PLACE, which is the same in every lane. ACROSS is the variable of a
;; load that may take the gang's element of another lane, or -1, and it is SCATTERED if it
;; may take any other element, too.
(defstruct Access
  (data i64)
  (place Place)
  (uniform bool)
  (shift i64)
  (offset i64)
  (store bool)
  (masked bool)
  (across i64)
  (scattered bool))

;; The lanes of a load that VALUE still has: no store to an array that may be the one
;; behind DATA came after it. One array can have several data pointers.
(defstruct Loaded
  (data i64)
  (shift i64)
  (offset i64)
  (block i64)
  (value i64))

;; The gang has left if a lane that runs BLOCK has an INDEX, lanes of TY as in a `Fact`,
;; that is not below LENGTH.
(defstruct LaneCheck
  (length ir.CompilerIrValue)
  (index i64)
  (ty ast.AstType)
  (block i64))

;; The lanes INDEX of TY in memory at BUFFER, or `Unit` if they are scalars.
(defstruct Scalars
  (index i64)
  (ty ast.AstType)
  (buffer ir.CompilerIrValue)
  ;; They in 64 bits, in VALUES from here on, or -1.
  (lanes i64)
  ;; The consecutive elements that they are, if they are to be read from there.
  (elements checked.MaybeCheckedAccess)
  ;; Which of the gang's `LaneSum`s they are, or -1.
  (sum i64))

;; The 64-bit lanes AT as a sum: the gang's first index if FIRST, the variable SHIFT (-1 for
;; none), OFFSET, SCALE times the lane's number, and element FROM plus that number of the
;; array at TABLE (-1 for none).
(defstruct LaneSum
  (at i64)
  (first bool)
  (shift i64)
  (offset i64)
  (scale i64)
  (table i64)
  (from i64))

;; The lanes AT are those of the register FROM that the numbers CHOSEN name.
(defstruct Permuted
  (at i64)
  (from i64)
  (chosen i64))

(import (vector.vector LaneSum core) as lane_sum_vec)
(import (vector.vector Permuted core) as permuted_vec)
(import (vector.vector ir.CompilerIrValue core) as value_vec)
(import (vector.vector LaneCheck core) as lane_check_vec)
(import (vector.vector Scalars core) as scalars_vec)
(import (vector.vector UniformDef core) as uniform_vec)
(import (vector.vector Check core) as check_vec)
(import (vector.vector Access core) as access_vec)
(import (vector.vector Loaded core) as loaded_vec)

;; The packed operation X OP Y of the gang, whose result is VAR. OLDER is the one before
;; it with the same operands, or -1.
(defstruct Computed
  (op ir.CompilerIrBinOp)
  (x ir.CompilerIrValue)
  (y ir.CompilerIrValue)
  (ty ast.AstType)
  (var i64)
  (older i64))

(import (vector.vector Computed core) as computed_vec)
(import (vector.vector i64 core) as i64_vec)

;; WHY is the first reason to give up, or empty. MASKED says that the body branches.
;; MASKS, YES and NO have the lanes that run each block and that leave it by its first
;; and second successor; `No` stands for all lanes. GATHERS has the first block from
;; each one on that checks a computed index, or the number of blocks. WAYS has the
;; successors that a gang takes from each block: 1 for the first, 2 for the second, 0 for
;; none if no gang runs the block. SAVED has the stores that put back what the gang
;; replaced so far, and SPARE where in BODY the loads for them are that no way out of the
;; gang needs yet. SCALAR-TAIL says that a gang reads lanes one by one, and that the
;; scalar loop runs the last ones. UNIFORM-KEYS and COMPUTED-KEYS lead from the operands
;; to the last definition that has them. In a loop with a fold, a gang that leaves goes to
;; FOLDED first, which puts SUMS, the registers that the gangs fold into, back in the
;; accumulator. A group runs COPIES gangs from one index on, of which PART is open, and
;; each has its own registers. WAITING is the last check of lanes one by one, if none of it
;; is emitted yet, or has the index -1.
(defstruct Gangs
  (loop ScalarLoop)
  (why String)
  (lanes i64)
  (bytes i64)
  (facts (__tl_dyn-array Fact))
  (defines (__tl_dyn-array i64))
  (uniforms uniform_vec.Vec)
  (uniform-keys key_map.Map)
  (checks check_vec.Vec)
  ;; The one that the body made last, or one with the length `Unit`.
  (latest Check)
  (accesses access_vec.Vec)
  (loads loaded_vec.Vec)
  (values value_vec.Vec)
  (lane-checks lane_check_vec.Vec)
  (waiting LaneCheck)
  ;; The numbers of lanes, in VALUES, that the gang has compared with how many it has.
  (chosen i64_vec.Vec)
  ;; The variable of the load that is open, and those of the loads that read an element of
  ;; another lane that the loop stores.
  (across i64)
  (held i64_vec.Vec)
  (sums-of-lanes lane_sum_vec.Vec)
  (permuted permuted_vec.Vec)
  (scalars scalars_vec.Vec)
  (computed computed_vec.Vec)
  (computed-keys key_map.Map)
  (saved ir.CompilerIrInstrBuilder)
  (spare i64_vec.Vec)
  (guards checked.GuardedArrays)
  (body ir.CompilerIrInstrBuilder)
  (blocks ir.CompilerIrBlockBuilder)
  (restores ir.CompilerIrBlockBuilder)
  (label i64)
  (block i64)
  (masks (__tl_dyn-array ir.CompilerIrMaybeValue))
  (yes (__tl_dyn-array ir.CompilerIrMaybeValue))
  (no (__tl_dyn-array ir.CompilerIrMaybeValue))
  ;; The closest block in front of each one that every path to it runs, or -1, and the
  ;; closest one behind it that every path from it runs, or the number of blocks.
  (doms (__tl_dyn-array i64))
  (postdoms (__tl_dyn-array i64))
  (gathers (__tl_dyn-array i64))
  (ways (__tl_dyn-array i64))
  (masked bool)
  (scalar-tail bool)
  (frame-words i64)
  (next-var i64)
  (next-label i64)
  (folded i64)
  (sums (__tl_dyn-array i64))
  (copies i64)
  (part i64))

;; An index, a shift or a bound past this may overflow, and runs in the scalar loop.
(define index-limit : i64
  2305843009213693952)
(define offset-limit : i64
  1073741824)

(define (give-up! [g : (&mut Gangs)] [why : String]) : unit
  (when (= (string.string-length (& g.why)) 0) (set! g.why why)))

(define (reduces? [g : (& Gangs)]) : bool
  (match (& g.loop.fold)
    [(Some _) true]
    [(No) false]))

;; Whether SSE2 leaves the loop to scalar code that is faster than the gang.
(define (scalar-first? [g : (& Gangs)]) : bool
  (match (& g.loop.backend)
    [(Sse2) g.loop.alone]
    [_ false]))

;; Whether the gangs fold integers of 64 bits on SSE2. Two lanes only pay there for values
;; that memory gives a register at a time. The index is free in the scalar loop, and an
;; EXTREME takes so long to compare that it leaves no time for work on one lane after
;; the other.
(define (folds-pairs? [g : (& Gangs)] [extreme : bool]) : bool
  (and
    (scalar-first? g)
    (match (& g.loop.fold)
      [(Some fold)
        (and
          (lane-integer? (& fold.ty))
          (= (lane-bytes (& fold.ty)) 8)
          (or
            (not extreme)
            (match fold.op
              [(or (Min) (Max)) true]
              [_ false])))]
      [(No) false])))

(define (unsupported! [g : (&mut Gangs)] [why : String]) : Fact
  (give-up! g why)
  (Unknown))

(define (gave-up? [g : (& Gangs)]) : bool
  (> (string.string-length (& g.why)) 0))

(define (fresh-var! [g : (&mut Gangs)]) : i64
  (let
    [var : i64 g.next-var]
    (set! g.next-var (+ var 1))
    var))

(define (fresh-label! [g : (&mut Gangs)] [prefix : String]) : i64
  (let
    [number : i64 g.next-label]
    (set! g.next-label (+ number 1))
    (ir.compiler-ir-label-prefixed (& prefix) number)))

(define (emit! [g : (&mut Gangs)] [instr : ir.CompilerIrInstr]) : unit
  (ir.compiler-ir-instr-builder-push! (&mut g.body) instr))

;; End the open block of the gang body with TERMINATOR and open NEXT. TERMINATOR may leave
;; the gang, which needs all that is saved so far.
(define (end-block!
  [g : (&mut Gangs)]
  [terminator : ir.CompilerIrInstr]
  [next : i64]) : unit
  (emit! g terminator)
  (set! g.spare.len 0)
  (ir.compiler-ir-block-builder-push!
    (&mut g.blocks)
    (ir.CompilerIrBlock.Block
      g.label
      (ir.compiler-ir-instr-builder-to-seq
        (replace! g.body (ir.compiler-ir-instr-builder-new)))))
  (set! g.label next))

(define (lane-bytes [ty : (& ast.AstType)]) : i64
  (match ty
    [(or (I8) (U8)) 1]
    [(or (I16) (U16)) 2]
    [(or (I32) (U32) (F32)) 4]
    [(or (I64) (U64) (F64)) 8]
    [_ 0]))

(define (lane-integer? [ty : (& ast.AstType)]) : bool
  (numeric.compiler-spmd-numeric-integer-lane?
    (numeric.compiler-spmd-numeric-lane (deref ty))))

;; The type of the lanes that hold elements of TY. A `bool` is a byte, 0 or 1.
(define (element-lanes [ty : (& ast.AstType)]) : ast.AstType
  (match ty
    [(Bool) (U8)]
    [_ (deref ty)]))

(define (bool-type? [ty : (& ast.AstType)]) : bool
  (match ty
    [(Bool) true]
    [_ false]))

(define (unit-type? [ty : (& ast.AstType)]) : bool
  (match ty
    [(Unit) true]
    [_ false]))

(define (same-value? [a : (& ir.CompilerIrValue)] [b : (& ir.CompilerIrValue)]) : bool
  (match a
    [(Var x)
      (match b
        [(Var y) (= x y)]
        [_ false])]
    [(GlobalAddr x)
      (match b
        [(GlobalAddr y) (= x y)]
        [_ false])]
    [(I64 x)
      (match b
        [(I64 y) (= x y)]
        [_ false])]
    [(F64 x)
      (match b
        [(F64 y) (= x y)]
        [_ false])]
    [(Bool x)
      (match b
        [(Bool y) (= x y)]
        [_ false])]
    [Unit (unit-value? b)]
    [_ false]))

(define (unit-value? [value : (& ir.CompilerIrValue)]) : bool
  (match value
    [Unit true]
    [_ false]))

(define (copy-value [value : (& ir.CompilerIrValue)]) : ir.CompilerIrValue
  (deref value))

(define (var-of [value : (& ir.CompilerIrValue)]) : i64
  (match value
    [(Var var) var]
    [_ -1]))

(define (literal-of [value : (& ir.CompilerIrValue)] [other : i64]) : i64
  (match value
    [(I64 n) n]
    [_ other]))

;; A number for the operands X and Y. Other operands may have it too.
(define (operands-key [x : (& ir.CompilerIrValue)] [y : (& ir.CompilerIrValue)]) : i64
  (+ (* 1000003 (value-key x)) (value-key y)))

(define (value-key [value : (& ir.CompilerIrValue)]) : i64
  (match value
    [(Var var) (* 2 var)]
    [(I64 n) (+ (* 2 n) 1)]
    [(F64 bits) (cast bits : i64)]
    [_ -1]))

;; --- values that are the same in every lane --------------------------------
;; The key of the operands that `same-uniform?` compares.
(define (uniform-key [instr : (& ir.CompilerIrInstr)]) : i64
  (match instr
    [(or (Word _ x _ _) (Load _ x _) (Cast _ x _ _) (Splat _ x _ _))
      (operands-key x (& Unit))]
    [(or (Gep _ x y _) (BinOp _ _ x y _)) (operands-key x y)]
    [(Pack _ x _)
      (operands-key (& (array-ref x.slots 0)) (& (array-ref x.slots 1)))]
    [_ -1]))

;; Whether A and B compute one value. Their results may differ.
(define (same-uniform?
  [a : (& ir.CompilerIrInstr)]
  [b : (& ir.CompilerIrInstr)]) : bool
  (match a
    [(Word _ x i _)
      (match b
        [(Word _ y j _) (and (= i j) (same-value? x y))]
        [_ false])]
    [(Gep _ x i s)
      (match b
        [(Gep _ y j t)
          (and
            (same-value? x y)
            (same-value? i j)
            (ast.ast-type-eq? (ir.ir-type-unpack s) (ir.ir-type-unpack t)))]
        [_ false])]
    [(Load _ x s)
      (match b
        [(Load _ y t) (and (same-value? x y) (ast.ast-type-eq? s t))]
        [_ false])]
    [(BinOp _ op x i s)
      (match b
        [(BinOp _ other y j t)
          (and
            (string.eq
              (ir.compiler-ir-binop-name op)
              (ir.compiler-ir-binop-name other))
            (same-value? x y)
            (same-value? i j)
            (ast.ast-type-eq? (ir.ir-type-unpack s) (ir.ir-type-unpack t)))]
        [_ false])]
    [(Cast _ x from to)
      (match b
        [(Cast _ y s t)
          (and
            (same-value? x y)
            (ast.ast-type-eq? (ir.ir-type-unpack from) (ir.ir-type-unpack s))
            (ast.ast-type-eq? (ir.ir-type-unpack to) (ir.ir-type-unpack t)))]
        [_ false])]
    [(Splat _ x _ s)
      (match b
        [(Splat _ y _ t) (and (same-value? x y) (ast.ast-type-eq? s t))]
        [_ false])]
    [(Pack _ x _)
      (match b
        [(Pack _ y _)
          (and
            (same-value? (& (array-ref x.slots 0)) (& (array-ref y.slots 0)))
            (same-value? (& (array-ref x.slots 1)) (& (array-ref y.slots 1))))]
        [_ false])]
    [(LaneId _ n _)
      (match b
        [(LaneId _ m _) (= n m)]
        [_ false])]
    [(Select x)
      (match b
        [(Select y)
          (and
            (same-value? (& x.mask) (& y.mask))
            (same-value? (& x.on-true) (& y.on-true))
            (same-value? (& x.on-false) (& y.on-false)))]
        [_ false])]
    [_ false]))

;; The variable that INSTR, which defines VAR, has before the loop. A variable of an
;; equal instruction serves if there is one.
(define (uniform! [g : (&mut Gangs)] [var : i64] [instr : ir.CompilerIrInstr]) : ir.CompilerIrValue
  (let
    [always : bool (runs-always? g)]
    [key : i64 (uniform-key (& instr))]
    [older : i64 (key_map.get-value-or (& g.uniform-keys) key -1)]
    [i : i64 older]
    (while (>= i 0)
      (when
        (same-uniform? (& (array-ref g.uniforms.slots i).instr) (& instr))
        (when always (set! (array-ref g.uniforms.slots i).always true))
        (return (Var (array-ref g.uniforms.slots i).var)))
      (set! i (array-ref g.uniforms.slots i).older))
    (key_map.insert-ref! (&mut g.uniform-keys) key g.uniforms.len)
    (uniform_vec.push-ref!
      (&mut g.uniforms)
      (UniformDef instr var always false false -1 older))
    (Var var)))

;; The definition of VAR in the uniforms, which are in the order of their variables.
(define (uniform-at [g : (& Gangs)] [var : i64]) : i64
  (let
    [low : i64 0]
    [high : i64 g.uniforms.len]
    (while (< low high)
      (let
        [middle : i64 (/ (+ low high) 2)]
        (if (< (array-ref g.uniforms.slots middle).var var)
          (set! low (+ middle 1))
          (set! high middle))))
    (if (and
      (< low g.uniforms.len)
      (= (array-ref g.uniforms.slots low).var var))
      low
      -1)))

;; The gang body reads variable VAR.
(define (mark-used! [g : (&mut Gangs)] [var : i64]) : unit
  (let
    [at : i64 (uniform-at g var)]
    (when (>= at 0) (set! (array-ref g.uniforms.slots at).used true))))

(define (use! [g : (&mut Gangs)] [value : ir.CompilerIrValue]) : ir.CompilerIrValue
  (mark-used! g (var-of (& value)))
  value)

;; Put the definition of VALUE and of what it reads in OUT. Before the guard, a load
;; may only read the header of an array, which has a home. After it, a load runs if
;; every iteration makes it: the pointer to anything else may not be one.
(define (define-uniform!
  [g : (&mut Gangs)]
  [out : (&mut ir.CompilerIrInstrBuilder)]
  [value : ir.CompilerIrValue]
  [guard : bool]) : unit
  (let
    [at : i64 (uniform-at g (var-of (& value)))]
    (when
      (and (>= at 0) (not (array-ref g.uniforms.slots at).emitted))
      (let
        [def : UniformDef
          (owned_view.compiler-owned-element-view (& g.uniforms.slots) at)]
        [uses : ir.CompilerIrUseList
          (ir.CompilerIrUseList (__tl_make-array ir.CompilerIrUse 0) 0)]
        (match (& def.instr)
          [(Load _ from _)
            (unless
              (or
                (header-load? g (& def.instr))
                (in-global? (& (place-of g (& from))))
                (and (not guard) def.always))
              (give-up! g "a load that may not run"))]
          [_ unit])
        (ir.compiler-ir-instr-uses-into! (& def.instr) (&mut uses))
        (for [i (iterator.range 0 uses.len)]
          (define-uniform!
            g
            out
            (ir.compiler-ir-use-value (& (array-ref uses.slots i)))
            guard))
        (set! (array-ref g.uniforms.slots at).emitted true)
        (ir.compiler-ir-instr-builder-push! out def.instr)))))

(define (place-of [g : (& Gangs)] [address : (& ir.CompilerIrValue)]) : Place
  (let
    [place : Place (Place (deref address) 0)]
    [at : i64 (uniform-at g (var-of address))]
    (while (>= at 0)
      (match (& (array-ref g.uniforms.slots at).instr)
        [(Gep _ base (I64 n) ty)
          (let
            [size : i64 (lane-bytes (& (ir.ir-type-unpack ty)))]
            (when (= size 0) (return place))
            (set! place (Place base (+ place.bytes (* n size))))
            (set! at (uniform-at g (var-of (& base)))))]
        [_ (set! at -1)]))
    place))

(define (same-place? [a : (& Place)] [b : (& Place)]) : bool
  (and (= a.bytes b.bytes) (same-value? (& a.base) (& b.base))))

(define (in-global? [place : (& Place)]) : bool
  (match (& place.base)
    [(GlobalAddr _) true]
    [_ false]))

;; Whether a place in the storage of a variable from outside the loop or of a global.
(define (outside? [g : (& Gangs)] [place : (& Place)]) : bool
  (match (& place.base)
    [(Var var) (< var g.loop.first-var)]
    [(GlobalAddr _) true]
    [_ false]))

(define (data-pointer? [g : (& Gangs)] [value : (& ir.CompilerIrValue)]) : bool
  (let
    [at : i64 (uniform-at g (var-of value))]
    (and
      (>= at 0)
      (match (& (array-ref g.uniforms.slots at).instr)
        [(or (Word _ _ 0 (ElemPtr _)) (Load _ _ (ElemPtr _))) true]
        [_ false]))))

;; The address (WORD 0) or the length (WORD 1) of the fixed array that GROUP is a slice of,
;; if `fixed-array!` made it.
(define (fixed-words
  [g : (& Gangs)]
  [group : (& ir.CompilerIrValue)]
  [word : i64]) : ir.CompilerIrMaybeValue
  (let
    [at : i64 (uniform-at g (var-of group))]
    (if (< at 0)
      (No)
      (match (& (array-ref g.uniforms.slots at).instr)
        [(Pack _ words _)
          (let
            [value : ir.CompilerIrValue (array-ref words.slots word)]
            [cast : i64 (uniform-at g (var-of (& value)))]
            (if (< cast 0)
              (Some value)
              (match (& (array-ref g.uniforms.slots cast).instr)
                [(Cast _ array _ _) (Some array)]
                [_ (Some value)])))]
        [_ (No)]))))

;; The home of the array behind the data pointer DATA: the place of its header, or the
;; slice it is a word of, or the fixed array itself.
(define (home-of [g : (& Gangs)] [data : i64]) : Place
  (let
    [at : i64 (uniform-at g data)]
    (if (< at 0)
      (Place Unit 0)
      (match (& (array-ref g.uniforms.slots at).instr)
        [(Word _ from 0 (ElemPtr _))
          (match (fixed-words g from 0)
            [(Some array) (place-of g (& array))]
            [(No) (place-of g from)])]
        [(Load _ from (ElemPtr _)) (place-of g from)]
        [_ (Place Unit 0)]))))

;; The data pointer of the fixed array of TY at the address AT, or -1 if there is none.
;; It is a word of a slice of the array, which says how long the array is. The check in
;; front of an access has the length, a literal, and the element.
(define (fixed-array!
  [g : (&mut Gangs)]
  [at : (& ir.CompilerIrValue)]
  [ty : ast.AstType]
  [uniform : bool]
  [index : (& ir.CompilerIrValue)]
  [shift : i64]
  [offset : i64]) : i64
  (if (and
    (outside? g (& (place-of g at)))
    (>= (literal-of (& g.latest.length) -1) 0)
    (= g.latest.uniform uniform)
    (same-element? (& g.latest) index shift offset))
    (let
      [bytes : i64 (lane-bytes (& ty))]
      [length : i64 (literal-of (& g.latest.length) -1)]
      [pool : u64 g.loop.pools.type-pool]
      [elem : i64 (ast.ast-type-pool-cell-push! pool (& ty))]
      [array-ty : ast.AstType (Array elem length)]
      [slice-ty : ast.AstType (Slice elem)]
      [array : i64 (ast.ast-type-pool-cell-push! pool (& array-ty))]
      [slice : i64 (ast.ast-type-pool-cell-push! pool (& slice-ty))]
      [cast : i64 (fresh-var! g)]
      [address : ir.CompilerIrValue
        (uniform! g cast (ir.ir-cast cast (deref at) (MutRef -1 array) (U64)))]
      [pack : i64 (fresh-var! g)]
      [group : ir.CompilerIrValue
        (uniform!
          g
          pack
          (Pack
            pack
            (ir.compiler-ir-value-seq2 address (I64 length))
            (MutRef -1 slice)))]
      [data : i64 (fresh-var! g)]
      (var-of (& (uniform! g data (Word data group 0 (ElemPtr bytes))))))
    -1))

;; Whether an element of the array behind DATA may be at PLACE: a fixed array holds its
;; elements at its home, and the others hold them elsewhere.
(define (may-hold? [g : (& Gangs)] [data : i64] [place : (& Place)]) : bool
  (match (& (array-ref g.uniforms.slots (uniform-at g data)).instr)
    [(Word _ group _ _)
      (match (fixed-words g group 0)
        [(Some at)
          (let
            [home : Place (place-of g (& at))]
            (same-value? (& home.base) (& place.base)))]
        [(No) false])]
    [_ false]))

;; Whether the data pointers A and B may lead to one array: they have one home, or one
;; of them has none that is known. The header of an array can be read more than once, so
;; this has to answer whether two accesses meet, not a comparison of the pointers.
(define (same-array? [g : (& Gangs)] [a : i64] [b : i64]) : bool
  (or
    (= a b)
    (let
      [x : Place (home-of g a)]
      [y : Place (home-of g b)]
      (or
        (not (outside? g (& x)))
        (not (outside? g (& y)))
        (same-place? (& x) (& y))))))

;; Whether LENGTH is the length of the array behind the data pointer DATA: they are
;; the two words of one slice, or stand side by side in the header of one array.
(define (length-of?
  [g : (& Gangs)]
  [length : (& ir.CompilerIrValue)]
  [data : i64]) : bool
  (let
    [a : i64 (uniform-at g data)]
    [b : i64 (uniform-at g (var-of length))]
    (and
      (>= a 0)
      (match (& (array-ref g.uniforms.slots a).instr)
        [(Word _ x 0 (ElemPtr _))
          (match (fixed-words g x 1)
            [(Some words) (return (same-value? (& words) length))]
            [(No) (>= b 0)])]
        [_ (>= b 0)])
      (match (& (array-ref g.uniforms.slots a).instr)
        [(Word _ x 0 (ElemPtr _))
          (match (& (array-ref g.uniforms.slots b).instr)
            [(Word _ y 1 (I64)) (same-value? x y)]
            [_ false])]
        [(Load _ x (ElemPtr _))
          (match (& (array-ref g.uniforms.slots b).instr)
            [(Load _ y (I64))
              (let
                [header : Place (place-of g x)]
                (set! header.bytes (+ header.bytes 8))
                (same-place? (& header) (& (place-of g y))))]
            [_ false])]
        [_ false]))))

(define (header-load? [g : (& Gangs)] [instr : (& ir.CompilerIrInstr)]) : bool
  (match instr
    [(Load _ _ (ElemPtr _)) true]
    [(Load dst _ (I64))
      (for [i (iterator.range 0 g.uniforms.len)]
        (when
          (length-of? g (& (Var dst)) (array-ref g.uniforms.slots i).var)
          (return true)))
      false]
    [_ false]))

(define (splat!
  [g : (&mut Gangs)]
  [value : ir.CompilerIrValue]
  [ty : (& ast.AstType)]) : ir.CompilerIrValue
  (let
    [var : i64 (fresh-var! g)]
    (use! g (uniform! g var (Splat var value (register-lanes g ty) (deref ty))))))

;; --- lanes -----------------------------------------------------------------
;; The registers that the lanes of a type take, and the lanes in each of them.
(define (registers [g : (& Gangs)] [ty : (& ast.AstType)]) : i64
  (let
    [count : i64 (/ (lane-bytes ty) g.bytes)]
    (if (< count 1)
      1
      count)))

(define (register-lanes [g : (& Gangs)] [ty : (& ast.AstType)]) : i64
  (/ g.lanes (registers g ty)))

(define (value-at [g : (& Gangs)] [at : i64]) : ir.CompilerIrValue
  (array-ref g.values.slots at))

(define (add-value! [g : (&mut Gangs)] [value : ir.CompilerIrValue]) : unit
  (value_vec.push-ref! (&mut g.values) value))

;; A gang of memory in the frame for elements of TY.
(define (buffer! [g : (&mut Gangs)] [ty : (& ast.AstType)]) : ir.CompilerIrValue
  (let
    [object : i64 (fresh-var! g)]
    [address : i64 (fresh-var! g)]
    [words : i64 (/ (+ (* g.lanes (lane-bytes ty)) 7) 8)]
    (+= g.frame-words words)
    (emit! g (AddrOf address object words (deref ty)))
    (Var address)))

;; Register PART of the lanes of TY in BUFFER.
(define (buffer-part
  [g : (& Gangs)]
  [buffer : (& ir.CompilerIrValue)]
  [part : i64]
  [ty : (& ast.AstType)]) : checked.MaybeCheckedAccess
  (let
    [lanes : i64 (register-lanes g ty)]
    (checked.buffer-access
      (deref buffer)
      g.lanes
      (* part lanes)
      lanes
      (No)
      (lane-bytes ty))))

(define (load-one-lane!
  [g : (&mut Gangs)]
  [base : (& ir.CompilerIrValue)]
  [index : ir.CompilerIrValue]
  [ty : (& ast.AstType)]) : ir.CompilerIrValue
  (let
    [address : i64 (fresh-var! g)]
    [value : i64 (fresh-var! g)]
    (emit! g (Gep address (deref base) index (ir.ir-type-pack-ref ty)))
    (emit! g (Load value (Var address) (deref ty)))
    (Var value)))

(define (store-one-lane!
  [g : (&mut Gangs)]
  [base : (& ir.CompilerIrValue)]
  [lane : i64]
  [value : ir.CompilerIrValue]
  [ty : (& ast.AstType)]) : unit
  (store-at! g base (I64 lane) value ty))

(define (store-at!
  [g : (&mut Gangs)]
  [base : (& ir.CompilerIrValue)]
  [lane : ir.CompilerIrValue]
  [value : ir.CompilerIrValue]
  [ty : (& ast.AstType)]) : unit
  (let
    [address : i64 (fresh-var! g)]
    (emit! g (Gep address (deref base) lane (ir.ir-type-pack-ref ty)))
    (emit! g (StorePtr (Var address) value (deref ty)))))

;; The lanes of TY in BUFFER, as in a `Fact`.
(define (from-buffer!
  [g : (&mut Gangs)]
  [buffer : (& ir.CompilerIrValue)]
  [ty : (& ast.AstType)]) : i64
  (let
    [first : i64 g.values.len]
    (if (< (lane-bytes ty) g.bytes)
      (for [lane (iterator.range 0 g.lanes)]
        (add-value! g (load-one-lane! g buffer (I64 lane) ty)))
      (for [part (iterator.range 0 (registers g ty))]
        (match (buffer-part g buffer part ty)
          [(Some access) (add-value! g (load-lanes! g (& access) ty))]
          [(No)
            (give-up! g "a register outside its buffer")
            unit])))
    first))

;; The lanes of TY in BUFFER, which were stored one by one. Each is put into its register
;; on its own: a load of them all would wait until the last store is in the cache.
(define (from-single-stores!
  [g : (&mut Gangs)]
  [buffer : (& ir.CompilerIrValue)]
  [ty : (& ast.AstType)]) : i64
  (let
    [first : i64 g.values.len]
    [lanes : i64 (register-lanes g ty)]
    (when
      (or (< (lane-bytes ty) 4) (< (lane-bytes ty) g.bytes))
      (return (from-buffer! g buffer ty)))
    (for [part (iterator.range 0 (registers g ty))]
      (let
        [into : ir.CompilerIrValue Unit]
        (for [lane (iterator.range 0 lanes)]
          (match (checked.buffer-access
            (deref buffer)
            g.lanes
            (+ (* part lanes) lane)
            1
            (No)
            (lane-bytes ty))
            [(Some access)
              (let
                [var : i64 (fresh-var! g)]
                (emit!
                  g
                  (ir.ir-instr-gather-load
                    var
                    (deref (checked.access-data (& access)))
                    into
                    (deref (checked.access-first (& access)))
                    lane
                    lanes
                    (deref ty)))
                (set! into (Var var)))]
            [(No)
              (give-up! g "a lane outside its buffer")
              unit]))
        (add-value! g into)))
    first))

;; Put the registers AT with lanes of TY in memory.
(define (to-buffer! [g : (&mut Gangs)] [at : i64] [ty : (& ast.AstType)]) : ir.CompilerIrValue
  (let
    [buffer : ir.CompilerIrValue (buffer! g ty)]
    (for [part (iterator.range 0 (registers g ty))]
      (match (buffer-part g (& buffer) part ty)
        [(Some access)
          (emit! g (lanes-store (& access) (value-at g (+ at part)) ty))]
        [(No)
          (give-up! g "a register outside its buffer")
          unit]))
    buffer))

;; The lanes AT of FROM, one by one, each cast to TO.
(define (scalars!
  [g : (&mut Gangs)]
  [at : i64]
  [from : (& ast.AstType)]
  [to : (& ast.AstType)]) : i64
  (let
    [each : i64 at]
    (when
      (>= (lane-bytes from) g.bytes)
      (let
        [buffer : ir.CompilerIrValue (to-buffer! g at from)]
        (set! each g.values.len)
        (for [lane (iterator.range 0 g.lanes)]
          (add-value! g (load-one-lane! g (& buffer) (I64 lane) from)))))
    (when (ast.ast-type-eq? (deref from) (deref to)) (return each))
    (let
      [first : i64 g.values.len]
      (for [lane (iterator.range 0 g.lanes)]
        (let
          [var : i64 (fresh-var! g)]
          (emit!
            g
            (ir.ir-cast var (value-at g (+ each lane)) (deref from) (deref to)))
          (add-value! g (Var var))))
      first)))

;; The lanes AT of FROM as lanes of TO.
(define (convert!
  [g : (&mut Gangs)]
  [at : i64]
  [from : (& ast.AstType)]
  [to : (& ast.AstType)]) : i64
  (cond
    [(or
        (ast.ast-type-eq? (deref from) (deref to))
        (and
          (= (lane-bytes from) (lane-bytes to))
          (>= (lane-bytes from) g.bytes)
          (lane-integer? from)
          (lane-integer? to)))
      at]
    [(and
        (= (lane-bytes from) 8)
        (= (lane-bytes to) 4)
        (<= g.bytes 4)
        (lane-integer? from)
        (lane-integer? to))
      (join! g at (registers g from) from to)]
    [else
      (let
        [each : i64 (scalars! g at from to)]
        (when (< (lane-bytes to) g.bytes) (return each))
        ;; Its scalar loop is faster than the way through memory.
        (when
          (scalar-first? g)
          (give-up! g "lanes that change their width")
          (return each))
        ;; The vector is loaded right after its lanes are stored one by one, which stalls.
        ;; A scalar loop folds wider lanes faster than that.
        (when
          (> (lane-bytes to) (lane-bytes from))
          (match (& g.loop.fold)
            [(Some _)
              (give-up! g "a fold of lanes that get wider")
              (return each)]
            [(No) unit]))
        (let
          [buffer : ir.CompilerIrValue (buffer! g to)]
          (for [lane (iterator.range 0 g.lanes)]
            (store-one-lane! g (& buffer) lane (value-at g (+ each lane)) to))
          (from-single-stores! g (& buffer) to)))]))

;; COUNT registers of FROM from AT on, two by two, as half as many of TO.
(define (join!
  [g : (&mut Gangs)]
  [at : i64]
  [count : i64]
  [from : (& ast.AstType)]
  [to : (& ast.AstType)]) : i64
  (let
    [first : i64 g.values.len]
    (for [pair (iterator.range 0 (/ count 2))]
      (let
        [var : i64 (fresh-var! g)]
        (emit!
          g
          (ir.ir-instr-vector-convert
            var
            (value-at g (+ at (* 2 pair)))
            (Some (value-at g (+ at (+ (* 2 pair) 1))))
            0
            (/ (* 2 g.lanes) count)
            (deref from)
            (deref to)))
        (add-value! g (Var var))))
    first))

;; The mask of the whole gang from those of its COUNT parts from AT on.
(define (join-masks! [g : (&mut Gangs)] [at : i64] [count : i64]) : ir.CompilerIrValue
  ;; The scalar loop is faster than such a mask for small elements.
  (when
    (and (> count 1) (< g.bytes 4) (scalar-first? g))
    (give-up! g "a mask of lanes that are wider than the gang's"))
  (while (> count 1)
    (set! at (join! g at count (& (ast.AstType.Bool)) (& (ast.AstType.Bool))))
    (set! count (/ count 2)))
  (value-at g at))

;; The masks of COUNT parts of the gang that MASK is of.
(define (split-mask!
  [g : (&mut Gangs)]
  [mask : ir.CompilerIrValue]
  [count : i64]) : i64
  (let
    [at : i64 g.values.len]
    [parts : i64 1]
    (add-value! g mask)
    (while (< parts count)
      (let
        [first : i64 g.values.len]
        (+= parts parts)
        (for [part (iterator.range 0 parts)]
          (let
            [var : i64 (fresh-var! g)]
            (emit!
              g
              (ir.ir-instr-vector-convert
                var
                (value-at g (+ at (/ part 2)))
                (No)
                (% part 2)
                (/ g.lanes parts)
                (Bool)
                (Bool)))
            (add-value! g (Var var))))
        (set! at first)))
    at))

;; A mask for each of COUNT parts of the lanes MASK, in which `No` stands for all.
(define (part-masks!
  [g : (&mut Gangs)]
  [mask : (& ir.CompilerIrMaybeValue)]
  [count : i64]) : i64
  (match mask
    [(Some lanes) (split-mask! g lanes count)]
    [(No) -1]))

(define (part-mask [g : (& Gangs)] [masks : i64] [part : i64]) : ir.CompilerIrMaybeValue
  (if (< masks 0)
    (No)
    (Some (value-at g (+ masks part)))))

;; --- facts -----------------------------------------------------------------
(define (fact-of [g : (& Gangs)] [value : (& ir.CompilerIrValue)]) : Fact
  (match value
    [(Var var)
      (cond
        [(= var g.loop.index) (Linear -1 0)]
        [(< var g.loop.first-var) (Uniform (deref value))]
        [else (array-ref g.facts var)])]
    [_ (Uniform (deref value))]))

(define (set-fact! [g : (&mut Gangs)] [var : i64] [fact : Fact]) : unit
  (set! (array-ref g.facts var) fact))

;; The registers in VALUES with the lanes of FACT, whose type is TY.
(define (lanes-of! [g : (&mut Gangs)] [fact : (& Fact)] [ty : (& ast.AstType)]) : i64
  (when
    (< (lane-bytes ty) g.bytes)
    (give-up! g "a value narrower than the gang's")
    (return 0))
  (match fact
    [(Uniform value)
      (let
        [lanes : ir.CompilerIrValue (splat! g value ty)]
        [first : i64 g.values.len]
        (for [_ (iterator.range 0 (registers g ty))]
          (add-value! g lanes))
        first)]
    [(Lanes at _) at]
    [(Extended at from _) (convert! g at (& from) ty)]
    [(Linear shift offset)
      (let
        [first : ir.CompilerIrValue (base-value! g shift offset)]
        [lanes : i64 (register-lanes g ty)]
        [ids : i64 (fresh-var! g)]
        [base : i64 (fresh-var! g)]
        [sum : i64 (fresh-var! g)]
        [at : i64 g.values.len]
        (when
          (folds-pairs? g false)
          (give-up! g "a fold of the index in two lanes")
          (return 0))
        (emit! g (Splat base first lanes (I64)))
        (emit!
          g
          (ir.ir-instr-vector-bin-op
            sum
            Add
            (Var base)
            (use! g (uniform! g ids (LaneId ids lanes (I64))))
            lanes
            (I64)))
        (add-value! g (Var sum))
        (for [part (iterator.range 1 (registers g ty))]
          (let
            [step : ir.CompilerIrValue
              (splat! g (I64 (* part lanes)) (& (ast.AstType.I64)))]
            [next : i64 (fresh-var! g)]
            (emit!
              g
              (ir.ir-instr-vector-bin-op next Add (Var sum) step lanes (I64)))
            (add-value! g (Var next))))
        at)]
    [(Lane shift offset)
      (let
        [lanes : i64 (register-lanes g ty)]
        [at : i64 g.values.len]
        (for [part (iterator.range 0 (registers g ty))]
          (let
            [ids : i64 (fresh-var! g)]
            [first : i64 (+ offset (* part lanes))]
            [value : ir.CompilerIrValue
              (use! g (uniform! g ids (LaneId ids lanes (deref ty))))]
            (when (!= first 0) (set! value (add-same! g value (I64 first) ty)))
            (when (>= shift 0) (set! value (add-same! g value (Var shift) ty)))
            (add-value! g value)))
        at)]
    [(Base shift offset)
      (let
        [first : ir.CompilerIrValue (base-value! g shift offset)]
        (same-lanes! g first ty))]
    [(Picked shift offset lane)
      (let
        [first : ir.CompilerIrValue (base-value! g shift offset)]
        [var : i64 (fresh-var! g)]
        (emit! g (ir.ir-binop var Add first (use! g lane) (I64)))
        (same-lanes! g (Var var) ty))]
    [(Chosen shift offset lanes)
      (let
        [first : ir.CompilerIrValue (base-value! g shift offset)]
        [bases : i64 (same-lanes! g first ty)]
        (combine-lanes! g (& (ir.CompilerIrBinOp.Add)) bases lanes ty))]
    [_
      (give-up! g "a value with no lanes")
      0]))

;; The index of the gang's first lane plus SHIFT, a variable or -1, and OFFSET.
(define (base-value! [g : (&mut Gangs)] [shift : i64] [offset : i64]) : ir.CompilerIrValue
  (let
    [first : ir.CompilerIrValue (Var g.loop.index)]
    [offset : i64 (+ offset (* g.part g.lanes))]
    (when
      (>= shift 0)
      (let
        [var : i64 (fresh-var! g)]
        (emit! g (ir.ir-binop var Add first (use! g (Var shift)) (I64)))
        (set! first (Var var))))
    (when
      (!= offset 0)
      (let
        [var : i64 (fresh-var! g)]
        (emit! g (ir.ir-binop var Add first (I64 offset) (I64)))
        (set! first (Var var))))
    first))

;; VALUE, which the gang computed, in all lanes of TY.
(define (same-lanes!
  [g : (&mut Gangs)]
  [value : ir.CompilerIrValue]
  [ty : (& ast.AstType)]) : i64
  (let
    [var : i64 (fresh-var! g)]
    [at : i64 g.values.len]
    (emit! g (Splat var value (register-lanes g ty) (deref ty)))
    (for [_ (iterator.range 0 (registers g ty))]
      (add-value! g (Var var)))
    at))

;; The register LANES plus MORE, where both are the same in every gang.
(define (add-same!
  [g : (&mut Gangs)]
  [lanes : ir.CompilerIrValue]
  [more : ir.CompilerIrValue]
  [ty : (& ast.AstType)]) : ir.CompilerIrValue
  (let
    [step : ir.CompilerIrValue (splat! g more ty)]
    [var : i64 (fresh-var! g)]
    (use!
      g
      (uniform!
        g
        var
        (ir.ir-instr-vector-bin-op
          var
          Add
          lanes
          step
          (register-lanes g ty)
          (deref ty))))))

;; FACT as a mask.
(define (mask-of! [g : (&mut Gangs)] [fact : (& Fact)]) : ir.CompilerIrValue
  (match fact
    [(Mask value) value]
    [(Uniform value)
      (let
        [ty : ast.AstType
          (match g.bytes
            [1 (U8)]
            [2 (U16)]
            [4 (U32)]
            [_ (U64)])]
        [word : ir.CompilerIrValue
          (match value
            [(Bool set)
              (I64
                (if set
                  1
                  0))]
            [_
              (let
                [var : i64 (fresh-var! g)]
                (uniform! g var (ir.ir-cast var value (Bool) ty)))])]
        [mask : i64 (fresh-var! g)]
        (emit!
          g
          (ir.ir-instr-vector-compare
            mask
            Ne
            (splat! g word (& ty))
            (splat! g (I64 0) (& ty))
            g.lanes
            ty))
        (Var mask))]
    [_
      (give-up! g "a condition with no mask")
      Unit]))

;; --- masks -----------------------------------------------------------------
(define (mask-and!
  [g : (&mut Gangs)]
  [a : ir.CompilerIrMaybeValue]
  [b : ir.CompilerIrValue]) : ir.CompilerIrValue
  (match a
    [(No) b]
    [(Some mask)
      (let
        [var : i64 (fresh-var! g)]
        (emit! g (MaskBinOp var (And) mask b g.lanes))
        (Var var))]))

(define (mask-not! [g : (&mut Gangs)] [mask : ir.CompilerIrValue]) : ir.CompilerIrValue
  (let
    [var : i64 (fresh-var! g)]
    (emit! g (MaskNot var mask g.lanes))
    (Var var)))

(define (block-mask [g : (& Gangs)]) : ir.CompilerIrMaybeValue
  (array-ref g.masks g.block))

(define (dominates? [g : (& Gangs)] [a : i64] [b : i64]) : bool
  (while (> b a)
    (set! b (array-ref g.doms b)))
  (= a b))

(define (postdominates? [g : (& Gangs)] [a : i64] [b : i64]) : bool
  (while (< b a)
    (set! b (array-ref g.postdoms b)))
  (= a b))

;; Whether every iteration runs the open block.
(define (runs-always? [g : (& Gangs)]) : bool
  (postdominates? g g.block 1))

;; Whether BLOCK leaves by its first successor to TARGET, and by its second.
(defstruct Edges
  (yes bool)
  (no bool))

(define (block-label [g : (& Gangs)] [block : i64]) : i64
  (match (& (array-ref g.loop.blocks block))
    [(Block label _) label]))

(define (edges-to [g : (& Gangs)] [block : i64] [target : i64]) : Edges
  (match (& (array-ref g.loop.blocks block))
    [(Block _ instrs)
      (if (= instrs.len 0)
        (Edges false false)
        (let
          [ways : i64 (array-ref g.ways block)]
          [first : bool (!= (bit-and ways 1) 0)]
          [second : bool (!= (bit-and ways 2) 0)]
          (match (& (array-ref instrs.slots (- instrs.len 1)))
            [(Jump to) (Edges (and first (= to target)) false)]
            [(Branch _ yes no)
              (Edges (and first (= yes target)) (and second (= no target)))]
            [_ (Edges false false)])))]))

(define (instr-count [g : (& Gangs)] [block : i64]) : i64
  (match (& (array-ref g.loop.blocks block))
    [(Block _ instrs) instrs.len]))

(define (instr-at [g : (& Gangs)] [block : i64] [at : i64]) : ir.CompilerIrInstr
  (match (& (array-ref g.loop.blocks block))
    [(Block _ instrs)
      (owned_view.compiler-owned-element-view (& instrs.slots) at)]))

(define (successors [g : (& Gangs)] [block : i64]) : i64
  (match (& (array-ref g.loop.blocks block))
    [(Block _ instrs)
      (match (& (array-ref instrs.slots (- instrs.len 1)))
        [(Jump _) 1]
        [_ 2])]))

;; The lanes that come to the open block from BLOCK.
(define (edge-mask! [g : (&mut Gangs)] [block : i64]) : ir.CompilerIrMaybeValue
  (let
    [edges : Edges (edges-to g block (block-label g g.block))]
    (cond
      [(and edges.yes edges.no) (array-ref g.masks block)]
      [edges.yes (array-ref g.yes block)]
      [else (array-ref g.no block)])))

;; Set the lanes of the open block: those of the last block that all its paths share, if
;; that one always leads here, or all that come from its predecessors. False if no gang
;; comes here.
(define (enter-block! [g : (&mut Gangs)] [entry : ir.CompilerIrMaybeValue]) : bool
  (let
    [block : i64 g.block]
    [mask : ir.CompilerIrMaybeValue entry]
    [some : bool (= block 1)]
    (when
      (> block 1)
      (let
        [above : i64 (array-ref g.doms block)]
        (if (postdominates? g block above)
          (begin
            (set! mask (array-ref g.masks above))
            (set! some (!= (array-ref g.ways above) 0)))
          (begin
            (for [from (iterator.range 1 block)]
              (let
                [edges : Edges (edges-to g from (block-label g block))]
                (when
                  (or edges.yes edges.no)
                  (let
                    [edge : ir.CompilerIrMaybeValue (edge-mask! g from)]
                    (if (not some)
                      (set! mask edge)
                      (match mask
                        [(No) unit]
                        [(Some a)
                          (match edge
                            [(No) (set! mask (No))]
                            [(Some b)
                              (let
                                [var : i64 (fresh-var! g)]
                                (emit! g (MaskBinOp var (Or) a b g.lanes))
                                (set! mask (Some (Var var))))])]))
                    (set! some true)))))))))
    (set! (array-ref g.masks block) mask)
    (set!
      (array-ref g.ways block)
      (if some
        3
        0))
    some))

;; Fill DOMS and POSTDOMS. False if the blocks are not a region of forward branches
;; whose last one alone goes back to the header.
(define (order-blocks! [g : (&mut Gangs)]) : bool
  (let
    [count : i64 (array-length g.loop.blocks)]
    [header : i64 (block-label g 0)]
    (when (< count 2) (return false))
    (for [block (iterator.range 0 count)]
      (set! (array-ref g.ways block) 3))
    (for [block (iterator.range 1 count)]
      (let
        [dom : i64 -1]
        [back : Edges (edges-to g block header)]
        (when (!= (or back.yes back.no) (= block (- count 1))) (return false))
        (for [from (iterator.range 1 count)]
          (let
            [edges : Edges (edges-to g from (block-label g block))]
            (when
              (or edges.yes edges.no)
              (when (>= from block) (return false))
              (when (< dom 0) (set! dom from))
              (let
                [other : i64 from]
                (while (!= dom other)
                  (if (> dom other)
                    (set! dom (array-ref g.doms dom))
                    (set! other (array-ref g.doms other))))))))
        (when (and (< dom 0) (!= block 1)) (return false))
        (set! (array-ref g.doms block) dom)))
    (set! (array-ref g.postdoms (- count 1)) count)
    (for [step (iterator.range 2 count)]
      (let
        [block : i64 (- count step)]
        [dom : i64 count]
        [leaves : i64 0]
        (for [to (iterator.range (+ block 1) count)]
          (let
            [edges : Edges (edges-to g block (block-label g to))]
            (when edges.yes (+= leaves 1))
            (when edges.no (+= leaves 1))
            (when
              (or edges.yes edges.no)
              (when (= dom count) (set! dom to))
              (let
                [other : i64 to]
                (while (!= dom other)
                  (if (< dom other)
                    (set! dom (array-ref g.postdoms dom))
                    (set! other (array-ref g.postdoms other))))))))
        (when (!= leaves (successors g block)) (return false))
        (set! (array-ref g.postdoms block) dom)))
    true))

;; --- checks and accesses ---------------------------------------------------
(define (add-check! [g : (&mut Gangs)] [check : Check]) : unit
  (for [i (iterator.range 0 g.checks.len)]
    (let
      [other : Check (array-ref g.checks.slots i)]
      (when
        (and
          (same-value? (& check.length) (& other.length))
          (= check.uniform other.uniform)
          (same-value? (& check.index) (& other.index))
          (= check.shift other.shift)
          (= check.offset other.offset))
        (return unit))))
  (check_vec.push-ref! (&mut g.checks) check))

;; An index that no other fact describes: lanes AT of a type, extended to 64 bits.
(defenum Index
  (No)
  (Some i64 ast.AstType))

(define (scattered [index : (& Fact)]) : Index
  (match index
    [(Lanes at ty)
      (if (= (lane-bytes (& ty)) 8)
        (Some at ty)
        (No))]
    [(Extended at from ty)
      (if (= (lane-bytes (& ty)) 8)
        (Some at from)
        (No))]
    [_ (No)]))

;; The last element that an index of TY can name in an array of LENGTH, which is not 0,
;; as the unsigned type of that size. The index is past it as such a number if it is
;; negative, too.
(define (last-element!
  [g : (&mut Gangs)]
  [length : ir.CompilerIrValue]
  [ty : (& ast.AstType)]
  [unsigned : (& ast.AstType)]) : ir.CompilerIrValue
  (let
    [var : i64 (fresh-var! g)]
    [last : ir.CompilerIrValue
      (uniform! g var (ir.ir-binop var Sub length (I64 1) (I64)))]
    [bits : i64
      (-
        (* 8 (lane-bytes ty))
        (if (ir.ir-type-ref-unsigned? ty)
          0
          1))]
    (when (= (lane-bytes ty) 8) (return last))
    (let
      [most : ir.CompilerIrValue (I64 (- (shl 1 bits) 1))]
      [less : i64 (fresh-var! g)]
      [fits : ir.CompilerIrValue
        (uniform! g less (ir.ir-binop less Le last most (I64)))]
      [least : i64 (fresh-var! g)]
      [bound : ir.CompilerIrValue
        (uniform! g least (ir.ir-instr-select least fits last most 0 (I64)))]
      [narrow : i64 (fresh-var! g)]
      (uniform! g narrow (ir.ir-cast narrow bound (I64) (deref unsigned))))))

;; Whether the lanes AT of FROM are best compared one by one: they are scalars already, or
;; SSE2 would have to, which compares no 64-bit lanes and takes long to get any lane out of a
;; register.
(define (checks-each? [g : (&mut Gangs)] [at : i64] [from : (& ast.AstType)]) : bool
  (or
    (< (lane-bytes from) g.bytes)
    (match (& g.loop.backend)
      [(Avx512) false]
      [(Sse2)
        (or
          (= (lane-bytes from) 8)
          (match (loaded-elements! g at from)
            [(Some _) true]
            [(No) false]))]
      [_ (= (lane-bytes from) 8)])))

;; A check of lanes one by one while it is emitted: against BOUND, with the lanes that are
;; done in VALUES from FIRST on, or -1 if there is nothing to check.
(defstruct EachCheck
  (bound ir.CompilerIrValue)
  (leave i64)
  (first i64))

;; Take the check that waits.
(define (take-waiting! [g : (&mut Gangs)]) : LaneCheck
  (replace! g.waiting (LaneCheck Unit -1 (I64) -1)))

;; Start the check WAITING, if it is one.
(define (start-check! [g : (&mut Gangs)] [waiting : (& LaneCheck)]) : EachCheck
  (when (< waiting.index 0) (return (EachCheck Unit -1 -1)))
  (let
    [bound : ir.CompilerIrValue (use! g (copy-value (& waiting.length)))]
    [first : i64 g.values.len]
    (for [lane (iterator.range 0 g.lanes)]
      (add-value! g Unit))
    (EachCheck bound (leave-label! g) first)))

;; Lane LANE of INDEXES, in 64 bits. The gang leaves here if CHECK finds it past the bound.
(define (checked-lane!
  [g : (&mut Gangs)]
  [check : (& EachCheck)]
  [indexes : (& Scalars)]
  [lane : i64]) : ir.CompilerIrValue
  (let
    [index : ir.CompilerIrValue (index-lane! g indexes lane)]
    (when (< check.first 0) (return index))
    (let
      [past : i64 (fresh-var! g)]
      [next : i64 (fresh-label! g "foreach_gang_checked")]
      (set!
        (array-ref g.values.slots (+ check.first lane))
        (copy-value (& index)))
      (emit!
        g
        (ir.ir-binop
          past
          Ge
          (copy-value (& index))
          (copy-value (& check.bound))
          (U64)))
      (end-block! g (Branch (Var past) check.leave next) next)
      index)))

;; A few of the lanes AT of FROM stay in registers after CHECK for more loads. The rest is
;; read again.
(define (finish-check!
  [g : (&mut Gangs)]
  [check : (& EachCheck)]
  [at : i64]
  [from : (& ast.AstType)]) : unit
  (when
    (and
      (>= check.first 0)
      (<=
        g.lanes
        (if (= (lane-bytes from) 8)
          8
          4)))
    (for [i (iterator.range 0 g.scalars.len)]
      (when
        (and
          (= (array-ref g.scalars.slots i).index at)
          (ast.ast-type-eq? (array-ref g.scalars.slots i).ty (deref from)))
        (set! (array-ref g.scalars.slots i).lanes check.first)
        (return unit)))
    (scalars_vec.push-ref!
      (&mut g.scalars)
      (Scalars at (deref from) Unit check.first (No) -1))))

;; Emit the check that waits, in front of anything but the load that it is for.
(define (check-waiting! [g : (&mut Gangs)]) : unit
  (when
    (>= g.waiting.index 0)
    (let
      [waiting : LaneCheck (take-waiting! g)]
      [indexes : Scalars (index-lanes! g waiting.index (& waiting.ty))]
      [check : EachCheck (start-check! g (& waiting))]
      (for [lane (iterator.range 0 g.lanes)]
        (checked-lane! g (& check) (& indexes) lane))
      (finish-check! g (& check) waiting.index (& waiting.ty)))))

(define (unsigned-of [bytes : i64]) : ast.AstType
  (match bytes
    [1 (U8)]
    [2 (U16)]
    [4 (U32)]
    [_ (U64)]))

;; Whether the lanes A of the unsigned type TY are above B. Without AVX-512 there are only
;; signed compares, so the lowest number moves to where the lowest signed one is.
(define (above-lanes!
  [g : (&mut Gangs)]
  [a : i64]
  [b : ir.CompilerIrValue]
  [ty : (& ast.AstType)]) : i64
  (match (& g.loop.backend)
    [(Avx512) (compare-lanes! g Gt a (lanes-of! g (& (Uniform b)) ty) ty)]
    [_
      (let
        [signed : ast.AstType
          (match (lane-bytes ty)
            [1 (I8)]
            [2 (I16)]
            [4 (I32)]
            [_ (I64)])]
        [low : ir.CompilerIrValue (I64 (shl -1 (- (* 8 (lane-bytes ty)) 1)))]
        [xor : ir.CompilerIrBinOp (BitXor)]
        [moved : i64 (fresh-var! g)]
        [bound : ir.CompilerIrValue
          (uniform! g moved (ir.ir-binop moved BitXor b low (deref (& signed))))]
        [lows : i64 (lanes-of! g (& (Uniform low)) (& signed))]
        [from-low : i64 (combine-lanes! g (& xor) a lows (& signed))]
        [bounds : i64 (lanes-of! g (& (Uniform bound)) (& signed))]
        (compare-lanes! g Gt from-low bounds (& signed)))]))

;; Leave the gang if the index AT, lanes of FROM, is not below LENGTH in one that runs
;; the open block. An array with no element is left to the scalar loop.
(define (check-index!
  [g : (&mut Gangs)]
  [at : i64]
  [from : (& ast.AstType)]
  [length : ir.CompilerIrValue]) : unit
  (for [i (iterator.range 0 g.lane-checks.len)]
    (let
      [old : LaneCheck (array-ref g.lane-checks.slots i)]
      (when
        (and
          (= old.index at)
          (ast.ast-type-eq? old.ty (deref from))
          (same-value? (& old.length) (& length))
          (dominates? g old.block g.block))
        (return unit))))
  (when
    (checks-each? g at from)
    (set! g.waiting (LaneCheck (copy-value (& length)) at (deref from) g.block))
    (lane_check_vec.push-ref!
      (&mut g.lane-checks)
      (LaneCheck length at (deref from) g.block))
    (return unit))
  (add-check! g (Check length true (I64 0) -1 0))
  (let
    [narrow : bool (< (lane-bytes from) g.bytes)]
    [ty : ast.AstType
      (if narrow
        (ast.AstType.I64)
        (deref from))]
    [lanes : i64
      (if narrow
        (convert! g at from (& ty))
        at)]
    [unsigned : ast.AstType (unsigned-of (lane-bytes (& ty)))]
    [last : ir.CompilerIrValue
      (last-element! g (copy-value (& length)) (& ty) (& unsigned))]
    [bad : i64 (above-lanes! g lanes last (& unsigned))]
    (check-lanes! g (join-masks! g bad (registers g (& unsigned))))
    (lane_check_vec.push-ref!
      (&mut g.lane-checks)
      (LaneCheck length at (deref from) g.block))))

;; Leave the gang if the number of a lane, AT in 64-bit registers, is not one of the gang's.
(define (check-chosen! [g : (&mut Gangs)] [at : i64]) : unit
  (let
    [ty : ast.AstType (I64)]
    [count : i64 (registers g (& ty))]
    [others : i64 (lanes-of! g (& (Uniform (I64 (- 0 g.lanes)))) (& ty))]
    [zero : i64 (lanes-of! g (& (Uniform (I64 0))) (& ty))]
    [lanes : i64 (register-lanes g (& ty))]
    [and-others : ir.CompilerIrBinOp (BitAnd)]
    ;; One compare does for all registers if all lanes run.
    (match (block-mask g)
      [(No)
        (let
          [all : ir.CompilerIrValue (value-at g at)]
          [good : i64 (fresh-var! g)]
          [every : i64 (fresh-var! g)]
          [next : i64 (fresh-label! g "foreach_gang_checked")]
          [leave : i64 (leave-label! g)]
          (for [part (iterator.range 1 count)]
            (set!
              all
              (packed!
                g
                (& (ir.CompilerIrBinOp.BitOr))
                all
                (value-at g (+ at part))
                (& ty))))
          (set! all (packed! g (& and-others) all (value-at g others) (& ty)))
          (emit!
            g
            (ir.ir-instr-vector-compare good Eq all (value-at g zero) lanes ty))
          (emit! g (MaskReduce every All (Var good) lanes))
          (end-block! g (Branch (Var every) next leave) next))]
      [(Some _)
        (let
          [bits : i64 (combine-lanes! g (& and-others) at others (& ty))]
          [bad : i64 (compare-lanes! g Ne bits zero (& ty))]
          (check-lanes! g (join-masks! g bad count)))])))

;; How many lanes a gang of the tail runs.
(define (lanes-left! [g : (&mut Gangs)]) : ir.CompilerIrValue
  (let
    [var : i64 (fresh-var! g)]
    (emit!
      g
      (ir.ir-binop var Sub (copy-value (& g.loop.end)) (Var g.loop.index) (I64)))
    (Var var)))

;; Compare the number INDEX of a lane with how many the gang runs. Every gang but the
;; tail runs all of them, and scalar lowering compares INDEX with that first.
(define (check-left! [g : (&mut Gangs)] [index : (& Fact)]) : unit
  (match (checked.gang-active (& g.guards))
    [(No) (return unit)]
    [(Some _) unit])
  (match index
    [(Uniform lane)
      (let
        [past : i64 (fresh-var! g)]
        [next : i64 (fresh-label! g "foreach_gang_checked")]
        [leave : i64 (leave-label! g)]
        [left : ir.CompilerIrValue (lanes-left! g)]
        (emit! g (ir.ir-binop past Ge (use! g lane) left (U64)))
        (end-block! g (Branch (Var past) leave next) next))]
    [_
      (let
        [ty : ast.AstType (I64)]
        [at : i64 (lanes-of! g index (& ty))]
        [left : ir.CompilerIrValue (lanes-left! g)]
        [bound : i64 (same-lanes! g left (& ty))]
        (when (gave-up? g) (return unit))
        (let
          [bad : i64 (compare-lanes! g Ge at bound (& ty))]
          (check-lanes! g (join-masks! g bad (registers g (& ty))))))]))

;; Whether INDEX is the number of a lane of the gang, if LENGTH is how many it has. The
;; gang then has left if it is not.
(define (lane-check!
  [g : (&mut Gangs)]
  [index : (& Fact)]
  [length : (& ir.CompilerIrValue)]) : bool
  (unless (= (literal-of length -1) g.lanes) (return false))
  (match index
    [(Lane shift offset) (when (and (< shift 0) (= offset 0)) (return true))]
    [(or (Lanes _ _) (Extended _ _ _)) unit]
    [_ (return false)])
  (let
    [at : i64 (lanes-of! g index (& (ast.AstType.I64)))]
    (when (gave-up? g) (return true))
    (i64_vec.push-ref! (&mut g.chosen) at)
    (check-chosen! g at)
    true))

(define (bounds-check!
  [g : (&mut Gangs)]
  [index : (& Fact)]
  [length : (& Fact)]) : unit
  (match length
    [(Left)
      (check-left! g index)
      (return unit)]
    [(Uniform len) (when (lane-check! g index (& len)) (return unit))]
    [_ unit])
  (match length
    [(Uniform len)
      (let
        [check : Check
          (match index
            [(Uniform at) (Check len true at -1 0)]
            [(or (Linear shift offset) (Base shift offset)
                 (Picked shift offset _) (Chosen shift offset _))
              ;; The lane of a pick is compared with the gang: all of its elements
              ;; have to be in the array.
              (Check len false Unit shift offset)]
            ;; The guard compares the last lane, for the tail too.
            [(Lane -1 offset)
              (when
                (< offset 0)
                (give-up! g "a lane below its gang")
                (return unit))
              (Check len true (I64 (+ offset (- g.lanes 1))) -1 0)]
            [_
              (match (scattered index)
                [(Some at from)
                  (check-index! g at (& from) len)
                  (set! g.latest (Check len false (I64 at) -1 0))
                  (return unit)]
                [(No)
                  (give-up! g "a check of a computed index")
                  (return unit)])])]
        (set! g.latest check)
        (add-check! g check))]
    [_
      (give-up! g "a check against a varying length")
      unit]))

;; Whether CHECK compares the element at INDEX in every lane, or the one at the gang's
;; index if that is `Unit`. A `bounds-check!` of lanes has where they are for INDEX.
(define (same-element?
  [check : (& Check)]
  [index : (& ir.CompilerIrValue)]
  [shift : i64]
  [offset : i64]) : bool
  (if check.uniform
    (same-value? (& check.index) index)
    (and
      (same-value? (& check.index) index)
      (= check.shift shift)
      (= check.offset offset))))

;; Whether the loop compares this element of DATA with the length of its array. The
;; element is the one at INDEX in every lane, or at the gang's index if that is `Unit`.
(define (checked-element?
  [g : (& Gangs)]
  [data : i64]
  [index : (& ir.CompilerIrValue)]
  [shift : i64]
  [offset : i64]) : bool
  (for [i (iterator.range 0 g.checks.len)]
    (let
      [check : Check (array-ref g.checks.slots i)]
      (when
        (and
          (same-element? (& check) index shift offset)
          (length-of? g (& check.length) data))
        (return true))))
  false)

;; The data pointer DATA for the open gang. The masked tail reads a slice's again, since
;; one kept from before the loop would take a register all through it.
(define (gang-data! [g : (&mut Gangs)] [data : i64]) : ir.CompilerIrValue
  (let
    [at : i64 (uniform-at g data)]
    (when
      (and
        (>= at 0)
        (match (checked.gang-active (& g.guards))
          [(Some _) true]
          [(No) false]))
      (match (& (array-ref g.uniforms.slots at).instr)
        [(Word _ group index ty)
          (let
            [var : i64 (array-ref g.uniforms.slots at).tail]
            (when
              (< var 0)
              (set! var (fresh-var! g))
              (emit! g (Word var group index ty))
              (set! (array-ref g.uniforms.slots at).tail var))
            (return (Var var)))]
        [_ unit]))
    (Var data)))

;; The elements that the open gang loads or stores.
(define (gang-access!
  [g : (&mut Gangs)]
  [data : i64]
  [shift : i64]
  [offset : i64]
  [ty : (& ast.AstType)]) : checked.MaybeCheckedAccess
  (unless
    (checked-element? g data (& Unit) shift offset)
    (give-up! g "an access without a check")
    (return (No)))
  (checked.guarded-arrays-add-at! (&mut g.guards) (Var data) shift offset)
  (mark-used! g shift)
  (mark-used! g data)
  (let
    ;; The guard holds every lane of a full gang, so one that is read lane by lane, which
    ;; has no masked tail, needs no mask.
    [active : ir.CompilerIrMaybeValue
      (if (< (lane-bytes ty) g.bytes)
        (No)
        (block-mask g))]
    [pointer : ir.CompilerIrValue (gang-data! g data)]
    [element : checked.GangElement
      (checked.gang-element-at!
        (& g.guards)
        (&mut g.body)
        (&mut g.next-var)
        shift
        offset)]
    (if (= g.copies 1)
      (checked.guard-access
        (& element)
        (Var data)
        pointer
        active
        (lane-bytes ty))
      (match (checked.guard-access
        (& element)
        (Var data)
        pointer
        (No)
        (lane-bytes ty))
        [(No) (No)]
        [(Some group)
          (Some
            (checked.access-group-part!
              (& group)
              (&mut g.body)
              (&mut g.next-var)
              g.part
              g.lanes
              active
              (deref ty)))]))))

;; Part PART of the lanes of ACCESS, whose masks for all parts MASKS has.
(define (access-part!
  [g : (&mut Gangs)]
  [access : (& checked.CheckedAccess)]
  [masks : i64]
  [part : i64]
  [ty : (& ast.AstType)]) : checked.CheckedAccess
  (let
    [active : ir.CompilerIrMaybeValue (part-mask g masks part)]
    (checked.access-part
      access
      (&mut g.body)
      (&mut g.next-var)
      part
      (register-lanes g ty)
      active)))

;; Load the elements of ACCESS.
(define (load-lanes!
  [g : (&mut Gangs)]
  [access : (& checked.CheckedAccess)]
  [ty : (& ast.AstType)]) : ir.CompilerIrValue
  (let
    [var : i64 (fresh-var! g)]
    [data : ir.CompilerIrValue (deref (checked.access-data access))]
    [first : ir.CompilerIrValue (deref (checked.access-first access))]
    [lanes : i64 (checked.access-lanes access)]
    (emit!
      g
      (match (checked.access-active access)
        [(No) (ir.ir-vector-load var data first lanes (deref ty))]
        [(Some mask)
          (ir.ir-instr-predicated-load var data first mask lanes (deref ty))]))
    (Var var)))

;; The store of VALUE to the elements of ACCESS.
(define (lanes-store
  [access : (& checked.CheckedAccess)]
  [value : ir.CompilerIrValue]
  [ty : (& ast.AstType)]) : ir.CompilerIrInstr
  (let
    [data : ir.CompilerIrValue (deref (checked.access-data access))]
    [first : ir.CompilerIrValue (deref (checked.access-first access))]
    [lanes : i64 (checked.access-lanes access)]
    (match (checked.access-active access)
      [(No) (ir.ir-instr-vector-store data first value lanes (deref ty))]
      [(Some mask)
        (ir.ir-instr-predicated-store data first value mask lanes (deref ty))])))

;; The lanes AT of TY.
(define (lanes-fact [g : (& Gangs)] [at : i64] [ty : (& ast.AstType)]) : Fact
  (if (< (lane-bytes ty) g.bytes)
    (Each at (deref ty))
    (Lanes at (deref ty))))

;; Load the lanes of ACCESS, which is a whole gang's, one by one.
(define (load-each!
  [g : (&mut Gangs)]
  [access : (& checked.CheckedAccess)]
  [ty : (& ast.AstType)]) : i64
  (let
    [first : i64 g.values.len]
    (set! g.scalar-tail true)
    (for [lane (iterator.range 0 g.lanes)]
      (let
        [one : checked.CheckedAccess
          (checked.access-part
            access
            (&mut g.body)
            (&mut g.next-var)
            lane
            1
            (No))]
        (add-value!
          g
          (load-one-lane!
            g
            (checked.access-data (& one))
            (deref (checked.access-first (& one)))
            ty))))
    first))

;; Load the lanes of ACCESS, which is a gang's, as in a `Fact`.
(define (load-parts!
  [g : (&mut Gangs)]
  [access : (& checked.CheckedAccess)]
  [ty : (& ast.AstType)]) : i64
  (if (< (lane-bytes ty) g.bytes)
    (load-each! g access ty)
    (let
      [count : i64 (registers g ty)]
      [masks : i64 (part-masks! g (checked.access-active access) count)]
      [first : i64 g.values.len]
      (for [part (iterator.range 0 count)]
        (add-value!
          g
          (load-lanes! g (& (access-part! g access masks part ty)) ty)))
      first)))

(define (load-element!
  [g : (&mut Gangs)]
  [data : i64]
  [shift : i64]
  [offset : i64]
  [ty : (& ast.AstType)]) : Fact
  (access_vec.push-ref!
    (&mut g.accesses)
    (Access
      data
      (Place Unit 0)
      false
      shift
      offset
      false
      (not (runs-always? g))
      -1
      false))
  (for [i (iterator.range 0 g.loads.len)]
    (let
      [old : Loaded (array-ref g.loads.slots i)]
      (when
        (and
          (= old.data data)
          (= old.shift shift)
          (= old.offset offset)
          (dominates? g old.block g.block))
        (return (lanes-fact g old.value ty)))))
  (match (gang-access! g data shift offset ty)
    [(No) (unsupported! g "an access that the guard does not hold")]
    [(Some access)
      (let
        [value : i64 (load-parts! g (& access) ty)]
        (loaded_vec.push-ref!
          (&mut g.loads)
          (Loaded data shift offset g.block value))
        (lanes-fact g value ty))]))

(define (store-element!
  [g : (&mut Gangs)]
  [data : i64]
  [shift : i64]
  [offset : i64]
  [value : (& Fact)]
  [ty : (& ast.AstType)]) : unit
  (let
    [lanes : i64 (lanes-of! g value ty)]
    [count : i64 (registers g ty)]
    (when (gave-up? g) (return unit))
    (access_vec.push-ref!
      (&mut g.accesses)
      (Access
        data
        (Place Unit 0)
        false
        shift
        offset
        true
        (not (runs-always? g))
        -1
        false))
    (match (gang-access! g data shift offset ty)
      [(No)
        (give-up! g "an access that the guard does not hold")
        unit]
      [(Some access)
        (let
          [masks : i64 (part-masks! g (checked.access-active (& access)) count)]
          (for [part (iterator.range 0 count)]
            (let
              [one : checked.CheckedAccess
                (access-part! g (& access) masks part ty)]
              (i64_vec.push-ref! (&mut g.spare) g.body.len)
              (let
                [old : ir.CompilerIrValue (load-lanes! g (& one) ty)]
                (ir.compiler-ir-instr-builder-push!
                  (&mut g.saved)
                  (lanes-store (& one) old ty)))
              (emit! g (lanes-store (& one) (value-at g (+ lanes part)) ty)))))])
    (forget-loads! g data)))

;; Drop the loads that a store to the array behind DATA may have changed.
(define (forget-loads! [g : (&mut Gangs)] [data : i64]) : unit
  (let
    [kept : i64 0]
    (for [i (iterator.range 0 g.loads.len)]
      (let
        [load : Loaded (array-ref g.loads.slots i)]
        (unless
          (same-array? g load.data data)
          (set! (array-ref g.loads.slots kept) load)
          (+= kept 1))))
    (set! g.loads.len kept)))

;; Where a gang that fails a check here goes: to the scalar loop, by way of a block that
;; puts back what the gang stored.
(define (leave-label! [g : (&mut Gangs)]) : i64
  (let
    [scalar : i64 (block-label g 0)]
    [instrs : ir.CompilerIrInstrBuilder (ir.compiler-ir-instr-builder-new)]
    (when (> (array-length g.sums) 0) (return g.folded))
    (when (= g.saved.len 0) (return scalar))
    (for [step (iterator.range 1 (+ g.saved.len 1))]
      (ir.compiler-ir-instr-builder-push!
        (&mut instrs)
        (owned_view.compiler-owned-element-view
          (& g.saved.slots)
          (- g.saved.len step))))
    (ir.compiler-ir-instr-builder-push! (&mut instrs) (Jump scalar))
    (let
      [restore : i64 (fresh-label! g "foreach_gang_restore")]
      (ir.compiler-ir-block-builder-push!
        (&mut g.restores)
        (ir.CompilerIrBlock.Block
          restore
          (ir.compiler-ir-instr-builder-to-seq instrs)))
      restore)))

;; Leave the gang for the scalar loop if a lane of BAD that runs the open block is set.
(define (check-lanes! [g : (&mut Gangs)] [bad : ir.CompilerIrValue]) : unit
  (let
    [failed : ir.CompilerIrValue (mask-and! g (block-mask g) bad)]
    [any : i64 (fresh-var! g)]
    [next : i64 (fresh-label! g "foreach_gang_checked")]
    [leave : i64 (leave-label! g)]
    (emit! g (MaskReduce any Any failed g.lanes))
    (end-block! g (Branch (Var any) leave next) next)))

;; Whether A and B may reach one element or one place. One of them is a store, and so
;; has DATA.
(define (may-meet? [g : (& Gangs)] [a : (& Access)] [b : (& Access)]) : bool
  (cond
    [(< a.data 0) (may-hold? g b.data (& a.place))]
    [(< b.data 0) (may-hold? g a.data (& b.place))]
    [else (same-array? g a.data b.data)]))

;; A gang runs an access for all of its lanes before the next access, so a pair on one
;; element is out of order if the later one is 1 to LANES - 1 elements ahead. Two masked
;; stores at different offsets are no such pair at any distance: SPEC section 5.15
;; rejects them. A load across lanes takes the value from before the store, as in
;; `hold-elements!`.
(define (reorders? [g : (&mut Gangs)]) : bool
  (for [i (iterator.range 0 g.accesses.len)]
    (for [j (iterator.range (+ i 1) g.accesses.len)]
      (let
        [a : Access (array-ref g.accesses.slots i)]
        [b : Access (array-ref g.accesses.slots j)]
        [ahead : i64 (- b.offset a.offset)]
        (when
          (and
            (or a.store b.store)
            (or
              a.uniform
              b.uniform
              (!= a.shift b.shift)
              (and a.store b.store a.masked b.masked (!= ahead 0))
              (and (> ahead 0) (< ahead g.lanes)))
            (may-meet? g (& a) (& b)))
          (if (and
            (>= a.across 0)
            (= a.data b.data)
            (< b.shift 0)
            (= b.offset 0)
            (or a.scattered (and (< a.shift 0) (= a.offset 0))))
            (unless
              (held? g a.across)
              (i64_vec.push-ref! (&mut g.held) a.across))
            (return true))))))
  false)

;; Whether INSTR may change memory: each one that is not known to leave it alone.
(define (may-write? [instr : (& ir.CompilerIrInstr)]) : bool
  (match instr
    [(or (Mov _ _ _) (Gep _ _ _ _) (Cast _ _ _ _) (BinOp _ _ _ _ _)
         (UnOp _ _ _ _) (Phi _ _ _) (Word _ _ _ _) (Load _ _ _)
         (BoundsCheck _ _ _) (Jump _) (Branch _ _ _))
      false]
    [_ true]))

;; Whether a loop that asks for its lanes has an access that no gang has seen. The scalar
;; loop runs one lane after the other, but every lane of such a gang reads before any of
;; them stores. These ways lead to the scalar loop with lanes that a gang should run:
;; - the guard in front of the gangs fails, or too few lanes are left for a gang,
;; - a check in a gang fails, which first puts back what the gang stored,
;; - a gang meets the way of `takes-one-way!` that it doesn't run, and puts it back, too.
;; Each of them is safe because the scalar loop gives the lanes what a gang would:
;; `reorders?` finds no lane that reads what one before it stores, except for the loads
;; that `hold-elements!` gives the old element. That holds for the accesses that a gang
;; has logged, and a gang logs nothing in a block that it doesn't run. So such a block
;; may have no store or call, and no load if anything in the loop stores. The
;; give-ups of `scalar-first?` are for loops that may run without gangs, and a gang that
;; decides an `all` or `any` leaves the loop for good.
(define (skips-access? [g : (& Gangs)]) : bool
  (let
    [loads : bool false]
    [changes : bool false]
    [skipped : bool false]
    (when (= g.loop.gang 0) (return false))
    (for [block (iterator.range 1 (array-length g.loop.blocks))]
      (for [i (iterator.range 0 (instr-count g block))]
        (let
          [instr : ir.CompilerIrInstr (instr-at g block i)]
          [skips : bool (= (array-ref g.ways block) 0)]
          (when
            (may-write? (& instr))
            (set! changes true)
            (when skips (set! skipped true)))
          (match instr
            [(Load _ _ _) (when skips (set! loads true))]
            [_ unit]))))
    (or skipped (and loads changes))))

;; --- instructions ----------------------------------------------------------
(define (ast-op [op : (& ir.CompilerIrBinOp)]) : ast.AstBinOp
  (match op
    [(Add) (Add)]
    [(Sub) (Sub)]
    [(Mul) (Mul)]
    [(Mod) (Mod)]
    [(Eq) (Eq)]
    [(Ne) (Ne)]
    [(Lt) (Lt)]
    [(Le) (Le)]
    [(Gt) (Gt)]
    [(Ge) (Ge)]
    [(And) (And)]
    [(Or) (Or)]
    [(BitAnd) (BitAnd)]
    [(BitOr) (BitOr)]
    [(BitXor) (BitXor)]
    [_
      (cond
        [(ir.compiler-ir-binop-shl? op) (Shl)]
        [(ir.compiler-ir-binop-shr? op) (Shr)]
        [else (Div)])]))

;; Whether the backend has OP for lanes of TY.
(define (packed?
  [g : (& Gangs)]
  [op : (& ir.CompilerIrBinOp)]
  [ty : (& ast.AstType)]) : bool
  (match (numeric.compiler-spmd-numeric-binary-decision
    (deref ty)
    (ir.compiler-ir-binop-result-type op (deref ty))
    (MaskedControl)
    (copy-backend (& g.loop.backend))
    (ast-op op)).strategy
    [(or (NativePacked) (OwnedVectorExpansion)) true]
    [(CheckedActiveLaneExpansion) (ir.compiler-ir-binop-shift? op)]
    [_ false]))

;; Compare the lanes A and B of TY. The masks of the registers are in VALUES.
(define (compare-lanes!
  [g : (&mut Gangs)]
  [op : ir.CompilerIrBinOp]
  [a : i64]
  [b : i64]
  [ty : (& ast.AstType)]) : i64
  (let
    [first : i64 g.values.len]
    (for [part (iterator.range 0 (registers g ty))]
      (let
        [var : i64 (fresh-var! g)]
        (emit!
          g
          (ir.ir-instr-vector-compare
            var
            op
            (value-at g (+ a part))
            (value-at g (+ b part))
            (register-lanes g ty)
            (deref ty)))
        (add-value! g (Var var))))
    first))

;; X OP Y in the lanes of a register of TY. It has no effect, and the gang is one straight run of code, so
;; an equal operation before it serves, whatever lanes ran there.
(define (packed!
  [g : (&mut Gangs)]
  [op : (& ir.CompilerIrBinOp)]
  [x : ir.CompilerIrValue]
  [y : ir.CompilerIrValue]
  [ty : (& ast.AstType)]) : ir.CompilerIrValue
  (let
    [key : i64 (operands-key (& x) (& y))]
    [older : i64 (key_map.get-value-or (& g.computed-keys) key -1)]
    [i : i64 older]
    [var : i64 (fresh-var! g)]
    (while (>= i 0)
      (let
        [old : Computed (array-ref g.computed.slots i)]
        (when
          (and
            (same-value? (& old.x) (& x))
            (same-value? (& old.y) (& y))
            (string.eq
              (ir.compiler-ir-binop-name (& old.op))
              (ir.compiler-ir-binop-name op))
            (ast.ast-type-eq? old.ty (deref ty)))
          (return (Var old.var)))
        (set! i old.older)))
    (key_map.insert-ref! (&mut g.computed-keys) key g.computed.len)
    (computed_vec.push-ref!
      (&mut g.computed)
      (Computed (deref op) x y (deref ty) var older))
    (emit!
      g
      (ir.ir-instr-vector-bin-op
        var
        (deref op)
        x
        y
        (register-lanes g ty)
        (deref ty)))
    (Var var)))

(define (combine-lanes!
  [g : (&mut Gangs)]
  [op : (& ir.CompilerIrBinOp)]
  [a : i64]
  [b : i64]
  [ty : (& ast.AstType)]) : i64
  (let
    [first : i64 g.values.len]
    (for [part (iterator.range 0 (registers g ty))]
      (let
        [value : ir.CompilerIrValue
          (packed! g op (value-at g (+ a part)) (value-at g (+ b part)) ty)]
        (add-value! g value)))
    first))

(define (shift!
  [g : (&mut Gangs)]
  [op : (& ir.CompilerIrBinOp)]
  [value : (& Fact)]
  [count : (& Fact)]
  [ty : (& ast.AstType)]) : Fact
  (let
    [count-ty : ast.AstType (ir.compiler-ir-binop-shift-count-type op)]
    [width : i64 (* 8 (lane-bytes ty))]
    [amount : i64 0]
    [same-width : bool (= (lane-bytes (& count-ty)) (lane-bytes ty))]
    (match count
      [(Uniform n)
        (let
          [literal : i64 (literal-of n -1)]
          [narrow : ir.CompilerIrValue n]
          (when
            (or (< literal 0) (>= literal width))
            (let
              [wide : i64 (fresh-var! g)]
              (add-check!
                g
                (Check
                  (I64 width)
                  true
                  (uniform! g wide (ir.ir-cast wide narrow count-ty (I64)))
                  -1
                  0))))
          (when
            (and (< literal 0) (!= (lane-bytes (& count-ty)) (lane-bytes ty)))
            (let
              [cast : i64 (fresh-var! g)]
              (set!
                narrow
                (uniform! g cast (ir.ir-cast cast narrow count-ty (deref ty))))))
          (set! amount (lanes-of! g (& (Uniform narrow)) ty)))]
      [_
        (when
          (folds-pairs? g true)
          (return (unsupported! g "an extreme of two lanes with a shift each")))
        (set! amount (lanes-of! g count (& count-ty)))
        (when (gave-up? g) (return (Unknown)))
        (let
          [unsigned : ast.AstType (unsigned-of (lane-bytes (& count-ty)))]
          [bad : i64
            (compare-lanes!
              g
              Ge
              amount
              (lanes-of! g (& (Uniform (I64 width))) (& unsigned))
              (& unsigned))]
          (check-lanes! g (join-masks! g bad (registers g (& unsigned)))))
        (unless same-width (set! amount (convert! g amount (& count-ty) ty)))])
    (let
      [lanes : i64 (lanes-of! g value ty)]
      (when (gave-up? g) (return (Unknown)))
      (Lanes (combine-lanes! g op lanes amount ty) (deref ty)))))

(define (linear-sum!
  [g : (&mut Gangs)]
  [shift : i64]
  [offset : i64]
  [op : (& ir.CompilerIrBinOp)]
  [value : ir.CompilerIrValue]
  [dst : i64]) : Fact
  (let
    [minus : bool
      (match op
        [(Sub) true]
        [_ false])]
    (match value
      [(I64 n)
        (if (or (> n offset-limit) (< n (- 0 offset-limit)))
          (unsupported! g "a far element")
          (let
            [sum : i64
              (if minus
                (- offset n)
                (+ offset n))]
            (if (or (> sum offset-limit) (< sum (- 0 offset-limit)))
              (unsupported! g "a far element")
              (Linear shift sum))))]
      [_
        (if (and (< shift 0) (not minus) (>= (var-of (& value)) 0))
          (Linear (var-of (& value)) offset)
          (Linear
            (var-of
              (&
                (uniform!
                  g
                  dst
                  (ir.ir-binop
                    dst
                    (deref op)
                    (if (< shift 0)
                      (I64 0)
                      (Var shift))
                    value
                    (I64)))))
            offset))])))

;; Whether FACT is the index of each lane from the start of the loop on.
(define (from-start? [g : (&mut Gangs)] [fact : (& Fact)]) : bool
  (match fact
    [(Linear shift offset)
      (match (& g.loop.start)
        [(I64 start) (and (< shift 0) (= offset (- 0 start)))]
        [_
          (let
            [var : i64 (fresh-var! g)]
            [minus : ir.CompilerIrValue
              (uniform!
                g
                var
                (ir.ir-binop
                  var
                  Sub
                  (I64 0)
                  (copy-value (& g.loop.start))
                  (I64)))]
            (and (= offset 0) (= shift (var-of (& minus)))))])]
    [_ false]))

;; Whether FACT is the 64-bit lanes AT.
(define (same-chosen? [fact : (& Fact)] [at : i64]) : bool
  (match fact
    [(Lanes lanes _) (= lanes at)]
    [_ false]))

;; A OP B on 64-bit integers, where OP is a sum or a difference, if it is a number that a
;; gang has for its lanes or for its first one.
(define (lane-sum!
  [g : (&mut Gangs)]
  [minus : bool]
  [a : (& Fact)]
  [b : (& Fact)]
  [op : (& ir.CompilerIrBinOp)]
  [dst : i64]) : Fact
  (match a
    [(Lane shift offset)
      (match b
        [(Uniform y)
          (match (linear-sum! g shift offset op y dst)
            [(Linear s o) (Lane s o)]
            [_ (Unknown)])]
        [(Base first more)
          (if (or minus (and (>= shift 0) (>= first 0)))
            (Unknown)
            (Linear
              (if (>= shift 0)
                shift
                first)
              (+ offset more)))]
        [_ (Unknown)])]
    [(Linear shift offset)
      (match b
        [(Lane s o)
          (if (and minus (< s 0))
            (Base shift (- offset o))
            (Unknown))]
        [(Linear s o)
          (if (and minus (= s shift))
            (Uniform (I64 (- offset o)))
            (Unknown))]
        [_ (Unknown)])]
    [(Base shift offset)
      (when minus (return (Unknown)))
      (match b
        [(Uniform lane) (Picked shift offset lane)]
        [(Lane s o)
          (if (and (>= shift 0) (>= s 0))
            (Unknown)
            (Linear
              (if (>= shift 0)
                shift
                s)
              (+ offset o)))]
        [(or (Lanes _ _) (Extended _ _ _))
          (Chosen shift offset (lanes-of! g b (& (ast.AstType.I64))))]
        [_ (Unknown)])]
    [(Picked shift offset lane)
      (match b
        [(Uniform y)
          (when
            (and minus (same-value? (& y) (& lane)))
            (return (Base shift offset)))
          (match (linear-sum! g shift offset op y dst)
            [(Linear s o) (Picked s o lane)]
            [_ (Unknown)])]
        [_ (Unknown)])]
    [(Chosen shift offset lanes)
      (when (and minus (same-chosen? b lanes)) (return (Base shift offset)))
      (match b
        [(Uniform y)
          (match (linear-sum! g shift offset op y dst)
            [(Linear s o) (Chosen s o lanes)]
            [_ (Unknown)])]
        [_ (Unknown)])]
    [(Uniform x)
      (if minus
        (match b
          [(Base shift offset)
            (if (and
              (< shift 0)
              (= offset 0)
              (or
                (same-value? (& x) (& g.loop.end))
                (same-value? (& (copy-of g (& x))) (& g.loop.end))))
              (Left)
              (Unknown))]
          [_ (Unknown)])
        (match b
          [(or (Lane _ _) (Picked _ _ _) (Chosen _ _ _))
            (lane-sum! g false b a op dst)]
          [_ (Unknown)]))]
    [_ (Unknown)]))

;; What the uniform VALUE is a copy of, or itself.
(define (copy-of [g : (& Gangs)] [value : (& ir.CompilerIrValue)]) : ir.CompilerIrValue
  (let
    [at : i64 (uniform-at g (var-of value))]
    (when
      (>= at 0)
      (match (& (array-ref g.uniforms.slots at).instr)
        [(Mov _ from _) (return (copy-value from))]
        [_ unit]))
    (copy-value value)))

;; The value of FACT, of the narrow type TY, in each lane, from the index on in VALUES.
(define (each-of! [g : (&mut Gangs)] [fact : (& Fact)] [ty : (& ast.AstType)]) : i64
  (match fact
    [(Uniform value)
      (let
        [first : i64 g.values.len]
        (for [_ (iterator.range 0 g.lanes)]
          (add-value! g (use! g value)))
        first)]
    [(Each at _) at]
    [(Extended at from _) (scalars! g at (& from) ty)]
    [_
      (give-up! g "a value with no lanes")
      0]))

;; OP on integers narrower than the gang's, one lane after the other.
(define (binary-each!
  [g : (&mut Gangs)]
  [op : (& ir.CompilerIrBinOp)]
  [a : (& Fact)]
  [b : (& Fact)]
  [ty : (& ast.AstType)]) : Fact
  (let
    [compare : bool (ir.compiler-ir-binop-compare? op)]
    [x : i64 (each-of! g a ty)]
    [y : i64 (each-of! g b ty)]
    [first : i64 g.values.len]
    (when (gave-up? g) (return (Unknown)))
    (for [lane (iterator.range 0 g.lanes)]
      (let
        [var : i64 (fresh-var! g)]
        (emit!
          g
          (BinOp
            var
            (deref op)
            (value-at g (+ x lane))
            (value-at g (+ y lane))
            (ir.ir-type-pack-ref ty)))
        (add-value! g (Var var))))
    (unless compare (return (Each first (deref ty))))
    (let
      [word : ast.AstType (unsigned-of g.bytes)]
      [flags : i64 (convert! g first (& (ast.AstType.Bool)) (& word))]
      [mask : i64
        (compare-lanes!
          g
          Ne
          flags
          (lanes-of! g (& (Uniform (I64 0))) (& word))
          (& word))]
      (Mask (value-at g mask)))))

(define (small-literal? [value : (& ir.CompilerIrValue)]) : bool
  (and (>= (literal-of value -1) 0) (<= (literal-of value -1) offset-limit)))

(define (binary!
  [g : (&mut Gangs)]
  [dst : i64]
  [op : (& ir.CompilerIrBinOp)]
  [a : (& Fact)]
  [b : (& Fact)]
  [packed-ty : ir.CompilerIrType]) : Fact
  (let
    [ty : ast.AstType (ir.ir-type-unpack packed-ty)]
    [word : bool (ir.ir-type-ref-int64? (& ty))]
    [plus : bool
      (match op
        [(Add) true]
        [_ false])]
    [sum : bool
      (match op
        [(or (Add) (Sub)) true]
        [_ false])]
    ;; One value for all lanes, or the index and one.
    (match a
      [(Uniform x)
        (match b
          [(Uniform y)
            (when
              (and
                (ir.compiler-ir-binop-operands-may-fault? op y packed-ty)
                (not
                  (and
                    (ir.compiler-ir-binop-shift? op)
                    (>= (literal-of y -1) 0)
                    (< (literal-of y -1) (* 8 (lane-bytes (& ty)))))))
              (return (unsupported! g "a uniform operation that may fault")))
            (when
              (and word (small-literal? x) (small-literal? y))
              (match op
                [(Add)
                  (return (Uniform (I64 (+ (literal-of x 0) (literal-of y 0)))))]
                [(Mul)
                  (return (Uniform (I64 (* (literal-of x 0) (literal-of y 0)))))]
                [_ unit]))
            (return
              (Uniform (uniform! g dst (BinOp dst (deref op) x y packed-ty))))]
          [(Linear shift offset)
            (when
              (and plus word)
              (return (linear-sum! g shift offset op x dst)))]
          [_ unit])]
      [(Linear shift offset)
        (match b
          [(Uniform y)
            (when (and sum word) (return (linear-sum! g shift offset op y dst)))]
          [_ unit])]
      [_ unit])
    (when
      (and sum word)
      (let
        [lane : Fact (lane-sum! g (not plus) a b op dst)]
        (match (& lane)
          [(Unknown) unit]
          [_ (return lane)])))
    ;; The lane of an index, as scalar lowering numbers it.
    (match op
      [(BitAnd)
        (match b
          [(Uniform (I64 most))
            (when
              (and word (= most (- g.lanes 1)) (from-start? g a))
              (return (Lane -1 0)))]
          [_ unit])]
      [_ unit])
    (when
      (bool-type? (& ty))
      (return
        (match op
          [(And) (Mask (mask-and! g (Some (mask-of! g a)) (mask-of! g b)))]
          [(Or)
            (let
              [x : ir.CompilerIrValue (mask-of! g a)]
              [y : ir.CompilerIrValue (mask-of! g b)]
              (emit! g (MaskBinOp dst (Or) x y g.lanes))
              (Mask (Var dst)))]
          [_ (unsupported! g "an operation on bools")])))
    (when
      (and
        (lane-integer? (& ty))
        (< (lane-bytes (& ty)) g.bytes)
        (not (ir.compiler-ir-binop-shift? op))
        (not (ir.compiler-ir-binop-may-fault? op)))
      (return (binary-each! g op a b (& ty))))
    (when
      (or (< (lane-bytes (& ty)) g.bytes) (not (packed? g op (& ty))))
      (return (unsupported! g "an operation without a packed form")))
    (when (ir.compiler-ir-binop-shift? op) (return (shift! g op a b (& ty))))
    (let
      [x : i64 (lanes-of! g a (& ty))]
      [y : i64 (lanes-of! g b (& ty))]
      (when (gave-up? g) (return (Unknown)))
      (if (ir.compiler-ir-binop-compare? op)
        (Mask
          (join-masks!
            g
            (compare-lanes! g (deref op) x y (& ty))
            (registers g (& ty))))
        (let
          [both : i64 (permuted! g op x y (& ty))]
          [at : i64
            (if (>= both 0)
              both
              (combine-lanes! g op x y (& ty)))]
          (when
            (and sum word (checks-each? g at (& ty)))
            (note-sum! g at (not plus) a b))
          (Lanes at ty))))))

;; The element at INDEX of DATA, which is the same in every lane. The guard compares
;; the index, so the load may run before the loop if every iteration makes it.
(define (load-one!
  [g : (&mut Gangs)]
  [data : i64]
  [index : ir.CompilerIrValue]
  [ty : (& ast.AstType)]) : Fact
  (unless
    (checked-element? g data (& index) -1 0)
    (return (unsupported! g "an access without a check")))
  (checked.guarded-arrays-add-one!
    (&mut g.guards)
    (Var data)
    (copy-value (& index)))
  (match (checked.guard-access-one
    (& g.guards)
    (Var data)
    (Var data)
    index
    (lane-bytes ty))
    [(No) (unsupported! g "an access that the guard does not hold")]
    [(Some access)
      (let
        [address : i64 (fresh-var! g)]
        [at : ir.CompilerIrValue
          (uniform!
            g
            address
            (Gep
              address
              (deref (checked.access-data (& access)))
              (deref (checked.access-first (& access)))
              (ir.ir-type-pack-ref ty)))]
        [var : i64 (fresh-var! g)]
        (access_vec.push-ref!
          (&mut g.accesses)
          (Access data (Place Unit 0) true -1 0 false false -1 false))
        (Uniform (uniform! g var (Load var at (deref ty)))))]))

;; The elements of DATA at the index AT, lanes of FROM that the gang has compared with
;; the length.
(define (load-scattered!
  [g : (&mut Gangs)]
  [data : i64]
  [at : i64]
  [from : (& ast.AstType)]
  [ty : (& ast.AstType)]) : Fact
  (unless
    (checked-lanes? g data at from)
    (return (unsupported! g "an access without a check")))
  (match (block-mask g)
    [(Some _) (return (unsupported! g "a gather in a part of the lanes"))]
    [(No) unit])
  ;; The scalar loop of SSE2 is as fast for smaller elements.
  (when
    (and (< (lane-bytes ty) 4) (scalar-first? g))
    (return (unsupported! g "a gather of small elements")))
  (when
    (folds-pairs? g true)
    (return
      (unsupported! g "an extreme of two lanes that a gather puts together")))
  (set! g.scalar-tail true)
  (mark-used! g data)
  (access_vec.push-ref!
    (&mut g.accesses)
    (Access
      data
      (Place Unit 0)
      true
      -1
      0
      false
      (not (runs-always? g))
      ;; A loop that asks for its lanes is defined by its gangs, which load before they
      ;; store.
      (if (> g.loop.gang 0)
        g.across
        -1)
      true))
  ;; Each lane is checked right in front of its load: many branches in a row are slow.
  (unless
    (and
      (= g.waiting.index at)
      (ast.ast-type-eq? (deref (& g.waiting.ty)) (deref from)))
    (check-waiting! g))
  (let
    [indexes : Scalars (index-lanes! g at from)]
    [check : EachCheck (start-check! g (& (take-waiting! g)))]
    [bytes : i64 (lane-bytes ty)]
    [narrow : bool (< bytes g.bytes)]
    (when
      (and (>= bytes 4) (not narrow))
      (let
        [value : i64 (insert-lanes! g data (& check) (& indexes) ty)]
        (finish-check! g (& check) at from)
        (return (Lanes value (deref ty)))))
    (let
      [first : i64 g.values.len]
      [buffer : ir.CompilerIrValue
        (if narrow
          Unit
          (buffer! g ty))]
      (for [lane (iterator.range 0 g.lanes)]
        (let
          [access : checked.CheckedAccess
            (checked.check-lane!
              (Var data)
              (checked-lane! g (& check) (& indexes) lane)
              bytes)]
          [value : ir.CompilerIrValue
            (load-one-lane!
              g
              (checked.access-data (& access))
              (deref (checked.access-first (& access)))
              ty)]
          (if narrow
            (add-value! g value)
            (store-one-lane! g (& buffer) lane value ty))))
      (finish-check! g (& check) at from)
      (if narrow
        (Each first (deref ty))
        (Lanes (from-buffer! g (& buffer) ty) (deref ty))))))

;; Whether a gang that runs the open block has compared the lanes AT of FROM with the
;; length of the array behind DATA.
(define (checked-lanes?
  [g : (& Gangs)]
  [data : i64]
  [at : i64]
  [from : (& ast.AstType)]) : bool
  (for [i (iterator.range 0 g.lane-checks.len)]
    (let
      [check : LaneCheck (array-ref g.lane-checks.slots i)]
      (when
        (and
          (= check.index at)
          (ast.ast-type-eq? check.ty (deref from))
          (dominates? g check.block g.block)
          (length-of? g (& check.length) data))
        (return true))))
  false)

;; The consecutive elements of TY that the gang loaded as the lanes AT, if nothing has
;; stored to them since.
(define (loaded-elements! [g : (&mut Gangs)] [at : i64] [ty : (& ast.AstType)]) : checked.MaybeCheckedAccess
  (for [i (iterator.range 0 g.loads.len)]
    (let
      [old : Loaded (array-ref g.loads.slots i)]
      (when
        (= old.value at)
        (return (gang-access! g old.data old.shift old.offset ty)))))
  (No))

;; Which of the gang's sums the 64-bit lanes AT are, or -1.
(define (find-sum [g : (& Gangs)] [at : i64]) : i64
  (for [i (iterator.range 0 g.sums-of-lanes.len)]
    (when (= (array-ref g.sums-of-lanes.slots i).at at) (return i)))
  -1)

;; FACT as a sum, or one with lanes at -1.
(define (sum-of [g : (& Gangs)] [fact : (& Fact)]) : LaneSum
  (match fact
    [(Uniform (I64 value)) (LaneSum 0 false -1 value 0 -1 0)]
    [(Uniform (Var var)) (LaneSum 0 false var 0 0 -1 0)]
    [(Linear shift offset) (LaneSum 0 true shift offset 1 -1 0)]
    [(Base shift offset) (LaneSum 0 true shift offset 0 -1 0)]
    [(Lane shift offset) (LaneSum 0 false shift offset 1 -1 0)]
    [(Lanes at _)
      (let
        [found : i64 (find-sum g at)]
        (if (>= found 0)
          (array-ref g.sums-of-lanes.slots found)
          (LaneSum -1 false -1 0 0 -1 0)))]
    [_ (LaneSum -1 false -1 0 0 -1 0)]))

;; Note that the 64-bit lanes AT are A plus B, or A less B if MINUS, if that is a sum.
(define (note-sum!
  [g : (&mut Gangs)]
  [at : i64]
  [minus : bool]
  [a : (& Fact)]
  [b : (& Fact)]) : unit
  (let
    [x : LaneSum (sum-of g a)]
    [y : LaneSum (sum-of g b)]
    (when
      (or
        (< x.at 0)
        (< y.at 0)
        (and minus (or y.first (>= y.shift 0) (>= y.table 0)))
        (and x.first y.first)
        (and (>= x.shift 0) (>= y.shift 0))
        (and (>= x.table 0) (>= y.table 0)))
      (return unit))
    (lane_sum_vec.push-ref!
      (&mut g.sums-of-lanes)
      (LaneSum
        at
        (or x.first y.first)
        (if (>= x.shift 0)
          x.shift
          y.shift)
        (if minus
          (- x.offset y.offset)
          (+ x.offset y.offset))
        (if minus
          (- x.scale y.scale)
          (+ x.scale y.scale))
        (if (>= x.table 0)
          x.table
          y.table)
        (+ x.from y.from)))))

;; Lane LANE of SUM.
(define (lane-of-sum! [g : (&mut Gangs)] [sum : LaneSum] [lane : i64]) : ir.CompilerIrValue
  (let
    [word : ast.AstType (I64)]
    [offset : i64 (+ sum.offset (* sum.scale lane))]
    [value : ir.CompilerIrValue
      (cond
        [sum.first (base-value! g sum.shift offset)]
        [(< sum.shift 0) (I64 offset)]
        [(= offset 0) (use! g (Var sum.shift))]
        [else (scalar! g Add (use! g (Var sum.shift)) (I64 offset))])]
    (when (< sum.table 0) (return value))
    ;; `load-by-lane!` has found the guard to hold as many elements.
    (match (checked.buffer-access
      (Var sum.table)
      (+ sum.from g.lanes)
      (+ sum.from lane)
      1
      (No)
      8)
      [(No)
        (give-up! g "an access that the guard does not hold")
        value]
      [(Some access)
        (let
          [address : i64 (fresh-var! g)]
          [element : i64 (fresh-var! g)]
          [gep : ir.CompilerIrInstr
            (Gep
              address
              (deref (checked.access-data (& access)))
              (deref (checked.access-first (& access)))
              (ir.ir-type-pack-ref (& word)))]
          [more
            : ir.CompilerIrValue
            ;; A few stay in registers all through the loop.
            (if (<= g.lanes 4)
              (let
                [from : ir.CompilerIrValue (uniform! g address gep)]
                (use! g (uniform! g element (Load element from word))))
              (begin
                (emit! g gep)
                (emit! g (Load element (Var address) word))
                (Var element)))]
          (if (= (literal-of (& value) -1) 0)
            more
            (scalar! g Add value more)))])))

(define (index-lanes! [g : (&mut Gangs)] [at : i64] [from : (& ast.AstType)]) : Scalars
  (for [i (iterator.range 0 g.scalars.len)]
    (let
      [old : Scalars (array-ref g.scalars.slots i)]
      (when
        (and (= old.index at) (ast.ast-type-eq? old.ty (deref from)))
        (return old))))
  (let
    [indexes : Scalars (Scalars at (deref from) Unit -1 (No) -1)]
    (when
      (>= (lane-bytes from) g.bytes)
      (when
        (checks-each? g at from)
        (match (loaded-elements! g at from)
          [(Some access)
            (set! g.scalar-tail true)
            (set! indexes.elements (Some access))
            (return indexes)]
          [(No) unit])
        (when
          (ir.ir-type-ref-int64? from)
          (set! indexes.sum (find-sum g at))
          (when (>= indexes.sum 0) (set! g.scalar-tail true) (return indexes))))
      ;; The scalar loop of SSE2 is faster than two lanes that go through memory, unless it
      ;; has to find their number and store them.
      (when
        (and
          (= (lane-bytes from) 8)
          (scalar-first? g)
          (or (= g.loop.gang 0) (reduces? g)))
        (give-up! g "an index of 64 bits that the gang computes"))
      (set! indexes.buffer (to-buffer! g at from)))
    (scalars_vec.push-ref! (&mut g.scalars) indexes)
    indexes))

;; Lane LANE of INDEXES, in 64 bits. It is read where it is used: a gang has more lanes
;; than there are registers.
(define (index-lane! [g : (&mut Gangs)] [indexes : (& Scalars)] [lane : i64]) : ir.CompilerIrValue
  (when (>= indexes.lanes 0) (return (value-at g (+ indexes.lanes lane))))
  (when
    (>= indexes.sum 0)
    (return (lane-of-sum! g (array-ref g.sums-of-lanes.slots indexes.sum) lane)))
  (let
    [value : ir.CompilerIrValue
      (match (& indexes.elements)
        [(Some access)
          (let
            [one : checked.CheckedAccess
              (checked.access-part
                access
                (&mut g.body)
                (&mut g.next-var)
                lane
                1
                (No))]
            (load-one-lane!
              g
              (checked.access-data (& one))
              (deref (checked.access-first (& one)))
              (& indexes.ty)))]
        [(No)
          (if (unit-value? (& indexes.buffer))
            (value-at g (+ indexes.index lane))
            (load-one-lane! g (& indexes.buffer) (I64 lane) (& indexes.ty)))])]
    (when (ir.ir-type-ref-int64? (& indexes.ty)) (return value))
    (let
      [var : i64 (fresh-var! g)]
      (emit!
        g
        (Cast
          var
          value
          (ir.ir-type-pack-ref (& indexes.ty))
          (ir.ir-type-pack-ref (& (ast.AstType.I64)))))
      (Var var))))

;; The elements of DATA at INDEXES, each put into its lane from memory.
(define (insert-lanes!
  [g : (&mut Gangs)]
  [data : i64]
  [check : (& EachCheck)]
  [indexes : (& Scalars)]
  [ty : (& ast.AstType)]) : i64
  (let
    [first : i64 g.values.len]
    [lanes : i64 (register-lanes g ty)]
    (for [part (iterator.range 0 (registers g ty))]
      (let
        [into : ir.CompilerIrValue Unit]
        (for [lane (iterator.range 0 lanes)]
          (let
            [access : checked.CheckedAccess
              (checked.check-lane!
                (Var data)
                (checked-lane! g check indexes (+ (* part lanes) lane))
                (lane-bytes ty))]
            [var : i64 (fresh-var! g)]
            (emit!
              g
              (ir.ir-instr-gather-load
                var
                (deref (checked.access-data (& access)))
                into
                (deref (checked.access-first (& access)))
                lane
                lanes
                (deref ty)))
            (set! into (Var var))))
        (add-value! g into)))
    first))

;; The elements of an array of `bool`, as a mask.
(define (load-flags!
  [g : (&mut Gangs)]
  [data : i64]
  [shift : i64]
  [offset : i64]) : Fact
  (let
    [ty : ast.AstType (U8)]
    [zero : Fact (Uniform (I64 0))]
    (when
      (> g.bytes 1)
      (return (unsupported! g "a flag narrower than the gang's lanes")))
    (match (load-element! g data shift offset (& ty))
      [(Lanes at _)
        (let
          [mask : i64
            (compare-lanes! g Ne at (lanes-of! g (& zero) (& ty)) (& ty))]
          (Mask (value-at g mask)))]
      [_ (Unknown)])))

;; Whether the guard or the gang has compared the uniform number LANE with how many lanes
;; a gang has.
(define (checked-pick? [g : (& Gangs)] [lane : (& ir.CompilerIrValue)]) : bool
  (match lane
    [(I64 n) (when (and (>= n 0) (< n g.lanes)) (return true))]
    [_ unit])
  (for [i (iterator.range 0 g.checks.len)]
    (let
      [check : Check (array-ref g.checks.slots i)]
      (when
        (and
          check.uniform
          (= (literal-of (& check.length) -1) g.lanes)
          (same-value? (& check.index) lane))
        (return true))))
  false)

;; Record a load of the gang's elements that reads them in another order, into ACROSS.
(define (add-across!
  [g : (&mut Gangs)]
  [data : i64]
  [shift : i64]
  [offset : i64]) : unit
  (access_vec.push-ref!
    (&mut g.accesses)
    (Access
      data
      (Place Unit 0)
      true
      shift
      offset
      false
      (not (runs-always? g))
      g.across
      false)))

;; The element of one lane, in all of them.
(define (load-picked!
  [g : (&mut Gangs)]
  [data : i64]
  [shift : i64]
  [offset : i64]
  [lane : ir.CompilerIrValue]
  [ty : (& ast.AstType)]) : Fact
  (unless
    (checked-pick? g (& lane))
    (return (unsupported! g "a lane without a check")))
  (when
    (< (lane-bytes ty) g.bytes)
    (return (unsupported! g "a pick narrower than the gang's lanes")))
  (add-across! g data shift offset)
  (match (gang-access! g data shift offset ty)
    [(No) (unsupported! g "an access that the guard does not hold")]
    [(Some gang)
      (let
        [at : i64 (fresh-var! g)]
        (emit!
          g
          (ir.ir-binop
            at
            Add
            (deref (checked.access-first (& gang)))
            (use! g lane)
            (I64)))
        (let
          [one : checked.CheckedAccess
            (checked.check-lane!
              (deref (checked.access-data (& gang)))
              (Var at)
              (lane-bytes ty))]
          [value : ir.CompilerIrValue
            (load-one-lane!
              g
              (checked.access-data (& one))
              (deref (checked.access-first (& one)))
              ty)]
          (Lanes (same-lanes! g value ty) (deref ty))))]))

;; The register FROM of TY with its lanes in the order that the 64-bit registers CHOSEN
;; name, which the gang has compared with how many it has.
(define (permute!
  [g : (&mut Gangs)]
  [from : i64]
  [chosen : i64]
  [ty : (& ast.AstType)]) : i64
  (let
    [var : i64 (fresh-var! g)]
    [at : i64 g.values.len]
    (emit!
      g
      (ir.ir-instr-vector-shuffle
        var
        (value-at g from)
        (value-at g chosen)
        (if (= (registers g (& (ast.AstType.I64))) 2)
          (Some (value-at g (+ chosen 1)))
          (No))
        Unit
        g.lanes
        (deref ty)))
    (add-value! g (Var var))
    (permuted_vec.push-ref! (&mut g.permuted) (Permuted at from chosen))
    at))

;; A OP B, where OP is no compare, if both are lanes in the same new order: it is enough to
;; put the result in that order. -1 if they are not.
(define (permuted!
  [g : (&mut Gangs)]
  [op : (& ir.CompilerIrBinOp)]
  [a : i64]
  [b : i64]
  [ty : (& ast.AstType)]) : i64
  (for [i (iterator.range 0 g.permuted.len)]
    (for [j (iterator.range 0 g.permuted.len)]
      (let
        [x : Permuted (array-ref g.permuted.slots i)]
        [y : Permuted (array-ref g.permuted.slots j)]
        (when
          (and (= x.at a) (= y.at b) (= x.chosen y.chosen))
          (return
            (permute! g (combine-lanes! g op x.from y.from ty) x.chosen ty))))))
  -1)

;; The element of the lane that each lane names in the 64-bit registers LANES.
(define (load-chosen!
  [g : (&mut Gangs)]
  [data : i64]
  [shift : i64]
  [offset : i64]
  [lanes : i64]
  [ty : (& ast.AstType)]) : Fact
  (let
    [known : bool false]
    [permutes : bool
      (match (& g.loop.backend)
        [(Sse2) false]
        [_ (and (= (lane-bytes ty) g.bytes) (>= g.bytes 4))])]
    (for [i (iterator.range 0 g.chosen.len)]
      (when (= (array-ref g.chosen.slots i) lanes) (set! known true)))
    (unless known (return (unsupported! g "a lane without a check")))
    (when
      (or (< (lane-bytes ty) g.bytes) (< (lane-bytes ty) 4))
      (return (unsupported! g "a shuffle narrower than the gang's lanes")))
    (add-across! g data shift offset)
    (if permutes
      (match (load-element! g data shift offset ty)
        [(Lanes at _) (Lanes (permute! g at lanes ty) (deref ty))]
        [_ (Unknown)])
      (match (gang-access! g data shift offset ty)
        [(No) (unsupported! g "an access that the guard does not hold")]
        [(Some gang)
          ;; Each lane is read from memory on its own.
          (when
            (folds-pairs? g false)
            (return (unsupported! g "a fold of two lanes in another order")))
          (let
            [first : i64 (fresh-var! g)]
            [from : ast.AstType (I64)]
            (set! g.scalar-tail true)
            (emit!
              g
              (Gep
                first
                (deref (checked.access-data (& gang)))
                (deref (checked.access-first (& gang)))
                (ir.ir-type-pack-ref ty)))
            (let
              [indexes : Scalars (index-lanes! g lanes (& from))]
              [none : EachCheck (EachCheck Unit -1 -1)]
              (Lanes (insert-lanes! g first (& none) (& indexes) ty) (deref ty))))]))))

;; The elements of DATA from OFFSET on, one for each lane. They are the same in every gang.
(define (load-by-lane!
  [g : (&mut Gangs)]
  [data : i64]
  [offset : i64]
  [ty : (& ast.AstType)]) : Fact
  (let
    [last : ir.CompilerIrValue (I64 (+ offset (- g.lanes 1)))]
    (unless
      (checked-element? g data (& last) -1 0)
      (return (unsupported! g "an access without a check"))))
  (when
    (< (lane-bytes ty) g.bytes)
    (return (unsupported! g "elements narrower than the gang's lanes")))
  (access_vec.push-ref!
    (&mut g.accesses)
    (Access data (Place Unit 0) true -1 0 false false -1 false))
  (let
    [lanes : i64 (register-lanes g ty)]
    [first : i64 g.values.len]
    (for [part (iterator.range 0 (registers g ty))]
      ;; The guard holds the last of the OFFSET + LANES elements.
      (match (checked.buffer-access
        (Var data)
        (+ offset g.lanes)
        (+ offset (* part lanes))
        lanes
        (No)
        (lane-bytes ty))
        [(No)
          (return (unsupported! g "an access that the guard does not hold"))]
        [(Some access)
          (let
            [var : i64 (fresh-var! g)]
            (add-value!
              g
              (use!
                g
                (uniform!
                  g
                  var
                  (ir.ir-vector-load
                    var
                    (deref (checked.access-data (& access)))
                    (deref (checked.access-first (& access)))
                    lanes
                    (deref ty))))))]))
    (when
      (ir.ir-type-ref-int64? ty)
      (lane_sum_vec.push-ref!
        (&mut g.sums-of-lanes)
        (LaneSum first false -1 0 0 data offset)))
    (Lanes first (deref ty))))

(define (load! [g : (&mut Gangs)] [address : (& Fact)] [ty : (& ast.AstType)]) : Fact
  (match address
    [(Element data shift offset)
      (if (bool-type? ty)
        (load-flags! g data shift offset)
        (load-element! g data shift offset ty))]
    [(One data index bytes)
      (if (= bytes (lane-bytes ty))
        (load-one! g data index ty)
        (unsupported! g "a load of another width"))]
    [(Uniform at)
      (let
        [var : i64 (fresh-var! g)]
        [place : Place (place-of g (& at))]
        (unless
          (outside? g (& place))
          (return (unsupported! g "a load from a place with no known home")))
        (access_vec.push-ref!
          (&mut g.accesses)
          (Access -1 place true -1 0 false false -1 false))
        (Uniform (uniform! g var (Load var at (deref ty)))))]
    [(PickedElement data shift offset lane bytes)
      (if (= bytes (lane-bytes ty))
        (load-picked! g data shift offset lane ty)
        (unsupported! g "a load of another width"))]
    [(ChosenElement data shift offset lanes bytes)
      (if (= bytes (lane-bytes ty))
        (load-chosen! g data shift offset lanes ty)
        (unsupported! g "a load of another width"))]
    [(LaneElement data offset bytes)
      (if (= bytes (lane-bytes ty))
        (load-by-lane! g data offset ty)
        (unsupported! g "a load of another width"))]
    [(Scattered data at from bytes)
      (if (= bytes (lane-bytes ty))
        (load-scattered! g data at (& from) ty)
        (unsupported! g "a load of another width"))]
    [_ (unsupported! g "a load from a computed address")]))

;; The data pointer of the array whose elements, of TY, start at the uniform address AT, or
;; -1 if this doesn't know the array. INDEX, SHIFT and OFFSET say which element the check
;; in front of the access compared, as in a `Check` that is not uniform.
(define (array-at!
  [g : (&mut Gangs)]
  [at : (& ir.CompilerIrValue)]
  [ty : ast.AstType]
  [index : (& ir.CompilerIrValue)]
  [shift : i64]
  [offset : i64]) : i64
  (cond
    [(= (lane-bytes (& ty)) 0) -1]
    [(data-pointer? g at) (var-of at)]
    [else (fixed-array! g at ty false index shift offset)]))

(define (gep!
  [g : (&mut Gangs)]
  [base : (& Fact)]
  [index : (& Fact)]
  [ty : ir.CompilerIrType]) : Fact
  (match base
    [(Uniform at)
      (match index
        [(Uniform n)
          (if (data-pointer? g (& at))
            (if (= (lane-bytes (& (ir.ir-type-unpack ty))) 0)
              (unsupported! g "an element of another width")
              (One (var-of (& at)) n (lane-bytes (& (ir.ir-type-unpack ty)))))
            (let
              [bytes : i64 (lane-bytes (& (ir.ir-type-unpack ty)))]
              [data : i64
                (if (or (= bytes 0) (>= (literal-of (& n) -1) 0))
                  -1
                  (fixed-array! g (& at) (ir.ir-type-unpack ty) true (& n) -1 0))]
              [var : i64 (fresh-var! g)]
              (if (>= data 0)
                (One data n bytes)
                (Uniform (uniform! g var (Gep var at n ty))))))]
        [(or (Linear shift offset) (Base shift offset) (Picked shift offset _)
             (Chosen shift offset _))
          (let
            [element : ast.AstType (element-lanes (& (ir.ir-type-unpack ty)))]
            [bytes : i64 (lane-bytes (& element))]
            [data : i64 (array-at! g (& at) element (& Unit) shift offset)]
            (if (< data 0)
              (unsupported! g "an element of another width")
              (match index
                [(Base _ _) (PickedElement data shift offset (I64 0) bytes)]
                [(Picked _ _ lane) (PickedElement data shift offset lane bytes)]
                [(Chosen _ _ lanes)
                  (ChosenElement data shift offset lanes bytes)]
                [_ (Element data shift offset)])))]
        [(Lane -1 offset)
          (let
            [element : ast.AstType (element-lanes (& (ir.ir-type-unpack ty)))]
            [last : ir.CompilerIrValue (I64 (+ offset (- g.lanes 1)))]
            [data : i64
              (if (data-pointer? g (& at))
                (var-of (& at))
                (fixed-array! g (& at) element true (& last) -1 0))]
            (if (< data 0)
              (unsupported! g "an element of another width")
              (LaneElement data offset (lane-bytes (& element)))))]
        [_
          (match (scattered index)
            [(Some lanes from)
              (let
                [data : i64
                  (array-at!
                    g
                    (& at)
                    (ir.ir-type-unpack ty)
                    (& (I64 lanes))
                    -1
                    0)]
                (if (< data 0)
                  (unsupported! g "an element of another width")
                  (Scattered
                    data
                    lanes
                    from
                    (lane-bytes (& (ir.ir-type-unpack ty))))))]
            [(No) (unsupported! g "a computed index")])])]
    [_ (unsupported! g "an address that differs by lane")]))

;; The integer lanes AT of FROM as TO.
(define (cast-lanes!
  [g : (&mut Gangs)]
  [at : i64]
  [from : (& ast.AstType)]
  [to : (& ast.AstType)]) : Fact
  (if (> (lane-bytes to) (lane-bytes from))
    (Extended at (deref from) (deref to))
    (let
      [lanes : i64 (convert! g at from to)]
      (lanes-fact g lanes to))))

(define (cast!
  [g : (&mut Gangs)]
  [value : (& Fact)]
  [from : ir.CompilerIrType]
  [to : ir.CompilerIrType]) : Fact
  (let
    [a : ast.AstType (ir.ir-type-unpack from)]
    [b : ast.AstType (ir.ir-type-unpack to)]
    [words : bool
      (and (ir.ir-type-ref-int64? (& a)) (ir.ir-type-ref-int64? (& b)))]
    [integers : bool (and (lane-integer? (& a)) (lane-integer? (& b)))]
    (match value
      [(Uniform x)
        (when words (return (Uniform x)))
        (let
          [var : i64 (fresh-var! g)]
          (Uniform (uniform! g var (Cast var x from to))))]
      [(Linear shift offset)
        (cond
          [words (Linear shift offset)]
          [integers
            (let
              [at : i64 (lanes-of! g value (& a))]
              (cast-lanes! g at (& a) (& b)))]
          [else (unsupported! g "a cast of the index")])]
      [(Lane shift offset)
        (cond
          [words (Lane shift offset)]
          [(and integers (< shift 0) (>= (lane-bytes (& b)) g.bytes))
            (Lanes (lanes-of! g value (& b)) b)]
          [integers (cast-lanes! g (lanes-of! g value (& a)) (& a) (& b))]
          [else (unsupported! g "a cast of a lane")])]
      [(or (Base _ _) (Picked _ _ _) (Chosen _ _ _))
        (cond
          [words (deref value)]
          [integers (cast-lanes! g (lanes-of! g value (& a)) (& a) (& b))]
          [else (unsupported! g "a cast of an index")])]
      [(or (Lanes at _) (Each at _))
        (if (or integers (ast.ast-type-eq? a b))
          (cast-lanes! g at (& a) (& b))
          (unsupported! g "a cast between widths"))]
      [(Extended at from _)
        (cond
          [(not integers) (unsupported! g "a cast between widths")]
          [(<= (lane-bytes (& b)) (lane-bytes (& from)))
            (cast-lanes! g at (& from) (& b))]
          ;; Two extensions are one, but for a sign that the second one drops.
          [(or
              (<= (lane-bytes (& b)) (lane-bytes (& a)))
              (ir.ir-type-ref-unsigned? (& from))
              (not (ir.ir-type-ref-unsigned? (& a))))
            (Extended at from b)]
          [else (cast-lanes! g (convert! g at (& from) (& a)) (& a) (& b))])]
      [_ (unsupported! g "a cast of a bool")])))

(define (unary!
  [g : (&mut Gangs)]
  [op : (& ir.CompilerIrUnOp)]
  [value : (& Fact)]
  [ty : (& ast.AstType)]) : Fact
  (let
    [var : i64 (fresh-var! g)]
    (match value
      [(Uniform x)
        (Uniform (uniform! g var (UnOp var (deref op) x (deref ty))))]
      [(Mask mask)
        (match op
          [(Not) (Mask (mask-not! g mask))]
          [_ (unsupported! g "an operation on a bool")])]
      [_ (unsupported! g "an operation without a packed form")])))

;; The mask that LANES is the complement of, if LANES are all lanes that leave a block that
;; every lane runs by its second edge.
(define (complement-of [g : (& Gangs)] [lanes : ir.CompilerIrValue]) : ir.CompilerIrMaybeValue
  (match lanes
    [(Var var)
      (for [block (iterator.range 1 g.block)]
        (match (array-ref g.no block)
          [(Some (Var no))
            (when
              (= no var)
              (return
                (match (array-ref g.masks block)
                  [(No) (array-ref g.yes block)]
                  [_ (No)])))]
          [_ unit]))
      (No)]
    [_ (No)]))

;; A in the lanes of MASK and B in the rest.
(define (choose!
  [g : (&mut Gangs)]
  [mask : ir.CompilerIrMaybeValue]
  [a : (& Fact)]
  [b : (& Fact)]
  [ty : (& ast.AstType)]) : Fact
  (match mask
    [(No) (deref a)]
    [(Some lanes)
      (if (bool-type? ty)
        (let
          [x : ir.CompilerIrValue (mask-and! g mask (mask-of! g a))]
          [y : ir.CompilerIrValue
            (mask-and! g (Some (mask-not! g lanes)) (mask-of! g b))]
          [var : i64 (fresh-var! g)]
          (emit! g (MaskBinOp var (Or) x y g.lanes))
          (Mask (Var var)))
        (let
          [rest : ir.CompilerIrMaybeValue (complement-of g lanes)]
          [on : ir.CompilerIrValue lanes]
          [x : i64 (lanes-of! g a ty)]
          [y : i64 (lanes-of! g b ty)]
          [count : i64 (registers g ty)]
          (when (gave-up? g) (return (Unknown)))
          (match rest
            [(Some others)
              (let
                [swapped : i64 x]
                (set! on others)
                (set! x y)
                (set! y swapped))]
            [(No) unit])
          (let
            [masks : i64 (split-mask! g on count)]
            [first : i64 g.values.len]
            (for [part (iterator.range 0 count)]
              (let
                [var : i64 (fresh-var! g)]
                (emit!
                  g
                  (ir.ir-instr-select
                    var
                    (value-at g (+ masks part))
                    (value-at g (+ x part))
                    (value-at g (+ y part))
                    (register-lanes g ty)
                    (deref ty)))
                (add-value! g (Var var))))
            (Lanes first (deref ty)))))]))

(define (phi!
  [g : (&mut Gangs)]
  [inputs : (& ir.CompilerIrPhiInputSeq)]
  [ty : (& ast.AstType)]) : Fact
  (when (unit-type? ty) (return (Uniform Unit)))
  (let
    [count : i64 (ir.compiler-ir-phi-input-seq-count inputs)]
    [result : Fact (Unknown)]
    [some : bool false]
    (for [step (iterator.range 1 (+ count 1))]
      (let
        [input : ir.CompilerIrPhiInput
          (deref (ir.compiler-ir-phi-input-seq-borrow inputs (- count step)))]
        (for [from (iterator.range 1 g.block)]
          (let
            [edges : Edges (edges-to g from (block-label g g.block))]
            (when
              (and (= (block-label g from) input.label) (or edges.yes edges.no))
              (let
                [fact : Fact (fact-of g (& input.value))]
                (set!
                  result
                  (if some
                    (choose! g (edge-mask! g from) (& fact) (& result) ty)
                    fact))
                (set! some true)))))))
    result))

;; `dst = value`. A variable with several definitions keeps its value in the lanes that
;; do not run this one.
(define (assign!
  [g : (&mut Gangs)]
  [dst : i64]
  [value : (& Fact)]
  [ty : (& ast.AstType)]) : unit
  (cond
    [(= dst g.loop.index)
      (match value
        [(Linear -1 1)
          (when
            (!= g.block (- (array-length g.loop.blocks) 1))
            (give-up! g "an index that changes in the body"))]
        [_
          (give-up! g "an index that changes in the body")
          unit])]
    [(< dst g.loop.first-var)
      (give-up! g "a variable of the code around the loop")
      unit]
    [(= (array-ref g.defines dst) 1) (set-fact! g dst (deref value))]
    [else
      (let
        [old : Fact (array-ref g.facts dst)]
        [mask : ir.CompilerIrMaybeValue (block-mask g)]
        (when (runs-always? g) (set! mask (No)))
        (set-fact!
          g
          dst
          (match old
            [(Unknown) (deref value)]
            [_ (choose! g mask value (& old) ty)])))]))

;; Whether a block that checks a computed index follows if the open one goes to TARGET,
;; before the ways of the open block meet again.
(define (gathers-from? [g : (& Gangs)] [target : i64]) : bool
  (for [to (iterator.range (+ g.block 1) (array-ref g.postdoms g.block))]
    (when
      (= (block-label g to) target)
      (return (< (array-ref g.gathers to) (array-ref g.postdoms g.block)))))
  false)

;; Lanes that load one by one are slower under a mask than the scalar loop. If such loads
;; depend on COND, a gang goes the way that has them, and leaves for the scalar loop
;; unless all of its lanes do.
(define (takes-one-way!
  [g : (&mut Gangs)]
  [cond : (& Fact)]
  [yes : i64]
  [no : i64]) : bool
  (let
    [first : bool (gathers-from? g yes)]
    (unless (or first (gathers-from? g no)) (return false))
    (match (block-mask g)
      [(Some _) (return false)]
      [(No) unit])
    ;; Without AVX2 the loop has another way to run, which such a gang seldom beats.
    (match cond
      [(Uniform _) unit]
      [_
        (when
          (scalar-first? g)
          (give-up! g "a gather that a condition of each lane guards"))])
    ;; The scalar loop would do the gangs before this one in its group again. After a
    ;; check that fails it does so too, but then it ends in a trap.
    (when
      (> (array-length g.sums) 0)
      (give-up! g "a fold that a gang leaves without a trap"))
    (when (gave-up? g) (return true))
    (let
      [test : ir.CompilerIrValue
        (match cond
          [(Uniform value) (use! g (copy-value (& value)))]
          [_
            (let
              [mask : ir.CompilerIrValue (mask-of! g cond)]
              [all : i64 (fresh-var! g)]
              (emit!
                g
                (MaskReduce
                  all
                  All
                  (if first
                    mask
                    (mask-not! g mask))
                  g.lanes))
              (Var all))])]
      [leave : i64 (leave-label! g)]
      [next : i64 (fresh-label! g "foreach_gang_way")]
      [uniform : bool
        (match cond
          [(Uniform _) true]
          [_ false])]
      (set! g.scalar-tail true)
      (set!
        (array-ref g.ways g.block)
        (if first
          1
          2))
      (set! (array-ref g.yes g.block) (No))
      (set! (array-ref g.no g.block) (No))
      (if (and uniform (not first))
        (end-block! g (Branch test leave next) next)
        (end-block! g (Branch test next leave) next))
      true)))

;; Drop the loads that save what the gang replaced after its last way out.
(define (drop-spare! [g : (&mut Gangs)]) : unit
  (when
    (> g.spare.len 0)
    (let
      [all : ir.CompilerIrInstrBuilder
        (replace! g.body (ir.compiler-ir-instr-builder-new))]
      [next : i64 0]
      (for [i (iterator.range 0 all.len)]
        (if (and (< next g.spare.len) (= (array-ref g.spare.slots next) i))
          (+= next 1)
          (emit! g (owned_view.compiler-owned-element-view (& all.slots) i))))
      (set! g.spare.len 0))))

(define (instruction! [g : (&mut Gangs)] [instr : (& ir.CompilerIrInstr)]) : unit
  (match instr
    [(or (Gep _ _ _ _) (Word _ _ _ _) (Load _ _ _)) unit]
    [_ (check-waiting! g)])
  (match instr
    [(Mov dst value ty) (assign! g dst (& (fact-of g value)) ty)]
    [(BinOp dst op a b ty)
      (set-fact!
        g
        dst
        (binary! g (fresh-var! g) op (& (fact-of g a)) (& (fact-of g b)) ty))]
    [(UnOp dst op value ty)
      (set-fact! g dst (unary! g op (& (fact-of g value)) ty))]
    [(Cast dst value from to)
      (set-fact! g dst (cast! g (& (fact-of g value)) from to))]
    [(Gep dst base index ty)
      (set-fact! g dst (gep! g (& (fact-of g base)) (& (fact-of g index)) ty))]
    [(Load dst address ty)
      (set! g.across dst)
      (set-fact! g dst (load! g (& (fact-of g address)) ty))]
    [(Word dst value index ty)
      (set-fact!
        g
        dst
        (match (fact-of g value)
          [(Uniform group)
            (let
              [var : i64 (fresh-var! g)]
              (if (outside? g (& (Place group 0)))
                (Uniform (uniform! g var (Word var group index ty)))
                (unsupported! g "a slice with no known home")))]
          [_ (unsupported! g "a group that differs by lane")]))]
    [(BoundsCheck index length _)
      (bounds-check! g (& (fact-of g index)) (& (fact-of g length)))]
    [(StorePtr address value ty)
      (match (fact-of g address)
        [(Element data shift offset)
          (store-element! g data shift offset (& (fact-of g value)) ty)]
        [_
          (give-up! g "a store to another place than an element")
          unit])]
    [(Phi dst inputs ty) (set-fact! g dst (phi! g inputs ty))]
    [(Jump _) (set! (array-ref g.yes g.block) (block-mask g))]
    [(Branch cond yes no)
      (let
        [fact : Fact (fact-of g cond)]
        (when (takes-one-way! g (& fact) yes no) (return unit))
        (let
          [mask : ir.CompilerIrValue (mask-of! g (& fact))]
          (set!
            (array-ref g.yes g.block)
            (Some (mask-and! g (block-mask g) mask)))
          (set!
            (array-ref g.no g.block)
            (Some (mask-and! g (block-mask g) (mask-not! g mask))))))]
    [_
      (give-up! g "an instruction with no lanes")
      unit]))

;; --- folds -----------------------------------------------------------------
;; A sum of integers and an extreme stay in registers from gang to gang, since their
;; order does not matter. A sum of floats adds each gang to the accumulator, and `all`
;; and `any` have one bit for it.
(define (folds-in-registers? [fold : (& Fold)]) : bool
  (match fold.op
    [(or (All) (Any)) false]
    [_ (lane-integer? (& fold.ty))]))

;; SUM = OP(SUM, LANES).
(define (fold-lanes!
  [g : (&mut Gangs)]
  [fold : (& Fold)]
  [sum : i64]
  [lanes : ir.CompilerIrValue]) : unit
  (let
    [count : i64 (register-lanes g (& fold.ty))]
    [compare : ir.CompilerIrBinOp
      (match fold.op
        [(Min) (Lt)]
        [_ (Gt)])]
    (match fold.op
      [(Sum)
        (emit!
          g
          (ir.ir-instr-vector-bin-op
            sum
            Add
            (Var sum)
            lanes
            count
            (deref (& fold.ty))))]
      [_
        (let
          [mask : i64 (fresh-var! g)]
          (emit!
            g
            (ir.ir-instr-vector-compare
              mask
              compare
              lanes
              (Var sum)
              count
              (deref (& fold.ty))))
          (emit!
            g
            (ir.ir-instr-select
              sum
              (Var mask)
              lanes
              (Var sum)
              count
              (deref (& fold.ty)))))])))

(define (reduce-op [op : (& ast.AstReduceOp)]) : ir.CompilerIrVectorReduceOp
  (match op
    [(Min) (Min)]
    [(Max) (Max)]
    [_ (Sum)]))

;; ACC = OP(ACC, VALUE) for one value.
(define (fold-one!
  [g : (&mut Gangs)]
  [fold : (& Fold)]
  [op : ir.CompilerIrBinOp]
  [value : i64]) : unit
  (let
    [next : i64 (fresh-var! g)]
    (emit!
      g
      (ir.ir-binop next op (Var fold.acc) (Var value) (deref (& fold.ty))))
    (emit! g (Mov fold.acc (Var next) (deref (& fold.ty))))))

;; Fold the values of the open gang, at the end of its body.
(define (fold-gang! [g : (&mut Gangs)] [fold : (& Fold)]) : unit
  (let
    [fact : Fact (fact-of g (& (ir.CompilerIrValue.Var fold.value)))]
    (if (bool-type? (& fold.ty))
      ;; A gang that decides the result ends the loop.
      (let
        [mask : ir.CompilerIrValue (mask-of! g (& fact))]
        [bit : i64 (fresh-var! g)]
        [next : i64 (fresh-label! g "foreach_gang_undecided")]
        (match fold.op
          [(All)
            (emit! g (MaskReduce bit All mask g.lanes))
            (end-block! g (Branch (Var bit) next g.folded) next)]
          [_
            (emit! g (MaskReduce bit Any mask g.lanes))
            (end-block! g (Branch (Var bit) g.folded next) next)]))
      (let
        [at : i64 (lanes-of! g (& fact) (& fold.ty))]
        [count : i64 (registers g (& fold.ty))]
        (when (gave-up? g) (return unit))
        (for [i (iterator.range 0 count)]
          (if (folds-in-registers? fold)
            (fold-lanes!
              g
              fold
              (array-ref g.sums (+ (* (% g.part fold-sums) count) i))
              (value-at g (+ at i)))
            (let
              [sum : i64 (fresh-var! g)]
              (emit!
                g
                (ir.ir-vector-reduce
                  sum
                  (Sum)
                  (value-at g (+ at i))
                  (register-lanes g (& fold.ty))
                  (deref (& fold.ty))))
              (fold-one! g fold Add sum))))))))

;; Fold what the gangs of the groups found into the registers of the first one, which the
;; single gangs go on with.
(define (join-sums! [g : (&mut Gangs)] [fold : (& Fold)]) : unit
  (let
    [count : i64 (registers g (& fold.ty))]
    (for [i (iterator.range count (array-length g.sums))]
      (fold-lanes!
        g
        fold
        (array-ref g.sums (% i count))
        (Var (array-ref g.sums i))))))

;; Put what the gangs found in the accumulator.
(define (finish-fold! [g : (&mut Gangs)] [fold : (& Fold)]) : unit
  (match fold.op
    [(All)
      (emit! g (Mov fold.acc (Bool false) (Bool)))
      (return unit)]
    [(Any)
      (emit! g (Mov fold.acc (Bool true) (Bool)))
      (return unit)]
    [_ unit])
  (let
    [first : i64 (array-ref g.sums 0)]
    [all : i64 (fresh-var! g)]
    (for [i (iterator.range 1 (registers g (& fold.ty)))]
      (fold-lanes! g fold first (Var (array-ref g.sums i))))
    (emit!
      g
      (ir.ir-vector-reduce
        all
        (reduce-op (& fold.op))
        (Var first)
        (register-lanes g (& fold.ty))
        (deref (& fold.ty))))
    (match fold.op
      [(Sum) (fold-one! g fold Add all)]
      ;; The lanes of an extreme start at the accumulator.
      [_ (emit! g (Mov fold.acc (Var all) (deref (& fold.ty))))])))

;; --- elements of other lanes ------------------------------------------------
(define (held? [g : (& Gangs)] [dst : i64]) : bool
  (for [i (iterator.range 0 g.held.len)]
    (when (= (array-ref g.held.slots i) dst) (return true)))
  false)

(define (scalar!
  [g : (&mut Gangs)]
  [op : ir.CompilerIrBinOp]
  [a : ir.CompilerIrValue]
  [b : ir.CompilerIrValue]) : ir.CompilerIrValue
  (let
    [var : i64 (fresh-var! g)]
    (emit! g (ir.ir-binop var op a b (I64)))
    (Var var)))

;; The lane that runs INDEX.
(define (lane-number! [g : (&mut Gangs)] [index : ir.CompilerIrValue]) : ir.CompilerIrValue
  (let
    [run : ir.CompilerIrValue
      (scalar! g Sub index (copy-value (& g.loop.start)))]
    (scalar! g BitAnd run (I64 (- g.lanes 1)))))

;; The scalar loop runs the lanes of a gang one by one, and a lane that stores an element
;; changes it for the next ones, which the gang read before. So the store of BLOCKS keeps
;; the old element and the gang's first index, for its lane, and the loads in HELD take
;; what is kept if it is of their gang. OUT gets what runs before the loop. BLOCKS call
;; the helpers that the gangs take in. False if a helper has one of the loads, or if the
;; loop and its helpers write more than the one store of BLOCKS.
(define (hold-elements!
  [g : (&mut Gangs)]
  [blocks : (&mut (__tl_dyn-array ir.CompilerIrBlock))]
  [count : i64]
  [out : (&mut ir.CompilerIrInstrBuilder)]) : bool
  (let
    [word : ast.AstType (I64)]
    [elem : ast.AstType (I64)]
    [writes : i64 0]
    [stores : i64 0]
    [loads : i64 0]
    [olds : ir.CompilerIrValue Unit]
    [firsts : ir.CompilerIrValue Unit]
    [index : ir.CompilerIrValue (Var g.loop.index)]
    [emitted : ir.CompilerIrInstrBuilder
      (replace! g.body (ir.compiler-ir-instr-builder-new))]
    ;; The store of BLOCKS is among the writes of the loop with its helpers.
    (for [block (iterator.range 0 (array-length g.loop.blocks))]
      (for [i (iterator.range 0 (instr-count g block))]
        (when (may-write? (& (instr-at g block i))) (+= writes 1))))
    (for [b (iterator.range 0 count)]
      (match (& (array-ref (deref blocks) b))
        [(Block _ instrs)
          (let
            [addresses : key_map.Map (key_map.new)]
            (for [i (iterator.range 0 instrs.len)]
              (match (& (array-ref instrs.slots i))
                [(StorePtr _ _ ty)
                  (+= stores 1)
                  (set! elem ty)]
                [(Gep dst _ at _)
                  (key_map.insert-ref! (&mut addresses) dst (var-of (& at)))]
                [(Load dst address _)
                  (when
                    (and
                      (held? g dst)
                      (>=
                        (key_map.get-value-or
                          (& addresses)
                          (var-of (& address))
                          -1)
                        0))
                    (+= loads 1))]
                [_ unit])))]))
    (when
      (or (!= writes 1) (!= stores 1) (!= loads g.held.len))
      (set! g.body emitted)
      (return false))
    (set! olds (buffer! g (& elem)))
    (set! firsts (buffer! g (& word)))
    ;; No gang starts there.
    (let
      [none : i64 (fresh-var! g)]
      (emit!
        g
        (ir.ir-binop none Sub (copy-value (& g.loop.start)) (I64 1) (I64)))
      (for [lane (iterator.range 0 g.lanes)]
        (store-one-lane! g (& firsts) lane (Var none) (& word))))
    (let
      [before : ir.CompilerIrInstrBuilder
        (replace! g.body (ir.compiler-ir-instr-builder-new))]
      (for [i (iterator.range 0 before.len)]
        (ir.compiler-ir-instr-builder-push!
          out
          (owned_view.compiler-owned-element-view (& before.slots) i))))
    (for [b (iterator.range 0 count)]
      (match (& (array-ref (deref blocks) b))
        [(Block label instrs)
          (let
            [addresses : key_map.Map (key_map.new)]
            (for [i (iterator.range 0 instrs.len)]
              (let
                [instr : ir.CompilerIrInstr
                  (owned_view.compiler-owned-element-view (& instrs.slots) i)]
                (match (& instr)
                  [(StorePtr address _ ty)
                    (let
                      [old : i64 (fresh-var! g)]
                      [lane : ir.CompilerIrValue (lane-number! g index)]
                      (emit! g (Load old (copy-value (& address)) ty))
                      (let
                        [first : ir.CompilerIrValue
                          (scalar! g Sub (copy-value (& index)) lane)]
                        (store-at!
                          g
                          (& olds)
                          (copy-value (& lane))
                          (Var old)
                          (& ty))
                        (store-at! g (& firsts) lane first (& word))))
                    (emit! g instr)]
                  [(Load dst address ty)
                    (if (held? g dst)
                      (let
                        [now : i64 (fresh-var! g)]
                        [same : i64 (fresh-var! g)]
                        [own : ir.CompilerIrValue
                          (lane-number! g (copy-value (& index)))]
                        [first : ir.CompilerIrValue
                          (scalar! g Sub (copy-value (& index)) own)]
                        [from : ir.CompilerIrValue
                          (Var
                            (key_map.get-value-or
                              (& addresses)
                              (var-of (& address))
                              -1))]
                        [lane : ir.CompilerIrValue
                          (lane-number! g (copy-value (& from)))]
                        [home : ir.CompilerIrValue
                          (scalar! g Sub from (copy-value (& lane)))]
                        [near : i64 (fresh-var! g)]
                        [held : i64 (fresh-var! g)]
                        (emit! g (Load now (copy-value (& address)) ty))
                        (let
                          [old : ir.CompilerIrValue
                            (load-one-lane!
                              g
                              (& olds)
                              (copy-value (& lane))
                              (& ty))]
                          [kept : ir.CompilerIrValue
                            (load-one-lane! g (& firsts) lane (& word))]
                          ;; The element is of this gang, and its lane has stored.
                          (emit!
                            g
                            (ir.ir-binop
                              near
                              Eq
                              home
                              (copy-value (& first))
                              (I64)))
                          (emit! g (ir.ir-binop held Eq kept first (I64)))
                          (emit!
                            g
                            (ir.ir-binop same And (Var near) (Var held) (Bool)))
                          (emit!
                            g
                            (ir.ir-instr-select
                              dst
                              (Var same)
                              old
                              (Var now)
                              0
                              ty))))
                      (emit! g instr))]
                  [(Gep dst _ at _)
                    (key_map.insert-ref! (&mut addresses) dst (var-of (& at)))
                    (emit! g instr)]
                  [_ (emit! g instr)])))
            (set!
              (array-ref (deref blocks) b)
              (ir.CompilerIrBlock.Block
                label
                (ir.compiler-ir-instr-builder-to-seq
                  (replace! g.body (ir.compiler-ir-instr-builder-new))))))]))
    (set! g.body emitted)
    true))

;; --- the loop --------------------------------------------------------------
;; One gang of the body, run by the lanes of ENTRY.
(define (gang-body! [g : (&mut Gangs)] [entry : ir.CompilerIrMaybeValue]) : unit
  (set! g.facts (__tl_make-array Fact g.loop.next-var))
  (set! g.loads (loaded_vec.new))
  (set! g.lane-checks (lane_check_vec.new))
  (set! g.waiting.index -1)
  (set! g.chosen (i64_vec.new))
  (set! g.scalars (scalars_vec.new))
  (set! g.computed (computed_vec.new))
  (set! g.computed-keys (key_map.new))
  (set! g.saved (ir.compiler-ir-instr-builder-new))
  (for [block (iterator.range 1 (array-length g.loop.blocks))]
    (set! g.block block)
    (match (& g.loop.fold)
      [(Some fold)
        (when
          (= block (- (array-length g.loop.blocks) 1))
          (check-waiting! g)
          (fold-gang! g fold)
          (return unit))]
      [(No) unit])
    (when
      (enter-block! g entry)
      (for [i (iterator.range 0 (instr-count g block))]
        (instruction! g (& (instr-at g block i)))
        (when (gave-up? g) (return unit)))))
  (drop-spare! g))

(define (copy-backend [backend : (& numeric.CompilerSpmdNumericBackend)]) : numeric.CompilerSpmdNumericBackend
  (match backend
    [(Scalar) (Scalar)]
    [(Sse2) (Sse2)]
    [(Avx2) (Avx2)]
    [(Avx512) (Avx512)]))

(define (native-lanes [loop : (& ScalarLoop)] [ty : (& ast.AstType)]) : i64
  (spmd_gang.compiler-spmd-native-lanes
    (copy-backend (& loop.backend))
    (numeric.compiler-spmd-numeric-lane (deref ty))))

;; The type whose lanes fill the gangs of a fold: its own, or for `bool` the narrowest
;; that the loop loads.
(define (fold-lane-type [g : (& Gangs)] [fold : (& Fold)]) : ast.AstType
  (let
    [result : ast.AstType (I64)]
    (unless (bool-type? (& fold.ty)) (return (deref (& fold.ty))))
    (for [block (iterator.range 1 (array-length g.loop.blocks))]
      (for [i (iterator.range 0 (instr-count g block))]
        (match (instr-at g block i)
          [(Load _ _ ty)
            (let
              [lanes : ast.AstType (element-lanes (& ty))]
              (when
                (and
                  (> (lane-bytes (& lanes)) 0)
                  (< (lane-bytes (& lanes)) (lane-bytes (& result))))
                (set! result lanes)))]
          [_ unit])))
    result))

;; Count the definitions of each variable, fill GATHERS, and take the gang's width from the
;; first store. An index is COMPUTED if it is more than a sum with the loop's own index,
;; which VARIES has. A load counts, even if it is the same in every lane.
(define (scan! [g : (&mut Gangs)]) : unit
  (let
    [count : i64 (array-length g.loop.blocks)]
    [varies : (__tl_dyn-array bool) (__tl_make-array bool g.loop.next-var)]
    [computed : (__tl_dyn-array bool) (__tl_make-array bool g.loop.next-var)]
    [uses : ir.CompilerIrUseList
      (ir.CompilerIrUseList (__tl_make-array ir.CompilerIrUse 0) 0)]
    (set! (array-ref varies g.loop.index) true)
    (for [block (iterator.range 1 (array-length g.loop.blocks))]
      (for [i (iterator.range 0 (instr-count g block))]
        (let
          [instr : ir.CompilerIrInstr (instr-at g block i)]
          [dst : i64 (ir.compiler-ir-instr-dst (& instr))]
          [from-index : bool false]
          [from-computed : bool false]
          (set! uses.len 0)
          (ir.compiler-ir-instr-uses-into! (& instr) (&mut uses))
          (for [u (iterator.range 0 uses.len)]
            (match (ir.compiler-ir-use-value (& (array-ref uses.slots u)))
              [(Var var)
                (when (array-ref varies var) (set! from-index true))
                (when (array-ref computed var) (set! from-computed true))]
              [_ unit]))
          (when
            (>= dst 0)
            (set! (array-ref g.defines dst) (+ (array-ref g.defines dst) 1))
            (when from-index (set! (array-ref varies dst) true))
            (when
              (or
                from-computed
                (match (& instr)
                  [(or (Mov _ _ _) (Gep _ _ _ _)) false]
                  [(Load _ _ (ElemPtr _)) false]
                  [(Load _ _ _) true]
                  [(BinOp _ (or (Add) (Sub)) _ _ _) false]
                  [_ from-index]))
              (set! (array-ref computed dst) true)))
          (match (& instr)
            [(StorePtr _ _ ty)
              (when
                (= g.lanes 0)
                (set! g.bytes (lane-bytes ty))
                (set! g.lanes (native-lanes (& g.loop) (& ty))))]
            ;; The last block may leave the loop, which masks nothing.
            [(Branch _ _ _) (when (< block (- count 1)) (set! g.masked true))]
            [_ unit]))))
    (match (& g.loop.fold)
      [(Some fold)
        (let
          [ty : ast.AstType (fold-lane-type g fold)]
          (set! g.bytes (lane-bytes (& ty)))
          (set! g.lanes (native-lanes (& g.loop) (& ty))))]
      [(No) unit])
    (when
      (> g.loop.gang 0)
      (set! g.lanes g.loop.gang)
      (set!
        g.bytes
        (/ (* 8 (native-lanes (& g.loop) (& (ast.AstType.I64)))) g.lanes)))
    (for [step (iterator.range 1 count)]
      (let
        [block : i64 (- count step)]
        [first : i64 count]
        (for [i (iterator.range 0 (instr-count g block))]
          (let
            [instr : ir.CompilerIrInstr (instr-at g block i)]
            (match (& instr)
              [(BoundsCheck (Var index) _ _)
                (when (array-ref computed index) (set! first block))]
              [_ unit])))
        (when
          (= first count)
          (for [to (iterator.range (+ block 1) count)]
            (let
              [edges : Edges (edges-to g block (block-label g to))]
              (when
                (and (or edges.yes edges.no) (< (array-ref g.gathers to) first))
                (set! first (array-ref g.gathers to))))))
        (set! (array-ref g.gathers block) first)))
    (when (<= g.lanes 1) (give-up! g "no store that sets the gang's width"))))

;; How many registers of their own the gangs of a group have to fold into.
(define fold-sums : i64
  4)

;; How many gangs a group has. Those of SSE2 are so small that a loop with little in it
;; spends as much on its index as on them.
(define (group-size [g : (& Gangs)]) : i64
  (let
    [count : i64 0]
    (for [block (iterator.range 1 (- (array-length g.loop.blocks) 1))]
      (+= count (instr-count g block)))
    (match (& g.loop.backend)
      [(Sse2)
        (if (and (<= count 8) (not (folds-pairs? g true)))
          32
          fold-sums)]
      [_ fold-sums])))

;; End the open block: NEXT is the index LANES further on, and BODY follows if that FITS
;; below STOP, else REST, which opens.
(define (gang-test!
  [g : (&mut Gangs)]
  [lanes : i64]
  [stop : ir.CompilerIrValue]
  [next : i64]
  [fits : i64]
  [body : i64]
  [rest : i64]) : unit
  (emit! g (ir.ir-binop next Add (Var g.loop.index) (I64 lanes) (I64)))
  (emit! g (ir.ir-binop fits Le (Var next) stop (I64)))
  (end-block! g (Branch (Var fits) body rest) rest))

;; Instructions in front of the gang loop.
(defstruct Guard
  (out ir.CompilerIrInstrBuilder)
  ;; Whether the gangs may run at all, or `Bool true`.
  (ok ir.CompilerIrValue))

(define (guard-value!
  [g : (&mut Gangs)]
  [guard : (&mut Guard)]
  [op : ir.CompilerIrBinOp]
  [a : ir.CompilerIrValue]
  [b : ir.CompilerIrValue]
  [ty : ast.AstType]) : ir.CompilerIrValue
  (let
    [var : i64 (fresh-var! g)]
    (ir.compiler-ir-instr-builder-push!
      (&mut guard.out)
      (ir.ir-binop var op a b ty))
    (Var var)))

(define (require!
  [g : (&mut Gangs)]
  [guard : (&mut Guard)]
  [op : ir.CompilerIrBinOp]
  [a : ir.CompilerIrValue]
  [b : ir.CompilerIrValue]
  [ty : ast.AstType]) : unit
  (let
    [holds : ir.CompilerIrValue (guard-value! g guard op a b ty)]
    [before : ir.CompilerIrValue (copy-value (& guard.ok))]
    (set!
      guard.ok
      (match before
        [(Bool _) holds]
        [_ (guard-value! g guard And before holds (Bool))]))))

;; Whether VALUE is a literal between 0 and INDEX-LIMIT.
(define (near-literal? [value : (& ir.CompilerIrValue)]) : bool
  (let
    [n : i64 (literal-of value -1)]
    (and (>= n 0) (<= n index-limit))))

;; Hold VALUE between -INDEX-LIMIT and INDEX-LIMIT.
(define (require-near!
  [g : (&mut Gangs)]
  [guard : (&mut Guard)]
  [value : ir.CompilerIrValue]) : unit
  (require! g guard Ge value (I64 (- 0 index-limit)) (I64))
  (require! g guard Le value (I64 index-limit) (I64)))

(define (guard-min!
  [g : (&mut Gangs)]
  [guard : (&mut Guard)]
  [a : ir.CompilerIrValue]
  [b : ir.CompilerIrValue]) : ir.CompilerIrValue
  (let
    [less : ir.CompilerIrValue (guard-value! g guard Le a b (I64))]
    [var : i64 (fresh-var! g)]
    (ir.compiler-ir-instr-builder-push!
      (&mut guard.out)
      (ir.ir-instr-select var less a b 0 (I64)))
    (Var var)))

;; Compare what CHECKS list, and return the end of the indexes that the range and every
;; array hold.
(define (check-arrays! [g : (&mut Gangs)] [guard : (&mut Guard)]) : ir.CompilerIrValue
  (let
    [stop : ir.CompilerIrValue (copy-value (& g.loop.end))]
    [done : (__tl_dyn-array bool) (__tl_make-array bool g.checks.len)]
    (for [i (iterator.range 0 g.checks.len)]
      (unless
        (array-ref done i)
        (let
          [check : Check (array-ref g.checks.slots i)]
          [low : i64 check.offset]
          [high : i64 check.offset]
          [near : bool (< check.shift 0)]
          (define-uniform! g (&mut guard.out) check.length true)
          (if check.uniform
            (begin
              (define-uniform! g (&mut guard.out) check.index true)
              (require! g guard Lt check.index check.length (U64)))
            (begin
              (for [j (iterator.range 0 g.checks.len)]
                (let
                  [other : Check (array-ref g.checks.slots j)]
                  (when
                    (and (not other.uniform) (= other.shift check.shift))
                    (when (< j i) (set! near true))
                    (when
                      (same-value? (& other.length) (& check.length))
                      (set! (array-ref done j) true)
                      (when (< other.offset low) (set! low other.offset))
                      (when (> other.offset high) (set! high other.offset))))))
              (let
                [first : ir.CompilerIrValue (copy-value (& g.loop.start))]
                [end : ir.CompilerIrValue check.length]
                (when
                  (>= check.shift 0)
                  (define-uniform! g (&mut guard.out) (Var check.shift) true)
                  (unless near (require-near! g guard (Var check.shift)))
                  (set!
                    first
                    (guard-value! g guard Add first (Var check.shift) (I64)))
                  (set!
                    end
                    (guard-value! g guard Sub end (Var check.shift) (I64))))
                (unless
                  (= high 0)
                  (set! end (guard-value! g guard Sub end (I64 high) (I64))))
                (unless
                  (>= (+ (literal-of (& first) (- -1 offset-limit)) low) 0)
                  (require! g guard Ge first (I64 (- 0 low)) (I64)))
                (set! stop (guard-min! g guard stop end))))))))
    stop))

;; --- helper calls -----------------------------------------------------------
;; The gangs run a copy of the loop in which the body of each helper stands in place of
;; its call. The scalar loop keeps its calls, so a check that fails in a helper is
;; reported by the helper itself.
;; The most instructions of helpers that a loop may take in. A helper that calls the next
;; one twice doubles the code at each level, and copying stops here. The largest loop of
;; the test programs takes in 299.
(define helper-budget : i64
  2000)

;; BLOCKS are done, and INSTRS are those of the open block LABEL. COUNT has the
;; instructions that came out of helpers, and STACK the helpers around the open block.
(defstruct Splice
  (blocks ir.CompilerIrBlockBuilder)
  (instrs ir.CompilerIrInstrBuilder)
  (label i64)
  (count i64)
  (stack (__tl_dyn-array i64))
  (depth i64)
  (next-var i64)
  (next-label i64)
  (why String))

;; Where a copied body goes: its variables start at BASE (0 for the loop itself), its
;; result is VAR, and a return leaves to block JOIN, or stays in the open block if that
;; is -1.
(defstruct Frame
  (base i64)
  (var i64)
  (join i64))

(define (splice-emit! [s : (&mut Splice)] [instr : ir.CompilerIrInstr]) : unit
  (ir.compiler-ir-instr-builder-push! (&mut s.instrs) instr))

(define (splice-end! [s : (&mut Splice)] [next : i64]) : unit
  (ir.compiler-ir-block-builder-push!
    (&mut s.blocks)
    (ir.CompilerIrBlock.Block
      s.label
      (ir.compiler-ir-instr-builder-to-seq
        (replace! s.instrs (ir.compiler-ir-instr-builder-new)))))
  (set! s.label next))

(define (moved-value [frame : (& Frame)] [value : (& ir.CompilerIrValue)]) : ir.CompilerIrValue
  (match value
    [(Var var) (Var (+ frame.base var))]
    [_ (deref value)]))

;; Put a helper's result where the code after its call reads it, and go there.
(define (splice-return!
  [s : (&mut Splice)]
  [frame : (& Frame)]
  [value : ir.CompilerIrValue]
  [ty : (& ast.AstType)]) : unit
  (unless (unit-type? ty) (splice-emit! s (Mov frame.var value (deref ty))))
  (when (>= frame.join 0) (splice-emit! s (Jump frame.join))))

(define (splice-call!
  [s : (&mut Splice)]
  [helpers : (& ir.CompilerIrFunctionBuilder)]
  [caller : (& Frame)]
  [dst : i64]
  [name : i64]
  [args : (& ir.CompilerIrCallArgs)]) : unit
  (for [i (iterator.range 0 s.depth)]
    (when
      (= (array-ref s.stack i) name)
      (set! s.why "a recursive helper")
      (return unit)))
  (for [i (iterator.range 0 helpers.len)]
    (match (& (array-ref helpers.slots i))
      [(Function symbol params ret vars (Array body) _ _)
        (when
          (ir.compiler-ir-symbol-eq? symbol name)
          (let
            [frame : Frame (Frame s.next-var dst -1)]
            [count : i64 body.len]
            [returns : i64 0]
            (when
              (!= params.len (ir.compiler-ir-call-args-count args))
              (set! s.why "a helper with a hidden argument")
              (return unit))
            (+= s.next-var vars)
            (for [p (iterator.range 0 params.len)]
              (match (& (array-ref params.slots p))
                [(Param _ ty var)
                  (splice-emit!
                    s
                    (Mov
                      (+ frame.base var)
                      (moved-value caller (& (call-arg args p)))
                      ty))]))
            (for [b (iterator.range 0 count)]
              (match (& (array-ref body.slots b))
                [(Block _ instrs)
                  (when
                    (> instrs.len 0)
                    (match (& (array-ref instrs.slots (- instrs.len 1)))
                      [(or (Return _) (TailCall _ _ _))
                        (+= returns 1)
                        (when (!= b (- count 1)) (+= returns 1))]
                      [_ unit]))]))
            ;; One return at the end needs no block of its own to go on in.
            (when
              (!= returns 1)
              (set! frame.join s.next-label)
              (+= s.next-label 1)
              (set!
                frame.join
                (ir.compiler-ir-label-prefixed "foreach_helper_join" frame.join)))
            (if (= s.depth (array-length s.stack))
              (__tl_array-push! s.stack name)
              (set! (array-ref s.stack s.depth) name))
            (+= s.depth 1)
            (splice-blocks! s helpers (& body.slots) count (& frame) (& ret))
            (-= s.depth 1)
            (when
              (>= frame.join 0)
              ;; The open block is the one after the last jump, and is empty.
              (set! s.label frame.join))
            (when (unit-type? (& ret)) (splice-emit! s (Mov dst Unit ret))))
          (return unit))]))
  (set! s.why "a call of a function whose body is not known"))

(define (call-arg [args : (& ir.CompilerIrCallArgs)] [at : i64]) : ir.CompilerIrValue
  (match args
    [(Nil) (Unit)]
    [(One value) value]
    [(Two pair)
      (if (= at 0)
        pair.first
        pair.second)]
    [(Array values) (array-ref values at)]
    [(Sret sret) (array-ref sret.values at)]))

;; Copy COUNT blocks of BODY behind the open block. The first one goes on in it.
(define (splice-blocks!
  [s : (&mut Splice)]
  [helpers : (& ir.CompilerIrFunctionBuilder)]
  [body : (& (__tl_dyn-array ir.CompilerIrBlock))]
  [count : i64]
  [frame : (& Frame)]
  [ret : (& ast.AstType)]) : unit
  (let
    [helper? : bool (> s.depth 0)]
    ;; The label each block starts with here, and the one of the block it ends in.
    [starts : (__tl_dyn-array i64) (__tl_make-array i64 count)]
    [ends : (__tl_dyn-array i64) (__tl_make-array i64 count)]
    [rw : ir.CompilerIrInstrRewrite (ir.compiler-ir-instr-rewrite-new)]
    (for [b (iterator.range 0 count)]
      (match (& (array-ref body b))
        [(Block label _)
          (set!
            (array-ref starts b)
            (if helper?
              (let
                [number : i64 s.next-label]
                (+= s.next-label 1)
                (ir.compiler-ir-label-prefixed "foreach_helper" number))
              label))]))
    (for [b (iterator.range 0 count)]
      (match (& (array-ref body b))
        [(Block _ instrs)
          (if (= b 0)
            (if helper?
              (set! (array-ref starts b) s.label)
              (set! s.label (array-ref starts b)))
            (set! s.label (array-ref starts b)))
          (for [i (iterator.range 0 instrs.len)]
            (when helper? (+= s.count 1))
            (when
              (> s.count helper-budget)
              (set! s.why "helpers past the size limit"))
            (when (> (string.string-length (& s.why)) 0) (return unit))
            (let
              [instr (& (array-ref instrs.slots i))]
              (match instr
                [(Call dst name args _)
                  (splice-call! s helpers frame (+ frame.base dst) name args)]
                [(TailCall name args ty)
                  (let
                    [var : i64 s.next-var]
                    (+= s.next-var 1)
                    (splice-call! s helpers frame var name args)
                    (splice-return! s frame (Var var) ret))]
                [(Return value)
                  (splice-return!
                    s
                    frame
                    (match value
                      [(Some result) (moved-value frame (& result))]
                      [(No) Unit])
                    ret)]
                [_
                  (ir.compiler-ir-instr-rewrite-begin! (&mut rw) instr)
                  (when
                    (> frame.base 0)
                    (for [u (iterator.range 0 rw.uses.len)]
                      (ir.compiler-ir-instr-rewrite-use!
                        (&mut rw)
                        u
                        (moved-value
                          frame
                          (&
                            (ir.compiler-ir-use-value
                              (& (ir.compiler-ir-instr-rewrite-use-at (& rw) u)))))))
                    (when
                      (>= (ir.compiler-ir-instr-dst instr) 0)
                      (ir.compiler-ir-instr-rewrite-def!
                        (&mut rw)
                        (+ frame.base (ir.compiler-ir-instr-dst instr)))))
                  (ir.compiler-ir-instr-rewrite-labels! (&mut rw) instr)
                  (let
                    [phi? : bool
                      (match instr
                        [(Phi _ _ _) true]
                        [_ false])]
                    (for [l (iterator.range 0 rw.labels.len)]
                      (for [t (iterator.range 0 count)]
                        (match (& (array-ref body t))
                          [(Block label _)
                            (when
                              (= label (array-ref rw.labels.slots l))
                              (ir.compiler-ir-instr-rewrite-label!
                                (&mut rw)
                                l
                                (if phi?
                                  (array-ref ends t)
                                  (array-ref starts t)))
                              (break))]))))
                  (splice-emit!
                    s
                    (ir.compiler-ir-instr-rewrite-finish
                      (&mut rw)
                      (owned_view.compiler-owned-element-view
                        (& instrs.slots)
                        i)))])))
          (when (> (string.string-length (& s.why)) 0) (return unit))
          (set! (array-ref ends b) s.label)
          (unless
            (and helper? (= b (- count 1)) (< frame.join 0))
            (splice-end! s -1))]))))

;; The loop with its helper calls replaced, or the reason why not.
(define (with-helpers [loop : (& ScalarLoop)]) : Splice
  (let
    [s : Splice
      (Splice
        (ir.compiler-ir-block-builder-new)
        (ir.compiler-ir-instr-builder-new)
        -1
        0
        (__tl_make-array i64 0)
        0
        loop.next-var
        loop.next-label
        "")]
    (splice-blocks!
      (&mut s)
      (& loop.helpers)
      (& loop.blocks)
      (array-length loop.blocks)
      (& (Frame 0 -1 -1))
      (& (ast.AstType.Unit)))
    s))

(define (vectorize [loop : ScalarLoop]) : GangResult
  (let
    [splice : Splice (with-helpers (& loop))]
    (when (> splice.count helper-budget) (return (HelperSize)))
    (when
      (> (string.string-length (& splice.why)) 0)
      (return (Unsupported splice.why)))
    (let
      [scalar-count : i64 (array-length loop.blocks)]
      [scalar-blocks : (__tl_dyn-array ir.CompilerIrBlock)
        (replace!
          loop.blocks
          (__tl_make-array ir.CompilerIrBlock splice.blocks.len))]
      (for [i (iterator.range 0 splice.blocks.len)]
        (set!
          (array-ref loop.blocks i)
          (owned_view.compiler-owned-element-view (& splice.blocks.slots) i)))
      (set! loop.next-var splice.next-var)
      (set! loop.next-label splice.next-label)
      (vectorize-region loop scalar-blocks scalar-count))))

(define (vectorize-region
  [loop : ScalarLoop]
  [scalar-blocks : (__tl_dyn-array ir.CompilerIrBlock)]
  [scalar-count : i64]) : GangResult
  (let
    [count : i64 (array-length loop.blocks)]
    [index : i64 loop.index]
    [exit : i64 loop.exit-label]
    [masks? : bool loop.tail-masks]
    [start : ir.CompilerIrValue (copy-value (& loop.start))]
    [end : ir.CompilerIrValue (copy-value (& loop.end))]
    [vars : i64 loop.next-var]
    [labels : i64 loop.next-label]
    [g : Gangs
      (Gangs
        loop
        ""
        0
        0
        (__tl_make-array Fact 0)
        (__tl_make-array i64 vars)
        (uniform_vec.new)
        (key_map.new)
        (check_vec.new)
        (Check Unit false Unit -1 0)
        (access_vec.new)
        (loaded_vec.new)
        (value_vec.new)
        (lane_check_vec.new)
        (LaneCheck Unit -1 (I64) -1)
        (i64_vec.new)
        -1
        (i64_vec.new)
        (lane_sum_vec.new)
        (permuted_vec.new)
        (scalars_vec.new)
        (computed_vec.new)
        (key_map.new)
        (ir.compiler-ir-instr-builder-new)
        (i64_vec.new)
        (checked.guarded-arrays-empty index 1)
        (ir.compiler-ir-instr-builder-new)
        (ir.compiler-ir-block-builder-new)
        (ir.compiler-ir-block-builder-new)
        0
        0
        (__tl_make-array ir.CompilerIrMaybeValue count)
        (__tl_make-array ir.CompilerIrMaybeValue count)
        (__tl_make-array ir.CompilerIrMaybeValue count)
        (__tl_make-array i64 count)
        (__tl_make-array i64 count)
        (__tl_make-array i64 count)
        (__tl_make-array i64 count)
        false
        false
        0
        vars
        labels
        -1
        (__tl_make-array i64 0)
        1
        0)]
    (unless
      (order-blocks! (&mut g))
      (return (Unsupported "control flow with a loop or an exit")))
    (scan! (&mut g))
    (when (gave-up? (& g)) (return (Unsupported g.why)))
    (set! g.guards (checked.guarded-arrays-empty index g.lanes))
    (let
      [scalar : i64 (block-label (& g) 0)]
      [header : i64
        (fresh-label!
          (&mut g)
          (if g.masked
            "foreach_avx512_mask_header"
            "foreach_avx2_header"))]
      [body : i64
        (fresh-label!
          (&mut g)
          (if g.masked
            "foreach_avx512_mask_body"
            "foreach_avx2_body"))]
      [ready : i64 (fresh-label! (&mut g) "foreach_gang_ready")]
      [rest : i64 scalar]
      [next : i64 (fresh-var! (&mut g))]
      [fits : i64 (fresh-var! (&mut g))]
      [group : i64 1]
      [wide : i64 (fresh-var! (&mut g))]
      [wide-fits : i64 (fresh-var! (&mut g))]
      [wide-header : i64 (fresh-label! (&mut g) "foreach_group_header")]
      [wide-body : i64 -1]
      [joined : i64 -1]
      [wide-blocks : i64 0]
      ;; A loop that gangs leave from inside tests again at its end, in a block of its own,
      ;; which saves a jump back for each gang. The optimizer turns and unrolls the others.
      [latch : i64 header]
      [wide-latch : i64 wide-header]
      (match (& g.loop.fold)
        [(Some fold)
          (set! masks? false)
          (set! g.folded (fresh-label! (&mut g) "foreach_gang_fold"))
          (when
            (folds-in-registers? fold)
            (set! group (group-size (& g)))
            (set!
              g.sums
              (__tl_make-array i64 (* fold-sums (registers (& g) (& fold.ty)))))
            (for [i (iterator.range 0 (array-length g.sums))]
              (set! (array-ref g.sums i) (fresh-var! (&mut g))))
            (set! rest g.folded))]
        [(No) unit])
      (when
        (> group 1)
        (set! g.copies group)
        (set! joined (fresh-label! (&mut g) "foreach_group_joined"))
        (set!
          g.guards
          (checked.guarded-arrays-widen (& g.guards) (* group g.lanes)))
        (set! g.label (fresh-label! (&mut g) "foreach_group_body"))
        (set! wide-body g.label)
        (for [part (iterator.range 0 group)]
          (set! g.part part)
          (gang-body! (&mut g) (No))
          (when (gave-up? (& g)) (return (Unsupported g.why))))
        (emit! (&mut g) (Mov index (Var wide) (I64)))
        (when
          (> g.blocks.len 0)
          (set! wide-latch (fresh-label! (&mut g) "foreach_group_next")))
        (end-block! (&mut g) (Jump wide-latch) header)
        (set! wide-blocks g.blocks.len)
        (set! g.copies 1)
        (set! g.part 0)
        (set! g.guards (checked.guarded-arrays-widen (& g.guards) g.lanes)))
      (set! g.label body)
      (gang-body! (&mut g) (No))
      (when (gave-up? (& g)) (return (Unsupported g.why)))
      (when g.scalar-tail (set! masks? false))
      (when
        (reorders? (&mut g))
        (return (Unsupported "accesses that a gang would reorder")))
      (when
        (skips-access? (& g))
        (return (Unsupported "accesses in a way that no gang runs")))
      ;; SSE2 stores some of the lanes one by one, which costs more than to run them so.
      ;; The scalar loop can, unless it would read what a lane before has stored.
      (match (& g.loop.backend)
        [(Sse2)
          (when
            (and g.masked (> g.loop.gang 0) (= g.held.len 0))
            (return (Unsupported "a condition of each lane")))]
        [_ unit])
      (emit! (&mut g) (Mov index (Var next) (I64)))
      (when
        (> g.blocks.len wide-blocks)
        (set! latch (fresh-label! (&mut g) "foreach_gang_next")))
      (end-block! (&mut g) (Jump latch) header)
      (let
        [guard : Guard (Guard (ir.compiler-ir-instr-builder-new) (Bool true))]
        [full : i64 g.blocks.len]
        [more : i64 (fresh-var! (&mut g))]
        [whole : i64 (fresh-var! (&mut g))]
        [mask : i64 (fresh-var! (&mut g))]
        [masked : i64 (fresh-label! (&mut g) "foreach_tail_check")]
        [last : i64 (fresh-label! (&mut g) "foreach_tail_mask")]
        (when
          masks?
          (set! rest (fresh-label! (&mut g) "foreach_gang_rest"))
          (set! g.label last)
          (set! g.guards (checked.guarded-arrays-tail g.guards (Var mask)))
          (emit! (&mut g) (TailMask mask (Var index) end g.lanes))
          (gang-body! (&mut g) (Some (Var mask)))
          (when (gave-up? (& g)) (return (Unsupported g.why)))
          (end-block! (&mut g) (Jump exit) rest))
        ;; The guard, in the block that led to the scalar loop.
        (when
          (not (near-literal? (& start)))
          (require-near! (&mut g) (&mut guard) start))
        (when
          (not (near-literal? (& end)))
          (require! (&mut g) (&mut guard) Le end (I64 index-limit) (I64)))
        (if (folds-pairs? (& g) true)
          ;; The scalar loop has an extreme of a few elements before the gangs start.
          (let
            [some : ir.CompilerIrValue
              (guard-value! (&mut g) (&mut guard) Sub end (I64 31) (I64))]
            (require! (&mut g) (&mut guard) Lt start some (I64)))
          (require! (&mut g) (&mut guard) Lt start end (I64)))
        (let
          [stop : ir.CompilerIrValue (check-arrays! (&mut g) (&mut guard))]
          [entry : ir.CompilerIrInstrBuilder guard.out]
          (when
            (and
              (> g.held.len 0)
              (not
                (hold-elements!
                  (&mut g)
                  (&mut scalar-blocks)
                  scalar-count
                  (&mut entry))))
            (return
              (Unsupported
                "elements of other lanes that a helper reads or stores")))
          (ir.compiler-ir-instr-builder-push!
            (&mut entry)
            (Branch guard.ok ready scalar))
          ;; What the gangs share.
          (for [i (iterator.range 0 g.uniforms.len)]
            (when
              (array-ref g.uniforms.slots i).used
              (let
                [out : ir.CompilerIrInstrBuilder
                  (replace! g.body (ir.compiler-ir-instr-builder-new))]
                (define-uniform!
                  (&mut g)
                  (&mut out)
                  (Var (array-ref g.uniforms.slots i).var)
                  false)
                (set! g.body out))))
          (when (gave-up? (& g)) (return (Unsupported g.why)))
          (let
            [gangs : ir.CompilerIrBlockBuilder
              (replace! g.blocks (ir.compiler-ir-block-builder-new))]
            (set! g.label ready)
            (match (& g.loop.fold)
              [(Some fold)
                (for [i (iterator.range 0 (array-length g.sums))]
                  (emit!
                    (&mut g)
                    (Splat
                      (array-ref g.sums i)
                      (match fold.op
                        [(Sum) (I64 0)]
                        [_ (Var fold.acc)])
                      (register-lanes (& g) (& fold.ty))
                      (deref (& fold.ty)))))]
              [(No) unit])
            (if (= group 1)
              (end-block! (&mut g) (Jump header) header)
              (begin
                ;; Gangs that no group ran before need no join.
                (if (= wide-latch wide-header)
                  (begin
                    (let
                      [first : i64 (fresh-var! (&mut g))]
                      [first-fits : i64 (fresh-var! (&mut g))]
                      (gang-test!
                        (&mut g)
                        (* group g.lanes)
                        stop
                        first
                        first-fits
                        wide-header
                        header))
                    (set! g.label wide-header)
                    (gang-test!
                      (&mut g)
                      (* group g.lanes)
                      stop
                      wide
                      wide-fits
                      wide-body
                      joined))
                  (begin
                    (end-block! (&mut g) (Jump wide-header) wide-header)
                    (gang-test!
                      (&mut g)
                      (* group g.lanes)
                      stop
                      wide
                      wide-fits
                      wide-body
                      header)))
                (for [i (iterator.range 0 wide-blocks)]
                  (ir.compiler-ir-block-builder-push!
                    (&mut g.blocks)
                    (owned_view.compiler-owned-element-view (& gangs.slots) i)))
                (when
                  (!= wide-latch wide-header)
                  (set! g.label wide-latch)
                  (gang-test!
                    (&mut g)
                    (* group g.lanes)
                    stop
                    wide
                    wide-fits
                    wide-body
                    joined))
                (set! g.label joined)
                (match (& g.loop.fold)
                  [(Some fold) (join-sums! (&mut g) fold)]
                  [(No) unit])
                (end-block! (&mut g) (Jump header) header)))
            (gang-test! (&mut g) g.lanes stop next fits body rest)
            (for [i (iterator.range wide-blocks full)]
              (ir.compiler-ir-block-builder-push!
                (&mut g.blocks)
                (owned_view.compiler-owned-element-view (& gangs.slots) i)))
            (when
              (!= latch header)
              (set! g.label latch)
              (gang-test! (&mut g) g.lanes stop next fits body rest))
            (when
              masks?
              (emit! (&mut g) (ir.ir-binop more Lt (Var index) end (I64)))
              (end-block! (&mut g) (Branch (Var more) masked exit) masked)
              (emit! (&mut g) (ir.ir-binop whole Le end stop (I64)))
              (end-block! (&mut g) (Branch (Var whole) last scalar) scalar)
              (for [i (iterator.range full gangs.len)]
                (ir.compiler-ir-block-builder-push!
                  (&mut g.blocks)
                  (owned_view.compiler-owned-element-view (& gangs.slots) i))))
            (match (& g.loop.fold)
              [(Some fold)
                (when
                  (or (> (array-length g.sums) 0) (bool-type? (& fold.ty)))
                  (when (= (array-length g.sums) 0) (set! g.label g.folded))
                  (finish-fold! (&mut g) fold)
                  ;; A gang that decided an `all` or `any` is the last one.
                  (end-block!
                    (&mut g)
                    (Jump
                      (if (bool-type? (& fold.ty))
                        exit
                        scalar))
                    scalar))]
              [(No) unit])
            (for [i (iterator.range 0 g.restores.len)]
              (ir.compiler-ir-block-builder-push!
                (&mut g.blocks)
                (owned_view.compiler-owned-element-view (& g.restores.slots) i)))
            (for [i (iterator.range 0 scalar-count)]
              (ir.compiler-ir-block-builder-push!
                (&mut g.blocks)
                (owned_view.compiler-owned-element-view (& scalar-blocks) i)))
            (Vectorized
              (box
                (GangLoop
                  entry
                  g.blocks
                  g.lanes
                  g.masked
                  g.frame-words
                  g.next-var
                  g.next-label)))))))))