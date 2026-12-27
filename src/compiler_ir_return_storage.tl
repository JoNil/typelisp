;; Proofs for the untrusted Sret call-argument role. Declarations are taken
;; from the current IR revision; storage facts are derived from the caller.
(import compiler_ir_types as ir)
(import compiler_ast_types as ast)
(import stdlib.string)
(import stdlib.hashmap)
(import (hashmap.hashmap i64 i64) as names)

(defenum ReturnStorageProof
  (Unavailable)
  (Invalid String)
  (Known (Box ir.CompilerIrReturnStorageAbi)))

(defenum StorageRange
  (Unknown)
  (Unproven)
  (Range i64 i64 i64)
  (GlobalCell i64 i64))

;; Map of program-level inline global cells (`symbol-id -> slot`) so return-
;; storage verification can reject `GlobalAddr` sret operands that name a word
;; global, an unknown symbol, or an inline cell smaller/less-aligned than the
;; callee's ABI.
(defstruct GlobalCells
  (present? bool)
  (index names.Map)
  (sizes (__tl_dyn-array i64))
  (aligns (__tl_dyn-array i64)))

(define (global-cells-none) : GlobalCells
  (GlobalCells
    false
    (names.with-capacity 1)
    (__tl_make-array i64 0)
    (__tl_make-array i64 0)))

(define (global-cells-build [globals : (& globals ir.CompilerIrGlobalSeq)]) : GlobalCells
  (let
    [count : i64 0]
    [i : i64 0]
    [index : names.Map (names.with-capacity (+ (* globals.len 2) 1))]
    [sizes : (__tl_dyn-array i64) (__tl_make-array i64 globals.len)]
    [aligns : (__tl_dyn-array i64) (__tl_make-array i64 globals.len)]
    (while (< i globals.len)
      (match (ir.compiler-ir-global-seq-borrow globals i)
        [(ir.CompilerIrGlobal.Global
          name
          _
          _
          (ir.CompilerIrGlobalStorage.Inline size align))
          (names.insert-ref! (&mut index) (ir.compiler-ir-symbol-id name) count)
          (set! (array-ref sizes count) size)
          (set! (array-ref aligns count) align)
          (set! count (+ count 1))]
        [_ unit])
      (set! i (+ i 1)))
    (GlobalCells true index sizes aligns)))

(define (global-cell-inline?
  [globals : (& globals GlobalCells)]
  [symbol-id : i64]) : bool
  (if (not globals.present?)
    true
    (names.contains? (& globals.index) symbol-id)))

(defstruct StorageFacts
  (:lifetimes blocks params)
  (bases i64)
  (blocks (& blocks ir.CompilerIrBlockSeq))
  (params (& params ir.CompilerIrParamSeq))
  (abi ir.CompilerIrFunctionAbi)
  (definition-block (__tl_dyn-array i64))
  (definition-pos (__tl_dyn-array i64))
  (definition-count (__tl_dyn-array i64))
  (storage-owner (__tl_dyn-array i64))
  (storage-words (__tl_dyn-array i64))
  (storage-invalid (__tl_dyn-array bool)))

(defstruct DeclaredExtent
  (block i64)
  (pos i64)
  (dst i64)
  (source i64)
  (words i64))

(define (facts
  [bases : i64]
  [params : (& params ir.CompilerIrParamSeq)]
  [abi : ir.CompilerIrFunctionAbi]
  [blocks : (& blocks ir.CompilerIrBlockList)]
  [vars : i64]) : (StorageFacts blocks params)
  (let
    [dense : (& blocks ir.CompilerIrBlockSeq)
      (match blocks
        [(ir.CompilerIrBlockList.Array seq) seq])]
    [hidden-return-var : i64
      (match (& abi)
        [(ir.CompilerIrFunctionAbi.ReturnStorage boxed)
          (if (and (>= boxed.index 0) (< boxed.index params.len))
            (match (ir.compiler-ir-param-seq-borrow params boxed.index)
              [(ir.CompilerIrParam.Param _ _ hidden) hidden])
            -1)]
        [_ -1])]
    [out : (StorageFacts blocks params)
      (StorageFacts
        bases
        dense
        params
        abi
        (__tl_make-array i64 vars)
        (__tl_make-array i64 vars)
        (__tl_make-array i64 vars)
        (__tl_make-array i64 0)
        (__tl_make-array i64 0)
        (__tl_make-array bool 0))]
    [extents : (__tl_dyn-array DeclaredExtent)
      (__tl_make-array DeclaredExtent 0)]
    [extent-count : i64 0]
    [i : i64 0]
    (while (< i out.params.len)
      (begin
        (match (ir.compiler-ir-param-seq-borrow out.params i)
          [(ir.CompilerIrParam.Param _ _ var)
            (when
              (and (>= var 0) (< var vars))
              (set!
                (array-ref out.definition-count var)
                (+ 1 (array-ref out.definition-count var)))
              (set! (array-ref out.definition-block var) -1)
              (set! (array-ref out.definition-pos var) i))])
        (set! i (+ i 1))))
    (set! i 0)
    (while (< i out.blocks.len)
      (begin
        (match (ir.compiler-ir-block-seq-borrow out.blocks i)
          [(ir.CompilerIrBlock.Block _ instrs)
            (let
              [count : i64 (ir.compiler-ir-instr-seq-count instrs)]
              [p : i64 0]
              (while (< p count)
                (let
                  [instr (ir.compiler-ir-instr-seq-borrow instrs p)]
                  [dst : i64 (ir.compiler-ir-instr-dst instr)]
                  ;; Final IR may be mutable. Tail-recursion conversion can
                  ;; leave a full-width self copy of the hidden output pointer;
                  ;; it preserves its bits, rather than defining a new address.
                  ;; Only the incoming output has a guaranteed initial value
                  ;; at every use. Other variables retain the single-definition
                  ;; rule, including aliases and local allocation addresses.
                  [identity? : bool
                    (and
                      (>= hidden-return-var 0)
                      (= dst hidden-return-var)
                      (match instr
                        [(ir.CompilerIrInstr.Mov
                            target
                            (ir.CompilerIrValue.Var source)
                            (ast.AstType.U64))
                          (= target source)]
                        [_ false]))]
                  (when
                    (>= dst 0)
                    (match instr
                      [(ir.CompilerIrInstr.AddrOf addr-dst addr-source words)
                        (unless
                          (= words 0)
                          (when
                            (= extent-count (array-length extents))
                            (let
                              [next-cap : i64
                                (if (= extent-count 0)
                                  8
                                  (* extent-count 2))]
                              [grown : (__tl_dyn-array DeclaredExtent)
                                (__tl_make-array DeclaredExtent next-cap)]
                              [k : i64 0]
                              (while (< k extent-count)
                                (set! (array-ref grown k) (array-ref extents k))
                                (set! k (+ k 1)))
                              (set! extents grown)))
                          (set!
                            (array-ref extents extent-count)
                            (DeclaredExtent i p addr-dst addr-source words))
                          (set! extent-count (+ extent-count 1)))]
                      [_ unit]))
                  (when
                    (and (>= dst 0) (< dst vars) (not identity?))
                    (set!
                      (array-ref out.definition-count dst)
                      (+ 1 (array-ref out.definition-count dst)))
                    (set! (array-ref out.definition-block dst) i)
                    (set! (array-ref out.definition-pos dst) p))
                  (set! p (+ p 1)))))])
        (set! i (+ i 1))))
    ;; With no declared extent, the three storage tables stay zero-length and
    ;; neither pass runs.
    (when
      (> extent-count 0)
      (set! out.storage-owner (__tl_make-array i64 vars))
      (set! out.storage-words (__tl_make-array i64 vars))
      (set! out.storage-invalid (__tl_make-array bool vars))
      (storage-facts! (&mut out) (& extents) extent-count))
    out))

;; A positive AddrOf extent declares one object over exactly these slots.
;; Adjacency alone never establishes ownership of an earlier independent slot.
;; The declaration must sit right behind the object's `alloc`.
;; Returns true when at least one `storage-owner` slot was claimed.
(define (storage-declare!
  [facts : (&mut facts (StorageFacts blocks params))]
  [block : i64]
  [position : i64]
  [dst : i64]
  [source : i64]
  [words : i64]) : bool
  (if (not (single? facts dst))
    false
    (begin
      (set! (array-ref facts.storage-words dst) words)
      (if (= words 0)
        false
        (if (or
          (< words 0)
          (not (single? facts source))
          (> words 1152921504606846975))
          (begin
            (set! (array-ref facts.storage-invalid dst) true)
            false)
          (let
            [instrs
              (match (ir.compiler-ir-block-seq-borrow facts.blocks block)
                [(ir.CompilerIrBlock.Block _ instrs) instrs])]
            [i : i64 1]
            [valid? : bool
              (= (ir.compiler-ir-object-words instrs position) words)]
            ;; Only the base is defined: a reserved word holds no value.
            (while (and valid? (< i words))
              (set!
                valid?
                (= (array-ref facts.definition-count (- source i)) 0))
              (set! i (+ i 1)))
            (if (not valid?)
              (begin
                (set! (array-ref facts.storage-invalid dst) true)
                false)
              (begin
                (set! i 0)
                (while (< i words)
                  (let
                    [slot : i64 (- source i)]
                    [previous : i64 (array-ref facts.storage-owner slot)]
                    (when
                      (and (> previous 0) (not (= previous (+ dst 1))))
                      (set!
                        (array-ref facts.storage-invalid (- previous 1))
                        true)
                      (set! (array-ref facts.storage-invalid dst) true))
                    (set! (array-ref facts.storage-owner slot) (+ dst 1))
                    (set! i (+ i 1))))
                true))))))))

;; A claimed storage slot cannot simultaneously be an independent scalar
;; value. Ordinary aliases created with AddrOf are checked separately below.
(define (storage-value-use!
  [owners : (& (__tl_dyn-array i64))]
  [invalid : (&mut (__tl_dyn-array bool))]
  [var : i64]) : unit
  (when
    (and (>= var 0) (< var (array-length owners)))
    (let
      [owner : i64 (array-ref owners var)]
      (when (> owner 0) (set! (array-ref invalid (- owner 1)) true)))))

(define (storage-facts!
  [facts : (&mut facts (StorageFacts blocks params))]
  [extents : (& extents (__tl_dyn-array DeclaredExtent))]
  [extent-count : i64]) : unit
  (let
    [claimed? : bool false]
    [e : i64 0]
    ;; Pass 0: declare only the recorded non-zero AddrOf extents directly
    ;; without rescanning every instruction in the function.
    (while (< e extent-count)
      (let
        [ext (& (array-ref extents e))]
        (when
          (storage-declare!
            facts
            ext.block
            ext.pos
            ext.dst
            ext.source
            ext.words)
          (set! claimed? true))
        (set! e (+ e 1))))
    ;; Pass 1 only reads `storage-owner`; if no extent claimed any slot,
    ;; nothing can be invalidated by value uses.
    (when
      claimed?
      (let
        [ids : ir.CompilerIrIdList (ir.compiler-ir-id-list-new)]
        [b : i64 0]
        (while (< b facts.blocks.len)
          (match (ir.compiler-ir-block-seq-borrow facts.blocks b)
            [(ir.CompilerIrBlock.Block _ instrs)
              (let
                [count : i64 (ir.compiler-ir-instr-seq-count instrs)]
                [i : i64 0]
                (while (< i count)
                  (let
                    [instr (ir.compiler-ir-instr-seq-borrow instrs i)]
                    (match instr
                      [(ir.CompilerIrInstr.AddrOf dst source _)
                        (when
                          (and
                            (>= source 0)
                            (< source (array-length facts.storage-owner)))
                          (let
                            [owner : i64 (array-ref facts.storage-owner source)]
                            (when
                              (and (> owner 0) (not (= owner (+ dst 1))))
                              (set!
                                (array-ref facts.storage-invalid (- owner 1))
                                true))))]
                      [_
                        (let
                          [short : ir.CompilerIrShortVarUses
                            (ir.compiler-ir-instr-short-var-uses instr)]
                          (if (>= short.second -2)
                            (begin
                              (storage-value-use!
                                (& facts.storage-owner)
                                (&mut facts.storage-invalid)
                                short.first)
                              (storage-value-use!
                                (& facts.storage-owner)
                                (&mut facts.storage-invalid)
                                short.second))
                            (begin
                              (set! ids.len 0)
                              (ir.compiler-ir-instr-complex-use-var-ids-into!
                                instr
                                (&mut ids))
                              (for [id (& ids)]
                                (storage-value-use!
                                  (& facts.storage-owner)
                                  (&mut facts.storage-invalid)
                                  (deref id))))))])
                    (set! i (+ i 1)))))])
          (set! b (+ b 1)))))))

(define (single? [facts : (& facts (StorageFacts blocks params))] [var : i64]) : bool
  (and
    (>= var 0)
    (< var (array-length facts.definition-count))
    (= (array-ref facts.definition-count var) 1)))

(define (incoming-range
  [facts : (& facts (StorageFacts blocks params))]
  [var : i64]) : StorageRange
  (match (& facts.abi)
    [(ir.CompilerIrFunctionAbi.ReturnStorage boxed)
      (if (and (>= boxed.index 0) (< boxed.index facts.params.len))
        (match (ir.compiler-ir-param-seq-borrow facts.params boxed.index)
          [(ir.CompilerIrParam.Param _ _ hidden)
            (if (= hidden var)
              (StorageRange.Range (- 0 (+ var 1)) boxed.bytes boxed.alignment)
              (StorageRange.Unknown))])
        (StorageRange.Unknown))]
    [_ (StorageRange.Unknown)]))

(define (addressed-range
  [facts : (& facts (StorageFacts blocks params))]
  [dst : i64]
  [source : i64]) : StorageRange
  (if (or (not (single? facts dst)) (not (single? facts source)))
    (StorageRange.Unknown)
    (if (>= dst (array-length facts.storage-words))
      (StorageRange.Unproven)
      (let
        [words : i64 (array-ref facts.storage-words dst)]
        (cond
          [(array-ref facts.storage-invalid dst) (StorageRange.Unknown)]
          [(= words 0) (StorageRange.Unproven)]
          [(> words 0) (StorageRange.Range source (* words 8) 8)]
          [else (StorageRange.Unknown)])))))

;; Power-of-two stack alignment `A` in `16..4096` for an alignment mask `-A`,
;; else 0.
(define (aligned-stack-align [mask : i64]) : i64
  (if (>= mask 0)
    0
    (let
      [align : i64 (- 0 mask)]
      (if (and (>= align 16) (<= align 4096) (= (bit-and align (- align 1)) 0))
        align
        0))))

;; Extract the raw base pointer from `padded = base + (align - 1)` (u64),
;; matching either operand order.
(define (aligned-stack-base
  [facts : (& facts (StorageFacts blocks params))]
  [padded : i64]
  [align : i64]) : ir.CompilerIrMaybeValue
  (if (not (single? facts padded))
    (ir.CompilerIrMaybeValue.No)
    (let
      [block : i64 (array-ref facts.definition-block padded)]
      [position : i64 (array-ref facts.definition-pos padded)]
      (if (< block 0)
        (ir.CompilerIrMaybeValue.No)
        (match (ir.compiler-ir-block-seq-borrow facts.blocks block)
          [(ir.CompilerIrBlock.Block _ instrs)
            (match (ir.compiler-ir-instr-seq-borrow instrs position)
              [(ir.CompilerIrInstr.BinOp _ (ir.CompilerIrBinOp.Add) lhs rhs ty)
                (if (not (ir.ir-type-ref-u64? (& (ir.ir-type-unpack ty))))
                  (ir.CompilerIrMaybeValue.No)
                  (let
                    [need : i64 (- align 1)]
                    (match (& rhs)
                      [(ir.CompilerIrValue.I64 k)
                        (if (= k need)
                          (ir.CompilerIrMaybeValue.Some lhs)
                          (ir.CompilerIrMaybeValue.No))]
                      [_
                        (match (& lhs)
                          [(ir.CompilerIrValue.I64 k)
                            (if (= k need)
                              (ir.CompilerIrMaybeValue.Some rhs)
                              (ir.CompilerIrMaybeValue.No))]
                          [_ (ir.CompilerIrMaybeValue.No)])])))]
              [_ (ir.CompilerIrMaybeValue.No)])])))))

(define (range-output?
  [facts : (& facts (StorageFacts blocks params))]
  [root : i64]
  [output : ast.AstType]) : bool
  (if (< root 0)
    (match (& facts.abi)
      [(ir.CompilerIrFunctionAbi.ReturnStorage abi)
        (ast.ast-type-abi-eq-with-seg-bases?
          facts.bases
          output
          (deref (& abi.output)))]
      [_ false])
    (if (not (single? facts root))
      false
      (let
        [block : i64 (array-ref facts.definition-block root)]
        [position : i64 (array-ref facts.definition-pos root)]
        (if (< block 0)
          false
          (match (ir.compiler-ir-block-seq-borrow facts.blocks block)
            [(ir.CompilerIrBlock.Block _ instrs)
              (match (ir.compiler-ir-instr-seq-borrow instrs position)
                [(ir.CompilerIrInstr.Alloc _ ty)
                  (ast.ast-type-abi-eq-with-seg-bases? facts.bases output ty)]
                [_ false])]))))))

;; The range of a join: one exact range when every arm has it. Arms that are
;; all storage pointers but share no single declared extent prove no range, and
;; the call keeps no storage claim (Unproven); an arm that is not a storage
;; pointer makes the join one too (Unknown).
(define (range-join [left : StorageRange] [right : StorageRange]) : StorageRange
  (match left
    [(StorageRange.Unknown) (StorageRange.Unknown)]
    [(StorageRange.Unproven)
      (match right
        [(StorageRange.Unknown) (StorageRange.Unknown)]
        [_ (StorageRange.Unproven)])]
    [(StorageRange.Range root bytes align)
      (match right
        [(StorageRange.Range other count other-align)
          (if (and (= root other) (= bytes count))
            (StorageRange.Range
              root
              bytes
              (if (< align other-align)
                align
                other-align))
            (StorageRange.Unproven))]
        [(StorageRange.Unproven) (StorageRange.Unproven)]
        [(StorageRange.GlobalCell _ _) (StorageRange.Unknown)]
        [(StorageRange.Unknown) (StorageRange.Unknown)])]
    [(StorageRange.GlobalCell bytes align)
      (match right
        [(StorageRange.GlobalCell other-bytes other-align)
          (StorageRange.GlobalCell
            (if (< bytes other-bytes)
              bytes
              other-bytes)
            (if (< align other-align)
              align
              other-align))]
        [(StorageRange.Unproven) (StorageRange.Unproven)]
        [(StorageRange.Range _ _ _) (StorageRange.Unknown)]
        [(StorageRange.Unknown) (StorageRange.Unknown)])]))

;; The budget is shared across branches, not reset at each recursive edge.
;; Exhaustion supplies no proof. Phi/Select keep a range only when every arm
;; has the same one (`range-join`), and GEP admits only zero offsets; interior
;; pointers cannot borrow root capacity.
(define (range-with-globals
  [facts : (& facts (StorageFacts blocks params))]
  [globals : (& globals GlobalCells)]
  [value : ir.CompilerIrValue]
  [budget : (&mut budget i64)]) : StorageRange
  (if (<= (deref budget) 0)
    (StorageRange.Unknown)
    (begin
      (set! (deref budget) (- (deref budget) 1))
      (match value
        [(ir.CompilerIrValue.Var var)
          (if (not (single? facts var))
            (StorageRange.Unknown)
            (let
              [block : i64 (array-ref facts.definition-block var)]
              [position : i64 (array-ref facts.definition-pos var)]
              (if (< block 0)
                (incoming-range facts var)
                (match (ir.compiler-ir-block-seq-borrow facts.blocks block)
                  [(ir.CompilerIrBlock.Block _ instrs)
                    (match (ir.compiler-ir-instr-seq-borrow instrs position)
                      [(ir.CompilerIrInstr.AddrOf dst source _storage-words)
                        (addressed-range facts dst source)]
                      [(ir.CompilerIrInstr.Mov _ source _)
                        (range-with-globals facts globals source budget)]
                      [(ir.CompilerIrInstr.Cast _ source from to)
                        (if (ir.compiler-ir-storage-address-cast? from to)
                          (range-with-globals facts globals source budget)
                          (StorageRange.Unknown))]
                      [(ir.CompilerIrInstr.Gep _ base offset _)
                        (if (match offset
                          [(ir.CompilerIrValue.I64 n) (= n 0)]
                          [_ false])
                          (range-with-globals facts globals base budget)
                          (StorageRange.Unknown))]
                      [(ir.CompilerIrInstr.Phi _ inputs _)
                        (let
                          [count : i64 (cast inputs.len : i64)]
                          (if (<= count 0)
                            (StorageRange.Unknown)
                            (let
                              [first
                                (ir.compiler-ir-phi-input-seq-borrow inputs 0)]
                              [found : StorageRange
                                (range-with-globals
                                  facts
                                  globals
                                  (deref (& first.value))
                                  budget)]
                              [i : i64 1]
                              (while (and (< i count) (> (deref budget) 0))
                                (let
                                  [input
                                    (ir.compiler-ir-phi-input-seq-borrow
                                      inputs
                                      i)]
                                  (set!
                                    found
                                    (range-join
                                      found
                                      (range-with-globals
                                        facts
                                        globals
                                        (deref (& input.value))
                                        budget)))
                                  (set! i (+ i 1))))
                              (if (= i count)
                                found
                                (StorageRange.Unknown)))))]
                      [(ir.CompilerIrInstr.Select payload)
                        (match payload
                          [(fields on-true on-false)
                            (range-join
                              (range-with-globals facts globals on-true budget)
                              (range-with-globals facts globals on-false budget))])]
                      [(ir.CompilerIrInstr.BinOp
                          _
                          (ir.CompilerIrBinOp.BitAnd)
                          lhs
                          rhs
                          ty)
                        (if (not
                          (ir.ir-type-ref-u64? (& (ir.ir-type-unpack ty))))
                          (StorageRange.Unknown)
                          (let
                            [align : i64
                              (match (& rhs)
                                [(ir.CompilerIrValue.I64 mask)
                                  (aligned-stack-align mask)]
                                [_
                                  (match (& lhs)
                                    [(ir.CompilerIrValue.I64 mask)
                                      (aligned-stack-align mask)]
                                    [_ 0])])]
                            [padded : i64
                              (match (& rhs)
                                [(ir.CompilerIrValue.I64 _)
                                  (match (& lhs)
                                    [(ir.CompilerIrValue.Var v) v]
                                    [_ -1])]
                                [_
                                  (match (& lhs)
                                    [(ir.CompilerIrValue.I64 _)
                                      (match (& rhs)
                                        [(ir.CompilerIrValue.Var v) v]
                                        [_ -1])]
                                    [_ -1])])]
                            (if (or (<= align 0) (< padded 0))
                              (StorageRange.Unknown)
                              (match (aligned-stack-base facts padded align)
                                [(ir.CompilerIrMaybeValue.Some base-val)
                                  (match (range-with-globals
                                    facts
                                    globals
                                    base-val
                                    budget)
                                    [(StorageRange.Range
                                        root
                                        raw-bytes
                                        raw-align)
                                      (let
                                        [pad : i64 (- align 8)]
                                        (if (and
                                          (>= raw-align 8)
                                          (>= raw-bytes pad))
                                          (StorageRange.Range
                                            root
                                            (- raw-bytes pad)
                                            align)
                                          (StorageRange.Unknown)))]
                                    [_ (StorageRange.Unknown)])]
                                [(ir.CompilerIrMaybeValue.No)
                                  (StorageRange.Unknown)]))))]
                      [_ (StorageRange.Unknown)])]))))]
        ;; When program globals are in scope, a `GlobalAddr` proves storage
        ;; only if it names an `Inline` global cell whose size and alignment
        ;; can be checked against the callee ABI.
        [(ir.CompilerIrValue.GlobalAddr sym)
          (if (not globals.present?)
            (StorageRange.Unproven)
            (match (names.get (& globals.index) (ir.compiler-ir-symbol-id sym))
              [(names.LookupFound slot)
                (StorageRange.GlobalCell
                  (array-ref globals.sizes slot)
                  (array-ref globals.aligns slot))]
              [(names.LookupMissing) (StorageRange.Unknown)]))]
        [_ (StorageRange.Unknown)]))))

(define (range
  [facts : (& facts (StorageFacts blocks params))]
  [value : ir.CompilerIrValue]
  [budget : (&mut budget i64)]) : StorageRange
  (let
    [empty : GlobalCells (global-cells-none)]
    (range-with-globals facts (& empty) value budget)))

(define (call-shape
  [bases : i64]
  [args : (& args ir.CompilerIrCallArgs)]
  [result : ast.AstType]
  [declaration : (Box ir.CompilerIrReturnStorageAbi)]) : ReturnStorageProof
  (let
    [abi (& (deref declaration))]
    (match args
      [(ir.CompilerIrCallArgs.Sret sret)
        (cond
          [(!= sret.index abi.index)
            (ReturnStorageProof.Invalid
              "sret argument position differs from callee ABI")]
          [(!=
              (array-length sret.values)
              (ast.ast-type-list-len abi.physical-params))
            (ReturnStorageProof.Invalid
              "sret physical argument count differs from callee ABI")]
          [(not
              (ast.ast-type-abi-eq-with-seg-bases?
                bases
                result
                (deref (& abi.physical-result))))
            (ReturnStorageProof.Invalid
              "sret physical result differs from callee ABI")]
          [else (ReturnStorageProof.Known declaration)])]
      [_ (ReturnStorageProof.Unavailable)])))

(define (direct
  [bases : i64]
  [catalog : (& catalog ir.CompilerIrReturnStorageIndex)]
  [callee : i64]
  [expected-c : i64]
  [args : (& args ir.CompilerIrCallArgs)]
  [result : ast.AstType]) : ReturnStorageProof
  (if (> (string.string-length catalog.problem) 0)
    (ReturnStorageProof.Invalid (string.copy catalog.problem))
    (let
      [index : i64 (ir.ir-lane-find (& catalog.names) callee)]
      (if (= index -2)
        (ReturnStorageProof.Unavailable)
        (if (or (< index 0) (>= index catalog.len))
          (ReturnStorageProof.Invalid "ambiguous sret callee declaration")
          (let
            [decl (& (array-ref catalog.declarations index))]
            (if (or
              (and (>= expected-c 0) (!= decl.c-abi? (> expected-c 0)))
              (not
                (match (& decl.signature)
                  [(ast.AstType.CFunc _ mode)
                    (and
                      (= expected-c 2)
                      (match mode
                        [(ast.AstCFunctionMode.NonNull) true]
                        [(ast.AstCFunctionMode.UnsafeNonNull) true]
                        [_ false]))]
                  [_ (!= expected-c 2)])))
              (ReturnStorageProof.Invalid
                "sret callee uses a different calling convention")
              (match (& decl.storage)
                [(ir.CompilerIrReturnStorage.Some abi)
                  (call-shape
                    bases
                    args
                    result
                    (box (ir.clone-compiler-ir-return-storage-abi abi)))]
                [(ir.CompilerIrReturnStorage.None)
                  (if (or
                    decl.c-abi?
                    (match (& decl.signature)
                      [(ast.AstType.Func _ _) true]
                      [_ false]))
                    ;; A foreign declaration can lack a lowered aggregate
                    ;; contract (for example a variadic signature). Its source
                    ;; result still disproves a forged scalar sret claim.
                    (match (ir.compiler-ir-return-storage-foreign-signature
                      bases
                      (deref (& decl.signature)))
                      [(ast.AstType.Func _ ret-id)
                        (let
                          [ret : ast.AstType
                            (ast.ast-type-segment-bases-get bases ret-id)]
                          (if (ir.compiler-ir-return-storage-type? ret)
                            (ReturnStorageProof.Unavailable)
                            (ReturnStorageProof.Invalid
                              "sret callee does not return an inline aggregate")))]
                      [_
                        (ReturnStorageProof.Invalid
                          "sret callee has a malformed foreign signature")])
                    (ReturnStorageProof.Invalid
                      "sret callee has no return-storage convention"))]))))))))

(define (storage-equal?
  [bases : i64]
  [left : (& left ir.CompilerIrReturnStorage)]
  [right : (& right ir.CompilerIrReturnStorage)]) : bool
  (match left
    [(ir.CompilerIrReturnStorage.None)
      (match right
        [(ir.CompilerIrReturnStorage.None) true]
        [_ false])]
    [(ir.CompilerIrReturnStorage.Some a)
      (match right
        [(ir.CompilerIrReturnStorage.Some b)
          (ir.compiler-ir-return-storage-abi-equal? bases a b)]
        [_ false])]))

(define (function-abi-equal?
  [bases : i64]
  [left : (& left ir.CompilerIrFunctionAbi)]
  [right : (& right ir.CompilerIrFunctionAbi)]) : bool
  (match left
    [(ir.CompilerIrFunctionAbi.Ordinary)
      (match right
        [(ir.CompilerIrFunctionAbi.Ordinary) true]
        [_ false])]
    [(ir.CompilerIrFunctionAbi.ReturnStorage a)
      (match right
        [(ir.CompilerIrFunctionAbi.ReturnStorage b)
          (ir.compiler-ir-return-storage-abi-equal? bases a b)]
        [_ false])]
    [(ir.CompilerIrFunctionAbi.SpmdPrivate a)
      (match right
        [(ir.CompilerIrFunctionAbi.SpmdPrivate b)
          (ir.compiler-ir-spmd-private-abi-eq-ref? bases a b)]
        [_ false])]))

;; Only a canonical non-null CFunc value signature establishes an indirect C
;; calling convention. Consumers must not supply a type manufactured by a raw
;; cast. An erased/unknown function value supplies no storage-reuse proof.
(define (indirect-c
  [bases : i64]
  [catalog : (& catalog ir.CompilerIrReturnStorageIndex)]
  [callee-type : ast.AstType]
  [args : (& args ir.CompilerIrCallArgs)]
  [result : ast.AstType]) : ReturnStorageProof
  (let
    [budget : i64 4096]
    (when
      (> (string.string-length catalog.problem) 0)
      (return
        (ReturnStorageProof.Invalid
          "invalid return-storage declaration catalog")))
    (when (< catalog.type-count 0) (return (ReturnStorageProof.Unavailable)))
    (unless
      (ir.compiler-ir-return-storage-type-valid?
        bases
        catalog.type-count
        callee-type
        (&mut budget)
        64)
      (return
        (ReturnStorageProof.Invalid "invalid indirect sret type identity")))
    (match callee-type
      [(ast.AstType.CFunc signature-id mode)
        (if (match mode
          [(ast.AstCFunctionMode.NonNull) true]
          [(ast.AstCFunctionMode.UnsafeNonNull) true]
          [_ false])
          (let
            [signature : ast.AstType
              (ast.ast-type-segment-bases-get bases signature-id)]
            [found : ReturnStorageProof (ReturnStorageProof.Unavailable)]
            [i : i64 0]
            (match (& signature)
              [(ast.AstType.Func _ result-id)
                (let
                  [source-result : ast.AstType
                    (ast.ast-type-segment-bases-get bases result-id)]
                  (if (not (ir.compiler-ir-return-storage-type? source-result))
                    (ReturnStorageProof.Invalid
                      "indirect sret signature does not return an inline aggregate")
                    (begin
                      (while (< i catalog.len)
                        (let
                          [decl (& (array-ref catalog.declarations i))]
                          (when
                            (and
                              decl.c-abi?
                              (ast.ast-type-eq-with-seg-bases?
                                bases
                                signature
                                (ir.compiler-ir-return-storage-foreign-signature
                                  bases
                                  (deref (& decl.signature)))))
                            (match (& decl.storage)
                              [(ir.CompilerIrReturnStorage.None) unit]
                              [(ir.CompilerIrReturnStorage.Some abi)
                                (match (& found)
                                  [(ReturnStorageProof.Known previous)
                                    (unless
                                      (ir.compiler-ir-return-storage-abi-equal?
                                        bases
                                        previous
                                        abi)
                                      (return
                                        (ReturnStorageProof.Invalid
                                          "conflicting indirect sret ABI declarations")))]
                                  [_
                                    (set!
                                      found
                                      (ReturnStorageProof.Known
                                        (box
                                          (ir.clone-compiler-ir-return-storage-abi
                                            abi))))])]))
                          (set! i (+ i 1))))
                      (match found
                        [(ReturnStorageProof.Known abi)
                          (call-shape bases args result abi)]
                        [_ (ReturnStorageProof.Unavailable)]))))]
              [_
                (ReturnStorageProof.Invalid
                  "indirect sret callee has a malformed CFunc signature")]))
          (ReturnStorageProof.Invalid
            "indirect sret requires a non-null CFunc signature"))]
      [_ (ReturnStorageProof.Unavailable)])))

(defenum CalleeEvidence
  (Unknown)
  (Named i64)
  (ExternalValue i64)
  (Typed ast.AstType))

(define (callee-evidence
  [facts : (& facts (StorageFacts blocks params))]
  [value : ir.CompilerIrValue]
  [fuel : i64]) : CalleeEvidence
  (if (<= fuel 0)
    (CalleeEvidence.Unknown)
    (match value
      [(ir.CompilerIrValue.Function name) (CalleeEvidence.Named name)]
      [(ir.CompilerIrValue.Var var)
        (if (not (single? facts var))
          (CalleeEvidence.Unknown)
          (let
            [block : i64 (array-ref facts.definition-block var)]
            [position : i64 (array-ref facts.definition-pos var)]
            (if (< block 0)
              (match (ir.compiler-ir-param-seq-borrow facts.params position)
                [(ir.CompilerIrParam.Param _ ty _) (CalleeEvidence.Typed ty)])
              (match (ir.compiler-ir-block-seq-borrow facts.blocks block)
                [(ir.CompilerIrBlock.Block _ instrs)
                  (match (ir.compiler-ir-instr-seq-borrow instrs position)
                    [(ir.CompilerIrInstr.Mov _ source _)
                      (callee-evidence facts source (- fuel 1))]
                    [(ir.CompilerIrInstr.Load
                        _
                        (ir.CompilerIrValue.GlobalAddr name)
                        _)
                      (CalleeEvidence.ExternalValue name)]
                    ;; A cast or raw load may produce the right physical bits
                    ;; without preserving a callable declaration contract.
                    [_ (CalleeEvidence.Unknown)])]))))]
      [_ (CalleeEvidence.Unknown)])))

(define (indirect
  [bases : i64]
  [catalog : (& catalog ir.CompilerIrReturnStorageIndex)]
  [facts : (& facts (StorageFacts blocks params))]
  [value : ir.CompilerIrValue]
  [c? : bool]
  [args : (& args ir.CompilerIrCallArgs)]
  [result : ast.AstType]) : ReturnStorageProof
  (match (callee-evidence facts value 64)
    [(CalleeEvidence.Named name)
      (direct
        bases
        catalog
        name
        (if c?
          1
          0)
        args
        result)]
    [(CalleeEvidence.ExternalValue name)
      (if c?
        (direct bases catalog name 2 args result)
        ;; A language closure stored in an ordinary global has no captured C
        ;; contract. Never infer its environment/callable identity here.
        (ReturnStorageProof.Unavailable))]
    [(CalleeEvidence.Typed ty)
      (if c?
        (match (& ty)
          [(ast.AstType.CFunc _ _) (indirect-c bases catalog ty args result)]
          [_
            (ReturnStorageProof.Invalid
              "indirect C sret callee lacks a CFunc signature")])
        (match ty
          [(ast.AstType.CFunc _ _)
            (ReturnStorageProof.Invalid
              "CFunc sret callee uses the internal calling convention")]
          [_ (ReturnStorageProof.Unavailable)]))]
    [_ (ReturnStorageProof.Unavailable)]))

(define (instruction-contract
  [bases : i64]
  [catalog : (& catalog ir.CompilerIrReturnStorageIndex)]
  [facts : (& facts (StorageFacts blocks params))]
  [instr : (& instr ir.CompilerIrInstr)]) : ReturnStorageProof
  (if (> (string.string-length catalog.problem) 0)
    (ReturnStorageProof.Invalid "invalid return-storage declaration catalog")
    (match instr
      [(ir.CompilerIrInstr.Call _ name args result)
        (direct bases catalog name -1 args (ir.ir-type-unpack result))]
      [(ir.CompilerIrInstr.CallIndirect payload)
        (match payload
          [(fields callee args ty)
            (indirect bases catalog facts callee false args ty)])]
      [(ir.CompilerIrInstr.CallIndirectC payload)
        (match payload
          [(fields callee args ty)
            (indirect bases catalog facts callee true args ty)])]
      [_ (ReturnStorageProof.Unavailable)])))

(define (marked-pointer [instr : (& instr ir.CompilerIrInstr)]) : ir.CompilerIrMaybeValue
  (let
    [args
      (match instr
        [(ir.CompilerIrInstr.Call _ _ args _) args]
        [(ir.CompilerIrInstr.CallIndirect payload) (& payload.args)]
        [(ir.CompilerIrInstr.CallIndirectC payload) (& payload.args)]
        [_ (return (ir.CompilerIrMaybeValue.No))])]
    (match args
      [(ir.CompilerIrCallArgs.Sret sret)
        (if (and (>= sret.index 0) (< sret.index (array-length sret.values)))
          (ir.CompilerIrMaybeValue.Some (array-ref sret.values sret.index))
          (ir.CompilerIrMaybeValue.No))]
      [_ (ir.CompilerIrMaybeValue.No)])))

(define (instruction-proof-with-globals
  [bases : i64]
  [catalog : (& catalog ir.CompilerIrReturnStorageIndex)]
  [facts : (& facts (StorageFacts blocks params))]
  [globals : (& globals GlobalCells)]
  [instr : (& instr ir.CompilerIrInstr)]) : ReturnStorageProof
  (match (marked-pointer instr)
    [(ir.CompilerIrMaybeValue.No) (ReturnStorageProof.Unavailable)]
    [(ir.CompilerIrMaybeValue.Some pointer)
      (let
        [budget : i64 256]
        [storage : StorageRange
          (range-with-globals facts globals pointer (&mut budget))]
        (match storage
          [(StorageRange.Unproven) (ReturnStorageProof.Unavailable)]
          [(StorageRange.Unknown)
            (if (<= budget 0)
              (ReturnStorageProof.Unavailable)
              (ReturnStorageProof.Invalid
                "sret argument is not a proven inline output range"))]
          [(StorageRange.GlobalCell bytes align)
            (match (instruction-contract bases catalog facts instr)
              [(ReturnStorageProof.Known boxed)
                (cond
                  [(< bytes (deref boxed).bytes)
                    (ReturnStorageProof.Invalid
                      "sret inline global cell is smaller than callee ABI")]
                  [(< align (deref boxed).alignment)
                    (ReturnStorageProof.Invalid
                      "sret inline global cell alignment is smaller than callee ABI")]
                  [else (ReturnStorageProof.Known boxed)])]
              [(ReturnStorageProof.Invalid message)
                (ReturnStorageProof.Invalid message)]
              [(ReturnStorageProof.Unavailable)
                (ReturnStorageProof.Unavailable)])]
          [(StorageRange.Range root bytes align)
            (match (instruction-contract bases catalog facts instr)
              [(ReturnStorageProof.Known boxed)
                (let
                  [abi (& (deref boxed))]
                  (cond
                    [(not (range-output? facts root (deref (& abi.output))))
                      (ReturnStorageProof.Invalid
                        "sret allocation type differs from callee output")]
                    [(< bytes abi.bytes)
                      (ReturnStorageProof.Invalid
                        "sret output range is smaller than callee ABI")]
                    [(< align abi.alignment)
                      (ReturnStorageProof.Invalid
                        "sret output range alignment is smaller than callee ABI")]
                    [else (ReturnStorageProof.Known boxed)]))]
              [(ReturnStorageProof.Invalid message)
                (ReturnStorageProof.Invalid message)]
              [(ReturnStorageProof.Unavailable)
                (ReturnStorageProof.Unavailable)])]))]))

(define (instruction-proof
  [bases : i64]
  [catalog : (& catalog ir.CompilerIrReturnStorageIndex)]
  [facts : (& facts (StorageFacts blocks params))]
  [instr : (& instr ir.CompilerIrInstr)]) : ReturnStorageProof
  (let
    [empty : GlobalCells (global-cells-none)]
    (instruction-proof-with-globals bases catalog facts (& empty) instr)))