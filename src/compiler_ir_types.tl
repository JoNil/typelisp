;; compiler_ir_types.tl - Self-hosted compiler IR model.
;;
;; Shared IR and its supporting closure stay independent of consuming layers.
(import stdlib.iterator)
(import stdlib.clone)
(import stdlib.string)
(import compiler_intern as ci)
(import compiler_intern_state as cis)
(import compiler_builtin_ids as cbi)
(import compiler_ast_types as ast)
(import stdlib.str_cat_runtime as str_cat)
(import stdlib.text_buf)
(import stdlib.hash)
(import stdlib.hashmap)
(import stdlib.arena)
(import stdlib.comptime)
(import stdlib.dense_list)
(import compiler_owned_view as owned_view)
(import (hashmap.hashmap i64 i64) as ir_i64_i64_map)

(defmacro (ir-uninit [T : type] [n : Expr]) : Expr
  `(unsafe
    (__tl_make-array-uninit ,T ,n)))

(defstruct CompilerDebugFormalTypes
  (items (__tl_dyn-array i64)))

(define (clone-compiler-debug-formal-types
  [types : (& CompilerDebugFormalTypes)]) : CompilerDebugFormalTypes
  (let
    [count : i64 (array-length types.items)]
    [items : (__tl_dyn-array i64) (__tl_make-array i64 count)]
    (for [i (iterator.range 0 count)]
      (set! (array-ref items i) (array-ref types.items i)))
    (CompilerDebugFormalTypes items)))

(import (hashmap.hashmap i64 CompilerDebugFormalTypes) as ir_debug_formal_map)

(defenum CompilerIrBinOp
  (Add)
  (Sub)
  (Mul)
  (Div)
  (Mod)
  (SafeDiv)
  (SafeMod)
  (Eq)
  (Ne)
  (Lt)
  (Le)
  (Gt)
  (Ge)
  ;; IR-only masked-zero comparisons. These are introduced after use-count
  ;; analysis proves that an integer BitAnd feeds only a zero comparison, so
  ;; the backend can lower the operation directly with `test` without
  ;; materializing the BitAnd result.
  (BitTestEq)
  (BitTestNe)
  (And)
  (Or)
  (BitAnd)
  (BitOr)
  (BitXor)
  ;; Scalar shifts carry the independently typed RHS count encoded as unit
  ;; variants so `CompilerIrBinOp` stays a one-word Copy enum (8 B) instead of
  ;; inflating every `BinOp` instruction with a 24 B `AstType`. The BinOp
  ;; instruction's type field remains the lhs/result type; the encoded count
  ;; type is metadata used by lowering, optimization, and backend guards.
  (ShlI8)
  (ShlI16)
  (ShlI32)
  (ShlI64)
  (ShlU8)
  (ShlU16)
  (ShlU32)
  (ShlU64)
  (ShlOther)
  (ShrI8)
  (ShrI16)
  (ShrI32)
  (ShrI64)
  (ShrU8)
  (ShrU16)
  (ShrU32)
  (ShrU64)
  (ShrOther)
  ;; IR-only rotate right by an immediate count in `(0, width)`. The optimizer
  ;; forms it from `bit_or (shr x k) (shl x (width - k))` over an unsigned
  ;; 32/64-bit `x` once both shifts are single-use, so the backend emits one
  ;; `ror` instead of two shifts and an `or`. The count is an `i64` constant.
  (Rotr))

(define (compiler-ir-binop-shl [rhs-ty : (& ast.AstType)]) : CompilerIrBinOp
  (match rhs-ty
    [(I8) (ShlI8)]
    [(I16) (ShlI16)]
    [(I32) (ShlI32)]
    [(I64) (ShlI64)]
    [(U8) (ShlU8)]
    [(U16) (ShlU16)]
    [(U32) (ShlU32)]
    [(U64) (ShlU64)]
    [(or (Region _ inner) (Invalidate _ inner))
      (let
        [unwrapped : ast.AstType (ast.ty-node-get inner)]
        (compiler-ir-binop-shl (& unwrapped)))]
    [_ (ShlOther)]))

(define (compiler-ir-binop-shr [rhs-ty : (& ast.AstType)]) : CompilerIrBinOp
  (match rhs-ty
    [(I8) (ShrI8)]
    [(I16) (ShrI16)]
    [(I32) (ShrI32)]
    [(I64) (ShrI64)]
    [(U8) (ShrU8)]
    [(U16) (ShrU16)]
    [(U32) (ShrU32)]
    [(U64) (ShrU64)]
    [(or (Region _ inner) (Invalidate _ inner))
      (let
        [unwrapped : ast.AstType (ast.ty-node-get inner)]
        (compiler-ir-binop-shr (& unwrapped)))]
    [_ (ShrOther)]))

(define (compiler-ir-binop-shl? [op : (& CompilerIrBinOp)]) : bool
  (match op
    [(or (ShlI8) (ShlI16) (ShlI32) (ShlI64) (ShlU8) (ShlU16) (ShlU32) (ShlU64)
         (ShlOther))
      true]
    [_ false]))

(define (compiler-ir-binop-shr? [op : (& CompilerIrBinOp)]) : bool
  (match op
    [(or (ShrI8) (ShrI16) (ShrI32) (ShrI64) (ShrU8) (ShrU16) (ShrU32) (ShrU64)
         (ShrOther))
      true]
    [_ false]))

(define (compiler-ir-binop-shift? [op : (& CompilerIrBinOp)]) : bool
  (or (compiler-ir-binop-shl? op) (compiler-ir-binop-shr? op)))

(define (compiler-ir-binop-shift-count-type [op : (& CompilerIrBinOp)]) : ast.AstType
  (match op
    [(or (ShlI8) (ShrI8)) (I8)]
    [(or (ShlI16) (ShrI16)) (I16)]
    [(or (ShlI32) (ShrI32)) (I32)]
    [(or (ShlI64) (ShrI64)) (I64)]
    [(or (ShlU8) (ShrU8)) (U8)]
    [(or (ShlU16) (ShrU16)) (U16)]
    [(or (ShlU32) (ShrU32)) (U32)]
    [(or (ShlU64) (ShrU64)) (U64)]
    [_ (Unit)]))

;; Scalar comparison instructions carry their operand type in the `BinOp`
;; type field. Their destination is always `bool`; every other binary op uses
;; the field as both operand and result type.
(define (compiler-ir-binop-compare? [op : (& CompilerIrBinOp)]) : bool
  (match op
    [(or (Eq) (Ne) (Lt) (Le) (Gt) (Ge) (BitTestEq) (BitTestNe)) true]
    [_ false]))

(define (compiler-ir-binop-result-type
  [op : (& CompilerIrBinOp)]
  [instruction-ty : ast.AstType]) : ast.AstType
  (if (compiler-ir-binop-compare? op)
    (Bool)
    instruction-ty))

(defenum CompilerIrUnOp
  (Neg)
  (Not)
  (BitNot)
  (Sqrt)
  ;; Number of significant bits of a 64-bit integer: floor(log2 x) + 1 for
  ;; x > 0 (signed operand) or x != 0 (unsigned operand), and 0 otherwise.
  ;; Introduced only by the optimizer's bit-length loop idiom (BITLEN).
  (BitLength))

(defenum CompilerIrMaskBinOp
  (And)
  (Or))

(defenum CompilerIrVectorReduceOp
  (Sum)
  (Min)
  (Max)
  (LastLane))

(defenum CompilerIrVectorPrefixOp
  (Sum)
  (Min)
  (Max)
  (All)
  (Any)
  (SplatLast))

(defenum CompilerIrMaskReduceOp
  (All)
  (Any))

;; Parsed symbols use their parser ID directly; synthesized/structural symbols
;; receive one generated ID whose pool entry owns the display spelling. Most IR
;; still stores that raw i64, avoiding a heap object for every name occurrence.
;; Typed boundaries use this one-word handle so packed structural keys and
;; missing-value sentinels cannot be rendered accidentally.
;;
;; The one-word representation is pinned by
;; `compiler-backend-source-span-symbol-provenance-ok?` in
;; `compiler_backend_tests.tl`, not here: `size-of` needs a `(type T)`
;; literal. Layout assertions for compiler types still belong in the
;; test-only modules outside `main.tl`'s closure: a literal anywhere in the
;; compiled program forces the tens-of-MB CTFE reflection/layout metadata
;; build for the whole compile (#5872, #5875).
(defstruct CompilerIrSymbolId
  (value i64))

(define (compiler-ir-symbol-id-size) : i64
  (comptime (size-of (type CompilerIrSymbolId))))

(define (compiler-ir-symbol-typed-id [symbol : i64]) : CompilerIrSymbolId
  (CompilerIrSymbolId symbol))

(define (compiler-ir-symbol-id-value [symbol : CompilerIrSymbolId]) : i64
  symbol.value)

(define (compiler-ir-symbol-id-eq?
  [left : CompilerIrSymbolId]
  [right : CompilerIrSymbolId]) : bool
  (= (compiler-ir-symbol-id-value left) (compiler-ir-symbol-id-value right)))

(define (compiler-ir-symbol-id-text [symbol : CompilerIrSymbolId]) : String
  (compiler-ir-symbol-text (compiler-ir-symbol-id-value symbol)))

(define (compiler-ir-symbol-id [symbol : i64]) : i64
  symbol)

;: Render a symbol id. This is the one choke point every emission and
;: diagnostic path goes through, so it is where the two symbol id spaces meet:
;: ids the IR's own derived-symbol table minted (see `compiler-ir-symbol` below)
;: render from that table, while only active renderable ids reach the front-end
;: pool. Ids outside both -- future compact handles the current pool has not
;: allocated, other tagged compiler identities, negative sentinels, and the
;: unallocated tail of the IR domain -- render as the empty string rather than
;: aborting, matching
;: `compiler-ir-label-text`: diagnostics reach this path with whatever the IR
;: happens to hold.
(define (compiler-ir-symbol-text [symbol : i64]) : String
  (cond
    [(< symbol 0) ""]
    [(compiler-ir-symbol-owned? symbol)
      (string.copy
        (&
          (array-ref
            compiler-ir-symbol-slots
            (compiler-ir-symbol-slot-unchecked symbol))))]
    [(ci.intern-renderable-id? symbol) (ci.intern-str symbol)]
    [else ""]))

(define (compiler-ir-symbol-eq? [left : i64] [right : i64]) : bool
  (= left right))

(define (compiler-ir-symbol-clone [symbol : i64]) : i64
  symbol)

(define (compiler-ir-test-symbol [name : String]) : i64
  (compiler-ir-symbol name))

;; Block labels are interned, but into a table the IR owns rather than into the
;; front end's `intern` pool. That pool is fixed-size, sized for source
;; identifiers, and aborts when generated names exhaust it; a whole-program
;; self-compile creates far more block labels than that. This table grows, so
;; the id space is bounded by the labels actually created (refs #5718).
;;
;; The IR stores the id, not the spelling: identity is an integer compare and a
;; CFG map is integer-keyed, which is what the optimizer, register allocator and
;; backend want. Only emission and diagnostics ask for the text back. `-1` is
;; the absent label, matching the symbol family's negative-id contract.
;;
;; Storage (#8409). Each spelling is copied once, into the label arena below,
;; which is never released: `compiler-ir-label-text` hands out its descriptors.
;; Everything that grows lives in one generation arena instead: `slots`, the
;; descriptor of every id, and `index`, an open-addressing table of ids keyed by
;; the spelling's hash and compared against `slots`. Growing both builds the
;; replacement in a fresh arena, publishes it, then destroys the previous
;; generation, so only the current one is live. Nothing holds a generation's
;; arrays across a call: readers load the globals on every access.
(define compiler-ir-label-slots : (__tl_dyn-array String)
  (__tl_make-array String 0))

;; Twice the capacity of `slots`, so it is at most half full; -1 is empty.
(define compiler-ir-label-index : (__tl_dyn-array i64)
  (__tl_make-array i64 0))
(define compiler-ir-label-count : i64
  0)
(define compiler-ir-label-seeded : bool
  false)
(define compiler-ir-label-generation-arena-handle : i64
  0)

(define (compiler-ir-label-generation-arena-handle-value) : i64
  compiler-ir-label-generation-arena-handle)

;; A generation in its own arena: `capacity` slots holding the current ids'
;; descriptors, and an index over them. Blocked on brands (#6620 class 2): the
;; retired generation is a global-held owner, so its destroy stays raw until the
;; branded chain #6450 / #6670 / #6671 can name it.
(define (compiler-ir-label-generation-install! [capacity : i64]) : unit
  (let
    [retired : i64 compiler-ir-label-generation-arena-handle]
    [generation : i64 (arena.tl_arena_make)]
    (in-arena
      (unsafe
        (arena.from-raw-handle generation))
      (let
        [slots : (__tl_dyn-array String) (__tl_make-array String capacity)]
        [index : (__tl_dyn-array i64) (__tl_make-array i64 (* 2 capacity))]
        [position : i64 0]
        (while (< position (array-length index))
          (set! (array-ref index position) -1)
          (+= position 1))
        (for [id (iterator.range 0 compiler-ir-label-count)]
          (unsafe
            (let
              [old-slot
                (ptr-offset (__tl_array-data compiler-ir-label-slots) id)]
              (ptr-write!
                (ptr-offset (__tl_array-data slots) id)
                (ptr-read old-slot))
              (ptr-write! old-slot "")))
          ;; Spellings are distinct, so each id takes the first empty
          ;; position of its probe sequence.
          (set!
            position
            (compiler-ir-label-home (& (array-ref slots id)) (& index)))
          (while (>= (array-ref index position) 0)
            (set! position (bit-and (+ position 1) (- (array-length index) 1))))
          (set! (array-ref index position) id))
        (set! compiler-ir-label-slots slots)
        (set! compiler-ir-label-index index)))
    (set! compiler-ir-label-generation-arena-handle generation)
    (if (= retired 0)
      unit
      (unsafe
        (arena.tl_arena_destroy retired)))))

;; `name`'s first probe position in `index`, whose length is a power of two.
(define (compiler-ir-label-home
  [name : (& name str)]
  [index : (& index (__tl_dyn-array i64))]) : i64
  (let
    [hash : i64 (hash.string-key name)]
    (bit-and (bit-xor hash (shr hash 15)) (- (array-length index) 1))))

;; The index position holding `name`'s id, or the empty position where it
;; would go.
(define (compiler-ir-label-position [name : (& name str)]) : i64
  (let
    [mask : i64 (- (array-length compiler-ir-label-index) 1)]
    [position : i64 (compiler-ir-label-home name (& compiler-ir-label-index))]
    [found : bool false]
    (while (not found)
      (let
        [id : i64 (array-ref compiler-ir-label-index position)]
        (if (< id 0)
          (set! found true)
          (if (string.eq (& (array-ref compiler-ir-label-slots id)) name)
            (set! found true)
            (set! position (bit-and (+ position 1) mask))))))
    position))

;; The spellings outlive every lowering/optimizer scratch arena and every intern
;; floor reset -- an id handed to the backend must still render -- so they are
;; bound in a dedicated arena that is created once and only grows. This follows
;; CONTRIBUTING.md's full-lifetime compiler arena ownership rule.
;; DELIBERATE-RAW (#6620): a process-lifetime handle made on first use and never
;; destroyed, so no scoped arena form fits it.
(define compiler-ir-label-arena-handle : i64
  0)

(define (compiler-ir-label-arena-handle-value) : i64
  compiler-ir-label-arena-handle)

(define (compiler-ir-label-arena) : i64
  (if (= compiler-ir-label-arena-handle 0)
    (set! compiler-ir-label-arena-handle (arena.tl_arena_make))
    unit)
  compiler-ir-label-arena-handle)

(define (compiler-ir-label-seed!) : unit
  (unless
    compiler-ir-label-seeded
    (set! compiler-ir-label-count 0)
    (compiler-ir-label-generation-install! 1024)
    (set! compiler-ir-label-seeded true)))

(define (compiler-ir-label [name : (& str)]) : i64
  (compiler-ir-label-seed!)
  (compiler-ir-label-lookup name))

(define (compiler-ir-label-prefixed [prefix : (& str)] [index : i64]) : i64
  (let
    [prefix-len : i64 (string.string-length prefix)]
    (if (and (>= index 0) (<= prefix-len 40))
      (unsafe
        (let
          [buf : (Array u8 64) (make-array u8 64)]
          [src : (Ptr u8) (string-data prefix)]
          [dst : (MutPtr u8) (ptr-cast (__tl_array-data buf) : (MutPtr u8))]
          [pos : i64 64]
          [n : i64 index]
          [i : i64 0]
          (if (< n 10)
            (begin
              (-= pos 1)
              (ptr-write! (ptr-offset dst pos) (cast (+ 48 n) : u8)))
            (while (> n 0)
              (let
                [q : i64 (/ n 10)]
                (-= pos 1)
                (ptr-write!
                  (ptr-offset dst pos)
                  (cast (+ 48 (- n (* q 10))) : u8))
                (set! n q))))
          (-= pos 1)
          (ptr-write! (ptr-offset dst pos) (cast 46 : u8))
          (-= pos prefix-len)
          (while (<= (+ i 8) prefix-len)
            (ptr-write!
              (ptr-cast (ptr-offset dst (+ pos i)) : (MutPtr (Array u8 8)))
              (ptr-read (ptr-cast (ptr-offset src i) : (Ptr (Array u8 8)))))
            (+= i 8))
          (while (< i prefix-len)
            (ptr-write!
              (ptr-offset dst (+ pos i))
              (ptr-read (ptr-offset src i)))
            (+= i 1))
          (let
            [view : String
              (string-from-bytes
                (ptr-cast (ptr-offset dst pos) : (Ptr u8))
                (- 64 pos))]
            (compiler-ir-label (& view)))))
      (compiler-ir-label
        (& (str_cat.str-cat prefix "." (string.int->string index)))))))

(define (compiler-ir-label-lookup [name : (& str)]) : i64
  (let
    [position : i64 (compiler-ir-label-position name)]
    [existing : i64 (array-ref compiler-ir-label-index position)]
    (if (>= existing 0)
      existing
      (let
        [id : i64 compiler-ir-label-count]
        (unless
          (< id (array-length compiler-ir-label-slots))
          (compiler-ir-label-generation-install!
            (* 2 (array-length compiler-ir-label-slots)))
          (set! position (compiler-ir-label-position name)))
        (set!
          (array-ref compiler-ir-label-slots id)
          (in-arena
            (unsafe
              (arena.from-raw-handle (compiler-ir-label-arena)))
            (string.copy name)))
        (set! (array-ref compiler-ir-label-index position) id)
        (set! compiler-ir-label-count (+ id 1))
        id))))

;: The id `name` already has, or -1 when it was never interned. Unlike
;: `compiler-ir-label` this never creates an id: a query that asks about a
;: spelling the program may not contain must not grow the table, because ids
;: are dense in [0, count) and side tables are sized from
;: `compiler-ir-label-count-value` before the query runs.
(define (compiler-ir-label-existing [name : (& str)]) : i64
  (if (not compiler-ir-label-seeded)
    -1
    (array-ref compiler-ir-label-index (compiler-ir-label-position name))))

;: Number of distinct labels interned so far. Ids are dense in [0, count),
;: so a side table indexed by label id needs exactly this many slots.
(define (compiler-ir-label-count-value) : i64
  compiler-ir-label-count)

(define (compiler-ir-label-text [label : i64]) : String
  (if (or (< label 0) (>= label compiler-ir-label-count))
    ""
    (string.copy (& (array-ref compiler-ir-label-slots label)))))

(define (compiler-ir-label-none) : i64
  -1)

(define (compiler-ir-label-some? [label : i64]) : bool
  (>= label 0))

;; Derived symbols -- the `<module>/<name>` and `<path>::<module>/<name>`
;; logical spellings lowering mints for every function, global and call target
;; whose identity is not a parsed source symbol -- are interned into a table the
;; IR owns rather than into the front end's `intern` pool, for exactly the reason
;; block labels are (above): derived spellings are the bulk of a whole-program
;; self-compile's generated names. This table grows, so the id space is bounded
;; by the symbols actually created (refs #6293).
;;
;; Ids are `compiler-ir-symbol-base + dense-index`, placed in the fixed positive
;; domain [2*2^32, 3*2^32). This stays disjoint from the complete compact
;; `InternId(u32)` space rather than merely today's intern capacity, from the
;; cfg-key domain reserved by compiler_intern, from negative sentinels, and from
;; session structural records beginning at 2^62. The dense 32-bit payload
;; remains a single word, is independent of every pool resize, and leaves
;; headroom for optimizer-local small-field packing of a symbol identity.
;;
;; Two invariants this table owns:
;;
;; * Sole spelling authority. This table owns the spelling of every symbol it
;;   mints. The first-writer-wins `intern-composite-rendered-name` cache is
;;   neither consulted nor written on this path; that cache stays exclusively
;;   `ast-nominal-name-id-display`'s.
;; * Definition and call sites agree by construction. The key is the full
;;   display string, exactly as `intern-generated-canonical-name` keyed it, so
;;   two renders of one spelling return the same id no matter which call site
;;   produced it or how its components were split -- which is why emitted
;;   spellings stay byte-identical.
;;
;; What the table does not own is a spelling the intern pool's canonical
;; generated namespace already holds. That namespace is shared: a runtime name
;; like `tl_arena_current` is minted there at parse start and the backend then
;; decides "the runtime provides this" by comparing ids, so a derived symbol
;; spelled the same has to *be* that id. `compiler-ir-symbol-lookup` therefore
;; defers to an existing canonical generated id before minting one of its own.
(define (compiler-ir-symbol-base) : i64
  (ci.intern-ir-symbol-domain-base))

(define (compiler-ir-symbol-domain? [symbol : i64]) : bool
  (and
    (>= symbol (compiler-ir-symbol-base))
    (< symbol (ci.intern-ir-symbol-domain-limit))))

;; Capacity-independent raw encoding used by the table's mint path and by
;; namespace boundary tests. Encoding an index does not confer table ownership;
;; only the live dense prefix accepted by `compiler-ir-symbol-owned?` may index
;; the spelling table.
(define (compiler-ir-symbol-domain-id-for-index [index : i64]) : i64
  (if (or (< index 0) (>= index (ci.intern-compiler-identity-domain-width)))
    (ci.intern-compiler-identity-domain-overflow-abort)
    (+ (compiler-ir-symbol-base) index)))

(defmacro (compiler-ir-symbol-slot-unchecked [symbol : Expr]) : i64
  `(- ,symbol (compiler-ir-symbol-base)))

;; Storage. Each spelling is copied once, into the symbol arena below: `slots`
;; holds it and `index` is an open-addressing table keyed by the spelling's hash
;; and compared against `slots`. The same slots also hold the IR's interned
;; payloads (`compiler-ir-payload`), so an index entry is `slot * 2` for a
;; symbol and `slot * 2 + 1` for a payload: one spelling can be both, and a
;; payload never answers a symbol lookup.
(define compiler-ir-symbol-slots : (__tl_dyn-array String)
  (__tl_make-array String 1024))
(define compiler-ir-symbol-count : i64
  0)

;; Twice the capacity of `slots`, so it is at most half full; -1 is empty.
(define compiler-ir-symbol-index : (__tl_dyn-array i64)
  (__tl_make-array i64 0))
(define compiler-ir-symbol-seeded : bool
  false)

(define (compiler-ir-symbol-empty-index [capacity : i64]) : (__tl_dyn-array i64)
  (let
    [index : (__tl_dyn-array i64) (__tl_make-array i64 capacity)]
    (for [position (iterator.range 0 capacity)]
      (set! (array-ref index position) -1))
    index))

;; `entry` into the first empty position of its probe sequence in `index`.
(define (compiler-ir-symbol-index-place!
  [index : (&mut (__tl_dyn-array i64))]
  [slots : (& (__tl_dyn-array String))]
  [entry : i64]) : unit
  (let
    [position : i64
      (compiler-ir-label-home (& (array-ref slots (shr entry 1))) index)]
    (while (>= (array-ref index position) 0)
      (set! position (bit-and (+ position 1) (- (array-length index) 1))))
    (set! (array-ref index position) entry)))

;; Called inside the symbol arena when `slots` is full.
(define (compiler-ir-symbol-grow!) : unit
  (let
    [old-len : i64 (array-length compiler-ir-symbol-slots)]
    [next : (__tl_dyn-array String) (__tl_make-array String (* old-len 2))]
    [index : (__tl_dyn-array i64)
      (compiler-ir-symbol-empty-index (* old-len 4))]
    (for [slot (iterator.range 0 old-len)]
      (set!
        (array-ref next slot)
        (owned_view.compiler-owned-element-view compiler-ir-symbol-slots slot)))
    (for [position (iterator.range 0 (array-length compiler-ir-symbol-index))]
      (let
        [entry : i64 (array-ref compiler-ir-symbol-index position)]
        (if (>= entry 0)
          (compiler-ir-symbol-index-place! (&mut index) (& next) entry)
          unit)))
    (set! compiler-ir-symbol-slots next)
    (set! compiler-ir-symbol-index index)))

;; Same arena rationale as the label table above: a symbol id handed to the
;; backend must still render after every lowering/optimizer scratch arena is
;; dropped and after every intern floor reset, so the slots, the index and the
;; spellings live in a dedicated arena created once that only grows.
;; DELIBERATE-RAW (#6620): process-lifetime like the label arena.
(define compiler-ir-symbol-arena-handle : i64
  0)

(define (compiler-ir-symbol-arena-handle-value) : i64
  compiler-ir-symbol-arena-handle)

(define (compiler-ir-symbol-arena) : i64
  (if (= compiler-ir-symbol-arena-handle 0)
    (set! compiler-ir-symbol-arena-handle (arena.tl_arena_make))
    unit)
  compiler-ir-symbol-arena-handle)

(define (compiler-ir-symbol-seed!) : unit
  (if compiler-ir-symbol-seeded
    unit
    (begin
      (in-arena
        (unsafe
          (arena.from-raw-handle (compiler-ir-symbol-arena)))
        (set! compiler-ir-symbol-slots (__tl_make-array String 1024))
        (set! compiler-ir-symbol-index (compiler-ir-symbol-empty-index 2048)))
      (set! compiler-ir-symbol-count 0)
      (set! compiler-ir-symbol-seeded true))))

(define (compiler-ir-symbol [name : String]) : i64
  (compiler-ir-symbol-seed!)
  (compiler-ir-symbol-lookup name))

;; The index position holding `name` with entry kind `kind` (0 symbol,
;; 1 payload), or the empty position where it would go.
(define (compiler-ir-symbol-position [name : (& name str)] [kind : i64]) : i64
  (let
    [mask : i64 (- (array-length compiler-ir-symbol-index) 1)]
    [position : i64 (compiler-ir-label-home name (& compiler-ir-symbol-index))]
    [found : bool false]
    (while (not found)
      (let
        [entry : i64 (array-ref compiler-ir-symbol-index position)]
        (if (or
          (< entry 0)
          (and
            (= (bit-and entry 1) kind)
            (string.eq
              (& (array-ref compiler-ir-symbol-slots (shr entry 1)))
              name)))
          (set! found true)
          (set! position (bit-and (+ position 1) mask)))))
    position))

;; Resolution order, and the reason for it: this table's own answer first, so a
;; spelling it has already answered for never changes id; then the intern pool's
;; canonical generated namespace, so a spelling that namespace already owns --
;; every runtime and builtin name, minted at parse start, and every string
;; literal -- keeps the id the rest of the compiler compares against; only then
;; a fresh id of this table's own. Deferring is not memoized: the pool is
;; re-seeded on every intern reset, and the probe re-reads whatever the live
;; pool says.
(define (compiler-ir-symbol-lookup [name : String]) : i64
  (let
    [position : i64 (compiler-ir-symbol-position (& name) 0)]
    [entry : i64 (array-ref compiler-ir-symbol-index position)]
    (if (>= entry 0)
      (+ (compiler-ir-symbol-base) (shr entry 1))
      (let
        [pooled : i64 (ci.intern-generated-canonical-name-existing (& name))]
        (if (>= pooled 0)
          pooled
          (compiler-ir-symbol-domain-id-for-index
            (compiler-ir-symbol-slot-mint! (& name) 0 position)))))))

;; A fresh id for `name` even when it already has one; lookups of `name` answer
;; the fresh id from then on.
(define (compiler-ir-symbol-mint! [name : (& str)]) : i64
  (compiler-ir-symbol-domain-id-for-index
    (compiler-ir-symbol-slot-mint! name 0 (compiler-ir-symbol-position name 0))))

;; Copies `name` into a fresh slot, enters it at `position` (from
;; `compiler-ir-symbol-position` for `kind`, replacing what it holds) and
;; returns the slot.
(define (compiler-ir-symbol-slot-mint!
  [name : (& str)]
  [kind : i64]
  [position : i64]) : i64
  (let
    [slot : i64 compiler-ir-symbol-count]
    [at : i64 position]
    (if (>= slot (ci.intern-compiler-identity-domain-width))
      (ci.intern-compiler-identity-domain-overflow-abort)
      unit)
    (in-arena
      (unsafe
        (arena.from-raw-handle (compiler-ir-symbol-arena)))
      (if (< slot (array-length compiler-ir-symbol-slots))
        unit
        (begin
          (compiler-ir-symbol-grow!)
          (set! at (compiler-ir-symbol-position name kind))))
      (set! (array-ref compiler-ir-symbol-slots slot) (string.copy name)))
    (set! (array-ref compiler-ir-symbol-index at) (+ (* slot 2) kind))
    (set! compiler-ir-symbol-count (+ slot 1))
    slot))

;: Number of slots this table has filled, symbols and payloads together. Dense
;: slot indices cover [0, count).
(define (compiler-ir-symbol-count-value) : i64
  compiler-ir-symbol-count)

;: True for the ids this table minted. Domain membership alone is insufficient:
;: the unallocated payload tail must never index the table. Payload ids live in
;: their own domain, so they are never owned symbols.
(define (compiler-ir-symbol-owned? [symbol : i64]) : bool
  (and
    (compiler-ir-symbol-domain? symbol)
    (< (compiler-ir-symbol-slot-unchecked symbol) compiler-ir-symbol-count)))

;; String, byte and static-array payloads of `CompilerIrValue`, interned so the
;; value stays a scalar `Copy` word. Equal bytes get equal ids, so payload
;; equality is id equality. The bytes share the symbol table's slots and arena,
;; so a payload id stays valid across every module, scratch arena and intern
;; reset of the process; only its bytes ever cross a process boundary.
(define (compiler-ir-payload-base) : i64
  (ci.intern-ir-payload-domain-base))

(define (compiler-ir-payload [text : (& str)]) : i64
  (compiler-ir-symbol-seed!)
  (let
    [position : i64 (compiler-ir-symbol-position text 1)]
    [entry : i64 (array-ref compiler-ir-symbol-index position)]
    (+
      (compiler-ir-payload-base)
      (if (>= entry 0)
        (shr entry 1)
        (compiler-ir-symbol-slot-mint! text 1 position)))))

;; The slot holding `payload`'s bytes. Aborts for an id outside
;; [base, base + count): only ids this table minted may index its slots.
(define (compiler-ir-payload-slot [payload : i64]) : i64
  (let
    [slot : i64 (- payload (compiler-ir-payload-base))]
    (if (or (< slot 0) (>= slot compiler-ir-symbol-count))
      (ci.intern-runtime-abort-string "tl: IR payload id outside the table\n")
      slot)))

(define (compiler-ir-payload-text [payload : i64]) : String
  (string.copy
    (& (array-ref compiler-ir-symbol-slots (compiler-ir-payload-slot payload)))))

(define (compiler-ir-payload-length [payload : i64]) : i64
  (string.string-length
    (& (array-ref compiler-ir-symbol-slots (compiler-ir-payload-slot payload)))))

;; An operand never reads memory: `GlobalAddr` is the link-time address of a global's
;; storage, and a `Load` of it is the only way to its value.
;; Variants 0..2 (`Var`, `GlobalAddr`, `Function`) are kept contiguous and
;; aligned with `CompilerIrUseKind` tags 0..2 so hot operand-use checks avoid
;; multi-branch tag chains. String and byte payloads are `compiler-ir-payload`
;; ids, so every variant is a scalar, the value is `Copy` and stays 16 B.
(defenum CompilerIrValue
  (Var i64)
  (GlobalAddr i64)
  (Function i64)
  (I64 i64)
  (F64 u64)
  (Bool bool)
  (Char char)
  (String i64)
  ;; Static 16-byte `{data_ptr, len}` descriptor emitted in `.rodata` (or
  ;; `.data.rel.ro` under PIC) ONLY for borrowed string literals `(& "lit")`.
  (StrDesc i64)
  (Bytes i64)
  (Unit))

;; What a global's cell holds when `main` starts. `Runtime` and `StaticArray` are
;; no values, so no instruction can take one as an operand.
(defenum CompilerIrGlobalInit
  ;; A constant. `Unit` in a cell of any other type is a zero-filled cell.
  (Const CompilerIrValue)
  ;; The hidden function that computes the value before `main`.
  (Runtime i64)
  ;; A compile-time-constant fixed array, of scalars or of nested constant
  ;; aggregates, as its exact inline bytes (#8369), which are the global's own
  ;; writable cell. The payload layout is read by `compiler-ir-static-data-size`
  ;; and `compiler-ir-static-data-relocs`.
  (StaticArray i64))

;; A non-empty string literal inside a `StaticArray` initializer: its `{data, len}`
;; pair starts at `offset`, whose data word is the literal's address.
(defstruct CompilerIrStaticDataReloc
  (offset i64)
  (text String))

;; A `StaticArray` payload is the value's inline bytes (zero where a string's
;; data word goes), then one record per non-empty string literal in ascending
;; offset order -- its 8-byte offset, 8-byte text length and text -- and last
;; the inline byte count as 8 bytes. All numbers are little-endian.
(define (compiler-ir-static-data-word [payload : (& str)] [at : i64]) : i64
  (let
    [word : i64 0]
    (for [byte (iterator.range 0 8)]
      (set!
        word
        (bit-or
          word
          (shl (cast (string.string-ref payload (+ at byte)) : i64) (* 8 byte)))))
    word))

(define (compiler-ir-static-data-size [payload : (& str)]) : i64
  (compiler-ir-static-data-word payload (- (string.string-length payload) 8)))

;; The bytes of the inline cell static data fills, or 0 for an initializer that is
;; no static data or has no bytes. `Bytes` fills a `(__tl_dyn-array u8)` pair.
(define (compiler-ir-static-init-size [init : (& CompilerIrGlobalInit)]) : i64
  (match init
    [(StaticArray payload)
      (compiler-ir-static-data-size (& (compiler-ir-payload-text payload)))]
    [(Const (Bytes _)) 16]
    [_ 0]))

(define (compiler-ir-static-data-relocs [payload : (& str)]) : (__tl_dyn-array
    CompilerIrStaticDataReloc)
  (let
    [end : i64 (- (string.string-length payload) 8)]
    [at : i64 (compiler-ir-static-data-size payload)]
    [count : i64 0]
    (while (< at end)
      (+= count 1)
      (+= at (+ 16 (compiler-ir-static-data-word payload (+ at 8)))))
    (let
      [relocs : (__tl_dyn-array CompilerIrStaticDataReloc)
        (__tl_make-array CompilerIrStaticDataReloc count)]
      (set! at (compiler-ir-static-data-size payload))
      (for [index (iterator.range 0 count)]
        (let
          [length : i64 (compiler-ir-static-data-word payload (+ at 8))]
          (set!
            (array-ref relocs index)
            (CompilerIrStaticDataReloc
              (compiler-ir-static-data-word payload at)
              (string.substring payload (+ at 16) length)))
          (+= at (+ 16 length))))
      relocs)))

(defenum CompilerIrMaybeValue
  (No)
  (Some CompilerIrValue))

(defstruct CompilerIrValueSeq
  (slots (__tl_dyn-array CompilerIrValue))
  (len i64))

(defstruct CompilerIrCallArgsTwo
  (first CompilerIrValue)
  (second CompilerIrValue))

(defstruct CompilerIrCallArgsSret
  (values (__tl_dyn-array CompilerIrValue))
  (index i64))

(defenum CompilerIrCallArgs
  (Nil)
  (One CompilerIrValue)
  (Two (Box CompilerIrCallArgsTwo))
  (Array (__tl_dyn-array CompilerIrValue))
  ;; Assertion that this argument is the hidden output range. Consumers must
  ;; prove storage provenance and match the current callee ABI before treating
  ;; it as a call-scoped borrow or the result as its alias.
  (Sret (Box CompilerIrCallArgsSret)))

(define (compiler-ir-call-args-two
  [first : CompilerIrValue]
  [second : CompilerIrValue]) : CompilerIrCallArgs
  (Two (box (CompilerIrCallArgsTwo first second))))

(define (compiler-ir-call-args-sret
  [values : (__tl_dyn-array CompilerIrValue)]
  [index : i64]) : CompilerIrCallArgs
  (Sret (box (CompilerIrCallArgsSret values index))))

(defenum CompilerIrCallArgsSlice
  (:lifetimes args)
  (None)
  (Some (& args (__tl_dyn-array CompilerIrValue))))

(define (compiler-ir-call-args-slice [args : (& args CompilerIrCallArgs)]) : (CompilerIrCallArgsSlice
    args)
  (match args
    [(Array values) (CompilerIrCallArgsSlice.Some values)]
    [(Sret sret) (CompilerIrCallArgsSlice.Some (& sret.values))]
    [_ (CompilerIrCallArgsSlice.None)]))

(defenum CompilerIrSpmdBackend
  (Scalar)
  (Sse2)
  (Avx2)
  (Avx512))

(defenum CompilerIrSpmdValueClass
  (Uniform)
  (Varying)
  (Mask))

(defenum CompilerIrSpmdCallArg
  (Arg CompilerIrSpmdValueClass CompilerIrValue ast.AstType))

(defstruct CompilerIrSpmdCallArgSeq
  (slots (__tl_dyn-array CompilerIrSpmdCallArg))
  (len i64))

(defstruct CompilerIrSpmdCallArgBuilder
  (slots (__tl_dyn-array CompilerIrSpmdCallArg))
  (len i64))

;; Storage and sequence constructors for the macro templates in this file. A
;; template names nothing of this module by type: a module-qualified type
;; (`compiler_ir_types.CompilerIrValueSeq`) does not resolve when this module
;; is the compilation root, and an unqualified one does not resolve where the
;; macro expands in another module.
(define (compiler-ir-value-storage [count : i64]) : (__tl_dyn-array
    CompilerIrValue)
  (__tl_make-array CompilerIrValue count))

(define (compiler-ir-spmd-call-arg-storage [count : i64]) : (__tl_dyn-array
    CompilerIrSpmdCallArg)
  (__tl_make-array CompilerIrSpmdCallArg count))

(define (compiler-ir-phi-input-storage [count : i64]) : (__tl_dyn-array
    CompilerIrPhiInput)
  (__tl_make-array CompilerIrPhiInput count))

(define (compiler-ir-switch-case-storage [count : i64]) : (__tl_dyn-array
    CompilerIrSwitchCase)
  (__tl_make-array CompilerIrSwitchCase count))

(define (compiler-ir-c-abi-return-slot-storage [count : i64]) : (__tl_dyn-array
    CompilerIrCAbiReturnSlot)
  (__tl_make-array CompilerIrCAbiReturnSlot count))

(define (compiler-ir-value-seq-of
  [slots : (__tl_dyn-array CompilerIrValue)]
  [len : i64]) : CompilerIrValueSeq
  (CompilerIrValueSeq slots len))

(define (compiler-ir-spmd-call-arg-seq-of
  [slots : (__tl_dyn-array CompilerIrSpmdCallArg)]
  [len : i64]) : CompilerIrSpmdCallArgSeq
  (CompilerIrSpmdCallArgSeq slots len))

(define (compiler-ir-switch-case-seq-of
  [slots : (__tl_dyn-array CompilerIrSwitchCase)]
  [len : i64]) : CompilerIrSwitchCaseSeq
  (when
    (or (< len 0) (> len (array-length slots)))
    (ci.intern-runtime-abort-string
      "tl: switch-case-seq-of length out of bounds\n"))
  (CompilerIrSwitchCaseSeq
    (unsafe
      (ptr-cast (__tl_array-data slots) : (Ptr CompilerIrSwitchCase)))
    len))

(define (compiler-ir-c-abi-return-slot-seq-of
  [slots : (__tl_dyn-array CompilerIrCAbiReturnSlot)]
  [len : i64]) : CompilerIrCAbiReturnSlotSeq
  (CompilerIrCAbiReturnSlotSeq slots len))

(define (compiler-ir-phi-input-seq-of
  [slots : (__tl_dyn-array CompilerIrPhiInput)]
  [start : i64]
  [len : i64]) : CompilerIrPhiInputSeq
  (CompilerIrPhiInputSeq slots (cast start : u32) (cast len : u32)))

(define (compiler-ir-phi-input-of [value : CompilerIrValue] [label : i64]) : CompilerIrPhiInput
  (CompilerIrPhiInput value label))

;; Shape-preserving call-operand traversal belongs to the IR representation.
;; These macros emit direct calls to a pass-owned value mapper/visitor, avoiding
;; a capturing closure or an indirect call per operand. Extra context
;; expressions are passed before the visited value. Compact call-argument
;; forms remain compact; Array and Sret allocate only replacement storage.
;; Sret mapping preserves the call-scoped hidden return argument index.
;; Representation-sensitive operations intentionally stay explicit: positional
;; lookup/ABI indexing, lockstep comparison, first-error or first-hit traversal,
;; shape conversion, and folds that thread persistent owners. Using this visit
;; boundary for those would discard an index/early exit or need a separate
;; contract for transferring the accumulator owner between callbacks.
(defmacro (compiler-ir-value-seq-map
  [values : Expr]
  [mapper : Expr]
  [contexts : Expr ...]) : CompilerIrValueSeq
  `(let
    [value-seq ,values]
    [count : i64 value-seq.len]
    [source value-seq.slots]
    [out (compiler-ir-value-storage count)]
    [index : i64 0]
    (while (< index count)
      (set!
        (array-ref out index)
        (,mapper
          ,@contexts
          (unsafe
            (ptr-read (ptr-offset (__tl_array-data source) index)))))
      (set! index (+ index 1)))
    (compiler-ir-value-seq-of out count)))

(defmacro (compiler-ir-call-args-map
  [args : Expr]
  [mapper : Expr]
  [contexts : Expr ...]) : CompilerIrCallArgs
  `(let
    [call-args ,args]
    (match call-args
      [(compiler_ir_types.CompilerIrCallArgs.Nil)
        (compiler_ir_types.CompilerIrCallArgs.Nil)]
      [(compiler_ir_types.CompilerIrCallArgs.One value)
        (compiler_ir_types.CompilerIrCallArgs.One (,mapper ,@contexts value))]
      [(compiler_ir_types.CompilerIrCallArgs.Two (box (fields first second)))
        (compiler-ir-call-args-two
          (,mapper ,@contexts first)
          (,mapper ,@contexts second))]
      [(compiler_ir_types.CompilerIrCallArgs.Array values)
        (let
          [count : i64 (array-length values)]
          [out (compiler-ir-value-storage count)]
          [index : i64 0]
          (while (< index count)
            (set!
              (array-ref out index)
              (,mapper
                ,@contexts
                (unsafe
                  (ptr-read (ptr-offset (__tl_array-data values) index)))))
            (set! index (+ index 1)))
          (compiler_ir_types.CompilerIrCallArgs.Array out))]
      [(compiler_ir_types.CompilerIrCallArgs.Sret (box (fields values index)))
        (let
          [count : i64 (array-length values)]
          [out (compiler-ir-value-storage count)]
          [slot : i64 0]
          (while (< slot count)
            (set!
              (array-ref out slot)
              (,mapper
                ,@contexts
                (unsafe
                  (ptr-read (ptr-offset (__tl_array-data values) slot)))))
            (set! slot (+ slot 1)))
          (compiler-ir-call-args-sret out index))])))

;; SPMD mapping changes only each value. The IR-owned mechanics preserve the
;; value class and type metadata, visit exactly logical [0, len), and allocate
;; one exact-size result array. The mapper and visitor receive extra contexts
;; followed by class and value.
(defmacro (compiler-ir-spmd-call-args-map
  [args : Expr]
  [mapper : Expr]
  [contexts : Expr ...]) : CompilerIrSpmdCallArgSeq
  `(let
    [spmd-args ,args]
    [count : i64 spmd-args.len]
    [source spmd-args.slots]
    [out (compiler-ir-spmd-call-arg-storage count)]
    [index : i64 0]
    (while (< index count)
      (match (unsafe
        (ptr-read (ptr-offset (__tl_array-data source) index)))
        [(compiler_ir_types.CompilerIrSpmdCallArg.Arg class value ty)
          (set!
            (array-ref out index)
            (compiler_ir_types.CompilerIrSpmdCallArg.Arg
              class
              (,mapper ,@contexts class value)
              ty))])
      (set! index (+ index 1)))
    (compiler-ir-spmd-call-arg-seq-of out count)))

(defenum CompilerIrSpmdCallResult
  (Unit)
  (Value i64 CompilerIrSpmdValueClass ast.AstType))

(defenum CompilerIrCAbiReturnSlot
  (Slot ast.AstType i64))

(defstruct CompilerIrCAbiReturnSlotSeq
  (slots (__tl_dyn-array CompilerIrCAbiReturnSlot))
  (len i64))

(defstruct CompilerIrPhiInput
  (value CompilerIrValue)
  (label i64))

(defstruct CompilerIrPhiInputSeq
  (slots (__tl_dyn-array CompilerIrPhiInput))
  (start u32)
  (len u32))

(defenum CompilerIrSwitchCase
  (Case i64 i64))

(defstruct CompilerIrSwitchCaseSeq
  (data (Ptr CompilerIrSwitchCase))
  (len i64))

(defstruct CompilerIrSwitchCaseBuilder
  (slots (__tl_dyn-array CompilerIrSwitchCase))
  (len i64))

(defstruct CompilerIrInstrVectorBinOpPayload
  (dst i64)
  (op CompilerIrBinOp)
  (lhs CompilerIrValue)
  (rhs CompilerIrValue)
  (lanes i64)
  (ty ast.AstType))

(defstruct CompilerIrInstrVectorUnOpPayload
  (dst i64)
  (op CompilerIrUnOp)
  (src CompilerIrValue)
  (mask CompilerIrMaybeValue)
  (lanes i64)
  (ty ast.AstType))

(defstruct CompilerIrInstrVectorPrefixPayload
  (dst i64)
  (op CompilerIrVectorPrefixOp)
  (src CompilerIrValue)
  (carry CompilerIrValue)
  (lanes i64)
  (ty ast.AstType))

(defstruct CompilerIrInstrVectorComparePayload
  (dst i64)
  (op CompilerIrBinOp)
  (lhs CompilerIrValue)
  (rhs CompilerIrValue)
  (lanes i64)
  (ty ast.AstType))

(defstruct CompilerIrInstrSelectPayload
  (dst i64)
  (mask CompilerIrValue)
  (on-true CompilerIrValue)
  (on-false CompilerIrValue)
  (lanes i64)
  (ty ast.AstType))

(defstruct CompilerIrInstrFloatMulAddPayload
  (dst i64)
  (a CompilerIrValue)
  (b CompilerIrValue)
  (c CompilerIrValue)
  (ty ast.AstType))

(defstruct CompilerIrInstrVectorStorePayload
  (base CompilerIrValue)
  (index CompilerIrValue)
  (value CompilerIrValue)
  (lanes i64)
  (ty ast.AstType))

(defstruct CompilerIrInstrPredicatedStorePayload
  (base CompilerIrValue)
  (index CompilerIrValue)
  (value CompilerIrValue)
  (mask CompilerIrValue)
  (lanes i64)
  (ty ast.AstType))

(defstruct CompilerIrInstrPredicatedLoadPayload
  (dst i64)
  (base CompilerIrValue)
  (index CompilerIrValue)
  (mask CompilerIrValue)
  (lanes i64)
  (ty ast.AstType))

;; One lane of a checked SPMD gather: element `index` of `base` becomes lane
;; `lane` of the vector `into`, which holds the lanes before it (`Unit` for lane
;; 0). `index` is the value the lane's bounds check read; the check comes right
;; before this. Only the next lane reads an unfinished vector: where the backend
;; keeps its lanes until the last one comes is its own affair.
(defstruct CompilerIrInstrGatherLoadPayload
  (dst i64)
  (base CompilerIrValue)
  (into CompilerIrValue)
  (index CompilerIrValue)
  (lane i64)
  (lanes i64)
  (ty ast.AstType))

;; Lanes at another element width, in vector registers of V bytes: 16 for SSE2, 32
;; for AVX2, 64 for AVX-512. Operands come in the order `low`, `high`; `dst` has
;; `lanes` lanes of `to`, each operand the lanes below of `from`. Lane 0 is the
;; one at the lowest address in a vector store. For i from 0 to lanes - 1:
;;
;;   narrow, `high` given: `%d = vector_convert %low, %high lanes N : F to T`.
;;     Each operand has lanes / 2 lanes and `half` is 0.
;;       dst[i] = low[i]                 for i < lanes / 2
;;       dst[i] = high[i - lanes / 2]    for the others
;;   widen, `high` absent: `%d = vector_convert %low half H lanes N : F to T`.
;;     `low` has 2 * lanes lanes and `half` is 0 or 1.
;;       dst[i] = low[i + half * lanes]
;;
;; `from` and `to` say what a lane goes through on the way:
;;   bool to bool: masks, narrow or widen. A lane stays true or false.
;;   i64 or u64 to i32 or u32: narrow only. A lane keeps its low 32 bits, so
;;     neither sign matters.
;;
;; A mask does not name the width of its lanes; its lane count tells it:
;;   SSE2, AVX2: a vector whose lane i is the V / lanes bytes from i * V / lanes
;;     on (1, 2, 4 or 8), all 0xff for true and all 0 for false. So the width of
;;     a lane changes with the lane count, and all its bytes are written.
;;   AVX-512: an opmask of 64 bits. Bit i is lane i, 1 for true, and the bits from
;;     `lanes` on are 0, in the operands and in the result.
;;
;; Lanes are numbered across the whole register: the 128-bit halves in which AVX2
;; packs don't show. Every result lane has a source lane, so none is undefined.
;; It has no effect and cannot fault.
(defstruct CompilerIrInstrVectorConvertPayload
  (dst i64)
  (low CompilerIrValue)
  (high CompilerIrMaybeValue)
  (half i64)
  (lanes i64)
  (from ast.AstType)
  (to ast.AstType))

;; A checked intra-gang permutation. `selector-low` contains the first
;; min(lanes, selector vector width) i64 source-lane indexes and
;; `selector-high` contains the remaining indexes for 32-bit lane shapes.
;; The backend validates selectors for active destination lanes in logical
;; lane order before issuing the native permutation. `active-lanes` is the
;; current gang size, which is less than `lanes` for a tail gang.
(defstruct CompilerIrInstrVectorShufflePayload
  (dst i64)
  (source CompilerIrValue)
  (selector-low CompilerIrValue)
  (selector-high CompilerIrMaybeValue)
  (active-lanes CompilerIrValue)
  (lanes i64)
  (ty ast.AstType))

;; `signature` is the callee's physical function type, the one its closure entry
;; is emitted from: hidden result pointer first, then one transport type per
;; argument. It alone decides how the arguments travel. An operand's own type is
;; not ABI information: a pass may replace an operand by any equal value.
(defstruct CompilerIrInstrCallIndirectPayload
  (dst i64)
  (callee CompilerIrValue)
  (args CompilerIrCallArgs)
  (ty ast.AstType)
  (signature ast.AstType))

(defstruct CompilerIrInstrCallIndirectCPayload
  (dst i64)
  (callee CompilerIrValue)
  (args CompilerIrCallArgs)
  ;; The physical C signature: its parameters place the arguments, and its result
  ;; is what the call defines.
  (signature CompilerIrType))

(defstruct CompilerIrInstrCallCAbiStoreResultPayload
  (base CompilerIrValue)
  (name i64)
  (args CompilerIrCallArgs)
  (slots CompilerIrCAbiReturnSlotSeq))

(defstruct CompilerIrInstrCallIndirectCAbiStoreResultPayload
  (base CompilerIrValue)
  (callee CompilerIrValue)
  (args CompilerIrCallArgs)
  (slots CompilerIrCAbiReturnSlotSeq)
  (signature CompilerIrType))

;; The imported descriptor owns a snapshot of the selected, checked TLCI row;
;; none of its fields is a mapped-image address or loader registry handle.
(defstruct CompilerIrImportedSpmdCall
  (package-owner String)
  (package-version String)
  (canonical-helper String)
  (signature String)
  (abi String)
  (backend String)
  (lanes i64)
  (args String)
  (result String)
  (index-param i64)
  (link-symbol String))

;; Same-program private SPMD helper ABI (#7405). Lowering records these facts
;; once, when it builds a generated scalar, AVX2, or AVX-512 helper, and attaches
;; one structurally equal copy to the helper (`CompilerIrFunctionAbi.SpmdPrivate`)
;; and one to every same-program `SpmdCall` that targets it
;; (`CompilerIrSpmdCallOrigin.Private`). The record is immutable facts only: no
;; per-call values, source AST, loader or TLCI state, or backend placement. It
;; is versioned separately from the imported catalog's serialized
;; `spmd-call-v2` row, and consumers read roles from it instead of from
;; generated helper or parameter spellings.
(defenum CompilerIrSpmdPrivateAbiSchema
  (V1))

;; Role of one physical helper parameter. `Source` is declared source parameter
;; `ordinal`, with the value class and source type the caller's argument has;
;; the physical (register storage) type is recorded beside the role.
;; `IndexBase` is the hidden uniform i64 logical-index base appended when the
;; helper cannot recover the index from one of its varying source parameters.
(defenum CompilerIrSpmdPrivateParamRole
  (ActiveMask)
  (Source i64 CompilerIrSpmdValueClass ast.AstType)
  (IndexBase))

;; One physical parameter: its ordinal in the helper signature, role, and
;; physical type. A descriptor lists every physical parameter in signature
;; order, so the ordinal of slot `i` is `i`; it is stored so that order is
;; checked rather than assumed.
(defenum CompilerIrSpmdPrivateParam
  (Param i64 CompilerIrSpmdPrivateParamRole ast.AstType))

(defstruct CompilerIrSpmdPrivateParamSeq
  (slots (__tl_dyn-array CompilerIrSpmdPrivateParam))
  (len i64))

;; How the helper recovers its logical lane indexes. `ReuseSource` names the
;; varying source parameter (by source ordinal) whose lanes already are the
;; indexes; `Appended` names the physical ordinal of the `IndexBase`
;; parameter. Scalar helpers run one lane and never recover an index.
(defenum CompilerIrSpmdPrivateIndex
  (None)
  (ReuseSource i64)
  (Appended i64))

;; The helper result: its class and source type. `Mask` is a varying bool; a
;; uniform result is returned once, not per lane.
(defenum CompilerIrSpmdPrivateResult
  (Unit)
  (Value CompilerIrSpmdValueClass ast.AstType))

(defstruct CompilerIrSpmdPrivateAbi
  (schema CompilerIrSpmdPrivateAbiSchema)
  (callee i64)
  (backend CompilerIrSpmdBackend)
  (lanes i64)
  (params CompilerIrSpmdPrivateParamSeq)
  (index CompilerIrSpmdPrivateIndex)
  (result CompilerIrSpmdPrivateResult))

;; Return-storage declarations are part of a signature, not a permission on a
;; call operand. Lowering records the same checked layout and physical
;; parameter classification that it uses to emit the function or foreign call.
;; A Sret argument remains an assertion until a consumer matches it against an
;; available declaration and proves the caller's storage extent.
(defenum CompilerIrReturnStorageConvention
  (InternalLeading)
  (SysV)
  (Win64))

(defstruct CompilerIrReturnStorageAbi
  (convention CompilerIrReturnStorageConvention)
  (index i64)
  (bytes i64)
  (alignment i64)
  (output ast.AstType)
  (physical-result ast.AstType)
  (physical-params ast.AstTypeList)
  (source-signature ast.AstType))

(defenum CompilerIrReturnStorage
  (None)
  (Some (Box CompilerIrReturnStorageAbi)))

;; ReturnStorage uses the ordinary machine calling convention with an explicit
;; hidden output parameter. SPMD helpers have their own private convention.
(defenum CompilerIrFunctionAbi
  (Ordinary)
  (ReturnStorage (Box CompilerIrReturnStorageAbi))
  (SpmdPrivate (Box CompilerIrSpmdPrivateAbi)))

(defenum CompilerIrSpmdCallOrigin
  (Private (Box CompilerIrSpmdPrivateAbi))
  (Imported (Box CompilerIrImportedSpmdCall)))

(defstruct CompilerIrInstrSpmdCallPayload
  (callee i64)
  (backend CompilerIrSpmdBackend)
  (lanes i64)
  (active-mask CompilerIrValue)
  (args CompilerIrSpmdCallArgSeq)
  (result CompilerIrSpmdCallResult)
  (origin CompilerIrSpmdCallOrigin))

;; Internal scalarized view of a source descriptor handle. This is deliberately
;; NOT an AstType: String and compatibility DynArray values remain one-word
;; pointers everywhere source types, layouts, and ABIs are classified. A value
;; created through this kind is instead seeded structurally by Pack/Word as a
;; two-GP-word register group: word0 is data_ptr and word1 is the nonnegative
;; length. Callers must materialize those words into descriptor storage before
;; crossing a source storage or ABI boundary.
(defenum CompilerIrDescriptorPairKind
  (OwnedString)
  (DynamicArray i64))

;; Self-contained 8-byte representation of `ast.AstType` used in wide
;; `CompilerIrInstr` variants so `CompilerIrInstr` fits in one 64-byte cache
;; line without pool lookups:
;;   bits == 0            : ZII default (`AstType.I64`, never dereferences null)
;;   (bit-and bits 1) == 1: inline 6-bit tag (bits 1..6) + 57-bit unsigned
;;                          payload (bits 7..63) for the 19 primitives and 9
;;                          single-word variants when 0 <= payload < 2^57
;;   otherwise            : 8-byte-aligned arena pointer to a 24-byte `AstType`
(defstruct CompilerIrType
  (bits u64))

(define (ir-type-pack-boxed [ty : ast.AstType])
  (:cold) : CompilerIrType
  (let
    [cell : (__tl_dyn-array ast.AstType) (__tl_make-array ty)]
    (CompilerIrType
      (unsafe
        (ptr->int (__tl_array-data cell))))))

(define (ir-type-pack-ref [ty : (& ast.AstType)]) : CompilerIrType
  (let
    [words : (Ptr u64)
      (unsafe
        (int->ptr
          (ptr-read (ptr-cast (ptr-addr-of ty) : (Ptr u64)))
          : (Ptr u64)))]
    [tag : u64
      (unsafe
        (ptr-read words))]
    (cond
      [(<= tag 18) (CompilerIrType (bit-or 1 (shl tag 1)))]
      [(and (< tag 36) (!= (bit-and (shr (cast 62961745920 : u64) tag) 1) 0))
        (let
          [payload : u64
            (unsafe
              (ptr-read (ptr-offset words 1)))]
          (if (< payload (cast 144115188075855872 : u64))
            (CompilerIrType (bit-or 1 (bit-or (shl tag 1) (shl payload 7))))
            (ir-type-pack-boxed (deref ty))))]
      [else (ir-type-pack-boxed (deref ty))])))

(define (ir-type-pack [ty : ast.AstType]) : CompilerIrType
  (ir-type-pack-ref (& ty)))

;; The `AstType` tag of `ty`, U64's for an `ElemPtr`, which means the same: the
;; primitives are 0 to 18, the eight integers first. A pass that asks for `U64` on
;; a load, word or store asks here or in a predicate below: a match that lists
;; `U64` alone silently stops seeing array data pointers.
(define (ir-type-ref-tag [ty : (& ast.AstType)]) : u64
  (let
    [tag : u64
      (unsafe
        (ptr-read
          (int->ptr
            (ptr-read (ptr-cast (ptr-addr-of ty) : (Ptr u64)))
            : (Ptr u64))))]
    (if (= tag 38)
      4
      tag)))

(define (ir-type-ref-integer? [ty : (& ast.AstType)]) : bool
  (<= (ir-type-ref-tag ty) 7))

(define (ir-type-ref-int64? [ty : (& ast.AstType)]) : bool
  (= (bit-and (ir-type-ref-tag ty) (bit-not (cast 4 : u64))) 0))

(define (ir-type-ref-u64? [ty : (& ast.AstType)]) : bool
  (= (ir-type-ref-tag ty) 4))

;; U64 to U8 are 4 to 7.
(define (ir-type-ref-unsigned? [ty : (& ast.AstType)]) : bool
  (= (shr (ir-type-ref-tag ty) 2) 1))

;; The bits of an integer or a `Char`, else 0. I64 to I8 are 0 to 3, `Char` is 11.
(define (ir-type-ref-int-width [ty : (& ast.AstType)]) : i64
  (let
    [tag : u64 (ir-type-ref-tag ty)]
    (cond
      [(<= tag 7) (cast (shr (cast 64 : u64) (bit-and tag 3)) : i64)]
      [(= tag 11) 8]
      [else 0])))

(define (ir-type-pack-primitive-ref [ty : (& ast.AstType)]) : CompilerIrType
  (let
    [tag : u64 (ir-type-ref-tag ty)]
    (CompilerIrType
      (if (<= tag 18)
        (bit-or 1 (shl tag 1))
        39))))

;; `ty` with an `ElemPtr` spelled `U64`: the type of a `mov` or `phi` that takes the
;; place of a load or word. Copy propagation still leads a use to the read that
;; carries the `ElemPtr`.
(define (ir-type-erase-elem-ptr [ty : ast.AstType]) : ast.AstType
  (match (& ty)
    [(ElemPtr _) (U64)]
    [_ ty]))

(define (ir-type-unpack [ty : CompilerIrType]) : ast.AstType
  (let
    [bits : u64 ty.bits]
    (if (<= bits 1)
      (ast.AstType.I64)
      (if (!= (bit-and bits 1) 0)
        (let
          [out : ast.AstType (ast.AstType.I64)]
          [words : (MutPtr u64)
            (unsafe
              (ptr-cast (ptr-addr-of out) : (MutPtr u64)))]
          (unsafe
            (ptr-write! words (bit-and (shr bits 1) 63)))
          (unsafe
            (ptr-write! (ptr-offset words 1) (shr bits 7)))
          out)
        (unsafe
          (ptr-read (int->ptr bits : (Ptr ast.AstType))))))))

(define (clone-compiler-ir-type [ty : CompilerIrType]) : CompilerIrType
  (let
    [bits : u64 ty.bits]
    (if (or (= bits 0) (!= (bit-and bits 1) 0))
      ty
      (ir-type-pack-boxed
        (unsafe
          (ptr-read (int->ptr bits : (Ptr ast.AstType))))))))

(define (ir-type-tag [ty : CompilerIrType]) : u64
  (let
    [bits : u64 ty.bits]
    (if (!= (bit-and bits 1) 0)
      (bit-and (shr bits 1) 63)
      (if (= bits 0)
        0
        (unsafe
          (ptr-read (int->ptr bits : (Ptr u64))))))))

(define (ir-type-int-width [ty : CompilerIrType]) : i64
  (let
    [bits : u64 ty.bits]
    (cond
      [(and (<= bits 15) (!= (bit-and (shr (cast 43691 : u64) bits) 1) 0))
        (cast (shr (cast 64 : u64) (bit-and (shr bits 1) 3)) : i64)]
      [(= bits 23) 8]
      [else 0])))

(defmacro (ir-type-i64? [ty : Expr]) : Expr
  `(<= (__tl-project-field-name ,ty "bits") 1))

(defmacro (ir-type-bool? [ty : Expr]) : Expr
  `(= (__tl-project-field-name ,ty "bits") 21))

(defmacro (ir-type-never? [ty : Expr]) : Expr
  `(= (__tl-project-field-name ,ty "bits") 33))

(defmacro (ir-type-i64-or-u64? [ty : Expr]) : Expr
  `(let
    [b : u64 (__tl-project-field-name ,ty "bits")]
    (or (<= b 1) (= b 9))))

(defmacro (ir-type-float? [ty : Expr]) : Expr
  `(let
    [b : u64 (__tl-project-field-name ,ty "bits")]
    (or (= b 17) (= b 19))))

(defmacro (ir-type-mask? [ty : Expr] [max : Expr] [mask : Expr]) : Expr
  `(let
    [b : u64 (__tl-project-field-name ,ty "bits")]
    (and (<= b ,max) (!= (bit-and (shr (cast ,mask : u64) b) 1) 0))))

(defmacro (ir-type-integer? [ty : Expr]) : Expr
  `(ir-type-mask? ,ty 15 43691))

(defmacro (ir-type-signed-int? [ty : Expr]) : Expr
  `(ir-type-mask? ,ty 7 171))

(defmacro (ir-type-unsigned-int? [ty : Expr]) : Expr
  `(ir-type-mask? ,ty 15 43520))

(defmacro (ir-type-int-or-char? [ty : Expr]) : Expr
  `(ir-type-mask? ,ty 23 8432299))

(defmacro (ir-type-narrow-int-or-char? [ty : Expr]) : Expr
  `(ir-type-mask? ,ty 23 8431784))

(defmacro (ir-type-primitive? [ty : Expr]) : Expr
  `(let
    [b : u64 (__tl-project-field-name ,ty "bits")]
    (or (= b 0) (and (<= b 37) (!= (bit-and b 1) 0)))))

(defmacro (ir-pack-type [ty : Expr]) : Expr
  (match ty
    [(Expr.Call callee args)
      (match callee
        [(Expr.Var name)
          (cond
            [(= (comptime.expr-list-length args) 0)
              (let
                [bits : i64
                  (match name
                    ["I64" 1]
                    ["I32" 3]
                    ["I16" 5]
                    ["I8" 7]
                    ["U64" 9]
                    ["U32" 11]
                    ["U16" 13]
                    ["U8" 15]
                    ["F64" 17]
                    ["F32" 19]
                    ["Bool" 21]
                    ["Char" 23]
                    ["String" 25]
                    ["Unit" 31]
                    ["Never" 33]
                    [_ 0])]
                (if (> bits 0)
                  `(CompilerIrType ,(comptime.expr-int bits))
                  `(ir-type-pack ,ty)))]
            [(and
                (= (comptime.expr-list-length args) 1)
                (string-eq name "deref"))
              `(ir-type-pack-ref ,(comptime.expr-list-nth args 0))]
            [else `(ir-type-pack ,ty)])]
        [_ `(ir-type-pack ,ty)])]
    [_ `(ir-type-pack ,ty)]))

;; Variants are grouped into four contiguous categories (inline dst-defining,
;; non-defining, boxed dst-defining, and conditional-dst `SpmdCall`), with
;; oversized rare variants boxed and 8 wide variants carrying 8-byte
;; `CompilerIrType` to keep `CompilerIrInstr` at 64 bytes (one cache line):
;;   0..26 : inline dst-defining variants (`dst : i64` at field 0)
;;   27..43: non-defining variants
;;   44..55: boxed dst-defining variants (`dst : i64` at field 0 of payload)
;;   56    : `SpmdCall` (conditional dst)
(defenum CompilerIrInstr
  ;; --- 0..26: inline dst-defining (`dst : i64` at field 0) ---
  (Mov i64 CompilerIrValue ast.AstType)
  ;; The address of a frame object: its id, its words and the type it holds.
  ;; Nothing defines the id and nothing else names it. Each execution hands out
  ;; the object with unspecified contents.
  (AddrOf i64 i64 i64 ast.AstType)
  ;; The address of read-only storage that holds the operand's value for as long
  ;; as a pointer derived from the address lives. Nothing may write through it.
  (Lend i64 CompilerIrValue ast.AstType)
  (Gep i64 CompilerIrValue CompilerIrValue CompilerIrType)
  (Load i64 CompilerIrValue ast.AstType)
  (Cast i64 CompilerIrValue CompilerIrType CompilerIrType)
  (Bitcast i64 CompilerIrValue CompilerIrType CompilerIrType)
  (BinOp i64 CompilerIrBinOp CompilerIrValue CompilerIrValue CompilerIrType)
  (UnOp i64 CompilerIrUnOp CompilerIrValue ast.AstType)
  (LaneId i64 i64 ast.AstType)
  (Splat i64 CompilerIrValue i64 ast.AstType)
  (VectorReduce i64 CompilerIrVectorReduceOp CompilerIrValue i64 CompilerIrType)
  (MaskBinOp i64 CompilerIrMaskBinOp CompilerIrValue CompilerIrValue i64)
  (MaskNot i64 CompilerIrValue i64)
  (MaskReduce i64 CompilerIrMaskReduceOp CompilerIrValue i64)
  (VectorLoad i64 CompilerIrValue CompilerIrValue i64 CompilerIrType)
  (TailMask i64 CompilerIrValue CompilerIrValue i64)
  (EntryArgc i64)
  (EntryArgv i64)
  (EntryEnvp i64)
  (CpuId i64 CompilerIrValue CompilerIrValue i64)
  (Xgetbv i64 CompilerIrValue)
  ;; Raw Linux x86_64 syscall: dst var plus the operands (number then up to six
  ;; arguments) carried as call-args. Lowers to a `syscall` instruction.
  (Syscall i64 CompilerIrCallArgs)
  (Call i64 i64 CompilerIrCallArgs CompilerIrType)
  (Phi i64 CompilerIrPhiInputSeq ast.AstType)
  ;; Multi-word register groups. A small (<=16 B) inline struct/enum whose fields
  ;; are all word-class can live in N general-purpose registers (N =
  ;; ceil(size/8)). The internal descriptor-pair capability above also uses a
  ;; two-word group while retaining its source handle type solely as provenance;
  ;; structural Pack/Word use, not source-type classification, marks that value
  ;; as a group. Pack forms `dst` from low word first and Word extracts `index`.
  ;; The allocator gives a group N adjacent homes (or an N*8-byte spill slot),
  ;; and the backend lowers the operations as register/slot word moves.
  (Pack i64 CompilerIrValueSeq ast.AstType)
  (Word i64 CompilerIrValue i64 ast.AstType)
  ;; --- 27..43: non-defining ---
  ;; Checked non-Copy move into an owned aggregate field/path. This is the
  ;; actual typed store, not a second proof-only record; raw/unsafe writes use
  ;; StorePtr and cannot establish an ownership edge.
  (StoreOwned CompilerIrValue CompilerIrValue ast.AstType)
  (StorePtr CompilerIrValue CompilerIrValue ast.AstType)
  (CopyBytes CompilerIrValue CompilerIrValue i64)
  (BoundsCheck CompilerIrValue CompilerIrValue i64)
  (VectorStore (Box CompilerIrInstrVectorStorePayload))
  (PredicatedStore (Box CompilerIrInstrPredicatedStorePayload))
  ;; System V C aggregate returns can arrive in two ABI result registers. These
  ;; instructions emit the call and immediately store those result slots into the
  ;; provided aggregate buffer, preserving the classifier's slot offsets.
  (CallCAbiStoreResult (Box CompilerIrInstrCallCAbiStoreResultPayload))
  (CallIndirectCAbiStoreResult
    (Box CompilerIrInstrCallIndirectCAbiStoreResultPayload))
  (TailCall i64 CompilerIrCallArgs ast.AstType)
  (Store i64 CompilerIrValue ast.AstType)
  (Jump i64)
  (Branch CompilerIrValue i64 i64)
  ;; A compare-chain edge produced only for an exhaustive enum match that is
  ;; eligible for dense switch formation.  It renders and executes exactly
  ;; like Branch; the distinct variant is the proof carried into the switch
  ;; former without recovering semantics from a label spelling.
  (TotalEnumBranch CompilerIrValue i64 i64)
  (Return CompilerIrMaybeValue)
  ;; The type is the physical signature, as in CompilerIrInstrCallIndirectPayload.
  (TailCallIndirect CompilerIrValue CompilerIrCallArgs CompilerIrType)
  ;; The type is the index's: `i64`, or the narrower integer the cases were
  ;; tested at once the optimizer has proven the index extended to 64 bits.
  (Switch CompilerIrValue i64 CompilerIrSwitchCaseSeq i64 CompilerIrType)
  ;; `trap-label = compiler-ir-label-none` is the optimizer's pending
  ;; exhaustive-enum proof.  The late total-switch pass materializes the final
  ;; enum case and abort block, then stores that block's explicit label here.
  ;; The ordinary default edge may subsequently point through a jump-only
  ;; preheader; backends never infer this proof from rendered label text.
  ;; The index is always a 64-bit tag, so it carries no type (and has no room
  ;; for one within the 64 bytes).
  (TotalEnumSwitch CompilerIrValue i64 CompilerIrSwitchCaseSeq i64 i64)
  ;; --- 44..55: boxed dst-defining (`dst : i64` at field 0 of payload) ---
  (VectorBinOp (Box CompilerIrInstrVectorBinOpPayload))
  ;; Lane-wise unary op. Only float `Sqrt` is produced today.
  (VectorUnOp (Box CompilerIrInstrVectorUnOpPayload))
  ;; Inclusive, carry-seeded lane prefix. For associative `op`, the result
  ;; lanes are `out[0] = op(carry[lanes - 1], src[0])` and
  ;; `out[i] = op(out[i - 1], src[i])`. Sum with Unit carry is a
  ;; local prefix seeded with zero. SplatLast projects the last lane of a
  ;; local prefix into every lane and takes Unit carry.
  (VectorPrefix (Box CompilerIrInstrVectorPrefixPayload))
  (VectorCompare (Box CompilerIrInstrVectorComparePayload))
  (Select (Box CompilerIrInstrSelectPayload))
  (FloatMulAdd (Box CompilerIrInstrFloatMulAddPayload))
  (PredicatedLoad (Box CompilerIrInstrPredicatedLoadPayload))
  (GatherLoad (Box CompilerIrInstrGatherLoadPayload))
  (VectorShuffle (Box CompilerIrInstrVectorShufflePayload))
  (VectorConvert (Box CompilerIrInstrVectorConvertPayload))
  (CallIndirect (Box CompilerIrInstrCallIndirectPayload))
  (CallIndirectC (Box CompilerIrInstrCallIndirectCPayload))
  ;; --- 56: conditional dst ---
  (SpmdCall (Box CompilerIrInstrSpmdCallPayload)))

(defmacro (ir-gep [dst : Expr] [base : Expr] [off : Expr] [ty : Expr]) : Expr
  `(CompilerIrInstr.Gep ,dst ,base ,off (ir-pack-type ,ty)))

(defmacro (ir-cast [dst : Expr] [src : Expr] [from : Expr] [to : Expr]) : Expr
  `(CompilerIrInstr.Cast ,dst ,src (ir-pack-type ,from) (ir-pack-type ,to)))

(defmacro (ir-bitcast [dst : Expr] [src : Expr] [from : Expr] [to : Expr]) : Expr
  `(CompilerIrInstr.Bitcast ,dst ,src (ir-pack-type ,from) (ir-pack-type ,to)))

(defmacro (ir-binop [dst : Expr] [op : Expr] [l : Expr] [r : Expr] [ty : Expr]) : Expr
  `(CompilerIrInstr.BinOp ,dst ,op ,l ,r (ir-pack-type ,ty)))

(defmacro (ir-vector-reduce
  [d : Expr]
  [o : Expr]
  [s : Expr]
  [n : Expr]
  [t : Expr]) : Expr
  `(CompilerIrInstr.VectorReduce ,d ,o ,s ,n (ir-pack-type ,t)))

(defmacro (ir-vector-load
  [d : Expr]
  [b : Expr]
  [i : Expr]
  [n : Expr]
  [t : Expr]) : Expr
  `(CompilerIrInstr.VectorLoad ,d ,b ,i ,n (ir-pack-type ,t)))

(defmacro (ir-call [dst : Expr] [name : Expr] [args : Expr] [ty : Expr]) : Expr
  `(CompilerIrInstr.Call ,dst ,name ,args (ir-pack-type ,ty)))

(defmacro (ir-tail-call-indirect [callee : Expr] [args : Expr] [sig : Expr]) : Expr
  `(CompilerIrInstr.TailCallIndirect ,callee ,args (ir-pack-type ,sig)))

(define (ir-instr-call-indirect
  [dst : i64]
  [callee : CompilerIrValue]
  [args : CompilerIrCallArgs]
  [ty : ast.AstType]
  [signature : ast.AstType]) : CompilerIrInstr
  (CallIndirect
    (box (CompilerIrInstrCallIndirectPayload dst callee args ty signature))))

;; The result type of an indirect call's physical signature.
(define (compiler-ir-signature-result [signature : ast.AstType]) : ast.AstType
  (match signature
    [(Func _ result) (ast.ast-node-pool-reader-type-get result)]
    [_ signature]))

(define (ir-instr-call-indirect-c
  [dst : i64]
  [callee : CompilerIrValue]
  [args : CompilerIrCallArgs]
  [signature : CompilerIrType]) : CompilerIrInstr
  (CallIndirectC
    (box (CompilerIrInstrCallIndirectCPayload dst callee args signature))))

(define (compiler-ir-c-call-result
  [payload : (& CompilerIrInstrCallIndirectCPayload)]) : ast.AstType
  (compiler-ir-signature-result (ir-type-unpack (deref (& payload.signature)))))

(define (compiler-ir-descriptor-pair-handle-type
  [kind : CompilerIrDescriptorPairKind]) : ast.AstType
  (match kind
    [(OwnedString) (String)]
    [(DynamicArray elem) (DynArray elem)]))

(define (ir-instr-descriptor-pair-pack
  [dst : i64]
  [data : (& CompilerIrValue)]
  [length : (& CompilerIrValue)]
  [kind : CompilerIrDescriptorPairKind]) : CompilerIrInstr
  (Pack
    dst
    (compiler-ir-value-seq2 (deref data) (deref length))
    (compiler-ir-descriptor-pair-handle-type kind)))

(define (ir-instr-descriptor-pair-data [dst : i64] [pair : CompilerIrValue]) : CompilerIrInstr
  (Word dst pair 0 (U64)))

(define (ir-instr-descriptor-pair-length [dst : i64] [pair : CompilerIrValue]) : CompilerIrInstr
  (Word dst pair 1 (I64)))

(define (ir-instr-vector-bin-op
  [dst : i64]
  [op : CompilerIrBinOp]
  [lhs : CompilerIrValue]
  [rhs : CompilerIrValue]
  [lanes : i64]
  [ty : ast.AstType]) : CompilerIrInstr
  (VectorBinOp
    (box (CompilerIrInstrVectorBinOpPayload dst op lhs rhs lanes ty))))

(define (ir-instr-vector-un-op-masked
  [dst : i64]
  [op : CompilerIrUnOp]
  [src : CompilerIrValue]
  [mask : CompilerIrMaybeValue]
  [lanes : i64]
  [ty : ast.AstType]) : CompilerIrInstr
  (VectorUnOp (box (CompilerIrInstrVectorUnOpPayload dst op src mask lanes ty))))

(define (ir-instr-vector-prefix
  [dst : i64]
  [op : CompilerIrVectorPrefixOp]
  [src : CompilerIrValue]
  [carry : CompilerIrValue]
  [lanes : i64]
  [ty : ast.AstType]) : CompilerIrInstr
  (VectorPrefix
    (box (CompilerIrInstrVectorPrefixPayload dst op src carry lanes ty))))

(define (ir-instr-vector-compare
  [dst : i64]
  [op : CompilerIrBinOp]
  [lhs : CompilerIrValue]
  [rhs : CompilerIrValue]
  [lanes : i64]
  [ty : ast.AstType]) : CompilerIrInstr
  (VectorCompare
    (box (CompilerIrInstrVectorComparePayload dst op lhs rhs lanes ty))))

(define (ir-instr-select
  [dst : i64]
  [mask : CompilerIrValue]
  [on-true : CompilerIrValue]
  [on-false : CompilerIrValue]
  [lanes : i64]
  [ty : ast.AstType]) : CompilerIrInstr
  (Select
    (box (CompilerIrInstrSelectPayload dst mask on-true on-false lanes ty))))

(define (ir-instr-float-mul-add
  [dst : i64]
  [a : CompilerIrValue]
  [b : CompilerIrValue]
  [c : CompilerIrValue]
  [ty : ast.AstType]) : CompilerIrInstr
  (FloatMulAdd (box (CompilerIrInstrFloatMulAddPayload dst a b c ty))))

(define (ir-instr-vector-store
  [base : CompilerIrValue]
  [index : CompilerIrValue]
  [value : CompilerIrValue]
  [lanes : i64]
  [ty : ast.AstType]) : CompilerIrInstr
  (VectorStore
    (box (CompilerIrInstrVectorStorePayload base index value lanes ty))))

(define (ir-instr-predicated-store
  [base : CompilerIrValue]
  [index : CompilerIrValue]
  [value : CompilerIrValue]
  [mask : CompilerIrValue]
  [lanes : i64]
  [ty : ast.AstType]) : CompilerIrInstr
  (PredicatedStore
    (box (CompilerIrInstrPredicatedStorePayload base index value mask lanes ty))))

(define (ir-instr-predicated-load
  [dst : i64]
  [base : CompilerIrValue]
  [index : CompilerIrValue]
  [mask : CompilerIrValue]
  [lanes : i64]
  [ty : ast.AstType]) : CompilerIrInstr
  (PredicatedLoad
    (box (CompilerIrInstrPredicatedLoadPayload dst base index mask lanes ty))))

(define (ir-instr-gather-load
  [dst : i64]
  [base : CompilerIrValue]
  [into : CompilerIrValue]
  [index : CompilerIrValue]
  [lane : i64]
  [lanes : i64]
  [ty : ast.AstType]) : CompilerIrInstr
  (GatherLoad
    (box (CompilerIrInstrGatherLoadPayload dst base into index lane lanes ty))))

(define (ir-instr-vector-shuffle
  [dst : i64]
  [source : CompilerIrValue]
  [selector-low : CompilerIrValue]
  [selector-high : CompilerIrMaybeValue]
  [active-lanes : CompilerIrValue]
  [lanes : i64]
  [ty : ast.AstType]) : CompilerIrInstr
  (VectorShuffle
    (box
      (CompilerIrInstrVectorShufflePayload
        dst
        source
        selector-low
        selector-high
        active-lanes
        lanes
        ty))))

(define (ir-instr-vector-convert
  [dst : i64]
  [low : CompilerIrValue]
  [high : CompilerIrMaybeValue]
  [half : i64]
  [lanes : i64]
  [from : ast.AstType]
  [to : ast.AstType]) : CompilerIrInstr
  (VectorConvert
    (box (CompilerIrInstrVectorConvertPayload dst low high half lanes from to))))

;; The lanes of a source operand of `p`.
(define (compiler-ir-vector-convert-source-lanes
  [p : (& CompilerIrInstrVectorConvertPayload)]) : i64
  (match (& p.high)
    [(Some _) (/ p.lanes 2)]
    [(No) (* p.lanes 2)]))

(define (ir-instr-call-cabi-store-result
  [base : CompilerIrValue]
  [name : i64]
  [args : CompilerIrCallArgs]
  [slots : CompilerIrCAbiReturnSlotSeq]) : CompilerIrInstr
  (CallCAbiStoreResult
    (box (CompilerIrInstrCallCAbiStoreResultPayload base name args slots))))

(define (ir-instr-call-indirect-cabi-store-result
  [base : CompilerIrValue]
  [callee : CompilerIrValue]
  [args : CompilerIrCallArgs]
  [slots : CompilerIrCAbiReturnSlotSeq]
  [signature : CompilerIrType]) : CompilerIrInstr
  (CallIndirectCAbiStoreResult
    (box
      (CompilerIrInstrCallIndirectCAbiStoreResultPayload
        base
        callee
        args
        slots
        signature))))

(define (compiler-ir-spmd-call-arg-seq-empty) : CompilerIrSpmdCallArgSeq
  (CompilerIrSpmdCallArgSeq (__tl_make-array CompilerIrSpmdCallArg 0) 0))

(define (compiler-ir-spmd-call-arg-seq2
  [a : CompilerIrSpmdCallArg]
  [b : CompilerIrSpmdCallArg]) : CompilerIrSpmdCallArgSeq
  (let
    [slots : (__tl_dyn-array CompilerIrSpmdCallArg)
      (__tl_make-array CompilerIrSpmdCallArg 2)]
    (set! (array-ref slots 0) a)
    (set! (array-ref slots 1) b)
    (CompilerIrSpmdCallArgSeq slots 2)))

;; The growable `{slots, len}` builders behind the IR sequences share one
;; implementation. `(compiler-ir-dense-builder T Builder Seq prefix to-seq
;; snapshot)` declares, for a builder struct over element type `T`:
;;   prefix-with-capacity  at least one slot (compiler-ir-builder-capacity)
;;   prefix-copy-range!    copy the first `count` slots
;;   prefix-grow!          double the storage, one slot from empty
;;   prefix-push!          append one element
;; and, by the bare-name options:
;;   to-seq    `share`: prefix-to-seq hands the builder's storage to `Seq`;
;;             `exact`: it reuses the storage only when full and otherwise
;;             copies into exact-size storage; `exact-offset` is `exact` for a
;;             `Seq` with a `start` field (set to 0); `_` declares none.
;;   snapshot  `snapshot` or `snapshot-seq` declares prefix-<name>, an
;;             exact-size copy of the live prefix that leaves the builder
;;             usable; `_` declares none.
;; Each family offers `-seq-borrow` for a checked slot reference.
(defmacro (compiler-ir-dense-builder
  [T : type (:kind struct enum)]
  [builder-type : type (:kind struct)]
  [seq-type : type (:kind struct)]
  [prefix : Expr]
  [to-seq : Expr]
  [snapshot : Expr]) : Decls
  (let
    [prefix-text : String
      (match prefix
        [(Expr.Var value) value]
        [_
          (comptime-error
            "compiler-ir-dense-builder: prefix must be a bare name")])]
    [to-seq-shape : String
      (match to-seq
        [(Expr.Var value) value]
        [_
          (comptime-error
            "compiler-ir-dense-builder: to-seq must be a bare name")])]
    [snapshot-suffix : String
      (match snapshot
        [(Expr.Var value) value]
        [_
          (comptime-error
            "compiler-ir-dense-builder: snapshot must be a bare name")])]
    [builder : Expr (comptime.expr-var (type-nominal-name builder-type))]
    [seq : Expr (comptime.expr-var (type-nominal-name seq-type))]
    [with-capacity-name : Expr
      (comptime.expr-var (comptime.string-append prefix-text "-with-capacity"))]
    [copy-range-name : Expr
      (comptime.expr-var (comptime.string-append prefix-text "-copy-range!"))]
    [grow-name : Expr
      (comptime.expr-var (comptime.string-append prefix-text "-grow!"))]
    [push-name : Expr
      (comptime.expr-var (comptime.string-append prefix-text "-push!"))]
    [to-seq-name : Expr
      (comptime.expr-var (comptime.string-append prefix-text "-to-seq"))]
    [snapshot-name : Expr
      (comptime.expr-var
        (comptime.string-append
          (comptime.string-append prefix-text "-")
          snapshot-suffix))]
    [seq-of-builder : Expr
      (match to-seq-shape
        ["exact-offset"
          `(,seq builder.slots (cast 0 : u32) (cast builder.len : u32))]
        ["exact-ptr"
          `(compiler-ir-switch-case-seq-of builder.slots builder.len)]
        [_ `(,seq builder.slots builder.len)])]
    [seq-of-slots : Expr
      (match to-seq-shape
        ["exact-offset" `(,seq slots (cast 0 : u32) (cast builder.len : u32))]
        ["exact-ptr" `(compiler-ir-switch-case-seq-of slots builder.len)]
        [_ `(,seq slots builder.len)])]
    [exact-copy : Expr
      `(let
        [len : i64 builder.len]
        [_ : unit
          (when
            (> len (array-length builder.slots))
            (let
              [_ (& (array-ref builder.slots len))]
              unit))]
        ;; Full-write: `0..len` overwritten by `string-runtime-copy-bytes!` below.
        [slots : (__tl_dyn-array ,T)
          (unsafe
            (__tl_make-array-uninit ,T len))]
        (unsafe
          (string.string-runtime-copy-bytes!
            (ptr-cast (__tl_array-data slots) : (MutPtr u8))
            (ptr-cast (__tl_array-data builder.slots) : (Ptr u8))
            (* len (comptime (size-of (type ,T))))))
        ,seq-of-slots)]
    [to-seq-decls : ExprList
      (match to-seq-shape
        ["share"
          (match `(begin
            (define (,to-seq-name [builder : ,builder-type]) : ,seq-type
              ,seq-of-builder))
            [(Expr.Begin decls) decls]
            [_ (expr-list-empty)])]
        ["_" (expr-list-empty)]
        [_
          (match `(begin
            (define (,to-seq-name [builder : ,builder-type]) : ,seq-type
              (if (= builder.len (array-length builder.slots))
                ,seq-of-builder
                ,exact-copy)))
            [(Expr.Begin decls) decls]
            [_ (expr-list-empty)])])]
    [snapshot-decls : ExprList
      (match snapshot-suffix
        ["_" (expr-list-empty)]
        [_
          (match `(begin
            (define (,snapshot-name [builder : (& builder ,builder-type)]) : ,seq-type
              ,exact-copy))
            [(Expr.Begin decls) decls]
            [_ (expr-list-empty)])])]
    `(begin
      (define (,with-capacity-name [capacity : i64]) : ,builder-type
        ;; Full-write: `len` starts at 0 and bounds all reads; `push!` writes `0..len`.
        (,builder
          (unsafe
            (__tl_make-array-uninit ,T (compiler-ir-builder-capacity capacity)))
          0))
      (define (,copy-range-name
        [dst : (&mut dst (__tl_dyn-array ,T))]
        [src : (& src (__tl_dyn-array ,T))]
        [count : i64]) : unit
        (when
          (> count 0)
          (when
            (> count (array-length dst))
            (let
              [_ (& (array-ref dst count))]
              unit))
          (when
            (> count (array-length src))
            (let
              [_ (& (array-ref src count))]
              unit))
          (unsafe
            (let
              [dp (ptr-cast (__tl_array-data (deref dst)) : (MutPtr u8))]
              [sp (ptr-cast (__tl_array-data (deref src)) : (Ptr u8))]
              [bytes (* count (comptime (size-of (type ,T))))]
              [span (cast bytes : u64)]
              (if (and
                (>= (- (ptr->int dp) (ptr->int sp)) span)
                (>= (- (ptr->int sp) (ptr->int dp)) span))
                (string.string-runtime-copy-bytes! dp sp bytes)
                (for [index (iterator.range 0 count)]
                  (set!
                    (array-ref dst index)
                    (owned_view.compiler-owned-element-view src index))))))))
      (define (,grow-name [builder : (&mut builder ,builder-type)]) : unit
        (let
          [old-cap : i64 (array-length builder.slots)]
          [new-cap : i64
            (if (< old-cap 1)
              1
              (* old-cap 2))]
          ;; Full-write: `0..builder.len` copied below; `>= builder.len` written by `push!`.
          [bigger : (__tl_dyn-array ,T)
            (unsafe
              (__tl_make-array-uninit ,T new-cap))]
          (,copy-range-name (&mut bigger) (& builder.slots) builder.len)
          (set! builder.slots bigger)))
      (define (,push-name [builder : (&mut builder ,builder-type)] [item : ,T]) : unit
        (if (< builder.len (array-length builder.slots))
          unit
          (,grow-name builder))
        (let
          [index : i64 builder.len]
          (set! (array-ref builder.slots index) item)
          (set! builder.len (+ index 1))))
      ,@to-seq-decls
      ,@snapshot-decls)))

(compiler-ir-dense-builder
  CompilerIrSpmdCallArg
  CompilerIrSpmdCallArgBuilder
  CompilerIrSpmdCallArgSeq
  compiler-ir-spmd-call-arg-builder
  exact
  snapshot)

(define (compiler-ir-spmd-call-arg-seq-append
  [args : (& CompilerIrSpmdCallArgSeq)]
  [extra : CompilerIrSpmdCallArg]) : CompilerIrSpmdCallArgSeq
  (let
    [slots : (__tl_dyn-array CompilerIrSpmdCallArg)
      (unsafe
        (__tl_make-array-uninit CompilerIrSpmdCallArg (+ args.len 1)))]
    (compiler-ir-spmd-call-arg-builder-copy-range!
      (&mut slots)
      (& args.slots)
      args.len)
    (set! (array-ref slots args.len) extra)
    (CompilerIrSpmdCallArgSeq slots (+ args.len 1))))

(define (ir-instr-spmd-call-with-origin
  [callee : i64]
  [backend : CompilerIrSpmdBackend]
  [lanes : i64]
  [active-mask : CompilerIrValue]
  [args : CompilerIrSpmdCallArgSeq]
  [result : CompilerIrSpmdCallResult]
  [origin : CompilerIrSpmdCallOrigin]) : CompilerIrInstr
  (SpmdCall
    (box
      (CompilerIrInstrSpmdCallPayload
        callee
        backend
        lanes
        active-mask
        args
        result
        origin))))

;; --- instruction operand API ------------------------------------------------
;;
;; One classification of every CompilerIrInstr operand, shared by the passes
;; that walk instructions generically. Each operand has one kind:
;;
;;   def    the var the instruction defines (`compiler-ir-instr-dst`); the
;;          SPMD call result var included.
;;   use    a CompilerIrValue operand, reported with a CompilerIrOperandRole.
;;          Call arguments, Pack words, SPMD call arguments, Return,
;;          VectorShuffle and VectorConvert maybe-values and phi inputs are
;;          uses, visited in constructor order.
;;   type   an ast.AstType field: instruction types, SPMD argument/result types
;;          and C-ABI return-slot types.
;;   label  a block label: jump, branch and switch targets, a present
;;          TotalEnumSwitch trap label, the BoundsCheck success label and phi
;;          predecessor labels.
;;   slot   a raw var id that is neither a def nor a value use: AddrOf's
;;          storage var. No operand macro reads or rewrites a slot; a pass
;;          that treats one as a read (liveness) or renames it (var
;;          renumbering) matches AddrOf first.
;;   fixed  everything else is copied unchanged: ops, lane counts, sizes,
;;          symbols (callees, Store names), switch bases, the SPMD backend and
;;          origin descriptor.
;;
;; Pack words are uses: the backend reads every word of a register group, and
;; liveness already counts them. Most of the optimizer's program-summary
;; scanners skip them today, a possible gap in their address-taken facts that
;; adopting this classification closes.
;;
;; A pass that sees phi inputs as edge uses, reads a lanes-0 Select as scalar,
;; or otherwise departs from this table matches the variants it treats
;; specially first and falls through to a macro; the macros themselves have no
;; wildcard arm, so a new instruction does not compile until it is classified
;; here.
;;
;; The macros follow compiler-ir-call-args-map/visit: each expands at the call
;; site to one match with direct calls of a pass-owned mapper/visitor symbol,
;; extra context expressions first:
;;   (visitor ctx... role value)          (folder ctx... role acc value) -> acc
;;   (use-mapper ctx... role value) -> value
;;   (def-mapper ctx... dst) -> dst       (type-mapper ctx... ty) -> ty
;;   (label-mapper ctx... label) -> label (successor-visitor ctx... label)
;;   (value-eq ctx... a b) -> bool        (type-eq ctx... a b) -> bool
(defenum CompilerIrOperandRole
  ;; A one-lane value (stored values, indexes, carries, Pack words, returns).
  (Scalar)
  ;; An address the instruction reads, writes or calls through.
  (Address)
  ;; A lane vector. Select keeps its vector roles when `lanes` is 0.
  (Vector)
  ;; A lane mask, including an SPMD call's active mask.
  (Mask)
  ;; A call, syscall or uniform SPMD argument.
  (CallArg)
  ;; A phi input; it is read on the edge from its predecessor label.
  (PhiInput)
  ;; A branch condition or switch index.
  (Condition))

;; The macro templates below name roles through these functions.
(define (compiler-ir-role-scalar) : CompilerIrOperandRole
  (Scalar))

(define (compiler-ir-role-address) : CompilerIrOperandRole
  (Address))

(define (compiler-ir-role-vector) : CompilerIrOperandRole
  (Vector))

(define (compiler-ir-role-mask) : CompilerIrOperandRole
  (Mask))

(define (compiler-ir-role-call-arg) : CompilerIrOperandRole
  (CallArg))

(define (compiler-ir-role-phi-input) : CompilerIrOperandRole
  (PhiInput))

(define (compiler-ir-role-condition) : CompilerIrOperandRole
  (Condition))

(define (compiler-ir-spmd-call-result-unit) : CompilerIrSpmdCallResult
  (Unit))

(define (compiler-ir-spmd-value-class-role [class : CompilerIrSpmdValueClass]) : CompilerIrOperandRole
  (match class
    [(Uniform) (CallArg)]
    [(Varying) (Vector)]
    [(Mask) (Mask)]))

;: The var `instr` defines, or `none` when it defines none. One of the
;: hottest primitives of an optimized self-compile.
(define (compiler-ir-instr-dst-or
  [instr : (& instr CompilerIrInstr)]
  [none : i64]) : i64
  (match instr
    [(or (Mov dst _ _) (AddrOf dst _ _ _) (Lend dst _ _) (Gep dst _ _ _)
         (Load dst _ _) (Cast dst _ _ _) (Bitcast dst _ _ _) (BinOp dst _ _ _ _)
         (UnOp dst _ _ _) (Pack dst _ _) (Word dst _ _ _) (Call dst _ _ _)
         (Syscall dst _) (Phi dst _ _) (EntryArgc dst) (EntryArgv dst)
         (EntryEnvp dst) (CpuId dst _ _ _) (Xgetbv dst _) (Splat dst _ _ _)
         (VectorLoad dst _ _ _ _) (VectorReduce dst _ _ _ _) (LaneId dst _ _)
         (TailMask dst _ _ _) (MaskNot dst _ _) (MaskBinOp dst _ _ _ _)
         (MaskReduce dst _ _ _))
      dst]
    [(or (StoreOwned _ _ _) (StorePtr _ _ _) (CopyBytes _ _ _)
         (BoundsCheck _ _ _) (VectorStore _) (PredicatedStore _)
         (CallCAbiStoreResult _) (CallIndirectCAbiStoreResult _)
         (TailCall _ _ _) (Store _ _ _) (Jump _) (Branch _ _ _)
         (TotalEnumBranch _ _ _) (Return _) (TailCallIndirect _ _ _)
         (Switch _ _ _ _ _) (TotalEnumSwitch _ _ _ _ _))
      none]
    [(VectorBinOp payload) payload.dst]
    [(VectorUnOp payload) payload.dst]
    [(VectorPrefix payload) payload.dst]
    [(VectorCompare payload) payload.dst]
    [(Select payload) payload.dst]
    [(FloatMulAdd payload) payload.dst]
    [(PredicatedLoad payload) payload.dst]
    [(GatherLoad payload) payload.dst]
    [(VectorShuffle payload) payload.dst]
    [(VectorConvert payload) payload.dst]
    [(CallIndirect payload) payload.dst]
    [(CallIndirectC payload) payload.dst]
    [(SpmdCall payload)
      (match (& payload.result)
        [(Unit) none]
        [(Value dst _ _) dst])]))

;: The var `instr` defines, or -1. Var ids are nonnegative.
(define (compiler-ir-instr-dst [instr : (& instr CompilerIrInstr)]) : i64
  (compiler-ir-instr-dst-or instr -1))

;: The value type the instruction states for its destination: the type field
;: of a scalar result (a Cast's target, a comparison's `bool`, an SPMD call's
;: result type, a lanes-0 Select's type). `No` for instructions without a
;: destination and for destinations that are addresses (AddrOf, Lend, Gep),
;: lane vectors or masks, or untyped machine results (Entry*, CpuId, Xgetbv,
;: Syscall).
(define (compiler-ir-instr-dst-type-borrowed [instr : (& CompilerIrInstr)]) : ast.AstMaybeType
  (match instr
    [(or (Mov _ _ ty) (Load _ _ ty) (UnOp _ _ _ ty) (Phi _ _ ty) (Pack _ _ ty)
         (Word _ _ _ ty))
      (Some ty)]
    [(or (Cast _ _ _ ty) (Bitcast _ _ _ ty) (VectorReduce _ _ _ _ ty)
         (Call _ _ _ ty))
      (Some (ir-type-unpack ty))]
    [(CallIndirect payload) (Some (deref (& payload.ty)))]
    [(CallIndirectC payload) (Some (compiler-ir-c-call-result payload))]
    [(BinOp _ op _ _ ty)
      (Some (compiler-ir-binop-result-type (& op) (ir-type-unpack ty)))]
    [(MaskReduce _ _ _ _) (Some (Bool))]
    [(Select payload)
      (if (= payload.lanes 0)
        (Some (deref (& payload.ty)))
        (No))]
    [(FloatMulAdd payload) (Some (deref (& payload.ty)))]
    [(SpmdCall payload)
      (match (& payload.result)
        [(Unit) (No)]
        [(Value _ _ ty) (Some ty)])]
    [(or (AddrOf _ _ _ _) (Lend _ _ _) (Gep _ _ _ _) (StoreOwned _ _ _)
         (StorePtr _ _ _) (CopyBytes _ _ _) (BoundsCheck _ _ _) (LaneId _ _ _)
         (Splat _ _ _ _) (VectorBinOp _) (VectorUnOp _) (VectorPrefix _)
         (VectorCompare _) (MaskBinOp _ _ _ _ _) (MaskNot _ _ _)
         (VectorLoad _ _ _ _ _) (VectorStore _) (PredicatedStore _)
         (PredicatedLoad _) (GatherLoad _) (VectorShuffle _) (VectorConvert _)
         (TailMask _ _ _ _) (EntryArgc _) (EntryArgv _) (EntryEnvp _)
         (CpuId _ _ _ _) (Xgetbv _ _) (Syscall _ _) (CallCAbiStoreResult _)
         (CallIndirectCAbiStoreResult _) (TailCall _ _ _) (Store _ _ _) (Jump _)
         (Branch _ _ _) (TotalEnumBranch _ _ _) (Return _)
         (TailCallIndirect _ _ _) (Switch _ _ _ _ _)
         (TotalEnumSwitch _ _ _ _ _))
      (No)]))

(define (compiler-ir-instr-dst-type [instr : CompilerIrInstr]) : ast.AstMaybeType
  (compiler-ir-instr-dst-type-borrowed (& instr)))

;; phi-inputs-map with an optional operand role passed to the value mapper
;; before the value (`_` passes none).
(defmacro (compiler-ir-phi-inputs-rebuild
  [inputs : Expr]
  [value-mapper : Expr]
  [value-role : Expr]
  [label-mapper : Expr]
  [contexts : Expr ...]) : CompilerIrPhiInputSeq
  (let
    [keep-values? : bool
      (match value-mapper
        [(Expr.Var name)
          (match name
            ["_" true]
            [_ false])]
        [_ false])]
    [keep-labels? : bool
      (match label-mapper
        [(Expr.Var name)
          (match name
            ["_" true]
            [_ false])]
        [_ false])]
    [no-role? : bool
      (match value-role
        [(Expr.Var name)
          (match name
            ["_" true]
            [_ false])]
        [_ false])]
    [value-out : Expr
      (if keep-values?
        'input.value
        (if no-role?
          `(,value-mapper ,@contexts input.value)
          `(,value-mapper ,@contexts ,value-role input.value)))]
    [label-out : Expr
      (if keep-labels?
        'input.label
        `(,label-mapper ,@contexts input.label))]
    (if (if keep-values?
      keep-labels?
      false)
      inputs
      `(let
        [phi-inputs ,inputs]
        [phi-slots phi-inputs.slots]
        [phi-start : i64 (cast phi-inputs.start : i64)]
        [phi-len : i64 (cast phi-inputs.len : i64)]
        [phi-out (compiler-ir-phi-input-storage phi-len)]
        [phi-index : i64 0]
        (while (< phi-index phi-len)
          (let
            [input
              (unsafe
                (ptr-read
                  (ptr-offset
                    (__tl_array-data phi-slots)
                    (+ phi-start phi-index))))]
            (set!
              (array-ref phi-out phi-index)
              (compiler-ir-phi-input-of ,value-out ,label-out))
            (set! phi-index (+ phi-index 1))))
        (compiler-ir-phi-input-seq-of phi-out 0 phi-len)))))

;; Switch case target labels in case order: (visitor ctx... label).
(defmacro (compiler-ir-switch-cases-visit
  [cases : Expr]
  [visitor : Expr]
  [contexts : Expr ...]) : unit
  `(let
    [switch-cases ,cases]
    [case-data switch-cases.data]
    [case-index : i64 0]
    (while (< case-index switch-cases.len)
      (match (unsafe
        (ptr-read (ptr-offset case-data case-index)))
        [(compiler_ir_types.CompilerIrSwitchCase.Case _ case-label)
          (,visitor ,@contexts case-label)])
      (set! case-index (+ case-index 1)))))

;; A mapped use: `(mapper ctx... role value)` per value of the shape (`value`,
;; `maybe`, `values` or `args`); `_` keeps the operand as is.
(defmacro (compiler-ir-map-use
  [shape : Expr]
  [role : Expr]
  [operand : Expr]
  [mapper : Expr]
  [contexts : Expr ...]) : Expr
  (let
    [keep? : bool
      (match mapper
        [(Expr.Var name)
          (match name
            ["_" true]
            [_ false])]
        [_ false])]
    [shape-name : String
      (match shape
        [(Expr.Var name) name]
        [_ (comptime-error "compiler-ir-map-use: shape must be a bare name")])]
    (if keep?
      operand
      (match shape-name
        ["value" `(,mapper ,@contexts ,role ,operand)]
        ["maybe"
          `(match ,operand
            [(compiler_ir_types.CompilerIrMaybeValue.No)
              (compiler_ir_types.CompilerIrMaybeValue.No)]
            [(compiler_ir_types.CompilerIrMaybeValue.Some use-value)
              (compiler_ir_types.CompilerIrMaybeValue.Some
                (,mapper ,@contexts ,role use-value))])]
        ["values"
          `(compiler-ir-value-seq-map ,operand ,mapper ,@contexts ,role)]
        ["args" `(compiler-ir-call-args-map ,operand ,mapper ,@contexts ,role)]
        [_ 'compiler-ir-unknown-operand-shape]))))

;; A mapped def, type or label: `(mapper ctx... operand)`; `_` keeps it.
(defmacro (compiler-ir-map-field
  [operand : Expr]
  [mapper : Expr]
  [contexts : Expr ...]) : Expr
  (match mapper
    [(Expr.Var name)
      (match name
        ["_" operand]
        [_ `(,mapper ,@contexts ,operand)])]
    [_ `(,mapper ,@contexts ,operand)]))

;; A mapped `CompilerIrType` field: `_` keeps the packed value untouched.
(defmacro (compiler-ir-map-ir-type
  [operand : Expr]
  [mapper : Expr]
  [contexts : Expr ...]) : Expr
  (match mapper
    [(Expr.Var name)
      (match name
        ["_" operand]
        [_ `(ir-type-pack (,mapper ,@contexts (ir-type-unpack ,operand)))])]
    [_ `(ir-type-pack (,mapper ,@contexts (ir-type-unpack ,operand)))]))

;; An absent trap label (`compiler-ir-label-none`) stays absent.
(defmacro (compiler-ir-map-trap-label
  [label : Expr]
  [mapper : Expr]
  [contexts : Expr ...]) : i64
  (match mapper
    [(Expr.Var name)
      (match name
        ["_" label]
        [_
          `(let
            [trap-label : i64 ,label]
            (if (= trap-label (compiler-ir-label-none))
              trap-label
              (,mapper ,@contexts trap-label)))])]
    [_
      `(let
        [trap-label : i64 ,label]
        (if (= trap-label (compiler-ir-label-none))
          trap-label
          (,mapper ,@contexts trap-label)))]))

(defmacro (compiler-ir-map-spmd-args
  [args : Expr]
  [use-mapper : Expr]
  [type-mapper : Expr]
  [contexts : Expr ...]) : CompilerIrSpmdCallArgSeq
  (let
    [keep-uses? : bool
      (match use-mapper
        [(Expr.Var name)
          (match name
            ["_" true]
            [_ false])]
        [_ false])]
    [keep-types? : bool
      (match type-mapper
        [(Expr.Var name)
          (match name
            ["_" true]
            [_ false])]
        [_ false])]
    [value-out : Expr
      (if keep-uses?
        'arg-value
        `(,use-mapper
          ,@contexts
          (compiler-ir-spmd-value-class-role arg-class)
          arg-value))]
    [type-out : Expr
      (if keep-types?
        'arg-ty
        `(,type-mapper ,@contexts arg-ty))]
    (if (if keep-uses?
      keep-types?
      false)
      args
      `(let
        [spmd-args ,args]
        [spmd-slots spmd-args.slots]
        [spmd-out (compiler-ir-spmd-call-arg-storage spmd-args.len)]
        [spmd-index : i64 0]
        (while (< spmd-index spmd-args.len)
          (match (unsafe
            (ptr-read (ptr-offset (__tl_array-data spmd-slots) spmd-index)))
            [(compiler_ir_types.CompilerIrSpmdCallArg.Arg
                arg-class
                arg-value
                arg-ty)
              (set!
                (array-ref spmd-out spmd-index)
                (compiler_ir_types.CompilerIrSpmdCallArg.Arg
                  arg-class
                  ,value-out
                  ,type-out))])
          (set! spmd-index (+ spmd-index 1)))
        (compiler-ir-spmd-call-arg-seq-of spmd-out spmd-args.len)))))

(defmacro (compiler-ir-map-spmd-result
  [result : Expr]
  [def-mapper : Expr]
  [type-mapper : Expr]
  [contexts : Expr ...]) : CompilerIrSpmdCallResult
  `(match ,result
    [(compiler_ir_types.CompilerIrSpmdCallResult.Unit)
      (compiler-ir-spmd-call-result-unit)]
    [(compiler_ir_types.CompilerIrSpmdCallResult.Value
        result-dst
        class
        result-ty)
      (compiler_ir_types.CompilerIrSpmdCallResult.Value
        (compiler-ir-map-field result-dst ,def-mapper ,@contexts)
        class
        (compiler-ir-map-field result-ty ,type-mapper ,@contexts))]))

(defmacro (compiler-ir-map-switch-cases
  [cases : Expr]
  [label-mapper : Expr]
  [contexts : Expr ...]) : CompilerIrSwitchCaseSeq
  (match label-mapper
    [(Expr.Var name)
      (match name
        ["_" cases]
        [_ `(compiler-ir-switch-cases-relabel ,cases ,label-mapper ,@contexts)])]
    [_ `(compiler-ir-switch-cases-relabel ,cases ,label-mapper ,@contexts)]))

(defmacro (compiler-ir-switch-cases-relabel
  [cases : Expr]
  [label-mapper : Expr]
  [contexts : Expr ...]) : CompilerIrSwitchCaseSeq
  `(let
    [switch-cases ,cases]
    [case-data switch-cases.data]
    [case-count : i64 switch-cases.len]
    [case-out (compiler-ir-switch-case-storage case-count)]
    [case-index : i64 0]
    (while (< case-index case-count)
      (match (unsafe
        (ptr-read (ptr-offset case-data case-index)))
        [(compiler_ir_types.CompilerIrSwitchCase.Case tag case-label)
          (set!
            (array-ref case-out case-index)
            (compiler_ir_types.CompilerIrSwitchCase.Case
              tag
              (,label-mapper ,@contexts case-label)))])
      (set! case-index (+ case-index 1)))
    (compiler-ir-switch-case-seq-of case-out case-count)))

(defmacro (compiler-ir-map-c-abi-slots
  [slots : Expr]
  [type-mapper : Expr]
  [contexts : Expr ...]) : CompilerIrCAbiReturnSlotSeq
  (match type-mapper
    [(Expr.Var name)
      (match name
        ["_" slots]
        [_ `(compiler-ir-c-abi-slots-retype ,slots ,type-mapper ,@contexts)])]
    [_ `(compiler-ir-c-abi-slots-retype ,slots ,type-mapper ,@contexts)]))

(defmacro (compiler-ir-c-abi-slots-retype
  [slots : Expr]
  [type-mapper : Expr]
  [contexts : Expr ...]) : CompilerIrCAbiReturnSlotSeq
  `(let
    [return-slots ,slots]
    [slot-items return-slots.slots]
    [slot-out (compiler-ir-c-abi-return-slot-storage return-slots.len)]
    [slot-index : i64 0]
    (while (< slot-index return-slots.len)
      (match (unsafe
        (ptr-read (ptr-offset (__tl_array-data slot-items) slot-index)))
        [(compiler_ir_types.CompilerIrCAbiReturnSlot.Slot slot-ty offset)
          (set!
            (array-ref slot-out slot-index)
            (compiler_ir_types.CompilerIrCAbiReturnSlot.Slot
              (,type-mapper ,@contexts slot-ty)
              offset))])
      (set! slot-index (+ slot-index 1)))
    (compiler-ir-c-abi-return-slot-seq-of slot-out return-slots.len)))

;: Rebuild `instr` with each use, def, type and label passed through its
;: mapper; slots and fixed fields are copied. A mapper given as `_` is the
;: identity and generates no call; the containers that kind owns (call
;: arguments, Pack words, SPMD arguments, phi inputs, switch cases, C-ABI
;: return slots) are then shared with `instr` rather than copied, so a deep
;: clone that must own fresh storage passes a real identity mapper. The SPMD
;: origin descriptor is copied with `clone` and its types are not mapped: a
;: pass that must re-home them matches SpmdCall first.
(defmacro (compiler-ir-instr-map
  [instr : Expr]
  [use-mapper : Expr]
  [def-mapper : Expr]
  [type-mapper : Expr]
  [label-mapper : Expr]
  [contexts : Expr ...]) : CompilerIrInstr
  (let
    [use-tail : ExprList
      (match `(begin
        ,use-mapper
        ,@contexts)
        [(Expr.Begin items) items]
        [_ (expr-list-empty)])]
    [def-tail : ExprList
      (match `(begin
        ,def-mapper
        ,@contexts)
        [(Expr.Begin items) items]
        [_ (expr-list-empty)])]
    [type-tail : ExprList
      (match `(begin
        ,type-mapper
        ,@contexts)
        [(Expr.Begin items) items]
        [_ (expr-list-empty)])]
    [label-tail : ExprList
      (match `(begin
        ,label-mapper
        ,@contexts)
        [(Expr.Begin items) items]
        [_ (expr-list-empty)])]
    [scalar : Expr '(compiler-ir-role-scalar)]
    [address : Expr '(compiler-ir-role-address)]
    [vector : Expr '(compiler-ir-role-vector)]
    [mask : Expr '(compiler-ir-role-mask)]
    [call-arg : Expr '(compiler-ir-role-call-arg)]
    [condition : Expr '(compiler-ir-role-condition)]
    [phi-input : Expr '(compiler-ir-role-phi-input)]
    `(match ,instr
      [(compiler_ir_types.CompilerIrInstr.Mov dst src ty)
        (compiler_ir_types.CompilerIrInstr.Mov
          (compiler-ir-map-field dst ,@def-tail)
          (compiler-ir-map-use value ,scalar src ,@use-tail)
          (compiler-ir-map-field ty ,@type-tail))]
      [(compiler_ir_types.CompilerIrInstr.AddrOf dst src _storage-words ty)
        (compiler_ir_types.CompilerIrInstr.AddrOf
          (compiler-ir-map-field dst ,@def-tail)
          src
          _storage-words
          (compiler-ir-map-field ty ,@type-tail))]
      [(compiler_ir_types.CompilerIrInstr.Lend dst src ty)
        (compiler_ir_types.CompilerIrInstr.Lend
          (compiler-ir-map-field dst ,@def-tail)
          (compiler-ir-map-use value ,scalar src ,@use-tail)
          (compiler-ir-map-field ty ,@type-tail))]
      [(compiler_ir_types.CompilerIrInstr.Gep dst base offset ty)
        (compiler_ir_types.CompilerIrInstr.Gep
          (compiler-ir-map-field dst ,@def-tail)
          (compiler-ir-map-use value ,address base ,@use-tail)
          (compiler-ir-map-use value ,scalar offset ,@use-tail)
          (compiler-ir-map-ir-type ty ,@type-tail))]
      [(compiler_ir_types.CompilerIrInstr.Load dst src ty)
        (compiler_ir_types.CompilerIrInstr.Load
          (compiler-ir-map-field dst ,@def-tail)
          (compiler-ir-map-use value ,address src ,@use-tail)
          (compiler-ir-map-field ty ,@type-tail))]
      [(compiler_ir_types.CompilerIrInstr.StoreOwned ptr value ty)
        (compiler_ir_types.CompilerIrInstr.StoreOwned
          (compiler-ir-map-use value ,address ptr ,@use-tail)
          (compiler-ir-map-use value ,scalar value ,@use-tail)
          (compiler-ir-map-field ty ,@type-tail))]
      [(compiler_ir_types.CompilerIrInstr.StorePtr ptr value ty)
        (compiler_ir_types.CompilerIrInstr.StorePtr
          (compiler-ir-map-use value ,address ptr ,@use-tail)
          (compiler-ir-map-use value ,scalar value ,@use-tail)
          (compiler-ir-map-field ty ,@type-tail))]
      [(compiler_ir_types.CompilerIrInstr.CopyBytes ptr src size)
        (compiler_ir_types.CompilerIrInstr.CopyBytes
          (compiler-ir-map-use value ,address ptr ,@use-tail)
          (compiler-ir-map-use value ,address src ,@use-tail)
          size)]
      [(compiler_ir_types.CompilerIrInstr.BoundsCheck index length ok-label)
        (compiler_ir_types.CompilerIrInstr.BoundsCheck
          (compiler-ir-map-use value ,scalar index ,@use-tail)
          (compiler-ir-map-use value ,scalar length ,@use-tail)
          (compiler-ir-map-field ok-label ,@label-tail))]
      [(compiler_ir_types.CompilerIrInstr.Cast dst src from-ty to-ty)
        (compiler_ir_types.CompilerIrInstr.Cast
          (compiler-ir-map-field dst ,@def-tail)
          (compiler-ir-map-use value ,scalar src ,@use-tail)
          (compiler-ir-map-ir-type from-ty ,@type-tail)
          (compiler-ir-map-ir-type to-ty ,@type-tail))]
      [(compiler_ir_types.CompilerIrInstr.Bitcast dst src from-ty to-ty)
        (compiler_ir_types.CompilerIrInstr.Bitcast
          (compiler-ir-map-field dst ,@def-tail)
          (compiler-ir-map-use value ,scalar src ,@use-tail)
          (compiler-ir-map-ir-type from-ty ,@type-tail)
          (compiler-ir-map-ir-type to-ty ,@type-tail))]
      [(compiler_ir_types.CompilerIrInstr.BinOp dst op lhs rhs ty)
        (compiler_ir_types.CompilerIrInstr.BinOp
          (compiler-ir-map-field dst ,@def-tail)
          op
          (compiler-ir-map-use value ,scalar lhs ,@use-tail)
          (compiler-ir-map-use value ,scalar rhs ,@use-tail)
          (compiler-ir-map-ir-type ty ,@type-tail))]
      [(compiler_ir_types.CompilerIrInstr.UnOp dst op src ty)
        (compiler_ir_types.CompilerIrInstr.UnOp
          (compiler-ir-map-field dst ,@def-tail)
          op
          (compiler-ir-map-use value ,scalar src ,@use-tail)
          (compiler-ir-map-field ty ,@type-tail))]
      [(compiler_ir_types.CompilerIrInstr.LaneId dst lanes ty)
        (compiler_ir_types.CompilerIrInstr.LaneId
          (compiler-ir-map-field dst ,@def-tail)
          lanes
          (compiler-ir-map-field ty ,@type-tail))]
      [(compiler_ir_types.CompilerIrInstr.Splat dst value lanes ty)
        (compiler_ir_types.CompilerIrInstr.Splat
          (compiler-ir-map-field dst ,@def-tail)
          (compiler-ir-map-use value ,scalar value ,@use-tail)
          lanes
          (compiler-ir-map-field ty ,@type-tail))]
      [(compiler_ir_types.CompilerIrInstr.VectorBinOp
          (box (fields dst op lhs rhs lanes ty)))
        (ir-instr-vector-bin-op
          (compiler-ir-map-field dst ,@def-tail)
          op
          (compiler-ir-map-use value ,vector lhs ,@use-tail)
          (compiler-ir-map-use value ,vector rhs ,@use-tail)
          lanes
          (compiler-ir-map-field ty ,@type-tail))]
      [(compiler_ir_types.CompilerIrInstr.VectorUnOp
          (box (fields dst op src mask lanes ty)))
        (ir-instr-vector-un-op-masked
          (compiler-ir-map-field dst ,@def-tail)
          (clone-compiler-ir-un-op (& op))
          (compiler-ir-map-use value ,vector src ,@use-tail)
          (compiler-ir-map-use maybe ,mask mask ,@use-tail)
          lanes
          (compiler-ir-map-field ty ,@type-tail))]
      [(compiler_ir_types.CompilerIrInstr.VectorPrefix
          (box (fields dst op src carry lanes ty)))
        (ir-instr-vector-prefix
          (compiler-ir-map-field dst ,@def-tail)
          op
          (compiler-ir-map-use value ,vector src ,@use-tail)
          (compiler-ir-map-use value ,scalar carry ,@use-tail)
          lanes
          (compiler-ir-map-field ty ,@type-tail))]
      [(compiler_ir_types.CompilerIrInstr.VectorReduce dst op src lanes ty)
        (compiler_ir_types.CompilerIrInstr.VectorReduce
          (compiler-ir-map-field dst ,@def-tail)
          op
          (compiler-ir-map-use value ,vector src ,@use-tail)
          lanes
          (compiler-ir-map-ir-type ty ,@type-tail))]
      [(compiler_ir_types.CompilerIrInstr.VectorCompare
          (box (fields dst op lhs rhs lanes ty)))
        (ir-instr-vector-compare
          (compiler-ir-map-field dst ,@def-tail)
          op
          (compiler-ir-map-use value ,vector lhs ,@use-tail)
          (compiler-ir-map-use value ,vector rhs ,@use-tail)
          lanes
          (compiler-ir-map-field ty ,@type-tail))]
      [(compiler_ir_types.CompilerIrInstr.MaskBinOp dst op lhs rhs lanes)
        (compiler_ir_types.CompilerIrInstr.MaskBinOp
          (compiler-ir-map-field dst ,@def-tail)
          op
          (compiler-ir-map-use value ,mask lhs ,@use-tail)
          (compiler-ir-map-use value ,mask rhs ,@use-tail)
          lanes)]
      [(compiler_ir_types.CompilerIrInstr.MaskNot dst src lanes)
        (compiler_ir_types.CompilerIrInstr.MaskNot
          (compiler-ir-map-field dst ,@def-tail)
          (compiler-ir-map-use value ,mask src ,@use-tail)
          lanes)]
      [(compiler_ir_types.CompilerIrInstr.MaskReduce dst op src lanes)
        (compiler_ir_types.CompilerIrInstr.MaskReduce
          (compiler-ir-map-field dst ,@def-tail)
          op
          (compiler-ir-map-use value ,mask src ,@use-tail)
          lanes)]
      [(compiler_ir_types.CompilerIrInstr.Select
          (box (fields dst mask on-true on-false lanes ty)))
        (ir-instr-select
          (compiler-ir-map-field dst ,@def-tail)
          (compiler-ir-map-use value ,mask mask ,@use-tail)
          (compiler-ir-map-use value ,vector on-true ,@use-tail)
          (compiler-ir-map-use value ,vector on-false ,@use-tail)
          lanes
          (compiler-ir-map-field ty ,@type-tail))]
      [(compiler_ir_types.CompilerIrInstr.FloatMulAdd
          (box (fields dst a b c ty)))
        (ir-instr-float-mul-add
          (compiler-ir-map-field dst ,@def-tail)
          (compiler-ir-map-use value ,scalar a ,@use-tail)
          (compiler-ir-map-use value ,scalar b ,@use-tail)
          (compiler-ir-map-use value ,scalar c ,@use-tail)
          (compiler-ir-map-field ty ,@type-tail))]
      [(compiler_ir_types.CompilerIrInstr.VectorLoad dst base index lanes ty)
        (compiler_ir_types.CompilerIrInstr.VectorLoad
          (compiler-ir-map-field dst ,@def-tail)
          (compiler-ir-map-use value ,address base ,@use-tail)
          (compiler-ir-map-use value ,scalar index ,@use-tail)
          lanes
          (compiler-ir-map-ir-type ty ,@type-tail))]
      [(compiler_ir_types.CompilerIrInstr.VectorStore
          (box (fields base index value lanes ty)))
        (ir-instr-vector-store
          (compiler-ir-map-use value ,address base ,@use-tail)
          (compiler-ir-map-use value ,scalar index ,@use-tail)
          (compiler-ir-map-use value ,vector value ,@use-tail)
          lanes
          (compiler-ir-map-field ty ,@type-tail))]
      [(compiler_ir_types.CompilerIrInstr.PredicatedStore
          (box (fields base index value mask lanes ty)))
        (ir-instr-predicated-store
          (compiler-ir-map-use value ,address base ,@use-tail)
          (compiler-ir-map-use value ,scalar index ,@use-tail)
          (compiler-ir-map-use value ,vector value ,@use-tail)
          (compiler-ir-map-use value ,mask mask ,@use-tail)
          lanes
          (compiler-ir-map-field ty ,@type-tail))]
      [(compiler_ir_types.CompilerIrInstr.PredicatedLoad
          (box (fields dst base index mask lanes ty)))
        (ir-instr-predicated-load
          (compiler-ir-map-field dst ,@def-tail)
          (compiler-ir-map-use value ,address base ,@use-tail)
          (compiler-ir-map-use value ,scalar index ,@use-tail)
          (compiler-ir-map-use value ,mask mask ,@use-tail)
          lanes
          (compiler-ir-map-field ty ,@type-tail))]
      [(compiler_ir_types.CompilerIrInstr.GatherLoad
          (box (fields dst base into index lane lanes ty)))
        (ir-instr-gather-load
          (compiler-ir-map-field dst ,@def-tail)
          (compiler-ir-map-use value ,address base ,@use-tail)
          (compiler-ir-map-use value ,vector into ,@use-tail)
          (compiler-ir-map-use value ,scalar index ,@use-tail)
          lane
          lanes
          (compiler-ir-map-field ty ,@type-tail))]
      [(compiler_ir_types.CompilerIrInstr.VectorShuffle
          (box
            (fields dst source selector-low selector-high active-lanes lanes ty)))
        (ir-instr-vector-shuffle
          (compiler-ir-map-field dst ,@def-tail)
          (compiler-ir-map-use value ,vector source ,@use-tail)
          (compiler-ir-map-use value ,vector selector-low ,@use-tail)
          (compiler-ir-map-use maybe ,vector selector-high ,@use-tail)
          (compiler-ir-map-use value ,scalar active-lanes ,@use-tail)
          lanes
          (compiler-ir-map-field ty ,@type-tail))]
      [(compiler_ir_types.CompilerIrInstr.VectorConvert
          (box (fields dst low high half lanes from to)))
        (ir-instr-vector-convert
          (compiler-ir-map-field dst ,@def-tail)
          (compiler-ir-map-use value ,vector low ,@use-tail)
          (compiler-ir-map-use maybe ,vector high ,@use-tail)
          half
          lanes
          (compiler-ir-map-field from ,@type-tail)
          (compiler-ir-map-field to ,@type-tail))]
      [(compiler_ir_types.CompilerIrInstr.TailMask dst index len lanes)
        (compiler_ir_types.CompilerIrInstr.TailMask
          (compiler-ir-map-field dst ,@def-tail)
          (compiler-ir-map-use value ,scalar index ,@use-tail)
          (compiler-ir-map-use value ,scalar len ,@use-tail)
          lanes)]
      [(compiler_ir_types.CompilerIrInstr.EntryArgc dst)
        (compiler_ir_types.CompilerIrInstr.EntryArgc
          (compiler-ir-map-field dst ,@def-tail))]
      [(compiler_ir_types.CompilerIrInstr.EntryArgv dst)
        (compiler_ir_types.CompilerIrInstr.EntryArgv
          (compiler-ir-map-field dst ,@def-tail))]
      [(compiler_ir_types.CompilerIrInstr.EntryEnvp dst)
        (compiler_ir_types.CompilerIrInstr.EntryEnvp
          (compiler-ir-map-field dst ,@def-tail))]
      [(compiler_ir_types.CompilerIrInstr.CpuId dst leaf subleaf reg-index)
        (compiler_ir_types.CompilerIrInstr.CpuId
          (compiler-ir-map-field dst ,@def-tail)
          (compiler-ir-map-use value ,scalar leaf ,@use-tail)
          (compiler-ir-map-use value ,scalar subleaf ,@use-tail)
          reg-index)]
      [(compiler_ir_types.CompilerIrInstr.Xgetbv dst index)
        (compiler_ir_types.CompilerIrInstr.Xgetbv
          (compiler-ir-map-field dst ,@def-tail)
          (compiler-ir-map-use value ,scalar index ,@use-tail))]
      [(compiler_ir_types.CompilerIrInstr.Syscall dst args)
        (compiler_ir_types.CompilerIrInstr.Syscall
          (compiler-ir-map-field dst ,@def-tail)
          (compiler-ir-map-use args ,call-arg args ,@use-tail))]
      [(compiler_ir_types.CompilerIrInstr.Call dst name args ty)
        (compiler_ir_types.CompilerIrInstr.Call
          (compiler-ir-map-field dst ,@def-tail)
          name
          (compiler-ir-map-use args ,call-arg args ,@use-tail)
          (compiler-ir-map-ir-type ty ,@type-tail))]
      [(compiler_ir_types.CompilerIrInstr.CallIndirect
          (box (fields dst callee args ty signature)))
        (ir-instr-call-indirect
          (compiler-ir-map-field dst ,@def-tail)
          (compiler-ir-map-use value ,address callee ,@use-tail)
          (compiler-ir-map-use args ,call-arg args ,@use-tail)
          (compiler-ir-map-field ty ,@type-tail)
          (compiler-ir-map-field signature ,@type-tail))]
      [(compiler_ir_types.CompilerIrInstr.CallIndirectC
          (box (fields dst callee args signature)))
        (ir-instr-call-indirect-c
          (compiler-ir-map-field dst ,@def-tail)
          (compiler-ir-map-use value ,address callee ,@use-tail)
          (compiler-ir-map-use args ,call-arg args ,@use-tail)
          (compiler-ir-map-ir-type signature ,@type-tail))]
      [(compiler_ir_types.CompilerIrInstr.CallCAbiStoreResult
          (box (fields base name args slots)))
        (ir-instr-call-cabi-store-result
          (compiler-ir-map-use value ,address base ,@use-tail)
          name
          (compiler-ir-map-use args ,call-arg args ,@use-tail)
          (compiler-ir-map-c-abi-slots slots ,@type-tail))]
      [(compiler_ir_types.CompilerIrInstr.CallIndirectCAbiStoreResult
          (box (fields base callee args slots signature)))
        (ir-instr-call-indirect-cabi-store-result
          (compiler-ir-map-use value ,address base ,@use-tail)
          (compiler-ir-map-use value ,address callee ,@use-tail)
          (compiler-ir-map-use args ,call-arg args ,@use-tail)
          (compiler-ir-map-c-abi-slots slots ,@type-tail)
          (compiler-ir-map-ir-type signature ,@type-tail))]
      [(compiler_ir_types.CompilerIrInstr.SpmdCall
          (box (fields callee backend lanes active-mask args result origin)))
        (ir-instr-spmd-call-with-origin
          callee
          backend
          lanes
          (compiler-ir-map-use value ,mask active-mask ,@use-tail)
          (compiler-ir-map-spmd-args args ,use-mapper ,type-mapper ,@contexts)
          (compiler-ir-map-spmd-result
            result
            ,def-mapper
            ,type-mapper
            ,@contexts)
          (clone-compiler-ir-spmd-call-origin (& origin)))]
      [(compiler_ir_types.CompilerIrInstr.TailCall name args ty)
        (compiler_ir_types.CompilerIrInstr.TailCall
          name
          (compiler-ir-map-use args ,call-arg args ,@use-tail)
          (compiler-ir-map-field ty ,@type-tail))]
      [(compiler_ir_types.CompilerIrInstr.Store name value ty)
        (compiler_ir_types.CompilerIrInstr.Store
          name
          (compiler-ir-map-use value ,scalar value ,@use-tail)
          (compiler-ir-map-field ty ,@type-tail))]
      [(compiler_ir_types.CompilerIrInstr.Jump label)
        (compiler_ir_types.CompilerIrInstr.Jump
          (compiler-ir-map-field label ,@label-tail))]
      [(compiler_ir_types.CompilerIrInstr.Branch cond true-label false-label)
        (compiler_ir_types.CompilerIrInstr.Branch
          (compiler-ir-map-use value ,condition cond ,@use-tail)
          (compiler-ir-map-field true-label ,@label-tail)
          (compiler-ir-map-field false-label ,@label-tail))]
      [(compiler_ir_types.CompilerIrInstr.TotalEnumBranch
          cond
          true-label
          false-label)
        (compiler_ir_types.CompilerIrInstr.TotalEnumBranch
          (compiler-ir-map-use value ,condition cond ,@use-tail)
          (compiler-ir-map-field true-label ,@label-tail)
          (compiler-ir-map-field false-label ,@label-tail))]
      [(compiler_ir_types.CompilerIrInstr.Return value)
        (compiler_ir_types.CompilerIrInstr.Return
          (compiler-ir-map-use maybe ,scalar value ,@use-tail))]
      [(compiler_ir_types.CompilerIrInstr.Phi dst inputs ty)
        (compiler_ir_types.CompilerIrInstr.Phi
          (compiler-ir-map-field dst ,@def-tail)
          (compiler-ir-phi-inputs-rebuild
            inputs
            ,use-mapper
            ,phi-input
            ,label-mapper
            ,@contexts)
          (compiler-ir-map-field ty ,@type-tail))]
      [(compiler_ir_types.CompilerIrInstr.Pack dst words ty)
        (compiler_ir_types.CompilerIrInstr.Pack
          (compiler-ir-map-field dst ,@def-tail)
          (compiler-ir-map-use values ,scalar words ,@use-tail)
          (compiler-ir-map-field ty ,@type-tail))]
      [(compiler_ir_types.CompilerIrInstr.Word dst src index ty)
        (compiler_ir_types.CompilerIrInstr.Word
          (compiler-ir-map-field dst ,@def-tail)
          (compiler-ir-map-use value ,scalar src ,@use-tail)
          index
          (compiler-ir-map-field ty ,@type-tail))]
      [(compiler_ir_types.CompilerIrInstr.TailCallIndirect callee args ty)
        (compiler_ir_types.CompilerIrInstr.TailCallIndirect
          (compiler-ir-map-use value ,address callee ,@use-tail)
          (compiler-ir-map-use args ,call-arg args ,@use-tail)
          (compiler-ir-map-ir-type ty ,@type-tail))]
      [(compiler_ir_types.CompilerIrInstr.Switch
          index
          base
          cases
          default-label
          ty)
        (compiler_ir_types.CompilerIrInstr.Switch
          (compiler-ir-map-use value ,condition index ,@use-tail)
          base
          (compiler-ir-map-switch-cases cases ,@label-tail)
          (compiler-ir-map-field default-label ,@label-tail)
          (compiler-ir-map-ir-type ty ,@type-tail))]
      [(compiler_ir_types.CompilerIrInstr.TotalEnumSwitch
          index
          base
          cases
          default-label
          trap-label)
        (compiler_ir_types.CompilerIrInstr.TotalEnumSwitch
          (compiler-ir-map-use value ,condition index ,@use-tail)
          base
          (compiler-ir-map-switch-cases cases ,@label-tail)
          (compiler-ir-map-field default-label ,@label-tail)
          (compiler-ir-map-trap-label trap-label ,@label-tail))])))

(define (compiler-ir-dst-replace [dst : i64] [_old : i64]) : i64
  dst)

;: `instr` with its destination var replaced; an instruction without one is
;: returned unchanged.
(define (compiler-ir-instr-with-dst [instr : CompilerIrInstr] [dst : i64]) : CompilerIrInstr
  (compiler-ir-instr-map instr _ compiler-ir-dst-replace _ _ dst))

;; --- Compiled-once use walks and rewrites -----------------------------------
;;
;; These helpers hold the single use walk over instructions and the expansion of
;; compiler-ir-instr-map that every pass shares, the way
;; ast-expr-child-ids-into! / ast-expr-with-child-ids-from hold the AstExpr
;; walk: a pass collects an instruction's uses into a buffer it owns and walks
;; the buffer instead of expanding a per-variant match of its own. The buffer is
;; the caller's scratch: one per walk, cleared per instruction, so a warm walk
;; allocates nothing (allocations live until their arena is reset, so a buffer
;; per instruction would grow the compile's peak). CompilerIrValue is
;; move-only, so a use is collected as plain data: its role and the var or
;; symbol it names. A constant use is never collected: no walk inspects one and
;; no rewrite replaces one.
(defenum CompilerIrUseKind
  (VarUse)
  (GlobalAddrUse)
  (FunctionUse)
  ;; A constant: never collected.
  (NoUse))

(defstruct CompilerIrUse
  (role CompilerIrOperandRole)
  (kind CompilerIrUseKind)
  (id i64))

(define (compiler-ir-use-fallback) : CompilerIrUse
  (CompilerIrUse (Scalar) (VarUse) -1))

(defstruct CompilerIrUseList
  (slots (__tl_dyn-array CompilerIrUse))
  (len i64))

(dense_list.compiler-dense-list-operations
  CompilerIrUse
  CompilerIrUseList
  compiler-ir-use-list
  caller-provided-fallback
  shared-zero-capacity
  compiler-ir-use-list-empty-storage)

;; Var ids or labels.
(defstruct CompilerIrIdList
  (slots (__tl_dyn-array i64))
  (len i64))

(dense_list.compiler-dense-list-operations
  i64
  CompilerIrIdList
  compiler-ir-id-list
  caller-provided-fallback
  shared-zero-capacity
  compiler-ir-id-list-empty-storage)

(defstruct CompilerIrMaybeValueList
  (slots (__tl_dyn-array CompilerIrMaybeValue))
  (len i64))

(dense_list.compiler-dense-list-operations
  CompilerIrMaybeValue
  CompilerIrMaybeValueList
  compiler-ir-maybe-value-list
  caller-provided-fallback
  shared-zero-capacity
  compiler-ir-maybe-value-list-empty-storage)

;; Outlined cold grow/initial-allocation path so `compiler-ir-id-push!` stays
;; a lean fast path without spilling registers or allocating stack frames.
(define (compiler-ir-id-push-slow!
  [ids : (&mut ids CompilerIrIdList)]
  [id : i64])
  (:cold) : unit
  (when (= (array-length ids.slots) 0) (set! ids.slots (__tl_make-array i64 4)))
  (compiler-ir-id-list-push ids id))

;; A list's first push takes four slots rather than the list default of one.
(define (compiler-ir-id-push! [ids : (&mut ids CompilerIrIdList)] [id : i64]) : unit
  (let
    [len : i64 ids.len]
    (if (< len (array-length ids.slots))
      (begin
        (set! (array-ref ids.slots len) id)
        (set! ids.len (+ len 1)))
      (compiler-ir-id-push-slow! ids id))))

;; Inline short-operand decoder for `CompilerIrValue`.
;; Expands as a safe 3-arm match (no `ptr-addr-of`, so no stack frame/spills,
;; and no inner jump table) with `Var` checked first via `test; jne` and zero
;; calls so `compiler-ir-instr-short-var-uses` stays a zero-frame leaf function.
(defmacro (compiler-ir-value-short-use-inline [value : Expr]) : Expr
  `(match ,value
    [(Var id)
      (if (< id 0)
        -2
        id)]
    [(or (GlobalAddr _) (Function _)) -2]
    [_ -1]))

(define (compiler-ir-value-push-var-id!
  [ids : (&mut ids CompilerIrIdList)]
  [value : (& value CompilerIrValue)]) : unit
  (match value
    [(Var id) (compiler-ir-id-push! ids id)]
    [_ unit]))

;; `(visit ctx... role value)` per call argument, in argument order.
(defmacro (compiler-ir-call-args-visit-uses
  [args : Expr]
  [visit : Expr]
  [contexts : Expr ...]) : unit
  `(match ,args
    [(Nil) unit]
    [(One value) (,visit ,@contexts (CallArg) value)]
    [(Two pair)
      (,visit ,@contexts (CallArg) (& pair.first))
      (,visit ,@contexts (CallArg) (& pair.second))]
    [(or (Array _) (Sret _))
      (match (compiler-ir-call-args-slice ,args)
        [(Some values)
          (let
            [count : i64 (array-length values)]
            [index : i64 0]
            (while (< index count)
              (,visit ,@contexts (CallArg) (& (array-ref values index)))
              (set! index (+ index 1))))]
        [(None) unit])]))

;; The operand order of every shape the short decoder does not take:
;; `(visit ctx... role value)` per operand and `(visit-args ctx... args)` for
;; the call arguments. No wildcard arm, so a new instruction does not compile
;; until it is listed here or with the short shapes.
(defmacro (compiler-ir-instr-visit-complex-uses
  [instr : Expr]
  [visit : Expr]
  [visit-args : Expr]
  [contexts : Expr ...]) : unit
  `(match ,instr
    [(or (Call _ _ args _) (TailCall _ args _) (Syscall _ args))
      (,visit-args ,@contexts args)]
    [(Phi _ inputs _)
      (let
        [count : i64 (compiler-ir-phi-input-seq-count inputs)]
        [index : i64 0]
        (while (< index count)
          (let
            [inp (compiler-ir-phi-input-seq-borrow inputs index)]
            (,visit ,@contexts (PhiInput) (& inp.value)))
          (set! index (+ index 1))))]
    [(Return maybe)
      (match maybe
        [(Some value) (,visit ,@contexts (Scalar) value)]
        [(No) unit])]
    [(Pack _ words _)
      (let
        [index : i64 0]
        (while (< index words.len)
          (,visit ,@contexts (Scalar) (& (array-ref words.slots index)))
          (set! index (+ index 1))))]
    [(TailCallIndirect callee args _)
      (,visit ,@contexts (Address) callee)
      (,visit-args ,@contexts args)]
    [(CallIndirect payload)
      (,visit ,@contexts (Address) (& payload.callee))
      (,visit-args ,@contexts (& payload.args))]
    [(CallIndirectC payload)
      (,visit ,@contexts (Address) (& payload.callee))
      (,visit-args ,@contexts (& payload.args))]
    [(CallCAbiStoreResult payload)
      (,visit ,@contexts (Address) (& payload.base))
      (,visit-args ,@contexts (& payload.args))]
    [(CallIndirectCAbiStoreResult payload)
      (,visit ,@contexts (Address) (& payload.base))
      (,visit ,@contexts (Address) (& payload.callee))
      (,visit-args ,@contexts (& payload.args))]
    [(SpmdCall payload)
      (,visit ,@contexts (Mask) (& payload.active-mask))
      (let
        [index : i64 0]
        (while (< index payload.args.len)
          (match (& (array-ref payload.args.slots index))
            [(Arg class value _)
              (,visit
                ,@contexts
                (compiler-ir-spmd-value-class-role class)
                value)])
          (set! index (+ index 1))))]
    [(VectorBinOp payload)
      (,visit ,@contexts (Vector) (& payload.lhs))
      (,visit ,@contexts (Vector) (& payload.rhs))]
    [(VectorUnOp payload)
      (,visit ,@contexts (Vector) (& payload.src))
      (match (& payload.mask)
        [(Some mask) (,visit ,@contexts (Mask) mask)]
        [(No) unit])]
    [(VectorPrefix payload)
      (,visit ,@contexts (Vector) (& payload.src))
      (,visit ,@contexts (Scalar) (& payload.carry))]
    [(VectorCompare payload)
      (,visit ,@contexts (Vector) (& payload.lhs))
      (,visit ,@contexts (Vector) (& payload.rhs))]
    [(Select payload)
      (,visit ,@contexts (Mask) (& payload.mask))
      (,visit ,@contexts (Vector) (& payload.on-true))
      (,visit ,@contexts (Vector) (& payload.on-false))]
    [(FloatMulAdd payload)
      (,visit ,@contexts (Scalar) (& payload.a))
      (,visit ,@contexts (Scalar) (& payload.b))
      (,visit ,@contexts (Scalar) (& payload.c))]
    [(VectorStore payload)
      (,visit ,@contexts (Address) (& payload.base))
      (,visit ,@contexts (Scalar) (& payload.index))
      (,visit ,@contexts (Vector) (& payload.value))]
    [(PredicatedStore payload)
      (,visit ,@contexts (Address) (& payload.base))
      (,visit ,@contexts (Scalar) (& payload.index))
      (,visit ,@contexts (Vector) (& payload.value))
      (,visit ,@contexts (Mask) (& payload.mask))]
    [(PredicatedLoad payload)
      (,visit ,@contexts (Address) (& payload.base))
      (,visit ,@contexts (Scalar) (& payload.index))
      (,visit ,@contexts (Mask) (& payload.mask))]
    [(GatherLoad payload)
      (,visit ,@contexts (Address) (& payload.base))
      (,visit ,@contexts (Vector) (& payload.into))
      (,visit ,@contexts (Scalar) (& payload.index))]
    [(VectorShuffle payload)
      (,visit ,@contexts (Vector) (& payload.source))
      (,visit ,@contexts (Vector) (& payload.selector-low))
      (match (& payload.selector-high)
        [(Some value) (,visit ,@contexts (Vector) value)]
        [(No) unit])
      (,visit ,@contexts (Scalar) (& payload.active-lanes))]
    [(VectorConvert payload)
      (,visit ,@contexts (Vector) (& payload.low))
      (match (& payload.high)
        [(Some value) (,visit ,@contexts (Vector) value)]
        [(No) unit])]
    [(or (Jump _) (LaneId _ _ _) (AddrOf _ _ _ _) (EntryArgc _) (EntryArgv _)
         (EntryEnvp _) (Lend _ _ _) (Gep _ _ _ _) (StorePtr _ _ _)
         (StoreOwned _ _ _) (VectorLoad _ _ _ _ _) (BinOp _ _ _ _ _)
         (BoundsCheck _ _ _) (TailMask _ _ _ _) (CpuId _ _ _ _)
         (CopyBytes _ _ _) (MaskBinOp _ _ _ _ _) (Mov _ _ _) (Cast _ _ _ _)
         (UnOp _ _ _ _) (Word _ _ _ _) (Store _ _ _) (Bitcast _ _ _ _)
         (Splat _ _ _ _) (Xgetbv _ _) (Load _ _ _) (Branch _ _ _)
         (Switch _ _ _ _ _) (TotalEnumSwitch _ _ _ _ _) (TotalEnumBranch _ _ _)
         (VectorReduce _ _ _ _ _) (MaskNot _ _ _) (MaskReduce _ _ _ _))
      unit]))

;; The id projection of a visited operand: the role is dropped unevaluated.
(defmacro (compiler-ir-value-visit-var-id
  [ids : Expr]
  [_role : Expr]
  [value : Expr]) : unit
  `(compiler-ir-value-push-var-id! ,ids ,value))

(define (compiler-ir-call-args-push-var-ids!
  [ids : (&mut ids CompilerIrIdList)]
  [args : (& args CompilerIrCallArgs)]) : unit
  (compiler-ir-call-args-visit-uses args compiler-ir-value-visit-var-id ids))

;; Collect var ids for non-short instruction shapes directly through borrowed
;; references (no value copies, no shared-view bridge, and no giant stack frame
;; on the short-use fast path of `compiler-ir-instr-use-var-ids-into!`).
(define (compiler-ir-instr-complex-use-var-ids-into!
  [instr : (& instr CompilerIrInstr)]
  [out : (&mut out CompilerIrIdList)]) : unit
  (compiler-ir-instr-visit-complex-uses
    instr
    compiler-ir-value-visit-var-id
    compiler-ir-call-args-push-var-ids!
    out))

;: The var uses of an instruction with at most two operands, in operand order:
;: `first` then `second`, each a var id, or negative for an operand that is not
;: a var: -1 for a constant or an absent operand, -2 for a symbol.
;: `fits?` is false for every other shape (calls, phis, returns, packs, SIMD
;: payloads); compiler-ir-instr-use-var-ids-into! collects those. The hottest
;: walks read this first, so most instructions are counted without a buffer.
;; 16-byte register-returned struct (`second == -3` encodes `!fits?`).
(defstruct CompilerIrShortVarUses
  (first i64)
  (second i64))

;; Emit a borrowed short-operand pair, either as var ids or into the
;; caller's use list. An absent operand has no role and generates no work.
(defmacro (compiler-ir-short-use-pair
  [mode : Expr]
  [first-role : Expr]
  [first : Expr]
  [second-role : Expr]
  [second : Expr]
  [vars? : Expr]
  [out : Expr]) : Expr
  (let
    [has-first?
      (match first
        [(Expr.Var "_") false]
        [_ true])]
    [has-second?
      (match second
        [(Expr.Var "_") false]
        [_ true])]
    (match mode
      [(Expr.Var "ids")
        `(CompilerIrShortVarUses
          ,(if has-first?
            `(compiler-ir-value-short-use-inline ,first)
            '-1)
          ,(if has-second?
            `(compiler-ir-value-short-use-inline ,second)
            '-1))]
      [(Expr.Var "symbols")
        `(begin
          ,(if has-first?
            `(match ,first
              [(or (Var _) (I64 _)) unit]
              [_
                (compiler-ir-use-borrowed-push-non-var! ,out ,first-role ,first)])
            'unit)
          ,(if has-second?
            `(match ,second
              [(or (Var _) (I64 _)) unit]
              [_
                (compiler-ir-use-borrowed-push-non-var!
                  ,out
                  ,second-role
                  ,second)])
            'unit)
          true)]
      [_
        `(begin
          ,(if has-first?
            `(compiler-ir-use-borrowed-push! ,out ,vars? ,first-role ,first)
            'unit)
          ,(if has-second?
            `(compiler-ir-use-borrowed-push! ,out ,vars? ,second-role ,second)
            'unit)
          true)])))

;; AddrOf's storage var is not a use. Decode common scalar operands in
;; operand order from the borrowed instruction, including symbols and roles
;; when the caller needs those.
(defmacro (compiler-ir-instr-decode-short-uses
  [instr : Expr]
  [mode : Expr]
  [vars? : Expr]
  [out : Expr]
  [fallback : Expr]) : Expr
  `(match ,instr
    [(or (Jump _) (LaneId _ _ _) (AddrOf _ _ _ _) (EntryArgc _) (EntryArgv _)
         (EntryEnvp _))
      (compiler-ir-short-use-pair ,mode _ _ _ _ ,vars? ,out)]
    [(or (Gep _ a b _) (StorePtr a b _) (StoreOwned a b _)
         (VectorLoad _ a b _ _))
      (compiler-ir-short-use-pair
        ,mode
        (compiler-ir-role-address)
        a
        (compiler-ir-role-scalar)
        b
        ,vars?
        ,out)]
    [(or (BinOp _ _ a b _) (BoundsCheck a b _) (TailMask _ a b _)
         (CpuId _ a b _))
      (compiler-ir-short-use-pair
        ,mode
        (compiler-ir-role-scalar)
        a
        (compiler-ir-role-scalar)
        b
        ,vars?
        ,out)]
    [(CopyBytes a b _)
      (compiler-ir-short-use-pair
        ,mode
        (compiler-ir-role-address)
        a
        (compiler-ir-role-address)
        b
        ,vars?
        ,out)]
    [(MaskBinOp _ _ a b _)
      (compiler-ir-short-use-pair
        ,mode
        (compiler-ir-role-mask)
        a
        (compiler-ir-role-mask)
        b
        ,vars?
        ,out)]
    [(or (Mov _ src _) (Cast _ src _ _) (UnOp _ _ src _) (Word _ src _ _)
         (Store _ src _) (Bitcast _ src _ _) (Splat _ src _ _) (Xgetbv _ src)
         (Lend _ src _))
      (compiler-ir-short-use-pair
        ,mode
        (compiler-ir-role-scalar)
        src
        _
        _
        ,vars?
        ,out)]
    [(Load _ src _)
      (compiler-ir-short-use-pair
        ,mode
        (compiler-ir-role-address)
        src
        _
        _
        ,vars?
        ,out)]
    [(or (Branch src _ _) (Switch src _ _ _ _) (TotalEnumSwitch src _ _ _ _)
         (TotalEnumBranch src _ _))
      (compiler-ir-short-use-pair
        ,mode
        (compiler-ir-role-condition)
        src
        _
        _
        ,vars?
        ,out)]
    [(VectorReduce _ _ src _ _)
      (compiler-ir-short-use-pair
        ,mode
        (compiler-ir-role-vector)
        src
        _
        _
        ,vars?
        ,out)]
    [(or (MaskNot _ src _) (MaskReduce _ _ src _))
      (compiler-ir-short-use-pair
        ,mode
        (compiler-ir-role-mask)
        src
        _
        _
        ,vars?
        ,out)]
    [_ ,fallback]))

(define (compiler-ir-instr-short-var-uses [instr : (& instr CompilerIrInstr)]) : CompilerIrShortVarUses
  (compiler-ir-instr-decode-short-uses
    instr
    ids
    _
    _
    (CompilerIrShortVarUses -1 -3)))

;: Append the var ids `instr` uses to `out`, in operand order and with
;: repeats; AddrOf's storage var is not one.
(define (compiler-ir-instr-use-var-ids-into!
  [instr : (& instr CompilerIrInstr)]
  [out : (&mut out CompilerIrIdList)]) : unit
  (let
    [short : CompilerIrShortVarUses (compiler-ir-instr-short-var-uses instr)]
    (if (>= short.second -2)
      (begin
        (when (>= short.first 0) (compiler-ir-id-push! out short.first))
        (when (>= short.second 0) (compiler-ir-id-push! out short.second)))
      (compiler-ir-instr-complex-use-var-ids-into! instr out))))

(define (compiler-ir-use-list-push-slow!
  [out : (&mut out CompilerIrUseList)]
  [role : CompilerIrOperandRole]
  [kind : CompilerIrUseKind]
  [id : i64])
  (:cold) : unit
  (when
    (= (array-length out.slots) 0)
    (set! out.slots (__tl_make-array CompilerIrUse 4)))
  (compiler-ir-use-list-push out (CompilerIrUse role kind id)))

(define (compiler-ir-use-borrowed-push-non-var!
  [out : (&mut out CompilerIrUseList)]
  [role : CompilerIrOperandRole]
  [value : (& value CompilerIrValue)])
  (:cold) : unit
  (match value
    [(GlobalAddr id)
      (let
        [len : i64 out.len]
        (if (< len (array-length out.slots))
          (begin
            (set!
              (array-ref out.slots len)
              (CompilerIrUse role (GlobalAddrUse) id))
            (set! out.len (+ len 1)))
          (compiler-ir-use-list-push-slow! out role (GlobalAddrUse) id)))]
    [(Function id)
      (let
        [len : i64 out.len]
        (if (< len (array-length out.slots))
          (begin
            (set!
              (array-ref out.slots len)
              (CompilerIrUse role (FunctionUse) id))
            (set! out.len (+ len 1)))
          (compiler-ir-use-list-push-slow! out role (FunctionUse) id)))]
    [_ unit]))

(define (compiler-ir-use-borrowed-push!
  [out : (&mut out CompilerIrUseList)]
  [vars? : bool]
  [role : CompilerIrOperandRole]
  [value : (& value CompilerIrValue)]) : unit
  (match value
    [(Var id)
      (when
        vars?
        (let
          [len : i64 out.len]
          (if (< len (array-length out.slots))
            (begin
              (set! (array-ref out.slots len) (CompilerIrUse role (VarUse) id))
              (set! out.len (+ len 1)))
            (compiler-ir-use-list-push-slow! out role (VarUse) id))))]
    [(I64 _) unit]
    [_ (compiler-ir-use-borrowed-push-non-var! out role value)]))

;; `value` as a use under `role`; a constant is a NoUse.
(define (compiler-ir-value-use
  [role : CompilerIrOperandRole]
  [value : (& value CompilerIrValue)]) : CompilerIrUse
  (match value
    [(Var id) (CompilerIrUse role (VarUse) id)]
    [(I64 _) (CompilerIrUse role (NoUse) -1)]
    [(GlobalAddr id) (CompilerIrUse role (GlobalAddrUse) id)]
    [(Function id) (CompilerIrUse role (FunctionUse) id)]
    [_ (CompilerIrUse role (NoUse) -1)]))

(define (compiler-ir-call-args-borrowed-uses-push!
  [out : (&mut out CompilerIrUseList)]
  [vars? : bool]
  [args : (& args CompilerIrCallArgs)]) : unit
  (compiler-ir-call-args-visit-uses
    args
    compiler-ir-use-borrowed-push!
    out
    vars?))

;: Collect uses after the short decoder has reported a complex instruction.
(define (compiler-ir-instr-complex-uses-into!
  [instr : (& instr CompilerIrInstr)]
  [vars? : bool]
  [out : (&mut out CompilerIrUseList)]) : unit
  (compiler-ir-instr-visit-complex-uses
    instr
    compiler-ir-use-borrowed-push!
    compiler-ir-call-args-borrowed-uses-push!
    out
    vars?))

;; The uses of `instr`, in operand order: its var uses too when `vars?`.
(define (compiler-ir-instr-uses-with-into!
  [instr : (& instr CompilerIrInstr)]
  [vars? : bool]
  [out : (&mut out CompilerIrUseList)]) : unit
  (unless
    (compiler-ir-instr-decode-short-uses instr collect vars? out false)
    (compiler-ir-instr-complex-uses-into! instr vars? out)))

;: Append the var and symbol uses of `instr` to `out`, in operand order.
(define (compiler-ir-instr-uses-into!
  [instr : (& instr CompilerIrInstr)]
  [out : (&mut out CompilerIrUseList)]) : unit
  (compiler-ir-instr-uses-with-into! instr true out))

;: Append the symbol uses of `instr` (globals and functions) to
;: `out`, in operand order. A program-wide symbol scan collects these: most
;: instructions name only vars and constants, so `out` stays empty for them and
;: a fresh `out` per instruction allocates nothing.
(define (compiler-ir-instr-symbol-uses-into!
  [instr : (& instr CompilerIrInstr)]
  [out : (&mut out CompilerIrUseList)]) : unit
  (unless
    (compiler-ir-instr-decode-short-uses instr symbols _ out false)
    (compiler-ir-instr-complex-uses-into! instr false out)))

;: Whether a short instruction's operands are all vars and constants.
(define (compiler-ir-short-var-uses-symbol-free?
  [short : (& short CompilerIrShortVarUses)]) : bool
  (and (>= short.first -1) (>= short.second -1)))

;: The value a use names.
(define (compiler-ir-use-value [use : (& use CompilerIrUse)]) : CompilerIrValue
  (match use.kind
    [(VarUse) (Var use.id)]
    [(GlobalAddrUse) (GlobalAddr use.id)]
    [(FunctionUse) (Function use.id)]
    [(NoUse) (Unit)]))

(define (compiler-ir-use-names?
  [use : (& use CompilerIrUse)]
  [value : (& value CompilerIrValue)]) : bool
  (let
    [named : CompilerIrUse (compiler-ir-value-use (Scalar) value)]
    (and (= named.id use.id) (= named.kind use.kind))))

(define (compiler-ir-value-collected? [value : (& value CompilerIrValue)]) : bool
  (match value
    [(or (Var _) (GlobalAddr _) (Function _)) true]
    [_ false]))

;; Labels in compiler-ir-instr-map order: a phi's input labels, a branch's
;; true then false label, a switch's case labels, default and (when present)
;; trap label, a BoundsCheck success label.
(define (compiler-ir-instr-labels-into!
  [instr : (& instr CompilerIrInstr)]
  [out : (&mut out CompilerIrIdList)]) : unit
  (match instr
    [(Jump label) (compiler-ir-id-push! out label)]
    [(or (Branch _ on-true on-false) (TotalEnumBranch _ on-true on-false))
      (compiler-ir-id-push! out on-true)
      (compiler-ir-id-push! out on-false)]
    [(BoundsCheck _ _ ok-label) (compiler-ir-id-push! out ok-label)]
    [(Switch _ _ cases default-label _)
      (compiler-ir-switch-case-labels-into! cases out)
      (compiler-ir-id-push! out default-label)]
    [(TotalEnumSwitch _ _ cases default-label trap-label)
      (compiler-ir-switch-case-labels-into! cases out)
      (compiler-ir-id-push! out default-label)
      (when
        (!= trap-label (compiler-ir-label-none))
        (compiler-ir-id-push! out trap-label))]
    [(Phi _ inputs _)
      (for [index (iterator.range 0 (compiler-ir-phi-input-seq-count inputs))]
        (compiler-ir-id-push!
          out
          (compiler-ir-phi-input-seq-borrow inputs index).label))]
    [_ unit]))

(define (compiler-ir-switch-case-labels-into!
  [cases : (& cases CompilerIrSwitchCaseSeq)]
  [out : (&mut out CompilerIrIdList)]) : unit
  (for [index (iterator.range 0 (compiler-ir-switch-case-seq-count cases))]
    (match (compiler-ir-switch-case-seq-borrow cases index)
      [(Case _ label) (compiler-ir-id-push! out label)])))

;: One instruction rewrite: `compiler-ir-instr-rewrite-begin!` collects the
;: uses, the pass records the replacements it wants (`-use!`, `-label!` after
;: `-labels!`, `-def!`) and `compiler-ir-instr-rewrite-finish` rebuilds the
;: instruction, or returns it untouched when nothing was replaced.
(defstruct CompilerIrInstrRewrite
  (uses CompilerIrUseList)
  (values CompilerIrMaybeValueList)
  (labels CompilerIrIdList)
  (dst i64)
  (changed? bool)
  (use-at i64)
  (label-at i64))

(define (compiler-ir-instr-rewrite-new) : CompilerIrInstrRewrite
  (CompilerIrInstrRewrite
    (compiler-ir-use-list-new)
    (compiler-ir-maybe-value-list-new)
    (compiler-ir-id-list-new)
    -1
    false
    0
    0))

(define (compiler-ir-instr-rewrite-begin!
  [rw : (&mut rw CompilerIrInstrRewrite)]
  [instr : (& instr CompilerIrInstr)]) : unit
  (set! rw.uses.len 0)
  (set! rw.values.len 0)
  (set! rw.labels.len 0)
  (set! rw.dst -1)
  (set! rw.changed? false)
  (set! rw.use-at 0)
  (set! rw.label-at 0)
  (compiler-ir-instr-uses-into! instr (&mut rw.uses)))

(define (compiler-ir-instr-rewrite-use-at
  [rw : (& rw CompilerIrInstrRewrite)]
  [index : i64]) : CompilerIrUse
  (compiler-ir-use-list-get (& rw.uses) index (compiler-ir-use-fallback)))

;: Replace use `index` by `value`; a value naming the use itself keeps it.
(define (compiler-ir-instr-rewrite-use!
  [rw : (&mut rw CompilerIrInstrRewrite)]
  [index : i64]
  [value : CompilerIrValue]) : unit
  (unless
    (compiler-ir-use-names?
      (& (compiler-ir-instr-rewrite-use-at rw index))
      (& value))
    (when
      (= (array-length rw.values.slots) 0)
      (set! rw.values.slots (__tl_make-array CompilerIrMaybeValue 4)))
    (while (< rw.values.len index)
      (compiler-ir-maybe-value-list-push (&mut rw.values) (No)))
    (compiler-ir-maybe-value-list-push (&mut rw.values) (Some value))
    (set! rw.changed? true)))

;: Collect the labels for `compiler-ir-instr-rewrite-label!`.
(define (compiler-ir-instr-rewrite-labels!
  [rw : (&mut rw CompilerIrInstrRewrite)]
  [instr : (& instr CompilerIrInstr)]) : unit
  (compiler-ir-instr-labels-into! instr (&mut rw.labels)))

(define (compiler-ir-instr-rewrite-label!
  [rw : (&mut rw CompilerIrInstrRewrite)]
  [index : i64]
  [label : i64]) : unit
  (when
    (!= label (compiler-ir-id-list-get (& rw.labels) index label))
    (set! (array-ref rw.labels.slots index) label)
    (set! rw.changed? true)))

;: Redefine the destination as `dst`.
(define (compiler-ir-instr-rewrite-def!
  [rw : (&mut rw CompilerIrInstrRewrite)]
  [dst : i64]) : unit
  (set! rw.dst dst)
  (set! rw.changed? true))

(define (compiler-ir-rewrite-next-use
  [rw : (&mut rw CompilerIrInstrRewrite)]
  [_role : CompilerIrOperandRole]
  [value : CompilerIrValue]) : CompilerIrValue
  (if (compiler-ir-value-collected? (& value))
    (let
      [index : i64 rw.use-at]
      (set! rw.use-at (+ index 1))
      (if (< index rw.values.len)
        (match (replace! (array-ref rw.values.slots index) (No))
          [(Some replaced) replaced]
          [(No) value])
        value))
    value))

(define (compiler-ir-rewrite-next-def
  [rw : (& rw CompilerIrInstrRewrite)]
  [dst : i64]) : i64
  (if (< rw.dst 0)
    dst
    rw.dst))

(define (compiler-ir-rewrite-next-label
  [rw : (&mut rw CompilerIrInstrRewrite)]
  [label : i64]) : i64
  (let
    [index : i64 rw.label-at]
    (set! rw.label-at (+ index 1))
    (compiler-ir-id-list-get (& rw.labels) index label)))

;: `instr` with the recorded replacements; `instr` itself when there are none.
(define (compiler-ir-instr-rewrite-finish
  [rw : (&mut rw CompilerIrInstrRewrite)]
  [instr : CompilerIrInstr]) : CompilerIrInstr
  (if rw.changed?
    (compiler-ir-instr-map
      instr
      compiler-ir-rewrite-next-use
      compiler-ir-rewrite-next-def
      _
      compiler-ir-rewrite-next-label
      rw)
    instr))

;: Control-flow successor labels of a terminator, not deduplicated: a Jump
;: target, a branch's true then false label, a switch's default label, a
;: TotalEnumSwitch trap label unless -1 (label-none, literal for in-module use),
;: then the case labels in order. A BoundsCheck success label is not an edge.
(defmacro (compiler-ir-instr-visit-successors
  [instr : Expr]
  [visitor : Expr]
  [contexts : Expr ...]) : unit
  `(match ,instr
    [(compiler_ir_types.CompilerIrInstr.Mov _ _ _) unit]
    [(compiler_ir_types.CompilerIrInstr.AddrOf _ _ _storage-words _) unit]
    [(compiler_ir_types.CompilerIrInstr.Lend _ _ _) unit]
    [(compiler_ir_types.CompilerIrInstr.Gep _ _ _ _) unit]
    [(compiler_ir_types.CompilerIrInstr.Load _ _ _) unit]
    [(compiler_ir_types.CompilerIrInstr.StoreOwned _ _ _) unit]
    [(compiler_ir_types.CompilerIrInstr.StorePtr _ _ _) unit]
    [(compiler_ir_types.CompilerIrInstr.CopyBytes _ _ _) unit]
    [(compiler_ir_types.CompilerIrInstr.BoundsCheck _ _ _) unit]
    [(compiler_ir_types.CompilerIrInstr.Cast _ _ _ _) unit]
    [(compiler_ir_types.CompilerIrInstr.Bitcast _ _ _ _) unit]
    [(compiler_ir_types.CompilerIrInstr.BinOp _ _ _ _ _) unit]
    [(compiler_ir_types.CompilerIrInstr.UnOp _ _ _ _) unit]
    [(compiler_ir_types.CompilerIrInstr.LaneId _ _ _) unit]
    [(compiler_ir_types.CompilerIrInstr.Splat _ _ _ _) unit]
    [(compiler_ir_types.CompilerIrInstr.VectorBinOp _) unit]
    [(compiler_ir_types.CompilerIrInstr.VectorUnOp _) unit]
    [(compiler_ir_types.CompilerIrInstr.VectorPrefix _) unit]
    [(compiler_ir_types.CompilerIrInstr.VectorReduce _ _ _ _ _) unit]
    [(compiler_ir_types.CompilerIrInstr.VectorCompare _) unit]
    [(compiler_ir_types.CompilerIrInstr.MaskBinOp _ _ _ _ _) unit]
    [(compiler_ir_types.CompilerIrInstr.MaskNot _ _ _) unit]
    [(compiler_ir_types.CompilerIrInstr.MaskReduce _ _ _ _) unit]
    [(compiler_ir_types.CompilerIrInstr.Select _) unit]
    [(compiler_ir_types.CompilerIrInstr.FloatMulAdd _) unit]
    [(compiler_ir_types.CompilerIrInstr.VectorLoad _ _ _ _ _) unit]
    [(compiler_ir_types.CompilerIrInstr.VectorStore _) unit]
    [(compiler_ir_types.CompilerIrInstr.PredicatedStore _) unit]
    [(compiler_ir_types.CompilerIrInstr.PredicatedLoad _) unit]
    [(compiler_ir_types.CompilerIrInstr.GatherLoad _) unit]
    [(compiler_ir_types.CompilerIrInstr.VectorShuffle _) unit]
    [(compiler_ir_types.CompilerIrInstr.VectorConvert _) unit]
    [(compiler_ir_types.CompilerIrInstr.TailMask _ _ _ _) unit]
    [(compiler_ir_types.CompilerIrInstr.EntryArgc _) unit]
    [(compiler_ir_types.CompilerIrInstr.EntryArgv _) unit]
    [(compiler_ir_types.CompilerIrInstr.EntryEnvp _) unit]
    [(compiler_ir_types.CompilerIrInstr.CpuId _ _ _ _) unit]
    [(compiler_ir_types.CompilerIrInstr.Xgetbv _ _) unit]
    [(compiler_ir_types.CompilerIrInstr.Syscall _ _) unit]
    [(compiler_ir_types.CompilerIrInstr.Call _ _ _ _) unit]
    [(compiler_ir_types.CompilerIrInstr.CallIndirect _) unit]
    [(compiler_ir_types.CompilerIrInstr.CallIndirectC _) unit]
    [(compiler_ir_types.CompilerIrInstr.CallCAbiStoreResult _) unit]
    [(compiler_ir_types.CompilerIrInstr.CallIndirectCAbiStoreResult _) unit]
    [(compiler_ir_types.CompilerIrInstr.SpmdCall _) unit]
    [(compiler_ir_types.CompilerIrInstr.TailCall _ _ _) unit]
    [(compiler_ir_types.CompilerIrInstr.Store _ _ _) unit]
    [(compiler_ir_types.CompilerIrInstr.Jump label) (,visitor ,@contexts label)]
    [(compiler_ir_types.CompilerIrInstr.Branch _ true-label false-label)
      (,visitor ,@contexts true-label)
      (,visitor ,@contexts false-label)]
    [(compiler_ir_types.CompilerIrInstr.TotalEnumBranch
      _
      true-label
      false-label)
      (,visitor ,@contexts true-label)
      (,visitor ,@contexts false-label)]
    [(compiler_ir_types.CompilerIrInstr.Return _) unit]
    [(compiler_ir_types.CompilerIrInstr.Phi _ _ _) unit]
    [(compiler_ir_types.CompilerIrInstr.Pack _ _ _) unit]
    [(compiler_ir_types.CompilerIrInstr.Word _ _ _ _) unit]
    [(compiler_ir_types.CompilerIrInstr.TailCallIndirect _ _ _) unit]
    [(compiler_ir_types.CompilerIrInstr.Switch _ _ cases default-label _)
      (,visitor ,@contexts default-label)
      (compiler-ir-switch-cases-visit cases ,visitor ,@contexts)]
    [(compiler_ir_types.CompilerIrInstr.TotalEnumSwitch
      _
      _
      cases
      default-label
      trap-label)
      (,visitor ,@contexts default-label)
      (if (= trap-label -1)
        unit
        (,visitor ,@contexts trap-label))
      (compiler-ir-switch-cases-visit cases ,visitor ,@contexts)]))

;; --- Same-program private SPMD ABI (#7405) ------------------------------------
;;
;; Construction, clone, equality, rendering, and integrity checks for
;; `CompilerIrSpmdPrivateAbi`. The checks run in three places:
;; `compiler-ir-spmd-private-abi-shape-error` on one descriptor alone,
;; `compiler-ir-spmd-private-abi-signature-error` against the helper's own
;; signature, and `compiler-ir-spmd-private-call-error` against one call's
;; payload. `compiler-ir-spmd-private-abi-program-error` composes them over a
;; whole program and also requires each same-program call to carry exactly its
;; callee's descriptor. Every message names the function or call it is about and
;; one mismatched field; none renders IR.
(compiler-ir-dense-builder
  CompilerIrSpmdPrivateParam
  CompilerIrSpmdPrivateParamSeq
  CompilerIrSpmdPrivateParamSeq
  compiler-ir-spmd-private-param-seq
  _
  _)

(define (compiler-ir-spmd-private-param-seq-borrow
  [seq : (& seq CompilerIrSpmdPrivateParamSeq)]
  [index : i64]) : (& seq CompilerIrSpmdPrivateParam)
  (& (array-ref seq.slots index)))

(define (compiler-ir-function-abi-private [abi : CompilerIrSpmdPrivateAbi]) : CompilerIrFunctionAbi
  (SpmdPrivate (box abi)))

(define (compiler-ir-spmd-call-origin-private [abi : CompilerIrSpmdPrivateAbi]) : CompilerIrSpmdCallOrigin
  (Private (box abi)))

(define (compiler-ir-function-abi-ordinary? [abi : (& CompilerIrFunctionAbi)]) : bool
  (match abi
    [(Ordinary) true]
    [(ReturnStorage _) true]
    [(SpmdPrivate _) false]))

;; The number of `Source` parameters, which is also the source parameter count.
(define (compiler-ir-spmd-private-abi-source-count
  [abi : (& CompilerIrSpmdPrivateAbi)]) : i64
  (let
    [count : i64 0]
    (for [index (iterator.range 0 abi.params.len)]
      (match (compiler-ir-spmd-private-param-seq-borrow abi.params index)
        [(Param _ (Source _ _ _) _) (+= count 1)]
        [_ unit]))
    count))

;; --- clone ---
(define (compiler-ir-clone-spmd-private-param
  [pools : ast.AstNodePoolContext]
  [param : (& CompilerIrSpmdPrivateParam)]) : CompilerIrSpmdPrivateParam
  (match param
    [(Param ordinal role ty)
      (Param
        ordinal
        (match role
          [(ActiveMask) (ActiveMask)]
          [(Source source class source-ty)
            (Source
              source
              (compiler-ir-clone-spmd-value-class class)
              (compiler-ir-clone-type-ref pools source-ty))]
          [(IndexBase) (IndexBase)])
        (compiler-ir-clone-type-ref pools ty))]))

(define (compiler-ir-clone-spmd-private-abi
  [pools : ast.AstNodePoolContext]
  [abi : (& CompilerIrSpmdPrivateAbi)]) : CompilerIrSpmdPrivateAbi
  (let
    [params : CompilerIrSpmdPrivateParamSeq
      (compiler-ir-spmd-private-param-seq-with-capacity abi.params.len)]
    (for [index (iterator.range 0 abi.params.len)]
      (compiler-ir-spmd-private-param-seq-push!
        (&mut params)
        (compiler-ir-clone-spmd-private-param
          pools
          (compiler-ir-spmd-private-param-seq-borrow abi.params index))))
    (CompilerIrSpmdPrivateAbi
      (match abi.schema
        [(V1) (V1)])
      (compiler-ir-symbol-clone abi.callee)
      (compiler-ir-clone-spmd-backend abi.backend)
      abi.lanes
      params
      (match abi.index
        [(None) (None)]
        [(ReuseSource source) (ReuseSource source)]
        [(Appended ordinal) (Appended ordinal)])
      (match abi.result
        [(Unit) (Unit)]
        [(Value class ty)
          (Value
            (compiler-ir-clone-spmd-value-class class)
            (compiler-ir-clone-type-ref pools ty))]))))

(define (compiler-ir-clone-return-storage-abi
  [pools : ast.AstNodePoolContext]
  [abi : (& CompilerIrReturnStorageAbi)]) : CompilerIrReturnStorageAbi
  (CompilerIrReturnStorageAbi
    (match abi.convention
      [(InternalLeading) (InternalLeading)]
      [(SysV) (SysV)]
      [(Win64) (Win64)])
    abi.index
    abi.bytes
    abi.alignment
    (compiler-ir-clone-type-ref pools (& abi.output))
    (compiler-ir-clone-type-ref pools (& abi.physical-result))
    (compiler-ir-clone-type-list pools abi.physical-params)
    (compiler-ir-clone-type-ref pools (& abi.source-signature))))

(define (compiler-ir-clone-return-storage
  [pools : ast.AstNodePoolContext]
  [storage : (& CompilerIrReturnStorage)]) : CompilerIrReturnStorage
  (match storage
    [(CompilerIrReturnStorage.None) (CompilerIrReturnStorage.None)]
    [(CompilerIrReturnStorage.Some abi)
      (CompilerIrReturnStorage.Some
        (box (compiler-ir-clone-return-storage-abi pools abi)))]))

(define (compiler-ir-clone-function-abi
  [pools : ast.AstNodePoolContext]
  [abi : (& CompilerIrFunctionAbi)]) : CompilerIrFunctionAbi
  (match abi
    [(Ordinary) (Ordinary)]
    [(ReturnStorage storage)
      (ReturnStorage (box (compiler-ir-clone-return-storage-abi pools storage)))]
    [(SpmdPrivate private-box)
      (compiler-ir-function-abi-private
        (compiler-ir-clone-spmd-private-abi pools private-box))]))

(define (compiler-ir-clone-spmd-call-origin
  [pools : ast.AstNodePoolContext]
  [origin : (& CompilerIrSpmdCallOrigin)]) : CompilerIrSpmdCallOrigin
  (match origin
    [(Private private-box)
      (compiler-ir-spmd-call-origin-private
        (compiler-ir-clone-spmd-private-abi pools private-box))]
    [(Imported selected-box)
      (Imported (box (clone-compiler-ir-imported-spmd-call selected-box)))]))

;; --- equality ---
(define (compiler-ir-spmd-backend-eq?
  [left : CompilerIrSpmdBackend]
  [right : CompilerIrSpmdBackend]) : bool
  (match left
    [(Scalar)
      (match right
        [(Scalar) true]
        [_ false])]
    [(Sse2)
      (match right
        [(Sse2) true]
        [_ false])]
    [(Avx2)
      (match right
        [(Avx2) true]
        [_ false])]
    [(Avx512)
      (match right
        [(Avx512) true]
        [_ false])]))

(define (compiler-ir-spmd-value-class-eq?
  [left : CompilerIrSpmdValueClass]
  [right : CompilerIrSpmdValueClass]) : bool
  (match left
    [(Uniform)
      (match right
        [(Uniform) true]
        [_ false])]
    [(Varying)
      (match right
        [(Varying) true]
        [_ false])]
    [(Mask)
      (match right
        [(Mask) true]
        [_ false])]))

(define (compiler-ir-spmd-private-param-eq?
  [bases : i64]
  [left : (& CompilerIrSpmdPrivateParam)]
  [right : (& CompilerIrSpmdPrivateParam)]) : bool
  (match (deref left)
    [(Param left-ordinal left-role left-ty)
      (match (deref right)
        [(Param right-ordinal right-role right-ty)
          (and
            (= left-ordinal right-ordinal)
            (ast.ast-type-eq-with-seg-bases? bases left-ty right-ty)
            (match left-role
              [(ActiveMask)
                (match right-role
                  [(ActiveMask) true]
                  [_ false])]
              [(IndexBase)
                (match right-role
                  [(IndexBase) true]
                  [_ false])]
              [(Source left-source left-class left-source-ty)
                (match right-role
                  [(Source right-source right-class right-source-ty)
                    (and
                      (= left-source right-source)
                      (compiler-ir-spmd-value-class-eq? left-class right-class)
                      (ast.ast-type-eq-with-seg-bases?
                        bases
                        left-source-ty
                        right-source-ty))]
                  [_ false])]))])]))

(define (compiler-ir-spmd-private-index-eq?
  [left : CompilerIrSpmdPrivateIndex]
  [right : CompilerIrSpmdPrivateIndex]) : bool
  (match left
    [(None)
      (match right
        [(None) true]
        [_ false])]
    [(ReuseSource left-source)
      (match right
        [(ReuseSource right-source) (= left-source right-source)]
        [_ false])]
    [(Appended left-ordinal)
      (match right
        [(Appended right-ordinal) (= left-ordinal right-ordinal)]
        [_ false])]))

(define (compiler-ir-spmd-private-result-eq?
  [bases : i64]
  [left : (& CompilerIrSpmdPrivateResult)]
  [right : (& CompilerIrSpmdPrivateResult)]) : bool
  (match (deref left)
    [(Unit)
      (match right
        [(Unit) true]
        [_ false])]
    [(Value left-class left-ty)
      (match (deref right)
        [(Value right-class right-ty)
          (and
            (compiler-ir-spmd-value-class-eq? left-class right-class)
            (ast.ast-type-eq-with-seg-bases? bases left-ty right-ty))]
        [_ false])]))

;; Structural equality of two descriptors, field by field. Types compare
;; structurally, not by spelling.
(define (compiler-ir-spmd-private-abi-eq-ref?
  [bases : i64]
  [left : (& CompilerIrSpmdPrivateAbi)]
  [right : (& CompilerIrSpmdPrivateAbi)]) : bool
  (and
    (match (& left.schema)
      [(V1)
        (match (& right.schema)
          [(V1) true])])
    (compiler-ir-symbol-eq? left.callee right.callee)
    (compiler-ir-spmd-backend-eq?
      (match left
        [(fields backend) backend])
      (match right
        [(fields backend) backend]))
    (= left.lanes right.lanes)
    (= left.params.len right.params.len)
    (let
      [same : bool true]
      [index : i64 0]
      (while (and same (< index left.params.len))
        (set!
          same
          (compiler-ir-spmd-private-param-eq?
            bases
            (compiler-ir-spmd-private-param-seq-borrow (& left.params) index)
            (compiler-ir-spmd-private-param-seq-borrow (& right.params) index)))
        (+= index 1))
      same)
    (compiler-ir-spmd-private-index-eq?
      (match left
        [(fields index) index])
      (match right
        [(fields index) index]))
    (compiler-ir-spmd-private-result-eq? bases (& left.result) (& right.result))))

(define (compiler-ir-spmd-private-abi-eq?
  [bases : i64]
  [left : CompilerIrSpmdPrivateAbi]
  [right : CompilerIrSpmdPrivateAbi]) : bool
  (compiler-ir-spmd-private-abi-eq-ref? bases (& left) (& right)))

;; --- rendering ---
(define (compiler-ir-spmd-private-param-render
  [structural-session : cis.InternStructuralSessionHandle]
  [type-segment-bases : i64]
  [param : (& CompilerIrSpmdPrivateParam)]) : String
  (match param
    [(Param ordinal role ty)
      (str_cat.str-cat
        (string.int->string ordinal)
        " "
        (match role
          [(ActiveMask) "active-mask"]
          [(IndexBase) "index-base"]
          [(Source source class source-ty)
            (str_cat.str-cat
              "source "
              (string.int->string source)
              " "
              (compiler-ir-spmd-value-class-render class)
              " "
              (compiler-ir-type-render
                structural-session
                type-segment-bases
                (& source-ty)))])
        " : "
        (compiler-ir-type-render structural-session type-segment-bases (& ty)))]))

;; One stable line of text per descriptor, shared by the function header and
;; the call. Two descriptors render identically exactly when they are equal.
(define (compiler-ir-spmd-private-abi-render
  [structural-session : cis.InternStructuralSessionHandle]
  [type-segment-bases : i64]
  [abi : (& CompilerIrSpmdPrivateAbi)]) : String
  (let
    [buf : text_buf.TextBuf
      (text_buf.append
        (text_buf.empty)
        (str_cat.str-cat
          (match abi.schema
            [(V1) "spmd-private-v1"])
          " @"
          (compiler-ir-symbol-text abi.callee)
          " "
          (match abi
            [(fields backend) (compiler-ir-spmd-backend-render backend)])
          " lanes "
          (string.int->string abi.lanes)
          " ["))]
    (for [index (iterator.range 0 abi.params.len)]
      (if (> index 0)
        (set! buf (text_buf.append buf ", "))
        unit)
      (set!
        buf
        (text_buf.append
          buf
          (compiler-ir-spmd-private-param-render
            structural-session
            type-segment-bases
            (compiler-ir-spmd-private-param-seq-borrow abi.params index)))))
    (text_buf.render
      (text_buf.append
        buf
        (str_cat.str-cat
          "] index "
          (match abi.index
            [(None) "none"]
            [(ReuseSource source)
              (str_cat.str-cat "source " (string.int->string source))]
            [(Appended ordinal)
              (str_cat.str-cat "appended " (string.int->string ordinal))])
          " result "
          (match (& abi.result)
            [(Unit) "unit"]
            [(Value class ty)
              (str_cat.str-cat
                (compiler-ir-spmd-value-class-render class)
                " "
                (compiler-ir-type-render
                  structural-session
                  type-segment-bases
                  ty))]))))))

;; --- integrity ---
(define (compiler-ir-spmd-type-bool? [ty : (& ast.AstType)]) : bool
  (match ty
    [(Bool) true]
    [_ false]))

(define (compiler-ir-spmd-type-unit? [ty : (& ast.AstType)]) : bool
  (match ty
    [(Unit) true]
    [_ false]))

(define (compiler-ir-spmd-type-i64? [ty : (& ast.AstType)]) : bool
  (match ty
    [(I64) true]
    [_ false]))

(define (compiler-ir-spmd-lanes-error
  [backend : CompilerIrSpmdBackend]
  [lanes : i64]) : String
  (match backend
    [(Scalar)
      (if (= lanes 1)
        ""
        (str_cat.str-cat
          "scalar descriptor has "
          (string.int->string lanes)
          " lanes, not 1"))]
    [_
      (if (and (>= lanes 2) (<= lanes 64) (= (bit-and lanes (- lanes 1)) 0))
        ""
        (str_cat.str-cat
          (compiler-ir-spmd-backend-render backend)
          " descriptor has "
          (string.int->string lanes)
          " lanes, not a power of two from 2 to 64"))]))

(define (compiler-ir-spmd-private-param-shape-error
  [abi : (& CompilerIrSpmdPrivateAbi)]
  [index : i64]) : String
  (match (compiler-ir-spmd-private-param-seq-borrow abi.params index)
    [(Param ordinal role ty)
      (cond
        [(not (= ordinal index))
          (str_cat.str-cat
            "physical parameter "
            (string.int->string index)
            " records ordinal "
            (string.int->string ordinal))]
        [else
          (match role
            [(ActiveMask)
              (cond
                [(not (= index 0))
                  (str_cat.str-cat
                    "active mask at physical parameter "
                    (string.int->string index)
                    ", not 0")]
                [(not (compiler-ir-spmd-type-bool? (& ty)))
                  "active mask parameter is not bool"]
                [else ""])]
            [(Source source class source-ty)
              (cond
                [(= index 0) "physical parameter 0 is not the active mask"]
                [(not (= source (- index 1)))
                  (str_cat.str-cat
                    "physical parameter "
                    (string.int->string index)
                    " maps source parameter "
                    (string.int->string source)
                    ", not "
                    (string.int->string (- index 1)))]
                [(and
                    (compiler-ir-spmd-value-class-eq? class (Mask))
                    (not (compiler-ir-spmd-type-bool? (& source-ty))))
                  (str_cat.str-cat
                    "mask source parameter "
                    (string.int->string source)
                    " is not bool")]
                [(and
                    (compiler-ir-spmd-value-class-eq? class (Varying))
                    (compiler-ir-spmd-type-bool? (& source-ty)))
                  (str_cat.str-cat
                    "varying source parameter "
                    (string.int->string source)
                    " is bool; a varying bool is a mask")]
                [else ""])]
            [(IndexBase)
              (cond
                [(= index 0) "physical parameter 0 is not the active mask"]
                [(not (= index (- abi.params.len 1)))
                  (str_cat.str-cat
                    "index base at physical parameter "
                    (string.int->string index)
                    " is not the last parameter")]
                [(not (compiler-ir-spmd-type-i64? (& ty)))
                  "index base parameter is not i64"]
                [else ""])])])]))

(define (compiler-ir-spmd-private-index-error
  [abi : (& CompilerIrSpmdPrivateAbi)]) : String
  (let
    [last-index-base? : bool
      (and
        (> abi.params.len 1)
        (match (compiler-ir-spmd-private-param-seq-borrow
          abi.params
          (- abi.params.len 1))
          [(Param _ (IndexBase) _) true]
          [_ false]))]
    [scalar? : bool
      (match abi
        [(fields backend) (compiler-ir-spmd-backend-eq? backend (Scalar))])]
    (match abi.index
      [(None)
        (if last-index-base?
          "index base parameter without an appended index mapping"
          "")]
      [(ReuseSource source)
        (cond
          [scalar? "scalar descriptor maps a logical index"]
          [last-index-base? "index base parameter with a reused source index"]
          [(or
              (< source 0)
              (>= source (compiler-ir-spmd-private-abi-source-count (& abi))))
            (str_cat.str-cat
              "reused index source parameter "
              (string.int->string source)
              " is out of range")]
          [else
            (match (compiler-ir-spmd-private-param-seq-borrow
              abi.params
              (+ source 1))
              [(Param _ (Source _ class _) _)
                (if (compiler-ir-spmd-value-class-eq? class (Varying))
                  ""
                  (str_cat.str-cat
                    "reused index source parameter "
                    (string.int->string source)
                    " is not varying"))]
              [_
                (str_cat.str-cat
                  "reused index source parameter "
                  (string.int->string source)
                  " is not a source parameter")])])]
      [(Appended ordinal)
        (cond
          [scalar? "scalar descriptor maps a logical index"]
          [(not (= ordinal (- abi.params.len 1)))
            (str_cat.str-cat
              "appended index maps physical parameter "
              (string.int->string ordinal)
              ", not the last")]
          [(not last-index-base?)
            "appended index mapping without an index base parameter"]
          [else ""])])))

(define (compiler-ir-spmd-private-result-shape-error
  [result : (& CompilerIrSpmdPrivateResult)]) : String
  (match result
    [(Unit) ""]
    [(Value class ty)
      (cond
        [(compiler-ir-spmd-type-unit? (& ty)) "valued result has type unit"]
        [(and
            (compiler-ir-spmd-value-class-eq? class (Mask))
            (not (compiler-ir-spmd-type-bool? (& ty))))
          "mask result is not bool"]
        [(and
            (compiler-ir-spmd-value-class-eq? class (Varying))
            (compiler-ir-spmd-type-bool? (& ty)))
          "varying result is bool; a varying bool is a mask"]
        [else ""])]))

;; A descriptor's own consistency, independent of any function or call: lane
;; count for the backend, the active mask first, source parameters contiguous
;; and in source order, an index base only as the last parameter and only with
;; an appended index mapping, and a result whose class fits its type.
(define (compiler-ir-spmd-private-abi-shape-error
  [abi : (& CompilerIrSpmdPrivateAbi)]) : String
  (let
    [lanes-error : String
      (match abi
        [(fields backend lanes) (compiler-ir-spmd-lanes-error backend lanes)])]
    [param-error : String ""]
    [index : i64 0]
    (cond
      [(> (string.string-length lanes-error) 0) lanes-error]
      [(< abi.params.len 1) "descriptor has no active mask parameter"]
      [else
        (while (and
          (= (string.string-length param-error) 0)
          (< index abi.params.len))
          (set!
            param-error
            (compiler-ir-spmd-private-param-shape-error (& abi) index))
          (+= index 1))
        (if (> (string.string-length param-error) 0)
          param-error
          (let
            [index-error : String (compiler-ir-spmd-private-index-error abi)]
            (if (> (string.string-length index-error) 0)
              index-error
              (compiler-ir-spmd-private-result-shape-error (& abi.result)))))])))

;; The helper side: the descriptor must be well formed, name this function, and
;; agree with the actual signature parameter by parameter and on the return type.
(define (compiler-ir-spmd-private-abi-signature-error-ref
  [name : i64]
  [params : (& CompilerIrParamSeq)]
  [ret : (& ast.AstType)]
  [abi : (& CompilerIrSpmdPrivateAbi)]) : String
  (let
    [bases : i64 (ast.ast-node-pool-reader-type-segment-bases)]
    [shape-error : String (compiler-ir-spmd-private-abi-shape-error abi)]
    [problem : String ""]
    [index : i64 0]
    (cond
      [(> (string.string-length shape-error) 0) (set! problem shape-error)]
      [(not (compiler-ir-symbol-eq? abi.callee name))
        (set!
          problem
          (str_cat.str-cat
            "descriptor names callee @"
            (compiler-ir-symbol-text abi.callee)))]
      [(!= params.len abi.params.len)
        (set!
          problem
          (str_cat.str-cat
            "descriptor has "
            (string.int->string abi.params.len)
            " physical parameters, the signature has "
            (string.int->string params.len)))]
      [else
        (while (and (= (string.string-length problem) 0) (< index params.len))
          (match (compiler-ir-param-seq-borrow params index)
            [(Param _ param-ty _)
              (match (compiler-ir-spmd-private-param-seq-borrow
                (& abi.params)
                index)
                [(Param _ _ abi-ty)
                  (if (ast.ast-type-eq-with-seg-bases? bases param-ty abi-ty)
                    unit
                    (set!
                      problem
                      (str_cat.str-cat
                        "physical parameter "
                        (string.int->string index)
                        " type differs from the signature")))])])
          (+= index 1))
        (if (> (string.string-length problem) 0)
          unit
          (match (& abi.result)
            [(Unit)
              (if (compiler-ir-spmd-type-unit? ret)
                unit
                (set! problem "unit result but the signature returns a value"))]
            [(Value _ ty)
              (if (ast.ast-type-eq-with-seg-bases? bases (deref ret) ty)
                unit
                (set! problem "result type differs from the signature"))]))])
    (if (= (string.string-length problem) 0)
      ""
      (str_cat.str-cat
        "private SPMD ABI of @"
        (compiler-ir-symbol-text name)
        ": "
        problem))))

(define (compiler-ir-spmd-private-abi-signature-error
  [name : i64]
  [params : CompilerIrParamSeq]
  [ret : ast.AstType]
  [abi : CompilerIrSpmdPrivateAbi]) : String
  (compiler-ir-spmd-private-abi-signature-error-ref
    name
    (& params)
    (& ret)
    (& abi)))

(define (compiler-ir-spmd-private-call-arg-error
  [bases : i64]
  [abi : (& CompilerIrSpmdPrivateAbi)]
  [args : (& CompilerIrSpmdCallArgSeq)]
  [index : i64]) : String
  (match (& (array-ref args.slots index))
    [(Arg arg-class _ arg-ty)
      (match (compiler-ir-spmd-private-param-seq-borrow
        (& abi.params)
        (+ index 1))
        [(Param _ role _)
          (match role
            [(Source _ class source-ty)
              (cond
                [(not (compiler-ir-spmd-value-class-eq? arg-class class))
                  (str_cat.str-cat
                    "argument "
                    (string.int->string index)
                    " is "
                    (compiler-ir-spmd-value-class-render arg-class)
                    ", the descriptor says "
                    (compiler-ir-spmd-value-class-render class))]
                [(not (ast.ast-type-eq-with-seg-bases? bases arg-ty source-ty))
                  (str_cat.str-cat
                    "argument "
                    (string.int->string index)
                    " type differs from the descriptor")]
                [else ""])]
            [(IndexBase)
              (if (and
                (compiler-ir-spmd-value-class-eq? arg-class (Uniform))
                (compiler-ir-spmd-type-i64? (& arg-ty)))
                ""
                (str_cat.str-cat
                  "argument "
                  (string.int->string index)
                  " is not the uniform i64 index base"))]
            [(ActiveMask)
              (str_cat.str-cat
                "argument "
                (string.int->string index)
                " maps the active mask")])])]))

;; The call side: a same-program call's payload against the descriptor it
;; carries. Arguments follow the physical parameters after the active mask, in
;; order; the active mask travels separately in the payload.
(define (compiler-ir-spmd-private-call-error-ref
  [payload : (& CompilerIrInstrSpmdCallPayload)]
  [abi : (& CompilerIrSpmdPrivateAbi)]) : String
  (let
    [bases : i64 (ast.ast-node-pool-reader-type-segment-bases)]
    [shape-error : String (compiler-ir-spmd-private-abi-shape-error abi)]
    [problem : String ""]
    [index : i64 0]
    (cond
      [(> (string.string-length shape-error) 0) (set! problem shape-error)]
      [(not (compiler-ir-symbol-eq? payload.callee abi.callee))
        (set!
          problem
          (str_cat.str-cat
            "the descriptor names callee @"
            (compiler-ir-symbol-text abi.callee)))]
      [(not
          (compiler-ir-spmd-backend-eq?
            (match payload
              [(fields backend) backend])
            (match abi
              [(fields backend) backend])))
        (set!
          problem
          (str_cat.str-cat
            "call backend "
            (match payload
              [(fields backend) (compiler-ir-spmd-backend-render backend)])
            ", the descriptor says "
            (match abi
              [(fields backend) (compiler-ir-spmd-backend-render backend)])))]
      [(!= payload.lanes abi.lanes)
        (set!
          problem
          (str_cat.str-cat
            "call has "
            (string.int->string payload.lanes)
            " lanes, the descriptor "
            (string.int->string abi.lanes)))]
      [(not
          (match (& payload.active-mask)
            [(or (Var _) (Bool _)) true]
            [_ false]))
        (set! problem "active mask is not a bool value")]
      [(!= payload.args.len (- abi.params.len 1))
        (set!
          problem
          (str_cat.str-cat
            "call has "
            (string.int->string payload.args.len)
            " arguments, the descriptor "
            (string.int->string (- abi.params.len 1))))]
      [else
        (while (and
          (= (string.string-length problem) 0)
          (< index payload.args.len))
          (set!
            problem
            (compiler-ir-spmd-private-call-arg-error
              bases
              abi
              (& payload.args)
              index))
          (+= index 1))
        (if (> (string.string-length problem) 0)
          unit
          (match (& payload.result)
            [(Unit)
              (match (& abi.result)
                [(Unit) unit]
                [_ (set! problem "unit call of a valued helper")])]
            [(Value _ class ty)
              (match (& abi.result)
                [(Unit) (set! problem "valued call of a unit helper")]
                [(Value abi-class abi-ty)
                  (cond
                    [(not (compiler-ir-spmd-value-class-eq? class abi-class))
                      (set!
                        problem
                        (str_cat.str-cat
                          "result is "
                          (compiler-ir-spmd-value-class-render class)
                          ", the descriptor says "
                          (compiler-ir-spmd-value-class-render abi-class)))]
                    [(not (ast.ast-type-eq-with-seg-bases? bases ty abi-ty))
                      (set! problem "result type differs from the descriptor")]
                    [else unit])])]))])
    (if (= (string.string-length problem) 0)
      ""
      (str_cat.str-cat
        "private SPMD call to @"
        (compiler-ir-symbol-text payload.callee)
        ": "
        problem))))

(define (compiler-ir-spmd-private-call-error
  [payload : CompilerIrInstrSpmdCallPayload]
  [abi : CompilerIrSpmdPrivateAbi]) : String
  (compiler-ir-spmd-private-call-error-ref (& payload) (& abi)))

;; --- whole program ---
;; Whether any function in `functions` has symbol `name`. Only failed private
;; call lookups ask, so a valid program never pays for the scan.
(define (compiler-ir-function-seq-names?
  [functions : (& CompilerIrFunctionSeq)]
  [name : i64]) : bool
  (let
    [found : bool false]
    [index : i64 0]
    (while (and (not found) (< index functions.len))
      (match (& (array-ref functions.slots index))
        [(Function function-name _ _ _ _ _ _)
          (set! found (compiler-ir-symbol-eq? function-name name))])
      (+= index 1))
    found))

;; Whether a body contains a raw Linux `syscall`.
(define (compiler-ir-blocks-have-syscall? [blocks : (& CompilerIrBlockList)])
  (:cold) : bool
  (match blocks
    [(Array block-seq)
      (for [bi (iterator.range 0 block-seq.len)]
        (match (& (array-ref block-seq.slots bi))
          [(Block _ instrs)
            (for [ii (iterator.range 0 instrs.len)]
              (match (& (array-ref instrs.slots ii))
                [(Syscall _ _) (return true)]
                [_ unit]))]))
      false]))

(define (compiler-ir-function-has-syscall? [func : (& CompilerIrFunction)])
  (:cold) : bool
  (match func
    [(Function _ _ _ _ blocks _ _) (compiler-ir-blocks-have-syscall? blocks)]))

;; What a vector instruction works on: `lanes` lanes of `bytes` bytes each, 0 for
;; a mask or `bool` lanes. Any other instruction has no lanes.
(defstruct CompilerIrGang
  (lanes i64)
  (bytes i64))

(define (compiler-ir-gang-of [lanes : i64] [ty : (& ast.AstType)])
  (:cold) : CompilerIrGang
  (CompilerIrGang
    lanes
    (match ty
      [(or (I64) (U64) (F64)) 8]
      [(or (I32) (U32) (F32)) 4]
      [(or (I16) (U16)) 2]
      [(or (I8) (U8)) 1]
      [_ 0])))

(define (compiler-ir-instr-gang [instr : (& CompilerIrInstr)])
  (:cold) : CompilerIrGang
  (match instr
    [(or (LaneId _ lanes ty) (Splat _ _ lanes ty))
      (compiler-ir-gang-of lanes ty)]
    [(or (VectorReduce _ _ _ lanes ty) (VectorLoad _ _ _ lanes ty))
      (compiler-ir-gang-of lanes (& (ir-type-unpack ty)))]
    [(VectorStore p) (compiler-ir-gang-of p.lanes (& p.ty))]
    [(VectorBinOp p) (compiler-ir-gang-of p.lanes (& p.ty))]
    [(VectorUnOp p) (compiler-ir-gang-of p.lanes (& p.ty))]
    [(VectorPrefix p) (compiler-ir-gang-of p.lanes (& p.ty))]
    [(VectorCompare p) (compiler-ir-gang-of p.lanes (& p.ty))]
    [(VectorShuffle p) (compiler-ir-gang-of p.lanes (& p.ty))]
    [(VectorConvert p) (compiler-ir-gang-of p.lanes (& p.to))]
    [(GatherLoad p) (compiler-ir-gang-of p.lanes (& p.ty))]
    [(PredicatedLoad p) (compiler-ir-gang-of p.lanes (& p.ty))]
    [(PredicatedStore p) (compiler-ir-gang-of p.lanes (& p.ty))]
    ;; A scalar select has no lanes.
    [(Select p) (compiler-ir-gang-of p.lanes (& p.ty))]
    [(or (MaskBinOp _ _ _ _ lanes) (MaskNot _ _ lanes) (MaskReduce _ _ _ lanes)
         (TailMask _ _ _ lanes))
      (CompilerIrGang lanes 0)]
    [_ (CompilerIrGang 0 0)]))

;; The global cells this unit defines, by symbol id, except those it provides to
;; a linked archive and the literals it copied from the stdlib's interface, whose
;; cell is still the stdlib's (#12608). Only `compiler-ir-own-cells` may take that
;; for "nobody else can write them".
(define (compiler-ir-defined-cells
  [globals : (& CompilerIrGlobalSeq)]
  [externs : (& CompilerIrExternSeq)]) : ir_i64_i64_map.Map
  (let
    [shared : ir_i64_i64_map.Map (ir_i64_i64_map.with-capacity 8)]
    [own : ir_i64_i64_map.Map (ir_i64_i64_map.with-capacity globals.len)]
    (for [index (iterator.range 0 externs.len)]
      (match (& (array-ref externs.slots index))
        [(Extern name _ _ _ _ _ _ provided? _ body-available? _ _)
          (when
            (or provided? body-available?)
            (ir_i64_i64_map.insert-ref!
              (&mut shared)
              (compiler-ir-symbol-id name)
              1))]))
    (for [index (iterator.range 0 globals.len)]
      (match (& (array-ref globals.slots index))
        [(Global name _ _ _)
          (let
            [id : i64 (compiler-ir-symbol-id name)]
            (unless
              (ir_i64_i64_map.contains? (& shared) id)
              (ir_i64_i64_map.insert-ref! (&mut own) id 1)))]))
    own))

(define (compiler-ir-function-seq-defines-main?
  [functions : (& CompilerIrFunctionSeq)]) : bool
  (for [index (iterator.range 0 functions.len)]
    (match (& (array-ref functions.slots index))
      [(Function name _ _ _ _ _ _)
        (when (string.eq (compiler-ir-symbol-text name) "main") (return true))]))
  false)

;; The global cells that no other object can write, by symbol id: the defined cells
;; of a closed program. Every other cell can change by name or through an address
;; taken in a package, the stdlib or C, and no walk of this unit sees that. A unit
;; without `main` gets no cell at all, whether or not it holds a store: a program
;; compiled later can name each of its globals, and an instance of its own
;; `comptime` or generic function is compiled there too. The optimizer and the
;; register allocator both ask here before they call a cell unwritten.
(define (compiler-ir-own-cells
  [globals : (& CompilerIrGlobalSeq)]
  [functions : (& CompilerIrFunctionSeq)]
  [externs : (& CompilerIrExternSeq)]) : ir_i64_i64_map.Map
  (if (compiler-ir-function-seq-defines-main? functions)
    (compiler-ir-defined-cells globals externs)
    (ir_i64_i64_map.with-capacity 8)))

(define (compiler-ir-spmd-private-call-callee-error
  [functions : (& CompilerIrFunctionSeq)]
  [private-index : (& private-index ir_i64_i64_map.Map)]
  [caller : i64]
  [payload : (& CompilerIrInstrSpmdCallPayload)]) : String
  (let
    [slot : i64
      (match (ir_i64_i64_map.get
        (& private-index)
        (compiler-ir-symbol-id payload.callee))
        [(LookupFound found) found]
        [(LookupMissing) -1])]
    [problem : String
      (match (& payload.origin)
        [(Imported _)
          (if (>= slot 0)
            "imported call targets a same-program private helper"
            "")]
        [(Private private-box)
          (let
            [call-error : String
              (compiler-ir-spmd-private-call-error-ref
                payload
                (deref private-box))]
            (cond
              [(> (string.string-length call-error) 0) call-error]
              [(< slot 0)
                (str_cat.str-cat
                  "private SPMD call to @"
                  (compiler-ir-symbol-text payload.callee)
                  (if (compiler-ir-function-seq-names? functions payload.callee)
                    ": the callee has the ordinary ABI"
                    ": no same-program private helper has that name"))]
              [else
                (match (& (array-ref functions.slots slot))
                  [(Function _ _ _ _ _ function-abi _)
                    (match function-abi
                      [(SpmdPrivate helper-box)
                        (if (compiler-ir-spmd-private-abi-eq-ref?
                          (ast.ast-node-pool-reader-type-segment-bases)
                          (deref private-box)
                          (deref helper-box))
                          ""
                          (str_cat.str-cat
                            "private SPMD call to @"
                            (compiler-ir-symbol-text payload.callee)
                            ": the call's descriptor differs from the helper's"))]
                      [_
                        (str_cat.str-cat
                          "private SPMD call to @"
                          (compiler-ir-symbol-text payload.callee)
                          ": the callee has the ordinary ABI")])])]))])]
    (if (= (string.string-length problem) 0)
      ""
      (str_cat.str-cat "in @" (compiler-ir-symbol-text caller) ": " problem))))

(define (compiler-ir-spmd-private-instr-seq-error
  [functions : (& CompilerIrFunctionSeq)]
  [private-index : (& private-index ir_i64_i64_map.Map)]
  [caller : i64]
  [instrs : (& CompilerIrInstrSeq)]) : String
  (for [index (iterator.range 0 instrs.len)]
    (match (& (array-ref instrs.slots index))
      [(SpmdCall payload-box)
        (let
          [problem : String
            (compiler-ir-spmd-private-call-callee-error
              functions
              private-index
              caller
              (deref payload-box))]
          (when (> (string.string-length problem) 0) (return problem)))]
      [_ unit]))
  "")

(define (compiler-ir-spmd-private-block-list-error
  [functions : (& CompilerIrFunctionSeq)]
  [private-index : (& private-index ir_i64_i64_map.Map)]
  [caller : i64]
  [blocks : (& CompilerIrBlockList)]) : String
  (match blocks
    [(Array seq)
      (for [index (iterator.range 0 seq.len)]
        (match (& (array-ref seq.slots index))
          [(Block _ instrs)
            (let
              [problem : String
                (compiler-ir-spmd-private-instr-seq-error
                  functions
                  private-index
                  caller
                  instrs)]
              (when (> (string.string-length problem) 0) (return problem)))]))
      ""]))

;; Whole-program private SPMD ABI admission. Every private helper's descriptor
;; must match its own signature; every same-program call must pass its payload
;; check and carry a descriptor structurally equal to its callee's; an imported
;; call may not target a same-program private helper. Returns "" or the first
;; problem, prefixed with the function it was found in.
(define (compiler-ir-spmd-private-abi-program-error
  [functions : (& CompilerIrFunctionSeq)]) : String
  (let
    [private-index : ir_i64_i64_map.Map (ir_i64_i64_map.with-capacity 8)]
    (for [index (iterator.range 0 functions.len)]
      (match (& (array-ref functions.slots index))
        [(Function name params ret _ _ function-abi _)
          (match function-abi
            [(Ordinary) unit]
            [(ReturnStorage _) unit]
            [(SpmdPrivate private-box)
              (let
                [problem : String
                  (compiler-ir-spmd-private-abi-signature-error-ref
                    name
                    params
                    ret
                    (deref private-box))]
                (when (> (string.string-length problem) 0) (return problem)))
              (ir_i64_i64_map.insert-ref!
                (&mut private-index)
                (compiler-ir-symbol-id name)
                index)])]))
    (for [index (iterator.range 0 functions.len)]
      (match (& (array-ref functions.slots index))
        [(Function name _ _ _ blocks _ _)
          (let
            [problem : String
              (compiler-ir-spmd-private-block-list-error
                functions
                (& private-index)
                name
                blocks)]
            (when (> (string.string-length problem) 0) (return problem)))]))
    ""))

;; Compare segments without assembling temporary strings on every optimizer
;; integrity pass. The imported catalog is immutable; successful verification
;; should not change the optimizer's allocation schedule or generated assembly.
(define (compiler-ir-spmd-call-segment-eq-at?
  [text : (& text str)]
  [start : i64]
  [segment : (& str)]) : bool
  (let
    [length : i64 (string.string-length segment)]
    [text-length : i64 (string.string-length text)]
    [index : i64 0]
    (if (or (< start 0) (> (+ start length) text-length))
      false
      (begin
        (while (and
          (< index length)
          (=
            (string.string-ref text (+ start index))
            (string.string-ref segment index)))
          (+= index 1))
        (= index length)))))

(define (compiler-ir-spmd-call-signature-args-end
  [signature : (& signature str)]
  [args : (& args CompilerIrSpmdCallArgSeq)]
  [bases : i64]
  [position : i64]) : i64
  (for [index (iterator.range 0 args.len)]
    (match (array-ref args.slots index)
      [(Arg _ _ ty)
        (let
          [type-name : String (compiler-ir-type-name bases ty)]
          [next : i64 (+ position 1 (string.string-length type-name))]
          (if (and
            (compiler-ir-spmd-call-segment-eq-at? signature position " ")
            (compiler-ir-spmd-call-segment-eq-at?
              signature
              (+ position 1)
              (& type-name)))
            (set! position next)
            (return -1)))]))
  position)

(define (compiler-ir-spmd-call-signature-valid?
  [signature : (& signature str)]
  [payload : (& payload CompilerIrInstrSpmdCallPayload)]) : bool
  (let
    [bases : i64 (ast.ast-node-pool-reader-type-segment-bases)]
    [end : i64
      (compiler-ir-spmd-call-signature-args-end
        signature
        (& payload.args)
        bases
        3)]
    [result-type : String
      (match payload.result
        [(Unit) "unit"]
        [(Value _ _ ty) (compiler-ir-type-name bases ty)])]
    (and
      (compiler-ir-spmd-call-segment-eq-at? signature 0 "(->")
      (compiler-ir-spmd-call-segment-eq-at? signature end " ")
      (compiler-ir-spmd-call-segment-eq-at? signature (+ end 1) (& result-type))
      (compiler-ir-spmd-call-segment-eq-at?
        signature
        (+ end 1 (string.string-length result-type))
        ")")
      (=
        (string.string-length signature)
        (+ end 2 (string.string-length result-type))))))

(define (compiler-ir-spmd-call-args-code-valid-from?
  [code : (& str)]
  [args : (& args CompilerIrSpmdCallArgSeq)]) : bool
  (for [index (iterator.range 0 args.len)]
    (match (array-ref args.slots index)
      [(Arg class _ _)
        (unless
          (=
            (string.string-ref code index)
            (match class
              [(Uniform) 'u']
              [_ 'v']))
          (return false))
        unit]))
  true)

;; Return an empty error when the call payload agrees with the descriptor its
;; origin carries: a same-program call's private ABI, or an imported call's
;; selected catalog row. This deliberately uses only the owned IR descriptor
;; and call payload, never loader/TLCI state. Whether a private call's
;; descriptor is its callee's is a whole-program question, answered by
;; `compiler-ir-spmd-private-abi-program-error`.
(define (compiler-ir-spmd-call-descriptor-error
  [payload : (& payload CompilerIrInstrSpmdCallPayload)]) : String
  (match (& payload.origin)
    [(Private abi) (compiler-ir-spmd-private-call-error-ref payload abi)]
    [(Imported selected)
      (let
        [backend : String
          (match payload.backend
            [(Scalar) "scalar"]
            [(Sse2) "sse2"]
            [(Avx2) "avx2"]
            [(Avx512) "avx512"])]
        (if (and
          (> (string.string-length (& selected.package-owner)) 0)
          (> (string.string-length (& selected.package-version)) 0)
          (> (string.string-length (& selected.canonical-helper)) 0)
          (compiler-ir-spmd-call-signature-valid?
            (& selected.signature)
            payload)
          (string.eq (& selected.abi) "spmd-call-v2")
          (string.eq (& selected.backend) (& backend))
          (or
            (and (string.eq (& backend) "scalar") (= payload.lanes 1))
            (and
              (string.eq (& backend) "sse2")
              (or
                (= payload.lanes 2)
                (= payload.lanes 4)
                (= payload.lanes 8)
                (= payload.lanes 16)))
            (and
              (string.eq (& backend) "avx512")
              (or
                (= payload.lanes 8)
                (= payload.lanes 16)
                (= payload.lanes 32)
                (= payload.lanes 64))))
          (= selected.lanes payload.lanes)
          (= (string.string-length (& selected.args)) payload.args.len)
          (compiler-ir-spmd-call-args-code-valid-from?
            (& selected.args)
            (& payload.args))
          (string.eq
            (& selected.result)
            (match (& payload.result)
              [(Unit) "unit"]
              [(Value _ class _)
                (match class
                  [(Uniform) "u"]
                  [_ "v"])]))
          (or
            (= selected.index-param -1)
            (and
              (>= selected.index-param 0)
              (< selected.index-param payload.args.len)
              (match (& (array-ref payload.args.slots selected.index-param))
                [(Arg class _ ty)
                  (and
                    (match class
                      [(Varying) true]
                      [_ false])
                    (match ty
                      [(I64) true]
                      [_ false]))])))
          (=
            (string.string-length (& selected.link-symbol))
            (+
              4
              (string.string-length (compiler-ir-symbol-text payload.callee))))
          (compiler-ir-spmd-call-segment-eq-at?
            (& selected.link-symbol)
            0
            "_tl_")
          (compiler-ir-spmd-call-segment-eq-at?
            (& selected.link-symbol)
            4
            (& (compiler-ir-symbol-text payload.callee))))
          ""
          (str_cat.str-cat
            "IR SPMD catalog descriptor mismatch for package "
            (& selected.package-owner)
            "@"
            (& selected.package-version)
            " helper "
            (& selected.canonical-helper))))]))

(defstruct CompilerIrInstrSeq
  (slots (__tl_dyn-array CompilerIrInstr))
  (len i64))

(defenum CompilerIrBlock
  (Block i64 CompilerIrInstrSeq))

(defstruct CompilerIrBlockSeq
  (slots (__tl_dyn-array CompilerIrBlock))
  (len i64))

;; A function body's blocks in order, as one dense sequence. Recursive walkers
;; match `compiler-ir-block-list-view` with slice patterns; builders push into a
;; `CompilerIrBlockBuilder`.
(defenum CompilerIrBlockList
  (Array CompilerIrBlockSeq))

(defenum CompilerIrParam
  (Param String ast.AstType i64))

;; Display name for the caller-owned slot selected by ReturnStorage.index.
;; Macro-built ordinary parameters may have the same display text.
(define (compiler-ir-hidden-sret-param-name) : String
  "$__sret")

;; A global initializer's hidden result pointer names the global's inline cell,
;; which every use of `&@g` also reaches: the same ABI slot, but never the
;; exclusive caller-provided object `$__sret` promises the optimizer.
(define (compiler-ir-global-init-sret-param-name) : String
  "$__sret_cell")

(defstruct CompilerIrParamSeq
  (slots (__tl_dyn-array CompilerIrParam))
  (len i64))

(defenum CompilerIrFunction
  (Function
    i64
    CompilerIrParamSeq
    ast.AstType
    i64
    CompilerIrBlockList
    CompilerIrFunctionAbi
    bool))

(defstruct CompilerIrFunctionSeq
  (slots (__tl_dyn-array CompilerIrFunction))
  (len i64))

;; Where a global's value lives. `Word` cells hold the value itself (a
;; scalar, a float, a one-word handle) or, for a register group, its words.
;; `Inline size align` cells ARE a memory-class aggregate: the symbol's address
;; is the aggregate's address, which `&@g` names. Static data (`StaticArray`, `Bytes`) is the cell's initial bytes; a
;; `Runtime` initializer writes the value through its leading hidden
;; result pointer.
(defenum CompilerIrGlobalStorage
  (Word)
  (Inline i64 i64))

(defenum CompilerIrGlobal
  (Global i64 ast.AstType CompilerIrGlobalInit CompilerIrGlobalStorage))

(defstruct CompilerIrGlobalSeq
  (slots (__tl_dyn-array CompilerIrGlobal))
  (len i64))

(defenum CompilerIrExtern
  ;; `name-id` is the resolved language-level identity and `source-name-id` is
  ;; its parser identity. `symbol-id` is the exact ABI/linker spelling interned
  ;; by the parser or generated-symbol owner. A non-function type declares
  ;; undefined data at that symbol. Defined cells belong to CompilerIrGlobal.
  ;; A data symbol of another TypeLisp object carries that global's storage,
  ;; so a read of an inline cell names its address; everything else is `Word`.
  (Extern
    i64
    i64
    String
    ast.AstType
    ast.AstExternAbi
    i64
    ast.AstExternLinkInputList
    bool
    CompilerIrReturnStorage
    bool
    CompilerIrGlobalStorage
    bool))

(defstruct CompilerIrExternSeq
  (slots (__tl_dyn-array CompilerIrExtern))
  (len i64))

(defenum CompilerIrProgram
  (Program
    CompilerIrGlobalSeq
    CompilerIrFunctionSeq
    CompilerIrExternSeq
    CompilerIrReturnStorageAuthority))

;; Canonical semantic evidence is owned separately from mutable IR assertions.
;; Only lowering's completed typed boundary captures this catalog. Text IR has
;; no authority; authored tests supply independent canonical fixture evidence.
(defstruct CompilerIrReturnStorageAuthorityData
  (stamp ast.AstTypePoolStamp)
  (intern-table i64)
  (intern-generation i64)
  (target i64)
  (catalog CompilerIrReturnStorageIndex))

(defenum CompilerIrReturnStorageAuthority
  (None)
  (Invalid String)
  (Captured (Box CompilerIrReturnStorageAuthorityData)))

(defstruct CompilerIrReturnStorageDeclaration
  (name i64)
  (signature ast.AstType)
  (c-abi? bool)
  (variadic? bool)
  (storage CompilerIrReturnStorage))

(defstruct CompilerIrLane
  (ids ir_i64_i64_map.Map)
  (intern-slots (__tl_dyn-array i32))
  (ir-slots (__tl_dyn-array i32)))

(define (ir-lane-empty) : CompilerIrLane
  (CompilerIrLane
    (ir_i64_i64_map.with-capacity 1)
    (__tl_make-array i32 0)
    (__tl_make-array i32 0)))

(define (ir-lane-put! [s : (&mut s (__tl_dyn-array i32))] [i : i64] [v : i32]) : unit
  (when
    (>= i (array-length s))
    (let
      [c : i64 (ir_i64_i64_map.round-capacity (+ i 1))]
      [b : (__tl_dyn-array i32) (__tl_make-array i32 c)]
      (for [k (iterator.range 0 (array-length s))]
        (set! (array-ref b k) (array-ref s k)))
      (set! (deref s) b)))
  (set! (array-ref s i) v))

(define (ir-lane-find [lane : (& lane CompilerIrLane)] [name : i64]) : i64
  (let
    [rel : i64 (- name (compiler-ir-symbol-base))]
    [slot : i64
      (cond
        [(< (cast name : u64) (cast (array-length lane.intern-slots) : u64))
          (cast (array-ref lane.intern-slots name) : i64)]
        [(< (cast rel : u64) (cast (array-length lane.ir-slots) : u64))
          (cast (array-ref lane.ir-slots rel) : i64)]
        [else 0])]
    (if (> slot 0)
      (- slot 2)
      (ir_i64_i64_map.get-value-or (& lane.ids) name -2))))

(define (ir-lane-set! [l : (&mut l CompilerIrLane)] [name : i64] [value : i64]) : unit
  (let
    [rel : i64 (- name (compiler-ir-symbol-base))]
    [v : i32 (cast (+ value 2) : i32)]
    (cond
      [(< (cast name : u64) (cast (ci.intern-pool-len) : u64))
        (ir-lane-put! (&mut l.intern-slots) name v)]
      [(< (cast rel : u64) (cast compiler-ir-symbol-count : u64))
        (ir-lane-put! (&mut l.ir-slots) rel v)]
      [else (ir_i64_i64_map.insert-ref! (&mut l.ids) name value)])))

(define (ir-lane-clone [lane : (& CompilerIrLane)]) : CompilerIrLane
  (CompilerIrLane
    (ir_i64_i64_map.clone-map (& lane.ids))
    (clone.deep lane.intern-slots)
    (clone.deep lane.ir-slots)))

;; A catalog belongs to the program revision from which it was built. These
;; are declarations, never cached call-site proofs: operands and storage are
;; checked again against the current function when a declaration is consumed.
(defstruct CompilerIrReturnStorageIndex
  (names CompilerIrLane)
  (declarations (__tl_dyn-array CompilerIrReturnStorageDeclaration))
  (len i64)
  (type-count i64)
  (problem String))

(define (compiler-ir-return-storage-index-empty) : CompilerIrReturnStorageIndex
  (CompilerIrReturnStorageIndex
    (ir-lane-empty)
    (__tl_make-array CompilerIrReturnStorageDeclaration 0)
    0
    -1
    ""))

(define (compiler-ir-type-pool-count [pools : ast.AstNodePoolContext]) : i64
  (match (ast.ast-node-pool-context-type-stamp pools)
    [(ast.AstMaybeTypePoolStamp.Some stamp) stamp.count]
    [(ast.AstMaybeTypePoolStamp.No) -1]))

(define (compiler-ir-return-storage-type-id-valid?
  [bases : i64]
  [count : i64]
  [id : i64]
  [budget : (&mut budget i64)]
  [depth : i64]) : bool
  (and
    (>= id 0)
    (< id count)
    (compiler-ir-return-storage-type-valid?
      bases
      count
      (ast.ast-type-segment-bases-get bases id)
      budget
      depth)))

(define (compiler-ir-return-storage-type-list-valid?
  [bases : i64]
  [count : i64]
  [items : (& items ast.AstTypeList)]
  [budget : (&mut budget i64)]
  [depth : i64]) : bool
  (let
    [i : i64 0]
    (if (or (< items.len 0) (> items.len (array-length items.slots)))
      false
      (begin
        (while (< i items.len)
          (unless
            (compiler-ir-return-storage-type-id-valid?
              bases
              count
              (array-ref items.slots i)
              budget
              depth)
            (return false))
          (set! i (+ i 1)))
        true))))

;; Validate every referenced type id before equality/layout code can read it.
;; Work and depth limits make malformed cyclic or oversized metadata decline.
(define (compiler-ir-return-storage-type-valid?
  [bases : i64]
  [count : i64]
  [ty : ast.AstType]
  [budget : (&mut budget i64)]
  [depth : i64]) : bool
  (if (or (<= (deref budget) 0) (<= depth 0))
    false
    (begin
      (set! (deref budget) (- (deref budget) 1))
      (match ty
        [(ast.AstType.Func args result)
          (and
            (ast.ast-type-list-store-valid? bases args)
            (compiler-ir-return-storage-type-list-valid?
              bases
              count
              (& (ast.ast-type-list-from-store bases args))
              budget
              (- depth 1))
            (compiler-ir-return-storage-type-id-valid?
              bases
              count
              result
              budget
              (- depth 1)))]
        [(ast.AstType.Tuple items)
          (and
            (ast.ast-type-list-store-valid? bases items)
            (compiler-ir-return-storage-type-list-valid?
              bases
              count
              (& (ast.ast-type-list-from-store bases items))
              budget
              (- depth 1)))]
        [(ast.AstType.Array inner len)
          (and
            (>= len 0)
            (compiler-ir-return-storage-type-id-valid?
              bases
              count
              inner
              budget
              (- depth 1)))]
        [(ast.AstType.DynArray inner)
          (compiler-ir-return-storage-type-id-valid?
            bases
            count
            inner
            budget
            (- depth 1))]
        [(ast.AstType.Slice inner)
          (compiler-ir-return-storage-type-id-valid?
            bases
            count
            inner
            budget
            (- depth 1))]
        [(ast.AstType.Box inner)
          (compiler-ir-return-storage-type-id-valid?
            bases
            count
            inner
            budget
            (- depth 1))]
        [(ast.AstType.Ptr inner)
          (compiler-ir-return-storage-type-id-valid?
            bases
            count
            inner
            budget
            (- depth 1))]
        [(ast.AstType.MutPtr inner)
          (compiler-ir-return-storage-type-id-valid?
            bases
            count
            inner
            budget
            (- depth 1))]
        [(ast.AstType.Ref _ inner)
          (compiler-ir-return-storage-type-id-valid?
            bases
            count
            inner
            budget
            (- depth 1))]
        [(ast.AstType.MutRef _ inner)
          (compiler-ir-return-storage-type-id-valid?
            bases
            count
            inner
            budget
            (- depth 1))]
        [(ast.AstType.Region _ inner)
          (compiler-ir-return-storage-type-id-valid?
            bases
            count
            inner
            budget
            (- depth 1))]
        [(ast.AstType.CFunc inner _)
          (compiler-ir-return-storage-type-id-valid?
            bases
            count
            inner
            budget
            (- depth 1))]
        [_ true]))))

(define (compiler-ir-return-storage-c?
  [abi : (& abi CompilerIrReturnStorageAbi)]) : bool
  (match abi.convention
    [(CompilerIrReturnStorageConvention.SysV) true]
    [(CompilerIrReturnStorageConvention.Win64) true]
    [_ false]))

(define (compiler-ir-return-storage-type? [ty : (& ty ast.AstType)]) : bool
  (match ty
    [(ast.AstType.Struct _) true]
    [(ast.AstType.StructArgs _ _) true]
    [(ast.AstType.Enum _) true]
    [(ast.AstType.EnumArgs _ _) true]
    [(ast.AstType.Tuple _) true]
    [(ast.AstType.Array _ _) true]
    [(ast.AstType.DynArray _) true]
    ;; A Win64 C call returns a `String` through a pointer.
    [(ast.AstType.String) true]
    [_ false]))

;; Lowering retypes an inline aggregate storage pointer to the physical `u64`
;; word of a by-reference argument copy. This cast preserves the address,
;; unlike arbitrary casts, so storage proofs and stack colouring trace through
;; it.
(define (compiler-ir-storage-address-cast?
  [from : CompilerIrType]
  [to : CompilerIrType]) : bool
  (and
    (= to.bits 9)
    (let
      [from-ast : ast.AstType (ir-type-unpack from)]
      (compiler-ir-return-storage-type? (& from-ast)))))

(define (compiler-ir-return-storage-shape-error
  [bases : i64]
  [type-count : i64]
  [abi : (& abi CompilerIrReturnStorageAbi)]) : String
  (let
    [count : i64 (ast.ast-type-list-len abi.physical-params)]
    [budget : i64 4096]
    (cond
      [(or (< count 0) (> count (array-length abi.physical-params.slots)))
        "invalid return-storage physical parameter list"]
      [(not
          (and
            (compiler-ir-return-storage-type-valid?
              bases
              type-count
              (deref (& abi.output))
              (&mut budget)
              64)
            (compiler-ir-return-storage-type-valid?
              bases
              type-count
              (deref (& abi.physical-result))
              (&mut budget)
              64)
            (compiler-ir-return-storage-type-valid?
              bases
              type-count
              (deref (& abi.source-signature))
              (&mut budget)
              64)
            (compiler-ir-return-storage-type-list-valid?
              bases
              type-count
              abi.physical-params
              (&mut budget)
              64)))
        "invalid or excessive return-storage type metadata"]
      [(or (< abi.index 0) (>= abi.index count))
        "return-storage hidden argument index out of bounds"]
      [(or (< abi.bytes 0) (> abi.bytes 9223372036854775800))
        "return-storage byte extent out of bounds"]
      [(or
          (<= abi.alignment 0)
          (not (= (bit-and abi.alignment (- abi.alignment 1)) 0)))
        "return-storage alignment must be a positive power of two"]
      [(not (compiler-ir-return-storage-type? abi.output))
        "return-storage output must be an inline aggregate"]
      [(not
          (match (ast.ast-type-segment-bases-get
            bases
            (ast.ast-type-list-get
              abi.physical-params
              abi.index
              (ast.ast-type-id-fallback)))
            [(ast.AstType.U64) true]
            [_ false]))
        "return-storage hidden argument must have physical type u64"]
      [(and (compiler-ir-return-storage-c? abi) (not (= abi.index 0)))
        "C return-storage hidden argument must be first"]
      ;; One internal convention for nominal and structural results: the
      ;; hidden pointer leads the source arguments, after `__tl_env` for a
      ;; closure body.
      [(and
          (match abi.convention
            [(CompilerIrReturnStorageConvention.InternalLeading) true]
            [_ false])
          (> abi.index 1))
        "internal return-storage hidden argument must lead"]
      [else
        (match (& abi.source-signature)
          [(ast.AstType.Func _ result-id)
            (if (ast.ast-type-eq-with-seg-bases?
              bases
              (ast.ast-type-segment-bases-get bases result-id)
              (deref (& abi.output)))
              (if (match (& abi.physical-result)
                [(ast.AstType.U64) true]
                [_
                  (and
                    (not (compiler-ir-return-storage-c? abi))
                    (ast.ast-type-eq-with-seg-bases?
                      bases
                      (deref (& abi.physical-result))
                      (deref (& abi.output))))])
                ""
                "return-storage physical result does not return its address")
              "return-storage source result differs from output type")]
          [_ "return-storage requires a function source signature"])])))

(define (compiler-ir-return-storage-function-error
  [bases : i64]
  [type-count : i64]
  [params : (& params CompilerIrParamSeq)]
  [result : ast.AstType]
  [abi : (& abi CompilerIrReturnStorageAbi)]) : String
  (let
    [problem (compiler-ir-return-storage-shape-error bases type-count abi)]
    (if (> (string.string-length problem) 0)
      problem
      (compiler-ir-return-storage-definition-error
        bases
        type-count
        params
        result
        abi))))

;; Compare a shape-checked declaration with the function that implements it.
(define (compiler-ir-return-storage-definition-error
  [bases : i64]
  [type-count : i64]
  [params : (& params CompilerIrParamSeq)]
  [result : ast.AstType]
  [abi : (& abi CompilerIrReturnStorageAbi)]) : String
  (let
    [budget : i64 4096]
    [i : i64 0]
    (cond
      [(compiler-ir-return-storage-c? abi)
        "internal function declares a foreign return-storage convention"]
      [(or (< params.len 0) (> params.len (array-length params.slots)))
        "invalid return-storage definition parameter list"]
      [(not
          (compiler-ir-return-storage-type-valid?
            bases
            type-count
            result
            (&mut budget)
            64))
        "invalid return-storage definition result type"]
      [(!= params.len (ast.ast-type-list-len abi.physical-params))
        "return-storage physical parameter count differs from definition"]
      [(not
          (ast.ast-type-eq-with-seg-bases?
            bases
            result
            (deref (& abi.physical-result))))
        "return-storage physical result differs from definition"]
      [else
        (while (< i params.len)
          (begin
            (match (compiler-ir-param-seq-borrow params i)
              [(CompilerIrParam.Param _ ty _)
                (unless
                  (compiler-ir-return-storage-type-valid?
                    bases
                    type-count
                    ty
                    (&mut budget)
                    64)
                  (return "invalid return-storage definition parameter type"))
                (unless
                  (ast.ast-type-eq-with-seg-bases?
                    bases
                    ty
                    (ast.ast-type-segment-bases-get
                      bases
                      (ast.ast-type-list-get
                        abi.physical-params
                        i
                        (ast.ast-type-id-fallback))))
                  (return
                    "return-storage physical parameter differs from definition"))])
            (set! i (+ i 1))))
        ""])))

;; Several modules may declare the same foreign symbol (for example stdlib
;; arena hooks and the compiler's own intern runtime). Identical declarations
;; denote one entity and are recorded once. Any disagreement, or a repeated
;; definition, is conflicting evidence: the identity is withdrawn and the whole
;; catalog reports a problem, so no storage permission survives for it.
(define (compiler-ir-return-storage-index-add!
  [bases : i64]
  [index : (&mut index CompilerIrReturnStorageIndex)]
  [declaration : CompilerIrReturnStorageDeclaration]) : unit
  (let
    [name : i64 declaration.name]
    [position : i64 index.len]
    [at : i64 (ir-lane-find (& index.names) name)]
    (if (!= at -2)
      (unless
        (and
          (>= at 0)
          (< at index.len)
          declaration.c-abi?
          (compiler-ir-return-storage-declaration-equal?
            bases
            (& (array-ref index.declarations at))
            (& declaration)))
        (begin
          (ir-lane-set! (&mut index.names) name -1)
          (set!
            index.problem
            (str_cat.str-cat
              "conflicting return-storage declarations of @"
              (compiler-ir-symbol-text name)))))
      (begin
        (ir-lane-set! (&mut index.names) name position)
        (set! (array-ref index.declarations position) declaration)
        (set! index.len (+ position 1))))))

(define (compiler-ir-return-storage-abi-equal?
  [bases : i64]
  [left : (& left CompilerIrReturnStorageAbi)]
  [right : (& right CompilerIrReturnStorageAbi)]) : bool
  (let
    [count : i64 (ast.ast-type-list-len left.physical-params)]
    [i : i64 0]
    (and
      (= left.index right.index)
      (= left.bytes right.bytes)
      (= left.alignment right.alignment)
      (string.eq
        (compiler-ir-return-storage-convention-render
          (deref (& left.convention)))
        (compiler-ir-return-storage-convention-render
          (deref (& right.convention))))
      (ast.ast-type-eq-with-seg-bases?
        bases
        (deref (& left.output))
        (deref (& right.output)))
      (ast.ast-type-eq-with-seg-bases?
        bases
        (deref (& left.physical-result))
        (deref (& right.physical-result)))
      (ast.ast-type-eq-with-seg-bases?
        bases
        (deref (& left.source-signature))
        (deref (& right.source-signature)))
      (= count (ast.ast-type-list-len right.physical-params))
      (begin
        (while (< i count)
          (unless
            (ast.ast-type-eq-with-seg-bases?
              bases
              (ast.ast-type-segment-bases-get
                bases
                (ast.ast-type-list-get
                  left.physical-params
                  i
                  (ast.ast-type-id-fallback)))
              (ast.ast-type-segment-bases-get
                bases
                (ast.ast-type-list-get
                  right.physical-params
                  i
                  (ast.ast-type-id-fallback))))
            (return false))
          (set! i (+ i 1)))
        true))))

(define (compiler-ir-return-storage-declaration-equal?
  [bases : i64]
  [left : (& left CompilerIrReturnStorageDeclaration)]
  [right : (& right CompilerIrReturnStorageDeclaration)]) : bool
  (and
    (= left.name right.name)
    (= left.c-abi? right.c-abi?)
    (= left.variadic? right.variadic?)
    (ast.ast-type-eq-with-seg-bases?
      bases
      (deref (& left.signature))
      (deref (& right.signature)))
    (match (& left.storage)
      [(CompilerIrReturnStorage.None)
        (match (& right.storage)
          [(CompilerIrReturnStorage.None) true]
          [(CompilerIrReturnStorage.Some _) false])]
      [(CompilerIrReturnStorage.Some left-abi)
        (match (& right.storage)
          [(CompilerIrReturnStorage.None) false]
          [(CompilerIrReturnStorage.Some right-abi)
            (compiler-ir-return-storage-abi-equal? bases left-abi right-abi)])])))

;; Call only after validating the complete declared type against its live pool.
;; An extern CFunc is a data symbol whose value has this C function signature;
;; retain the outer kind in the declaration so a direct call cannot borrow its
;; indirect-only contract.
(define (compiler-ir-return-storage-foreign-signature
  [bases : i64]
  [signature : ast.AstType]) : ast.AstType
  (match (& signature)
    [(ast.AstType.CFunc inner _) (ast.ast-type-segment-bases-get bases inner)]
    [_ signature]))

;; Whether the declared type of an extern and its return storage describe one
;; physical signature. The type of a C extern leaves out the hidden pointer and
;; keeps the source result; that of external data is a source `CFunc`.
(define (compiler-ir-return-storage-extern-matches?
  [bases : i64]
  [signature : (& ast.AstType)]
  [decl : (& CompilerIrReturnStorageAbi)]) : bool
  (match signature
    [(ast.AstType.CFunc source _)
      (and
        (compiler-ir-return-storage-c? decl)
        (ast.ast-type-eq-with-seg-bases?
          bases
          (ast.ast-type-segment-bases-get bases source)
          (deref (& decl.source-signature))))]
    [(ast.AstType.Func params ret-id)
      (let
        [hidden : i64
          (if (compiler-ir-return-storage-c? decl)
            1
            0)]
        [listed : ast.AstTypeList (ast.ast-type-list-from-store bases params)]
        [ret : ast.AstType (ast.ast-type-segment-bases-get bases ret-id)]
        (and
          (= (+ listed.len hidden) decl.physical-params.len)
          (ast.ast-type-eq-with-seg-bases?
            bases
            ret
            (if (= hidden 1)
              (deref (& decl.output))
              (deref (& decl.physical-result))))
          (all? [i (iterator.range 0 listed.len)]
            (ast.ast-type-eq-with-seg-bases?
              bases
              (ast.ast-type-segment-bases-get bases (array-ref listed.slots i))
              (ast.ast-type-segment-bases-get
                bases
                (array-ref decl.physical-params.slots (+ i hidden)))))))]
    [_ false]))

(define (compiler-ir-return-storage-index-claims
  [bases : i64]
  [type-count : i64]
  [functions : (& functions CompilerIrFunctionSeq)]
  [externs : (& externs CompilerIrExternSeq)]) : CompilerIrReturnStorageIndex
  (when
    (or
      (< functions.len 0)
      (< externs.len 0)
      (> functions.len (array-length functions.slots))
      (> externs.len (array-length externs.slots))
      (> functions.len (- 9223372036854775807 externs.len)))
    (let
      [invalid : CompilerIrReturnStorageIndex
        (compiler-ir-return-storage-index-empty)]
      (set! invalid.problem "invalid return-storage declaration tables")
      (return invalid)))
  (let
    [index : CompilerIrReturnStorageIndex
      (CompilerIrReturnStorageIndex
        (ir-lane-empty)
        (__tl_make-array
          CompilerIrReturnStorageDeclaration
          (+ functions.len externs.len))
        0
        type-count
        "")]
    [i : i64 0]
    (while (< i functions.len)
      (begin
        (match (compiler-ir-function-seq-borrow functions i)
          [(CompilerIrFunction.Function name params result _ _ abi _)
            (match abi
              [(CompilerIrFunctionAbi.ReturnStorage storage)
                (let
                  [declaration storage]
                  ;; Reconciliation compares nested types. Never publish an
                  ;; invalid shape, even in a catalog that records the error.
                  [shape
                    (compiler-ir-return-storage-shape-error
                      bases
                      type-count
                      declaration)]
                  (unless
                    (= (string.string-length shape) 0)
                    (set! index.problem shape)
                    (return index))
                  (let
                    [problem : String
                      (compiler-ir-return-storage-definition-error
                        bases
                        type-count
                        params
                        result
                        declaration)]
                    (unless
                      (= (string.string-length problem) 0)
                      (set! index.problem problem)))
                  (compiler-ir-return-storage-index-add!
                    bases
                    (&mut index)
                    (CompilerIrReturnStorageDeclaration
                      name
                      (deref (& declaration.source-signature))
                      false
                      false
                      (CompilerIrReturnStorage.Some
                        (box (clone-compiler-ir-return-storage-abi declaration))))))]
              [_
                (compiler-ir-return-storage-index-add!
                  bases
                  (&mut index)
                  (CompilerIrReturnStorageDeclaration
                    name
                    (ast.AstType.Unit)
                    false
                    false
                    (CompilerIrReturnStorage.None)))])])
        (set! i (+ i 1))))
    (set! i 0)
    (while (< i externs.len)
      (begin
        (match (compiler-ir-extern-seq-borrow externs i)
          [(CompilerIrExtern.Extern
              name
              _
              _
              signature
              abi
              _
              _
              provided
              storage
              body-available
              _
              _)
            ;; A provided export or available-externally body also has a
            ;; definition with this identity; the definition is authoritative
            ;; for internal calls.
            (unless
              (or provided body-available)
              (let
                [budget : i64 4096]
                (unless
                  (compiler-ir-return-storage-type-valid?
                    bases
                    type-count
                    signature
                    (&mut budget)
                    64)
                  (set! index.problem "invalid foreign signature type identity")
                  (return index))
                (match (& storage)
                  [(CompilerIrReturnStorage.None) unit]
                  [(CompilerIrReturnStorage.Some decl)
                    (let
                      [problem : String
                        (compiler-ir-return-storage-shape-error
                          bases
                          type-count
                          decl)]
                      (cond
                        [(> (string.string-length problem) 0)
                          (set! index.problem problem)
                          (return index)]
                        [(not
                            (and
                              (=
                                (ast.ast-extern-abi-c? (& abi))
                                (compiler-ir-return-storage-c? decl))
                              (compiler-ir-return-storage-extern-matches?
                                bases
                                (& signature)
                                decl)))
                          (set!
                            index.problem
                            (if (ast.ast-extern-abi-c? (& abi))
                              "return-storage differs from foreign declaration"
                              "return-storage differs from internal extern declaration"))]
                        [else unit]))])
                (let
                  [decl-signature : ast.AstType
                    (if (ast.ast-extern-abi-c? (& abi))
                      signature
                      (match (& storage)
                        [(CompilerIrReturnStorage.Some boxed)
                          (deref (& boxed.source-signature))]
                        [(CompilerIrReturnStorage.None) signature]))]
                  (compiler-ir-return-storage-index-add!
                    bases
                    (&mut index)
                    (CompilerIrReturnStorageDeclaration
                      name
                      decl-signature
                      (ast.ast-extern-abi-c? abi)
                      (ast.ast-extern-abi-c-varargs? abi)
                      (clone-compiler-ir-return-storage storage))))))])
        (set! i (+ i 1))))
    index))

;; Deep copy each declaration and its type arrays. An IR metadata edit must
;; never mutate the independent canonical evidence through a shared Box/list.
(define (compiler-ir-clone-return-storage-index
  [pools : ast.AstNodePoolContext]
  [source : (& source CompilerIrReturnStorageIndex)]) : CompilerIrReturnStorageIndex
  (let
    [bases : i64 (ast.ast-node-pool-context-type-segment-bases pools)]
    [out : CompilerIrReturnStorageIndex
      (CompilerIrReturnStorageIndex
        (ir-lane-empty)
        (ir-uninit CompilerIrReturnStorageDeclaration source.len)
        0
        source.type-count
        (string.copy source.problem))]
    [i : i64 0]
    (while (< i source.len)
      (let
        [item (& (array-ref source.declarations i))]
        (compiler-ir-return-storage-index-add!
          bases
          (&mut out)
          (CompilerIrReturnStorageDeclaration
            item.name
            ;; Canonical type IDs name the retained job-owned prefix.
            ;; Clone all owned enum/list/Box payloads, preserving those
            ;; IDs; appending remapped nodes here would mutate a snapshot
            ;; independently of the live producer's cursor.
            (deref (& item.signature))
            item.c-abi?
            item.variadic?
            (clone-compiler-ir-return-storage (& item.storage))))
        (set! i (+ i 1))))
    out))

;; Called only by the completed typed lowerer, or independently authored
;; fixtures. Its input is canonical ABI/layout evidence, never mutable claims
;; recovered from an arbitrary program at a coloring/verification boundary.
(define (compiler-ir-return-storage-authority-capture
  [pools : ast.AstNodePoolContext]
  [interns : (& interns ci.InternCompatState)]
  [target : i64]
  [canonical : (& canonical CompilerIrReturnStorageIndex)]) : CompilerIrReturnStorageAuthority
  (let
    [owned : CompilerIrReturnStorageIndex
      (compiler-ir-clone-return-storage-index pools canonical)]
    (match (ast.ast-node-pool-context-type-stamp pools)
      [(ast.AstMaybeTypePoolStamp.Some stamp)
        (CompilerIrReturnStorageAuthority.Captured
          (box
            (CompilerIrReturnStorageAuthorityData
              stamp
              (ci.intern-compat-state-table-id interns)
              (ci.intern-compat-state-generation interns)
              target
              owned)))]
      [(ast.AstMaybeTypePoolStamp.No)
        (CompilerIrReturnStorageAuthority.Invalid
          "unavailable return-storage type-pool owner")])))

(define (compiler-ir-clone-return-storage-authority
  [pools : ast.AstNodePoolContext]
  [authority : (& CompilerIrReturnStorageAuthority)]) : CompilerIrReturnStorageAuthority
  (match authority
    [(CompilerIrReturnStorageAuthority.None)
      (CompilerIrReturnStorageAuthority.None)]
    [(CompilerIrReturnStorageAuthority.Invalid problem)
      (CompilerIrReturnStorageAuthority.Invalid (string.copy problem))]
    [(CompilerIrReturnStorageAuthority.Captured data)
      (if (ast.ast-node-pool-context-type-stamp-valid? pools data.stamp)
        (compiler-ir-rehome-return-storage-authority pools data)
        (CompilerIrReturnStorageAuthority.Invalid
          "stale return-storage type-pool authority"))]))

;; The caller has established an identical canonical type-id prefix in this
;; destination pool, either the same live pool or the driver's types-only copy.
(define (compiler-ir-rehome-return-storage-authority
  [pools : ast.AstNodePoolContext]
  [data : (& data CompilerIrReturnStorageAuthorityData)]) : CompilerIrReturnStorageAuthority
  (let
    [owned : CompilerIrReturnStorageIndex
      (compiler-ir-clone-return-storage-index pools data.catalog)]
    (match (ast.ast-node-pool-context-type-stamp pools)
      [(ast.AstMaybeTypePoolStamp.Some stamp)
        (CompilerIrReturnStorageAuthority.Captured
          (box
            (CompilerIrReturnStorageAuthorityData
              stamp
              data.intern-table
              data.intern-generation
              data.target
              owned)))]
      [(ast.AstMaybeTypePoolStamp.No)
        (CompilerIrReturnStorageAuthority.Invalid
          "unavailable return-storage type-pool owner")])))

;; The driver copies the canonical type pool in ID order before retiring the
;; frontend owner. Check that complete stamped prefix before rebinding evidence
;; to the new owner; a same-sized unrelated pool is insufficient.
(define (compiler-ir-return-storage-authority-after-type-copy
  [old : ast.AstNodePoolContext]
  [next : ast.AstNodePoolContext]
  [authority : (& CompilerIrReturnStorageAuthority)]) : CompilerIrReturnStorageAuthority
  (match authority
    [(CompilerIrReturnStorageAuthority.None)
      (CompilerIrReturnStorageAuthority.None)]
    [(CompilerIrReturnStorageAuthority.Invalid problem)
      (CompilerIrReturnStorageAuthority.Invalid (string.copy problem))]
    [(CompilerIrReturnStorageAuthority.Captured data)
      (let
        [i : i64 0]
        [bases : i64 (ast.ast-node-pool-context-type-segment-bases next)]
        (unless
          (ast.ast-node-pool-context-type-stamp-valid? old data.stamp)
          (return
            (CompilerIrReturnStorageAuthority.Invalid
              "stale return-storage type-pool authority")))
        (match (ast.ast-node-pool-context-type-stamp next)
          [(ast.AstMaybeTypePoolStamp.No)
            (return
              (CompilerIrReturnStorageAuthority.Invalid
                "unavailable return-storage destination pool"))]
          [(ast.AstMaybeTypePoolStamp.Some stamp)
            (when
              (< stamp.count data.stamp.count)
              (return
                (CompilerIrReturnStorageAuthority.Invalid
                  "incomplete return-storage destination prefix")))])
        (while (< i data.stamp.count)
          (unless
            (ast.ast-type-eq-with-seg-bases?
              bases
              (ast.ast-node-pool-context-type-get old i)
              (ast.ast-node-pool-context-type-get next i))
            (return
              (CompilerIrReturnStorageAuthority.Invalid
                "mismatching return-storage destination prefix")))
          (set! i (+ i 1)))
        (compiler-ir-rehome-return-storage-authority next data))]))

(define (compiler-ir-program-after-type-copy
  [old : ast.AstNodePoolContext]
  [next : ast.AstNodePoolContext]
  [program : CompilerIrProgram]) : CompilerIrProgram
  (match program
    [(CompilerIrProgram.Program globals functions externs authority)
      (CompilerIrProgram.Program
        globals
        functions
        externs
        (compiler-ir-return-storage-authority-after-type-copy
          old
          next
          authority))]))

;; Missing evidence preserves declaration shape for diagnostics but strips the
;; storage-reuse permission. Matching a current name alone is never sufficient.
(define (compiler-ir-return-storage-index-reconcile
  [bases : i64]
  [claims : CompilerIrReturnStorageIndex]
  [canonical : (& canonical CompilerIrReturnStorageIndex)]) : CompilerIrReturnStorageIndex
  (let
    [i : i64 0]
    (when
      (> (string.string-length canonical.problem) 0)
      (set!
        claims.problem
        (str_cat.str-cat
          "invalid canonical return-storage catalog: "
          (string.copy canonical.problem))))
    (while (< i claims.len)
      (let
        [claim (& (array-ref claims.declarations i))]
        [permission : CompilerIrReturnStorage (CompilerIrReturnStorage.None)]
        [at : i64 (ir-lane-find (& canonical.names) claim.name)]
        (when
          (and (>= at 0) (< at canonical.len))
          (let
            [original (& (array-ref canonical.declarations at))]
            (when
              (and
                (= original.c-abi? claim.c-abi?)
                (ast.ast-type-eq-with-seg-bases?
                  bases
                  (deref (& original.signature))
                  (deref (& claim.signature))))
              (match (& original.storage)
                [(CompilerIrReturnStorage.Some expected)
                  (match (& claim.storage)
                    [(CompilerIrReturnStorage.Some actual)
                      (if (compiler-ir-return-storage-abi-equal?
                        bases
                        expected
                        actual)
                        (set!
                          permission
                          (CompilerIrReturnStorage.Some
                            (box
                              (clone-compiler-ir-return-storage-abi expected))))
                        (set!
                          claims.problem
                          "return-storage ABI differs from canonical lowering evidence"))]
                    [(CompilerIrReturnStorage.None) unit])]
                [(CompilerIrReturnStorage.None) unit]))))
        (set! (array-ref claims.declarations i).storage permission)
        (set! i (+ i 1))))
    claims))

;; Legacy/raw IR has no canonical evidence and therefore never grants reuse.
(define (compiler-ir-return-storage-index-build
  [_bases : i64]
  [_functions : (& functions CompilerIrFunctionSeq)]
  [_externs : (& externs CompilerIrExternSeq)]) : CompilerIrReturnStorageIndex
  (compiler-ir-return-storage-index-empty))

(define (compiler-ir-return-storage-index-authorized
  [pools : ast.AstNodePoolContext]
  [interns : (& interns ci.InternCompatState)]
  [target : i64]
  [functions : (& functions CompilerIrFunctionSeq)]
  [externs : (& externs CompilerIrExternSeq)]
  [authority : (& authority CompilerIrReturnStorageAuthority)]) : CompilerIrReturnStorageIndex
  (let
    [bases : i64 (ast.ast-node-pool-context-type-segment-bases pools)]
    [empty : CompilerIrReturnStorageIndex
      (compiler-ir-return-storage-index-empty)]
    [canonical
      (match authority
        [(CompilerIrReturnStorageAuthority.None) (& empty)]
        [(CompilerIrReturnStorageAuthority.Invalid problem)
          (set! empty.problem (string.copy problem))
          (return empty)]
        [(CompilerIrReturnStorageAuthority.Captured data)
          (unless
            (and
              (= data.intern-table (ci.intern-compat-state-table-id interns))
              (=
                data.intern-generation
                (ci.intern-compat-state-generation interns)))
            (set! empty.problem "stale return-storage source-name authority")
            (return empty))
          (unless
            (ast.ast-node-pool-context-type-stamp-valid? pools data.stamp)
            (set! empty.problem "stale return-storage type-pool authority")
            (return empty))
          (unless
            (or (< target 0) (= target data.target))
            (set! empty.problem "return-storage authority target mismatch")
            (return empty))
          (& data.catalog)])]
    (compiler-ir-return-storage-index-reconcile
      bases
      (compiler-ir-return-storage-index-claims
        bases
        (compiler-ir-type-pool-count pools)
        functions
        externs)
      canonical)))

;; `word-counts` maps each key to a dense 6-word row in `class-masks`:
;; [count, class, stable, header, header-free, flags]; flags bit 0 marks stable known.
(defstruct CompilerIrRepresentationIndex
  (word-counts ir_i64_i64_map.Map)
  (class-masks (__tl_dyn-array i64))
  (stable-word-masks i64)
  (header-word-masks unit)
  (header-free-word-masks unit)
  (return-storage CompilerIrReturnStorageIndex)
  ;; Declared types of the program being emitted. Empty until the backend builds
  ;; its program index.
  (global-types CompilerIrGlobalTypes))

;; Symbol id -> declared type of every global cell, defined here or by another
;; object.
(defenum CompilerIrGlobalTypes
  (Empty)
  (Dense CompilerIrLane (__tl_dyn-array ast.AstType)))

(define (compiler-ir-global-types-build
  [globals : (& CompilerIrGlobalSeq)]
  [externs : (& CompilerIrExternSeq)]) : CompilerIrGlobalTypes
  (let
    [count : i64 (+ globals.len externs.len)]
    (if (= count 0)
      Empty
      (let
        [ids : CompilerIrLane (ir-lane-empty)]
        [types : (__tl_dyn-array ast.AstType) (ir-uninit ast.AstType count)]
        (for [index (iterator.range 0 externs.len)]
          (match (compiler-ir-extern-seq-borrow externs index)
            [(Extern name _ _ ty _ _ _ _ _ _ _ _)
              (set! (array-ref types index) ty)
              (ir-lane-set! (&mut ids) (compiler-ir-symbol-id name) index)]))
        (for [index (iterator.range 0 globals.len)]
          (match (compiler-ir-global-seq-borrow globals index)
            [(Global name ty _ _)
              (let
                [slot : i64 (+ externs.len index)]
                (set! (array-ref types slot) ty)
                (ir-lane-set! (&mut ids) (compiler-ir-symbol-id name) slot))]))
        (Dense ids types)))))

(defenum CompilerIrRepresentationKind
  (KnownOneWord)
  (RegisterGroup i64 i64)
  (Unknown))

(define (compiler-ir-representation-index-empty) : CompilerIrRepresentationIndex
  (CompilerIrRepresentationIndex
    (ir_i64_i64_map.with-capacity 1)
    (__tl_make-array i64 0)
    0
    unit
    unit
    (compiler-ir-return-storage-index-empty)
    (Empty)))

(define (compiler-ir-clone-representation-index
  [pools : ast.AstNodePoolContext]
  [index : (& index CompilerIrRepresentationIndex)]) : CompilerIrRepresentationIndex
  (CompilerIrRepresentationIndex
    (ir_i64_i64_map.clone-map (& index.word-counts))
    (clone.deep index.class-masks)
    index.stable-word-masks
    unit
    unit
    (compiler-ir-clone-return-storage-index pools (& index.return-storage))
    (Empty)))

(define (cir-rep-field
  [index : (& index CompilerIrRepresentationIndex)]
  [key : i64]
  [field : i64]
  [fallback : i64]) : i64
  (match (ir_i64_i64_map.get (& index.word-counts) key)
    [(LookupFound row) (array-ref index.class-masks (+ (* row 6) field))]
    [(LookupMissing) fallback]))

(define (cir-rep-write-row!
  [index : (&mut index CompilerIrRepresentationIndex)]
  [key : i64]) : i64
  (match (ir_i64_i64_map.get (& index.word-counts) key)
    [(LookupFound row) row]
    [(LookupMissing)
      (let
        [row : i64 (ir_i64_i64_map.len (& index.word-counts))]
        [at : i64 (* row 6)]
        [needed : i64 (+ at 6)]
        [cap : i64 (array-length index.class-masks)]
        (when
          (> needed cap)
          (let
            [doubled : i64 (* cap 2)]
            [next-cap : i64
              (if (< doubled 48)
                48
                doubled)]
            [next : (__tl_dyn-array i64) (__tl_make-array i64 next-cap)]
            (for [index-pos (iterator.range 0 at)]
              (set!
                (array-ref next index-pos)
                (array-ref index.class-masks index-pos)))
            (set! index.class-masks next)))
        (set! (array-ref index.class-masks at) -1)
        (set! (array-ref index.class-masks (+ at 1)) 0)
        (set! (array-ref index.class-masks (+ at 2)) 0)
        (set! (array-ref index.class-masks (+ at 3)) 0)
        (set! (array-ref index.class-masks (+ at 4)) 0)
        (set! (array-ref index.class-masks (+ at 5)) 0)
        (ir_i64_i64_map.insert-ref! (&mut index.word-counts) key row)
        row)]))

(define (compiler-ir-representation-index-stable-mask-known?
  [index : (& index CompilerIrRepresentationIndex)]
  [key : i64]) : bool
  (!= (bit-and (cir-rep-field index key 5 0) 1) 0))

(define (compiler-ir-representation-index-stable-mask
  [index : (& index CompilerIrRepresentationIndex)]
  [key : i64]) : i64
  (cir-rep-field index key 2 0))

(define (compiler-ir-representation-index-set-stable-mask!
  [index : (&mut index CompilerIrRepresentationIndex)]
  [key : i64]
  [mask : i64]) : unit
  (let
    [row : i64 (cir-rep-write-row! index key)]
    (set! (array-ref index.class-masks (+ (* row 6) 2)) mask)
    (set!
      (array-ref index.class-masks (+ (* row 6) 5))
      (bit-or (array-ref index.class-masks (+ (* row 6) 5)) 1))))

(define (compiler-ir-representation-index-header-mask
  [index : (& index CompilerIrRepresentationIndex)]
  [key : i64]) : i64
  (cir-rep-field index key 3 0))

(define (compiler-ir-representation-index-set-header-mask!
  [index : (&mut index CompilerIrRepresentationIndex)]
  [key : i64]
  [mask : i64]) : unit
  (let
    [row : i64 (cir-rep-write-row! index key)]
    (set! (array-ref index.class-masks (+ (* row 6) 3)) mask)
    (set! index.stable-word-masks 1)))

(define (compiler-ir-representation-index-has-header-masks?
  [index : (& index CompilerIrRepresentationIndex)]) : bool
  (!= index.stable-word-masks 0))

(define (compiler-ir-representation-index-header-free-mask
  [index : (& index CompilerIrRepresentationIndex)]
  [key : i64]) : i64
  (cir-rep-field index key 4 0))

(define (compiler-ir-representation-index-set-header-free-mask!
  [index : (&mut index CompilerIrRepresentationIndex)]
  [key : i64]
  [mask : i64]) : unit
  (let
    [row : i64 (cir-rep-write-row! index key)]
    (set! (array-ref index.class-masks (+ (* row 6) 4)) mask)))

(define (compiler-ir-representation-index-kind-for-key
  [index : (& index CompilerIrRepresentationIndex)]
  [key : i64]) : CompilerIrRepresentationKind
  (match (ir_i64_i64_map.get (& index.word-counts) key)
    [(LookupMissing) Unknown]
    [(LookupFound row)
      (let
        [at : i64 (* row 6)]
        [count : i64 (array-ref index.class-masks at)]
        (cond
          [(= count 1) KnownOneWord]
          [(> count 1)
            (RegisterGroup count (array-ref index.class-masks (+ at 1)))]
          [else Unknown]))]))

(define (compiler-ir-representation-index-kind
  [type-segment-bases : i64]
  [index : (& index CompilerIrRepresentationIndex)]
  [ty : (& ast.AstType)]) : CompilerIrRepresentationKind
  (match (ast.ast-aggregate-type-key type-segment-bases ty)
    [(Some key) (compiler-ir-representation-index-kind-for-key index key)]
    [(None) Unknown]))

(define (compiler-ir-value-seq-empty) : CompilerIrValueSeq
  (CompilerIrValueSeq (__tl_make-array CompilerIrValue 0) 0))

(define (compiler-ir-value-seq1 [a : CompilerIrValue]) : CompilerIrValueSeq
  (CompilerIrValueSeq (__tl_make-array a) 1))

(define (compiler-ir-value-seq2 [a : CompilerIrValue] [b : CompilerIrValue]) : CompilerIrValueSeq
  (CompilerIrValueSeq
    (__tl_make-array
      (let
        [x a]
        x)
      b)
    2))

(define (compiler-ir-value-seq3
  [a : CompilerIrValue]
  [b : CompilerIrValue]
  [c : CompilerIrValue]) : CompilerIrValueSeq
  (CompilerIrValueSeq (__tl_make-array a b c) 3))

(define (compiler-ir-value-seq4
  [a : CompilerIrValue]
  [b : CompilerIrValue]
  [c : CompilerIrValue]
  [d : CompilerIrValue]) : CompilerIrValueSeq
  (CompilerIrValueSeq (__tl_make-array a b c d) 4))

(define (compiler-ir-value-seq-count [values : (& values CompilerIrValueSeq)]) : i64
  values.len)

(define (compiler-ir-value-seq-borrow
  [values : (& values CompilerIrValueSeq)]
  [index : i64]) : (& values CompilerIrValue)
  (& (array-ref values.slots index)))

;; A by-value shallow copy of the element, for the callers that still
;; need an owned value; it reads without a bounds check.
(define (compiler-ir-value-seq-ref
  [values : (& values CompilerIrValueSeq)]
  [index : i64]) : CompilerIrValue
  (array-ref values.slots index))

(define (compiler-ir-phi-input-seq-empty) : CompilerIrPhiInputSeq
  (CompilerIrPhiInputSeq
    (__tl_make-array CompilerIrPhiInput 0)
    (cast 0 : u32)
    (cast 0 : u32)))

(define (compiler-ir-phi-input-seq-prepend
  [value : CompilerIrValue]
  [label : i64]
  [rest : (& CompilerIrPhiInputSeq)]) : CompilerIrPhiInputSeq
  (let
    [rest-len : i64 (cast rest.len : i64)]
    [count : i64 (+ rest-len 1)]
    [slots : (__tl_dyn-array CompilerIrPhiInput)
      (ir-uninit CompilerIrPhiInput count)]
    (set! (array-ref slots 0) (CompilerIrPhiInput value label))
    (for [index (iterator.range 0 rest-len)]
      (set!
        (array-ref slots (+ index 1))
        (compiler-ir-phi-input-seq-ref rest index)))
    (CompilerIrPhiInputSeq slots (cast 0 : u32) (cast count : u32))))

(define (compiler-ir-phi-input-seq-count
  [inputs : (& inputs CompilerIrPhiInputSeq)]) : i64
  (cast inputs.len : i64))

(define (compiler-ir-phi-input-seq-borrow
  [inputs : (& inputs CompilerIrPhiInputSeq)]
  [index : i64]) : (& inputs CompilerIrPhiInput)
  (& (array-ref inputs.slots (+ (cast inputs.start : i64) index))))

;; A by-value shallow copy of the element, for the callers that still
;; need an owned value; it reads without a bounds check.
(define (compiler-ir-phi-input-seq-ref
  [inputs : (& inputs CompilerIrPhiInputSeq)]
  [index : i64]) : CompilerIrPhiInput
  (array-ref inputs.slots (+ (cast inputs.start : i64) index)))

;; Copy the visible inputs, preserving values and order while moving one edge.
;; A single allocation avoids the quadratic copying of recursive prepend.
(define (compiler-ir-phi-input-seq-relabel
  [inputs : (& CompilerIrPhiInputSeq)]
  [from-label : i64]
  [to-label : i64]) : CompilerIrPhiInputSeq
  (let
    [count : i64 (cast inputs.len : i64)]
    (if (<= count 0)
      (compiler-ir-phi-input-seq-empty)
      (let
        [slots : (__tl_dyn-array CompilerIrPhiInput)
          (ir-uninit CompilerIrPhiInput count)]
        (for [index (iterator.range 0 count)]
          (let
            [input (compiler-ir-phi-input-seq-ref inputs index)]
            (set!
              (array-ref slots index)
              (CompilerIrPhiInput
                input.value
                (if (= input.label from-label)
                  to-label
                  input.label)))))
        (CompilerIrPhiInputSeq slots (cast 0 : u32) inputs.len)))))

(define (compiler-ir-switch-case-seq1 [a : CompilerIrSwitchCase]) : CompilerIrSwitchCaseSeq
  (compiler-ir-switch-case-seq-of (__tl_make-array a) 1))

;; Two-operand __tl_make-array parses a bare first symbol as a type.
(define (compiler-ir-switch-case-seq2
  [a : CompilerIrSwitchCase]
  [b : CompilerIrSwitchCase]) : CompilerIrSwitchCaseSeq
  (compiler-ir-switch-case-seq-of
    (__tl_make-array
      (let
        [x a]
        x)
      b)
    2))

(define (compiler-ir-switch-case-seq3
  [a : CompilerIrSwitchCase]
  [b : CompilerIrSwitchCase]
  [c : CompilerIrSwitchCase]) : CompilerIrSwitchCaseSeq
  (compiler-ir-switch-case-seq-of (__tl_make-array a b c) 3))

(define (compiler-ir-switch-case-seq-count
  [cases : (& cases CompilerIrSwitchCaseSeq)]) : i64
  cases.len)

(define (compiler-ir-switch-case-seq-borrow
  [cases : (& cases CompilerIrSwitchCaseSeq)]
  [index : i64]) : (& cases CompilerIrSwitchCase)
  (when
    (or (< index 0) (>= index cases.len))
    (ci.intern-runtime-abort-string
      "tl: switch-case-seq-borrow index out of bounds\n"))
  (let
    [ptr : (Ptr CompilerIrSwitchCase)
      (unsafe
        (ptr-offset cases.data index))]
    (unsafe
      (ptr-read
        (ptr-cast (ptr-addr-of ptr) : (Ptr (& cases CompilerIrSwitchCase)))))))

(compiler-ir-dense-builder
  CompilerIrSwitchCase
  CompilerIrSwitchCaseBuilder
  CompilerIrSwitchCaseSeq
  compiler-ir-switch-case-builder
  exact-ptr
  _)

(define (compiler-ir-instr-seq-empty) : CompilerIrInstrSeq
  (CompilerIrInstrSeq (__tl_make-array CompilerIrInstr 0) 0))

(define (compiler-ir-instr-seq1 [first : CompilerIrInstr]) : CompilerIrInstrSeq
  (CompilerIrInstrSeq (__tl_make-array first) 1))

;; Two-operand __tl_make-array parses a bare first symbol as a type.
(define (compiler-ir-instr-seq2
  [first : CompilerIrInstr]
  [second : CompilerIrInstr]) : CompilerIrInstrSeq
  (CompilerIrInstrSeq
    (__tl_make-array
      (let
        [x first]
        x)
      second)
    2))

(define (compiler-ir-instr-seq3
  [first : CompilerIrInstr]
  [second : CompilerIrInstr]
  [third : CompilerIrInstr]) : CompilerIrInstrSeq
  (CompilerIrInstrSeq (__tl_make-array first second third) 3))

(define (compiler-ir-instr-seq4
  [first : CompilerIrInstr]
  [second : CompilerIrInstr]
  [third : CompilerIrInstr]
  [fourth : CompilerIrInstr]) : CompilerIrInstrSeq
  (CompilerIrInstrSeq (__tl_make-array first second third fourth) 4))

(define (compiler-ir-instr-seq5
  [first : CompilerIrInstr]
  [second : CompilerIrInstr]
  [third : CompilerIrInstr]
  [fourth : CompilerIrInstr]
  [fifth : CompilerIrInstr]) : CompilerIrInstrSeq
  (CompilerIrInstrSeq (__tl_make-array first second third fourth fifth) 5))

;: The var whose frame home `instr` hands out the address of: the storage of an
;: `addr_of` or the value of a `lend`. -1 for every other instruction, and for a
;: `lend` of a constant, which has no var.
(define (compiler-ir-instr-home-var [instr : (& instr CompilerIrInstr)]) : i64
  (match instr
    [(or (AddrOf _ var _ _) (Lend _ (Var var) _)) var]
    [_ -1]))

;: The extent in 8-byte words of the frame object whose address `instr` forms, or
;: 0 when it forms none. The type says what the object holds, not how large it is.
(define (compiler-ir-object-words [instr : (& CompilerIrInstr)]) : i64
  (match instr
    [(AddrOf _ _ words _) words]
    [_ 0]))

;: The most bytes one function's frame can take. Its slots are addressed through a
;: signed 32-bit displacement; the MiB below 2 GiB is for saved registers and
;: incoming stack arguments.
(define compiler-ir-frame-limit : i64
  2146435072)

(define (compiler-ir-frame-limit-message) : String
  (str_cat.str-cat
    "the locals of this function need more than "
    (string.int->string compiler-ir-frame-limit)
    " bytes of stack frame, the most its signed 32-bit offsets reach"))

(defmacro (compiler-ir-instr-seq-count [instrs : Expr]) : Expr
  `(__tl-project-field-name ,instrs "len"))

(defmacro (compiler-ir-instr-seq-empty? [instrs : Expr]) : Expr
  `(= (__tl-project-field-name ,instrs "len") 0))

;; A borrow of the element, bounds-checked against the slot storage. A `share`d
;; sequence's storage can be longer than its len, so callers still keep
;; 0 <= index < len. Do not hold the borrow across a write to the same slots: a
;; write made through a shallow copy of the sequence is invisible to the
;; checker, and the borrow would observe it.
(defmacro (compiler-ir-instr-seq-borrow [instrs : Expr] [index : i64]) : Expr
  `(& (array-ref (__tl-project-field-name ,instrs "slots") ,index)))

;; Moves the element out of a sequence the caller owns, leaving a placeholder
;; jump that nothing may read: the consuming rewrites of #9013 take an
;; instruction this way instead of copying it out of a view.
(define (compiler-ir-instr-seq-take!
  [instrs : (&mut instrs CompilerIrInstrSeq)]
  [index : i64]) : CompilerIrInstr
  (replace!
    (array-ref instrs.slots index)
    (CompilerIrInstr.Jump (compiler-ir-label-none))))

(define (compiler-ir-instr-loop-dst-or
  [instr : (& CompilerIrInstr)]
  [fallback : i64]) : i64
  (match instr
    [(or (Mov dst _ _) (Gep dst _ _ _) (Load dst _ _) (Cast dst _ _ _)
         (Bitcast dst _ _ _) (BinOp dst _ _ _ _) (UnOp dst _ _ _) (Phi dst _ _))
      dst]
    [_ fallback]))

(define (compiler-ir-instr-array-loop-dst-or
  [slots : (& (__tl_dyn-array CompilerIrInstr))]
  [index : i64]
  [fallback : i64]) : i64
  (compiler-ir-instr-loop-dst-or (& (array-ref slots index)) fallback))

(define (compiler-ir-instr-seq-loop-dst-or
  [instrs : CompilerIrInstrSeq]
  [index : i64]
  [fallback : i64]) : i64
  (compiler-ir-instr-loop-dst-or
    (compiler-ir-instr-seq-borrow instrs index)
    fallback))

(define (compiler-ir-instr-return? [instr : (& CompilerIrInstr)]) : bool
  (match instr
    [(Return _) true]
    [_ false]))

(define (compiler-ir-instr-bounds-check? [instr : (& CompilerIrInstr)]) : bool
  (match instr
    [(BoundsCheck _ _ _) true]
    [_ false]))

;; Frame-destroying tail transfers need this conservative function-wide guard.
;; AddrOf and Lend create a pointer to this frame. With neither producer, moves,
;; casts, projections and calls cannot acquire a pointer to this frame from valid
;; input IR. This does not prove arbitrary IR valid or validate unsafe
;; integer-to-pointer operations.
;; Keep the classification exhaustive: a new instruction must make an explicit
;; decision about exposing local storage before tail transfers can use it.
(define (compiler-ir-instr-exposes-frame? [instr : (& instr CompilerIrInstr)]) : bool
  (match instr
    [(CompilerIrInstr.AddrOf _ _ _storage-words _) true]
    [(CompilerIrInstr.Lend _ _ _) true]
    [(CompilerIrInstr.Mov _ _ _) false]
    [(CompilerIrInstr.Gep _ _ _ _) false]
    [(CompilerIrInstr.Load _ _ _) false]
    [(CompilerIrInstr.StoreOwned _ _ _) false]
    [(CompilerIrInstr.StorePtr _ _ _) false]
    [(CompilerIrInstr.CopyBytes _ _ _) false]
    [(CompilerIrInstr.BoundsCheck _ _ _) false]
    [(CompilerIrInstr.Cast _ _ _ _) false]
    [(CompilerIrInstr.Bitcast _ _ _ _) false]
    [(CompilerIrInstr.BinOp _ _ _ _ _) false]
    [(CompilerIrInstr.UnOp _ _ _ _) false]
    [(CompilerIrInstr.LaneId _ _ _) false]
    [(CompilerIrInstr.Splat _ _ _ _) false]
    [(CompilerIrInstr.VectorBinOp _) false]
    [(CompilerIrInstr.VectorUnOp _) false]
    [(CompilerIrInstr.VectorPrefix _) false]
    [(CompilerIrInstr.VectorReduce _ _ _ _ _) false]
    [(CompilerIrInstr.VectorCompare _) false]
    [(CompilerIrInstr.MaskBinOp _ _ _ _ _) false]
    [(CompilerIrInstr.MaskNot _ _ _) false]
    [(CompilerIrInstr.MaskReduce _ _ _ _) false]
    [(CompilerIrInstr.Select _) false]
    [(CompilerIrInstr.FloatMulAdd _) false]
    [(CompilerIrInstr.VectorLoad _ _ _ _ _) false]
    [(CompilerIrInstr.VectorStore _) false]
    [(CompilerIrInstr.PredicatedStore _) false]
    [(CompilerIrInstr.PredicatedLoad _) false]
    [(CompilerIrInstr.GatherLoad _) false]
    [(CompilerIrInstr.VectorShuffle _) false]
    [(CompilerIrInstr.VectorConvert _) false]
    [(CompilerIrInstr.TailMask _ _ _ _) false]
    [(CompilerIrInstr.EntryArgc _) false]
    [(CompilerIrInstr.EntryArgv _) false]
    [(CompilerIrInstr.EntryEnvp _) false]
    [(CompilerIrInstr.CpuId _ _ _ _) false]
    [(CompilerIrInstr.Xgetbv _ _) false]
    [(CompilerIrInstr.Syscall _ _) false]
    [(CompilerIrInstr.Call _ _ _ _) false]
    [(CompilerIrInstr.CallIndirect _) false]
    [(CompilerIrInstr.CallIndirectC _) false]
    [(CompilerIrInstr.CallCAbiStoreResult _) false]
    [(CompilerIrInstr.CallIndirectCAbiStoreResult _) false]
    [(CompilerIrInstr.SpmdCall _) false]
    [(CompilerIrInstr.TailCall _ _ _) false]
    [(CompilerIrInstr.Store _ _ _) false]
    [(CompilerIrInstr.Jump _) false]
    [(CompilerIrInstr.Branch _ _ _) false]
    [(CompilerIrInstr.TotalEnumBranch _ _ _) false]
    [(CompilerIrInstr.Return _) false]
    [(CompilerIrInstr.Phi _ _ _) false]
    [(CompilerIrInstr.Pack _ _ _) false]
    [(CompilerIrInstr.Word _ _ _ _) false]
    [(CompilerIrInstr.TailCallIndirect _ _ _) false]
    [(CompilerIrInstr.Switch _ _ _ _ _) false]
    [(CompilerIrInstr.TotalEnumSwitch _ _ _ _ _) false]))

(define (compiler-ir-instrs-expose-frame?
  [instrs : (& instrs CompilerIrInstrSeq)]) : bool
  (if (or (< instrs.len 0) (> instrs.len (array-length instrs.slots)))
    true
    (let
      [index : i64 0]
      (while (< index instrs.len)
        (when
          (compiler-ir-instr-exposes-frame? (& (array-ref instrs.slots index)))
          (return true))
        (set! index (+ index 1)))
      false)))

(define (compiler-ir-block-exposes-frame? [block : (& block CompilerIrBlock)]) : bool
  (match block
    [(CompilerIrBlock.Block _ instrs) (compiler-ir-instrs-expose-frame? instrs)]))

;; Inspect logical entries directly, without converting or cloning block lists.
;; Invalid sequence lengths deny tail transfer before any slot is accessed.
(define (compiler-ir-blocks-expose-frame?
  [blocks : (& blocks CompilerIrBlockList)]) : bool
  (match blocks
    [(CompilerIrBlockList.Array seq)
      (if (or (< seq.len 0) (> seq.len (array-length seq.slots)))
        true
        (let
          [index : i64 0]
          (while (< index seq.len)
            (when
              (compiler-ir-block-exposes-frame? (& (array-ref seq.slots index)))
              (return true))
            (set! index (+ index 1)))
          false))]))

;; Var ids a frame address may have reached, one dense mark per function-local
;; id, grown on demand. Membership is an indexed load instead of a hash probe.
(defstruct CompilerIrFrameDerived
  (marks (__tl_dyn-array bool)))

(define (compiler-ir-frame-derived-new) : CompilerIrFrameDerived
  (CompilerIrFrameDerived (__tl_make-array bool 64)))

(define (compiler-ir-frame-derived?
  [derived : (& derived CompilerIrFrameDerived)]
  [id : i64]) : bool
  (and
    (>= id 0)
    (< id (array-length derived.marks))
    (array-ref derived.marks id)))

(define (compiler-ir-frame-derived-add!
  [derived : (&mut derived CompilerIrFrameDerived)]
  [id : i64]) : unit
  (when
    (>= id 0)
    (let
      [cap : i64 (array-length derived.marks)]
      (when
        (>= id cap)
        (let
          [next-cap : i64
            (if (> (* cap 2) id)
              (* cap 2)
              (+ id 1))]
          [grown : (__tl_dyn-array bool) (__tl_make-array bool next-cap)]
          (for [i (iterator.range 0 cap)]
            (set! (array-ref grown i) (array-ref derived.marks i)))
          (set! derived.marks grown))))
    (set! (array-ref derived.marks id) true)))

;; Whether a frame address this activation creates can outlive a frame-reusing
;; tail transfer, after LLVM's capture tracking. AddrOf and Lend create one;
;; Mov, Gep, Phi, casts and arithmetic derive more from one. A load, store or
;; copy through one (its address role), a branch on one and a bounds check of
;; one keep it in the frame. Every other use may carry it out of the
;; activation: a call or syscall argument, a stored, returned or packed value,
;; a vector operand. Without such a use, nothing the tail transfer leaves
;; behind can reach the reused frame. An invalid sequence answers true.
(define (compiler-ir-frame-instr-uses?
  [derived : (& derived CompilerIrFrameDerived)]
  [instr : (& CompilerIrInstr)]
  [uses : (&mut uses CompilerIrUseList)]
  [escape? : bool]) : bool
  (let
    [short : CompilerIrShortVarUses (compiler-ir-instr-short-var-uses instr)]
    (when
      (compiler-ir-short-var-uses-symbol-free? (& short))
      (let
        [derived? : bool
          (or
            (and
              (>= short.first 0)
              (compiler-ir-frame-derived? derived short.first))
            (and
              (>= short.second 0)
              (compiler-ir-frame-derived? derived short.second)))]
        ;; An escaping use also depends on its role. Consult the full walk
        ;; only when a short instruction has a derived operand.
        (when (or (not escape?) (not derived?)) (return derived?))))
    (set! uses.len 0)
    (compiler-ir-instr-uses-into! instr uses)
    (for [use (& uses)]
      (when
        (and
          (= use.kind (VarUse))
          (or
            (not escape?)
            (and (!= use.role (Address)) (!= use.role (Condition))))
          (compiler-ir-frame-derived? derived use.id))
        (return true)))
    false))

;; The destination a frame address flows into through this instruction, or -1.
(define (compiler-ir-frame-propagating-dst [instr : (& instr CompilerIrInstr)]) : i64
  (match instr
    [(or (CompilerIrInstr.Mov dst _ _) (CompilerIrInstr.Gep dst _ _ _)
         (CompilerIrInstr.Phi dst _ _) (CompilerIrInstr.Cast dst _ _ _)
         (CompilerIrInstr.Bitcast dst _ _ _) (CompilerIrInstr.BinOp dst _ _ _ _)
         (CompilerIrInstr.UnOp dst _ _ _))
      dst]
    [_ -1]))

(define (compiler-ir-block-seq-vars-escape?
  [seq : (& seq CompilerIrBlockSeq)]
  [derived : (&mut derived CompilerIrFrameDerived)]) : bool
  (let
    [blocks : (__tl_dyn-array bool) (__tl_make-array bool 0)]
    (compiler-ir-block-seq-note-escapes! seq derived (&mut blocks))))

;; Whether a var of `derived`, or an address derived from one, escapes. Marks in
;; `blocks`, one per block, those an escaping use is in; with no marks to fill
;; it stops at the first.
(define (compiler-ir-block-seq-note-escapes!
  [seq : (& seq CompilerIrBlockSeq)]
  [derived : (&mut derived CompilerIrFrameDerived)]
  [blocks : (&mut (__tl_dyn-array bool))]) : bool
  (let
    [found : bool false]
    [uses : CompilerIrUseList (compiler-ir-use-list-new)]
    [changed : bool true]
    (while changed
      (set! changed false)
      (for [b (iterator.range 0 seq.len)]
        (match (& (array-ref seq.slots b))
          [(CompilerIrBlock.Block _ instrs)
            (for [i (iterator.range 0 instrs.len)]
              (let
                [instr (compiler-ir-instr-seq-borrow instrs i)]
                [dst : i64 (compiler-ir-frame-propagating-dst instr)]
                (when
                  (and
                    (>= dst 0)
                    (not (compiler-ir-frame-derived? derived dst))
                    (compiler-ir-frame-instr-uses?
                      derived
                      instr
                      (&mut uses)
                      false))
                  (compiler-ir-frame-derived-add! derived dst)
                  (set! changed true))))])))
    (for [b (iterator.range 0 seq.len)]
      (match (& (array-ref seq.slots b))
        [(CompilerIrBlock.Block _ instrs)
          (for [i (iterator.range 0 instrs.len)]
            (let
              [instr (compiler-ir-instr-seq-borrow instrs i)]
              [dst : i64 (compiler-ir-frame-propagating-dst instr)]
              (when
                (and
                  (< dst 0)
                  (match instr
                    [(CompilerIrInstr.BoundsCheck _ _ _) false]
                    [_ true])
                  (compiler-ir-frame-instr-uses? derived instr (&mut uses) true))
                (when (= (array-length (deref blocks)) 0) (return true))
                (set! (array-ref (deref blocks) b) true)
                (set! found true))))]))
    found))

(define (compiler-ir-blocks-capture-frame?
  [blocks : (& blocks CompilerIrBlockList)]) : bool
  (match blocks
    [(CompilerIrBlockList.Array seq) (compiler-ir-block-seq-capture-frame? seq)]))

(define (compiler-ir-block-seq-capture-frame?
  [seq : (& seq CompilerIrBlockSeq)]) : bool
  (if (or (< seq.len 0) (> seq.len (array-length seq.slots)))
    true
    (let
      [derived : CompilerIrFrameDerived (compiler-ir-frame-derived-new)]
      ;; Without a producer nothing is derived and no use can escape.
      (and
        (compiler-ir-block-seq-frame-producers! seq (&mut derived))
        (compiler-ir-block-seq-vars-escape? seq (&mut derived))))))

;; Adds each var that holds a frame address this activation creates; whether
;; there is one.
(define (compiler-ir-block-seq-frame-producers!
  [seq : (& seq CompilerIrBlockSeq)]
  [derived : (&mut derived CompilerIrFrameDerived)]) : bool
  (let
    [produced? : bool false]
    (for [b (iterator.range 0 seq.len)]
      (match (& (array-ref seq.slots b))
        [(CompilerIrBlock.Block _ instrs)
          (for [i (iterator.range 0 instrs.len)]
            (match (& (array-ref instrs.slots i))
              [(or (CompilerIrInstr.AddrOf dst _ _ _)
                   (CompilerIrInstr.Lend dst _ _))
                (compiler-ir-frame-derived-add! derived dst)
                (set! produced? true)]
              [_ unit]))]))
    produced?))

;; Blocks a captured frame address may have reached: every block holding an
;; escaping use of one and every block a CFG path leads to from there. Each
;; block is pushed once.
(defstruct CompilerIrFrameWalk
  (marks (__tl_dyn-array bool))
  (stack (__tl_dyn-array i64))
  (depth i64)
  (unknown bool))

(define (compiler-ir-frame-walk-push!
  [walk : (&mut walk CompilerIrFrameWalk)]
  [index : i64]) : unit
  (unless
    (array-ref walk.marks index)
    (set! (array-ref walk.marks index) true)
    (set! (array-ref walk.stack walk.depth) index)
    (+= walk.depth 1)))

(define (compiler-ir-frame-walk-visit!
  [positions : (& positions ir_i64_i64_map.Map)]
  [walk : (&mut walk CompilerIrFrameWalk)]
  [label : i64]) : unit
  (match (ir_i64_i64_map.get positions label)
    [(ir_i64_i64_map.LookupFound at) (compiler-ir-frame-walk-push! walk at)]
    [(ir_i64_i64_map.LookupMissing) (set! walk.unknown true)]))

;; The per-site form of the guard above, after LLVM's tail-call marking: a
;; frame address can outlive the frame only once a use has carried it out, and
;; that state flows forward along CFG edges. Creating one is not enough: a home
;; takes its address in the entry block. A tail transfer in block `label` may
;; retire the frame when no escaping use is in that block and no block holding
;; one reaches it. An edge to an unknown label, an unknown `label` or an invalid
;; sequence answers true.
(define (compiler-ir-blocks-expose-frame-at?
  [blocks : (& blocks CompilerIrBlockList)]
  [label : i64]) : bool
  (compiler-ir-blocks-expose-frame-at-given?
    blocks
    (compiler-ir-blocks-frame-may-escape? blocks)
    label))

;; The whole-function half of compiler-ir-blocks-expose-frame-at?: some
;; instruction creates a frame address and some use may carry one out of the
;; activation. It depends only on `blocks`, so a caller asking for several
;; sites of one function may compute it once.
(define (compiler-ir-blocks-frame-may-escape?
  [blocks : (& blocks CompilerIrBlockList)]) : bool
  (and
    (compiler-ir-blocks-expose-frame? blocks)
    (compiler-ir-blocks-capture-frame? blocks)))

;; compiler-ir-blocks-expose-frame-at? with its whole-function half,
;; `may-escape?`, already computed for `blocks`.
(define (compiler-ir-blocks-expose-frame-at-given?
  [blocks : (& blocks CompilerIrBlockList)]
  [may-escape? : bool]
  [label : i64]) : bool
  (if (not may-escape?)
    false
    (match blocks
      [(CompilerIrBlockList.Array seq)
        (let
          [marks : (__tl_dyn-array bool)
            (compiler-ir-block-seq-frame-reach seq)]
          (for [index (iterator.range 0 seq.len)]
            (match (& (array-ref seq.slots index))
              [(CompilerIrBlock.Block block-label _)
                (when (= block-label label) (return (array-ref marks index)))]))
          true)])))

;; Per block of `seq`, whether a captured frame address may exist there: the walk of
;; compiler-ir-blocks-expose-frame-at?, for all sites of a function at once.
;; An edge to an unknown label marks every block.
(define (compiler-ir-block-seq-frame-reach [seq : (& seq CompilerIrBlockSeq)]) : (__tl_dyn-array
    bool)
  (let
    [count : i64 seq.len]
    [positions : ir_i64_i64_map.Map (ir_i64_i64_map.with-capacity count)]
    [walk : CompilerIrFrameWalk
      (CompilerIrFrameWalk
        (__tl_make-array bool count)
        (__tl_make-array i64 count)
        0
        false)]
    [derived : CompilerIrFrameDerived (compiler-ir-frame-derived-new)]
    [escapes : (__tl_dyn-array bool) (__tl_make-array bool count)]
    (compiler-ir-block-seq-frame-producers! seq (&mut derived))
    (compiler-ir-block-seq-note-escapes! seq (&mut derived) (&mut escapes))
    (for [index (iterator.range 0 count)]
      (match (& (array-ref seq.slots index))
        [(CompilerIrBlock.Block block-label _)
          (ir_i64_i64_map.insert-ref! (&mut positions) block-label index)]))
    (for [index (iterator.range 0 count)]
      (when
        (array-ref escapes index)
        (compiler-ir-frame-walk-push! (&mut walk) index)))
    (while (> walk.depth 0)
      (-= walk.depth 1)
      (match (& (array-ref seq.slots (array-ref walk.stack walk.depth)))
        [(CompilerIrBlock.Block _ instrs)
          (for [pos (iterator.range 0 instrs.len)]
            (compiler-ir-instr-visit-successors
              (& (array-ref instrs.slots pos))
              compiler-ir-frame-walk-visit!
              (& positions)
              (&mut walk)))]))
    (when
      walk.unknown
      (for [index (iterator.range 0 count)]
        (set! (array-ref walk.marks index) true)))
    walk.marks))

(define (compiler-ir-instr-seq-phi?
  [instrs : (& instrs CompilerIrInstrSeq)]
  [index : i64]) : bool
  (match (& (array-ref instrs.slots index))
    [(Phi _ _ _) true]
    [_ false]))

(define (compiler-ir-instr-seq-bounds-check?
  [instrs : (& instrs CompilerIrInstrSeq)]
  [index : i64]) : bool
  (match (& (array-ref instrs.slots index))
    [(BoundsCheck _ _ _) true]
    [_ false]))

(defenum CompilerIrInstrScalarFact
  (Other)
  (BinOp i64 CompilerIrBinOp CompilerIrValue CompilerIrValue ast.AstType)
  (Jump i64)
  (Branch CompilerIrValue i64 i64)
  (Phi i64 CompilerIrPhiInputSeq ast.AstType))

(define (compiler-ir-instr-scalar-fact [instr : CompilerIrInstr]) : CompilerIrInstrScalarFact
  (match instr
    [(BinOp dst op lhs rhs ty) (BinOp dst op lhs rhs (ir-type-unpack ty))]
    [(Jump target) (Jump target)]
    [(or (Branch cond yes no) (TotalEnumBranch cond yes no))
      (Branch cond yes no)]
    [(Phi dst inputs ty) (Phi dst inputs ty)]
    [_ (Other)]))

(define (compiler-ir-instr-seq-set!
  [instrs : (&mut instrs CompilerIrInstrSeq)]
  [index : i64]
  [instr : CompilerIrInstr]) : unit
  (set! (array-ref instrs.slots index) instr))

;; Does `instr` name the type of a safe array's data pointer? These three are the
;; only instructions that may (`opt-verify-elem-ptrs`).
(define (compiler-ir-instr-elem-ptr? [instr : (& CompilerIrInstr)]) : bool
  (match instr
    [(or (Load _ _ ty) (Word _ _ _ ty) (StorePtr _ _ ty))
      (match ty
        [(ElemPtr _) true]
        [_ false])]
    [_ false]))

;; `instr` with that type spelled `U64`, for the backend.
(define (compiler-ir-instr-erase-elem-ptr [instr : CompilerIrInstr]) : CompilerIrInstr
  (match instr
    [(Load dst src _) (Load dst src (U64))]
    [(StorePtr ptr value _) (StorePtr ptr value (U64))]
    [(Word dst group index _) (Word dst group index (U64))]
    [_ instr]))

(define (compiler-ir-block [label : i64] [instrs : CompilerIrInstrSeq]) : CompilerIrBlock
  (Block label instrs))

(defmacro (compiler-ir-block-seq-count [blocks : Expr]) : Expr
  `(__tl-project-field-name ,blocks "len"))

;; The same checked borrow and 0 <= index < len precondition as
;; compiler-ir-instr-seq-borrow.
(defmacro (compiler-ir-block-seq-borrow [blocks : Expr] [index : Expr]) : Expr
  `(& (array-ref (__tl-project-field-name ,blocks "slots") ,index)))

;; compiler-ir-instr-seq-take! for blocks: the placeholder is an empty block.
(define (compiler-ir-block-seq-take!
  [blocks : (&mut blocks CompilerIrBlockSeq)]
  [index : i64]) : CompilerIrBlock
  (replace!
    (array-ref blocks.slots index)
    (CompilerIrBlock.Block
      (compiler-ir-label-none)
      (compiler-ir-instr-seq-empty))))

(define (compiler-ir-block-list-empty) : CompilerIrBlockList
  (Array (CompilerIrBlockSeq (__tl_make-array CompilerIrBlock 0) 0)))

(define (compiler-ir-block-list-seq [blocks : CompilerIrBlockList]) : CompilerIrBlockSeq
  (match blocks
    [(Array seq) seq]))

;; The live blocks as a borrowed slice, for slice-pattern walkers.
(define (compiler-ir-block-list-view [list : (& list CompilerIrBlockList)]) : (&
    list
    (Slice CompilerIrBlock))
  (match list
    [(Array seq) (slice-view seq.slots 0 seq.len)]))

(define (compiler-ir-param-seq-empty) : CompilerIrParamSeq
  (CompilerIrParamSeq (__tl_make-array CompilerIrParam 0) 0))

(define (compiler-ir-param-seq-prepend
  [param : CompilerIrParam]
  [rest : CompilerIrParamSeq]) : CompilerIrParamSeq
  (let
    [count : i64 (+ 1 rest.len)]
    [slots : (__tl_dyn-array CompilerIrParam) (ir-uninit CompilerIrParam count)]
    (set! (array-ref slots 0) param)
    (for [index (iterator.range 0 rest.len)]
      (set!
        (array-ref slots (+ index 1))
        (owned_view.compiler-owned-element-view rest.slots index)))
    (CompilerIrParamSeq slots count)))

(define (compiler-ir-param-seq-append-one
  [params : CompilerIrParamSeq]
  [param : CompilerIrParam]) : CompilerIrParamSeq
  (let
    [count : i64 (+ params.len 1)]
    [slots : (__tl_dyn-array CompilerIrParam) (ir-uninit CompilerIrParam count)]
    (for [index (iterator.range 0 params.len)]
      (set!
        (array-ref slots index)
        (owned_view.compiler-owned-element-view params.slots index)))
    (set! (array-ref slots params.len) param)
    (CompilerIrParamSeq slots count)))

(define (compiler-ir-param-seq-count [params : (& params CompilerIrParamSeq)]) : i64
  params.len)

;; Keep the checked aggregate-array path used by the other dense IR families.
(define (compiler-ir-param-seq-borrow
  [params : (& params CompilerIrParamSeq)]
  [index : i64]) : (& params CompilerIrParam)
  (& (array-ref params.slots index)))

(define (compiler-ir-function-seq-empty) : CompilerIrFunctionSeq
  (CompilerIrFunctionSeq (__tl_make-array CompilerIrFunction 0) 0))

(define (compiler-ir-function-seq-count
  [functions : (& functions CompilerIrFunctionSeq)]) : i64
  functions.len)

;; Keep the checked array-ref path; aggregate enum array elements need the array macro,
;; as with instruction and block sequences.
(define (compiler-ir-function-seq-borrow
  [functions : (& functions CompilerIrFunctionSeq)]
  [index : i64]) : (& functions CompilerIrFunction)
  (& (array-ref functions.slots index)))

;; Moves the element out of a function sequence the caller owns, leaving a
;; placeholder empty function that nothing may read.
(define (compiler-ir-function-seq-take!
  [functions : (&mut functions CompilerIrFunctionSeq)]
  [index : i64]) : CompilerIrFunction
  (replace!
    (array-ref functions.slots index)
    (CompilerIrFunction.Function
      -1
      (compiler-ir-param-seq-empty)
      (ast.AstType.Unit)
      0
      (compiler-ir-block-list-empty)
      (CompilerIrFunctionAbi.Ordinary)
      false)))

;; Moves a function's body out of a sequence the caller owns, leaving an empty
;; block list; the signature stays in the slot for its other readers.
(define (compiler-ir-function-seq-take-blocks!
  [functions : (&mut functions CompilerIrFunctionSeq)]
  [index : i64]) : CompilerIrBlockList
  (match (compiler-ir-function-seq-take! functions index)
    [(Function name params ret vars blocks function-abi cold?)
      (set!
        (array-ref functions.slots index)
        (Function
          name
          params
          ret
          vars
          (compiler-ir-block-list-empty)
          function-abi
          cold?))
      blocks]))

(defstruct CompilerIrInstrBuilder
  (slots (__tl_dyn-array CompilerIrInstr))
  (len i64))

(defstruct CompilerIrValueBuilder
  (slots (__tl_dyn-array CompilerIrValue))
  (len i64))

(defstruct CompilerIrPhiInputBuilder
  (slots (__tl_dyn-array CompilerIrPhiInput))
  (len i64))

(defstruct CompilerIrBlockBuilder
  (slots (__tl_dyn-array CompilerIrBlock))
  (len i64))

(defstruct CompilerIrParamBuilder
  (slots (__tl_dyn-array CompilerIrParam))
  (len i64))

(defstruct CompilerIrFunctionBuilder
  (slots (__tl_dyn-array CompilerIrFunction))
  (len i64))

(defstruct CompilerIrGlobalBuilder
  (slots (__tl_dyn-array CompilerIrGlobal))
  (len i64))

(defstruct CompilerIrExternBuilder
  (slots (__tl_dyn-array CompilerIrExtern))
  (len i64))

(define (compiler-ir-builder-capacity [capacity : i64]) : i64
  (if (< capacity 1)
    1
    capacity))

(compiler-ir-dense-builder
  CompilerIrValue
  CompilerIrValueBuilder
  CompilerIrValueSeq
  compiler-ir-value-builder
  exact
  snapshot)

(define (compiler-ir-value-builder-append-seq!
  [builder : (&mut builder CompilerIrValueBuilder)]
  [values : (& CompilerIrValueSeq)]) : unit
  (let
    [index : i64 0]
    (while (< index values.len)
      (compiler-ir-value-builder-push!
        builder
        (compiler-ir-value-seq-ref values index))
      (set! index (+ index 1)))))

(define (compiler-ir-value-seq-prepend
  [value : (& CompilerIrValue)]
  [values : (& CompilerIrValueSeq)]) : CompilerIrValueSeq
  (let
    [builder : CompilerIrValueBuilder
      (compiler-ir-value-builder-with-capacity (+ values.len 1))]
    (compiler-ir-value-builder-push! (&mut builder) (deref value))
    (compiler-ir-value-builder-append-seq! (&mut builder) values)
    (compiler-ir-value-builder-to-seq builder)))

(define (compiler-ir-value-seq-append
  [head : (& CompilerIrValueSeq)]
  [tail : (& CompilerIrValueSeq)]) : CompilerIrValueSeq
  (let
    [builder : CompilerIrValueBuilder
      (compiler-ir-value-builder-with-capacity (+ head.len tail.len))]
    (compiler-ir-value-builder-append-seq! (&mut builder) head)
    (compiler-ir-value-builder-append-seq! (&mut builder) tail)
    (compiler-ir-value-builder-to-seq builder)))

(compiler-ir-dense-builder
  CompilerIrPhiInput
  CompilerIrPhiInputBuilder
  CompilerIrPhiInputSeq
  compiler-ir-phi-input-builder
  exact-offset
  _)

(compiler-ir-dense-builder
  CompilerIrInstr
  CompilerIrInstrBuilder
  CompilerIrInstrSeq
  compiler-ir-instr-builder
  share
  _)

(define (compiler-ir-instr-builder-new) : CompilerIrInstrBuilder
  ;; Seed for the common small block: optimizer IR blocks are short
  ;; (entry/guard/branch fragments), so 8 covers most without a grow and
  ;; keeps the transient padding small. Capacity is invisible to the final IR
  ;; (the escape clone right-sizes every seq).
  (compiler-ir-instr-builder-with-capacity 8))

(define (compiler-ir-instr-builder-append-seq-range!
  [builder : (&mut builder CompilerIrInstrBuilder)]
  [instrs : (&mut instrs CompilerIrInstrSeq)]
  [start : i64]
  [end : i64]) : unit
  (for [index (iterator.range start end)]
    (compiler-ir-instr-builder-push!
      builder
      (compiler-ir-instr-seq-take! instrs index))))

;; Clones `[start, end)` of a borrowed sequence into `builder`. A caller that
;; owns a source it no longer reads moves it with
;; `compiler-ir-instr-builder-append-seq-range!` instead.
(define (compiler-ir-instr-builder-clone-seq-range!
  [builder : (&mut builder CompilerIrInstrBuilder)]
  [instrs : (& instrs CompilerIrInstrSeq)]
  [start : i64]
  [end : i64]) : unit
  (for [index (iterator.range start end)]
    (compiler-ir-instr-builder-push!
      builder
      (clone-compiler-ir-instr (compiler-ir-instr-seq-borrow instrs index)))))

(compiler-ir-dense-builder
  CompilerIrBlock
  CompilerIrBlockBuilder
  CompilerIrBlockSeq
  compiler-ir-block-builder
  _
  _)

;; Open-addressed label -> block id table. Normal non-negative 32-bit labels
;; (`0 <= label <= 2^32 - 2`, `0 <= id <= 2^32 - 2`) pack into one 64-bit slot
;; `((label + 1) << 32) | (id + 1)` (zero is empty), eliminating dependent
;; `labels[id]` loads on lookup. Out-of-range labels fall back to `id + 1`
;; (high 32 bits zero) and disambiguate against `labels[id]`.
(define (compiler-ir-label-id-slot [label : i64] [mask : i64]) : i64
  (let
    [mixed : i64 (* label -7046029254386353131)]
    (bit-and (bit-xor mixed (cast (shr (cast mixed : u64) 29) : i64)) mask)))

(define (compiler-ir-label-id-packable? [label : i64]) : bool
  (< (cast label : u64) (cast 4294967295 : u64)))

;; Inserts `(label -> id)` into `slots`, preserving first-occurrence semantics.
;; Returns `true` if inserted, `false` if `label` was already present.
(define (compiler-ir-label-id-insert!
  [slots : (&mut slots (__tl_dyn-array i64))]
  [labels : (& labels (__tl_dyn-array i64))]
  [mask : i64]
  [label : i64]
  [id : i64]) : bool
  (let
    [slot : i64 (compiler-ir-label-id-slot label mask)]
    [packable? : bool
      (and
        (compiler-ir-label-id-packable? label)
        (compiler-ir-label-id-packable? id))]
    [want-hi : u64
      (if packable?
        (cast (+ label 1) : u64)
        (cast 0 : u64))]
    [packed : i64
      (if packable?
        (cast (bit-or (shl want-hi 32) (cast (+ id 1) : u64)) : i64)
        (+ id 1))]
    (while true
      (let
        [entry : u64 (cast (array-ref slots slot) : u64)]
        (when
          (= entry (cast 0 : u64))
          (set! (array-ref slots slot) packed)
          (return true))
        (when
          (and
            (= (shr entry 32) want-hi)
            (or packable? (= (array-ref labels (- (cast entry : i64) 1)) label)))
          (return false))
        (set! slot (bit-and (+ slot 1) mask)))))
  true)

;; The block id `label` maps to in `slots`, or -1 when it has none. The slot of
;; an out-of-range label has zero high bits, which no packable label looks for.
(define (compiler-ir-label-id-find
  [slots : (& slots (__tl_dyn-array i64))]
  [labels : (& labels (__tl_dyn-array i64))]
  [label : i64]) : i64
  (when (= (array-length slots) 0) (return -1))
  (unless
    (compiler-ir-label-id-packable? label)
    (return (compiler-ir-label-id-find-wide slots labels label)))
  (let
    [mask : i64 (- (array-length slots) 1)]
    [slot : i64 (compiler-ir-label-id-slot label mask)]
    [want : u64 (cast (+ label 1) : u64)]
    (while true
      (let
        [entry : u64 (cast (array-ref slots slot) : u64)]
        (when
          (= (shr entry 32) want)
          (return (- (cast (bit-and entry (cast 4294967295 : u64)) : i64) 1)))
        (when (= entry (cast 0 : u64)) (return -1))
        (set! slot (bit-and (+ slot 1) mask)))))
  -1)

(define (compiler-ir-label-id-find-wide
  [slots : (& slots (__tl_dyn-array i64))]
  [labels : (& labels (__tl_dyn-array i64))]
  [label : i64])
  (:cold) : i64
  (let
    [mask : i64 (- (array-length slots) 1)]
    [slot : i64 (compiler-ir-label-id-slot label mask)]
    (while true
      (let
        [entry : i64 (array-ref slots slot)]
        (when (= entry 0) (return -1))
        (when
          (and
            (= (shr (cast entry : u64) 32) (cast 0 : u64))
            (= (array-ref labels (- entry 1)) label))
          (return (- entry 1)))
        (set! slot (bit-and (+ slot 1) mask)))))
  -1)

(define (compiler-ir-block-builder-new) : CompilerIrBlockBuilder
  ;; Seed for the common small function: most lowered functions have four
  ;; or fewer blocks, so 4 covers them without a grow and keeps the transient
  ;; padding small. Capacity is invisible to the final IR (the escape clone
  ;; right-sizes every seq).
  (compiler-ir-block-builder-with-capacity 4))

(define (compiler-ir-block-builder-append-list!
  [builder : (&mut builder CompilerIrBlockBuilder)]
  [blocks : CompilerIrBlockList]) : unit
  (match blocks
    [(Array seq)
      (let
        [count : i64 seq.len]
        (for [index (iterator.range 0 count)]
          (compiler-ir-block-builder-push!
            builder
            (compiler-ir-block-seq-take! (&mut seq) index))))]))

;; Moves a block out of an owned backing array, leaving an empty placeholder.
(define (compiler-ir-block-array-take!
  [slots : (&mut slots (__tl_dyn-array CompilerIrBlock))]
  [index : i64]) : CompilerIrBlock
  (replace!
    (array-ref slots index)
    (CompilerIrBlock.Block
      (compiler-ir-label-none)
      (compiler-ir-instr-seq-empty))))

;; Moves `[start, end)` from an owned block sequence into `builder`.
(define (compiler-ir-block-builder-append-seq-range!
  [builder : (&mut builder CompilerIrBlockBuilder)]
  [blocks : (&mut blocks CompilerIrBlockSeq)]
  [start : i64]
  [end : i64]) : unit
  (for [index (iterator.range start end)]
    (compiler-ir-block-builder-push!
      builder
      (compiler-ir-block-seq-take! blocks index))))

(define (compiler-ir-block-builder-to-list [builder : CompilerIrBlockBuilder]) : CompilerIrBlockList
  (Array (CompilerIrBlockSeq builder.slots builder.len)))

;; Block-list literals expand to one builder and forward pushes, so each
;; expansion owns its storage. `carrier` is an unevaluated call whose arguments
;; are the blocks.
(defmacro (compiler-ir-blocks-push!
  [builder : Expr]
  [carrier : Expr]
  [index : Expr]) : unit
  (match index
    [(Expr.Int i)
      (match carrier
        [(Expr.Call _ blocks)
          (if (>= i (comptime.expr-list-length blocks))
            `unit
            `(begin
              (compiler-ir-block-builder-push!
                ,builder
                ,(comptime.expr-list-nth blocks i))
              (compiler-ir-blocks-push!
                ,builder
                ,carrier
                ,(comptime.expr-int (+ i 1)))))]
        [_ `unit])]
    [_ `unit]))

(defmacro (compiler-ir-blocks [blocks : CompilerIrBlock ...]) : CompilerIrBlockList
  `(let
    [blocks-builder
      (compiler-ir-block-builder-with-capacity
        ,(comptime.expr-int (comptime.expr-list-length blocks)))]
    (compiler-ir-blocks-push!
      (&mut blocks-builder)
      (__compiler-ir-blocks ,@blocks)
      0)
    (compiler-ir-block-builder-to-list blocks-builder)))

;; The blocks, in order, followed by every block of `tail`. The blocks are
;; evaluated first, in source order, then `tail` once.
(defmacro (compiler-ir-blocks-with-tail
  [tail : CompilerIrBlockList]
  [blocks : CompilerIrBlock ...]) : CompilerIrBlockList
  `(let
    [blocks-builder
      (compiler-ir-block-builder-with-capacity
        ,(comptime.expr-int (comptime.expr-list-length blocks)))]
    (compiler-ir-blocks-push!
      (&mut blocks-builder)
      (__compiler-ir-blocks ,@blocks)
      0)
    (compiler-ir-block-builder-append-list! (&mut blocks-builder) ,tail)
    (compiler-ir-block-builder-to-list blocks-builder)))

(compiler-ir-dense-builder
  CompilerIrParam
  CompilerIrParamBuilder
  CompilerIrParamSeq
  compiler-ir-param-builder
  share
  snapshot)

(compiler-ir-dense-builder
  CompilerIrFunction
  CompilerIrFunctionBuilder
  CompilerIrFunctionSeq
  compiler-ir-function-builder
  share
  snapshot)

(define (compiler-ir-function-builder-new) : CompilerIrFunctionBuilder
  (compiler-ir-function-builder-with-capacity 8))

(define (compiler-ir-function-builder-append-seq!
  [builder : (&mut builder CompilerIrFunctionBuilder)]
  [functions : CompilerIrFunctionSeq]) : unit
  (let
    [count : i64 functions.len]
    (for [index (iterator.range 0 count)]
      (compiler-ir-function-builder-push!
        builder
        (compiler-ir-function-seq-take! (&mut functions) index)))))

(define (compiler-ir-function-builder-from-seq
  [functions : CompilerIrFunctionSeq]) : CompilerIrFunctionBuilder
  (let
    [builder : CompilerIrFunctionBuilder
      (compiler-ir-function-builder-with-capacity functions.len)]
    (compiler-ir-function-builder-append-seq! (&mut builder) functions)
    builder))

(define (compiler-ir-function-seq1 [func : CompilerIrFunction]) : CompilerIrFunctionSeq
  (let
    [slots (__tl_make-array CompilerIrFunction 1)]
    (set! (array-ref slots 0) func)
    (CompilerIrFunctionSeq slots 1)))

(define (compiler-ir-function-seq-prepend
  [func : CompilerIrFunction]
  [functions : CompilerIrFunctionSeq]) : CompilerIrFunctionSeq
  (let
    [builder : CompilerIrFunctionBuilder
      (compiler-ir-function-builder-with-capacity (+ functions.len 1))]
    (compiler-ir-function-builder-push! (&mut builder) func)
    (compiler-ir-function-builder-append-seq! (&mut builder) functions)
    (compiler-ir-function-builder-to-seq builder)))

(define (compiler-ir-global-seq-empty) : CompilerIrGlobalSeq
  (CompilerIrGlobalSeq (__tl_make-array CompilerIrGlobal 0) 0))

(compiler-ir-dense-builder
  CompilerIrGlobal
  CompilerIrGlobalBuilder
  CompilerIrGlobalSeq
  compiler-ir-global-builder
  share
  snapshot-seq)

(define (compiler-ir-global-builder-from-seq
  [globals : (& CompilerIrGlobalSeq)]) : CompilerIrGlobalBuilder
  (let
    [builder : CompilerIrGlobalBuilder
      (compiler-ir-global-builder-with-capacity globals.len)]
    (compiler-ir-global-builder-copy-range!
      (&mut builder.slots)
      (& globals.slots)
      globals.len)
    (set! builder.len globals.len)
    builder))

(define (compiler-ir-extern-seq-empty) : CompilerIrExternSeq
  (CompilerIrExternSeq (__tl_make-array CompilerIrExtern 0) 0))

(define (compiler-ir-extern-seq1 [a : CompilerIrExtern]) : CompilerIrExternSeq
  (let
    [slots (__tl_make-array CompilerIrExtern 1)]
    (set! (array-ref slots 0) a)
    (CompilerIrExternSeq slots 1)))

(define (compiler-ir-extern-seq2 [a : CompilerIrExtern] [b : CompilerIrExtern]) : CompilerIrExternSeq
  (let
    [slots (__tl_make-array CompilerIrExtern 2)]
    (set! (array-ref slots 0) a)
    (set! (array-ref slots 1) b)
    (CompilerIrExternSeq slots 2)))

(define (compiler-ir-extern-seq4
  [a : CompilerIrExtern]
  [b : CompilerIrExtern]
  [c : CompilerIrExtern]
  [d : CompilerIrExtern]) : CompilerIrExternSeq
  (let
    [slots (__tl_make-array CompilerIrExtern 4)]
    (set! (array-ref slots 0) a)
    (set! (array-ref slots 1) b)
    (set! (array-ref slots 2) c)
    (set! (array-ref slots 3) d)
    (CompilerIrExternSeq slots 4)))

(define (compiler-ir-global-seq-count
  [globals : (& globals CompilerIrGlobalSeq)]) : i64
  globals.len)

(define (compiler-ir-global-seq-borrow
  [globals : (& globals CompilerIrGlobalSeq)]
  [index : i64]) : (& globals CompilerIrGlobal)
  (& (array-ref globals.slots index)))

;; Moves the element out of a global sequence the caller owns, leaving a
;; placeholder empty global that nothing may read.
(define (compiler-ir-global-seq-take!
  [globals : (&mut globals CompilerIrGlobalSeq)]
  [index : i64]) : CompilerIrGlobal
  (replace!
    (array-ref globals.slots index)
    (CompilerIrGlobal.Global
      -1
      (ast.AstType.Unit)
      (Const (Unit))
      (CompilerIrGlobalStorage.Word))))

(compiler-ir-dense-builder
  CompilerIrExtern
  CompilerIrExternBuilder
  CompilerIrExternSeq
  compiler-ir-extern-builder
  _
  snapshot-seq)

(define (compiler-ir-extern-builder-from-seq
  [externs : (& CompilerIrExternSeq)]) : CompilerIrExternBuilder
  (let
    [builder : CompilerIrExternBuilder
      (compiler-ir-extern-builder-with-capacity externs.len)]
    (compiler-ir-extern-builder-copy-range!
      (&mut builder.slots)
      (& externs.slots)
      externs.len)
    (set! builder.len externs.len)
    builder))

;; What a call of an extern with `declared` parameters passes. The declared type
;; leaves out a hidden result pointer of C and the tail of a variadic call.
(define (compiler-ir-extern-passed-types
  [type-segment-bases : i64]
  [declared : ast.AstTypeList]
  [abi : (& ast.AstExternAbi)]
  [storage : (& CompilerIrReturnStorage)]) : ast.AstTypeList
  (match abi
    [(CVarargsTyped (Tuple passed))
      (ast.ast-type-list-from-store type-segment-bases passed)]
    [_
      (match storage
        [(Some physical)
          (ast.ast-type-list-slice (& physical.physical-params) 0)]
        [(None) declared])]))

(define (compiler-ir-extern-seq-count
  [externs : (& externs CompilerIrExternSeq)]) : i64
  externs.len)

(define (compiler-ir-extern-seq-borrow
  [externs : (& externs CompilerIrExternSeq)]
  [index : i64]) : (& externs CompilerIrExtern)
  (& (array-ref externs.slots index)))

(define (compiler-ir-extern-default-id
  [name-id : i64]
  [name : String]
  [ty : ast.AstType]) : CompilerIrExtern
  (Extern
    name-id
    name-id
    name
    ty
    (C)
    name-id
    (ast.ast-extern-link-input-list-new)
    false
    (CompilerIrReturnStorage.None)
    false
    (CompilerIrGlobalStorage.Word)
    false))

;; Moves the element out of an extern sequence the caller owns, leaving a
;; placeholder default extern that nothing may read.
(define (compiler-ir-extern-seq-take!
  [externs : (&mut externs CompilerIrExternSeq)]
  [index : i64]) : CompilerIrExtern
  (replace!
    (array-ref externs.slots index)
    (compiler-ir-extern-default-id -1 "" (ast.AstType.Unit))))

(define (compiler-ir-clone-spmd-backend [backend : (& CompilerIrSpmdBackend)]) : CompilerIrSpmdBackend
  (match backend
    [(Scalar) (Scalar)]
    [(Sse2) (Sse2)]
    [(Avx2) (Avx2)]
    [(Avx512) (Avx512)]))

(define (compiler-ir-clone-spmd-value-class
  [class : (& CompilerIrSpmdValueClass)]) : CompilerIrSpmdValueClass
  (match class
    [(Uniform) (Uniform)]
    [(Varying) (Varying)]
    [(Mask) (Mask)]))

(define (compiler-ir-clone-spmd-call-arg
  [pools : ast.AstNodePoolContext]
  [arg : (& CompilerIrSpmdCallArg)]) : CompilerIrSpmdCallArg
  (match arg
    [(Arg class value ty)
      (Arg
        (compiler-ir-clone-spmd-value-class class)
        value
        (compiler-ir-clone-type-ref pools ty))]))

(define (compiler-ir-clone-spmd-call-arg-seq-fill
  [pools : ast.AstNodePoolContext]
  [src : (& (__tl_dyn-array CompilerIrSpmdCallArg))]
  [dst : (&mut dst (__tl_dyn-array CompilerIrSpmdCallArg))]
  [index : i64]
  [count : i64]) : unit
  (unless
    (>= index count)
    (set!
      (array-ref dst index)
      (compiler-ir-clone-spmd-call-arg pools (& (array-ref src index))))
    (compiler-ir-clone-spmd-call-arg-seq-fill pools src dst (+ index 1) count)))

(define (compiler-ir-clone-spmd-call-arg-seq
  [pools : ast.AstNodePoolContext]
  [seq : (& CompilerIrSpmdCallArgSeq)]) : CompilerIrSpmdCallArgSeq
  ;; A full IR clone must also deep-clone AstType. Keep this representation
  ;; traversal explicit instead of pretending the value-only SPMD mapper can
  ;; preserve metadata here.
  (let
    [count : i64 seq.len]
    [dst : (__tl_dyn-array CompilerIrSpmdCallArg)
      (ir-uninit CompilerIrSpmdCallArg count)]
    (compiler-ir-clone-spmd-call-arg-seq-fill
      pools
      (& seq.slots)
      (&mut dst)
      0
      count)
    (CompilerIrSpmdCallArgSeq dst count)))

(define (compiler-ir-clone-spmd-call-result
  [pools : ast.AstNodePoolContext]
  [result : (& CompilerIrSpmdCallResult)]) : CompilerIrSpmdCallResult
  (match result
    [(Unit) (Unit)]
    [(Value dst class ty)
      (Value
        dst
        (compiler-ir-clone-spmd-value-class class)
        (compiler-ir-clone-type-ref pools ty))]))

;; Deep-clone a (flattened) AstType into the CURRENT arena. The builtin
;; clone$AstType copies the i64 ty-pool child ids verbatim, which only SHARES the
;; source's ty-pool nodes. That breaks the per-function optimizer arena
;; escape: a type pushed during optimization lives in the scratch arena, so a
;; shared id dangles once the scratch is rewound. Re-pushing each child here puts
;; the cloned subtree's nodes in the (enclosing) arena current during the escape
;; clone, so the escaped function owns valid type nodes after the rewind.
;; Variants without i64 children (nullary, and the String/lifetime-carrying named
;; types) have no ty-pool ids, so the builtin clone is correct for them.
(define (compiler-ir-clone-type-memo
  [pools : ast.AstNodePoolContext]
  [memo : (&mut memo ir_i64_i64_map.Map)]
  [ty : (& ast.AstType)]) : ast.AstType
  (match ty
    [(Func args ret)
      (Func
        (compiler-ir-clone-type-list-id-memo pools memo args)
        (compiler-ir-clone-type-id pools memo ret))]
    [(Tuple elems)
      (Tuple (compiler-ir-clone-type-list-id-memo pools memo elems))]
    [(Array elem len) (Array (compiler-ir-clone-type-id pools memo elem) len)]
    [(DynArray elem) (DynArray (compiler-ir-clone-type-id pools memo elem))]
    [(Slice elem) (Slice (compiler-ir-clone-type-id pools memo elem))]
    [(Box elem) (Box (compiler-ir-clone-type-id pools memo elem))]
    [(Region region inner)
      (Region region (compiler-ir-clone-type-id pools memo inner))]
    [(Invalidate lifetime inner)
      (Invalidate lifetime (compiler-ir-clone-type-id pools memo inner))]
    [(Ref region inner)
      (Ref region (compiler-ir-clone-type-id pools memo inner))]
    [(MutRef region inner)
      (MutRef region (compiler-ir-clone-type-id pools memo inner))]
    [(Ptr elem) (Ptr (compiler-ir-clone-type-id pools memo elem))]
    [(MutPtr elem) (MutPtr (compiler-ir-clone-type-id pools memo elem))]
    [_ (deref ty)]))

;; An unallocated memo: most types reach no compound node twice, so the first
;; insert pays for the table.
(define (compiler-ir-type-memo-empty) : ir_i64_i64_map.Map
  (ir_i64_i64_map.Map
    (__tl_make-array ir_i64_i64_map.GeneratedHashmapSlot 0)
    0
    0))

;; Only a node with several children multiplies the paths through a type DAG
;; (`(Tuple t t)` reaches `t` twice), so memos key just those nodes.
(define (compiler-ir-type-branches? [ty : (& ast.AstType)]) : bool
  (match ty
    [(or (Func _ _) (Tuple _)) true]
    [_ false]))

;; The memo maps each branching source id to its clone, so one clone visits
;; each distinct branching node once instead of once per path.
(define (compiler-ir-clone-type-id
  [pools : ast.AstNodePoolContext]
  [memo : (&mut memo ir_i64_i64_map.Map)]
  [id : i64]) : i64
  (let
    [source : ast.AstType (ast.ast-node-pool-context-type-get (& pools) id)]
    (if (not (compiler-ir-type-branches? (& source)))
      (ast.ast-node-pool-context-type-push
        pools
        (compiler-ir-clone-type-memo pools memo (& source)))
      (match (ir_i64_i64_map.get (& memo) id)
        [(LookupFound cloned) cloned]
        [(LookupMissing)
          (let
            [cloned : i64
              (ast.ast-node-pool-context-type-push
                pools
                (compiler-ir-clone-type-memo pools memo (& source)))]
            (ir_i64_i64_map.insert-ref! memo id cloned)
            cloned)]))))

(define (compiler-ir-clone-type
  [pools : ast.AstNodePoolContext]
  [ty : ast.AstType]) : ast.AstType
  (compiler-ir-clone-type-ref pools (& ty)))

(define (compiler-ir-clone-type-ref
  [pools : ast.AstNodePoolContext]
  [ty : (& ast.AstType)]) : ast.AstType
  (match ty
    [(or (Func _ _) (Tuple _) (Array _ _) (DynArray _) (Slice _) (Box _)
         (Region _ _) (Invalidate _ _) (Ref _ _) (MutRef _ _) (Ptr _)
         (MutPtr _))
      (let
        [memo : ir_i64_i64_map.Map (compiler-ir-type-memo-empty)]
        (compiler-ir-clone-type-memo pools (&mut memo) ty))]
    [_ (deref ty)]))

(define (compiler-ir-clone-type-list-into
  [pools : ast.AstNodePoolContext]
  [memo : (&mut memo ir_i64_i64_map.Map)]
  [tys : (& tys ast.AstTypeList)]
  [out : (&mut out ast.AstTypeList)]
  [index : i64]) : unit
  (unless
    (>= index (ast.ast-type-list-len tys))
    (ast.ast-type-list-push
      out
      (compiler-ir-clone-type-id
        pools
        memo
        (ast.ast-type-list-get tys index (ast.ast-type-id-fallback))))
    (compiler-ir-clone-type-list-into pools memo tys out (+ index 1))))

(define (compiler-ir-clone-type-list-memo
  [pools : ast.AstNodePoolContext]
  [memo : (&mut memo ir_i64_i64_map.Map)]
  [tys : (& ast.AstTypeList)]) : ast.AstTypeList
  (let
    [out : ast.AstTypeList
      (ast.ast-type-list-with-capacity (ast.ast-type-list-len tys))]
    (compiler-ir-clone-type-list-into pools memo tys (&mut out) 0)
    out))

;; Re-push each child of list `list` of `pools`' type pool, like
;; `compiler-ir-clone-type-list-memo`, and intern the result there.
(define (compiler-ir-clone-type-list-id-memo
  [pools : ast.AstNodePoolContext]
  [memo : (&mut memo ir_i64_i64_map.Map)]
  [list : i64]) : i64
  (let
    [bases : i64 (ast.ast-node-pool-context-type-segment-bases (& pools))]
    [len : i64 (ast.ast-type-list-store-len bases list)]
    [out : (__tl_dyn-array i64) (ast.ast-id-slots-with-capacity len)]
    (for [i (iterator.range 0 len)]
      (set!
        (array-ref out i)
        (compiler-ir-clone-type-id
          pools
          memo
          (ast.ast-type-list-store-get bases list i))))
    (ast.ast-id-list-intern-with-pools (& pools) (& out) len)))

(define (compiler-ir-clone-type-list
  [pools : ast.AstNodePoolContext]
  [tys : (& ast.AstTypeList)]) : ast.AstTypeList
  (let
    [memo : ir_i64_i64_map.Map (compiler-ir-type-memo-empty)]
    (compiler-ir-clone-type-list-memo pools (&mut memo) tys)))

(define (compiler-ir-clone-operand
  [_pools : ast.AstNodePoolContext]
  [_role : CompilerIrOperandRole]
  [value : CompilerIrValue]) : CompilerIrValue
  value)

;; Labels are ids; mapping them through a real function still rebuilds every
;; label container, which the clone must own.
(define (compiler-ir-clone-label
  [_pools : ast.AstNodePoolContext]
  [label : i64]) : i64
  label)

;; Deep-clone an instruction into the current arena: every value, type and
;; container is rebuilt. The SPMD origin descriptor carries its own types, so
;; SpmdCall is cloned field by field.
(define (compiler-ir-clone-packed-type
  [pools : ast.AstNodePoolContext]
  [ty : CompilerIrType]) : CompilerIrType
  (ir-type-pack (compiler-ir-clone-type pools (ir-type-unpack ty))))

(define (compiler-ir-clone-c-abi-slot-seq
  [pools : ast.AstNodePoolContext]
  [seq : (& CompilerIrCAbiReturnSlotSeq)]) : CompilerIrCAbiReturnSlotSeq
  (let
    [slots : (__tl_dyn-array CompilerIrCAbiReturnSlot)
      (compiler-ir-c-abi-return-slot-storage seq.len)]
    (for [index (iterator.range 0 seq.len)]
      (match (& (array-ref seq.slots index))
        [(Slot ty offset)
          (set!
            (array-ref slots index)
            (Slot (compiler-ir-clone-type pools ty) offset))]))
    (CompilerIrCAbiReturnSlotSeq slots seq.len)))

(define (compiler-ir-clone-instr-ref
  [pools : ast.AstNodePoolContext]
  [instr : (& CompilerIrInstr)]) : CompilerIrInstr
  (match instr
    [(Mov dst value ty) (Mov dst value (compiler-ir-clone-type pools ty))]
    [(AddrOf dst src words ty)
      (AddrOf dst src words (compiler-ir-clone-type pools ty))]
    [(Lend dst src ty) (Lend dst src (compiler-ir-clone-type pools ty))]
    [(Gep dst base offset ty)
      (Gep dst base offset (compiler-ir-clone-packed-type pools ty))]
    [(Load dst src ty) (Load dst src (compiler-ir-clone-type pools ty))]
    [(StoreOwned ptr value ty)
      (StoreOwned ptr value (compiler-ir-clone-type pools ty))]
    [(StorePtr ptr value ty)
      (StorePtr ptr value (compiler-ir-clone-type pools ty))]
    [(CopyBytes dst src size) (CopyBytes dst src size)]
    [(BoundsCheck index len ok-label) (BoundsCheck index len ok-label)]
    [(Cast dst value from-ty to-ty)
      (Cast
        dst
        value
        (compiler-ir-clone-packed-type pools from-ty)
        (compiler-ir-clone-packed-type pools to-ty))]
    [(Bitcast dst value from-ty to-ty)
      (Bitcast
        dst
        value
        (compiler-ir-clone-packed-type pools from-ty)
        (compiler-ir-clone-packed-type pools to-ty))]
    [(BinOp dst op lhs rhs ty)
      (BinOp dst op lhs rhs (compiler-ir-clone-packed-type pools ty))]
    [(UnOp dst op value ty)
      (UnOp dst op value (compiler-ir-clone-type pools ty))]
    [(LaneId dst lanes ty) (LaneId dst lanes (compiler-ir-clone-type pools ty))]
    [(Splat dst value lanes ty)
      (Splat dst value lanes (compiler-ir-clone-type pools ty))]
    [(VectorBinOp payload)
      (ir-instr-vector-bin-op
        payload.dst
        (clone-compiler-ir-bin-op (& payload.op))
        (deref (& payload.lhs))
        (deref (& payload.rhs))
        payload.lanes
        (compiler-ir-clone-type-ref pools (& payload.ty)))]
    [(VectorUnOp payload)
      (ir-instr-vector-un-op-masked
        payload.dst
        (clone-compiler-ir-un-op (& payload.op))
        (deref (& payload.src))
        (deref (& payload.mask))
        payload.lanes
        (compiler-ir-clone-type-ref pools (& payload.ty)))]
    [(VectorPrefix payload)
      (ir-instr-vector-prefix
        payload.dst
        (match payload.op
          [(Sum) (Sum)]
          [(Min) (Min)]
          [(Max) (Max)]
          [(All) (All)]
          [(Any) (Any)]
          [(SplatLast) (SplatLast)])
        (deref (& payload.src))
        (deref (& payload.carry))
        payload.lanes
        (compiler-ir-clone-type-ref pools (& payload.ty)))]
    [(VectorReduce dst op src lanes ty)
      (VectorReduce dst op src lanes (compiler-ir-clone-packed-type pools ty))]
    [(VectorCompare payload)
      (ir-instr-vector-compare
        payload.dst
        (clone-compiler-ir-bin-op (& payload.op))
        (deref (& payload.lhs))
        (deref (& payload.rhs))
        payload.lanes
        (compiler-ir-clone-type-ref pools (& payload.ty)))]
    [(MaskBinOp dst op lhs rhs lanes) (MaskBinOp dst op lhs rhs lanes)]
    [(MaskNot dst value lanes) (MaskNot dst value lanes)]
    [(MaskReduce dst op value lanes) (MaskReduce dst op value lanes)]
    [(Select payload)
      (ir-instr-select
        payload.dst
        (deref (& payload.mask))
        (deref (& payload.on-true))
        (deref (& payload.on-false))
        payload.lanes
        (compiler-ir-clone-type-ref pools (& payload.ty)))]
    [(FloatMulAdd payload)
      (ir-instr-float-mul-add
        payload.dst
        (deref (& payload.a))
        (deref (& payload.b))
        (deref (& payload.c))
        (compiler-ir-clone-type-ref pools (& payload.ty)))]
    [(VectorLoad dst base index lanes ty)
      (VectorLoad dst base index lanes (compiler-ir-clone-packed-type pools ty))]
    [(VectorStore payload)
      (ir-instr-vector-store
        (deref (& payload.base))
        (deref (& payload.index))
        (deref (& payload.value))
        payload.lanes
        (compiler-ir-clone-type-ref pools (& payload.ty)))]
    [(PredicatedStore payload)
      (ir-instr-predicated-store
        (deref (& payload.base))
        (deref (& payload.index))
        (deref (& payload.value))
        (deref (& payload.mask))
        payload.lanes
        (compiler-ir-clone-type-ref pools (& payload.ty)))]
    [(PredicatedLoad payload)
      (ir-instr-predicated-load
        payload.dst
        (deref (& payload.base))
        (deref (& payload.index))
        (deref (& payload.mask))
        payload.lanes
        (compiler-ir-clone-type-ref pools (& payload.ty)))]
    [(GatherLoad payload)
      (ir-instr-gather-load
        payload.dst
        (deref (& payload.base))
        (deref (& payload.into))
        (deref (& payload.index))
        payload.lane
        payload.lanes
        (compiler-ir-clone-type-ref pools (& payload.ty)))]
    [(VectorShuffle payload)
      (ir-instr-vector-shuffle
        payload.dst
        (deref (& payload.source))
        (deref (& payload.selector-low))
        (deref (& payload.selector-high))
        (deref (& payload.active-lanes))
        payload.lanes
        (compiler-ir-clone-type-ref pools (& payload.ty)))]
    [(VectorConvert payload)
      (ir-instr-vector-convert
        payload.dst
        (deref (& payload.low))
        (deref (& payload.high))
        payload.half
        payload.lanes
        (compiler-ir-clone-type-ref pools (& payload.from))
        (compiler-ir-clone-type-ref pools (& payload.to)))]
    [(TailMask dst index limit lanes) (TailMask dst index limit lanes)]
    [(EntryArgc dst) (EntryArgc dst)]
    [(EntryArgv dst) (EntryArgv dst)]
    [(EntryEnvp dst) (EntryEnvp dst)]
    [(CpuId dst leaf subleaf reg) (CpuId dst leaf subleaf reg)]
    [(Xgetbv dst index) (Xgetbv dst index)]
    [(Syscall dst args) (Syscall dst (clone-compiler-ir-call-args args))]
    [(Call dst name args ty)
      (Call
        dst
        name
        (clone-compiler-ir-call-args args)
        (compiler-ir-clone-packed-type pools ty))]
    [(CallIndirect payload)
      (ir-instr-call-indirect
        payload.dst
        (deref (& payload.callee))
        (clone-compiler-ir-call-args (& payload.args))
        (compiler-ir-clone-type-ref pools (& payload.ty))
        (compiler-ir-clone-type-ref pools (& payload.signature)))]
    [(CallIndirectC payload)
      (ir-instr-call-indirect-c
        payload.dst
        (deref (& payload.callee))
        (clone-compiler-ir-call-args (& payload.args))
        (compiler-ir-clone-packed-type pools (deref (& payload.signature))))]
    [(CallCAbiStoreResult payload)
      (ir-instr-call-cabi-store-result
        (deref (& payload.base))
        payload.name
        (clone-compiler-ir-call-args (& payload.args))
        (compiler-ir-clone-c-abi-slot-seq pools (& payload.slots)))]
    [(CallIndirectCAbiStoreResult payload)
      (ir-instr-call-indirect-cabi-store-result
        (deref (& payload.base))
        (deref (& payload.callee))
        (clone-compiler-ir-call-args (& payload.args))
        (compiler-ir-clone-c-abi-slot-seq pools (& payload.slots))
        (compiler-ir-clone-packed-type pools (deref (& payload.signature))))]
    [(SpmdCall payload)
      (match payload
        [(fields callee backend lanes active-mask args result origin)
          (ir-instr-spmd-call-with-origin
            (compiler-ir-symbol-clone callee)
            (compiler-ir-clone-spmd-backend backend)
            lanes
            active-mask
            (compiler-ir-clone-spmd-call-arg-seq pools args)
            (compiler-ir-clone-spmd-call-result pools result)
            (compiler-ir-clone-spmd-call-origin pools origin))])]
    [(TailCall name args ty)
      (TailCall
        name
        (clone-compiler-ir-call-args args)
        (compiler-ir-clone-type pools ty))]
    [(Store name value ty) (Store name value (compiler-ir-clone-type pools ty))]
    [(Jump label) (Jump label)]
    [(Branch cond true-label false-label) (Branch cond true-label false-label)]
    [(TotalEnumBranch cond true-label false-label)
      (TotalEnumBranch cond true-label false-label)]
    [(Return value) (Return value)]
    [(Phi dst inputs ty)
      (Phi
        dst
        (clone-compiler-ir-phi-input-seq inputs)
        (compiler-ir-clone-type pools ty))]
    [(Pack dst values ty)
      (Pack
        dst
        (clone-compiler-ir-value-seq values)
        (compiler-ir-clone-type pools ty))]
    [(Word dst value index ty)
      (Word dst value index (compiler-ir-clone-type pools ty))]
    [(TailCallIndirect callee args ty)
      (TailCallIndirect
        callee
        (clone-compiler-ir-call-args args)
        (compiler-ir-clone-packed-type pools ty))]
    [(Switch value default-label cases min-tag ty)
      (Switch
        value
        default-label
        (clone-compiler-ir-switch-case-seq cases)
        min-tag
        (compiler-ir-clone-packed-type pools ty))]
    [(TotalEnumSwitch value default-label cases min-tag trap-label)
      (TotalEnumSwitch
        value
        default-label
        (clone-compiler-ir-switch-case-seq cases)
        min-tag
        trap-label)]))

(define (compiler-ir-clone-instr
  [pools : ast.AstNodePoolContext]
  [instr : CompilerIrInstr]) : CompilerIrInstr
  (compiler-ir-clone-instr-ref pools (& instr)))

(define (compiler-ir-clone-instr-at
  [pools : ast.AstNodePoolContext]
  [src : (& (__tl_dyn-array CompilerIrInstr))]
  [index : i64]) : CompilerIrInstr
  (compiler-ir-clone-instr-ref pools (& (array-ref src index))))

(define (compiler-ir-clone-instr-seq-fill
  [pools : ast.AstNodePoolContext]
  [src : (& (__tl_dyn-array CompilerIrInstr))]
  [dst : (&mut dst (__tl_dyn-array CompilerIrInstr))]
  [index : i64]
  [count : i64]) : unit
  (for [cursor (iterator.range index count)]
    (set! (array-ref dst cursor) (compiler-ir-clone-instr-at pools src cursor)))
  unit)

(define (compiler-ir-clone-instr-seq
  [pools : ast.AstNodePoolContext]
  [instrs : (& CompilerIrInstrSeq)]) : CompilerIrInstrSeq
  (let
    [count : i64 instrs.len]
    [dst : (__tl_dyn-array CompilerIrInstr) (ir-uninit CompilerIrInstr count)]
    (compiler-ir-clone-instr-seq-fill pools (& instrs.slots) (&mut dst) 0 count)
    (CompilerIrInstrSeq dst count)))

(define (compiler-ir-clone-block
  [pools : ast.AstNodePoolContext]
  [block : (& CompilerIrBlock)]) : CompilerIrBlock
  (match block
    [(Block label instrs)
      (Block label (compiler-ir-clone-instr-seq pools instrs))]))

(define (compiler-ir-clone-block-list
  [pools : ast.AstNodePoolContext]
  [blocks : (& CompilerIrBlockList)]) : CompilerIrBlockList
  (match blocks
    [(Array seq)
      (let
        [count : i64 (compiler-ir-block-seq-count seq)]
        [out : CompilerIrBlockBuilder
          (compiler-ir-block-builder-with-capacity count)]
        (for [index (iterator.range 0 count)]
          (compiler-ir-block-builder-push!
            (&mut out)
            (compiler-ir-clone-block
              pools
              (compiler-ir-block-seq-borrow seq index))))
        (compiler-ir-block-builder-to-list out))]))

(define (compiler-ir-clone-param
  [pools : ast.AstNodePoolContext]
  [param : (& CompilerIrParam)]) : CompilerIrParam
  (match param
    [(Param name ty id)
      (Param (string.copy name) (compiler-ir-clone-type-ref pools ty) id)]))

(define (compiler-ir-clone-param-seq
  [pools : ast.AstNodePoolContext]
  [params : (& CompilerIrParamSeq)]) : CompilerIrParamSeq
  (let
    [builder : CompilerIrParamBuilder
      (compiler-ir-param-builder-with-capacity params.len)]
    (for [index (iterator.range 0 params.len)]
      (compiler-ir-param-builder-push!
        (&mut builder)
        (compiler-ir-clone-param
          pools
          (compiler-ir-param-seq-borrow params index))))
    (compiler-ir-param-builder-to-seq builder)))

(define (compiler-ir-clone-function
  [pools : ast.AstNodePoolContext]
  [func : (& CompilerIrFunction)]) : CompilerIrFunction
  (match func
    [(Function name params ret vars blocks function-abi cold?)
      (Function
        (compiler-ir-symbol-clone name)
        (compiler-ir-clone-param-seq pools (& params))
        (compiler-ir-clone-type-ref pools ret)
        vars
        (compiler-ir-clone-block-list pools (& blocks))
        (compiler-ir-clone-function-abi pools (& function-abi))
        cold?)]))

(define (compiler-ir-clone-function-seq
  [pools : ast.AstNodePoolContext]
  [functions : (& CompilerIrFunctionSeq)]) : CompilerIrFunctionSeq
  (let
    [slots : (__tl_dyn-array CompilerIrFunction)
      (ir-uninit CompilerIrFunction functions.len)]
    (for [index (iterator.range 0 functions.len)]
      (set!
        (array-ref slots index)
        (compiler-ir-clone-function pools (& (array-ref functions.slots index)))))
    (CompilerIrFunctionSeq slots functions.len)))

(define (compiler-ir-clone-global
  [pools : ast.AstNodePoolContext]
  [global : (& CompilerIrGlobal)]) : CompilerIrGlobal
  (match global
    [(Global name ty value storage)
      (Global
        (compiler-ir-symbol-clone name)
        (compiler-ir-clone-type-ref pools ty)
        value
        (compiler-ir-global-storage-clone (& storage)))]))

(define (compiler-ir-clone-global-seq
  [pools : ast.AstNodePoolContext]
  [globals : (& CompilerIrGlobalSeq)]) : CompilerIrGlobalSeq
  (let
    [slots : (__tl_dyn-array CompilerIrGlobal)
      (ir-uninit CompilerIrGlobal globals.len)]
    (for [index (iterator.range 0 globals.len)]
      (set!
        (array-ref slots index)
        (compiler-ir-clone-global
          pools
          (compiler-ir-global-seq-borrow globals index))))
    (CompilerIrGlobalSeq slots globals.len)))

(define (compiler-ir-clone-extern
  [pools : ast.AstNodePoolContext]
  [extern : (& CompilerIrExtern)]) : CompilerIrExtern
  (match extern
    [(Extern
        name-id
        source-name-id
        name
        ty
        abi
        symbol-id
        links
        provided
        storage
        body-available
        cell
        cold?)
      (Extern
        name-id
        source-name-id
        (string.copy name)
        (compiler-ir-clone-type-ref pools ty)
        (ast.clone-ast-extern-abi abi)
        symbol-id
        (ast.clone-ast-extern-link-input-list links)
        provided
        (compiler-ir-clone-return-storage pools storage)
        body-available
        (compiler-ir-global-storage-clone cell)
        cold?)]))

(define (compiler-ir-clone-extern-seq
  [pools : ast.AstNodePoolContext]
  [externs : (& CompilerIrExternSeq)]) : CompilerIrExternSeq
  (let
    [slots : (__tl_dyn-array CompilerIrExtern)
      (ir-uninit CompilerIrExtern externs.len)]
    (for [index (iterator.range 0 externs.len)]
      (set!
        (array-ref slots index)
        (compiler-ir-clone-extern
          pools
          (compiler-ir-extern-seq-borrow externs index))))
    (CompilerIrExternSeq slots externs.len)))

(define (clone-compiler-ir-un-op [op : (& CompilerIrUnOp)]) : CompilerIrUnOp
  (deref op))

(define (clone-compiler-ir-bin-op [op : (& CompilerIrBinOp)]) : CompilerIrBinOp
  (deref op))

(define (clone-compiler-ir-value-seq [seq : (& CompilerIrValueSeq)]) : CompilerIrValueSeq
  (let
    [slots : (__tl_dyn-array CompilerIrValue)
      (__tl_make-array CompilerIrValue seq.len)]
    (for [index (iterator.range 0 seq.len)]
      (set! (array-ref slots index) (array-ref seq.slots index)))
    (CompilerIrValueSeq slots seq.len)))

(define (clone-compiler-ir-call-args [args : (& CompilerIrCallArgs)]) : CompilerIrCallArgs
  (match args
    [(Nil) (Nil)]
    [(One value) (One value)]
    [(Two pair)
      (compiler-ir-call-args-two (deref (& pair.first)) (deref (& pair.second)))]
    [(Array slots)
      (let
        [len : i64 (array-length slots)]
        [out : (__tl_dyn-array CompilerIrValue)
          (__tl_make-array CompilerIrValue len)]
        (for [index (iterator.range 0 len)]
          (set! (array-ref out index) (array-ref slots index)))
        (Array out))]
    [(Sret sret)
      (let
        [slots (& sret.values)]
        [len : i64 (array-length slots)]
        [out : (__tl_dyn-array CompilerIrValue)
          (__tl_make-array CompilerIrValue len)]
        (for [slot (iterator.range 0 len)]
          (set! (array-ref out slot) (array-ref slots slot)))
        (compiler-ir-call-args-sret out sret.index))]))

(define (clone-compiler-ir-spmd-call-arg [arg : (& CompilerIrSpmdCallArg)]) : CompilerIrSpmdCallArg
  (match arg
    [(Arg class value ty) (Arg class value ty)]))

(define (clone-compiler-ir-spmd-call-arg-seq
  [seq : (& CompilerIrSpmdCallArgSeq)]) : CompilerIrSpmdCallArgSeq
  (let
    [slots : (__tl_dyn-array CompilerIrSpmdCallArg)
      (__tl_make-array CompilerIrSpmdCallArg seq.len)]
    (for [index (iterator.range 0 seq.len)]
      (set!
        (array-ref slots index)
        (clone-compiler-ir-spmd-call-arg (& (array-ref seq.slots index)))))
    (CompilerIrSpmdCallArgSeq slots seq.len)))

(define (clone-compiler-ir-spmd-call-result
  [result : (& CompilerIrSpmdCallResult)]) : CompilerIrSpmdCallResult
  (match result
    [(Unit) (Unit)]
    [(Value dst class ty) (Value dst class ty)]))

(define (clone-compiler-ir-c-abi-return-slot
  [slot : (& CompilerIrCAbiReturnSlot)]) : CompilerIrCAbiReturnSlot
  (match slot
    [(Slot ty offset) (Slot ty offset)]))

(define (clone-compiler-ir-c-abi-return-slot-seq
  [seq : (& CompilerIrCAbiReturnSlotSeq)]) : CompilerIrCAbiReturnSlotSeq
  (let
    [slots : (__tl_dyn-array CompilerIrCAbiReturnSlot)
      (__tl_make-array CompilerIrCAbiReturnSlot seq.len)]
    (for [index (iterator.range 0 seq.len)]
      (set!
        (array-ref slots index)
        (clone-compiler-ir-c-abi-return-slot (& (array-ref seq.slots index)))))
    (CompilerIrCAbiReturnSlotSeq slots seq.len)))

(define (clone-compiler-ir-phi-input [input : (& CompilerIrPhiInput)]) : CompilerIrPhiInput
  (CompilerIrPhiInput (deref (& input.value)) input.label))

(define (clone-compiler-ir-phi-input-seq [seq : (& CompilerIrPhiInputSeq)]) : CompilerIrPhiInputSeq
  (let
    [count : i64 (cast seq.len : i64)]
    [start : i64 (cast seq.start : i64)]
    [slots : (__tl_dyn-array CompilerIrPhiInput)
      (__tl_make-array CompilerIrPhiInput count)]
    (for [index (iterator.range 0 count)]
      (set!
        (array-ref slots index)
        (clone-compiler-ir-phi-input (& (array-ref seq.slots (+ start index))))))
    (CompilerIrPhiInputSeq slots (cast 0 : u32) seq.len)))

(define (clone-compiler-ir-switch-case-seq [seq : (& CompilerIrSwitchCaseSeq)]) : CompilerIrSwitchCaseSeq
  (let
    [count : i64 seq.len]
    [slots : (__tl_dyn-array CompilerIrSwitchCase)
      (__tl_make-array CompilerIrSwitchCase count)]
    (for [index (iterator.range 0 count)]
      (set!
        (array-ref slots index)
        (match (compiler-ir-switch-case-seq-borrow seq index)
          [(Case tag label) (Case tag label)])))
    (compiler-ir-switch-case-seq-of slots count)))

(define (clone-compiler-ir-imported-spmd-call
  [call : (& CompilerIrImportedSpmdCall)]) : CompilerIrImportedSpmdCall
  (CompilerIrImportedSpmdCall
    (string.copy (& call.package-owner))
    (string.copy (& call.package-version))
    (string.copy (& call.canonical-helper))
    (string.copy (& call.signature))
    (string.copy (& call.abi))
    (string.copy (& call.backend))
    call.lanes
    (string.copy (& call.args))
    (string.copy (& call.result))
    call.index-param
    (string.copy (& call.link-symbol))))

(define (clone-compiler-ir-spmd-private-param
  [param : (& CompilerIrSpmdPrivateParam)]) : CompilerIrSpmdPrivateParam
  (match param
    [(Param ordinal role ty)
      (Param
        ordinal
        (match role
          [(ActiveMask) (ActiveMask)]
          [(Source source class source-ty) (Source source class source-ty)]
          [(IndexBase) (IndexBase)])
        ty)]))

(define (clone-compiler-ir-spmd-private-param-seq
  [seq : (& CompilerIrSpmdPrivateParamSeq)]) : CompilerIrSpmdPrivateParamSeq
  (let
    [slots : (__tl_dyn-array CompilerIrSpmdPrivateParam)
      (__tl_make-array CompilerIrSpmdPrivateParam seq.len)]
    (for [index (iterator.range 0 seq.len)]
      (set!
        (array-ref slots index)
        (clone-compiler-ir-spmd-private-param (& (array-ref seq.slots index)))))
    (CompilerIrSpmdPrivateParamSeq slots seq.len)))

(define (clone-compiler-ir-spmd-private-abi
  [abi : (& CompilerIrSpmdPrivateAbi)]) : CompilerIrSpmdPrivateAbi
  (CompilerIrSpmdPrivateAbi
    (match abi.schema
      [(V1) (V1)])
    abi.callee
    (match abi.backend
      [(Scalar) (Scalar)]
      [(Sse2) (Sse2)]
      [(Avx2) (Avx2)]
      [(Avx512) (Avx512)])
    abi.lanes
    (clone-compiler-ir-spmd-private-param-seq (& abi.params))
    (match abi.index
      [(None) (None)]
      [(ReuseSource source) (ReuseSource source)]
      [(Appended ordinal) (Appended ordinal)])
    (match (& abi.result)
      [(Unit) (Unit)]
      [(Value class ty) (Value (compiler-ir-clone-spmd-value-class class) ty)])))

(define (clone-compiler-ir-return-storage-convention
  [convention : (& CompilerIrReturnStorageConvention)]) : CompilerIrReturnStorageConvention
  (match convention
    [(InternalLeading) (InternalLeading)]
    [(SysV) (SysV)]
    [(Win64) (Win64)]))

(define (clone-compiler-ir-return-storage-abi
  [abi : (& CompilerIrReturnStorageAbi)]) : CompilerIrReturnStorageAbi
  (CompilerIrReturnStorageAbi
    (clone-compiler-ir-return-storage-convention (& abi.convention))
    abi.index
    abi.bytes
    abi.alignment
    (deref (& abi.output))
    (deref (& abi.physical-result))
    (ast.ast-type-list-slice (& abi.physical-params) 0)
    (deref (& abi.source-signature))))

(define (clone-compiler-ir-return-storage
  [storage : (& CompilerIrReturnStorage)]) : CompilerIrReturnStorage
  (match storage
    [(CompilerIrReturnStorage.None) (CompilerIrReturnStorage.None)]
    [(CompilerIrReturnStorage.Some abi)
      (CompilerIrReturnStorage.Some
        (box (clone-compiler-ir-return-storage-abi abi)))]))

(define (clone-compiler-ir-function-abi [abi : (& CompilerIrFunctionAbi)]) : CompilerIrFunctionAbi
  (match abi
    [(Ordinary) (Ordinary)]
    [(ReturnStorage storage)
      (ReturnStorage (box (clone-compiler-ir-return-storage-abi storage)))]
    [(SpmdPrivate private-abi)
      (SpmdPrivate (box (clone-compiler-ir-spmd-private-abi private-abi)))]))

(define (clone-compiler-ir-spmd-call-origin
  [origin : (& CompilerIrSpmdCallOrigin)]) : CompilerIrSpmdCallOrigin
  (match origin
    [(Private private-abi)
      (Private (box (clone-compiler-ir-spmd-private-abi private-abi)))]
    [(Imported selected)
      (Imported (box (clone-compiler-ir-imported-spmd-call selected)))]))

(define (clone-compiler-ir-instr [instr : (& CompilerIrInstr)]) : CompilerIrInstr
  (match instr
    [(Mov dst value ty) (Mov dst value ty)]
    [(AddrOf dst src words ty) (AddrOf dst src words ty)]
    [(Lend dst src ty) (Lend dst src ty)]
    [(Gep dst base offset ty) (Gep dst base offset (clone-compiler-ir-type ty))]
    [(Load dst src ty) (Load dst src ty)]
    [(StoreOwned dst value ty) (StoreOwned dst value ty)]
    [(StorePtr dst value ty) (StorePtr dst value ty)]
    [(CopyBytes dst src size) (CopyBytes dst src size)]
    [(BoundsCheck index len ok-label) (BoundsCheck index len ok-label)]
    [(Cast dst value from-ty to-ty)
      (Cast
        dst
        value
        (clone-compiler-ir-type from-ty)
        (clone-compiler-ir-type to-ty))]
    [(Bitcast dst value from-ty to-ty)
      (Bitcast
        dst
        value
        (clone-compiler-ir-type from-ty)
        (clone-compiler-ir-type to-ty))]
    [(BinOp dst op lhs rhs ty)
      (BinOp
        dst
        (clone-compiler-ir-bin-op op)
        lhs
        rhs
        (clone-compiler-ir-type ty))]
    [(UnOp dst op value ty) (UnOp dst op value ty)]
    [(LaneId dst lanes ty) (LaneId dst lanes ty)]
    [(Splat dst value lanes ty) (Splat dst value lanes ty)]
    [(VectorBinOp payload)
      (ir-instr-vector-bin-op
        payload.dst
        (clone-compiler-ir-bin-op (& payload.op))
        (deref (& payload.lhs))
        (deref (& payload.rhs))
        payload.lanes
        (deref (& payload.ty)))]
    [(VectorUnOp payload)
      (ir-instr-vector-un-op-masked
        payload.dst
        (clone-compiler-ir-un-op (& payload.op))
        (deref (& payload.src))
        (deref (& payload.mask))
        payload.lanes
        (deref (& payload.ty)))]
    [(VectorPrefix payload)
      (ir-instr-vector-prefix
        payload.dst
        (match payload.op
          [(Sum) (Sum)]
          [(Min) (Min)]
          [(Max) (Max)]
          [(All) (All)]
          [(Any) (Any)]
          [(SplatLast) (SplatLast)])
        (deref (& payload.src))
        (deref (& payload.carry))
        payload.lanes
        (deref (& payload.ty)))]
    [(VectorReduce dst op value lanes ty)
      (VectorReduce dst op value lanes (clone-compiler-ir-type ty))]
    [(VectorCompare payload)
      (ir-instr-vector-compare
        payload.dst
        (clone-compiler-ir-bin-op (& payload.op))
        (deref (& payload.lhs))
        (deref (& payload.rhs))
        payload.lanes
        (deref (& payload.ty)))]
    [(MaskBinOp dst op lhs rhs lanes) (MaskBinOp dst op lhs rhs lanes)]
    [(MaskNot dst value lanes) (MaskNot dst value lanes)]
    [(MaskReduce dst op value lanes) (MaskReduce dst op value lanes)]
    [(Select payload)
      (ir-instr-select
        payload.dst
        (deref (& payload.mask))
        (deref (& payload.on-true))
        (deref (& payload.on-false))
        payload.lanes
        (deref (& payload.ty)))]
    [(FloatMulAdd payload)
      (ir-instr-float-mul-add
        payload.dst
        (deref (& payload.a))
        (deref (& payload.b))
        (deref (& payload.c))
        (deref (& payload.ty)))]
    [(VectorLoad dst base index lanes ty)
      (VectorLoad dst base index lanes (clone-compiler-ir-type ty))]
    [(VectorStore payload)
      (ir-instr-vector-store
        (deref (& payload.base))
        (deref (& payload.index))
        (deref (& payload.value))
        payload.lanes
        (deref (& payload.ty)))]
    [(PredicatedStore payload)
      (ir-instr-predicated-store
        (deref (& payload.base))
        (deref (& payload.index))
        (deref (& payload.value))
        (deref (& payload.mask))
        payload.lanes
        (deref (& payload.ty)))]
    [(PredicatedLoad payload)
      (ir-instr-predicated-load
        payload.dst
        (deref (& payload.base))
        (deref (& payload.index))
        (deref (& payload.mask))
        payload.lanes
        (deref (& payload.ty)))]
    [(GatherLoad payload)
      (ir-instr-gather-load
        payload.dst
        (deref (& payload.base))
        (deref (& payload.into))
        (deref (& payload.index))
        payload.lane
        payload.lanes
        (deref (& payload.ty)))]
    [(VectorShuffle payload)
      (ir-instr-vector-shuffle
        payload.dst
        (deref (& payload.source))
        (deref (& payload.selector-low))
        (deref (& payload.selector-high))
        (deref (& payload.active-lanes))
        payload.lanes
        (deref (& payload.ty)))]
    [(VectorConvert payload)
      (ir-instr-vector-convert
        payload.dst
        (deref (& payload.low))
        (deref (& payload.high))
        payload.half
        payload.lanes
        (deref (& payload.from))
        (deref (& payload.to)))]
    [(TailMask dst index limit lanes) (TailMask dst index limit lanes)]
    [(EntryArgc dst) (EntryArgc dst)]
    [(EntryArgv dst) (EntryArgv dst)]
    [(EntryEnvp dst) (EntryEnvp dst)]
    [(CpuId dst leaf subleaf reg) (CpuId dst leaf subleaf reg)]
    [(Xgetbv dst index) (Xgetbv dst index)]
    [(Syscall dst args) (Syscall dst (clone-compiler-ir-call-args args))]
    [(Call dst name args ty)
      (Call
        dst
        name
        (clone-compiler-ir-call-args args)
        (clone-compiler-ir-type ty))]
    [(CallIndirect payload)
      (ir-instr-call-indirect
        payload.dst
        (deref (& payload.callee))
        (clone-compiler-ir-call-args (& payload.args))
        (deref (& payload.ty))
        (deref (& payload.signature)))]
    [(CallIndirectC payload)
      (ir-instr-call-indirect-c
        payload.dst
        (deref (& payload.callee))
        (clone-compiler-ir-call-args (& payload.args))
        (clone-compiler-ir-type (deref (& payload.signature))))]
    [(CallCAbiStoreResult payload)
      (ir-instr-call-cabi-store-result
        (deref (& payload.base))
        payload.name
        (clone-compiler-ir-call-args (& payload.args))
        (clone-compiler-ir-c-abi-return-slot-seq (& payload.slots)))]
    [(CallIndirectCAbiStoreResult payload)
      (ir-instr-call-indirect-cabi-store-result
        (deref (& payload.base))
        (deref (& payload.callee))
        (clone-compiler-ir-call-args (& payload.args))
        (clone-compiler-ir-c-abi-return-slot-seq (& payload.slots))
        (clone-compiler-ir-type (deref (& payload.signature))))]
    [(SpmdCall payload)
      (ir-instr-spmd-call-with-origin
        payload.callee
        (match payload.backend
          [(Scalar) (Scalar)]
          [(Sse2) (Sse2)]
          [(Avx2) (Avx2)]
          [(Avx512) (Avx512)])
        payload.lanes
        (deref (& payload.active-mask))
        (clone-compiler-ir-spmd-call-arg-seq (& payload.args))
        (clone-compiler-ir-spmd-call-result (& payload.result))
        (clone-compiler-ir-spmd-call-origin (& payload.origin)))]
    [(TailCall name args ty)
      (TailCall name (clone-compiler-ir-call-args args) ty)]
    [(Store name value ty) (Store name value ty)]
    [(Jump label) (Jump label)]
    [(Branch cond true-label false-label) (Branch cond true-label false-label)]
    [(TotalEnumBranch cond true-label false-label)
      (TotalEnumBranch cond true-label false-label)]
    [(Return value) (Return value)]
    [(Phi dst inputs ty) (Phi dst (clone-compiler-ir-phi-input-seq inputs) ty)]
    [(Pack dst values ty) (Pack dst (clone-compiler-ir-value-seq values) ty)]
    [(Word dst value index ty) (Word dst value index ty)]
    [(TailCallIndirect callee args ty)
      (TailCallIndirect
        callee
        (clone-compiler-ir-call-args args)
        (clone-compiler-ir-type ty))]
    [(Switch value default-label cases min-tag ty)
      (Switch
        value
        default-label
        (clone-compiler-ir-switch-case-seq cases)
        min-tag
        ty)]
    [(TotalEnumSwitch value default-label cases min-tag trap-label)
      (TotalEnumSwitch
        value
        default-label
        (clone-compiler-ir-switch-case-seq cases)
        min-tag
        trap-label)]))

(define (clone-compiler-ir-instr-seq [seq : (& CompilerIrInstrSeq)]) : CompilerIrInstrSeq
  (let
    [slots : (__tl_dyn-array CompilerIrInstr)
      (unsafe
        (__tl_make-array-uninit CompilerIrInstr seq.len))]
    (for [index (iterator.range 0 seq.len)]
      (set!
        (array-ref slots index)
        (clone-compiler-ir-instr (& (array-ref seq.slots index)))))
    (CompilerIrInstrSeq slots seq.len)))

(define (clone-compiler-ir-block [block : (& CompilerIrBlock)]) : CompilerIrBlock
  (match block
    [(Block label instrs) (Block label (clone-compiler-ir-instr-seq instrs))]))

(define (clone-compiler-ir-block-seq [seq : (& CompilerIrBlockSeq)]) : CompilerIrBlockSeq
  (let
    [slots : (__tl_dyn-array CompilerIrBlock)
      (unsafe
        (__tl_make-array-uninit CompilerIrBlock seq.len))]
    (for [index (iterator.range 0 seq.len)]
      (set!
        (array-ref slots index)
        (clone-compiler-ir-block (& (array-ref seq.slots index)))))
    (CompilerIrBlockSeq slots seq.len)))

(define (clone-compiler-ir-block-list [blocks : (& CompilerIrBlockList)]) : CompilerIrBlockList
  (match blocks
    [(Array seq) (Array (clone-compiler-ir-block-seq seq))]))

(define (clone-compiler-ir-param [param : (& CompilerIrParam)]) : CompilerIrParam
  (match param
    [(Param name ty id) (Param (string.copy name) ty id)]))

(define (clone-compiler-ir-param-seq [seq : (& CompilerIrParamSeq)]) : CompilerIrParamSeq
  (let
    [slots : (__tl_dyn-array CompilerIrParam)
      (__tl_make-array CompilerIrParam seq.len)]
    (for [index (iterator.range 0 seq.len)]
      (set!
        (array-ref slots index)
        (clone-compiler-ir-param (& (array-ref seq.slots index)))))
    (CompilerIrParamSeq slots seq.len)))

(define (clone-compiler-ir-function [func : (& CompilerIrFunction)]) : CompilerIrFunction
  (match func
    [(Function name params ret vars blocks function-abi cold?)
      (Function
        name
        (clone-compiler-ir-param-seq params)
        ret
        vars
        (clone-compiler-ir-block-list blocks)
        (clone-compiler-ir-function-abi function-abi)
        cold?)]))

(define (clone-compiler-ir-function-seq [seq : (& CompilerIrFunctionSeq)]) : CompilerIrFunctionSeq
  (let
    [slots : (__tl_dyn-array CompilerIrFunction)
      (__tl_make-array CompilerIrFunction seq.len)]
    (for [index (iterator.range 0 seq.len)]
      (set!
        (array-ref slots index)
        (clone-compiler-ir-function (& (array-ref seq.slots index)))))
    (CompilerIrFunctionSeq slots seq.len)))

(define (clone-compiler-ir-global [global : (& CompilerIrGlobal)]) : CompilerIrGlobal
  (match global
    [(Global name ty value storage)
      (Global name ty value (compiler-ir-global-storage-clone storage))]))

(define (clone-compiler-ir-global-seq [seq : (& CompilerIrGlobalSeq)]) : CompilerIrGlobalSeq
  (let
    [slots : (__tl_dyn-array CompilerIrGlobal)
      (__tl_make-array CompilerIrGlobal seq.len)]
    (for [index (iterator.range 0 seq.len)]
      (set!
        (array-ref slots index)
        (clone-compiler-ir-global (& (array-ref seq.slots index)))))
    (CompilerIrGlobalSeq slots seq.len)))

(define (clone-compiler-ir-extern [extern : (& CompilerIrExtern)]) : CompilerIrExtern
  (match extern
    [(Extern
        name-id
        source-name-id
        name
        ty
        abi
        symbol-id
        links
        provided
        storage
        body-available
        cell
        cold?)
      (Extern
        name-id
        source-name-id
        (string.copy name)
        ty
        (ast.clone-ast-extern-abi abi)
        symbol-id
        (ast.clone-ast-extern-link-input-list links)
        provided
        (clone-compiler-ir-return-storage storage)
        body-available
        (compiler-ir-global-storage-clone cell)
        cold?)]))

(define (clone-compiler-ir-extern-seq [seq : (& CompilerIrExternSeq)]) : CompilerIrExternSeq
  (let
    [slots : (__tl_dyn-array CompilerIrExtern)
      (__tl_make-array CompilerIrExtern seq.len)]
    (for [index (iterator.range 0 seq.len)]
      (set!
        (array-ref slots index)
        (clone-compiler-ir-extern (& (array-ref seq.slots index)))))
    (CompilerIrExternSeq slots seq.len)))

(define (clone-compiler-ir-return-storage-declaration
  [decl : (& CompilerIrReturnStorageDeclaration)]) : CompilerIrReturnStorageDeclaration
  (CompilerIrReturnStorageDeclaration
    decl.name
    (deref (& decl.signature))
    decl.c-abi?
    decl.variadic?
    (clone-compiler-ir-return-storage (& decl.storage))))

(define (clone-compiler-ir-return-storage-index
  [index : (& CompilerIrReturnStorageIndex)]) : CompilerIrReturnStorageIndex
  (let
    [declarations : (__tl_dyn-array CompilerIrReturnStorageDeclaration)
      (__tl_make-array CompilerIrReturnStorageDeclaration index.len)]
    (for [i (iterator.range 0 index.len)]
      (set!
        (array-ref declarations i)
        (clone-compiler-ir-return-storage-declaration
          (& (array-ref index.declarations i)))))
    (CompilerIrReturnStorageIndex
      (ir-lane-clone (& index.names))
      declarations
      index.len
      index.type-count
      (string.copy (& index.problem)))))

(define (clone-compiler-ir-return-storage-authority
  [authority : (& CompilerIrReturnStorageAuthority)]) : CompilerIrReturnStorageAuthority
  (match authority
    [(CompilerIrReturnStorageAuthority.None)
      (CompilerIrReturnStorageAuthority.None)]
    [(CompilerIrReturnStorageAuthority.Invalid problem)
      (CompilerIrReturnStorageAuthority.Invalid (string.copy problem))]
    [(CompilerIrReturnStorageAuthority.Captured data)
      (CompilerIrReturnStorageAuthority.Captured
        (box
          (CompilerIrReturnStorageAuthorityData
            (ast.AstTypePoolStamp
              data.stamp.cursor-cell
              data.stamp.revision
              data.stamp.segment-bases
              data.stamp.count)
            data.intern-table
            data.intern-generation
            data.target
            (clone-compiler-ir-return-storage-index (& data.catalog)))))]))

(define (clone-compiler-ir-program [program : (& CompilerIrProgram)]) : CompilerIrProgram
  (match program
    [(Program globals functions externs authority)
      (Program
        (clone-compiler-ir-global-seq globals)
        (clone-compiler-ir-function-seq functions)
        (clone-compiler-ir-extern-seq externs)
        (clone-compiler-ir-return-storage-authority authority))]))

;; Relocate only the program shell whose lists are allocated by the enclosing
;; lowerer arena. Function payloads already live in lower-ir-arena and remain
;; valid until the optimizer's normal post-clone release.
(define (compiler-ir-clone-function-seq-shell [seq : (& CompilerIrFunctionSeq)]) : CompilerIrFunctionSeq
  (let
    [count : i64 seq.len]
    [dest : (__tl_dyn-array CompilerIrFunction)
      (__tl_make-array CompilerIrFunction count)]
    (for [i (iterator.range 0 count)]
      (set!
        (array-ref dest i)
        (owned_view.compiler-owned-element-view seq.slots i)))
    (CompilerIrFunctionSeq dest count)))

(define (compiler-ir-clone-program-shell
  [pools : ast.AstNodePoolContext]
  [program : (& CompilerIrProgram)]) : CompilerIrProgram
  (match program
    [(Program globals functions externs authority)
      (Program
        (compiler-ir-clone-global-seq pools globals)
        (compiler-ir-clone-function-seq-shell functions)
        (compiler-ir-clone-extern-seq pools externs)
        (compiler-ir-clone-return-storage-authority pools authority))]))

(define (compiler-ir-type-list-render-at
  [structural-session : cis.InternStructuralSessionHandle]
  [type-segment-bases : i64]
  [types : (& types ast.AstTypeList)]
  [index : i64]) : String
  (if (>= index (ast.ast-type-list-len types))
    ""
    (str_cat.str-cat
      (compiler-ir-type-render
        structural-session
        type-segment-bases
        (&
          (ast.ast-type-segment-bases-get
            type-segment-bases
            (ast.ast-type-list-get types index (ast.ast-type-id-fallback)))))
      (if (>= (+ index 1) (ast.ast-type-list-len types))
        ""
        (str_cat.str-cat
          " "
          (compiler-ir-type-list-render-at
            structural-session
            type-segment-bases
            types
            (+ index 1)))))))

(define (compiler-ir-type-list-render
  [structural-session : cis.InternStructuralSessionHandle]
  [type-segment-bases : i64]
  [types : (& ast.AstTypeList)]) : String
  (compiler-ir-type-list-render-at
    structural-session
    type-segment-bases
    types
    0))

(define (compiler-ir-lifetime-list-render-at
  [structural-session : cis.InternStructuralSessionHandle]
  [lifetimes : (& lifetimes ast.AstLifetimeList)]
  [index : i64]) : String
  (if (>= index (ast.ast-lifetime-list-len lifetimes))
    ""
    (str_cat.str-cat
      (compiler-ir-syntax-name-render
        structural-session
        (ast.ast-lifetime-list-get lifetimes index (ast.ast-lifetime-fallback)))
      (if (>= (+ index 1) (ast.ast-lifetime-list-len lifetimes))
        ""
        (str_cat.str-cat
          " "
          (compiler-ir-lifetime-list-render-at
            structural-session
            lifetimes
            (+ index 1)))))))

(define (compiler-ir-lifetime-list-render
  [structural-session : cis.InternStructuralSessionHandle]
  [lifetimes : (& ast.AstLifetimeList)]) : String
  (compiler-ir-lifetime-list-render-at structural-session lifetimes 0))

(define (compiler-ir-nominal-lifetime-render
  [structural-session : cis.InternStructuralSessionHandle]
  [name : String]
  [lifetimes : (& ast.AstLifetimeList)]) : String
  (str_cat.str-cat
    "("
    name
    " "
    (compiler-ir-lifetime-list-render structural-session lifetimes)
    ")"))

(define (compiler-ir-syntax-name-render
  [structural-session : cis.InternStructuralSessionHandle]
  [name-id : i64]) : String
  ;; Type variables and lifetimes share the source/syntax identity boundary.
  ;; Decoding a structural id is not enough: the resulting source slot still
  ;; belongs to that session, even while a different owner is installed. A
  ;; session that holds no spelling for the slot defers to the installed
  ;; pool's own renderable ids.
  (let
    [source-id : i64
      (cis.intern-structural-session-syntax-source-name-id-or
        structural-session
        name-id
        -1)]
    [session-text : String
      (if (and
        (!= structural-session.address 0)
        (cis.intern-structural-session-source-name-component-valid?
          structural-session
          source-id))
        (ci.intern-source-name-session-handle-str
          (cis.intern-structural-session-handle-source-names structural-session)
          source-id)
        "")]
    (cond
      [(> (string.string-length (& session-text)) 0) session-text]
      [(ci.intern-renderable-id? source-id) (ci.intern-str source-id)]
      [(ci.intern-renderable-id? name-id) (ci.intern-str name-id)]
      [else (str_cat.str-cat "<id:" (string.int->string name-id) ">")])))

;; A transport type of the IR spells what it carries, as a struct's size.
(define (compiler-ir-nominal-render [name : i64]) : String
  (if (compiler-ir-symbol-owned? name)
    (compiler-ir-symbol-text name)
    (ast.ast-nominal-name-id-display name)))

(define (compiler-ir-type-render
  [structural-session : cis.InternStructuralSessionHandle]
  [type-segment-bases : i64]
  [ty : (& ast.AstType)])
  (:cold) : String
  (match ty
    [(I64) "i64"]
    [(I32) "i32"]
    [(I16) "i16"]
    [(I8) "i8"]
    [(U64) "u64"]
    [(U32) "u32"]
    [(U16) "u16"]
    [(U8) "u8"]
    [(F64) "f64"]
    [(F32) "f32"]
    [(Bool) "bool"]
    [(Char) "char"]
    [(String) "String"]
    [(Str) "str"]
    [(Bytes) "bytes"]
    [(Unit) "unit"]
    [(Never) "never"]
    [(Expr) "Expr"]
    [(ExprList) "ExprList"]
    [(Func args ret)
      (str_cat.str-cat
        "(-> "
        (compiler-ir-type-list-render
          structural-session
          type-segment-bases
          (& (ast.ast-type-list-from-store type-segment-bases args)))
        " "
        (compiler-ir-type-render
          structural-session
          type-segment-bases
          (& (ast.ast-type-segment-bases-get type-segment-bases ret)))
        ")")]
    [(CFunc signature mode)
      (str_cat.str-cat
        "(CFunc "
        (ast.ast-c-function-mode-name mode)
        " "
        (compiler-ir-type-render
          structural-session
          type-segment-bases
          (& (ast.ast-type-segment-bases-get type-segment-bases signature)))
        ")")]
    [(Tuple elems)
      (str_cat.str-cat
        "(Tuple "
        (compiler-ir-type-list-render
          structural-session
          type-segment-bases
          (& (ast.ast-type-list-from-store type-segment-bases elems)))
        ")")]
    [(Array elem count)
      (str_cat.str-cat
        "(Array "
        (compiler-ir-type-render
          structural-session
          type-segment-bases
          (& (ast.ast-type-segment-bases-get type-segment-bases elem)))
        " "
        (string.int->string count)
        ")")]
    [(DynArray elem)
      (str_cat.str-cat
        "(__tl_dyn-array "
        (compiler-ir-type-render
          structural-session
          type-segment-bases
          (& (ast.ast-type-segment-bases-get type-segment-bases elem)))
        ")")]
    [(Slice elem)
      (str_cat.str-cat
        "(Slice "
        (compiler-ir-type-render
          structural-session
          type-segment-bases
          (& (ast.ast-type-segment-bases-get type-segment-bases elem)))
        ")")]
    [(Box elem)
      (str_cat.str-cat
        "(Box "
        (compiler-ir-type-render
          structural-session
          type-segment-bases
          (& (ast.ast-type-segment-bases-get type-segment-bases elem)))
        ")")]
    [(Region region inner)
      (str_cat.str-cat
        "(Region "
        (compiler-ir-syntax-name-render structural-session region)
        " "
        (compiler-ir-type-render
          structural-session
          type-segment-bases
          (& (ast.ast-type-segment-bases-get type-segment-bases inner)))
        ")")]
    [(ElemPtr size) (str_cat.str-cat "(ElemPtr " (string.int->string size) ")")]
    [(Invalidate lifetime inner)
      (str_cat.str-cat
        "(Invalidate "
        (compiler-ir-syntax-name-render structural-session lifetime)
        " "
        (compiler-ir-type-render
          structural-session
          type-segment-bases
          (& (ast.ast-type-segment-bases-get type-segment-bases inner)))
        ")")]
    [(Ref region inner)
      (str_cat.str-cat
        "(& "
        (compiler-ir-syntax-name-render structural-session region)
        " "
        (compiler-ir-type-render
          structural-session
          type-segment-bases
          (& (ast.ast-type-segment-bases-get type-segment-bases inner)))
        ")")]
    [(MutRef region inner)
      (str_cat.str-cat
        "(&mut "
        (compiler-ir-syntax-name-render structural-session region)
        " "
        (compiler-ir-type-render
          structural-session
          type-segment-bases
          (& (ast.ast-type-segment-bases-get type-segment-bases inner)))
        ")")]
    [(or (Enum name) (Struct name)) (compiler-ir-nominal-render name)]
    [(or (EnumArgs name lifetimes) (StructArgs name lifetimes))
      (compiler-ir-nominal-lifetime-render
        structural-session
        (compiler-ir-nominal-render name)
        (& (ast.ast-lifetime-list-from-store type-segment-bases lifetimes)))]
    [(Var name) (compiler-ir-syntax-name-render structural-session name)]
    [(VarArgs name lifetimes)
      (compiler-ir-nominal-lifetime-render
        structural-session
        (compiler-ir-syntax-name-render structural-session name)
        (& (ast.ast-lifetime-list-from-store type-segment-bases lifetimes)))]
    [(Ptr elem)
      (str_cat.str-cat
        "(Ptr "
        (compiler-ir-type-render
          structural-session
          type-segment-bases
          (& (ast.ast-type-segment-bases-get type-segment-bases elem)))
        ")")]
    [(MutPtr elem)
      (str_cat.str-cat
        "(MutPtr "
        (compiler-ir-type-render
          structural-session
          type-segment-bases
          (& (ast.ast-type-segment-bases-get type-segment-bases elem)))
        ")")]))

(define (compiler-ir-u64-payload-render [value : u64]) : String
  (string.int->string (cast value : i64)))

(define (compiler-ir-value-render [value : (& CompilerIrValue)])
  (:cold) : String
  (match value
    [(Var id) (str_cat.str-cat "%" (string.int->string id))]
    [(GlobalAddr name) (str_cat.str-cat "&@" (compiler-ir-symbol-text name))]
    [(Function name) (str_cat.str-cat "fn@" (compiler-ir-symbol-text name))]
    [(I64 value) (string.int->string value)]
    [(F64 value)
      (str_cat.str-cat "float-bits:" (compiler-ir-u64-payload-render value))]
    [(Bool value)
      (if value
        "true"
        "false")]
    [(Char value) (string.int->string (cast value : i64))]
    [(String value) (string.copy (& (compiler-ir-payload-text value)))]
    [(StrDesc value)
      (str_cat.str-cat
        "&\""
        (string.copy (& (compiler-ir-payload-text value)))
        "\"")]
    [(Bytes value)
      (str_cat.str-cat
        "<bytes:"
        (string.int->string (compiler-ir-payload-length value))
        ">")]
    [(Unit) "unit"]))

(define (compiler-ir-global-init-render [init : (& CompilerIrGlobalInit)])
  (:cold) : String
  (match init
    [(Const value) (compiler-ir-value-render (& value))]
    [(Runtime function)
      (str_cat.str-cat "runtime-init@" (compiler-ir-symbol-text function))]
    [(StaticArray _) "<static-array>"]))

(define (compiler-ir-value-seq-render-from
  [values : (& CompilerIrValueSeq)]
  [index : i64]) : String
  (if (>= index values.len)
    ""
    (str_cat.str-cat
      (if (= index 0)
        ""
        ", ")
      (compiler-ir-value-render (compiler-ir-value-seq-borrow values index))
      (compiler-ir-value-seq-render-from values (+ index 1)))))

(define (compiler-ir-value-seq-render [values : (& CompilerIrValueSeq)]) : String
  (compiler-ir-value-seq-render-from values 0))

(define (compiler-ir-switch-case-render [case : (& CompilerIrSwitchCase)]) : String
  (match case
    [(Case tag label)
      (str_cat.str-cat
        (string.int->string tag)
        ":"
        (compiler-ir-label-text label))]))

(define (compiler-ir-switch-case-seq-render-from
  [cases : (& cases CompilerIrSwitchCaseSeq)]
  [index : i64])
  (:cold) : String
  (if (>= index cases.len)
    ""
    (str_cat.str-cat
      (if (= index 0)
        ""
        ", ")
      (compiler-ir-switch-case-render
        (compiler-ir-switch-case-seq-borrow cases index))
      (compiler-ir-switch-case-seq-render-from cases (+ index 1)))))

(define (compiler-ir-switch-case-seq-render
  [cases : (& cases CompilerIrSwitchCaseSeq)]) : String
  (compiler-ir-switch-case-seq-render-from cases 0))

(define (compiler-ir-call-args-array [values : (& CompilerIrValueSeq)]) : CompilerIrCallArgs
  (let
    [count : i64 values.len]
    [out : (__tl_dyn-array CompilerIrValue)
      (__tl_make-array CompilerIrValue count)]
    (compiler-ir-value-builder-copy-range! (&mut out) (& values.slots) count)
    (Array out)))

(define (compiler-ir-call-args-from-seq [values : (& CompilerIrValueSeq)]) : CompilerIrCallArgs
  (cond
    [(= values.len 0) (Nil)]
    [(= values.len 1) (One (compiler-ir-value-seq-ref values 0))]
    [(= values.len 2)
      (compiler-ir-call-args-two
        (compiler-ir-value-seq-ref values 0)
        (compiler-ir-value-seq-ref values 1))]
    [else (compiler-ir-call-args-array values)]))

(define (compiler-ir-call-args-sret-from-seq
  [values : (& CompilerIrValueSeq)]
  [index : i64]) : CompilerIrCallArgs
  (let
    [count : i64 values.len]
    [out : (__tl_dyn-array CompilerIrValue)
      (__tl_make-array CompilerIrValue count)]
    (compiler-ir-value-builder-copy-range! (&mut out) (& values.slots) count)
    (compiler-ir-call-args-sret out index)))

(define (compiler-ir-call-args-array-render
  [values : (& (__tl_dyn-array CompilerIrValue))]
  [index : i64]) : String
  (if (>= index (array-length values))
    ""
    (str_cat.str-cat
      (compiler-ir-value-render (& (array-ref values index)))
      (if (= (+ index 1) (array-length values))
        ""
        (str_cat.str-cat
          ", "
          (compiler-ir-call-args-array-render values (+ index 1)))))))

(define (compiler-ir-call-args-render [args : (& CompilerIrCallArgs)])
  (:cold) : String
  (match args
    [(Nil) ""]
    [(One a) (compiler-ir-value-render a)]
    [(Two pair)
      (str_cat.str-cat
        (compiler-ir-value-render (& pair.first))
        ", "
        (compiler-ir-value-render (& pair.second)))]
    [(Array values) (compiler-ir-call-args-array-render values 0)]
    [(Sret sret)
      (str_cat.str-cat
        "[sret arg "
        (string.int->string sret.index)
        "] "
        (compiler-ir-call-args-array-render (& sret.values) 0))]))

(define (compiler-ir-call-args-count [args : (& CompilerIrCallArgs)]) : i64
  (match args
    [(Nil) 0]
    [(One _) 1]
    [(Two _) 2]
    [(Array values) (array-length values)]
    [(Sret sret) (array-length sret.values)]))

(define (compiler-ir-call-arg [args : (& CompilerIrCallArgs)] [index : i64]) : CompilerIrValue
  (match args
    [(Nil) (Unit)]
    [(One value) value]
    [(Two pair)
      (if (= index 0)
        pair.first
        pair.second)]
    [(Array values) (array-ref values index)]
    [(Sret sret) (array-ref sret.values index)]))

(define (compiler-ir-spmd-backend-render [backend : CompilerIrSpmdBackend]) : String
  (match backend
    [(Scalar) "scalar"]
    [(Sse2) "sse2"]
    [(Avx2) "avx2"]
    [(Avx512) "avx512"]))

(define (compiler-ir-spmd-value-class-render [class : CompilerIrSpmdValueClass]) : String
  (match class
    [(Uniform) "uniform"]
    [(Varying) "varying"]
    [(Mask) "mask"]))

(define (compiler-ir-spmd-call-arg-render
  [structural-session : cis.InternStructuralSessionHandle]
  [type-segment-bases : i64]
  [arg : (& CompilerIrSpmdCallArg)]) : String
  (match arg
    [(Arg class value ty)
      (str_cat.str-cat
        (compiler-ir-spmd-value-class-render class)
        " "
        (compiler-ir-value-render value)
        " : "
        (compiler-ir-type-render structural-session type-segment-bases (& ty)))]))

(define (compiler-ir-spmd-call-arg-seq-render-from
  [structural-session : cis.InternStructuralSessionHandle]
  [type-segment-bases : i64]
  [seq : (& CompilerIrSpmdCallArgSeq)]
  [index : i64]) : String
  (let
    [count : i64 seq.len]
    (if (>= index count)
      ""
      (str_cat.str-cat
        (compiler-ir-spmd-call-arg-render
          structural-session
          type-segment-bases
          (& (array-ref seq.slots index)))
        (if (= (+ index 1) count)
          ""
          (str_cat.str-cat
            ", "
            (compiler-ir-spmd-call-arg-seq-render-from
              structural-session
              type-segment-bases
              seq
              (+ index 1))))))))

(define (compiler-ir-spmd-call-args-render
  [structural-session : cis.InternStructuralSessionHandle]
  [type-segment-bases : i64]
  [args : (& CompilerIrSpmdCallArgSeq)]) : String
  (compiler-ir-spmd-call-arg-seq-render-from
    structural-session
    type-segment-bases
    args
    0))

(define (compiler-ir-spmd-call-arg-seq-count
  [args : (& CompilerIrSpmdCallArgSeq)]) : i64
  args.len)

(define (compiler-ir-spmd-result-render
  [structural-session : cis.InternStructuralSessionHandle]
  [type-segment-bases : i64]
  [result : (& CompilerIrSpmdCallResult)]) : String
  (match result
    [(Unit) "unit"]
    [(Value _ class ty)
      (str_cat.str-cat
        (compiler-ir-spmd-value-class-render class)
        " "
        (compiler-ir-type-render structural-session type-segment-bases (& ty)))]))

(define (compiler-ir-tail-call-render
  [structural-session : cis.InternStructuralSessionHandle]
  [type-segment-bases : i64]
  [name : i64]
  [args : (& CompilerIrCallArgs)]
  [ty : (& ast.AstType)]) : String
  (str_cat.str-cat
    "  tailcall "
    (compiler-ir-symbol-text name)
    "("
    (compiler-ir-call-args-render args)
    ") : "
    (compiler-ir-type-render structural-session type-segment-bases ty)))

;; Origin suffix of a rendered `spmd_call`: the full private descriptor, or the
;; selected imported helper and the symbol it links to.
(define (compiler-ir-spmd-call-origin-render
  [structural-session : cis.InternStructuralSessionHandle]
  [type-segment-bases : i64]
  [origin : (& CompilerIrSpmdCallOrigin)]) : String
  (match origin
    [(Private abi)
      (str_cat.str-cat
        " private "
        (compiler-ir-spmd-private-abi-render
          structural-session
          type-segment-bases
          abi))]
    [(Imported selected)
      (str_cat.str-cat
        " imported "
        (& selected.package-owner)
        "/"
        (& selected.canonical-helper)
        " "
        (& selected.abi)
        " "
        (& selected.link-symbol))]))

(define (compiler-ir-spmd-call-render
  [structural-session : cis.InternStructuralSessionHandle]
  [type-segment-bases : i64]
  [callee : i64]
  [backend : CompilerIrSpmdBackend]
  [lanes : i64]
  [active-mask : (& CompilerIrValue)]
  [args : (& CompilerIrSpmdCallArgSeq)]
  [result : (& CompilerIrSpmdCallResult)]
  [origin : (& CompilerIrSpmdCallOrigin)]) : String
  (str_cat.str-cat
    "  spmd_call "
    (compiler-ir-symbol-text callee)
    " backend "
    (compiler-ir-spmd-backend-render backend)
    " lanes "
    (string.int->string lanes)
    " mask "
    (compiler-ir-value-render active-mask)
    "("
    (compiler-ir-spmd-call-args-render
      structural-session
      type-segment-bases
      args)
    ") : "
    (compiler-ir-spmd-result-render
      structural-session
      type-segment-bases
      result)
    (compiler-ir-spmd-call-origin-render
      structural-session
      type-segment-bases
      origin)))

(define (compiler-ir-tail-call-indirect-render
  [structural-session : cis.InternStructuralSessionHandle]
  [type-segment-bases : i64]
  [callee : (& CompilerIrValue)]
  [args : (& CompilerIrCallArgs)]
  [ty : (& ast.AstType)]) : String
  (str_cat.str-cat
    "  tailcall* "
    (compiler-ir-value-render callee)
    "("
    (compiler-ir-call-args-render args)
    ") : "
    (compiler-ir-type-render structural-session type-segment-bases ty)))

(define (compiler-ir-bin-op-render [op : (& CompilerIrBinOp)]) : String
  (match op
    [(BitAnd) "bit_and"]
    [(BitOr) "bit_or"]
    [(BitXor) "bit_xor"]
    [_ (compiler-ir-binop-name op)]))

(define (compiler-ir-un-op-tag [op : (& CompilerIrUnOp)]) : i64
  (match op
    [(Neg) 0]
    [(Not) 1]
    [(BitNot) 2]
    [(Sqrt) 3]
    [(BitLength) 4]))

(define (compiler-ir-un-op-eq?
  [a : (& CompilerIrUnOp)]
  [b : (& CompilerIrUnOp)]) : bool
  (= (compiler-ir-un-op-tag a) (compiler-ir-un-op-tag b)))

(define (compiler-ir-un-op-render [op : CompilerIrUnOp]) : String
  (match op
    [(Neg) "neg"]
    [(Not) "not"]
    [(BitNot) "bit_not"]
    [(Sqrt) "sqrt"]
    [(BitLength) "bit_length"]))

(define (compiler-ir-mask-bin-op-render [op : CompilerIrMaskBinOp]) : String
  (match op
    [(And) "and"]
    [(Or) "or"]))

(define (compiler-ir-vector-reduce-op-render [op : CompilerIrVectorReduceOp]) : String
  (match op
    [(Sum) "sum"]
    [(Min) "min"]
    [(Max) "max"]
    [(LastLane) "last_lane"]))

(define (compiler-ir-vector-prefix-op-render [op : CompilerIrVectorPrefixOp]) : String
  (match op
    [(Sum) "sum"]
    [(Min) "min"]
    [(Max) "max"]
    [(All) "all"]
    [(Any) "any"]
    [(SplatLast) "splat_last"]))

(define (compiler-ir-mask-reduce-op-render [op : CompilerIrMaskReduceOp]) : String
  (match op
    [(All) "all"]
    [(Any) "any"]))

(define (compiler-ir-dst-render [dst : i64]) : String
  (str_cat.str-cat "  %" (string.int->string dst) " = "))

(define (compiler-ir-typed-value-render
  [structural-session : cis.InternStructuralSessionHandle]
  [type-segment-bases : i64]
  [value : (& CompilerIrValue)]
  [ty : (& ast.AstType)]) : String
  (str_cat.str-cat
    (compiler-ir-value-render value)
    " : "
    (compiler-ir-type-render structural-session type-segment-bases ty)))

(define (compiler-ir-maybe-value-render [value : (& CompilerIrMaybeValue)]) : String
  (match value
    [(No) ""]
    [(Some inner) (compiler-ir-value-render inner)]))

(define (compiler-ir-phi-input-seq-render-from
  [inputs : (& CompilerIrPhiInputSeq)]
  [index : i64])
  (:cold) : String
  (if (>= index (cast inputs.len : i64))
    ""
    (let
      [input (compiler-ir-phi-input-seq-ref inputs index)]
      (str_cat.str-cat
        (if (= index 0)
          ""
          ", ")
        "["
        (compiler-ir-value-render input.value)
        ", "
        (compiler-ir-label-text input.label)
        "]"
        (compiler-ir-phi-input-seq-render-from inputs (+ index 1))))))

(define (compiler-ir-phi-input-seq-render [inputs : (& CompilerIrPhiInputSeq)]) : String
  (compiler-ir-phi-input-seq-render-from inputs 0))

(define (compiler-ir-c-abi-return-slot-seq-render-from
  [structural-session : cis.InternStructuralSessionHandle]
  [type-segment-bases : i64]
  [slots : (& (__tl_dyn-array CompilerIrCAbiReturnSlot))]
  [index : i64]
  [count : i64])
  (:cold) : String
  (if (>= index count)
    ""
    (match (& (array-ref slots index))
      [(Slot ty offset)
        (str_cat.str-cat
          (compiler-ir-type-render structural-session type-segment-bases (& ty))
          "@"
          (string.int->string offset)
          (if (= (+ index 1) count)
            ""
            (str_cat.str-cat
              ", "
              (compiler-ir-c-abi-return-slot-seq-render-from
                structural-session
                type-segment-bases
                slots
                (+ index 1)
                count))))])))

(define (compiler-ir-c-abi-return-slot-seq-render
  [structural-session : cis.InternStructuralSessionHandle]
  [type-segment-bases : i64]
  [slots : (& CompilerIrCAbiReturnSlotSeq)]) : String
  (compiler-ir-c-abi-return-slot-seq-render-from
    structural-session
    type-segment-bases
    (& slots.slots)
    0
    slots.len))

(define (ir-type-render
  [structural-session : cis.InternStructuralSessionHandle]
  [type-segment-bases : i64]
  [ty : CompilerIrType]) : String
  (compiler-ir-type-render
    structural-session
    type-segment-bases
    (& (ir-type-unpack ty))))

(define (compiler-ir-instr-render
  [structural-session : cis.InternStructuralSessionHandle]
  [type-segment-bases : i64]
  [instr : (& CompilerIrInstr)])
  (:cold) : String
  (match instr
    [(Mov dst value ty)
      (str_cat.str-cat
        (compiler-ir-dst-render dst)
        "mov "
        (compiler-ir-typed-value-render
          structural-session
          type-segment-bases
          (& value)
          (& ty)))]
    [(AddrOf dst src _storage-words ty)
      (str_cat.str-cat
        (compiler-ir-dst-render dst)
        "addr_of %"
        (string.int->string src)
        " storage "
        (string.int->string _storage-words)
        " : "
        (compiler-ir-type-render structural-session type-segment-bases (& ty)))]
    [(Lend dst value ty)
      (str_cat.str-cat
        (compiler-ir-dst-render dst)
        "lend "
        (compiler-ir-typed-value-render
          structural-session
          type-segment-bases
          (& value)
          (& ty)))]
    [(Gep dst base offset ty)
      (str_cat.str-cat
        (compiler-ir-dst-render dst)
        "gep "
        (compiler-ir-value-render base)
        ", "
        (compiler-ir-typed-value-render
          structural-session
          type-segment-bases
          (& offset)
          (& (ir-type-unpack ty))))]
    [(Load dst source ty)
      (str_cat.str-cat
        (compiler-ir-dst-render dst)
        "load "
        (compiler-ir-typed-value-render
          structural-session
          type-segment-bases
          (& source)
          (& ty)))]
    [(StoreOwned ptr value ty)
      (str_cat.str-cat
        "  store_owned "
        (compiler-ir-value-render value)
        " -> "
        (compiler-ir-value-render ptr)
        " : "
        (compiler-ir-type-render structural-session type-segment-bases (& ty)))]
    [(StorePtr ptr value ty)
      (str_cat.str-cat
        "  store_ptr "
        (compiler-ir-value-render ptr)
        ", "
        (compiler-ir-typed-value-render
          structural-session
          type-segment-bases
          (& value)
          (& ty)))]
    [(CopyBytes dst src count)
      (str_cat.str-cat
        "  copy_bytes "
        (compiler-ir-value-render dst)
        ", "
        (compiler-ir-value-render src)
        ", "
        (string.int->string count))]
    [(BoundsCheck index length message)
      (str_cat.str-cat
        "  bounds_check "
        (compiler-ir-value-render index)
        ", "
        (compiler-ir-value-render length)
        " message \""
        (compiler-ir-label-text message)
        "\"")]
    [(Cast dst value from to)
      (str_cat.str-cat
        (compiler-ir-dst-render dst)
        "cast "
        (compiler-ir-value-render value)
        " : "
        (ir-type-render structural-session type-segment-bases from)
        " to "
        (ir-type-render structural-session type-segment-bases to))]
    [(Bitcast dst value from to)
      (str_cat.str-cat
        (compiler-ir-dst-render dst)
        "bitcast "
        (compiler-ir-value-render value)
        " : "
        (ir-type-render structural-session type-segment-bases from)
        " to "
        (ir-type-render structural-session type-segment-bases to))]
    [(BinOp dst op lhs rhs ty)
      (str_cat.str-cat
        (compiler-ir-dst-render dst)
        (compiler-ir-bin-op-render (& op))
        " "
        (compiler-ir-value-render lhs)
        ", "
        (compiler-ir-typed-value-render
          structural-session
          type-segment-bases
          (& rhs)
          (& (ir-type-unpack ty))))]
    [(UnOp dst op value ty)
      (str_cat.str-cat
        (compiler-ir-dst-render dst)
        (compiler-ir-un-op-render op)
        " "
        (compiler-ir-typed-value-render
          structural-session
          type-segment-bases
          (& value)
          (& ty)))]
    [(LaneId dst lanes ty)
      (str_cat.str-cat
        (compiler-ir-dst-render dst)
        "lane_id "
        (string.int->string lanes)
        " : "
        (compiler-ir-type-render structural-session type-segment-bases (& ty)))]
    [(Splat dst value lanes ty)
      (str_cat.str-cat
        (compiler-ir-dst-render dst)
        "splat "
        (compiler-ir-value-render value)
        " lanes "
        (string.int->string lanes)
        " : "
        (compiler-ir-type-render structural-session type-segment-bases (& ty)))]
    [(VectorBinOp p)
      (str_cat.str-cat
        (compiler-ir-dst-render p.dst)
        "vector_"
        (compiler-ir-bin-op-render (& p.op))
        " "
        (compiler-ir-value-render p.lhs)
        ", "
        (compiler-ir-value-render p.rhs)
        " lanes "
        (string.int->string p.lanes)
        " : "
        (compiler-ir-type-render structural-session type-segment-bases (& p.ty)))]
    [(VectorUnOp p)
      (str_cat.str-cat
        (compiler-ir-dst-render p.dst)
        "vector_"
        (compiler-ir-un-op-render (deref (& p.op)))
        " "
        (compiler-ir-value-render p.src)
        (match (& p.mask)
          [(Some mask-val)
            (str_cat.str-cat " mask " (compiler-ir-value-render mask-val))]
          [(No) ""])
        " lanes "
        (string.int->string p.lanes)
        " : "
        (compiler-ir-type-render structural-session type-segment-bases (& p.ty)))]
    [(VectorPrefix p)
      (str_cat.str-cat
        (compiler-ir-dst-render p.dst)
        "vector_prefix_"
        (compiler-ir-vector-prefix-op-render (deref (& p.op)))
        " "
        (compiler-ir-value-render p.src)
        ", carry "
        (compiler-ir-value-render p.carry)
        " lanes "
        (string.int->string p.lanes)
        " : "
        (compiler-ir-type-render structural-session type-segment-bases (& p.ty)))]
    [(VectorReduce dst op value lanes ty)
      (str_cat.str-cat
        (compiler-ir-dst-render dst)
        "vector_reduce_"
        (compiler-ir-vector-reduce-op-render op)
        " "
        (compiler-ir-value-render value)
        " lanes "
        (string.int->string lanes)
        " : "
        (ir-type-render structural-session type-segment-bases ty))]
    [(VectorCompare p)
      (str_cat.str-cat
        (compiler-ir-dst-render p.dst)
        "vector_compare_"
        (compiler-ir-bin-op-render (& p.op))
        " "
        (compiler-ir-value-render p.lhs)
        ", "
        (compiler-ir-value-render p.rhs)
        " lanes "
        (string.int->string p.lanes)
        " : "
        (compiler-ir-type-render structural-session type-segment-bases (& p.ty)))]
    [(MaskBinOp dst op lhs rhs lanes)
      (str_cat.str-cat
        (compiler-ir-dst-render dst)
        "mask_"
        (compiler-ir-mask-bin-op-render op)
        " "
        (compiler-ir-value-render lhs)
        ", "
        (compiler-ir-value-render rhs)
        " lanes "
        (string.int->string lanes))]
    [(MaskNot dst value lanes)
      (str_cat.str-cat
        (compiler-ir-dst-render dst)
        "mask_not "
        (compiler-ir-value-render value)
        " lanes "
        (string.int->string lanes))]
    [(MaskReduce dst op value lanes)
      (str_cat.str-cat
        (compiler-ir-dst-render dst)
        "mask_reduce_"
        (compiler-ir-mask-reduce-op-render op)
        " "
        (compiler-ir-value-render value)
        " lanes "
        (string.int->string lanes))]
    [(Select p)
      (str_cat.str-cat
        (compiler-ir-dst-render p.dst)
        "select "
        (compiler-ir-value-render p.mask)
        ", "
        (compiler-ir-value-render p.on-true)
        ", "
        (compiler-ir-value-render p.on-false)
        " lanes "
        (string.int->string p.lanes)
        " : "
        (compiler-ir-type-render structural-session type-segment-bases (& p.ty)))]
    [(FloatMulAdd p)
      (str_cat.str-cat
        (compiler-ir-dst-render p.dst)
        "float_mul_add "
        (compiler-ir-value-render p.a)
        ", "
        (compiler-ir-value-render p.b)
        ", "
        (compiler-ir-value-render p.c)
        " : "
        (compiler-ir-type-render structural-session type-segment-bases (& p.ty)))]
    [(VectorLoad dst base index lanes ty)
      (str_cat.str-cat
        (compiler-ir-dst-render dst)
        "vector_load "
        (compiler-ir-value-render base)
        ", "
        (compiler-ir-value-render index)
        " lanes "
        (string.int->string lanes)
        " : "
        (ir-type-render structural-session type-segment-bases ty))]
    [(VectorStore p)
      (str_cat.str-cat
        "  vector_store "
        (compiler-ir-value-render p.base)
        ", "
        (compiler-ir-value-render p.index)
        ", "
        (compiler-ir-value-render p.value)
        " lanes "
        (string.int->string p.lanes)
        " : "
        (compiler-ir-type-render structural-session type-segment-bases (& p.ty)))]
    [(PredicatedStore p)
      (str_cat.str-cat
        "  predicated_store "
        (compiler-ir-value-render p.base)
        ", "
        (compiler-ir-value-render p.index)
        ", "
        (compiler-ir-value-render p.value)
        " mask "
        (compiler-ir-value-render p.mask)
        " lanes "
        (string.int->string p.lanes)
        " : "
        (compiler-ir-type-render structural-session type-segment-bases (& p.ty)))]
    [(PredicatedLoad p)
      (str_cat.str-cat
        (compiler-ir-dst-render p.dst)
        "predicated_load "
        (compiler-ir-value-render p.base)
        ", "
        (compiler-ir-value-render p.index)
        " mask "
        (compiler-ir-value-render p.mask)
        " lanes "
        (string.int->string p.lanes)
        " : "
        (compiler-ir-type-render structural-session type-segment-bases (& p.ty)))]
    [(GatherLoad p)
      (str_cat.str-cat
        (compiler-ir-dst-render p.dst)
        "gather_load "
        (compiler-ir-value-render p.base)
        ", "
        (compiler-ir-value-render p.into)
        ", "
        (compiler-ir-value-render p.index)
        " lane "
        (string.int->string p.lane)
        " lanes "
        (string.int->string p.lanes)
        " : "
        (compiler-ir-type-render structural-session type-segment-bases (& p.ty)))]
    [(VectorShuffle p)
      (str_cat.str-cat
        (compiler-ir-dst-render p.dst)
        "vector_shuffle "
        (compiler-ir-value-render p.source)
        ", "
        (compiler-ir-value-render p.selector-low)
        ", "
        (compiler-ir-maybe-value-render (& p.selector-high))
        " active "
        (compiler-ir-value-render p.active-lanes)
        " lanes "
        (string.int->string p.lanes)
        " : "
        (compiler-ir-type-render structural-session type-segment-bases (& p.ty)))]
    [(VectorConvert p)
      (str_cat.str-cat
        (compiler-ir-dst-render p.dst)
        "vector_convert "
        (compiler-ir-value-render p.low)
        (match (& p.high)
          [(Some high) (str_cat.str-cat ", " (compiler-ir-value-render high))]
          [(No) (str_cat.str-cat " half " (string.int->string p.half))])
        " lanes "
        (string.int->string p.lanes)
        " : "
        (compiler-ir-type-render
          structural-session
          type-segment-bases
          (& p.from))
        " to "
        (compiler-ir-type-render structural-session type-segment-bases (& p.to)))]
    [(TailMask dst index length lanes)
      (str_cat.str-cat
        (compiler-ir-dst-render dst)
        "tail_mask "
        (compiler-ir-value-render index)
        ", "
        (compiler-ir-value-render length)
        " lanes "
        (string.int->string lanes))]
    [(EntryArgc dst)
      (str_cat.str-cat (compiler-ir-dst-render dst) "entry_argc")]
    [(EntryArgv dst)
      (str_cat.str-cat (compiler-ir-dst-render dst) "entry_argv")]
    [(EntryEnvp dst)
      (str_cat.str-cat (compiler-ir-dst-render dst) "entry_envp")]
    [(CpuId dst leaf subleaf word)
      (str_cat.str-cat
        (compiler-ir-dst-render dst)
        "cpuid "
        (compiler-ir-value-render leaf)
        ", "
        (compiler-ir-value-render subleaf)
        " word "
        (string.int->string word))]
    [(Xgetbv dst index)
      (str_cat.str-cat
        (compiler-ir-dst-render dst)
        "xgetbv "
        (compiler-ir-value-render index))]
    [(Syscall dst args)
      (str_cat.str-cat
        (compiler-ir-dst-render dst)
        "syscall("
        (compiler-ir-call-args-render args)
        ")")]
    [(Call dst name args ty)
      (str_cat.str-cat
        (compiler-ir-dst-render dst)
        "call "
        (compiler-ir-symbol-text name)
        "("
        (compiler-ir-call-args-render args)
        ") : "
        (ir-type-render structural-session type-segment-bases ty))]
    [(CallIndirect p)
      (str_cat.str-cat
        (compiler-ir-dst-render p.dst)
        "call* "
        (compiler-ir-value-render p.callee)
        "("
        (compiler-ir-call-args-render (& p.args))
        ") : "
        (compiler-ir-type-render structural-session type-segment-bases (& p.ty))
        " abi "
        (compiler-ir-type-render
          structural-session
          type-segment-bases
          (& p.signature)))]
    [(CallIndirectC p)
      (str_cat.str-cat
        (compiler-ir-dst-render p.dst)
        "call_c* "
        (compiler-ir-value-render p.callee)
        "("
        (compiler-ir-call-args-render (& p.args))
        ") : "
        (ir-type-render
          structural-session
          type-segment-bases
          (deref (& p.signature))))]
    [(CallCAbiStoreResult p)
      (str_cat.str-cat
        "  call_c_store "
        (compiler-ir-symbol-text p.name)
        "("
        (compiler-ir-call-args-render (& p.args))
        ") -> "
        (compiler-ir-value-render p.base)
        " ["
        (compiler-ir-c-abi-return-slot-seq-render
          structural-session
          type-segment-bases
          (& p.slots))
        "]")]
    [(CallIndirectCAbiStoreResult p)
      (str_cat.str-cat
        "  call_c_store* "
        (compiler-ir-value-render p.callee)
        "("
        (compiler-ir-call-args-render (& p.args))
        ") -> "
        (compiler-ir-value-render p.base)
        " ["
        (compiler-ir-c-abi-return-slot-seq-render
          structural-session
          type-segment-bases
          (& p.slots))
        "] abi "
        (ir-type-render
          structural-session
          type-segment-bases
          (deref (& p.signature))))]
    [(TailCall name args ty)
      (compiler-ir-tail-call-render
        structural-session
        type-segment-bases
        name
        args
        (& ty))]
    [(TailCallIndirect callee args ty)
      (compiler-ir-tail-call-indirect-render
        structural-session
        type-segment-bases
        (& callee)
        args
        (& (ir-type-unpack ty)))]
    [(SpmdCall p)
      (compiler-ir-spmd-call-render
        structural-session
        type-segment-bases
        p.callee
        (deref (& p.backend))
        p.lanes
        (& p.active-mask)
        (& p.args)
        (& p.result)
        (& p.origin))]
    [(Store global value ty)
      (str_cat.str-cat
        "  store @"
        (compiler-ir-symbol-text global)
        ", "
        (compiler-ir-typed-value-render
          structural-session
          type-segment-bases
          (& value)
          (& ty)))]
    [(Jump label) (str_cat.str-cat "  jump " (compiler-ir-label-text label))]
    [(or (Branch test on-true on-false) (TotalEnumBranch test on-true on-false))
      (str_cat.str-cat
        "  branch "
        (compiler-ir-value-render test)
        ", "
        (compiler-ir-label-text on-true)
        ", "
        (compiler-ir-label-text on-false))]
    [(Return value)
      (str_cat.str-cat "  return " (compiler-ir-maybe-value-render (& value)))]
    [(Phi dst inputs ty)
      (str_cat.str-cat
        (compiler-ir-dst-render dst)
        "phi "
        (compiler-ir-phi-input-seq-render inputs)
        " : "
        (compiler-ir-type-render structural-session type-segment-bases (& ty)))]
    [(Pack dst values ty)
      (str_cat.str-cat
        (compiler-ir-dst-render dst)
        "pack ["
        (compiler-ir-value-seq-render values)
        "] : "
        (compiler-ir-type-render structural-session type-segment-bases (& ty)))]
    [(Word dst value index ty)
      (str_cat.str-cat
        (compiler-ir-dst-render dst)
        "word "
        (compiler-ir-value-render value)
        ", "
        (string.int->string index)
        " : "
        (compiler-ir-type-render structural-session type-segment-bases (& ty)))]
    [(Switch index base cases default-label ty)
      (str_cat.str-cat
        (compiler-ir-switch-render index base cases default-label)
        " : "
        (compiler-ir-type-render
          structural-session
          type-segment-bases
          (& (ir-type-unpack ty))))]
    [(TotalEnumSwitch index base cases default-label _)
      (compiler-ir-switch-render index base cases default-label)]))

(define (compiler-ir-switch-render
  [index : (& CompilerIrValue)]
  [base : i64]
  [cases : (& CompilerIrSwitchCaseSeq)]
  [default-label : i64]) : String
  (str_cat.str-cat
    "  switch "
    (compiler-ir-value-render index)
    " base "
    (string.int->string base)
    " ["
    (compiler-ir-switch-case-seq-render cases)
    "] default "
    (compiler-ir-label-text default-label)))

;; Render into a segmented text buffer: appending one instruction is O(its
;; rendered size), so a full program render is linear in output bytes rather
;; than copying the remaining text once per element.
(define (compiler-ir-instr-seq-render-into
  [structural-session : cis.InternStructuralSessionHandle]
  [type-segment-bases : i64]
  [buf : text_buf.TextBuf]
  [instrs : (& CompilerIrInstrSeq)]
  [index : i64]) : text_buf.TextBuf
  (if (>= index (compiler-ir-instr-seq-count instrs))
    buf
    (compiler-ir-instr-seq-render-into
      structural-session
      type-segment-bases
      (text_buf.append
        (text_buf.append
          buf
          (compiler-ir-instr-render
            structural-session
            type-segment-bases
            (compiler-ir-instr-seq-borrow instrs index)))
        "\n")
      instrs
      (+ index 1))))

(define (compiler-ir-instr-seq-render-from
  [structural-session : cis.InternStructuralSessionHandle]
  [type-segment-bases : i64]
  [instrs : (& CompilerIrInstrSeq)]
  [index : i64]) : String
  (text_buf.render
    (compiler-ir-instr-seq-render-into
      structural-session
      type-segment-bases
      (text_buf.empty)
      instrs
      index)))

(define (compiler-ir-block-render
  [structural-session : cis.InternStructuralSessionHandle]
  [type-segment-bases : i64]
  [block : (& CompilerIrBlock)]) : String
  (match block
    [(Block label instrs)
      (str_cat.str-cat
        (compiler-ir-label-text label)
        ":
"
        (compiler-ir-instr-seq-render-from
          structural-session
          type-segment-bases
          (& instrs)
          0))]))

(define (compiler-ir-block-list-render-into
  [structural-session : cis.InternStructuralSessionHandle]
  [type-segment-bases : i64]
  [buf : text_buf.TextBuf]
  [blocks : (& blocks (Slice CompilerIrBlock))])
  (:cold) : text_buf.TextBuf
  (match blocks
    [(slice) buf]
    [(slice block)
      (text_buf.append
        buf
        (compiler-ir-block-render structural-session type-segment-bases block))]
    [(slice block & rest)
      (compiler-ir-block-list-render-into
        structural-session
        type-segment-bases
        (text_buf.append
          (text_buf.append
            buf
            (compiler-ir-block-render
              structural-session
              type-segment-bases
              block))
          "\n")
        rest)]))

(define (compiler-ir-block-list-render
  [structural-session : cis.InternStructuralSessionHandle]
  [type-segment-bases : i64]
  [blocks : (& CompilerIrBlockList)]) : String
  (text_buf.render
    (compiler-ir-block-list-render-into
      structural-session
      type-segment-bases
      (text_buf.empty)
      (compiler-ir-block-list-view blocks))))

(define (compiler-ir-param-render
  [structural-session : cis.InternStructuralSessionHandle]
  [type-segment-bases : i64]
  [param : (& CompilerIrParam)]) : String
  (match param
    [(Param name ty var)
      (str_cat.str-cat
        name
        "=%"
        (string.int->string var)
        ":"
        (compiler-ir-type-render structural-session type-segment-bases (& ty)))]))

(define (compiler-ir-param-seq-render-from
  [structural-session : cis.InternStructuralSessionHandle]
  [type-segment-bases : i64]
  [params : (& CompilerIrParamSeq)]
  [index : i64]) : String
  (if (>= index params.len)
    ""
    (str_cat.str-cat
      (compiler-ir-param-render
        structural-session
        type-segment-bases
        (compiler-ir-param-seq-borrow params index))
      (if (= (+ index 1) params.len)
        ""
        (str_cat.str-cat
          ", "
          (compiler-ir-param-seq-render-from
            structural-session
            type-segment-bases
            params
            (+ index 1)))))))

(define (compiler-ir-param-seq-render
  [structural-session : cis.InternStructuralSessionHandle]
  [type-segment-bases : i64]
  [params : (& CompilerIrParamSeq)]) : String
  (compiler-ir-param-seq-render-from
    structural-session
    type-segment-bases
    params
    0))

(define (compiler-ir-function-render
  [structural-session : cis.InternStructuralSessionHandle]
  [type-segment-bases : i64]
  [func : (& CompilerIrFunction)])
  (:cold) : String
  (match func
    [(Function name params ret vars blocks function-abi cold?)
      (str_cat.str-cat
        "function @"
        (compiler-ir-symbol-text name)
        "("
        (compiler-ir-param-seq-render
          structural-session
          type-segment-bases
          (& params))
        ") -> "
        (compiler-ir-type-render structural-session type-segment-bases (& ret))
        " vars "
        (string.int->string vars)
        (match function-abi
          [(Ordinary) ""]
          [(ReturnStorage storage)
            (str_cat.str-cat
              " abi "
              (compiler-ir-return-storage-render
                structural-session
                type-segment-bases
                (& (deref storage))))]
          [(SpmdPrivate private-box)
            (str_cat.str-cat
              " abi "
              (compiler-ir-spmd-private-abi-render
                structural-session
                type-segment-bases
                (& (deref private-box))))])
        (if cold?
          " cold"
          "")
        " {\n"
        (compiler-ir-block-list-render
          structural-session
          type-segment-bases
          (& blocks))
        "}\n")]))

(define (compiler-ir-return-storage-convention-render
  [convention : CompilerIrReturnStorageConvention]) : String
  (match convention
    [(CompilerIrReturnStorageConvention.InternalLeading) "internal-leading"]
    [(CompilerIrReturnStorageConvention.SysV) "sysv"]
    [(CompilerIrReturnStorageConvention.Win64) "win64"]))

(define (compiler-ir-return-storage-render
  [session : cis.InternStructuralSessionHandle]
  [bases : i64]
  [storage : (& CompilerIrReturnStorageAbi)])
  (:cold) : String
  (str_cat.str-cat
    "return-storage "
    (match storage
      [(fields convention)
        (compiler-ir-return-storage-convention-render convention)])
    " arg "
    (string.int->string storage.index)
    " bytes "
    (string.int->string storage.bytes)
    " align "
    (string.int->string storage.alignment)
    " output "
    (compiler-ir-type-render session bases storage.output)
    " result "
    (compiler-ir-type-render session bases storage.physical-result)
    " params ("
    (compiler-ir-type-list-render session bases storage.physical-params)
    ") source "
    (compiler-ir-type-render session bases storage.source-signature)))

(define (compiler-ir-function-seq-render-into
  [structural-session : cis.InternStructuralSessionHandle]
  [type-segment-bases : i64]
  [buf : text_buf.TextBuf]
  [functions : (& CompilerIrFunctionSeq)])
  (:cold) : text_buf.TextBuf
  (for [index (iterator.range 0 functions.len)]
    (when (> index 0) (set! buf (text_buf.append buf "\n")))
    (set!
      buf
      (text_buf.append
        buf
        (compiler-ir-function-render
          structural-session
          type-segment-bases
          (compiler-ir-function-seq-borrow functions index)))))
  buf)

(define (compiler-ir-global-render
  [structural-session : cis.InternStructuralSessionHandle]
  [type-segment-bases : i64]
  [global : (& CompilerIrGlobal)]) : String
  (match global
    [(Global name ty init storage)
      (str_cat.str-cat
        "global @"
        (compiler-ir-symbol-text name)
        " : "
        (compiler-ir-type-render structural-session type-segment-bases (& ty))
        " = "
        (compiler-ir-global-init-render (& init))
        (compiler-ir-global-storage-render (& storage))
        "\n")]))

(define (compiler-ir-global-storage-clone
  [storage : (& CompilerIrGlobalStorage)]) : CompilerIrGlobalStorage
  (match storage
    [(Word) (CompilerIrGlobalStorage.Word)]
    [(Inline size align) (CompilerIrGlobalStorage.Inline size align)]))

;; The inline byte size of a global's storage, or 0 for a word cell.
(define (compiler-ir-global-storage-inline-size
  [storage : (& CompilerIrGlobalStorage)]) : i64
  (match storage
    [(Word) 0]
    [(Inline size _) size]))

(define (compiler-ir-global-storage-render
  [storage : (& CompilerIrGlobalStorage)]) : String
  (match storage
    [(Word) ""]
    [(Inline size align)
      (str_cat.str-cat
        " inline "
        (string.int->string size)
        " "
        (string.int->string align))]))

(define (compiler-ir-global-seq-render-into
  [structural-session : cis.InternStructuralSessionHandle]
  [type-segment-bases : i64]
  [buf : text_buf.TextBuf]
  [globals : (& CompilerIrGlobalSeq)])
  (:cold) : text_buf.TextBuf
  (let
    [out : text_buf.TextBuf buf]
    (for [index (iterator.range 0 globals.len)]
      (set!
        out
        (text_buf.append
          out
          (compiler-ir-global-render
            structural-session
            type-segment-bases
            (compiler-ir-global-seq-borrow globals index)))))
    out))

(define (compiler-ir-extern-abi-render
  [structural-session : cis.InternStructuralSessionHandle]
  [type-segment-bases : i64]
  [abi : (& ast.AstExternAbi)]) : String
  (match abi
    [(C) "c"]
    [(CVarargsOpen) "c-varargs"]
    [(CVarargsTyped ty)
      (str_cat.str-cat
        "c-varargs:"
        (compiler-ir-type-render structural-session type-segment-bases (& ty)))]
    [(TypeLisp) "typelisp"]))

(define (compiler-ir-extern-render
  [structural-session : cis.InternStructuralSessionHandle]
  [type-segment-bases : i64]
  [extern : (& CompilerIrExtern)])
  (:cold) : String
  (match extern
    [(Extern name _ symbol ty abi _ _ weak storage _ _ cold?)
      (str_cat.str-cat
        "extern @"
        (compiler-ir-symbol-text name)
        " symbol \""
        symbol
        "\" : "
        (compiler-ir-type-render structural-session type-segment-bases (& ty))
        " abi "
        (compiler-ir-extern-abi-render
          structural-session
          type-segment-bases
          (& abi))
        (if weak
          " weak"
          "")
        (match storage
          [(CompilerIrReturnStorage.None) ""]
          [(CompilerIrReturnStorage.Some boxed)
            (str_cat.str-cat
              " "
              (compiler-ir-return-storage-render
                structural-session
                type-segment-bases
                (& (deref boxed))))])
        (if cold?
          " cold"
          "")
        "\n")]))

(define (compiler-ir-extern-seq-render-into
  [structural-session : cis.InternStructuralSessionHandle]
  [type-segment-bases : i64]
  [buf : text_buf.TextBuf]
  [externs : (& CompilerIrExternSeq)])
  (:cold) : text_buf.TextBuf
  (let
    [out : text_buf.TextBuf buf]
    (for [index (iterator.range 0 externs.len)]
      (set!
        out
        (text_buf.append
          out
          (compiler-ir-extern-render
            structural-session
            type-segment-bases
            (compiler-ir-extern-seq-borrow externs index)))))
    out))

(define (compiler-ir-program-render
  [structural-session : cis.InternStructuralSessionHandle]
  [type-segment-bases : i64]
  [program : (& CompilerIrProgram)])
  (:cold) : String
  (match program
    [(Program globals functions externs _authority)
      (let
        [globals-buf : text_buf.TextBuf
          (compiler-ir-global-seq-render-into
            structural-session
            type-segment-bases
            (text_buf.append (text_buf.empty) "typelisp-ir v1\n")
            globals)]
        [globals-sep-buf : text_buf.TextBuf
          (if (= (compiler-ir-global-seq-count globals) 0)
            globals-buf
            (text_buf.append globals-buf "\n"))]
        [externs-buf : text_buf.TextBuf
          (compiler-ir-extern-seq-render-into
            structural-session
            type-segment-bases
            globals-sep-buf
            externs)]
        [externs-sep-buf : text_buf.TextBuf
          (if (= (compiler-ir-extern-seq-count externs) 0)
            externs-buf
            (text_buf.append externs-buf "\n"))]
        (text_buf.render
          (compiler-ir-function-seq-render-into
            structural-session
            type-segment-bases
            externs-sep-buf
            functions)))]))

;; Where a write lands.
(defenum CompilerIrMemLoc
  ;; The cell of the named global, and nothing else.
  (Cell i64)
  ;; The storage a pointer names. A cell only if the program took its address.
  (Pointer))

;; What one instruction, or one callee, does to memory. This is the only list of
;; instructions that write: a pass that moves or keeps a read asks here, and adds
;; only what it knows about the location or the callee.
(defenum CompilerIrMemAccess
  ;; Neither reads nor writes, and the next instruction runs. `AddrOf` is one: it
  ;; writes nothing, but it ends what its object held, so a pass that moves a read
  ;; of an object down has to stop at it.
  (None)
  (Read)
  (Write CompilerIrMemLoc)
  ;; Runs code that is not here, which may read and write anything. Who knows the
  ;; callee can say more.
  (Call)
  ;; No access of this thread moves over it, as it may order what other threads see.
  ;; `cpuid` serializes; a system call may also read and write.
  (Barrier)
  ;; Control may leave for good: a check, a jump, a return, a call that never comes
  ;; back. No later instruction of this activation sees a write, but what runs
  ;; instead may read all that was written before.
  (Exit))

;; Runtime call semantics are keyed by the source-symbol identities installed
;; alongside the active interner. Generated or hygienic symbols with identical
;; display text are ordinary unknown calls.
(define (compiler-ir-runtime-memory-read-id? [name : i64]) : bool
  (and
    (>= name 0)
    (or
      (= name cbi.compiler-builtin-id-tl-region-mark)
      (= name cbi.compiler-builtin-id-tl-stdin-eof-label))))

(define (compiler-ir-runtime-memory-write-id? [name : i64]) : bool
  (and
    (>= name 0)
    (or
      (compiler-ir-symbol-eq? name cbi.compiler-builtin-id-tl-alloc)
      (= name cbi.compiler-builtin-id-tl-alloc-aligned)
      (= name cbi.compiler-builtin-id-tl-int-to-string)
      (= name cbi.compiler-builtin-id-tl-substring)
      (= name cbi.compiler-builtin-id-tl-string-concat)
      (= name cbi.compiler-builtin-id-tl-string-concat3)
      (= name cbi.compiler-builtin-id-tl-string-concat4)
      (= name cbi.compiler-builtin-id-tl-string-concat5)
      (= name cbi.compiler-builtin-id-tl-region-reset)
      (= name cbi.compiler-builtin-id-tl-array-zero)
      (= name cbi.compiler-builtin-id-tl-mem-fill8)
      (= name cbi.compiler-builtin-id-tl-flush-stdout-label))))

(define (compiler-ir-runtime-control-flow-id? [name : i64]) : bool
  (and
    (>= name 0)
    (or
      (= name cbi.compiler-builtin-id-tl-abort-label)
      (= name cbi.compiler-builtin-id-tl-oob-abort)
      (= name cbi.compiler-builtin-id-tl-div-abort)
      (= name cbi.compiler-builtin-id-tl-shift-abort))))

;; What the runtime helper `name` does; `Call` for any other callee.
(define (compiler-ir-runtime-mem-access [name : i64]) : CompilerIrMemAccess
  (cond
    [(compiler-ir-runtime-memory-read-id? name) Read]
    [(compiler-ir-runtime-memory-write-id? name) (Write (Pointer))]
    [(compiler-ir-runtime-control-flow-id? name) Exit]
    [else Call]))

;; A tail call is a call: the callee's writes are this function's to its callers. A
;; question about the rest of this activation has to leave it out itself, because
;; nothing follows it here.
(define (compiler-ir-instr-mem-access [instr : (& CompilerIrInstr)]) : CompilerIrMemAccess
  (match instr
    [(or (Mov _ _ _) (AddrOf _ _ _ _) (Lend _ _ _) (Gep _ _ _ _) (Cast _ _ _ _)
         (Bitcast _ _ _ _) (BinOp _ _ _ _ _) (UnOp _ _ _ _) (Phi _ _ _)
         (LaneId _ _ _) (Splat _ _ _ _) (VectorBinOp _) (VectorUnOp _)
         (VectorPrefix _) (VectorReduce _ _ _ _ _) (VectorCompare _)
         (MaskBinOp _ _ _ _ _) (MaskNot _ _ _) (MaskReduce _ _ _ _) (Select _)
         (FloatMulAdd _) (TailMask _ _ _ _) (VectorConvert _) (Pack _ _ _)
         (Word _ _ _ _))
      None]
    [(or (Load _ _ _) (VectorLoad _ _ _ _ _) (PredicatedLoad _) (GatherLoad _)
         (EntryArgc _) (EntryArgv _) (EntryEnvp _))
      Read]
    [(Store name _ _) (Write (Cell name))]
    [(or (StoreOwned _ _ _) (StorePtr _ _ _) (CopyBytes _ _ _) (VectorStore _)
         (PredicatedStore _))
      (Write (Pointer))]
    [(or (Call _ name _ _) (TailCall name _ _))
      (if (or
        (compiler-ir-runtime-control-flow-id? name)
        (compiler-ir-instr-never-returns? instr))
        Exit
        Call)]
    [(or (CallIndirect _) (CallIndirectC _))
      (if (compiler-ir-instr-never-returns? instr)
        Exit
        Call)]
    [(or (CpuId _ _ _ _) (Xgetbv _ _) (Syscall _ _)) Barrier]
    [(or (CallCAbiStoreResult _) (CallIndirectCAbiStoreResult _) (SpmdCall _)
         (TailCallIndirect _ _ _))
      Call]
    ;; A shuffle by a selector checks it first.
    [(or (VectorShuffle _) (BoundsCheck _ _ _) (Jump _) (Branch _ _ _)
         (TotalEnumBranch _ _ _) (Return _) (Switch _ _ _ _ _)
         (TotalEnumSwitch _ _ _ _ _))
      Exit]))

;; Whether memory may differ after `instr` for the rest of this activation, by its own
;; write or by what it lets this thread see.
(define (compiler-ir-instr-may-write? [instr : (& CompilerIrInstr)]) : bool
  (match (compiler-ir-instr-mem-access instr)
    [(or (Write _) (Call) (Barrier)) true]
    [(or (None) (Read) (Exit)) false]))

;; Safe-language faults an instruction can raise. A pass that deletes, skips,
;; duplicates, reorders or runs an instruction once has to preserve them. This
;; is orthogonal to `CompilerIrMemAccess`: a division touches no memory but can fault.
;; Running out of stack is not a preserved fault, so `AddrOf` is `None` and an
;; unused object may be deleted. Both matches below are exhaustive on purpose: a
;; new instruction or operator does not compile until it has a fault row.
(defenum CompilerIrFault
  ;; Cannot fault.
  (None)
  ;; Faults for some operand values: a zero or MIN / -1 divisor, or a shift
  ;; count outside the shifted width. A pass may prove particular operands safe.
  (Operands)
  ;; A checked failure site, which faults exactly when its check fails.
  (Check)
  ;; May fault, or not return, inside a callee.
  (Call))

(define (compiler-ir-binop-fault [op : (& CompilerIrBinOp)]) : CompilerIrFault
  (match op
    [(or (Add) (Sub) (Mul) (Eq) (Ne) (Lt) (Le) (Gt) (Ge) (BitTestEq) (BitTestNe)
         (And) (Or) (BitAnd) (BitOr) (BitXor) (Rotr))
      None]
    ;; SafeDiv and SafeMod tell the backend that the check is redundant where
    ;; the instruction stands. To every pass they are divisions that can fault.
    [(or (Div) (Mod) (SafeDiv) (SafeMod) (ShlI8) (ShlI16) (ShlI32) (ShlI64)
         (ShlU8) (ShlU16) (ShlU32) (ShlU64) (ShlOther) (ShrI8) (ShrI16) (ShrI32)
         (ShrI64) (ShrU8) (ShrU16) (ShrU32) (ShrU64) (ShrOther))
      Operands]))

;; Whether some operands make OP fault. This is the operator-level answer every
;; pass shares; a pass that proves the operands safe may still admit it.
(define (compiler-ir-binop-may-fault? [op : (& CompilerIrBinOp)]) : bool
  (match (compiler-ir-binop-fault op)
    [(None) false]
    [_ true]))

;; A literal divisor whose low bits, at the width of TY, are neither 0 nor -1:
;; no dividend makes the division fault. The width matters, `x / 256 : u8`
;; divides by zero.
(define (compiler-ir-literal-divisor-safe?
  [rhs : (& CompilerIrValue)]
  [ty : CompilerIrType]) : bool
  (match rhs
    [(I64 divisor)
      (let
        [width : i64 (ir-type-int-width ty)]
        (and
          (> width 0)
          (let
            [low : u64 (shl (cast divisor : u64) (- 64 width))]
            (and
              (!= low (cast 0 : u64))
              (!= low (shl (cast (- 0 1) : u64) (- 64 width)))))))]
    [_ false]))

;; Whether `x OP rhs : ty` can fault for some x. Only the instruction itself
;; answers, so the answer holds wherever the instruction stands: every pass that
;; moves, drops or repeats an operator asks this one question. A guard or a
;; value range that makes a division safe is not visible here on purpose.
(define (compiler-ir-binop-operands-may-fault?
  [op : (& CompilerIrBinOp)]
  [rhs : (& CompilerIrValue)]
  [ty : CompilerIrType]) : bool
  (and
    (compiler-ir-binop-may-fault? op)
    (not
      (match op
        [(or (Div) (Mod) (SafeDiv) (SafeMod))
          (compiler-ir-literal-divisor-safe? rhs ty)]
        [_ false]))))

(define (compiler-ir-instr-fault [instr : (& CompilerIrInstr)]) : CompilerIrFault
  (match instr
    [(BinOp _ op _ rhs ty)
      (if (compiler-ir-binop-operands-may-fault? (& op) (& rhs) ty)
        Operands
        None)]
    [(VectorBinOp payload-box)
      (compiler-ir-binop-fault (& (deref payload-box).op))]
    ;; Selector validation takes the out-of-bounds abort path.
    [(or (VectorShuffle _) (BoundsCheck _ _ _)) Check]
    [(or (Syscall _ _) (Call _ _ _ _) (CallIndirect _) (CallIndirectC _)
         (CallCAbiStoreResult _) (CallIndirectCAbiStoreResult _) (SpmdCall _)
         (TailCall _ _ _) (TailCallIndirect _ _ _))
      Call]
    ;; Safe code reaches a memory access only through its explicit checks.
    [(or (Mov _ _ _) (AddrOf _ _ _ _) (Lend _ _ _) (Gep _ _ _ _) (Cast _ _ _ _)
         (Bitcast _ _ _ _) (UnOp _ _ _ _) (Phi _ _ _) (LaneId _ _ _)
         (Splat _ _ _ _) (VectorUnOp _) (VectorPrefix _)
         (VectorReduce _ _ _ _ _) (VectorCompare _) (MaskBinOp _ _ _ _ _)
         (MaskNot _ _ _) (MaskReduce _ _ _ _) (Select _) (FloatMulAdd _)
         (TailMask _ _ _ _) (VectorConvert _) (Load _ _ _) (StoreOwned _ _ _)
         (VectorLoad _ _ _ _ _) (PredicatedLoad _) (GatherLoad _) (EntryArgc _)
         (EntryArgv _) (EntryEnvp _) (CpuId _ _ _ _) (Xgetbv _ _)
         (StorePtr _ _ _) (CopyBytes _ _ _) (Store _ _ _) (VectorStore _)
         (PredicatedStore _) (Jump _) (Branch _ _ _) (TotalEnumBranch _ _ _)
         (Return _) (Pack _ _ _) (Word _ _ _ _) (Switch _ _ _ _ _)
         (TotalEnumSwitch _ _ _ _ _))
      None]))

;; Source provenance side table for the lowered IR. Kept OUTSIDE
;; `CompilerIrProgram` so the optimizer and liveness data model stay unchanged.
;; It maps an IR function's name (including generated global-init functions) to
;; the source path id and `AstSourceSpan` of the source construct that produced
;; it, so backend diagnostics can report a real line/column instead of falling
;; back to `path:1:1`.
;;
;; The table is a deterministic dense sequence keyed by function symbol ID;
;; rendering is reserved for diagnostics. Entries are appended in lowering order
;; and lookup scans newest-to-oldest.
(defstruct CompilerDebugPathRemap
  (from String)
  (to String))

;; The first equals sign is the separator so the replacement may contain '='.
(define (compiler-debug-path-remap-parse [spec : (& str)]) : CompilerDebugPathRemap
  (let
    [length : i64 (string.string-length spec)]
    [index : i64 0]
    (while (and (< index length) (not (= (string.string-ref spec index) '=')))
      (+= index 1))
    (if (or (= index 0) (>= index length))
      (CompilerDebugPathRemap "" "")
      (CompilerDebugPathRemap
        (string.substring spec 0 index)
        (string.substring spec (+ index 1) (- length (+ index 1)))))))

(define (compiler-debug-path-remap-matches?
  [remap : (& CompilerDebugPathRemap)]
  [path : (& str)]) : bool
  (and
    (> (string.string-length (& remap.from)) 0)
    (string.is-string-prefix-at path (& remap.from) 0)))

(define (compiler-debug-path-remap
  [remap : (& CompilerDebugPathRemap)]
  [path : String])
  (:cold) : String
  (if (compiler-debug-path-remap-matches? remap (& path))
    (let
      [from-length (string.string-length (& remap.from))]
      (str_cat.str-cat
        (string.copy (& remap.to))
        (string.substring
          (& path)
          from-length
          (- (string.string-length (& path)) from-length))
        ""))
    path))

(defstruct CompilerSourceLocation
  (path-id i64)
  (span ast.AstSourceSpan))

;; The site of an SPMD lane-selector check. It names no file, so the abort is a
;; bare one: a vector shuffle has no selector to report, and every backend mode
;; prints the same text.
(define (compiler-source-location-lane-selector) : CompilerSourceLocation
  (CompilerSourceLocation 0 (ast.ast-source-span 0 0 0 0)))

;; The site `--verify-ir` gives a trap in a body that came from a `.tli`: the
;; interface stores no positions, so the abort is a bare one. This is a gap, not
;; a rule: a position in the interface would replace it.
(define (compiler-source-location-imported) : CompilerSourceLocation
  (CompilerSourceLocation 0 (ast.ast-source-span 0 0 0 0)))

(defenum CompilerMaybeSourceLocation
  (No)
  (Some CompilerSourceLocation))

;; A function's span: its symbol, the source path id and the span. Entries are
;; plain inline records, so a slot costs exactly its fields.
(defstruct CompilerSourceSpansEntry
  (name CompilerIrSymbolId)
  (path-id i64)
  (span ast.AstSourceSpan))

(defstruct CompilerSourceSpansEntryList
  (slots (__tl_dyn-array CompilerSourceSpansEntry))
  (len i64))

;; Instruction spans are keyed by typed function symbols instead of rendered
;; strings: a value entry is (function symbol id, function-local destination
;; var id), and a store entry is (function symbol id, function-local stored
;; name id). Bounds success labels are likewise function-local. The wrapper
;; keeps the function identity out of the raw structural/sentinel lane while
;; preserving the three-word enum layout. Building and comparing these keys
;; costs a couple of integer moves where the string keys cost an int->string,
;; three appends, an allocation, and byte-wise equality per probed entry.
;; Refs #5142 and #5139.
(defenum CompilerSourceSpansInstrKey
  (Value CompilerIrSymbolId i64)
  (Store CompilerIrSymbolId i64)
  ;; Bounds checks have no destination value; their fresh success label is
  ;; unique within the function and remains stable through optimization.
  (Bounds CompilerIrSymbolId i64))

(define (compiler-source-spans-instr-key-size) : i64
  (comptime (size-of (type CompilerSourceSpansInstrKey))))

;; An instruction's span. The key is stored flat -- its function, its value,
;; name or label id, and its variant as `kind` -- so the record's 48 bytes of
;; fields fill a 48-byte slot instead of a 24-byte tagged key plus the rest.
;;
;; An entry of kind `earlier` belongs to a widened bounds check, one that
;; bounds_dom moved ahead of checks that ran before it. `id` is that check's
;; success label, the location is the earlier check's, and `offset` is the
;; earlier check's index minus the widened check's, modulo 2^64. A check's
;; entries stand in program order: together they are its record, which the
;; abort stub reruns to name the first access that fails.
(defstruct CompilerSourceSpansInstrEntry
  (function CompilerIrSymbolId)
  (id i64)
  (path-id i64)
  (span ast.AstSourceSpan)
  (kind i16)
  (unsigned-index? bool)
  (offset i32))

;; `kind` values of the key variants.
(define (compiler-source-spans-instr-kind-value) : i16
  (cast 0 : i16))

(define (compiler-source-spans-instr-kind-store) : i16
  (cast 1 : i16))

(define (compiler-source-spans-instr-kind-bounds) : i16
  (cast 2 : i16))

(define (compiler-source-spans-instr-kind-earlier) : i16
  (cast 3 : i16))

(define (compiler-source-spans-instr-entry
  [key : CompilerSourceSpansInstrKey]
  [path-id : i64]
  [span : ast.AstSourceSpan]
  [unsigned-index? : bool]) : CompilerSourceSpansInstrEntry
  (match key
    [(Value function id)
      (CompilerSourceSpansInstrEntry
        function
        id
        path-id
        span
        (compiler-source-spans-instr-kind-value)
        false
        (cast 0 : i32))]
    [(Store function id)
      (CompilerSourceSpansInstrEntry
        function
        id
        path-id
        span
        (compiler-source-spans-instr-kind-store)
        false
        (cast 0 : i32))]
    [(Bounds function id)
      (CompilerSourceSpansInstrEntry
        function
        id
        path-id
        span
        (compiler-source-spans-instr-kind-bounds)
        unsigned-index?
        (cast 0 : i32))]))

(defenum CompilerInstrSite
  (No)
  (Some CompilerSourceLocation)
  (UnsignedIndex CompilerSourceLocation))

(define (compiler-instr-site-unsigned? [site : (& CompilerInstrSite)]) : bool
  (match site
    [(UnsignedIndex _) true]
    [_ false]))

(defstruct CompilerSourceSpansInstrEntryList
  (slots (__tl_dyn-array CompilerSourceSpansInstrEntry))
  (len i64)
  (index (__tl_dyn-array i64))
  (debug? bool))

;; Source SPMD identities are independent of instruction numbering and survive
;; optimization, register remapping and backend specialization unchanged.
(defstruct CompilerSpmdSiteId
  (function CompilerIrSymbolId)
  (ordinal i64))

(defenum CompilerSpmdForm
  (Foreach)
  (Reduce)
  (Scan)
  (Compact)
  (Broadcast)
  (Shuffle))

(defenum CompilerSpmdBackend
  (Scalar)
  (Sse2)
  (Avx2)
  (Avx512))

(defenum CompilerSpmdRoute
  (NativeGangs)
  (CompilerFallback)
  (SpecifiedScalar)
  (ScalarBackend)
  (Inactive)
  (Rejected))

;; Codes describe the first structural condition at the selected route. They
;; are facts; warning severity and rendered text belong to consumers.
(defenum CompilerSpmdReason
  (DirectMap)
  (MaskedMap)
  (ContiguousReduction)
  (FusedReduction)
  (ContiguousScan)
  (ScalarBackendSelected)
  (OrderedCompact)
  (ExplicitAtomic)
  (ScalarCrossLane)
  (MapShape)
  (DependentStores)
  (MixedLaneShape)
  (ReductionValueShape)
  (ScanInputShape)
  (ScanOutputShape)
  (LaneType)
  (Operator)
  (NumericPolicy)
  (VaryingWhile)
  (VaryingIf)
  (VaryingEnumMatch)
  (VaryingMatch)
  (ShuffleShape)
  (UnsupportedShift)
  (UnsupportedMap)
  (ForeachActive)
  (PrivateHelper)
  (HelperSize)
  (NotLowered)
  (UnsupportedSource))

;; POD snapshots use the same canonical path IDs and spans as instruction
;; locations. No AST node, provenance composite, or frontend arena is retained.
(defstruct CompilerSpmdMacroFrame
  (name-id i64))

(defstruct CompilerSpmdDecision
  (site CompilerSpmdSiteId)
  (parent-ordinal i64)
  (form CompilerSpmdForm)
  (backend CompilerSpmdBackend)
  (lanes i64)
  (route CompilerSpmdRoute)
  (reason CompilerSpmdReason)
  (primary CompilerSourceLocation)
  (actionable CompilerSourceLocation)
  (frame-start i64)
  (frame-count i64))

(define compiler-spmd-max-macro-frames : i64
  8)

(defstruct CompilerSpmdDecisionList
  (slots (__tl_dyn-array CompilerSpmdDecision))
  (len i64))

(define (compiler-spmd-decision-list-empty) : CompilerSpmdDecisionList
  (CompilerSpmdDecisionList (__tl_make-array CompilerSpmdDecision 0) 0))

(define (clone-ast-source-span [span : (& ast.AstSourceSpan)]) : ast.AstSourceSpan
  (ast.AstSourceSpan span.start-line span.start-col span.end-line span.end-col))

(define (clone-compiler-source-location [loc : (& CompilerSourceLocation)]) : CompilerSourceLocation
  (CompilerSourceLocation loc.path-id (clone-ast-source-span (& loc.span))))

(define (clone-compiler-spmd-decision [item : (& CompilerSpmdDecision)]) : CompilerSpmdDecision
  (CompilerSpmdDecision
    (CompilerSpmdSiteId
      (CompilerIrSymbolId item.site.function.value)
      item.site.ordinal)
    item.parent-ordinal
    (match item.form
      [(Foreach) (Foreach)]
      [(Reduce) (Reduce)]
      [(Scan) (Scan)]
      [(Compact) (Compact)]
      [(Broadcast) (Broadcast)]
      [(Shuffle) (Shuffle)])
    (match item.backend
      [(Scalar) (Scalar)]
      [(Sse2) (Sse2)]
      [(Avx2) (Avx2)]
      [(Avx512) (Avx512)])
    item.lanes
    (match item.route
      [(NativeGangs) (NativeGangs)]
      [(CompilerFallback) (CompilerFallback)]
      [(SpecifiedScalar) (SpecifiedScalar)]
      [(ScalarBackend) (ScalarBackend)]
      [(Inactive) (Inactive)]
      [(Rejected) (Rejected)])
    (match item.reason
      [(DirectMap) (DirectMap)]
      [(MaskedMap) (MaskedMap)]
      [(ContiguousReduction) (ContiguousReduction)]
      [(FusedReduction) (FusedReduction)]
      [(ContiguousScan) (ContiguousScan)]
      [(ScalarBackendSelected) (ScalarBackendSelected)]
      [(OrderedCompact) (OrderedCompact)]
      [(ExplicitAtomic) (ExplicitAtomic)]
      [(ScalarCrossLane) (ScalarCrossLane)]
      [(MapShape) (MapShape)]
      [(DependentStores) (DependentStores)]
      [(MixedLaneShape) (MixedLaneShape)]
      [(ReductionValueShape) (ReductionValueShape)]
      [(ScanInputShape) (ScanInputShape)]
      [(ScanOutputShape) (ScanOutputShape)]
      [(LaneType) (LaneType)]
      [(Operator) (Operator)]
      [(NumericPolicy) (NumericPolicy)]
      [(VaryingWhile) (VaryingWhile)]
      [(VaryingIf) (VaryingIf)]
      [(VaryingEnumMatch) (VaryingEnumMatch)]
      [(VaryingMatch) (VaryingMatch)]
      [(ShuffleShape) (ShuffleShape)]
      [(UnsupportedShift) (UnsupportedShift)]
      [(UnsupportedMap) (UnsupportedMap)]
      [(ForeachActive) (ForeachActive)]
      [(PrivateHelper) (PrivateHelper)]
      [(HelperSize) (HelperSize)]
      [(NotLowered) (NotLowered)]
      [(UnsupportedSource) (UnsupportedSource)])
    (clone-compiler-source-location (& item.primary))
    (clone-compiler-source-location (& item.actionable))
    item.frame-start
    item.frame-count))

(define (clone-compiler-spmd-macro-frame [item : (& CompilerSpmdMacroFrame)]) : CompilerSpmdMacroFrame
  (CompilerSpmdMacroFrame item.name-id))

(define (compiler-spmd-decision-list-append!
  [items : (&mut items CompilerSpmdDecisionList)]
  [item : CompilerSpmdDecision]) : unit
  (let
    [len : i64 items.len]
    (when
      (>= len (array-length items.slots))
      (let
        [grown : (__tl_dyn-array CompilerSpmdDecision)
          (__tl_make-array
            CompilerSpmdDecision
            (compiler-source-spans-entry-list-capacity-for (+ len 1)))]
        (for [index (iterator.range 0 len)]
          (set!
            (array-ref grown index)
            (clone-compiler-spmd-decision (& (array-ref items.slots index)))))
        (set! items.slots grown)))
    (set! (array-ref items.slots len) item)
    (set! items.len (+ len 1))))

(define (compiler-spmd-decision-list-escape
  [items : (& items CompilerSpmdDecisionList)]) : CompilerSpmdDecisionList
  (let
    [copy : (__tl_dyn-array CompilerSpmdDecision)
      (__tl_make-array CompilerSpmdDecision items.len)]
    (for [index (iterator.range 0 items.len)]
      (set!
        (array-ref copy index)
        (clone-compiler-spmd-decision (& (array-ref items.slots index)))))
    (CompilerSpmdDecisionList copy items.len)))

(defstruct CompilerSpmdMacroFrameList
  (slots (__tl_dyn-array CompilerSpmdMacroFrame))
  (len i64))

(define (compiler-spmd-macro-frame-list-empty) : CompilerSpmdMacroFrameList
  (CompilerSpmdMacroFrameList (__tl_make-array CompilerSpmdMacroFrame 0) 0))

(define (compiler-spmd-macro-frame-list-append!
  [items : (&mut items CompilerSpmdMacroFrameList)]
  [item : CompilerSpmdMacroFrame]) : unit
  (let
    [len : i64 items.len]
    (when
      (>= len (array-length items.slots))
      (let
        [grown : (__tl_dyn-array CompilerSpmdMacroFrame)
          (__tl_make-array
            CompilerSpmdMacroFrame
            (compiler-source-spans-entry-list-capacity-for (+ len 1)))]
        (for [index (iterator.range 0 len)]
          (set!
            (array-ref grown index)
            (clone-compiler-spmd-macro-frame (& (array-ref items.slots index)))))
        (set! items.slots grown)))
    (set! (array-ref items.slots len) item)
    (set! items.len (+ len 1))))

(define (compiler-spmd-macro-frame-list-escape
  [items : (& items CompilerSpmdMacroFrameList)]) : CompilerSpmdMacroFrameList
  (let
    [copy : (__tl_dyn-array CompilerSpmdMacroFrame)
      (__tl_make-array CompilerSpmdMacroFrame items.len)]
    (for [index (iterator.range 0 items.len)]
      (set!
        (array-ref copy index)
        (clone-compiler-spmd-macro-frame (& (array-ref items.slots index)))))
    (CompilerSpmdMacroFrameList copy items.len)))

(defstruct CompilerSpmdDecisions
  (decisions CompilerSpmdDecisionList)
  (frames CompilerSpmdMacroFrameList))

(define (compiler-spmd-decisions-empty) : CompilerSpmdDecisions
  (CompilerSpmdDecisions
    (compiler-spmd-decision-list-empty)
    (compiler-spmd-macro-frame-list-empty)))

(define (compiler-spmd-decisions-escape
  [facts : (& facts CompilerSpmdDecisions)]) : CompilerSpmdDecisions
  (CompilerSpmdDecisions
    (compiler-spmd-decision-list-escape (& facts.decisions))
    (compiler-spmd-macro-frame-list-escape (& facts.frames))))

(define (compiler-source-spans-spmd [spans : (& spans CompilerSourceSpans)]) : (&
    spans
    CompilerSpmdDecisions)
  (match spans
    [(Spans _ _ _ facts) facts]))

(define (compiler-source-spans-set-spmd
  [spans : CompilerSourceSpans]
  [facts : CompilerSpmdDecisions]) : CompilerSourceSpans
  (match spans
    [(Spans entries instructions count _)
      (Spans entries instructions count facts)]))

(defenum CompilerSourceSpans
  (Spans
    CompilerSourceSpansEntryList
    CompilerSourceSpansInstrEntryList
    i64
    CompilerSpmdDecisions))

(defenum CompilerMaybeSourceSpan
  (No)
  (Some ast.AstSourceSpan))

(define (compiler-maybe-source-location-span
  [location : CompilerMaybeSourceLocation]) : CompilerMaybeSourceSpan
  (match location
    [(No) (No)]
    [(Some found) (Some found.span)]))

(define (compiler-source-spans-entry-list-empty) : CompilerSourceSpansEntryList
  (CompilerSourceSpansEntryList (__tl_make-array CompilerSourceSpansEntry 0) 0))

(define (compiler-source-spans-instr-entry-list-from-slots
  [slots : (__tl_dyn-array CompilerSourceSpansInstrEntry)]
  [len : i64]
  [debug? : bool]) : CompilerSourceSpansInstrEntryList
  (CompilerSourceSpansInstrEntryList slots len (__tl_make-array i64 0) debug?))

(define (compiler-source-spans-instr-entry-list-empty [debug? : bool]) : CompilerSourceSpansInstrEntryList
  (compiler-source-spans-instr-entry-list-from-slots
    (__tl_make-array CompilerSourceSpansInstrEntry 0)
    0
    debug?))

(define (compiler-source-spans-empty-with-debug [debug? : bool]) : CompilerSourceSpans
  (Spans
    (compiler-source-spans-entry-list-empty)
    (compiler-source-spans-instr-entry-list-empty debug?)
    0
    (compiler-spmd-decisions-empty)))

(define (compiler-source-spans-empty) : CompilerSourceSpans
  (compiler-source-spans-empty-with-debug false))

;; Instruction-span policy is captured at lowering and follows the job's spans
;; through optimizer remaps. An empty or cleared table still has that policy.
(define (compiler-source-spans-debug? [spans : (& CompilerSourceSpans)]) : bool
  (match spans
    [(Spans _ instructions _ _) instructions.debug?]))

(define (compiler-source-spans-entry-list-count
  [entries : (& entries CompilerSourceSpansEntryList)]) : i64
  entries.len)

(define (compiler-source-spans-entry-list-copy-array-range!
  [dst : (&mut dst (__tl_dyn-array CompilerSourceSpansEntry))]
  [src : (& src (__tl_dyn-array CompilerSourceSpansEntry))]
  [index : i64]
  [count : i64]) : unit
  (for [i (iterator.range index count)]
    (set! (array-ref dst i) (array-ref src i))))

(define (compiler-source-spans-entry-list-capacity-for [count : i64]) : i64
  (let
    [min-cap : i64
      (if (< count 4)
        4
        count)]
    [cap : i64 4]
    (while (< cap min-cap)
      (set! cap (* cap 2)))
    cap))

(define (compiler-source-spans-entry-list-append
  [entries : CompilerSourceSpansEntryList]
  [entry : CompilerSourceSpansEntry]) : CompilerSourceSpansEntryList
  (let
    [slots : (__tl_dyn-array CompilerSourceSpansEntry) entries.slots]
    [len : i64 entries.len]
    [cap : i64 (array-length slots)]
    (if (< len cap)
      (begin
        (set! (array-ref slots len) entry)
        (CompilerSourceSpansEntryList slots (+ len 1)))
      (let
        [new-cap : i64
          (compiler-source-spans-entry-list-capacity-for (+ len 1))]
        [bigger : (__tl_dyn-array CompilerSourceSpansEntry)
          (__tl_make-array CompilerSourceSpansEntry new-cap)]
        (compiler-source-spans-entry-list-copy-array-range!
          (&mut bigger)
          (& slots)
          0
          len)
        (set! (array-ref bigger len) entry)
        (CompilerSourceSpansEntryList bigger (+ len 1))))))

(define (compiler-source-spans-instr-entry-list-copy-array-range!
  [dst : (&mut dst (__tl_dyn-array CompilerSourceSpansInstrEntry))]
  [src : (& src (__tl_dyn-array CompilerSourceSpansInstrEntry))]
  [index : i64]
  [count : i64]) : unit
  (for [i (iterator.range index count)]
    (set! (array-ref dst i) (array-ref src i))))

;; Bucket heads and links store slot + 1, leaving zero as the end marker.
;; Index word zero records the prefix installed in the shared backing array.
;; Small, local tables use the dense list alone.
;; Speculative inliner snapshots can still read a shorter prefix. Before an
;; append replaces a discarded suffix, unlink it in reverse insertion order.
(define (compiler-source-spans-instr-bucket
  [function : i64]
  [id : i64]
  [kind : i16]
  [next-base : i64]) : i64
  (let
    [mixed : u64 (+ (cast function : u64) (* 1000003 (cast id : u64)))]
    [mixed : u64 (+ (* 16777619 mixed) (cast kind : u64))]
    (+ 1 (bit-and (cast (bit-xor mixed (shr mixed 23)) : i64) (- next-base 2)))))

(define (compiler-source-spans-instr-index-link!
  [index : (&mut (__tl_dyn-array i64))]
  [entry : (& CompilerSourceSpansInstrEntry)]
  [next-base : i64]
  [slot : i64]) : unit
  (let
    [bucket : i64
      (compiler-source-spans-instr-bucket
        entry.function.value
        entry.id
        entry.kind
        next-base)]
    (set! (array-ref index (+ next-base slot)) (array-ref index bucket))
    (set! (array-ref index bucket) (+ slot 1))))

(define (compiler-source-spans-instr-entry-list-index
  [entries : CompilerSourceSpansInstrEntryList]) : CompilerSourceSpansInstrEntryList
  (let
    [cap : i64 (array-length entries.slots)]
    (if (or (< entries.len 32) (> (array-length entries.index) 0))
      entries
      (let
        [len : i64 entries.len]
        [slots : (__tl_dyn-array CompilerSourceSpansInstrEntry) entries.slots]
        [next-base : i64
          (+ 1 (* 2 (compiler-source-spans-entry-list-capacity-for cap)))]
        [index : (__tl_dyn-array i64) (__tl_make-array i64 (+ next-base cap))]
        (for [slot (iterator.range 0 len)]
          (compiler-source-spans-instr-index-link!
            (&mut index)
            (& (array-ref slots slot))
            next-base
            slot))
        (set! (array-ref index 0) len)
        (CompilerSourceSpansInstrEntryList slots len index entries.debug?)))))

(define (compiler-source-spans-index-instrs [spans : CompilerSourceSpans]) : CompilerSourceSpans
  (match spans
    [(Spans entries instructions count facts)
      (Spans
        entries
        (compiler-source-spans-instr-entry-list-index instructions)
        count
        facts)]))

(define (compiler-source-spans-instr-entry-list-append
  [entries : CompilerSourceSpansInstrEntryList]
  [entry : CompilerSourceSpansInstrEntry]) : CompilerSourceSpansInstrEntryList
  (let
    [slots : (__tl_dyn-array CompilerSourceSpansInstrEntry) entries.slots]
    [len : i64 entries.len]
    [cap : i64 (array-length slots)]
    [index : (__tl_dyn-array i64) entries.index]
    [indexed? : bool (> (array-length index) 0)]
    (if (< len cap)
      (begin
        (when
          indexed?
          (let
            [installed : i64 (array-ref index 0)]
            [next-base : i64 (- (array-length index) cap)]
            (while (> installed len)
              (-= installed 1)
              (let
                [old : (& slots CompilerSourceSpansInstrEntry)
                  (& (array-ref slots installed))]
                [bucket : i64
                  (compiler-source-spans-instr-bucket
                    old.function.value
                    old.id
                    old.kind
                    next-base)]
                (set!
                  (array-ref index bucket)
                  (array-ref index (+ next-base installed)))))
            (compiler-source-spans-instr-index-link!
              (&mut index)
              (& entry)
              next-base
              len)
            (set! (array-ref index 0) (+ len 1))))
        (set! (array-ref slots len) entry)
        (CompilerSourceSpansInstrEntryList slots (+ len 1) index entries.debug?))
      (let
        [new-cap : i64
          (compiler-source-spans-entry-list-capacity-for (+ len 1))]
        [bigger : (__tl_dyn-array CompilerSourceSpansInstrEntry)
          (__tl_make-array CompilerSourceSpansInstrEntry new-cap)]
        (compiler-source-spans-instr-entry-list-copy-array-range!
          (&mut bigger)
          (& slots)
          0
          len)
        (set! (array-ref bigger len) entry)
        (let
          [grown : CompilerSourceSpansInstrEntryList
            (compiler-source-spans-instr-entry-list-from-slots
              bigger
              (+ len 1)
              entries.debug?)]
          (if indexed?
            (compiler-source-spans-instr-entry-list-index grown)
            grown))))))

;; --- spans escape -----------------------------------------------------------
;;
;; Copy a spans table into whichever arena is current at the call so it can
;; outlive the arena that produced it. Both entry kinds are flat inline
;; records over POD fields -- an interned symbol id or instruction key, a path
;; id, and the four i32 line/column words of `AstSourceSpan` -- in the default
;; inline layout, so duplicating the two slot arrays leaves no pointer
;; back into the source arena. Only the live prefix is copied: an escaped table
;; is handed to consumers that clear or rebuild the instruction side, never to
;; one that appends onto the retained spare capacity.
(define (compiler-source-spans-entry-list-escape
  [entries : (& entries CompilerSourceSpansEntryList)]) : CompilerSourceSpansEntryList
  (let
    [copy : (__tl_dyn-array CompilerSourceSpansEntry)
      (__tl_make-array CompilerSourceSpansEntry entries.len)]
    (compiler-source-spans-entry-list-copy-array-range!
      (&mut copy)
      (& entries.slots)
      0
      entries.len)
    (CompilerSourceSpansEntryList copy entries.len)))

(define (compiler-source-spans-instr-entry-list-escape
  [entries : (& entries CompilerSourceSpansInstrEntryList)]) : CompilerSourceSpansInstrEntryList
  (let
    [copy : (__tl_dyn-array CompilerSourceSpansInstrEntry)
      (__tl_make-array CompilerSourceSpansInstrEntry entries.len)]
    (compiler-source-spans-instr-entry-list-copy-array-range!
      (&mut copy)
      (& entries.slots)
      0
      entries.len)
    (compiler-source-spans-instr-entry-list-from-slots
      copy
      entries.len
      entries.debug?)))

(define (compiler-source-spans-escape [spans : (& spans CompilerSourceSpans)]) : CompilerSourceSpans
  (match spans
    [(Spans entries instr-entries instr-count spmd)
      (Spans
        (compiler-source-spans-entry-list-escape entries)
        (compiler-source-spans-instr-entry-list-escape instr-entries)
        instr-count
        (compiler-spmd-decisions-escape spmd))]))

(define (compiler-source-spans-instr-entry-list-lookup-fields
  [entries : (& entries CompilerSourceSpansInstrEntryList)]
  [function : i64]
  [id : i64]
  [kind : i16]) : CompilerInstrSite
  (let
    [next-base : i64
      (- (array-length entries.index) (array-length entries.slots))]
    [indexed? : bool (> (array-length entries.index) 0)]
    [slot : i64
      (if indexed?
        (-
          (array-ref
            entries.index
            (compiler-source-spans-instr-bucket function id kind next-base))
          1)
        (- entries.len 1))]
    (while (>= slot 0)
      (when
        (< slot entries.len)
        (let
          [entry : (& entries CompilerSourceSpansInstrEntry)
            (& (array-ref entries.slots slot))]
          (when
            (and
              (= entry.id id)
              (= entry.function.value function)
              (= entry.kind kind))
            (let
              [loc
                (CompilerSourceLocation
                  entry.path-id
                  (clone-ast-source-span (& entry.span)))]
              (return
                (if entry.unsigned-index?
                  (UnsignedIndex loc)
                  (Some loc)))))))
      (set!
        slot
        (if indexed?
          (- (array-ref entries.index (+ next-base slot)) 1)
          (- slot 1))))
    (No)))

(define (compiler-source-spans-instr-entry-list-lookup
  [entries : (& CompilerSourceSpansInstrEntryList)]
  [key : CompilerSourceSpansInstrKey]) : CompilerInstrSite
  (match key
    [(Value function id)
      (compiler-source-spans-instr-entry-list-lookup-fields
        entries
        function.value
        id
        (compiler-source-spans-instr-kind-value))]
    [(Store function id)
      (compiler-source-spans-instr-entry-list-lookup-fields
        entries
        function.value
        id
        (compiler-source-spans-instr-kind-store))]
    [(Bounds function id)
      (compiler-source-spans-instr-entry-list-lookup-fields
        entries
        function.value
        id
        (compiler-source-spans-instr-kind-bounds))]))

;; Record `name -> span`. Function names are unique in lowered programs. The
;; dense list stores new entries at the end, and lookup scans newest-to-oldest,
;; so the most recently recorded binding wins without O(n^2) appends.
(define (compiler-source-spans-insert
  [spans : CompilerSourceSpans]
  [name : CompilerIrSymbolId]
  [span : ast.AstSourceSpan]) : CompilerSourceSpans
  (match spans
    [(Spans entries instr-entries instr-count spmd)
      (Spans
        (compiler-source-spans-entry-list-append
          entries
          (CompilerSourceSpansEntry name 0 span))
        instr-entries
        instr-count
        spmd)]))

(define (compiler-source-spans-insert-located
  [spans : CompilerSourceSpans]
  [name : CompilerIrSymbolId]
  [path-id : i64]
  [span : ast.AstSourceSpan]) : CompilerSourceSpans
  (match spans
    [(Spans entries instr-entries instr-count spmd)
      (Spans
        (compiler-source-spans-entry-list-append
          entries
          (CompilerSourceSpansEntry name path-id span))
        instr-entries
        instr-count
        spmd)]))

(define (compiler-source-spans-entry-array-lookup-location
  [slots : (& (__tl_dyn-array CompilerSourceSpansEntry))]
  [index : i64]
  [name : CompilerIrSymbolId]) : CompilerMaybeSourceLocation
  (if (< index 0)
    (No)
    (let
      [span-entry : CompilerSourceSpansEntry (array-ref slots index)]
      [entry-name : CompilerIrSymbolId span-entry.name]
      [path-id : i64 span-entry.path-id]
      [span : ast.AstSourceSpan span-entry.span]
      (if (compiler-ir-symbol-id-eq? entry-name name)
        (Some (CompilerSourceLocation path-id span))
        (compiler-source-spans-entry-array-lookup-location
          slots
          (- index 1)
          name)))))

(define (compiler-source-spans-lookup-location
  [spans : (& CompilerSourceSpans)]
  [name : CompilerIrSymbolId]) : CompilerMaybeSourceLocation
  (match spans
    [(Spans entries _ _ spmd)
      (compiler-source-spans-entry-array-lookup-location
        (& entries.slots)
        (- entries.len 1)
        name)]))

(defstruct CompilerSourceSpansView
  (tag i64)
  (entries CompilerSourceSpansEntryList)
  (instr-entries CompilerSourceSpansInstrEntryList)
  (instr-count i64)
  (spmd CompilerSpmdDecisions))

(define (compiler-source-spans-insert-instr-entry-located!
  [spans : (MutPtr CompilerSourceSpans)]
  [key : CompilerSourceSpansInstrKey]
  [path-id : i64]
  [span : ast.AstSourceSpan]
  [unsigned-index? : bool]) : unit
  (unsafe
    (let
      [view : (MutPtr CompilerSourceSpansView)
        (ptr-cast spans : (MutPtr CompilerSourceSpansView))]
      (set!
        (deref view).instr-entries
        (compiler-source-spans-instr-entry-list-append
          (deref view).instr-entries
          (compiler-source-spans-instr-entry key path-id span unsigned-index?)))
      (set! (deref view).instr-count (+ (deref view).instr-count 1)))))

(define (compiler-source-spans-insert-instr-entry-located
  [spans : CompilerSourceSpans]
  [key : CompilerSourceSpansInstrKey]
  [path-id : i64]
  [span : ast.AstSourceSpan]) : CompilerSourceSpans
  (compiler-source-spans-insert-site
    spans
    key
    (Some (CompilerSourceLocation path-id span))))

(define (compiler-source-spans-insert-site
  [spans : CompilerSourceSpans]
  [key : CompilerSourceSpansInstrKey]
  [site : CompilerInstrSite]) : CompilerSourceSpans
  (match (& site)
    [(No) spans]
    [(or (Some loc) (UnsignedIndex loc))
      (compiler-source-spans-append-instr-entry
        spans
        (compiler-source-spans-instr-entry
          key
          loc.path-id
          loc.span
          (compiler-instr-site-unsigned? (& site))))]))

(define (clone-compiler-source-spans-instr-entry
  [entry : (& CompilerSourceSpansInstrEntry)]) : CompilerSourceSpansInstrEntry
  (CompilerSourceSpansInstrEntry
    (CompilerIrSymbolId entry.function.value)
    entry.id
    entry.path-id
    (clone-ast-source-span (& entry.span))
    entry.kind
    entry.unsigned-index?
    entry.offset))

(define (compiler-source-spans-append-instr-entry
  [spans : CompilerSourceSpans]
  [entry : CompilerSourceSpansInstrEntry]) : CompilerSourceSpans
  (match spans
    [(Spans entries instr-entries instr-count spmd)
      (Spans
        entries
        (compiler-source-spans-instr-entry-list-append instr-entries entry)
        (+ instr-count 1)
        spmd)]))

;; Add an earlier check to the record of the widened check `label`.
(define (compiler-source-spans-insert-earlier
  [spans : CompilerSourceSpans]
  [function : CompilerIrSymbolId]
  [label : i64]
  [offset : i64]
  [location : CompilerInstrSite]) : CompilerSourceSpans
  (match (& location)
    [(or (Some loc) (UnsignedIndex loc))
      (compiler-source-spans-append-instr-entry
        spans
        (CompilerSourceSpansInstrEntry
          function
          label
          loc.path-id
          loc.span
          (compiler-source-spans-instr-kind-earlier)
          (compiler-instr-site-unsigned? (& location))
          (cast offset : i32)))]
    ;; The earlier check still has to run: it aborts without a location.
    [(No)
      (compiler-source-spans-insert-earlier
        spans
        function
        label
        offset
        (Some (CompilerSourceLocation 0 (ast.AstSourceSpan 0 0 0 0))))]))

(define (compiler-source-spans-earlier?
  [entry : (& CompilerSourceSpansInstrEntry)]
  [function : i64]
  [label : i64]) : bool
  (and
    (= entry.id label)
    (= entry.function.value function)
    (= entry.kind (compiler-source-spans-instr-kind-earlier))))

;; The last slot below `below` that may belong to the record of `label`, or -1.
(define (compiler-source-spans-earlier-slot
  [entries : (& CompilerSourceSpansInstrEntryList)]
  [function : i64]
  [label : i64]
  [below : i64]) : i64
  (let
    [next-base : i64
      (- (array-length entries.index) (array-length entries.slots))]
    [slot : i64 below]
    (while true
      (set!
        slot
        (cond
          [(= (array-length entries.index) 0) (- slot 1)]
          [(< slot entries.len)
            (- (array-ref entries.index (+ next-base slot)) 1)]
          [else
            (-
              (array-ref
                entries.index
                (compiler-source-spans-instr-bucket
                  function
                  label
                  (compiler-source-spans-instr-kind-earlier)
                  next-base))
              1)]))
      (when
        (or
          (< slot 0)
          (and
            (< slot entries.len)
            (compiler-source-spans-earlier?
              (& (array-ref entries.slots slot))
              function
              label)))
        (return slot)))
    -1))

;; The record of the widened check `label`, in program order. Empty for every
;; other check.
(define (compiler-source-spans-record
  [entries : (& CompilerSourceSpansInstrEntryList)]
  [function : i64]
  [label : i64]) : CompilerSourceSpansInstrEntryList
  (let
    [last : i64
      (compiler-source-spans-earlier-slot entries function label entries.len)]
    [count : i64 0]
    [slot : i64 last]
    (while (>= slot 0)
      (+= count 1)
      (set!
        slot
        (compiler-source-spans-earlier-slot entries function label slot)))
    (let
      [slots : (__tl_dyn-array CompilerSourceSpansInstrEntry)
        (__tl_make-array CompilerSourceSpansInstrEntry count)]
      [at : i64 count]
      (set! slot last)
      (while (> at 0)
        (-= at 1)
        (set!
          (array-ref slots at)
          (clone-compiler-source-spans-instr-entry
            (& (array-ref entries.slots slot))))
        (set!
          slot
          (compiler-source-spans-earlier-slot entries function label slot)))
      (compiler-source-spans-instr-entry-list-from-slots
        slots
        count
        entries.debug?))))

;; Add `record` to `spans` as the record of `label` of `function`.
(define (compiler-source-spans-insert-record
  [spans : CompilerSourceSpans]
  [record : (& CompilerSourceSpansInstrEntryList)]
  [function : i64]
  [label : i64]) : CompilerSourceSpans
  (let
    [out : CompilerSourceSpans spans]
    (for [at (iterator.range 0 record.len)]
      (let
        [entry : CompilerSourceSpansInstrEntry
          (clone-compiler-source-spans-instr-entry
            (& (array-ref record.slots at)))]
        (set! entry.function (CompilerIrSymbolId function))
        (set! entry.id label)
        (set! out (compiler-source-spans-append-instr-entry out entry))))
    out))

;; The success label of a widened check with a record of `count` checks ends in
;; `__run<count>`, before the suffixes of its clones. Both emitters compare the
;; record they find with this count, so losing any part of one is an internal
;; error and not a wrong message.
(define (compiler-ir-widened-label [label : i64] [count : i64]) : i64
  (compiler-ir-label
    (&
      (str_cat.str-cat
        (compiler-ir-label-text label)
        "__run"
        (string.int->string count)))))

;; How many checks the record of the check `label` holds: the count its last
;; widening wrote, or 0.
(define (compiler-ir-widened-label-count [label : i64]) : i64
  (when (or (< label 0) (>= label compiler-ir-label-count)) (return 0))
  (let
    [text (& (array-ref compiler-ir-label-slots label))]
    [end : i64 (string.string-length text)]
    [at : i64 (- end 6)]
    [count : i64 0]
    (while (and (> at 0) (not (string.is-string-prefix-at text "__run" at)))
      (-= at 1))
    (when (<= at 0) (return 0))
    (+= at 5)
    (while (and (< at end) (compiler-source-spans-label-digit-at? text at))
      (set!
        count
        (+ (* count 10) (- (cast (string.string-ref text at) : i64) 48)))
      (+= at 1))
    count))

(define (compiler-source-spans-lookup-bounds-location
  [spans : (& CompilerSourceSpans)]
  [function : CompilerIrSymbolId]
  [label : i64]) : CompilerInstrSite
  (match spans
    [(Spans _ entries _ _)
      (compiler-source-spans-lookup-bounds entries function label)]))

(define (compiler-source-spans-insert-instr
  [spans : CompilerSourceSpans]
  [function : CompilerIrSymbolId]
  [instr : (& CompilerIrInstr)]
  [span : ast.AstSourceSpan]) : CompilerSourceSpans
  (compiler-source-spans-insert-instr-located spans function instr 0 span))

;; Apply clone edits in creation order. The original key may itself have
;; come from an earlier clone, even if neither instruction survives pruning.
;; A bounds check's clone takes its record along.
(define (compiler-source-spans-transfer!
  [spans : (&mut CompilerSourceSpans)]
  [source : CompilerSourceSpansInstrKey]
  [target : CompilerSourceSpansInstrKey]) : unit
  (match source
    [(Bounds function label)
      (match target
        [(Bounds target-function target-label)
          (let
            [record : CompilerSourceSpansInstrEntryList
              (match (& (deref spans))
                [(Spans _ entries _ _)
                  (compiler-source-spans-record entries function.value label)])]
            (when
              (> record.len 0)
              (set!
                (deref spans)
                (compiler-source-spans-insert-record
                  (replace! (deref spans) (compiler-source-spans-empty))
                  (& record)
                  target-function.value
                  target-label))))]
        [_ unit])]
    [_ unit])
  (compiler-source-spans-transfer-location! spans source target))

(define (compiler-source-spans-transfer-location!
  [spans : (&mut CompilerSourceSpans)]
  [source : CompilerSourceSpansInstrKey]
  [target : CompilerSourceSpansInstrKey]) : unit
  (let
    [location
      (match (& (deref spans))
        [(Spans _ entries _ _)
          (compiler-source-spans-instr-entry-list-lookup entries source)])]
    (set!
      (deref spans)
      (compiler-source-spans-insert-site
        (replace! (deref spans) (compiler-source-spans-empty))
        target
        location))))

(defenum CompilerSourceSpansMaybeInstrKey
  (No)
  (Some CompilerSourceSpansInstrKey))

;; An instruction's span key: its destination value, the name a Store writes, or
;; a BoundsCheck's success label. Other stores, control flow and C-ABI result
;; stores have none.
(define (compiler-source-spans-instr-key
  [function : CompilerIrSymbolId]
  [instr : (& CompilerIrInstr)]) : CompilerSourceSpansMaybeInstrKey
  (match instr
    [(Store name _ _) (Some (Store function name))]
    [(BoundsCheck _ _ ok-label) (Some (Bounds function ok-label))]
    [_
      (let
        [dst : i64 (compiler-ir-instr-dst instr)]
        (if (< dst 0)
          (No)
          (Some (Value function dst))))]))

(define (compiler-source-spans-insert-instr-located
  [spans : CompilerSourceSpans]
  [function : CompilerIrSymbolId]
  [instr : (& CompilerIrInstr)]
  [path-id : i64]
  [span : ast.AstSourceSpan]) : CompilerSourceSpans
  (match (compiler-source-spans-instr-key function instr)
    [(No) spans]
    [(Some key)
      (compiler-source-spans-insert-instr-entry-located spans key path-id span)]))

;; --- bounds-check clone-suffix fallback -----------------------------------
;; A BoundsCheck carries no destination value, so its span is keyed by its
;; fresh ok-label. Every clone family in the optimizer that copies a KEPT
;; check must uniquify that label -- two blocks may not define the same
;; assembly symbol -- by APPENDING a suffix to the original spelling:
;;   `__bce_fast`    opt-bce-mb-suffix / opt-bce-mb-clone-group (the
;;                   bounds-check versioner's fast clone)
;;   `__licm_false`  opt-licm-unswitch-clone-label (the unswitched false clone)
;;   `__u<digits>`   opt-unroll-copy-suffix (unroll trip copies; unsigned-bound
;;                   narrowing shares the `__u0` spelling for its entry check)
;; The copy then misses the span table and the backend silently degrades
;; `tl_oob_abort_at` (file:line:col plus index/length) to the bare
;; `tl_oob_abort`. A clone's kept check traps at exactly the source check its
;; original was lowered from, so stripping the suffix and retrying yields the
;; right span. The passes stack (a versioned clone can be unrolled), hence the
;; loop; a bounded fuel keeps a pathological user label from spinning.
(define (compiler-source-spans-label-suffix-len
  [text : (& text str)]
  [suffix : (& str)]) : i64
  (let
    [n : i64 (string.string-length text)]
    [m : i64 (string.string-length suffix)]
    (if (and (> n m) (string.is-string-prefix-at text suffix (- n m)))
      m
      0)))

(define (compiler-source-spans-label-digit-at?
  [text : (& text str)]
  [index : i64]) : bool
  (let
    [c : char (string.string-ref text index)]
    (and (>= c '0') (<= c '9'))))

;; Length of a trailing `__u<digits>` unroll-copy suffix, or 0.
(define (compiler-source-spans-label-unroll-suffix-len [text : (& text str)]) : i64
  (let
    [marker : String "__u"]
    [n : i64 (string.string-length text)]
    [digits : i64 n]
    (while (and
      (> digits 0)
      (compiler-source-spans-label-digit-at? text (- digits 1)))
      (-= digits 1))
    (if (or (= digits n) (< digits 4))
      0
      (if (string.is-string-prefix-at text (& marker) (- digits 3))
        (- n (- digits 3))
        0))))

;; Length of the one trailing clone suffix `text` carries, or 0.
(define (compiler-source-spans-bounds-clone-suffix-len [text : (& text str)]) : i64
  (let
    [fast : String "__bce_fast"]
    [fast-len : i64 (compiler-source-spans-label-suffix-len text (& fast))]
    (if (> fast-len 0)
      fast-len
      (let
        [unswitch : String "__licm_false"]
        [unswitch-len : i64
          (compiler-source-spans-label-suffix-len text (& unswitch))]
        (if (> unswitch-len 0)
          unswitch-len
          (compiler-source-spans-label-unroll-suffix-len text))))))

(define (compiler-source-spans-lookup-bounds-with-fuel
  [instr-entries : (& CompilerSourceSpansInstrEntryList)]
  [function : CompilerIrSymbolId]
  [ok-label : i64]
  [fuel : i64]) : CompilerInstrSite
  (match (compiler-source-spans-instr-entry-list-lookup
    instr-entries
    (Bounds function ok-label))
    [(Some found) (Some found)]
    [(UnsignedIndex found) (UnsignedIndex found)]
    [(No)
      (if (<= fuel 0)
        (No)
        (let
          [text : String (compiler-ir-label-text ok-label)]
          [drop : i64 (compiler-source-spans-bounds-clone-suffix-len text)]
          (if (= drop 0)
            (No)
            (let
              [base : i64
                (compiler-ir-label-existing
                  (&
                    (string.substring
                      (& text)
                      0
                      (- (string.string-length (& text)) drop))))]
              (if (< base 0)
                (No)
                (compiler-source-spans-lookup-bounds-with-fuel
                  instr-entries
                  function
                  base
                  (- fuel 1)))))))]))

(define (compiler-source-spans-lookup-bounds
  [instr-entries : (& CompilerSourceSpansInstrEntryList)]
  [function : CompilerIrSymbolId]
  [ok-label : i64]) : CompilerInstrSite
  ;; An empty table can never answer. Skip decoding clone-label suffixes.
  (if (= instr-entries.len 0)
    (No)
    (compiler-source-spans-lookup-bounds-with-fuel
      instr-entries
      function
      ok-label
      8)))

(define (compiler-source-spans-lookup-instr-site
  [spans : (& CompilerSourceSpans)]
  [function : CompilerIrSymbolId]
  [instr : (& CompilerIrInstr)]) : CompilerInstrSite
  (match spans
    [(Spans _ instr-entries _ _)
      (compiler-source-spans-instr-entries-lookup-site
        instr-entries
        function
        instr)]))

;; `instr`'s location in one instruction entry list (the program's, or one
;; function's indexed list).
(define (compiler-source-spans-instr-entries-lookup-site
  [instr-entries : (& CompilerSourceSpansInstrEntryList)]
  [function : CompilerIrSymbolId]
  [instr : (& CompilerIrInstr)]) : CompilerInstrSite
  (if (= instr-entries.len 0)
    (No)
    (match instr
      [(BoundsCheck _ _ label)
        (compiler-source-spans-lookup-bounds instr-entries function label)]
      [(Store name _ _)
        (compiler-source-spans-instr-entry-list-lookup-fields
          instr-entries
          function.value
          name
          (compiler-source-spans-instr-kind-store))]
      [_
        (let
          [dst : i64 (compiler-ir-instr-dst instr)]
          (if (< dst 0)
            (No)
            (compiler-source-spans-instr-entry-list-lookup-fields
              instr-entries
              function.value
              dst
              (compiler-source-spans-instr-kind-value))))])))

(define (compiler-source-spans-instr-entries-lookup-location
  [entries : (& CompilerSourceSpansInstrEntryList)]
  [function : CompilerIrSymbolId]
  [instr : (& CompilerIrInstr)]) : CompilerMaybeSourceLocation
  (match (compiler-source-spans-instr-entries-lookup-site
    entries
    function
    instr)
    [(No) (No)]
    [(or (Some loc) (UnsignedIndex loc)) (Some loc)]))

(define (compiler-source-spans-lookup-instr-location
  [spans : (& CompilerSourceSpans)]
  [function : CompilerIrSymbolId]
  [instr : (& CompilerIrInstr)]) : CompilerMaybeSourceLocation
  (match spans
    [(Spans _ entries _ _)
      (compiler-source-spans-instr-entries-lookup-location
        entries
        function
        instr)]))

(define (compiler-source-spans-count [spans : (& CompilerSourceSpans)]) : i64
  (match spans
    [(Spans entries _ _ spmd) (compiler-source-spans-entry-list-count entries)]))

(define (compiler-source-spans-instr-count [spans : (& CompilerSourceSpans)]) : i64
  (match spans
    [(Spans _ _ instr-count _) instr-count]))

(define (compiler-source-spans-append-new
  [base : CompilerSourceSpans]
  [complete : (& complete CompilerSourceSpans)]) : CompilerSourceSpans
  (match base
    [(Spans base-entries base-instructions base-count base-facts)
      (let
        [entry-start : i64 base-entries.len]
        [instruction-start : i64 base-instructions.len]
        [decision-start : i64 base-facts.decisions.len]
        [frame-start : i64 base-facts.frames.len]
        [out : CompilerSourceSpans
          (Spans base-entries base-instructions base-count base-facts)]
        (match complete
          [(Spans entries instructions _ facts)
            (for [index (iterator.range entry-start entries.len)]
              (let
                [entry : (& complete CompilerSourceSpansEntry)
                  (& (array-ref entries.slots index))]
                (set!
                  out
                  (compiler-source-spans-insert-located
                    out
                    (CompilerIrSymbolId entry.name.value)
                    entry.path-id
                    (clone-ast-source-span (& entry.span))))))
            (for [index (iterator.range instruction-start instructions.len)]
              (let
                [entry : (& complete CompilerSourceSpansInstrEntry)
                  (& (array-ref instructions.slots index))]
                (set!
                  out
                  (compiler-source-spans-append-instr-entry
                    out
                    (clone-compiler-source-spans-instr-entry entry)))))
            (set!
              out
              (match out
                [(Spans output-entries output-instructions output-count output)
                  (for [index
                    (iterator.range decision-start facts.decisions.len)]
                    (compiler-spmd-decision-list-append!
                      (&mut output.decisions)
                      (clone-compiler-spmd-decision
                        (& (array-ref facts.decisions.slots index)))))
                  (for [index (iterator.range frame-start facts.frames.len)]
                    (compiler-spmd-macro-frame-list-append!
                      (&mut output.frames)
                      (clone-compiler-spmd-macro-frame
                        (& (array-ref facts.frames.slots index)))))
                  (Spans output-entries output-instructions output-count output)]))])
        out)]))

(defenum CompilerIrSummary
  (Summary i64 i64 i64 i64 i64 i64 i64 i64 i64 i64 i64))

(define (compiler-ir-summary-globals [summary : CompilerIrSummary]) : i64
  (match summary
    [(Summary globals _ _ _ _ _ _ _ _ _ _) globals]))

(define (compiler-ir-summary-functions [summary : CompilerIrSummary]) : i64
  (match summary
    [(Summary _ functions _ _ _ _ _ _ _ _ _) functions]))

(define (compiler-ir-summary-externs [summary : CompilerIrSummary]) : i64
  (match summary
    [(Summary _ _ externs _ _ _ _ _ _ _ _) externs]))

(define (compiler-ir-summary-blocks [summary : CompilerIrSummary]) : i64
  (match summary
    [(Summary _ _ _ blocks _ _ _ _ _ _ _) blocks]))

(define (compiler-ir-summary-instructions [summary : CompilerIrSummary]) : i64
  (match summary
    [(Summary _ _ _ _ instructions _ _ _ _ _ _) instructions]))

(define (compiler-ir-summary-vars [summary : CompilerIrSummary]) : i64
  (match summary
    [(Summary _ _ _ _ _ vars _ _ _ _ _) vars]))

(define (compiler-ir-summary-empty-blocks [summary : CompilerIrSummary]) : i64
  (match summary
    [(Summary _ _ _ _ _ _ empty-blocks _ _ _ _) empty-blocks]))

(define (compiler-ir-summary-max-instructions-function
  [summary : CompilerIrSummary]) : i64
  (match summary
    [(Summary _ _ _ _ _ _ _ max-instructions-function _ _ _)
      max-instructions-function]))

(define (compiler-ir-summary-max-instructions-block
  [summary : CompilerIrSummary]) : i64
  (match summary
    [(Summary _ _ _ _ _ _ _ _ max-instructions-block _ _)
      max-instructions-block]))

(define (compiler-ir-summary-call-arg-entries [summary : CompilerIrSummary]) : i64
  (match summary
    [(Summary _ _ _ _ _ _ _ _ _ call-arg-entries _) call-arg-entries]))

(define (compiler-ir-summary-phi-input-entries [summary : CompilerIrSummary]) : i64
  (match summary
    [(Summary _ _ _ _ _ _ _ _ _ _ phi-input-entries) phi-input-entries]))

(define (compiler-ir-summary-score [summary : CompilerIrSummary]) : i64
  (match summary
    [(Summary globals functions externs blocks instructions vars _ _ _ _ _)
      (+
        globals
        (+
          (* functions 10)
          (+
            (* externs 100)
            (+ (* blocks 1000) (+ (* instructions 10000) (* vars 100000))))))]))

(define (compiler-ir-max-i64 [a : i64] [b : i64]) : i64
  (if (> a b)
    a
    b))

(define (compiler-ir-instr-call-arg-count [instr : (& CompilerIrInstr)]) : i64
  (match instr
    [(or (Call _ _ args _) (TailCall _ args _) (TailCallIndirect _ args _))
      (compiler-ir-call-args-count args)]
    [(CallIndirect payload) (compiler-ir-call-args-count (& payload.args))]
    [(CallIndirectC payload) (compiler-ir-call-args-count (& payload.args))]
    [(CallCAbiStoreResult payload)
      (compiler-ir-call-args-count (& payload.args))]
    [(CallIndirectCAbiStoreResult payload)
      (compiler-ir-call-args-count (& payload.args))]
    [(SpmdCall payload) (compiler-ir-spmd-call-arg-seq-count (& payload.args))]
    [_ 0]))

(define (compiler-ir-instr-phi-input-count [instr : (& CompilerIrInstr)]) : i64
  (match instr
    [(Phi _ inputs _) (compiler-ir-phi-input-seq-count inputs)]
    [_ 0]))

(define (compiler-ir-block-list-count [blocks : (& blocks CompilerIrBlockList)]) : i64
  (match blocks
    [(Array seq) seq.len]))

(define (compiler-ir-block-list-instruction-count
  [blocks : (& CompilerIrBlockList)]) : i64
  (match blocks
    [(Array seq)
      (let
        [count : i64 (compiler-ir-block-seq-count seq)]
        [total : i64 0]
        (for [index (iterator.range 0 count)]
          (match (compiler-ir-block-seq-borrow seq index)
            [(Block _ instrs) (+= total (compiler-ir-instr-seq-count instrs))]))
        total)]))

;; Result-slot ABI. A function with a nominal result slot returns that slot on
;; every path: the slot var itself, or the result of a call that received the
;; slot as its own hidden output and so returns it by the same rule. Callers
;; may therefore hand a callee any storage nothing else reads as its slot (a
;; fresh box, a fresh constructor field) and find the result there.
(define (compiler-ir-value-var-or [value : CompilerIrValue] [fallback : i64]) : i64
  (match value
    [(CompilerIrValue.Var id) id]
    [_ fallback]))

;; The var a call passes as its hidden output: the marked `Sret` argument, or
;; else the leading argument (a forwarded slot rides there unmarked, in the
;; hidden result position); -1 when that argument is not a var.
(define (compiler-ir-call-args-slot-var [args : (& CompilerIrCallArgs)]) : i64
  (match args
    [(CompilerIrCallArgs.Nil) (- 0 1)]
    [(CompilerIrCallArgs.One a) (compiler-ir-value-var-or a (- 0 1))]
    [(CompilerIrCallArgs.Two pair)
      (compiler-ir-value-var-or (deref (& pair.first)) -1)]
    [(CompilerIrCallArgs.Array values)
      (if (> (array-length values) 0)
        (compiler-ir-value-var-or (array-ref values 0) (- 0 1))
        (- 0 1))]
    [(CompilerIrCallArgs.Sret sret)
      (if (and (>= sret.index 0) (< sret.index (array-length sret.values)))
        (compiler-ir-value-var-or (array-ref sret.values sret.index) -1)
        (- 0 1))]))

;; The var `instr` defines by a call that received `slot-var` as its hidden
;; output, or -1.
(define (compiler-ir-instr-slot-call-dst
  [instr : (& CompilerIrInstr)]
  [slot-var : i64]) : i64
  (match instr
    [(CompilerIrInstr.Call dst _ args _)
      (if (= (compiler-ir-call-args-slot-var args) slot-var)
        dst
        (- 0 1))]
    [(CompilerIrInstr.CallIndirect payload)
      (if (= (compiler-ir-call-args-slot-var (& payload.args)) slot-var)
        payload.dst
        (- 0 1))]
    [_ (- 0 1)]))

;; 1 when `instr` returns something other than the slot or a marked call
;; result, else 0.
(define (compiler-ir-instr-slot-return-violation
  [instr : (& CompilerIrInstr)]
  [slot-var : i64]
  [marks : (& marks (__tl_dyn-array i64))]) : i64
  (match instr
    [(CompilerIrInstr.Return returned)
      (match returned
        [(CompilerIrMaybeValue.Some value)
          (let
            [id : i64 (compiler-ir-value-var-or value (- 0 1))]
            (if (or
              (= id slot-var)
              (and
                (>= id 0)
                (< id (array-length marks))
                (= (array-ref marks id) 1)))
              0
              1))]
        [(CompilerIrMaybeValue.No) 1])]
    [_ 0]))

;; Pass 1 marks the calls that received the slot; pass 2 counts the returns
;; that hand back anything else.
(define (compiler-ir-block-list-slot-scan
  [blocks : (& CompilerIrBlockList)]
  [slot-var : i64]
  [marks : (&mut marks (__tl_dyn-array i64))]
  [check? : bool]) : i64
  (let
    [violations : i64 0]
    (for [block (compiler-ir-block-list-view blocks)]
      (match block
        [(CompilerIrBlock.Block _ instrs)
          (for [instr instrs]
            (if check?
              (+=
                violations
                (compiler-ir-instr-slot-return-violation instr slot-var marks))
              (let
                [dst (compiler-ir-instr-slot-call-dst instr slot-var)]
                (when
                  (and (>= dst 0) (< dst (array-length marks)))
                  (set! (array-ref marks dst) 1)))))]))
    violations))

;; The number of return points of a function with result slot `slot-var` (and
;; `var-count` vars) that violate the result-slot ABI.
(define (compiler-ir-block-list-slot-return-violations
  [blocks : (& CompilerIrBlockList)]
  [slot-var : i64]
  [var-count : i64]) : i64
  (let
    [marks : (__tl_dyn-array i64) (__tl_make-array i64 var-count)]
    [index : i64 0]
    (while (< index var-count)
      (set! (array-ref marks index) 0)
      (set! index (+ index 1)))
    (compiler-ir-block-list-slot-scan blocks slot-var (&mut marks) false)
    (compiler-ir-block-list-slot-scan blocks slot-var (&mut marks) true)))

(define (compiler-ir-function-block-count [func : (& CompilerIrFunction)]) : i64
  (match func
    [(Function _ _ _ _ blocks _ _) (compiler-ir-block-list-count blocks)]))

(define (compiler-ir-function-instruction-count [func : (& CompilerIrFunction)]) : i64
  (match func
    [(Function _ _ _ _ blocks _ _)
      (compiler-ir-block-list-instruction-count blocks)]))

(define (compiler-ir-function-seq-block-count
  [functions : (& CompilerIrFunctionSeq)]) : i64
  (let
    [acc : i64 0]
    (for [func functions]
      (+= acc (compiler-ir-function-block-count func)))
    acc))

(define (compiler-ir-function-seq-instruction-count
  [functions : (& CompilerIrFunctionSeq)]) : i64
  (let
    [acc : i64 0]
    (for [func functions]
      (+= acc (compiler-ir-function-instruction-count func)))
    acc))

(define (compiler-ir-program-summary [program : (& CompilerIrProgram)]) : CompilerIrSummary
  (match program
    [(Program globals functions externs _)
      (let
        [blocks : i64 0]
        [instructions : i64 0]
        [vars : i64 0]
        [empty-blocks : i64 0]
        [max-function : i64 0]
        [max-block : i64 0]
        [call-args : i64 0]
        [phi-inputs : i64 0]
        (for [func functions]
          (match func
            [(Function _ _ _ var-count body _ _)
              (let
                [count : i64 0]
                (+= vars var-count)
                (for [block (compiler-ir-block-list-view body)]
                  (match block
                    [(Block _ instrs)
                      (+= blocks 1)
                      (+= count instrs.len)
                      (when (= instrs.len 0) (+= empty-blocks 1))
                      (set!
                        max-block
                        (compiler-ir-max-i64 max-block instrs.len))
                      (for [instr instrs]
                        (+= call-args (compiler-ir-instr-call-arg-count instr))
                        (+=
                          phi-inputs
                          (compiler-ir-instr-phi-input-count instr)))]))
                (+= instructions count)
                (set! max-function (compiler-ir-max-i64 max-function count)))]))
        (Summary
          (compiler-ir-global-seq-count globals)
          (compiler-ir-function-seq-count functions)
          (compiler-ir-extern-seq-count externs)
          blocks
          instructions
          vars
          empty-blocks
          max-function
          max-block
          call-args
          phi-inputs))]))

(define (compiler-ir-type-list-name-at
  [type-segment-bases : i64]
  [types : (& types ast.AstTypeList)]
  [index : i64]) : String
  (if (>= index (ast.ast-type-list-len types))
    ""
    (str_cat.str-cat
      " "
      (compiler-ir-type-name
        type-segment-bases
        (&
          (ast.ast-type-segment-bases-get
            type-segment-bases
            (ast.ast-type-list-get types index (ast.ast-type-id-fallback)))))
      (compiler-ir-type-list-name-at type-segment-bases types (+ index 1)))))

(define (compiler-ir-type-list-name
  [type-segment-bases : i64]
  [types : (& ast.AstTypeList)]) : String
  (compiler-ir-type-list-name-at type-segment-bases types 0))

(define (compiler-ir-type-name
  [type-segment-bases : i64]
  [ty : (& ast.AstType)]) : String
  (match ty
    [(I64) "i64"]
    [(I32) "i32"]
    [(I16) "i16"]
    [(I8) "i8"]
    [(U64) "u64"]
    [(U32) "u32"]
    [(U16) "u16"]
    [(U8) "u8"]
    [(F64) "f64"]
    [(F32) "f32"]
    [(Bool) "bool"]
    [(Char) "char"]
    [(String) "String"]
    [(Str) "str"]
    [(Bytes) "bytes"]
    [(Unit) "unit"]
    [(Never) "never"]
    [(Expr) "Expr"]
    [(ExprList) "ExprList"]
    [(Func args ret)
      (str_cat.str-cat
        "(->"
        (compiler-ir-type-list-name
          type-segment-bases
          (& (ast.ast-type-list-from-store type-segment-bases args)))
        " "
        (compiler-ir-type-name
          type-segment-bases
          (& (ast.ast-type-segment-bases-get type-segment-bases ret)))
        ")")]
    [(CFunc signature mode)
      (str_cat.str-cat
        "(CFunc "
        (ast.ast-c-function-mode-name mode)
        " "
        (compiler-ir-type-name
          type-segment-bases
          (& (ast.ast-type-segment-bases-get type-segment-bases signature)))
        ")")]
    [(Tuple elems)
      (str_cat.str-cat
        "(Tuple"
        (compiler-ir-type-list-name
          type-segment-bases
          (& (ast.ast-type-list-from-store type-segment-bases elems)))
        ")")]
    [(Array elem count)
      (str_cat.str-cat
        "(Array "
        (compiler-ir-type-name
          type-segment-bases
          (& (ast.ast-type-segment-bases-get type-segment-bases elem)))
        " "
        (string.int->string count)
        ")")]
    [(DynArray elem)
      (str_cat.str-cat
        "(__tl_dyn-array "
        (compiler-ir-type-name
          type-segment-bases
          (& (ast.ast-type-segment-bases-get type-segment-bases elem)))
        ")")]
    [(Slice elem)
      (str_cat.str-cat
        "(Slice "
        (compiler-ir-type-name
          type-segment-bases
          (& (ast.ast-type-segment-bases-get type-segment-bases elem)))
        ")")]
    [(Box elem)
      (str_cat.str-cat
        "(Box "
        (compiler-ir-type-name
          type-segment-bases
          (& (ast.ast-type-segment-bases-get type-segment-bases elem)))
        ")")]
    [(Region region inner)
      (str_cat.str-cat
        "(in "
        (compiler-ir-syntax-name-render
          (cis.InternStructuralSessionHandle 0)
          region)
        " "
        (compiler-ir-type-name
          type-segment-bases
          (& (ast.ast-type-segment-bases-get type-segment-bases inner)))
        ")")]
    [(ElemPtr size) (str_cat.str-cat "(ElemPtr " (string.int->string size) ")")]
    [(Invalidate lifetime inner)
      (str_cat.str-cat
        "(:invalidate "
        (compiler-ir-syntax-name-render
          (cis.InternStructuralSessionHandle 0)
          lifetime)
        " "
        (compiler-ir-type-name
          type-segment-bases
          (& (ast.ast-type-segment-bases-get type-segment-bases inner)))
        ")")]
    [(Ref region inner)
      (str_cat.str-cat
        "(& "
        (compiler-ir-syntax-name-render
          (cis.InternStructuralSessionHandle 0)
          region)
        " "
        (compiler-ir-type-name
          type-segment-bases
          (& (ast.ast-type-segment-bases-get type-segment-bases inner)))
        ")")]
    [(MutRef region inner)
      (str_cat.str-cat
        "(&mut "
        (compiler-ir-syntax-name-render
          (cis.InternStructuralSessionHandle 0)
          region)
        " "
        (compiler-ir-type-name
          type-segment-bases
          (& (ast.ast-type-segment-bases-get type-segment-bases inner)))
        ")")]
    [(or (Enum name) (Struct name)) (ast.ast-nominal-name-id-display name)]
    [(or (EnumArgs name lifetimes) (StructArgs name lifetimes))
      (compiler-ir-nominal-lifetime-render
        (cis.InternStructuralSessionHandle 0)
        (ast.ast-nominal-name-id-display name)
        (& (ast.ast-lifetime-list-from-store type-segment-bases lifetimes)))]
    [(Var name)
      (str_cat.str-cat
        "'"
        (compiler-ir-syntax-name-render
          (cis.InternStructuralSessionHandle 0)
          name)
        "'")]
    [(VarArgs name lifetimes)
      (compiler-ir-nominal-lifetime-render
        (cis.InternStructuralSessionHandle 0)
        (compiler-ir-syntax-name-render
          (cis.InternStructuralSessionHandle 0)
          name)
        (& (ast.ast-lifetime-list-from-store type-segment-bases lifetimes)))]
    [(Ptr elem)
      (str_cat.str-cat
        "(Ptr "
        (compiler-ir-type-name
          type-segment-bases
          (& (ast.ast-type-segment-bases-get type-segment-bases elem)))
        ")")]
    [(MutPtr elem)
      (str_cat.str-cat
        "(MutPtr "
        (compiler-ir-type-name
          type-segment-bases
          (& (ast.ast-type-segment-bases-get type-segment-bases elem)))
        ")")]))

(define (compiler-ir-binop-name [op : (& CompilerIrBinOp)]) : String
  (match op
    [(Add) "add"]
    [(Sub) "sub"]
    [(Mul) "mul"]
    [(Div) "div"]
    [(Mod) "mod"]
    [(SafeDiv) "safe_div"]
    [(SafeMod) "safe_mod"]
    [(Eq) "eq"]
    [(Ne) "ne"]
    [(Lt) "lt"]
    [(Le) "le"]
    [(Gt) "gt"]
    [(Ge) "ge"]
    [(BitTestEq) "bit_test_eq"]
    [(BitTestNe) "bit_test_ne"]
    [(And) "and"]
    [(Or) "or"]
    [(BitAnd) "bitand"]
    [(BitOr) "bitor"]
    [(BitXor) "bitxor"]
    [(or (ShlI8) (ShlI16) (ShlI32) (ShlI64) (ShlU8) (ShlU16) (ShlU32) (ShlU64)
         (ShlOther))
      "shl"]
    [(or (ShrI8) (ShrI16) (ShrI32) (ShrI64) (ShrU8) (ShrU16) (ShrU32) (ShrU64)
         (ShrOther))
      "shr"]
    [(Rotr) "rotr"]))

(defstruct CompilerIrRepresentationVarTypes
  (present (__tl_dyn-array i64))
  (items (__tl_dyn-array ast.AstType)))

(define (compiler-ir-representation-name-prefix?
  [name : (& str)]
  [prefix : String]) : bool
  (let
    [prefix-len : i64 (string.string-length prefix)]
    (and
      (>= (string.string-length name) prefix-len)
      (string.eq (string.substring name 0 prefix-len) prefix))))

;; The physical group spelling is an IR-owned capability produced by lowering,
;; never a user-name convention. The encoded mask is two bits because all
;; currently lowered nominal register groups contain exactly two machine words.
(define (compiler-ir-representation-abi-group-mask-from-name [name : String]) : i64
  (let
    [prefix : String "__tl_internal_abi_group_m"]
    [prefix-len : i64 (string.string-length prefix)]
    (if (not (compiler-ir-representation-name-prefix? (& name) prefix))
      -1
      (let
        [n : i64 (string.string-length name)]
        [delimiter : i64 (+ prefix-len 2)]
        (if (or
          (>= (+ prefix-len 2) n)
          (not (= (cast (string.string-ref name (+ prefix-len 1)) : i64) 95))
          (not (= (cast (string.string-ref name delimiter) : i64) 95))
          (>= (+ delimiter 1) n))
          -1
          (let
            [digit : i64 (cast (string.string-ref name prefix-len) : i64)]
            (if (and (>= digit 48) (<= digit 51))
              (- digit 48)
              -1)))))))

(define (compiler-ir-representation-owned-aggregate-name
  [type-segment-bases : i64]
  [ty : (& ast.AstType)]) : i64
  (match ty
    [(or (Struct name) (StructArgs name _))
      (if (compiler-ir-symbol-owned? name)
        name
        -1)]
    [(or (Region _ inner) (Invalidate _ inner))
      (compiler-ir-representation-owned-aggregate-name
        type-segment-bases
        (& (ast.ast-type-segment-bases-get type-segment-bases inner)))]
    [_ -1]))

(define (compiler-ir-representation-abi-group-mask
  [type-segment-bases : i64]
  [ty : (& ast.AstType)]) : i64
  (let
    [name : i64
      (compiler-ir-representation-owned-aggregate-name type-segment-bases ty)]
    (if (< name 0)
      -1
      (compiler-ir-representation-abi-group-mask-from-name
        (compiler-ir-symbol-text name)))))

;; The bytes of the struct behind an address of the physical type
;; `__tl_internal_abi_mem_s<bytes>__<key>`, or 0 for any other type.
(define (compiler-ir-abi-memory-size
  [type-segment-bases : i64]
  [ty : (& ast.AstType)]) : i64
  (let
    [name : i64
      (compiler-ir-representation-owned-aggregate-name type-segment-bases ty)]
    (when (< name 0) (return 0))
    (let
      [text : String (compiler-ir-symbol-text name)]
      [prefix : String "__tl_internal_abi_mem_s"]
      [at : i64 (string.string-length prefix)]
      [size : i64 0]
      (unless (string.is-string-prefix-at text prefix 0) (return 0))
      (while (and
        (< at (string.string-length text))
        (>= (string.string-ref text at) '0')
        (<= (string.string-ref text at) '9'))
        (let
          [digit : i64
            (- (cast (string.string-ref text at) : i64) (cast '0' : i64))]
          (when (> size (/ (- 9223372036854775807 digit) 10)) (return 0))
          (set! size (+ (* size 10) digit))
          (+= at 1)))
      (if (and
        (string.is-string-prefix-at text "__" at)
        (> (string.string-length text) (+ at 2)))
        size
        0))))

;; Which of these parameters of a C call are structs in memory: a bit for each of
;; the first 63. The allocator prefers registers by it, so a later struct costs
;; only a worse choice.
(define (compiler-ir-c-memory-params
  [type-segment-bases : i64]
  [params : (& ast.AstTypeList)]) : i64
  (let
    [out : i64 0]
    (for [index
      (iterator.range
        0
        (if (< params.len 63)
          params.len
          63))]
      (when
        (>
          (compiler-ir-abi-memory-size
            type-segment-bases
            (&
              (ast.ast-type-segment-bases-get
                type-segment-bases
                (array-ref params.slots index))))
          0)
        (set! out (bit-or out (shl 1 index)))))
    out))

(define (compiler-ir-representation-internal-transport?
  [type-segment-bases : i64]
  [ty : (& ast.AstType)]) : bool
  (let
    [name : i64
      (compiler-ir-representation-owned-aggregate-name type-segment-bases ty)]
    (and
      (>= name 0)
      (compiler-ir-representation-name-prefix?
        (& (compiler-ir-symbol-text name))
        "__tl_internal_abi_"))))

;; A malformed or contradictory group observation is explicit unresolved
;; evidence, not a one-word proof: record both facts as zero.
(define (compiler-ir-representation-index-merge-group!
  [index : (&mut index CompilerIrRepresentationIndex)]
  [key : i64]
  [word-count : i64]
  [class-mask : i64]) : unit
  (let
    [row : i64 (cir-rep-write-row! index key)]
    [at : i64 (* row 6)]
    [found : i64 (array-ref index.class-masks at)]
    (if (or
      (< word-count 2)
      (and
        (>= found 0)
        (or
          (!= found word-count)
          (!= (array-ref index.class-masks (+ at 1)) class-mask))))
      (begin
        (set! (array-ref index.class-masks at) 0)
        (set! (array-ref index.class-masks (+ at 1)) 0))
      (when
        (< found 0)
        (set! (array-ref index.class-masks at) word-count)
        (set! (array-ref index.class-masks (+ at 1)) class-mask)))))

(define (compiler-ir-representation-index-merge-group
  [index : CompilerIrRepresentationIndex]
  [key : i64]
  [word-count : i64]
  [class-mask : i64]) : CompilerIrRepresentationIndex
  (let
    [next : CompilerIrRepresentationIndex index]
    (compiler-ir-representation-index-merge-group!
      (&mut next)
      key
      word-count
      class-mask)
    next))

(define (compiler-ir-representation-index-merge-one-word!
  [index : (&mut index CompilerIrRepresentationIndex)]
  [key : i64]
  [count : i64]) : unit
  (let
    [row : i64 (cir-rep-write-row! index key)]
    [at : i64 (* row 6)]
    (when
      (< (array-ref index.class-masks at) 0)
      (set! (array-ref index.class-masks at) count)
      (set! (array-ref index.class-masks (+ at 1)) 0))))

(define (compiler-ir-representation-index-merge-one-word
  [index : CompilerIrRepresentationIndex]
  [key : i64]) : CompilerIrRepresentationIndex
  (let
    [next : CompilerIrRepresentationIndex index]
    (compiler-ir-representation-index-merge-one-word! (&mut next) key 1)
    next))

(define (compiler-ir-representation-var-type-set!
  [types : (& types CompilerIrRepresentationVarTypes)]
  [var : i64]
  [ty : ast.AstType]) : unit
  (unless
    (or (< var 0) (>= var (array-length types.present)))
    (owned_view.compiler-owned-cell-set! types.present var 1)
    (owned_view.compiler-owned-cell-set! types.items var ty)))

(define (compiler-ir-representation-param-types!
  [params : (& CompilerIrParamSeq)]
  [types : (& types CompilerIrRepresentationVarTypes)]) : unit
  (for [position (iterator.range 0 params.len)]
    (match (compiler-ir-param-seq-borrow params position)
      [(Param _ ty var) (compiler-ir-representation-var-type-set! types var ty)])))

(define (compiler-ir-representation-instr-def-type!
  [instr : (& CompilerIrInstr)]
  [types : (& types CompilerIrRepresentationVarTypes)]) : unit
  (match instr
    ;; The index does not type indirect-call results or a scalar Select.
    [(or (CallIndirect _) (CallIndirectC _) (Select _)) unit]
    [_
      (match (compiler-ir-instr-dst-type-borrowed instr)
        [(No) unit]
        [(Some ty)
          (compiler-ir-representation-var-type-set!
            types
            (compiler-ir-instr-dst instr)
            ty)])]))

(define (compiler-ir-representation-instr-types!
  [instrs : (& CompilerIrInstrSeq)]
  [types : (& types CompilerIrRepresentationVarTypes)]) : unit
  (for [i (iterator.range 0 (compiler-ir-instr-seq-count instrs))]
    (compiler-ir-representation-instr-def-type!
      (compiler-ir-instr-seq-borrow instrs i)
      types)))

(define (compiler-ir-representation-block-types!
  [blocks : (& CompilerIrBlockList)]
  [types : (& types CompilerIrRepresentationVarTypes)]) : unit
  (match blocks
    [(Array seq)
      (for [i (iterator.range 0 (compiler-ir-block-seq-count seq))]
        (match (compiler-ir-block-seq-borrow seq i)
          [(Block _ instrs)
            (compiler-ir-representation-instr-types! instrs types)]))]))

(define (compiler-ir-representation-function-var-types
  [func : (& CompilerIrFunction)]) : CompilerIrRepresentationVarTypes
  (match func
    [(Function _ params _ vars blocks _ _)
      (let
        [types : CompilerIrRepresentationVarTypes
          (CompilerIrRepresentationVarTypes
            (__tl_make-array i64 vars)
            (__tl_make-array ast.AstType vars))]
        (compiler-ir-representation-param-types! (& params) types)
        (compiler-ir-representation-block-types! (& blocks) types)
        types)]))

(define (compiler-ir-representation-float-type? [ty : (& ast.AstType)]) : bool
  (match ty
    [(or (F64) (F32)) true]
    [_ false]))

(define (compiler-ir-representation-pack-word-sse?
  [types : (& CompilerIrRepresentationVarTypes)]
  [value : (& CompilerIrValue)]) : bool
  (match value
    [(F64 _) true]
    [(Var var)
      (and
        (>= var 0)
        (< var (array-length types.present))
        (not (= (array-ref types.present var) 0))
        (compiler-ir-representation-float-type? (& (array-ref types.items var))))]
    [_ false]))

(define (compiler-ir-representation-pack-class-mask
  [types : (& CompilerIrRepresentationVarTypes)]
  [words : (& CompilerIrValueSeq)]
  [position : i64]
  [mask : i64]) : i64
  (if (>= position words.len)
    mask
    (compiler-ir-representation-pack-class-mask
      types
      words
      (+ position 1)
      (if (compiler-ir-representation-pack-word-sse?
        types
        (compiler-ir-value-seq-borrow words position))
        (bit-or
          mask
          (if (= position 0)
            1
            2))
        mask))))

(define (compiler-ir-representation-merge-group-type!
  [type-segment-bases : i64]
  [index : (&mut index CompilerIrRepresentationIndex)]
  [ty : (& ast.AstType)]
  [word-count : i64]
  [class-mask : i64]) : unit
  (match (ast.ast-aggregate-type-key type-segment-bases ty)
    [(Some key)
      (compiler-ir-representation-index-merge-group!
        index
        key
        word-count
        class-mask)]
    [(None) unit]))

(define (compiler-ir-representation-collect-signature-type!
  [type-segment-bases : i64]
  [index : (&mut index CompilerIrRepresentationIndex)]
  [ty : (& ast.AstType)]) : unit
  (let
    [mask : i64
      (compiler-ir-representation-abi-group-mask type-segment-bases ty)]
    (unless
      (< mask 0)
      (compiler-ir-representation-merge-group-type!
        type-segment-bases
        index
        ty
        2
        mask))))

(define (compiler-ir-representation-collect-signature-params!
  [type-segment-bases : i64]
  [index : (&mut index CompilerIrRepresentationIndex)]
  [params : (& CompilerIrParamSeq)]) : unit
  (for [position (iterator.range 0 params.len)]
    (match (compiler-ir-param-seq-borrow params position)
      [(Param _ ty _)
        (compiler-ir-representation-collect-signature-type!
          type-segment-bases
          index
          (& ty))])))

(define (compiler-ir-representation-collect-group-instrs!
  [type-segment-bases : i64]
  [index : (&mut index CompilerIrRepresentationIndex)]
  [types : (& types CompilerIrRepresentationVarTypes)]
  [instrs : (& CompilerIrInstrSeq)]) : unit
  (for [position (iterator.range 0 (compiler-ir-instr-seq-count instrs))]
    (match (compiler-ir-instr-seq-borrow instrs position)
      [(Pack _ words ty)
        (compiler-ir-representation-merge-group-type!
          type-segment-bases
          index
          (& ty)
          (compiler-ir-value-seq-count (& words))
          (compiler-ir-representation-pack-class-mask types (& words) 0 0))]
      [_ unit])))

(define (compiler-ir-representation-collect-group-blocks!
  [type-segment-bases : i64]
  [index : (&mut index CompilerIrRepresentationIndex)]
  [types : (& types CompilerIrRepresentationVarTypes)]
  [blocks : (& CompilerIrBlockList)]) : unit
  (match blocks
    [(Array seq)
      (for [position (iterator.range 0 (compiler-ir-block-seq-count seq))]
        (match (compiler-ir-block-seq-borrow seq position)
          [(Block _ instrs)
            (compiler-ir-representation-collect-group-instrs!
              type-segment-bases
              index
              types
              instrs)]))]))

(define (compiler-ir-representation-collect-group-function!
  [type-segment-bases : i64]
  [index : (&mut index CompilerIrRepresentationIndex)]
  [func : (& CompilerIrFunction)]) : unit
  (match func
    [(Function _ params ret-ty _ blocks _ _)
      (let
        [types : CompilerIrRepresentationVarTypes
          (compiler-ir-representation-function-var-types func)]
        (compiler-ir-representation-collect-signature-params!
          type-segment-bases
          index
          (& params))
        (compiler-ir-representation-collect-signature-type!
          type-segment-bases
          index
          (& ret-ty))
        (compiler-ir-representation-collect-group-blocks!
          type-segment-bases
          index
          (& types)
          (& blocks)))]))

(define (compiler-ir-representation-collect-group-functions!
  [type-segment-bases : i64]
  [index : (&mut index CompilerIrRepresentationIndex)]
  [functions : (& CompilerIrFunctionSeq)]) : unit
  (for [position (iterator.range 0 (compiler-ir-function-seq-count functions))]
    (compiler-ir-representation-collect-group-function!
      type-segment-bases
      index
      (& (array-ref functions.slots position)))))

(define (compiler-ir-representation-collect-one-type-list!
  [type-segment-bases : i64]
  [require-layout : bool]
  [index : (&mut index CompilerIrRepresentationIndex)]
  [types : (& ast.AstTypeList)]) : unit
  (for [position (iterator.range 0 types.len)]
    (compiler-ir-representation-collect-one-type!
      type-segment-bases
      require-layout
      index
      (&
        (ast.ast-type-segment-bases-get
          type-segment-bases
          (array-ref types.slots position))))))

;; Collecting is idempotent: a second walk of the same type under the same
;; require-layout merges nothing new, and a tuple's own walk is its items'
;; walks. An item equal to its previous sibling is skipped (`(Tuple t t)`
;; reaches `t` twice). Past `compiler-ir-representation-tuple-walk-budget`
;; tuple visits, `walked` records each visited tuple id, so any tuple DAG costs
;; its distinct tuples, not its paths, and a small tuple allocates nothing.
(define compiler-ir-representation-tuple-walk-budget : i64
  64)

(define (compiler-ir-representation-collect-one-tuple-items!
  [type-segment-bases : i64]
  [walked : (&mut walked ir_i64_i64_map.Map)]
  [visits : (&mut visits i64)]
  [require-layout : bool]
  [index : (&mut index CompilerIrRepresentationIndex)]
  [types : (& ast.AstTypeList)]) : unit
  (for [position (iterator.range 0 types.len)]
    (let
      [id : i64 (array-ref types.slots position)]
      (unless
        (and (> position 0) (= id (array-ref types.slots (- position 1))))
        (let
          [cur : i64
            (match (ast.ast-type-segment-bases-get type-segment-bases id)
              [(Ref _ elem)
                (if require-layout
                  -1
                  elem)]
              [_ id])]
          (unless
            (or (< cur 0) (ir_i64_i64_map.contains? walked cur))
            (match (ast.ast-type-segment-bases-get type-segment-bases cur)
              [(Tuple items)
                (if (<
                  (deref visits)
                  compiler-ir-representation-tuple-walk-budget)
                  (set! (deref visits) (+ (deref visits) 1))
                  (ir_i64_i64_map.insert-ref! walked cur 1))
                (compiler-ir-representation-collect-one-tuple-items!
                  type-segment-bases
                  walked
                  visits
                  require-layout
                  index
                  (& (ast.ast-type-list-from-store type-segment-bases items)))]
              [_
                (compiler-ir-representation-collect-one-type!
                  type-segment-bases
                  require-layout
                  index
                  (& (ast.ast-type-segment-bases-get type-segment-bases cur)))])))))))

(define (compiler-ir-representation-collect-one-type!
  [type-segment-bases : i64]
  [require-layout : bool]
  [index : (&mut index CompilerIrRepresentationIndex)]
  [ty : (& ast.AstType)]) : unit
  (match (ast.ast-aggregate-type-key type-segment-bases ty)
    [(Some key)
      (if (compiler-ir-representation-internal-transport? type-segment-bases ty)
        (compiler-ir-representation-collect-signature-type!
          type-segment-bases
          index
          ty)
        (compiler-ir-representation-index-merge-one-word!
          index
          key
          (if require-layout
            0
            1)))]
    [(None) unit])
  (match ty
    [(Func args ret)
      (compiler-ir-representation-collect-one-type-list!
        type-segment-bases
        require-layout
        index
        (& (ast.ast-type-list-from-store type-segment-bases args)))
      (compiler-ir-representation-collect-one-type!
        type-segment-bases
        require-layout
        index
        (& (ast.ast-type-segment-bases-get type-segment-bases ret)))]
    [(Tuple items)
      (let
        [walked : ir_i64_i64_map.Map (compiler-ir-type-memo-empty)]
        [visits : i64 0]
        (compiler-ir-representation-collect-one-tuple-items!
          type-segment-bases
          (&mut walked)
          (&mut visits)
          require-layout
          index
          (& (ast.ast-type-list-from-store type-segment-bases items))))]
    [(or (Region _ elem) (Invalidate _ elem))
      (compiler-ir-representation-collect-one-type!
        type-segment-bases
        require-layout
        index
        (& (ast.ast-type-segment-bases-get type-segment-bases elem)))]
    [(or (Array elem _) (DynArray elem) (Box elem) (Ref _ elem) (MutRef _ elem)
         (Ptr elem) (MutPtr elem))
      ;; A referent is not passed by value. The ordinary evidence pass can
      ;; visit it only after all required extern layouts are protected.
      (unless
        require-layout
        (compiler-ir-representation-collect-one-type!
          type-segment-bases
          false
          index
          (& (ast.ast-type-segment-bases-get type-segment-bases elem))))]
    [_ unit]))

(define (compiler-ir-representation-collect-one-instr!
  [type-segment-bases : i64]
  [index : (&mut index CompilerIrRepresentationIndex)]
  [instr : (& CompilerIrInstr)]) : unit
  (match instr
    [(or (Mov _ _ ty) (AddrOf _ _ _ ty) (Load _ _ ty) (StoreOwned _ _ ty)
         (StorePtr _ _ ty) (UnOp _ _ _ ty) (Splat _ _ _ ty) (TailCall _ _ ty)
         (Store _ _ ty) (Phi _ _ ty) (Pack _ _ ty) (Word _ _ _ ty)
         (Lend _ _ ty))
      (compiler-ir-representation-collect-one-type!
        type-segment-bases
        false
        index
        (& ty))]
    [(or (Gep _ _ _ ty) (BinOp _ _ _ _ ty) (VectorReduce _ _ _ _ ty)
         (VectorLoad _ _ _ _ ty) (Call _ _ _ ty) (TailCallIndirect _ _ ty))
      (compiler-ir-representation-collect-one-type!
        type-segment-bases
        false
        index
        (& (ir-type-unpack ty)))]
    [(CallIndirect payload)
      (compiler-ir-representation-collect-one-type!
        type-segment-bases
        false
        index
        (& payload.ty))]
    [(CallIndirectC payload)
      (compiler-ir-representation-collect-one-type!
        type-segment-bases
        false
        index
        (& (compiler-ir-c-call-result payload)))]
    [(FloatMulAdd payload)
      (compiler-ir-representation-collect-one-type!
        type-segment-bases
        false
        index
        (& payload.ty))]
    [(or (Cast _ _ from-ty to-ty) (Bitcast _ _ from-ty to-ty))
      (compiler-ir-representation-collect-one-type!
        type-segment-bases
        false
        index
        (& (ir-type-unpack from-ty)))
      (compiler-ir-representation-collect-one-type!
        type-segment-bases
        false
        index
        (& (ir-type-unpack to-ty)))]
    [_ unit]))

(define (compiler-ir-representation-collect-one-functions!
  [type-segment-bases : i64]
  [index : (&mut index CompilerIrRepresentationIndex)]
  [functions : (& CompilerIrFunctionSeq)]) : unit
  (for [position (iterator.range 0 (compiler-ir-function-seq-count functions))]
    (match (& (array-ref functions.slots position))
      [(Function _ params ret-ty _ blocks _ _)
        (for [p (iterator.range 0 params.len)]
          (match (compiler-ir-param-seq-borrow (& params) p)
            [(Param _ ty _)
              (compiler-ir-representation-collect-one-type!
                type-segment-bases
                false
                index
                (& ty))]))
        (compiler-ir-representation-collect-one-type!
          type-segment-bases
          false
          index
          (& ret-ty))
        (match (& blocks)
          [(Array seq)
            (for [b (iterator.range 0 (compiler-ir-block-seq-count seq))]
              (match (compiler-ir-block-seq-borrow seq b)
                [(Block _ instrs)
                  (for [i
                    (iterator.range 0 (compiler-ir-instr-seq-count instrs))]
                    (compiler-ir-representation-collect-one-instr!
                      type-segment-bases
                      index
                      (compiler-ir-instr-seq-borrow instrs i)))]))])])))

(define (compiler-ir-representation-collect-one-globals!
  [type-segment-bases : i64]
  [index : (&mut index CompilerIrRepresentationIndex)]
  [globals : (& CompilerIrGlobalSeq)]) : unit
  (for [position (iterator.range 0 (compiler-ir-global-seq-count globals))]
    (match (compiler-ir-global-seq-borrow globals position)
      [(Global _ ty _ _)
        (compiler-ir-representation-collect-one-type!
          type-segment-bases
          false
          index
          (& ty))])))

(define (compiler-ir-representation-collect-one-externs!
  [type-segment-bases : i64]
  [require-layout : bool]
  [index : (&mut index CompilerIrRepresentationIndex)]
  [externs : (& CompilerIrExternSeq)]) : unit
  (for [position (iterator.range 0 externs.len)]
    (match (compiler-ir-extern-seq-borrow externs position)
      [(Extern _ _ _ ty abi _ _ _ _ _ _ _)
        (unless
          (and
            require-layout
            (match abi
              [(TypeLisp) false]
              [_ true]))
          (compiler-ir-representation-collect-one-type!
            type-segment-bases
            require-layout
            index
            (& ty)))])))

(define (compiler-ir-representation-index-build
  [type-segment-bases : i64]
  [globals : (& globals CompilerIrGlobalSeq)]
  [functions : (& functions CompilerIrFunctionSeq)]
  [externs : (& externs CompilerIrExternSeq)]
  [initial : CompilerIrRepresentationIndex]) : CompilerIrRepresentationIndex
  (let
    [index : CompilerIrRepresentationIndex initial]
    ;; Group evidence is complete before positive one-word evidence is
    ;; admitted. Thus an ordinary occurrence of a real group can never
    ;; conflict with its Pack/signature, while genuinely contradictory
    ;; group observations remain explicit Unknown. TypeLisp externs require
    ;; positive layout/signature evidence before ordinary occurrences can
    ;; imply one word; a missing layout stays Unknown through that pass.
    (compiler-ir-representation-collect-group-functions!
      type-segment-bases
      (&mut index)
      functions)
    (compiler-ir-representation-collect-one-externs!
      type-segment-bases
      true
      (&mut index)
      externs)
    (let
      [storage : CompilerIrReturnStorageIndex
        (compiler-ir-return-storage-index-build
          type-segment-bases
          functions
          externs)]
      (compiler-ir-representation-collect-one-globals!
        type-segment-bases
        (&mut index)
        globals)
      (compiler-ir-representation-collect-one-functions!
        type-segment-bases
        (&mut index)
        functions)
      (compiler-ir-representation-collect-one-externs!
        type-segment-bases
        false
        (&mut index)
        externs)
      (CompilerIrRepresentationIndex
        index.word-counts
        index.class-masks
        index.stable-word-masks
        unit
        unit
        storage
        (Empty)))))

;; `initial` carries the layout-derived group facts lowering preserved before
;; it retired the typecheck caches (#8532).
(define (compiler-ir-representation-index-with-authority
  [pools : ast.AstNodePoolContext]
  [interns : (& interns ci.InternCompatState)]
  [target : i64]
  [program : (& program CompilerIrProgram)]
  [initial : CompilerIrRepresentationIndex]) : CompilerIrRepresentationIndex
  (match program
    [(CompilerIrProgram.Program globals functions externs authority)
      (let
        ;; Establish owner validity before the nominal representation walk can
        ;; follow any type IDs belonging to a captured program.
        [storage : CompilerIrReturnStorageIndex
          (compiler-ir-return-storage-index-authorized
            pools
            interns
            target
            functions
            externs
            authority)]
        [base : CompilerIrRepresentationIndex
          (if (= (string.string-length storage.problem) 0)
            (compiler-ir-representation-index-build
              (ast.ast-node-pool-context-type-segment-bases pools)
              globals
              functions
              externs
              initial)
            (compiler-ir-representation-index-empty))]
        (CompilerIrRepresentationIndex
          base.word-counts
          base.class-masks
          base.stable-word-masks
          unit
          unit
          storage
          (Empty)))]))

;; Test support: a descriptor's rendering without its generated callee name,
;; the one part a test cannot spell: "<backend> lanes N [...] index ... result".
(define (compiler-ir-test-spmd-private-abi-shape
  [abi : (& CompilerIrSpmdPrivateAbi)]) : String
  (let
    [text : String
      (compiler-ir-spmd-private-abi-render
        (cis.InternStructuralSessionHandle 0)
        (ast.ast-node-pool-reader-type-segment-bases)
        abi)]
    [length : i64 (string.string-length text)]
    [index : i64 0]
    [spaces : i64 0]
    (while (and (< spaces 2) (< index length))
      (if (= (string.string-ref text index) ' ')
        (+= spaces 1)
        unit)
      (+= index 1))
    (string.substring text index (- length index))))

;; Test support: the shapes of every private helper in `functions`, in function order,
;; separated by " | ".
(define (compiler-ir-test-spmd-private-abi-shapes
  [functions : (& CompilerIrFunctionSeq)]) : String
  (let
    [out : String ""]
    (for [index (iterator.range 0 functions.len)]
      (match (compiler-ir-function-seq-borrow functions index)
        [(Function _ _ _ _ _ function-abi _)
          (match function-abi
            [(Ordinary) unit]
            [(ReturnStorage _) unit]
            [(SpmdPrivate private-box)
              (let
                [separator : String
                  (if (= (string.string-length out) 0)
                    ""
                    " | ")]
                (set!
                  out
                  (str_cat.str-cat
                    out
                    separator
                    (compiler-ir-test-spmd-private-abi-shape
                      (& (deref private-box))))))])]))
    out))

;; Test support: the private SPMD ABI a helper called with exactly `args` and
;; `result` would have, with each physical parameter typed as its source type
;; and no index mapping.
(define (compiler-ir-test-spmd-private-abi
  [callee : i64]
  [backend : CompilerIrSpmdBackend]
  [lanes : i64]
  [args : (& CompilerIrSpmdCallArgSeq)]
  [result : (& CompilerIrSpmdCallResult)]) : CompilerIrSpmdPrivateAbi
  (let
    [params : CompilerIrSpmdPrivateParamSeq
      (compiler-ir-spmd-private-param-seq-with-capacity (+ args.len 1))]
    (compiler-ir-spmd-private-param-seq-push!
      (&mut params)
      (CompilerIrSpmdPrivateParam.Param 0 (ActiveMask) (Bool)))
    (for [index (iterator.range 0 args.len)]
      (match (& (array-ref args.slots index))
        [(Arg class _ ty)
          (compiler-ir-spmd-private-param-seq-push!
            (&mut params)
            (CompilerIrSpmdPrivateParam.Param
              (+ index 1)
              (Source
                index
                (compiler-ir-clone-spmd-value-class class)
                (deref (& ty)))
              (deref (& ty))))]))
    (CompilerIrSpmdPrivateAbi
      (V1)
      callee
      backend
      lanes
      params
      (None)
      (match result
        [(Unit) (Unit)]
        [(Value _ class ty)
          (Value (compiler-ir-clone-spmd-value-class class) (deref (& ty)))]))))

;; Test support: a same-program SPMD call carrying the descriptor
;; `compiler-ir-test-spmd-private-abi` derives from its own payload.
(define (compiler-ir-test-spmd-private-call
  [callee : i64]
  [backend : CompilerIrSpmdBackend]
  [lanes : i64]
  [active-mask : (& CompilerIrValue)]
  [args : (& CompilerIrSpmdCallArgSeq)]
  [result : (& CompilerIrSpmdCallResult)]) : CompilerIrInstr
  (let
    [abi : CompilerIrSpmdPrivateAbi
      (compiler-ir-test-spmd-private-abi
        callee
        (compiler-ir-clone-spmd-backend backend)
        lanes
        args
        result)]
    (ir-instr-spmd-call-with-origin
      callee
      backend
      lanes
      (deref active-mask)
      (clone-compiler-ir-spmd-call-arg-seq args)
      (clone-compiler-ir-spmd-call-result result)
      (compiler-ir-spmd-call-origin-private abi))))

;; --- debug type graph (#8237) ----------------------------------------------
;; Under debug info, lowering records one target-independent graph of the
;; types a debug binding can have, with every layout the DWARF and CodeView
;; emitters need, so neither reconstructs a layout or asks the typechecker.
;; Node ids are dense, in first-reach order from the roots, and a parent always
;; precedes its children. A nominal type reached again while its own layout is
;; still being built is referenced through a `forward` node, so the graph has
;; no cycle. A node's members are contiguous: a struct or tuple lists its
;; fields; an enum lists each variant as a header (type -1, variant = its tag,
;; offset -1) followed by that variant's payload fields.
;;
;; Kinds and what `target`/`count` mean:
;; - scalar: an integer, float, bool, char or zero-sized unit/never.
;; - struct, tuple: inline fields; `register-words` is 1 or 2 when the value
;;   travels in one register or a register pair.
;; - enum: an i64 tag at offset 0 (`target` is its node), `count` variants;
;;   a variant's tag value is its declaration index.
;; - array: `count` inline elements of `target`.
;; - pointer: 8 bytes addressing a `target` value (Box, Ptr, and references
;;   other than the views below). A borrow of str points to a String descriptor.
;; - view: 16 bytes {data@0, len@8} over `target` elements: `(& (Slice T))`
;;   and `(& bytes)`, DynArray, and String. String records both typed fields
;;   and travels as a register pair.
;; - function: an 8-byte code pointer; forward: the nominal `target`;
;;   opaque: a type with no runtime layout.
(define compiler-debug-type-scalar : i64
  0)
(define compiler-debug-type-struct : i64
  1)
(define compiler-debug-type-tuple : i64
  2)
(define compiler-debug-type-enum : i64
  3)
(define compiler-debug-type-array : i64
  4)
(define compiler-debug-type-pointer : i64
  5)
(define compiler-debug-type-view : i64
  6)
(define compiler-debug-type-function : i64
  7)
(define compiler-debug-type-forward : i64
  8)
(define compiler-debug-type-opaque : i64
  9)

;; A function's physical parameter order, recorded before ABI lowering
;; erases source types. Nonnegative entries identify nodes in the debug type
;; graph. Hidden parameters use -1 and separate source storage uses -2.
(defenum CompilerDebugFormals
  (None)
  (Table ir_debug_formal_map.Map))

(define (compiler-debug-formals-add
  [formals : CompilerDebugFormals]
  [function : i64]
  [types : (__tl_dyn-array i64)]) : CompilerDebugFormals
  (let
    [map
      (match formals
        [(None) (ir_debug_formal_map.new)]
        [(Table map) map])]
    (ir_debug_formal_map.insert-ref!
      (&mut map)
      function
      (CompilerDebugFormalTypes types))
    (Table map)))

(define (compiler-debug-formals-lookup
  [formals : (& CompilerDebugFormals)]
  [function : i64]) : (__tl_dyn-array i64)
  (match formals
    [(Table map)
      (match (ir_debug_formal_map.get map function)
        [(LookupFound types) types.items]
        [(LookupMissing) (__tl_make-array i64 0)])]
    [(None) (__tl_make-array i64 0)]))

(defstruct CompilerDebugTypeNode
  (kind i64)
  (name String)
  (size i64)
  (align i64)
  (target i64)
  (count i64)
  (register-words i64)
  (first-member i64)
  (member-count i64))

(defstruct CompilerDebugTypeMember
  (variant i64)
  (name String)
  (name-id i64)
  (type i64)
  (offset i64))

(defstruct CompilerDebugTypeGraph
  (nodes (__tl_dyn-array CompilerDebugTypeNode))
  (node-count i64)
  (members (__tl_dyn-array CompilerDebugTypeMember))
  (member-count i64))

;; Coordinates refer to the IR emitted by lowering, before any pass can
;; renumber variables or change blocks. An instruction index is a boundary
;; (the number of instructions already emitted into that block).
(defstruct CompilerDebugPoint
  (block i64)
  (index i64))

(defenum CompilerDebugScopeKind
  (Function)
  (Lambda)
  (Let)
  (MatchArm))

(defenum CompilerDebugLocation
  (Value i64)
  (Address i64)
  (Moved))

(defenum CompilerDebugRecord
  (Enter
    i64
    CompilerDebugScopeKind
    i64
    CompilerDebugPoint
    CompilerMaybeSourceLocation)
  (Exit i64 CompilerDebugPoint)
  (Binding i64 String i64 i64 CompilerMaybeSourceLocation)
  (Location i64 CompilerDebugPoint CompilerDebugLocation))

;; Row indices are job-local identities. Scope and binding IDs occupy
;; separate rows even when two source names use the same physical IR var.
(defstruct CompilerDebugBindings
  (slots (__tl_dyn-array CompilerDebugRecord))
  (len i64))

(define (compiler-debug-bindings-empty) : CompilerDebugBindings
  (CompilerDebugBindings (__tl_make-array CompilerDebugRecord 0) 0))

(define (compiler-debug-record-copy [record : (& CompilerDebugRecord)]) : CompilerDebugRecord
  (match record
    [(Enter parent kind function point source)
      (Enter parent kind function point source)]
    [(Exit scope point) (Exit scope point)]
    [(Binding scope spelling type-id param source)
      (Binding scope (string.copy (& spelling)) type-id param source)]
    [(Location binding point location) (Location binding point location)]))

(define (compiler-debug-bindings-push!
  [bindings : (&mut bindings CompilerDebugBindings)]
  [record : CompilerDebugRecord]) : i64
  (let
    [index : i64 bindings.len]
    (when
      (>= index (array-length bindings.slots))
      (let
        [grown : (__tl_dyn-array CompilerDebugRecord)
          (__tl_make-array CompilerDebugRecord (+ 32 (* 2 index)))]
        (for [old (iterator.range 0 index)]
          (set!
            (array-ref grown old)
            (compiler-debug-record-copy (& (array-ref bindings.slots old)))))
        (set! bindings.slots grown)))
    (set! (array-ref bindings.slots index) record)
    (set! bindings.len (+ index 1))
    index))

(define (compiler-debug-point-render [point : CompilerDebugPoint]) : String
  (str_cat.str-cat
    (compiler-ir-label-text point.block)
    ":"
    (string.int->string point.index)))

(define (compiler-debug-source-render [source : CompilerMaybeSourceLocation]) : String
  (match source
    [(No) "unknown"]
    [(Some loc)
      (str_cat.str-cat
        (string.int->string loc.path-id)
        ":"
        (string.int->string (cast loc.span.start-line : i64))
        ":"
        (string.int->string (cast loc.span.start-col : i64))
        "-"
        (string.int->string (cast loc.span.end-line : i64))
        ":"
        (string.int->string (cast loc.span.end-col : i64)))]))

(define (compiler-debug-scope-kind-render [kind : CompilerDebugScopeKind]) : String
  (match kind
    [(Function) "function"]
    [(Lambda) "lambda"]
    [(Let) "let"]
    [(MatchArm) "match-arm"]))

(define (compiler-debug-location-render [location : CompilerDebugLocation]) : String
  (match location
    [(Value var) (str_cat.str-cat "value %" (string.int->string var))]
    [(Address var) (str_cat.str-cat "address %" (string.int->string var))]
    [(Moved) "moved"]))

(defstruct CompilerDebugPointBounds
  (functions ir_i64_i64_map.Map)
  (blocks (__tl_dyn-array ir_i64_i64_map.Map)))

(define (compiler-debug-block-bounds [blocks : (& CompilerIrBlockList)]) : ir_i64_i64_map.Map
  (match blocks
    [(Array seq)
      (let
        [n : i64 (compiler-ir-block-seq-count seq)]
        [bounds : ir_i64_i64_map.Map
          (ir_i64_i64_map.with-capacity (+ (* n 2) 1))]
        (for [i (iterator.range 0 n)]
          (match (compiler-ir-block-seq-borrow seq i)
            [(Block label instrs)
              (ir_i64_i64_map.insert-ref!
                (&mut bounds)
                label
                (compiler-ir-instr-seq-count instrs))]))
        bounds)]))

(define (compiler-debug-point-bounds
  [program : (& CompilerIrProgram)]
  [enabled? : bool]) : CompilerDebugPointBounds
  (match program
    [(Program _ functions _ _)
      (let
        [n : i64
          (if enabled?
            functions.len
            0)]
        [symbols : ir_i64_i64_map.Map
          (ir_i64_i64_map.with-capacity (+ (* n 2) 1))]
        [blocks : (__tl_dyn-array ir_i64_i64_map.Map)
          (__tl_make-array ir_i64_i64_map.Map n)]
        (for [i (iterator.range 0 n)]
          (match (compiler-ir-function-seq-borrow functions i)
            [(Function symbol _ _ _ body _ _)
              (ir_i64_i64_map.insert-ref! (&mut symbols) symbol i)
              (set! (array-ref blocks i) (compiler-debug-block-bounds body))]))
        (CompilerDebugPointBounds symbols blocks))]))

;; The block label and instruction boundary must exist in the function
;; being printed. Labels such as entry are shared by different functions.
(define (compiler-debug-point-valid?
  [bounds : (& CompilerDebugPointBounds)]
  [function : i64]
  [point : CompilerDebugPoint]) : bool
  (let
    [i : i64 (ir_i64_i64_map.get-value-or (& bounds.functions) function -1)]
    (and
      (>= i 0)
      (>= point.index 0)
      (<=
        point.index
        (ir_i64_i64_map.get-value-or
          (& (array-ref bounds.blocks i))
          point.block
          -1)))))

(define (compiler-debug-scope-function
  [bindings : (& CompilerDebugBindings)]
  [scope : i64]) : i64
  (if (>= scope 0)
    (match (& (array-ref bindings.slots scope))
      [(Enter _ _ function _ _) function]
      [_ -1])
    -1))

(define (compiler-debug-bindings-render
  [bindings : (& bindings CompilerDebugBindings)]
  [graph : (& graph CompilerDebugTypeGraph)]
  [program : (& CompilerIrProgram)]
  [lowered-coordinates? : bool])
  (:cold) : String
  (let
    [bounds : CompilerDebugPointBounds
      (compiler-debug-point-bounds program lowered-coordinates?)]
    [buf : text_buf.TextBuf
      (text_buf.append
        (text_buf.empty)
        (if lowered-coordinates?
          "\ndebug-bindings v1 locations=lowered\n"
          "\ndebug-bindings v1 locations=unknown\n"))]
    (for [index (iterator.range 0 bindings.len)]
      (let
        [id : String (string.int->string index)]
        [row : String
          (match (& (array-ref bindings.slots index))
            [(Enter parent kind function point source)
              (str_cat.str-cat
                "  scope "
                id
                " "
                (compiler-debug-scope-kind-render kind)
                " parent="
                (string.int->string parent)
                " function=@"
                (compiler-ir-symbol-text function)
                " source="
                (compiler-debug-source-render source)
                (if (compiler-debug-point-valid? (& bounds) function point)
                  (str_cat.str-cat " at=" (compiler-debug-point-render point))
                  "")
                "\n")]
            [(Exit scope point)
              (if lowered-coordinates?
                (str_cat.str-cat
                  "  end "
                  (string.int->string scope)
                  (if (compiler-debug-point-valid?
                    (& bounds)
                    (compiler-debug-scope-function bindings scope)
                    point)
                    (str_cat.str-cat " at=" (compiler-debug-point-render point))
                    "")
                  "\n")
                "")]
            [(Binding scope name type-id param source)
              (let
                [type-name : String
                  (if (and (>= type-id 0) (< type-id graph.node-count))
                    (string.copy (& (array-ref graph.nodes type-id).name))
                    "unknown")]
                (str_cat.str-cat
                  "  binding "
                  id
                  " scope="
                  (string.int->string scope)
                  " name="
                  (string.copy (& name))
                  " type=t"
                  (string.int->string type-id)
                  "("
                  type-name
                  ") param="
                  (string.int->string param)
                  " source="
                  (compiler-debug-source-render source)
                  "\n"))]
            [(Location binding point location)
              (match (& (array-ref bindings.slots binding))
                [(Binding scope _ _ _ _)
                  (if (compiler-debug-point-valid?
                    (& bounds)
                    (compiler-debug-scope-function bindings scope)
                    point)
                    (str_cat.str-cat
                      "  location "
                      (string.int->string binding)
                      " at="
                      (compiler-debug-point-render point)
                      " "
                      (compiler-debug-location-render location)
                      "\n")
                    "")]
                [_ ""])])]
        (set! buf (text_buf.append buf row))))
    (text_buf.render buf)))

(define (compiler-debug-type-graph-empty) : CompilerDebugTypeGraph
  (CompilerDebugTypeGraph
    (__tl_make-array CompilerDebugTypeNode 0)
    0
    (__tl_make-array CompilerDebugTypeMember 0)
    0))

;; Append NODE and return its id.
(define (compiler-debug-type-graph-push-node!
  [graph : (&mut graph CompilerDebugTypeGraph)]
  [node : CompilerDebugTypeNode]) : i64
  (let
    [id : i64 graph.node-count]
    (when
      (>= id (array-length graph.nodes))
      (let
        [grown : (__tl_dyn-array CompilerDebugTypeNode)
          (__tl_make-array CompilerDebugTypeNode (+ 16 (* 2 id)))]
        (for [index (iterator.range 0 id)]
          (set!
            (array-ref grown index)
            (replace!
              (array-ref graph.nodes index)
              (CompilerDebugTypeNode 0 "" 0 0 0 0 0 0 0))))
        (set! graph.nodes grown)))
    (set! (array-ref graph.nodes id) node)
    (set! graph.node-count (+ id 1))
    id))

(define (compiler-debug-type-graph-set-node!
  [graph : (&mut graph CompilerDebugTypeGraph)]
  [id : i64]
  [node : CompilerDebugTypeNode]) : unit
  (set! (array-ref graph.nodes id) node))

(define (compiler-debug-type-graph-push-member!
  [graph : (&mut graph CompilerDebugTypeGraph)]
  [member : CompilerDebugTypeMember]) : unit
  (let
    [index : i64 graph.member-count]
    (when
      (>= index (array-length graph.members))
      (let
        [grown : (__tl_dyn-array CompilerDebugTypeMember)
          (__tl_make-array CompilerDebugTypeMember (+ 16 (* 2 index)))]
        (for [copy (iterator.range 0 index)]
          (set!
            (array-ref grown copy)
            (replace!
              (array-ref graph.members copy)
              (CompilerDebugTypeMember 0 "" 0 0 0))))
        (set! graph.members grown)))
    (set! (array-ref graph.members index) member)
    (set! graph.member-count (+ index 1))))

(define (compiler-debug-type-kind-name [kind : i64]) : String
  (cond
    [(= kind compiler-debug-type-scalar) "scalar"]
    [(= kind compiler-debug-type-struct) "struct"]
    [(= kind compiler-debug-type-tuple) "tuple"]
    [(= kind compiler-debug-type-enum) "enum"]
    [(= kind compiler-debug-type-array) "array"]
    [(= kind compiler-debug-type-pointer) "pointer"]
    [(= kind compiler-debug-type-view) "view"]
    [(= kind compiler-debug-type-function) "function"]
    [(= kind compiler-debug-type-forward) "forward"]
    [else "opaque"]))

;; One line per node and per member, deterministic for golden tests:
;; `tN kind name size=S align=A [target=tM] [count=C] [regs=R]`, then
;; `  .field tM @offset` or `  variant name =tag` / `    .index tM @offset`.
(define (compiler-debug-type-graph-render
  [graph : (& graph CompilerDebugTypeGraph)]) : String
  (let
    [buf : text_buf.TextBuf
      (text_buf.append
        (text_buf.empty)
        (str_cat.str-cat
          "debug-types v1 nodes="
          (string.int->string graph.node-count)
          "\n"))]
    (for [id (iterator.range 0 graph.node-count)]
      (let
        [node (& (array-ref graph.nodes id))]
        (set!
          buf
          (text_buf.append
            buf
            (str_cat.str-cat
              "t"
              (string.int->string id)
              " "
              (compiler-debug-type-kind-name node.kind)
              " "
              (& node.name)
              " size="
              (string.int->string node.size)
              " align="
              (string.int->string node.align)
              (if (>= node.target 0)
                (str_cat.str-cat " target=t" (string.int->string node.target))
                "")
              (if (>= node.count 0)
                (str_cat.str-cat " count=" (string.int->string node.count))
                "")
              (if (> node.register-words 0)
                (str_cat.str-cat
                  " regs="
                  (string.int->string node.register-words))
                "")
              "\n")))
        (for [member
          (iterator.range
            node.first-member
            (+ node.first-member node.member-count))]
          (let
            [row (& (array-ref graph.members member))]
            (set!
              buf
              (text_buf.append
                buf
                (if (< row.type 0)
                  (str_cat.str-cat
                    "  variant "
                    (& row.name)
                    " ="
                    (string.int->string row.variant)
                    "\n")
                  (str_cat.str-cat
                    (if (< row.variant 0)
                      "  ."
                      "    .")
                    (& row.name)
                    " t"
                    (string.int->string row.type)
                    " @"
                    (string.int->string row.offset)
                    "\n"))))))))
    (text_buf.render buf)))

;; Whether `instr` is a call that never comes back, by its result type. Nothing in
;; this activation runs after it, so nothing here sees what the callee writes. The
;; callee itself can still read whatever was written before.
(define (compiler-ir-instr-never-returns? [instr : (& instr CompilerIrInstr)]) : bool
  (match instr
    [(Call _ _ _ ty) (ir-type-never? ty)]
    [(TailCall _ _ (Never)) true]
    [(CallIndirect payload)
      (match (& payload.ty)
        [(ast.AstType.Never) true]
        [_ false])]
    [(CallIndirectC payload)
      (match (compiler-ir-c-call-result payload)
        [(ast.AstType.Never) true]
        [_ false])]
    [_ false]))

;; The late trap block of a TotalEnumSwitch, as the optimizer makes it:
;; `call tl_oob_abort : unit; jump self`. It is a case of its own, and no call that
;; `compiler-ir-instr-never-returns?` knows: with a `never` call it would be no loop,
;; and the register allocator plans a function with one more loop differently.
(define (compiler-ir-total-switch-trap-instrs?
  [instrs : (& instrs CompilerIrInstrSeq)]
  [label : i64]) : bool
  (and
    (= instrs.len 2)
    (match (& (array-ref instrs.slots 0))
      [(Call _ name _ _) (cbi.compiler-builtin-backend-tl-oob-abort-id? name)]
      [_ false])
    (match (& (array-ref instrs.slots 1))
      [(Jump target) (= target label)]
      [_ false])))

;; The instructions that end a block: control never reaches an instruction
;; after one, and every block ends in exactly one.
(define (compiler-ir-instr-terminator? [instr : (& instr CompilerIrInstr)]) : bool
  (match instr
    [(or (Jump _) (Branch _ _ _) (TotalEnumBranch _ _ _) (Return _)
         (TailCall _ _ _) (TailCallIndirect _ _ _) (Switch _ _ _ _ _)
         (TotalEnumSwitch _ _ _ _ _))
      true]
    [_ (compiler-ir-instr-never-returns? instr)]))

;; Canonical IR-level CFG coldness analysis shared by the optimizer and backend.
;; Least fixed point over direct calls/tail calls to `is_cold` functions/externs
;; and proven terminal aborts, propagating backward to predecessors whose every
;; successor is cold.
(define (compiler-ir-cold-stamp) : i64
  (+
    (* (ci.intern-generation) 8589934592)
    (+ (ci.intern-pool-len) (ci.intern-generated-count))
    (compiler-ir-symbol-count-value)))

(define (compiler-ir-cold-ready? [cold : (& ir_i64_i64_map.Map)]) : bool
  (= (ir_i64_i64_map.get-value-or cold -1234 -1) (compiler-ir-cold-stamp)))

(define (ir-cold-seed-id! [out : (&mut ir_i64_i64_map.Map)] [id : i64]) : unit
  (ir_i64_i64_map.insert-ref! out id 1))

(define (ir-cold-seed-name! [out : (&mut ir_i64_i64_map.Map)] [raw : String]) : unit
  (match (ci.intern-lookup (string.copy (& raw)))
    [(InternLookupFound id) (ir_i64_i64_map.insert-ref! out id 1)]
    [_ unit])
  (match (ci.intern-generated-canonical-lookup (string.copy (& raw)))
    [(InternLookupFound id) (ir_i64_i64_map.insert-ref! out id 1)]
    [_ unit])
  (compiler-ir-symbol-seed!)
  (ir_i64_i64_map.insert-ref! out (compiler-ir-symbol-lookup raw) 1))

(define (compiler-ir-cold-callees-build
  [functions : (& CompilerIrFunctionSeq)]
  [externs : (& CompilerIrExternSeq)]) : ir_i64_i64_map.Map
  (let
    [fcount : i64 (compiler-ir-function-seq-count functions)]
    [ecount : i64 (compiler-ir-extern-seq-count externs)]
    [found : i64 0]
    (for [i (iterator.range 0 fcount)]
      (match (compiler-ir-function-seq-borrow functions i)
        [(Function _ _ _ _ _ _ cold?) (when cold? (+= found 1))]))
    (for [i (iterator.range 0 ecount)]
      (match (compiler-ir-extern-seq-borrow externs i)
        [(Extern _ _ _ _ _ _ _ _ _ _ _ cold?) (when cold? (+= found 1))]))
    (if (= found 0)
      (ir_i64_i64_map.with-capacity 0)
      (let
        [out : ir_i64_i64_map.Map
          (ir_i64_i64_map.with-capacity (+ (* found 2) 1))]
        (for [i (iterator.range 0 fcount)]
          (match (compiler-ir-function-seq-borrow functions i)
            [(Function name _ _ _ _ _ cold?)
              (when cold? (ir_i64_i64_map.insert-ref! (&mut out) name 1))]))
        (for [i (iterator.range 0 ecount)]
          (match (compiler-ir-extern-seq-borrow externs i)
            [(Extern name _ _ _ _ link _ _ _ _ _ cold?)
              ;; A module's own declaration of a runtime trap has its own
              ;; callee identity; only its link says that it is the trap.
              (when
                (or cold? (compiler-ir-runtime-control-flow-id? link))
                (ir_i64_i64_map.insert-ref! (&mut out) name 1))]))
        (ir-cold-seed-id! (&mut out) cbi.compiler-builtin-id-tl-abort-label)
        (ir-cold-seed-id! (&mut out) cbi.compiler-builtin-id-tl-oob-abort)
        (ir-cold-seed-id! (&mut out) cbi.compiler-builtin-id-tl-div-abort)
        (ir-cold-seed-id! (&mut out) cbi.compiler-builtin-id-tl-shift-abort)
        (ir-cold-seed-name! (&mut out) "tl_oob_abort")
        (ir-cold-seed-name! (&mut out) "tl_div_abort")
        (ir-cold-seed-name! (&mut out) "tl_shift_abort")
        (ir-cold-seed-name! (&mut out) ".L_tl_abort")
        (ir-cold-seed-name! (&mut out) "stdlib/io.tl::stdlib.io/panic")
        (ir-cold-seed-name! (&mut out) "stdlib\\io.tl::stdlib.io/panic")
        (ir-cold-seed-name! (&mut out) "stdlib.io/panic")
        (ir-cold-seed-name! (&mut out) "_tl_stdlib_io_stdlib_io_panic")
        (ir_i64_i64_map.insert-ref! (&mut out) -1234 (compiler-ir-cold-stamp))
        out))))

(define (compiler-ir-cold-abort-callee? [cname : i64]) : bool
  (or
    (compiler-ir-runtime-control-flow-id? cname)
    (let
      [text : String (compiler-ir-symbol-text cname)]
      (or
        (string.eq (& text) "tl_oob_abort")
        (string.eq (& text) "tl_div_abort")
        (string.eq (& text) "tl_shift_abort")
        (string.eq (& text) ".L_tl_abort")
        (string.eq (& text) "stdlib/io.tl::stdlib.io/panic")
        (string.eq (& text) "stdlib\\io.tl::stdlib.io/panic")
        (string.eq (& text) "stdlib.io/panic")
        (string.eq (& text) "_tl_stdlib_io_stdlib_io_panic")))))

(define (compiler-ir-cold-callee-seed?
  [cname : i64]
  [cold : (& ir_i64_i64_map.Map)]
  [ready? : bool]) : bool
  (or
    (and (>= cname 0) (not ready?) (compiler-ir-cold-abort-callee? cname))
    (and (>= cname 0) (ir_i64_i64_map.contains? cold cname))))

(define (compiler-ir-block-cold-seed?
  [instrs : (& CompilerIrInstrSeq)]
  [cold : (& ir_i64_i64_map.Map)]
  [ready? : bool]) : bool
  (let
    [m : i64 (compiler-ir-instr-seq-count instrs)]
    (for [j (iterator.range 0 m)]
      (let
        [instr (compiler-ir-instr-seq-borrow instrs j)]
        (when
          (match (& instr)
            [(Call _ cname _ _)
              (compiler-ir-cold-callee-seed? cname cold ready?)]
            [(TailCall cname _ _)
              (compiler-ir-cold-callee-seed? cname cold ready?)]
            [(CallCAbiStoreResult payload-box)
              (compiler-ir-cold-callee-seed?
                (deref payload-box).name
                cold
                ready?)]
            [_ false])
          (return true))))
    false))

(define (compiler-ir-cold-target-is-cold?
  [label : i64]
  [label-idx : (& ir_i64_i64_map.Map)]
  [cold : (& (__tl_dyn-array bool))]) : bool
  (let
    [idx : i64 (ir_i64_i64_map.get-value-or label-idx label -1)]
    (and (>= idx 0) (array-ref cold idx))))

(define (compiler-ir-cold-switch-cases-all-cold?
  [cases : (& CompilerIrSwitchCaseSeq)]
  [label-idx : (& ir_i64_i64_map.Map)]
  [cold : (& (__tl_dyn-array bool))]) : bool
  (for [k (iterator.range 0 cases.len)]
    (match (compiler-ir-switch-case-seq-borrow cases k)
      [(Case _ target)
        (unless
          (compiler-ir-cold-target-is-cold? target label-idx cold)
          (return false))]))
  true)

(define (compiler-ir-block-all-succs-cold?
  [instrs : (& CompilerIrInstrSeq)]
  [label-idx : (& ir_i64_i64_map.Map)]
  [cold : (& (__tl_dyn-array bool))]) : bool
  (let
    [m : i64 (compiler-ir-instr-seq-count instrs)]
    (if (= m 0)
      false
      (match (compiler-ir-instr-seq-borrow instrs (- m 1))
        [(Jump target) (compiler-ir-cold-target-is-cold? target label-idx cold)]
        [(or (Branch _ t f) (TotalEnumBranch _ t f))
          (and
            (compiler-ir-cold-target-is-cold? t label-idx cold)
            (compiler-ir-cold-target-is-cold? f label-idx cold))]
        [(Switch _ _ cases default-label _)
          (and
            (compiler-ir-cold-target-is-cold? default-label label-idx cold)
            (compiler-ir-cold-switch-cases-all-cold? cases label-idx cold))]
        [(TotalEnumSwitch _ _ cases default-label trap-label)
          (and
            (compiler-ir-cold-target-is-cold? default-label label-idx cold)
            (compiler-ir-cold-switch-cases-all-cold? cases label-idx cold)
            (if (compiler-ir-label-some? trap-label)
              (compiler-ir-cold-target-is-cold? trap-label label-idx cold)
              true))]
        [_ false]))))

(define (compiler-ir-cold-block-labels
  [blocks : (& CompilerIrBlockList)]
  [cold-callees : (& ir_i64_i64_map.Map)]) : (__tl_dyn-array i64)
  (match blocks
    [(Array seq)
      (let
        [n : i64 (compiler-ir-block-seq-count seq)]
        [seeded? : bool (compiler-ir-cold-ready? cold-callees)]
        [cold : (__tl_dyn-array bool) (__tl_make-array bool 0)]
        [cold-count : i64 0]
        (for [i (iterator.range 0 n)]
          (match (compiler-ir-block-seq-borrow seq i)
            [(Block _ instrs)
              (when
                (compiler-ir-block-cold-seed? instrs cold-callees seeded?)
                (when (= cold-count 0) (set! cold (__tl_make-array bool n)))
                (set! (array-ref cold i) true)
                (+= cold-count 1))]))
        (if (= cold-count 0)
          (__tl_make-array i64 0)
          (let
            [label-idx : ir_i64_i64_map.Map
              (ir_i64_i64_map.with-capacity (+ (* n 2) 1))]
            [changed? : bool true]
            (for [i (iterator.range 0 n)]
              (match (compiler-ir-block-seq-borrow seq i)
                [(Block label _)
                  (ir_i64_i64_map.insert-ref! (&mut label-idx) label i)]))
            (while changed?
              (set! changed? false)
              (let
                [i : i64 (- n 1)]
                (while (>= i 0)
                  (when
                    (not (array-ref cold i))
                    (match (compiler-ir-block-seq-borrow seq i)
                      [(Block _ instrs)
                        (when
                          (compiler-ir-block-all-succs-cold?
                            instrs
                            (& label-idx)
                            (& cold))
                          (set! (array-ref cold i) true)
                          (+= cold-count 1)
                          (set! changed? true))]))
                  (-= i 1))))
            (let
              [out : (__tl_dyn-array i64) (__tl_make-array i64 cold-count)]
              [write : i64 0]
              (for [i (iterator.range 0 n)]
                (when
                  (array-ref cold i)
                  (match (compiler-ir-block-seq-borrow seq i)
                    [(Block label _)
                      (set! (array-ref out write) label)
                      (+= write 1)])))
              out))))]))

(define (compiler-ir-cold-block-label-set
  [blocks : (& CompilerIrBlockList)]
  [cold-callees : (& ir_i64_i64_map.Map)]) : ir_i64_i64_map.Map
  (let
    [labels : (__tl_dyn-array i64)
      (compiler-ir-cold-block-labels blocks cold-callees)]
    [count : i64 (array-length (& labels))]
    (if (= count 0)
      (ir_i64_i64_map.with-capacity 0)
      (let
        [out : ir_i64_i64_map.Map
          (ir_i64_i64_map.with-capacity (+ (* count 2) 1))]
        (for [i (iterator.range 0 count)]
          (ir_i64_i64_map.insert-ref! (&mut out) (array-ref labels i) 1))
        out))))