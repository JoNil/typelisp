;; compiler_symbols.tl - Top-level compiler symbol table over AstProgram.
;;
;; Handles are packed as kind * stride + declaration index, where index is the
;; source-order position among supported declarations. Import declarations have
;; no top-level symbol name here and do not consume an index.
(import stdlib.iterator)
(import stdlib.str_cat_runtime as str_cat)
(import stdlib.io)
(import stdlib.arena)
(import compiler_builtin_ids as cbi)
(import compiler_parse_core as parser)
(import compiler_ast_types as ast)
(import compiler_diagnostic as cdiag)
(import compiler_intern as ci)
(import compiler_owned_view as owned_view)
(import sym_i64_env)
(import stdlib.string)
(import stdlib.option)
(import (option.option i64) as option_i64)

;; Top-level and registry symbol keys are non-negative intern/composite ids.
;; Store key+1 so a zero-filled scalar key array is immediately a valid empty
;; table. One interleaved i64[2 * capacity] array puts each key beside its
;; value (16 B/slot, 4 slots/cache line) so a hit takes one L2d miss instead
;; of two, without the general hashmap's enum-slot initialization pass.
(defstruct CompilerSymbolMap
  (slots (__tl_dyn-array i64))
  (shift i64)
  (len i64)
  (owner u64)
  ;; Read-only aliases share this cell. A copied count cannot hide a mutation.
  (revision (Box u64))
  (presence (MutPtr u64)))

(defstruct CompilerSymbolMapRevision
  (owner u64)
  (revision u64))

;; Serialized identity allocation only; payloads remain with their map owner.
;; Zero is terminal exhaustion and is never accepted as a resolver capability.
(define compiler-symbol-map-next-owner : u64
  (cast 1 : u64))

(define (compiler-symbol-map-new-owner!) : u64
  (if (= compiler-symbol-map-next-owner (cast 18446744073709551615 : u64))
    (cast 0 : u64)
    (let
      [owner : u64 compiler-symbol-map-next-owner]
      (set! compiler-symbol-map-next-owner (+ owner (cast 1 : u64)))
      owner)))

(define (compiler-symbol-map-mutated! [map : (&mut map CompilerSymbolMap)]) : unit
  (let
    [revision : u64 (deref map.revision)]
    (set!
      (deref map.revision)
      (if (or
        (= revision (cast 0 : u64))
        (= revision (cast 18446744073709551615 : u64)))
        (cast 0 : u64)
        (+ revision (cast 1 : u64))))))

(define (compiler-symbol-map-revision [map : (& map CompilerSymbolMap)]) : CompilerSymbolMapRevision
  (CompilerSymbolMapRevision map.owner (deref map.revision)))

(define (compiler-symbol-map-revision-current?
  [map : (& map CompilerSymbolMap)]
  [expected : (& expected CompilerSymbolMapRevision)]) : bool
  ;; Check the LIVE container's owner before touching its revision cell. No
  ;; captured pointer into a retired map is retained in the stamp.
  (and
    (> expected.owner (cast 0 : u64))
    (> expected.revision (cast 0 : u64))
    (= map.owner expected.owner)
    (= (deref map.revision) expected.revision)))

;; Declarations `[base, base + count)` of a table may be `Module name`
;; placeholders, which no other table entry is. `resolve context (index - base)`
;; makes the declaration; the accessors below store it over the placeholder,
;; so every copy of the table sees it.
(defstruct CompilerDeferredDecls
  (base i64)
  (context i64)
  (resolve (-> i64 i64 ast.AstDecl)))

(defenum CompilerSymbols
  (CompilerSymbols
    CompilerSymbolMap
    CompilerSymbolMap
    CompilerSymbolMap
    (__tl_dyn-array ast.AstDecl)
    ;; One allocation with two capacity-sized lanes: effective module owners,
    ;; then physical provenance; then the address of a `CompilerDeferredDecls`,
    ;; or 0. Keeping the sidecars in the existing field preserves TcContext's
    ;; hot pass-by-value width.
    (__tl_dyn-array i64)
    i64))

;; A symbol map is append-only after construction. Its backing allocation
;; identifies one table incarnation, while `generation` observes additions
;; that fit without reallocating. Job-owned lookup caches use both fields so a
;; negative result cannot survive symbol growth or a rebuilt macro view.
(defstruct CompilerSymbolsMapStamp
  (owner i64)
  (generation i64))

(defenum ResultCompilerSymbols
  (:must-use)
  (Ok CompilerSymbols)
  (Err String))

;; Keep the compact String result for symbol-table helpers, but offer a
;; source-facing adapter for callers that have declaration paths. Symbol
;; construction itself is deliberately used by small internal probes too.
(defenum ResultCompilerSymbolsDiagnostic
  (:must-use)
  (Ok CompilerSymbols)
  (Err (Box cdiag.CompilerDiagnostic)))

(defenum CompilerMaybeString
  (CompilerNoString)
  (CompilerSomeString String))

(defenum CompilerOwnerNameComparison
  (Equal)
  (Different)
  (Unresolved))

(defenum CompilerRegistries
  (CompilerRegistries CompilerSymbolMap CompilerSymbolMap i64))

;; The borrowed containers are the LIVE canonical owner cells, kept alive by
;; the caller. Stamps contain values only, never pointers to old revision cells.
(defstruct CompilerResolutionLease
  (:lifetimes context)
  (symbols (& context CompilerSymbols))
  (registries (& context CompilerRegistries))
  (symbol-revision CompilerSymbolMapRevision)
  (field-revision CompilerSymbolMapRevision))

(define (compiler-resolution-lease-capture
  [symbols : (& context CompilerSymbols)]
  [registries : (& context CompilerRegistries)]) : (CompilerResolutionLease
    context)
  (let
    [symbol-revision : CompilerSymbolMapRevision
      (match symbols
        [(CompilerSymbols _ types _ _ _ _) (compiler-symbol-map-revision types)])]
    [field-revision : CompilerSymbolMapRevision
      (match registries
        [(CompilerRegistries _ fields _) (compiler-symbol-map-revision fields)])]
    (CompilerResolutionLease symbols registries symbol-revision field-revision)))

(define (compiler-resolution-lease-current?
  [lease : (& lease (CompilerResolutionLease context))]) : bool
  (and
    (match lease.symbols
      [(CompilerSymbols _ types _ _ _ _)
        (compiler-symbol-map-revision-current? types (& lease.symbol-revision))])
    (match lease.registries
      [(CompilerRegistries _ fields _)
        (compiler-symbol-map-revision-current? fields (& lease.field-revision))])))

(defenum ResultCompilerRegistries
  (:must-use)
  (Ok CompilerRegistries)
  (Err String))

(defenum ResultCompilerRegistriesDiagnostic
  (:must-use)
  (Ok CompilerRegistries)
  (Err (Box cdiag.CompilerDiagnostic)))

;; `build-compiler-symbols-with-paths` is single-threaded and reports its
;; failure immediately to a caller. Retain only the source coordinates for
;; that short handoff: a generated declaration can belong to a reclaimed macro
;; arena before a later diagnostic adapter runs.
(define compiler-symbols-last-error-path : String
  "")
(define compiler-symbols-last-error-span : ast.AstSourceSpan
  (ast.ast-decl-span-fallback))
(define compiler-symbols-last-error-has-span : bool
  false)

(define (compiler-symbols-clear-last-error!) : unit
  (set! compiler-symbols-last-error-path "")
  (set! compiler-symbols-last-error-span (ast.ast-decl-span-fallback))
  (set! compiler-symbols-last-error-has-span false))

;; A macro symbol generation can build this short-lived side channel in a
;; scratch arena, while its caller converts the returned String error into a
;; rich diagnostic only after retiring that arena. Copy the sole allocated
;; field into the caller's active arena before that retirement; the span and
;; flag are scalar values.
(define (compiler-symbols-stabilize-last-error!) : unit
  (set!
    compiler-symbols-last-error-path
    (string.copy (& compiler-symbols-last-error-path))))

(define (compiler-symbols-note-last-error-member-span!
  [span : ast.AstSourceSpan]) : unit
  (let
    [has-span : bool (> (ast.ast-source-span-start-line span) 0)]
    (set! compiler-symbols-last-error-span span)
    (set! compiler-symbols-last-error-has-span has-span)))

(define (compiler-symbols-note-last-error-fallback!
  [decl : (& ast.AstDecl)]
  [path : String]) : unit
  (set! compiler-symbols-last-error-path path)
  (match (parser.compiler-parse-decl-body-span decl)
    [(Some span)
      (set! compiler-symbols-last-error-span span)
      (set! compiler-symbols-last-error-has-span true)]
    [(None)
      (set! compiler-symbols-last-error-span (ast.ast-decl-span-fallback))
      (set! compiler-symbols-last-error-has-span false)]))

;; Whether a failed add has already located its error at a member of DECL (a
;; duplicate variant or field). Only nominal declarations note member spans,
;; and they have no body; the span noted for a definition is its body fallback,
;; which the declaration's origin replaces (#8587).
(define (compiler-symbols-last-error-at-member? [decl : (& ast.AstDecl)]) : bool
  (and
    compiler-symbols-last-error-has-span
    (match (parser.compiler-parse-decl-body-span decl)
      [(Some _) false]
      [(None) true])))

(define (compiler-symbols-note-last-error!
  [origin-key : i64]
  [origin-slot : i64]
  [decl : (& ast.AstDecl)]
  [path : String]) : unit
  (set! compiler-symbols-last-error-path path)
  (match (parser.compiler-parse-decl-origin-span-key-slot
    origin-key
    origin-slot)
    [(Some span)
      (set! compiler-symbols-last-error-span span)
      (set! compiler-symbols-last-error-has-span true)]
    [(None)
      (match (parser.compiler-parse-decl-body-span decl)
        [(Some span)
          (set! compiler-symbols-last-error-span span)
          (set! compiler-symbols-last-error-has-span true)]
        [(None)
          (set! compiler-symbols-last-error-span (ast.ast-decl-span-fallback))
          (set! compiler-symbols-last-error-has-span false)])]))

(define (compiler-symbols-last-error-diagnostic [message : String]) : cdiag.CompilerDiagnostic
  (let
    [diag : cdiag.CompilerDiagnostic
      (if compiler-symbols-last-error-has-span
        (cdiag.compiler-diagnostic-from-ast-span
          (string.copy (& compiler-symbols-last-error-path))
          compiler-symbols-last-error-span
          message)
        (cdiag.compiler-diagnostic-at-start
          (string.copy (& compiler-symbols-last-error-path))
          message))]
    (match (cdiag.compiler-diagnostic-code (& diag))
      [(CompilerDiagnosticSomeString code)
        (cdiag.compiler-diagnostic-with-category
          (& diag)
          (cdiag.compiler-diagnostic-code-category (& code)))]
      [CompilerDiagnosticNoString diag])))

(define (compiler-symbol-kind-value-define) : i64
  1)

(define (compiler-symbol-kind-function-define) : i64
  2)

(define (compiler-symbol-kind-extern) : i64
  3)

(define (compiler-symbol-kind-defenum) : i64
  4)

(define (compiler-symbol-kind-defstruct) : i64
  5)

(define (compiler-symbol-kind-enum-variant) : i64
  6)

(define (compiler-symbol-kind-struct-field) : i64
  7)

(define (compiler-symbol-kind-defmacro) : i64
  8)

(define (compiler-symbol-kind-defdispatch) : i64
  9)

(define (compiler-symbol-kind-struct-cleanup) : i64
  10)

(define (compiler-symbol-kind-enum-cleanup) : i64
  11)

;; A symbol handle is `kind * handle-stride + index`. A registry (member)
;; handle splits the index into `owner-index * child-stride + child-index`.
;; Both ranges are bounded so that no two (kind, owner, child) triples share a
;; handle: child indexes stay below the child stride and owner indexes below
;; handle-stride / child-stride; otherwise a child index past the stride decodes
;; as a child of the next declaration and types a field through the wrong
;; struct. Both strides are powers of two (2^50 and 2^20), so
;; typecheck's frequent handle decoding is shifts and masks rather than
;; multiplications by 64-bit constants.
(define (compiler-symbol-handle-stride) : i64
  1125899906842624)

(define (compiler-registry-child-stride) : i64
  1048576)

;; Owner (declaration) indexes a registry handle can encode.
(define (compiler-registry-owner-limit) : i64
  (/ (compiler-symbol-handle-stride) (compiler-registry-child-stride)))

;; True when a registry handle can encode this owner and child without
;; aliasing another member.
(define (compiler-registry-indexes-encodable?
  [owner-index : i64]
  [child-index : i64]) : bool
  (and
    (>= owner-index 0)
    (< owner-index (compiler-registry-owner-limit))
    (>= child-index 0)
    (< child-index (compiler-registry-child-stride))))

;; Diagnostic for a declaration whose members exceed what a registry handle
;; can encode. Registration reports it before any handle is built.
(define (compiler-registry-limit-message
  [declaration-kind : String]
  [owner-name : String]
  [member-kind : String]
  [owner-index : i64]) : String
  (if (and (>= owner-index 0) (< owner-index (compiler-registry-owner-limit)))
    (str_cat.str-cat
      "symbols: "
      declaration-kind
      " "
      owner-name
      " has more than "
      (string.int->string (compiler-registry-child-stride))
      " "
      member-kind
      "; a struct or enum declares at most "
      (string.int->string (compiler-registry-child-stride))
      " members")
    (str_cat.str-cat
      "symbols: "
      declaration-kind
      " "
      owner-name
      " is beyond the "
      (string.int->string (compiler-registry-owner-limit))
      "-declaration limit for structs and enums")))

(define (compiler-symbol-make-handle [kind : i64] [index : i64]) : i64
  (+ (* kind (compiler-symbol-handle-stride)) index))

(define (compiler-symbol-handle-kind [handle : i64]) : i64
  (/ handle (compiler-symbol-handle-stride)))

(define (compiler-symbol-handle-index [handle : i64]) : i64
  (% handle (compiler-symbol-handle-stride)))

;; Registration rejects unencodable indexes with a located diagnostic first;
;; reaching the panic is a compiler bug, never an aliasing handle.
(define (compiler-registry-make-handle
  [kind : i64]
  [owner-index : i64]
  [child-index : i64]) : i64
  (if (compiler-registry-indexes-encodable? owner-index child-index)
    (+
      (* kind (compiler-symbol-handle-stride))
      (+ (* owner-index (compiler-registry-child-stride)) child-index))
    (io.panic "symbols: registry handle indexes are out of range")))

(define (compiler-registry-handle-owner-index [handle : i64]) : i64
  (/ (compiler-symbol-handle-index handle) (compiler-registry-child-stride)))

(define (compiler-registry-handle-child-index [handle : i64]) : i64
  (% (compiler-symbol-handle-index handle) (compiler-registry-child-stride)))

(define (compiler-registry-variant-owner-handle [handle : i64]) : i64
  (compiler-symbol-make-handle
    (compiler-symbol-kind-defenum)
    (compiler-registry-handle-owner-index handle)))

(define (compiler-symbol-map-with-capacity [requested : i64]) : CompilerSymbolMap
  (let
    [capacity : i64 4]
    [shift : i64 62]
    (while (< capacity requested)
      (set! capacity (* capacity 2))
      (-= shift 1))
    (CompilerSymbolMap
      (__tl_make-array i64 (* capacity 2))
      shift
      0
      (compiler-symbol-map-new-owner!)
      (box (cast 1 : u64))
      (if (>= capacity 4096)
        (compiler-symbol-map-presence-new)
        (ptr-null : (MutPtr u64))))))

(define (compiler-symbol-map-empty) : CompilerSymbolMap
  (compiler-symbol-map-with-capacity 256))

(define (compiler-symbol-map-missing-handle) : i64
  -1)

(define (compiler-symbol-map-presence-new) : (MutPtr u64)
  (unsafe
    (ptr-cast (__tl_array-data (__tl_make-array u64 2048)) : (MutPtr u64))))

(defmacro (compiler-symbol-map-presence-add! [presence : Expr] [product : Expr]) : Expr
  `(let
    [p : (MutPtr u64) ,presence]
    (when
      (not (ptr-null? p))
      (let
        [bit : i64 (cast (shr ,product (cast 47 : u64)) : i64)]
        (unsafe
          (ptr-write!
            (ptr-offset p (shr bit 6))
            (bit-or
              (ptr-read (ptr-offset p (shr bit 6)))
              (shl (cast 1 : u64) (cast (bit-and bit 63) : u64)))))))))

(defmacro (symbol-map-slot [product : Expr] [mask : Expr] [shift : Expr]) : i64
  `(bit-and (cast (shr ,product (cast ,shift : u64)) : i64) ,mask))

(defmacro (compiler-symbol-map-key-product [key : Expr]) : u64
  `(let
    ;; Opaque structural handles and direct name IDs are both session-stable
    ;; integers. Fold high owner bits, then Fibonacci-multiply so adjacent keys
    ;; spread across probe slots and the top 17 bits index the presence filter.
    [k : i64 ,key]
    [folded : i64 (bit-xor k (bit-xor (shr k 17) (shr k 34)))]
    (cast (* folded -7046029254386353131) : u64)))

(define (compiler-symbol-map-lookup-handle-id
  [map : (& map CompilerSymbolMap)]
  [key : i64]) : i64
  (let
    [product : u64 (compiler-symbol-map-key-product key)]
    (when
      (not (ptr-null? map.presence))
      (let
        [bit : i64 (cast (shr product (cast 47 : u64)) : i64)]
        (when
          (unsafe
            (=
              (bit-and
                (ptr-read (ptr-offset map.presence (shr bit 6)))
                (shl (cast 1 : u64) (cast (bit-and bit 63) : u64)))
              (cast 0 : u64)))
          (return (compiler-symbol-map-missing-handle)))))
    (let
      [slots : (__tl_dyn-array i64) map.slots]
      [capacity : i64 (shr (array-length slots) 1)]
      (if (<= capacity 0)
        (compiler-symbol-map-missing-handle)
        (let
          ;; The masked slot is always in bounds, so the probe reads raw slot
          ;; data like the put path instead of paying a bounds check per probe.
          [data : (Ptr i64)
            (unsafe
              (ptr-cast (__tl_array-data slots) : (Ptr i64)))]
          [encoded : i64 (+ key 1)]
          [mask : i64 (- capacity 1)]
          [slot : i64 (symbol-map-slot product mask map.shift)]
          [at : i64 (shl slot 1)]
          ;; Put grows before occupied slots reach 75%, so every table always
          ;; contains an empty slot. Probing therefore terminates on zero
          ;; without a redundant full-capacity counter in this hot loop.
          (while true
            (let
              [present : i64
                (unsafe
                  (ptr-read (ptr-offset data at)))]
              (cond
                [(= present 0) (return (compiler-symbol-map-missing-handle))]
                [(= present encoded)
                  (return
                    (unsafe
                      (ptr-read (ptr-offset data (+ at 1)))))]
                [else
                  (set! slot (bit-and (+ slot 1) mask))
                  (set! at (shl slot 1))])))
          (compiler-symbol-map-missing-handle))))))

(define (compiler-symbol-map-put-no-grow!
  [map : (&mut map CompilerSymbolMap)]
  [key : i64]
  [handle : i64]) : unit
  (let
    [slots : (__tl_dyn-array i64) map.slots]
    [data : (MutPtr i64)
      (unsafe
        (ptr-cast (__tl_array-data slots) : (MutPtr i64)))]
    [capacity : i64 (shr (array-length slots) 1)]
    [mask : i64 (- capacity 1)]
    [encoded : i64 (+ key 1)]
    [product : u64 (compiler-symbol-map-key-product key)]
    [slot : i64 (symbol-map-slot product mask map.shift)]
    [at : i64 (shl slot 1)]
    (compiler-symbol-map-mutated! map)
    ;; Growth keeps one empty slot in every probe sequence.
    (while true
      (let
        [present : i64
          (unsafe
            (ptr-read (ptr-offset data at)))]
        (cond
          [(= present 0)
            (unsafe
              (ptr-write! (ptr-offset data at) encoded)
              (ptr-write! (ptr-offset data (+ at 1)) handle))
            (compiler-symbol-map-presence-add! map.presence product)
            (+= map.len 1)
            (return unit)]
          [(= present encoded)
            (unsafe
              (ptr-write! (ptr-offset data (+ at 1)) handle))
            (return unit)]
          [else
            (set! slot (bit-and (+ slot 1) mask))
            (set! at (shl slot 1))])))
    unit))

(define (compiler-symbol-map-grow! [map : (&mut map CompilerSymbolMap)]) : unit
  (let
    [old-capacity : i64 (shr (array-length map.slots) 1)]
    [new-capacity : i64
      (if (> old-capacity 0)
        (* old-capacity 2)
        4)]
    [new-shift : i64 (- map.shift 1)]
    [mask : i64 (- new-capacity 1)]
    ;; The old table is taken out as the map gets a fresh one.
    [old-slots : (__tl_dyn-array i64)
      (replace! map.slots (__tl_make-array i64 (* new-capacity 2)))]
    [old-data : (Ptr i64)
      (unsafe
        (ptr-cast (__tl_array-data old-slots) : (Ptr i64)))]
    [new-data : (MutPtr i64)
      (unsafe
        (ptr-cast (__tl_array-data map.slots) : (MutPtr i64)))]
    [copied : i64 0]
    [fill-presence : bool (and (= new-capacity 4096) (ptr-null? map.presence))]
    (set! map.shift new-shift)
    (when fill-presence (set! map.presence (compiler-symbol-map-presence-new)))
    ;; Even an empty reallocation invalidates a captured resolver. Appends
    ;; deliberately invalidate too; no prefix-preservation claim is made.
    (compiler-symbol-map-mutated! map)
    (for [i (iterator.range 0 old-capacity)]
      (let
        [old-at : i64 (shl i 1)]
        [encoded : i64
          (unsafe
            (ptr-read (ptr-offset old-data old-at)))]
        (when
          (> encoded 0)
          (let
            [product : u64 (compiler-symbol-map-key-product (- encoded 1))]
            [slot : i64 (symbol-map-slot product mask new-shift)]
            [new-at : i64 (shl slot 1)]
            [value : i64
              (unsafe
                (ptr-read (ptr-offset old-data (+ old-at 1))))]
            (while (!=
              (unsafe
                (ptr-read (ptr-offset new-data new-at)))
              0)
              (set! slot (bit-and (+ slot 1) mask))
              (set! new-at (shl slot 1)))
            (unsafe
              (ptr-write! (ptr-offset new-data new-at) encoded)
              (ptr-write! (ptr-offset new-data (+ new-at 1)) value))
            (when
              fill-presence
              (compiler-symbol-map-presence-add! map.presence product))
            (+= copied 1)))))
    (set! map.len copied)))

(define (compiler-symbol-map-put-if-absent!
  [map : (&mut map CompilerSymbolMap)]
  [key : i64]
  [handle : i64]) : bool
  (let
    [capacity : i64 (shr (array-length map.slots) 1)]
    (when
      (or (<= capacity 0) (>= (* map.len 4) (* capacity 3)))
      (compiler-symbol-map-grow! map)
      (set! capacity (shr (array-length map.slots) 1)))
    (let
      [data : (MutPtr i64)
        (unsafe
          (ptr-cast (__tl_array-data map.slots) : (MutPtr i64)))]
      [mask : i64 (- capacity 1)]
      [encoded : i64 (+ key 1)]
      [product : u64 (compiler-symbol-map-key-product key)]
      [slot : i64 (symbol-map-slot product mask map.shift)]
      [at : i64 (shl slot 1)]
      (while true
        (let
          [present : i64
            (unsafe
              (ptr-read (ptr-offset data at)))]
          (cond
            [(= present 0)
              (compiler-symbol-map-mutated! map)
              (unsafe
                (ptr-write! (ptr-offset data at) encoded)
                (ptr-write! (ptr-offset data (+ at 1)) handle))
              (compiler-symbol-map-presence-add! map.presence product)
              (+= map.len 1)
              (return true)]
            [(= present encoded) (return false)]
            [else
              (set! slot (bit-and (+ slot 1) mask))
              (set! at (shl slot 1))])))
      false)))

(define (compiler-symbol-map-put!
  [map : (&mut map CompilerSymbolMap)]
  [key : i64]
  [handle : i64]) : unit
  (let
    [capacity : i64 (shr (array-length map.slots) 1)]
    (if (or (<= capacity 0) (>= (* map.len 4) (* capacity 3)))
      (compiler-symbol-map-grow! map)
      unit)
    (compiler-symbol-map-put-no-grow! map key handle)))

(define (compiler-symbol-map-lookup-id
  [map : (& map CompilerSymbolMap)]
  [name-id : i64]) : option_i64.Option
  (let
    [handle : i64 (compiler-symbol-map-lookup-handle-id map name-id)]
    (if (>= handle 0)
      (Some handle)
      None)))

(define (compiler-symbol-map-contains-id?
  [map : (& map CompilerSymbolMap)]
  [name-id : i64]) : bool
  (>= (compiler-symbol-map-lookup-handle-id map name-id) 0))

(define (compiler-symbol-map-bind-id!
  [map : (&mut map CompilerSymbolMap)]
  [name-id : i64]
  [handle : i64]) : unit
  (compiler-symbol-map-put! map name-id handle))

(define (compiler-decl-list-index-count [decls : (& decls ast.AstDeclList)]) : i64
  (let
    [count : i64 0]
    [decl-count : i64 (ast.ast-decl-list-len (& decls))]
    [decl-offset : i64 decls.offset]
    (for [index (iterator.range 0 decl-count)]
      (match (& (array-ref decls.slots (+ decl-offset index)))
        [(or (Import _ _) (Module _) (Test _ _ _ _)) unit]
        [(ModuleBody _ body-box)
          (+= count (compiler-decl-list-index-count (& (deref body-box))))]
        [_ (+= count 1)]))
    count))

(define (compiler-decl-list-prefix-index-count
  [decls : (& decls ast.AstDeclList)]
  [limit : i64]) : i64
  (let
    [count : i64 0]
    [decl-len : i64 (ast.ast-decl-list-len decls)]
    [decl-count : i64
      (if (<= limit 0)
        0
        (if (< limit decl-len)
          limit
          decl-len))]
    [decl-offset : i64 decls.offset]
    (for [index (iterator.range 0 decl-count)]
      (match (& (array-ref decls.slots (+ decl-offset index)))
        [(or (Import _ _) (Module _) (Test _ _ _ _)) unit]
        [(ModuleBody _ body-box)
          (+= count (compiler-decl-list-index-count (& (deref body-box))))]
        [_ (+= count 1)]))
    count))

(define (compiler-symbols-empty-with-decls-and-capacity
  [decl-count : i64]
  [capacity : i64]) : CompilerSymbols
  (CompilerSymbols
    (compiler-symbol-map-empty)
    (compiler-symbol-map-empty)
    (compiler-symbol-map-empty)
    (__tl_make-array ast.AstDecl capacity)
    (__tl_make-array i64 (+ (* capacity 2) 1))
    decl-count))

(define (compiler-symbols-empty-with-decls [decl-count : i64]) : CompilerSymbols
  (compiler-symbols-empty-with-decls-and-capacity decl-count decl-count))

(define (compiler-symbols-empty) : CompilerSymbols
  (compiler-symbols-empty-with-decls 0))

(define compiler-registries-next-identity : i64
  0)

;; Bumped by every declaration a symbol table indexes and by every new registry
;; set, so an index derived from the tables (typecheck's bare-variant index)
;; checks its freshness with one comparison instead of projecting a table out
;; of its owner on every query.
(define compiler-symbols-revision : i64
  0)

(define (compiler-registries-fresh-identity!) : i64
  (+= compiler-symbols-revision 1)
  (+= compiler-registries-next-identity 1)
  compiler-registries-next-identity)

(define (compiler-registries-empty) : CompilerRegistries
  (CompilerRegistries
    (compiler-symbol-map-empty)
    (compiler-symbol-map-empty)
    (compiler-registries-fresh-identity!)))

(define (compiler-registries-identity
  [registries : (& registries CompilerRegistries)]) : i64
  (match registries
    [(CompilerRegistries _ _ identity) identity]))

(define (compiler-symbols-lookup-value-id
  [symbols : (& symbols CompilerSymbols)]
  [name-id : i64]) : option_i64.Option
  (match symbols
    [(CompilerSymbols values _ _ _ _ _)
      (match (compiler-symbol-map-lookup-id
        (& values)
        (compiler-symbol-name-id-key name-id))
        [(Some handle) (Some handle)]
        [(None)
          (match (compiler-symbol-dotted-variant-key-id name-id)
            [(Some key-id) (compiler-symbol-map-lookup-id (& values) key-id)]
            [(None) None])])]))

(define (compiler-symbols-lookup-type-id
  [symbols : (& symbols CompilerSymbols)]
  [name-id : i64]) : option_i64.Option
  (match symbols
    [(CompilerSymbols _ types _ _ _ _)
      (compiler-symbol-map-lookup-id
        (& types)
        (compiler-symbol-name-id-key name-id))]))

(defmacro (compiler-symbols-type-map-stamp [symbols : Expr]) : Expr
  `(match ,symbols
    [(CompilerSymbols _ types _ _ _ _)
      (CompilerSymbolsMapStamp
        (cast
          (unsafe
            (ptr->int (ptr-cast (__tl_array-data types.slots) : (Ptr i64))))
          : i64)
        types.len)]))

(defmacro (compiler-symbols-value-map-stamp [symbols : Expr]) : Expr
  `(match ,symbols
    [(CompilerSymbols values _ _ _ _ _)
      (CompilerSymbolsMapStamp
        (cast
          (unsafe
            (ptr->int (ptr-cast (__tl_array-data values.slots) : (Ptr i64))))
          : i64)
        values.len)]))

;; The macro map's revision: a cached macro lookup holds while the map of that
;; owner still reports it. A zero owner or revision is exhaustion, never
;; current (`compiler-symbol-map-revision-current?`).
(define (compiler-symbols-macro-map-revision
  [symbols : (& symbols CompilerSymbols)]) : CompilerSymbolMapRevision
  (match symbols
    [(CompilerSymbols _ _ macros _ _ _) (compiler-symbol-map-revision macros)]))

(define (compiler-symbols-missing-handle) : i64
  (compiler-symbol-map-missing-handle))

(define (compiler-symbols-handle-found? [handle : i64]) : bool
  (>= handle 0))

(define (compiler-symbols-lookup-value-id-or
  [symbols : (& symbols CompilerSymbols)]
  [name-id : i64]
  [fallback : i64]) : i64
  (match symbols
    [(CompilerSymbols values _ _ _ _ _)
      (let
        [handle : i64
          (compiler-symbol-map-lookup-handle-id
            (& values)
            (compiler-symbol-name-id-key name-id))]
        (if (>= handle 0)
          handle
          (match (compiler-symbol-dotted-variant-key-id name-id)
            [(Some key-id)
              (let
                [variant-handle : i64
                  (compiler-symbol-map-lookup-handle-id (& values) key-id)]
                (if (>= variant-handle 0)
                  variant-handle
                  fallback))]
            [(None) fallback])))]))

(define (compiler-symbols-lookup-type-id-or
  [symbols : (& symbols CompilerSymbols)]
  [name-id : i64]
  [fallback : i64]) : i64
  (match symbols
    [(CompilerSymbols _ types _ _ _ _)
      (let
        [handle : i64
          (compiler-symbol-map-lookup-handle-id
            (& types)
            (compiler-symbol-name-id-key name-id))]
        (if (>= handle 0)
          handle
          fallback))]))

(define (compiler-symbols-decls [symbols : (& symbols CompilerSymbols)]) : (&
    symbols
    (__tl_dyn-array ast.AstDecl))
  (match symbols
    [(CompilerSymbols _ _ _ decls _ _) decls]))

(define (compiler-symbols-owner-module-ids
  [symbols : (& symbols CompilerSymbols)]) : (& symbols (__tl_dyn-array i64))
  (match symbols
    [(CompilerSymbols _ _ _ _ owner-module-ids _) owner-module-ids]))

(define (compiler-symbols-set-owner-module-id
  [symbols : CompilerSymbols]
  [index : i64]
  [module-id : i64]) : CompilerSymbols
  (match symbols
    [(CompilerSymbols values types macros decls owner-module-ids decl-count)
      (set! (array-ref owner-module-ids index) module-id)
      (CompilerSymbols values types macros decls owner-module-ids decl-count)]))

(define (compiler-symbols-decl-count [symbols : (& symbols CompilerSymbols)]) : i64
  (match symbols
    [(CompilerSymbols _ _ _ _ _ decl-count) decl-count]))

(define (compiler-symbols-growth-capacity [capacity : i64] [required : i64]) : i64
  (if (>= capacity required)
    capacity
    (compiler-symbols-growth-capacity
      (if (< capacity 8)
        8
        (* capacity 2))
      required)))

;; Symbol handles index the owned declaration arrays, not the flattened program
;; view. That lets additive macro splices append fresh handles without shifting
;; every existing map entry. Capacity grows geometrically, so the only
;; whole-table copy is amortized across all splices in a compilation.
(define (compiler-symbols-ensure-decl-capacity
  [symbols : CompilerSymbols]
  [required : i64]) : CompilerSymbols
  (match symbols
    [(CompilerSymbols values types macros decls owner-module-ids decl-count)
      (let
        [capacity : i64 (array-length decls)]
        (if (>= capacity required)
          (CompilerSymbols
            values
            types
            macros
            decls
            owner-module-ids
            decl-count)
          (let
            [next-capacity : i64
              (compiler-symbols-growth-capacity capacity required)]
            [next-decls : (__tl_dyn-array ast.AstDecl)
              (__tl_make-array ast.AstDecl next-capacity)]
            [next-owner-module-ids : (__tl_dyn-array i64)
              (__tl_make-array i64 (+ (* next-capacity 2) 1))]
            (compiler-symbol-map-mutated! (&mut types))
            (set!
              (array-ref next-owner-module-ids (* next-capacity 2))
              (array-ref owner-module-ids (* capacity 2)))
            (for [index (iterator.range 0 decl-count)]
              (set!
                (array-ref next-decls index)
                (owned_view.compiler-owned-element-view decls index))
              (set!
                (array-ref next-owner-module-ids index)
                (array-ref owner-module-ids index))
              (set!
                (array-ref next-owner-module-ids (+ next-capacity index))
                (array-ref owner-module-ids (+ capacity index))))
            (CompilerSymbols
              values
              types
              macros
              next-decls
              next-owner-module-ids
              decl-count))))]))

(define (compiler-symbols-with-decl-count
  [symbols : CompilerSymbols]
  [decl-count : i64]) : CompilerSymbols
  (match symbols
    [(CompilerSymbols values types macros decls owner-module-ids _)
      (compiler-symbol-map-mutated! (&mut types))
      (CompilerSymbols values types macros decls owner-module-ids decl-count)]))

(define (compiler-symbols-duplicate-value-message [name : String]) : String
  (str_cat.str-cat "symbols: duplicate value declaration " name))

(define (compiler-symbols-duplicate-type-message [name : String]) : String
  (str_cat.str-cat "symbols: duplicate type declaration " name))

(define (compiler-symbols-duplicate-macro-message [name : String]) : String
  (cdiag.compiler-diagnostic-macro-tagged
    (MacroNamespace)
    (str_cat.str-cat "symbols: duplicate macro declaration " name)))

(define (compiler-registries-duplicate-variant-message [name : String]) : String
  (str_cat.str-cat "symbols: duplicate enum variant " name))

(define (compiler-struct-field-key [struct-name : String] [field-name : String]) : String
  ;; Flat field registry key. Field names may repeat across structs because the
  ;; struct name is part of the key.
  (str_cat.str-cat struct-name "." field-name))

(define (compiler-composite-pair-key-id [left-id : i64] [right-id : i64]) : i64
  (ci.intern-composite-pair-id left-id right-id))

(define (compiler-composite-pair-key-id? [key-id : i64]) : bool
  (ci.intern-composite-pair-id? key-id))

(define (compiler-composite-pair-left-id [key-id : i64]) : i64
  (ci.intern-composite-left-id-unchecked key-id))

(define (compiler-composite-pair-right-id [key-id : i64]) : i64
  (ci.intern-composite-right-id-unchecked key-id))

(define (compiler-composite-triple-key-id
  [left-id : i64]
  [middle-id : i64]
  [right-id : i64]) : i64
  (ci.intern-composite-triple-id left-id middle-id right-id))

(define (compiler-composite-triple-key-id? [key-id : i64]) : bool
  (ci.intern-composite-triple-id? key-id))

(define (compiler-composite-triple-left-id [key-id : i64]) : i64
  (ci.intern-composite-left-id-unchecked key-id))

(define (compiler-composite-triple-middle-id [key-id : i64]) : i64
  (ci.intern-composite-middle-id-unchecked key-id))

(define (compiler-composite-triple-right-id [key-id : i64]) : i64
  (ci.intern-composite-right-id-unchecked key-id))

(define (compiler-struct-field-key-id-by-id
  [struct-name-id : i64]
  [field-name-id : i64]) : i64
  (cond
    [(compiler-composite-pair-key-id? struct-name-id)
      (compiler-composite-triple-key-id
        (compiler-composite-pair-left-id struct-name-id)
        (compiler-composite-pair-right-id struct-name-id)
        field-name-id)]
    [(not (ci.intern-renderable-id? struct-name-id))
      (compiler-composite-pair-key-id struct-name-id field-name-id)]
    [(ci.intern-qualified? struct-name-id)
      (compiler-composite-triple-key-id
        (ci.intern-qualified-module-id struct-name-id)
        (ci.intern-qualified-base-id struct-name-id)
        field-name-id)]
    [else (compiler-composite-pair-key-id struct-name-id field-name-id)]))

(define (compiler-struct-field-key-id-in-module-by-id
  [module-id : i64]
  [struct-name-id : i64]
  [field-name-id : i64]) : i64
  (if (or (< module-id 0) (= module-id cbi.compiler-builtin-id-fix-empty))
    (compiler-composite-pair-key-id struct-name-id field-name-id)
    (compiler-composite-triple-key-id module-id struct-name-id field-name-id)))

(define (compiler-registries-duplicate-field-message
  [struct-name : String]
  [field-name : String]) : String
  (str_cat.str-cat
    "symbols: duplicate field "
    (compiler-struct-field-key struct-name field-name)))

(define (compiler-symbol-module-key [module : String] [name : String]) : String
  (if (= (string.string-length module) 0)
    name
    (str_cat.str-cat module "/" name)))

(define (compiler-symbol-root-module-id) : i64
  -1)

(define (compiler-symbol-root-module-id? [module-id : i64]) : bool
  (or (< module-id 0) (= module-id cbi.compiler-builtin-id-fix-empty)))

(define (compiler-symbol-module-key-by-id [module-id : i64] [name-id : i64]) : String
  (let
    [name : String
      (cond
        [(compiler-composite-triple-key-id? name-id)
          (compiler-symbol-module-key
            (ci.intern-syntax-name-text-or
              (compiler-composite-triple-left-id name-id)
              "<structural-module>")
            (compiler-enum-qualified-variant-name
              (&
                (ci.intern-syntax-name-text-or
                  (compiler-composite-triple-middle-id name-id)
                  "<structural-name>"))
              (&
                (ci.intern-syntax-name-text-or
                  (compiler-composite-triple-right-id name-id)
                  "<structural-name>"))))]
        [(compiler-composite-pair-key-id? name-id)
          (compiler-enum-qualified-variant-name
            (&
              (ci.intern-syntax-name-text-or
                (compiler-composite-pair-left-id name-id)
                "<structural-name>"))
            (&
              (ci.intern-syntax-name-text-or
                (compiler-composite-pair-right-id name-id)
                "<structural-name>")))]
        [(ci.intern-renderable-id? name-id) (ci.intern-str name-id)]
        [else "<structural-symbol>"])]
    (if (or
      (compiler-composite-triple-key-id? name-id)
      (compiler-symbol-root-module-id? module-id))
      name
      (compiler-symbol-module-key
        (ci.intern-syntax-name-text-or module-id "<structural-module>")
        name))))

(define (compiler-enum-qualified-variant-name
  [enum-name : (& str)]
  [variant-name : (& str)]) : String
  (str_cat.str-cat enum-name "." variant-name))

(define (compiler-enum-qualified-variant-name-id
  [enum-name-id : i64]
  [variant-name-id : i64]) : i64
  (compiler-composite-pair-key-id enum-name-id variant-name-id))

(define (compiler-symbol-module-key-id-by-id [module-id : i64] [name-id : i64]) : i64
  (cond
    [(compiler-symbol-root-module-id? module-id) name-id]
    [(ci.intern-renderable-id? name-id)
      (compiler-composite-pair-key-id
        module-id
        (if (and
          (ci.intern-qualified? name-id)
          (= (ci.intern-qualified-module-id name-id) module-id))
          (ci.intern-qualified-base-id name-id)
          name-id))]
    [(compiler-composite-pair-key-id? name-id)
      (compiler-composite-triple-key-id
        module-id
        (compiler-composite-pair-left-id name-id)
        (compiler-composite-pair-right-id name-id))]
    [else (compiler-composite-pair-key-id module-id name-id)]))

(define (compiler-symbol-name-id-key [name-id : i64]) : i64
  (ast.ast-nominal-name-id-key name-id))

(define (compiler-symbol-dotted-variant-key-id-in-module
  [name-id : i64]
  [default-module-id : i64]) : option_i64.Option
  (if (not (ci.intern-renderable-id? name-id))
    None
    (let
      [base-id : i64
        (if (ci.intern-qualified? name-id)
          (ci.intern-qualified-base-id name-id)
          name-id)]
      [enum-prefix-id : i64 (ci.intern-dotted-prefix-id base-id)]
      [variant-id : i64 (ci.intern-dotted-final-id base-id)]
      (if (or (< enum-prefix-id 0) (< variant-id 0))
        None
        (let
          [qualified : bool (ci.intern-qualified? name-id)]
          [module-prefix-id : i64 (ci.intern-dotted-prefix-id enum-prefix-id)]
          [module-id : i64
            (if qualified
              (ci.intern-qualified-module-id name-id)
              (if (>= module-prefix-id 0)
                module-prefix-id
                default-module-id))]
          [enum-id : i64
            (if qualified
              enum-prefix-id
              (ci.intern-dotted-final-id enum-prefix-id))]
          (Some
            (compiler-symbol-module-key-id-by-id
              module-id
              (compiler-enum-qualified-variant-name-id enum-id variant-id))))))))

(define (compiler-symbol-dotted-variant-key-id [name-id : i64]) : option_i64.Option
  (compiler-symbol-dotted-variant-key-id-in-module
    name-id
    (compiler-symbol-root-module-id)))

(define (compiler-symbol-dotted-variant-key-id-in-module-or
  [name-id : i64]
  [default-module-id : i64]
  [fallback : i64]) : i64
  (match (compiler-symbol-dotted-variant-key-id-in-module
    name-id
    default-module-id)
    [(Some key-id) key-id]
    [(None) fallback]))

;; Bind a value alias that MODULE-ID publishes: an import under its importer, or a
;; declaration's tentative bare alias. The entry module's keys are bare, so its
;; import replaces another module's tentative alias there.
(define (compiler-symbols-add-value-alias-key-id
  [symbols : CompilerSymbols]
  [module-id : i64]
  [key-id : i64]
  [handle : i64]) : CompilerSymbols
  (match symbols
    [(CompilerSymbols values types macros decls owner-names decl-count)
      (let
        [_ : bool
          (compiler-symbols-bind-declaration!
            (& owner-names)
            decl-count
            (&mut values)
            module-id
            key-id
            handle)]
        (CompilerSymbols values types macros decls owner-names decl-count))]))

(define (compiler-symbols-add-type-alias-key-id
  [symbols : CompilerSymbols]
  [key-id : i64]
  [handle : i64]) : CompilerSymbols
  (match symbols
    [(CompilerSymbols values types macros decls owner-names decl-count)
      (let
        [_ : bool
          (compiler-symbol-map-put-if-absent! (&mut types) key-id handle)]
        (CompilerSymbols values types macros decls owner-names decl-count))]))

(define (compiler-symbols-add-macro-alias-key-id
  [symbols : CompilerSymbols]
  [key-id : i64]
  [handle : i64]) : CompilerSymbols
  (match symbols
    [(CompilerSymbols values types macros decls owner-names decl-count)
      (let
        [_ : bool
          (compiler-symbol-map-put-if-absent! (&mut macros) key-id handle)]
        (CompilerSymbols values types macros decls owner-names decl-count))]))

(define (compiler-registries-add-variant-alias-key-id
  [registries : CompilerRegistries]
  [key-id : i64]
  [handle : i64]) : CompilerRegistries
  (match registries
    [(CompilerRegistries variants fields identity)
      (let
        [_ : bool
          (compiler-symbol-map-put-if-absent! (&mut variants) key-id handle)]
        (CompilerRegistries variants fields identity))]))

;; Bind a declaration's KEY-ID to HANDLE in one namespace MAP, or report false
;; when the key is already taken. A root-module declaration takes over a key
;; held by another module's declaration (an imported bare alias): unqualified
;; lookup in the entry module never searches imports (SPEC 4.4.3), so the two
;; cannot meet. Any other existing binding is a duplicate.
(define (compiler-symbols-handle-from-nonroot-owner-at?
  [owner-module-ids : (& owner-module-ids (__tl_dyn-array i64))]
  [decl-count : i64]
  [handle : i64]) : bool
  (let
    [decl-index : i64 (compiler-symbols-handle-decl-index handle)]
    (not
      (compiler-symbol-root-module-id?
        (if (or (< decl-index 0) (>= decl-index decl-count))
          (compiler-symbol-root-module-id)
          (array-ref owner-module-ids decl-index))))))

(define (compiler-symbols-bind-declaration!
  [owner-module-ids : (& owner-module-ids (__tl_dyn-array i64))]
  [decl-count : i64]
  [map : (&mut map CompilerSymbolMap)]
  [module-id : i64]
  [key-id : i64]
  [handle : i64]) : bool
  (or
    (compiler-symbol-map-put-if-absent! map key-id handle)
    (and
      (compiler-symbol-root-module-id? module-id)
      (match (compiler-symbol-map-lookup-id map key-id)
        [(Some existing)
          (compiler-symbols-handle-from-nonroot-owner-at?
            owner-module-ids
            decl-count
            existing)]
        [(None) false])
      (begin
        (compiler-symbol-map-bind-id! map key-id handle)
        true))))

;; SPEC 4.4.2 requires value and macro declarations to remain independent even
;; when their spelling is identical. Duplicate checks therefore consult only
;; the map for the namespace being populated.
(define (compiler-symbols-add-value-id
  [symbols : CompilerSymbols]
  [name-id : i64]
  [module-id : i64]
  [decl-name-id : i64]
  [handle : i64]) : ResultCompilerSymbols
  (match symbols
    [(CompilerSymbols values types macros decls owner-names decl-count)
      (if (compiler-symbols-bind-declaration!
        (& owner-names)
        decl-count
        (&mut values)
        module-id
        name-id
        handle)
        (Ok (CompilerSymbols values types macros decls owner-names decl-count))
        (Err
          (compiler-symbols-duplicate-value-message
            (compiler-symbol-module-key-by-id module-id decl-name-id))))]))

(define (compiler-symbols-add-type-id
  [symbols : CompilerSymbols]
  [name-id : i64]
  [module-id : i64]
  [decl-name-id : i64]
  [handle : i64]) : ResultCompilerSymbols
  (match symbols
    [(CompilerSymbols values types macros decls owner-names decl-count)
      (if (compiler-symbols-bind-declaration!
        (& owner-names)
        decl-count
        (&mut types)
        module-id
        name-id
        handle)
        (Ok (CompilerSymbols values types macros decls owner-names decl-count))
        (Err
          (compiler-symbols-duplicate-type-message
            (compiler-symbol-module-key-by-id module-id decl-name-id))))]))

(define (compiler-symbols-add-macro-id
  [symbols : CompilerSymbols]
  [name-id : i64]
  [module-id : i64]
  [decl-name-id : i64]
  [handle : i64]) : ResultCompilerSymbols
  (match symbols
    [(CompilerSymbols values types macros decls owner-names decl-count)
      (if (compiler-symbols-bind-declaration!
        (& owner-names)
        decl-count
        (&mut macros)
        module-id
        name-id
        handle)
        (Ok (CompilerSymbols values types macros decls owner-names decl-count))
        (Err
          (compiler-symbols-duplicate-macro-message
            (compiler-symbol-module-key-by-id module-id decl-name-id))))]))

;; Whether `handle`'s declaration belongs to a module other than the root. A
;; variant handle is a registry handle (enum index x child stride + variant), so
;; its owner is the module of the `defenum` it belongs to, read through that
;; enum's declaration handle; every other value, type or macro handle indexes
;; its declaration directly.
(define (compiler-symbols-handle-decl-index [handle : i64]) : i64
  (compiler-symbol-handle-index
    (if (=
      (compiler-symbol-handle-kind handle)
      (compiler-symbol-kind-enum-variant))
      (compiler-registry-variant-owner-handle handle)
      handle)))

(define (compiler-symbols-handle-from-nonroot-owner?
  [symbols : (& symbols CompilerSymbols)]
  [handle : i64]) : bool
  (not
    (compiler-symbol-root-module-id?
      (compiler-symbols-owner-module-id-at-index-or
        symbols
        (compiler-symbols-handle-decl-index handle)
        (compiler-symbol-root-module-id)))))

;; Whether `module-id` itself declares the declaration `handle` names, rather
;; than binding it through an import.
(define (compiler-symbols-handle-declared-in?
  [symbols : (& symbols CompilerSymbols)]
  [handle : i64]
  [module-id : i64]) : bool
  (let
    [owner-id : i64
      (compiler-symbols-owner-module-id-at-index-or
        symbols
        (compiler-symbols-handle-decl-index handle)
        (compiler-symbol-root-module-id))]
    (if (compiler-symbol-root-module-id? module-id)
      (compiler-symbol-root-module-id? owner-id)
      (= owner-id module-id))))

;; The module that `handle`, which `module-id` binds to a name, belongs to for an
;; importer of `module-id`. Only `module-id` itself is in reach: a name that it
;; imports from another module is not re-exported (SPEC 4.4.3). The items of a
;; flat generated import count as the importer's own.
(define (compiler-symbols-item-owner
  [symbols : (& symbols CompilerSymbols)]
  [handle : i64]
  [module-id : i64]) : i64
  (let
    [owner-id : i64
      (compiler-symbols-owner-module-id-at-index-or
        symbols
        (compiler-symbols-handle-decl-index handle)
        (compiler-symbol-root-module-id))]
    (if (or
      (compiler-symbols-handle-declared-in? symbols handle module-id)
      (compiler-symbols-flat-import? symbols module-id owner-id))
      module-id
      owner-id)))

;; A flat generated import `(import (macro args))` is recorded beside the macros,
;; under a triple that no name has: a macro's key is a name or a pair.
(define (compiler-symbols-flat-import-key-id
  [importer-id : i64]
  [target-id : i64]) : i64
  (compiler-composite-triple-key-id
    cbi.compiler-builtin-id-fix-empty
    (if (compiler-symbol-root-module-id? importer-id)
      cbi.compiler-builtin-id-fix-empty
      importer-id)
    target-id))

(define (compiler-symbols-record-flat-import
  [symbols : CompilerSymbols]
  [importer-id : i64]
  [target-id : i64]) : CompilerSymbols
  (compiler-symbols-add-macro-alias-key-id
    symbols
    (compiler-symbols-flat-import-key-id importer-id target-id)
    target-id))

(define (compiler-symbols-flat-import?
  [symbols : (& symbols CompilerSymbols)]
  [importer-id : i64]
  [target-id : i64]) : bool
  (and
    (not (compiler-symbol-root-module-id? target-id))
    (match symbols
      [(CompilerSymbols _ _ macros _ _ _)
        (compiler-symbol-map-contains-id?
          (& macros)
          (compiler-symbols-flat-import-key-id importer-id target-id))])))

;; The value, type or macro that `module-id` binds to `name-id`, or -1. A module
;; cannot declare a name that it also imports (SPEC 4.4), so one of them tells
;; whether the module declares the name.
(define (compiler-symbols-item-handle
  [symbols : (& symbols CompilerSymbols)]
  [module-id : i64]
  [name-id : i64]) : i64
  (let
    [key-id : i64 (compiler-symbol-module-key-id-by-id module-id name-id)]
    [value : i64 (compiler-symbols-lookup-value-id-or symbols key-id -1)]
    [item : i64
      (if (>= value 0)
        value
        (compiler-symbols-lookup-type-id-or symbols key-id -1))]
    (if (>= item 0)
      item
      (compiler-symbols-lookup-macro-in-module-id-or
        symbols
        module-id
        name-id
        -1))))

;; `compiler-symbols-item-owner` of the item that the path `path-id`, a name or a
;; dotted projection of one, starts with in `module-id`; -2 when there is none.
(define (compiler-symbols-path-owner
  [symbols : (& symbols CompilerSymbols)]
  [module-id : i64]
  [path-id : i64]) : i64
  (let
    [handle : i64
      (compiler-symbols-item-handle
        symbols
        module-id
        (if (< (ci.intern-first-dot path-id) 0)
          path-id
          (ci.intern-leading-dot-id path-id)))]
    (if (< handle 0)
      -2
      (compiler-symbols-item-owner symbols handle module-id))))

;; The declaration index of `module-id`'s own value declaration of `name-id`,
;; or -1 when the module's binding of that name is missing or an import alias.
;; Such a declaration shadows the same name brought in by an unaliased
;; generated import (SPEC 4.4).
(define (compiler-symbols-module-own-value-decl-index
  [symbols : (& symbols CompilerSymbols)]
  [module-id : i64]
  [name-id : i64]) : i64
  (let
    [handle : i64
      (compiler-symbols-lookup-value-in-module-id-or
        symbols
        module-id
        name-id
        -1)]
    (if (and
      (>= handle 0)
      (compiler-symbols-handle-declared-in? symbols handle module-id))
      (compiler-symbols-handle-decl-index handle)
      -1)))

;; The macro that `module-id` offers its importers as `name-id`, or the missing
;; handle.
(define (compiler-symbols-module-own-macro-handle
  [symbols : (& symbols CompilerSymbols)]
  [module-id : i64]
  [name-id : i64]) : i64
  (let
    [handle : i64
      (compiler-symbols-lookup-macro-in-module-id-or
        symbols
        module-id
        name-id
        (compiler-symbols-missing-handle))]
    (if (and
      (compiler-symbols-handle-found? handle)
      (= (compiler-symbols-item-owner symbols handle module-id) module-id))
      handle
      (compiler-symbols-missing-handle))))

(define (compiler-symbols-add-value-in-module-id
  [symbols : CompilerSymbols]
  [module-id : i64]
  [name-id : i64]
  [handle : i64]) : ResultCompilerSymbols
  (let
    [key-id : i64 (compiler-symbol-module-key-id-by-id module-id name-id)]
    [next
      (try
        (compiler-symbols-add-value-id symbols key-id module-id name-id handle))]
    (if (compiler-symbols-comptime-module-id? module-id)
      (Ok next)
      (Ok
        (compiler-symbols-add-value-alias-key-id
          next
          module-id
          (compiler-symbol-name-id-key name-id)
          handle)))))

(define (compiler-symbols-comptime-module-id? [module-id : i64]) : bool
  (and
    (>= module-id 0)
    (= module-id cbi.compiler-builtin-id-fix-stdlib_dot_comptime)))

(define (compiler-symbols-add-type-in-module-id
  [symbols : CompilerSymbols]
  [module-id : i64]
  [name-id : i64]
  [handle : i64]) : ResultCompilerSymbols
  ;; A type is keyed by its own module only. Its bare name is visible where an
  ;; unaliased import binds it under the importer's key (bare for the entry
  ;; module), never globally (#10634).
  (compiler-symbols-add-type-id
    symbols
    (compiler-symbol-module-key-id-by-id module-id name-id)
    module-id
    name-id
    handle))

(define (compiler-symbols-add-variant-value-key-in-module-id
  [symbols : CompilerSymbols]
  [key-id : i64]
  [module-id : i64]
  [display-name-id : i64]
  [handle : i64]) : ResultCompilerSymbols
  (match symbols
    [(CompilerSymbols values types macros decls owner-names decl-count)
      (match (compiler-symbol-map-lookup-id (& values) key-id)
        [(Some existing)
          (if (=
            (compiler-symbol-handle-kind existing)
            (compiler-symbol-kind-enum-variant))
            (Err
              (compiler-registries-duplicate-variant-message
                (compiler-symbol-module-key-by-id module-id display-name-id)))
            (Err
              (compiler-symbols-duplicate-value-message
                (compiler-symbol-module-key-by-id module-id display-name-id))))]
        [(None)
          (compiler-symbol-map-bind-id! (&mut values) key-id handle)
          (Ok
            (CompilerSymbols values types macros decls owner-names decl-count))])]))

(define (compiler-symbols-add-variant-flat-value-alias-key-in-module-id
  [symbols : CompilerSymbols]
  [key-id : i64]
  [module-id : i64]
  [display-name-id : i64]
  [handle : i64]) : ResultCompilerSymbols
  (match symbols
    [(CompilerSymbols values types macros decls owner-names decl-count)
      (if (or
        (compiler-symbols-bind-declaration!
          (& owner-names)
          decl-count
          (&mut values)
          module-id
          key-id
          handle)
        ;; Another enum's variant keeps the flat alias.
        (match (compiler-symbol-map-lookup-id (& values) key-id)
          [(Some existing)
            (=
              (compiler-symbol-handle-kind existing)
              (compiler-symbol-kind-enum-variant))]
          [(None) false]))
        (Ok (CompilerSymbols values types macros decls owner-names decl-count))
        (Err
          (compiler-symbols-duplicate-value-message
            (compiler-symbol-module-key-by-id module-id display-name-id))))]))

(define (compiler-symbols-add-variant-value-in-module-id
  [symbols : CompilerSymbols]
  [module-id : i64]
  [enum-name-id : i64]
  [name-id : i64]
  [enum-index : i64]
  [variant-index : i64]) : ResultCompilerSymbols
  (if (not (compiler-registry-indexes-encodable? enum-index variant-index))
    (Err
      (compiler-registry-limit-message
        "enum"
        (compiler-symbol-module-key-by-id module-id enum-name-id)
        "variants"
        enum-index))
    (let
      [qualified-name-id : i64
        (compiler-enum-qualified-variant-name-id enum-name-id name-id)]
      [qualified-key-id : i64
        (compiler-symbol-module-key-id-by-id module-id qualified-name-id)]
      [flat-key-id : i64
        (compiler-symbol-module-key-id-by-id module-id name-id)]
      [handle : i64
        (compiler-registry-make-handle
          (compiler-symbol-kind-enum-variant)
          enum-index
          variant-index)]
      [next
        (try
          (compiler-symbols-add-variant-value-key-in-module-id
            symbols
            qualified-key-id
            module-id
            qualified-name-id
            handle))]
      [with-flat
        (try
          (compiler-symbols-add-variant-flat-value-alias-key-in-module-id
            next
            flat-key-id
            module-id
            name-id
            handle))]
      (if (compiler-symbols-comptime-module-id? module-id)
        (Ok with-flat)
        (Ok
          (compiler-symbols-add-value-alias-key-id
            with-flat
            module-id
            (compiler-symbol-name-id-key name-id)
            handle))))))

(define (compiler-symbols-add-variant-values-in-module-id
  [symbols : CompilerSymbols]
  [module-id : i64]
  [enum-name-id : i64]
  [variants : (& ast.AstVariantDefList)]
  [enum-index : i64]
  [variant-index : i64]) : ResultCompilerSymbols
  (if (>= variant-index (ast.ast-variant-def-list-len variants))
    (Ok symbols)
    (match (ast.ast-variant-def-list-get
      variants
      variant-index
      (ast.ast-variant-def-fallback))
      [(Def name _ _)
        (match (compiler-symbols-add-variant-value-in-module-id
          symbols
          module-id
          enum-name-id
          name
          enum-index
          variant-index)
          [(Ok next)
            (compiler-symbols-add-variant-values-in-module-id
              next
              module-id
              enum-name-id
              variants
              enum-index
              (+ variant-index 1))]
          [(Err message)
            (compiler-symbols-note-last-error-member-span!
              (parser.compiler-parse-variant-def-list-span-get
                variants
                variant-index
                (ast.ast-decl-span-fallback)))
            (Err message)])])))

(define (compiler-symbols-add-macro-in-module-id
  [symbols : CompilerSymbols]
  [module-id : i64]
  [name-id : i64]
  [handle : i64]) : ResultCompilerSymbols
  ;; Like a type, a macro is keyed by its own module only. The entry module's
  ;; keys are bare, so a bare key here would expose every loaded macro to it.
  (compiler-symbols-add-macro-id
    symbols
    (compiler-symbol-module-key-id-by-id module-id name-id)
    module-id
    name-id
    handle))

(define (compiler-symbols-lookup-value-in-module-id
  [symbols : (& symbols CompilerSymbols)]
  [module-id : i64]
  [name-id : i64]) : option_i64.Option
  (match symbols
    [(CompilerSymbols values _ _ _ _ _)
      (compiler-symbol-map-lookup-id
        (& values)
        (compiler-symbol-module-key-id-by-id module-id name-id))]))

(define (compiler-symbols-lookup-type-in-module-id
  [symbols : (& symbols CompilerSymbols)]
  [module-id : i64]
  [name-id : i64]) : option_i64.Option
  (match symbols
    [(CompilerSymbols _ types _ _ _ _)
      (compiler-symbol-map-lookup-id
        (& types)
        (compiler-symbol-module-key-id-by-id module-id name-id))]))

(define (compiler-symbols-lookup-macro-in-module-id
  [symbols : (& symbols CompilerSymbols)]
  [module-id : i64]
  [name-id : i64]) : option_i64.Option
  (match symbols
    [(CompilerSymbols _ _ macros _ _ _)
      (compiler-symbol-map-lookup-id
        (& macros)
        (compiler-symbol-module-key-id-by-id module-id name-id))]))

(define (compiler-symbols-lookup-value-in-module-id-or
  [symbols : (& symbols CompilerSymbols)]
  [module-id : i64]
  [name-id : i64]
  [fallback : i64]) : i64
  (match symbols
    [(CompilerSymbols values _ _ _ _ _)
      (let
        [handle : i64
          (compiler-symbol-map-lookup-handle-id
            (& values)
            (compiler-symbol-module-key-id-by-id module-id name-id))]
        (if (>= handle 0)
          handle
          fallback))]))

(define (compiler-symbols-lookup-type-in-module-id-or
  [symbols : (& symbols CompilerSymbols)]
  [module-id : i64]
  [name-id : i64]
  [fallback : i64]) : i64
  (match symbols
    [(CompilerSymbols _ types _ _ _ _)
      (let
        [handle : i64
          (compiler-symbol-map-lookup-handle-id
            (& types)
            (compiler-symbol-module-key-id-by-id module-id name-id))]
        (if (>= handle 0)
          handle
          fallback))]))

(define (compiler-symbols-lookup-macro-in-module-id-or
  [symbols : (& symbols CompilerSymbols)]
  [module-id : i64]
  [name-id : i64]
  [fallback : i64]) : i64
  (match symbols
    [(CompilerSymbols _ _ macros _ _ _)
      (let
        [handle : i64
          (compiler-symbol-map-lookup-handle-id
            (& macros)
            (compiler-symbol-module-key-id-by-id module-id name-id))]
        (if (>= handle 0)
          handle
          fallback))]))

(define (compiler-symbols-generated-meta-suffix
  [meta : (& ast.AstGeneratedDeclMeta)]) : String
  (match meta
    [(Some generator item _ key)
      (if (> (string.string-length key) 0)
        (str_cat.str-cat " (generated identity: " key ")")
        (str_cat.str-cat
          " (generated declaration: "
          item
          " from "
          generator
          ")"))]
    [(No) ""]))

(define (compiler-symbols-with-generated-context
  [message : String]
  [meta : (& ast.AstGeneratedDeclMeta)]) : String
  (str_cat.str-cat message (compiler-symbols-generated-meta-suffix meta)))

(define (compiler-symbols-add-struct-cleanup-in-module-id
  [symbols : CompilerSymbols]
  [module-id : i64]
  [cleanup : ast.AstStructCleanup]
  [index : i64]) : ResultCompilerSymbols
  (match cleanup
    [(No) (Ok symbols)]
    [(Fn cleanup-name)
      (compiler-symbols-add-value-in-module-id
        symbols
        module-id
        (ci.intern-syntax-id-value cleanup-name)
        (compiler-symbol-make-handle
          (compiler-symbol-kind-struct-cleanup)
          index))]))

(define (compiler-symbols-add-enum-cleanup-in-module-id
  [symbols : CompilerSymbols]
  [module-id : i64]
  [cleanup : ast.AstEnumCleanup]
  [index : i64]) : ResultCompilerSymbols
  (match cleanup
    [(No) (Ok symbols)]
    [(Fn cleanup-name)
      (compiler-symbols-add-value-in-module-id
        symbols
        module-id
        (ci.intern-syntax-id-value cleanup-name)
        (compiler-symbol-make-handle (compiler-symbol-kind-enum-cleanup) index))]))

(define (compiler-symbols-add-decl-in-module-inner
  [symbols : CompilerSymbols]
  [module-id : i64]
  [decl : (& ast.AstDecl)]
  [index : i64]) : ResultCompilerSymbols
  (match decl
    [(Def decl-meta name _ _)
      (compiler-symbols-add-value-in-module-id
        symbols
        module-id
        name
        (compiler-symbol-make-handle (compiler-symbol-kind-value-define) index))]
    [(DefFn decl-meta name _ _ _ _)
      (compiler-symbols-add-value-in-module-id
        symbols
        module-id
        name
        (compiler-symbol-make-handle
          (compiler-symbol-kind-function-define)
          index))]
    [(DefMacro decl-meta name _ _ _)
      (compiler-symbols-add-macro-in-module-id
        symbols
        module-id
        name
        (compiler-symbol-make-handle (compiler-symbol-kind-defmacro) index))]
    [(Extern decl-meta name _ _ _)
      (compiler-symbols-add-value-in-module-id
        symbols
        module-id
        name
        (compiler-symbol-make-handle (compiler-symbol-kind-extern) index))]
    [(DefDispatch decl-meta name _)
      (compiler-symbols-add-value-in-module-id
        symbols
        module-id
        name
        (compiler-symbol-make-handle (compiler-symbol-kind-defdispatch) index))]
    [(or (DefEnum _ name cleanup variants)
         (DefEnumLifetimes _ name _ cleanup variants))
      (let
        [next
          (try
            (compiler-symbols-add-type-in-module-id
              symbols
              module-id
              name
              (compiler-symbol-make-handle (compiler-symbol-kind-defenum) index)))]
        [with-variants
          (try
            (compiler-symbols-add-variant-values-in-module-id
              next
              module-id
              name
              variants
              index
              0))]
        (compiler-symbols-add-enum-cleanup-in-module-id
          with-variants
          module-id
          cleanup
          index))]
    [(or (DefStruct _ name _ cleanup _)
         (DefStructLifetimes _ name _ _ cleanup _))
      (let
        [next
          (try
            (compiler-symbols-add-type-in-module-id
              symbols
              module-id
              name
              (compiler-symbol-make-handle
                (compiler-symbol-kind-defstruct)
                index)))]
        [with-constructor
          (try
            (compiler-symbols-add-value-in-module-id
              next
              module-id
              name
              (compiler-symbol-make-handle
                (compiler-symbol-kind-defstruct)
                index)))]
        (compiler-symbols-add-struct-cleanup-in-module-id
          with-constructor
          module-id
          cleanup
          index))]
    [(or (IncludeStr _ _) (IncludeStrComptime _ _) (IncludeStrLzss _ _)
         (IncludeBin _ _) (Import _ _) (Module _) (Test _ _ _ _))
      (Ok symbols)]
    [(ModuleBody name body)
      (build-compiler-symbol-list-in-module
        body
        (& (ast.ast-decl-path-list-new))
        symbols
        index
        name
        cbi.compiler-builtin-id-fix-empty)]
    [(Unsafe inner)
      (compiler-symbols-add-decl-in-module symbols module-id inner index)]))

(define (compiler-symbols-add-decl-in-module
  [symbols : CompilerSymbols]
  [module-id : i64]
  [decl : (& ast.AstDecl)]
  [index : i64]) : ResultCompilerSymbols
  (let
    [generated-meta (ast.ast-decl-generated-meta-ref decl)]
    (match (compiler-symbols-add-decl-in-module-inner
      symbols
      module-id
      decl
      index)
      [(Ok next) (Ok next)]
      [(Err message)
        (Err (compiler-symbols-with-generated-context message generated-meta))])))

(define (compiler-symbols-add-variant-value-aliases
  [symbols : CompilerSymbols]
  [alias-id : i64]
  [variants : (& ast.AstVariantDefList)]
  [enum-index : i64]
  [variant-index : i64]) : CompilerSymbols
  (if (>= variant-index (ast.ast-variant-def-list-len variants))
    symbols
    (match (ast.ast-variant-def-list-get
      variants
      variant-index
      (ast.ast-variant-def-fallback))
      [(Def name _ _)
        (let
          [handle : i64
            (compiler-registry-make-handle
              (compiler-symbol-kind-enum-variant)
              enum-index
              variant-index)]
          (compiler-symbols-add-variant-value-aliases
            (compiler-symbols-add-value-alias-key-id
              symbols
              alias-id
              (compiler-symbol-module-key-id-by-id alias-id name)
              handle)
            alias-id
            variants
            enum-index
            (+ variant-index 1)))])))

(define (compiler-symbols-add-struct-cleanup-alias
  [symbols : CompilerSymbols]
  [alias-id : i64]
  [cleanup : ast.AstStructCleanup]
  [index : i64]) : CompilerSymbols
  (match cleanup
    [(No) symbols]
    [(Fn cleanup-name)
      (compiler-symbols-add-value-alias-key-id
        symbols
        alias-id
        (compiler-symbol-module-key-id-by-id
          alias-id
          (ci.intern-syntax-id-value cleanup-name))
        (compiler-symbol-make-handle
          (compiler-symbol-kind-struct-cleanup)
          index))]))

(define (compiler-symbols-add-enum-cleanup-alias
  [symbols : CompilerSymbols]
  [alias-id : i64]
  [cleanup : ast.AstEnumCleanup]
  [index : i64]) : CompilerSymbols
  (match cleanup
    [(No) symbols]
    [(Fn cleanup-name)
      (compiler-symbols-add-value-alias-key-id
        symbols
        alias-id
        (compiler-symbol-module-key-id-by-id
          alias-id
          (ci.intern-syntax-id-value cleanup-name))
        (compiler-symbol-make-handle (compiler-symbol-kind-enum-cleanup) index))]))

(define (compiler-symbols-add-decl-alias-in-module
  [symbols : CompilerSymbols]
  [alias-id : i64]
  [decl : (& ast.AstDecl)]
  [index : i64]) : CompilerSymbols
  (match decl
    [(Def decl-meta name _ _)
      (compiler-symbols-add-value-alias-key-id
        symbols
        alias-id
        (compiler-symbol-module-key-id-by-id alias-id name)
        (compiler-symbol-make-handle (compiler-symbol-kind-value-define) index))]
    [(DefFn decl-meta name _ _ _ _)
      (compiler-symbols-add-value-alias-key-id
        symbols
        alias-id
        (compiler-symbol-module-key-id-by-id alias-id name)
        (compiler-symbol-make-handle
          (compiler-symbol-kind-function-define)
          index))]
    [(DefMacro decl-meta name _ _ _)
      (compiler-symbols-add-macro-alias-key-id
        symbols
        (compiler-symbol-module-key-id-by-id alias-id name)
        (compiler-symbol-make-handle (compiler-symbol-kind-defmacro) index))]
    [(Extern decl-meta name _ _ _)
      (compiler-symbols-add-value-alias-key-id
        symbols
        alias-id
        (compiler-symbol-module-key-id-by-id alias-id name)
        (compiler-symbol-make-handle (compiler-symbol-kind-extern) index))]
    [(DefDispatch decl-meta name _)
      (compiler-symbols-add-value-alias-key-id
        symbols
        alias-id
        (compiler-symbol-module-key-id-by-id alias-id name)
        (compiler-symbol-make-handle (compiler-symbol-kind-defdispatch) index))]
    [(or (DefEnum _ name cleanup variants)
         (DefEnumLifetimes _ name _ cleanup variants))
      (compiler-symbols-add-enum-cleanup-alias
        (compiler-symbols-add-variant-value-aliases
          (compiler-symbols-add-type-alias-key-id
            symbols
            (compiler-symbol-module-key-id-by-id alias-id name)
            (compiler-symbol-make-handle (compiler-symbol-kind-defenum) index))
          alias-id
          variants
          index
          0)
        alias-id
        cleanup
        index)]
    [(or (DefStruct _ name _ cleanup _)
         (DefStructLifetimes _ name _ _ cleanup _))
      (compiler-symbols-add-struct-cleanup-alias
        (compiler-symbols-add-value-alias-key-id
          (compiler-symbols-add-type-alias-key-id
            symbols
            (compiler-symbol-module-key-id-by-id alias-id name)
            (compiler-symbol-make-handle (compiler-symbol-kind-defstruct) index))
          alias-id
          (compiler-symbol-module-key-id-by-id alias-id name)
          (compiler-symbol-make-handle (compiler-symbol-kind-defstruct) index))
        alias-id
        cleanup
        index)]
    [(Unsafe inner)
      (compiler-symbols-add-decl-alias-in-module symbols alias-id inner index)]
    [(ModuleBody _ _) symbols]
    [_ symbols]))

(define (compiler-symbols-add-decl-alias-at-index
  [symbols : CompilerSymbols]
  [alias-id : i64]
  [index : i64]) : CompilerSymbols
  (compiler-symbols-decl-ref-at-index (& symbols) index)
  (match symbols
    [(CompilerSymbols values types macros decls owner-module-ids decl-count)
      (match (compiler-symbols-add-decl-alias-in-module
        (CompilerSymbols
          values
          types
          macros
          (__tl_make-array ast.AstDecl 0)
          owner-module-ids
          decl-count)
        alias-id
        (& (array-ref decls index))
        index)
        [(CompilerSymbols next-values next-types next-macros _ next-owners _)
          (CompilerSymbols
            next-values
            next-types
            next-macros
            decls
            next-owners
            decl-count)])]))

(define (compiler-symbols-module-owner-map-add
  [modules : sym_i64_env.SymI64Env]
  [module-id : i64]
  [owner-id : i64]) : sym_i64_env.SymI64Env
  (if (or (< module-id 0) (sym_i64_env.sym-i64-contains-id modules module-id))
    modules
    (sym_i64_env.sym-i64-bind-id modules module-id owner-id)))

(define (compiler-symbols-dotted-import-module-set-add-target
  [modules : sym_i64_env.SymI64Env]
  [target-module : i64]) : sym_i64_env.SymI64Env
  (if (sym_i64_env.sym-i64-contains-id modules target-module)
    modules
    (let
      [with-target : sym_i64_env.SymI64Env
        (sym_i64_env.sym-i64-bind-id modules target-module target-module)]
      [target-name : String
        (ci.intern-syntax-name-text-or target-module "<structural-module>")]
      [with-generated : sym_i64_env.SymI64Env
        (match (ci.intern-generated-canonical-lookup target-name)
          [(InternLookupFound generated-id)
            (compiler-symbols-module-owner-map-add
              with-target
              generated-id
              target-module)]
          [(InternLookupMissing) with-target])]
      with-generated)))

(define (compiler-symbols-dotted-suffix-owner-module-id
  [modules : (& modules sym_i64_env.SymI64Env)]
  [path-owner-id : i64]) : i64
  (if (< path-owner-id 0)
    -1
    (let
      [suffix-id : i64 (ci.intern-dotted-tail-id path-owner-id)]
      (while (>= suffix-id 0)
        (let
          [suffix-owner : i64
            (sym_i64_env.sym-i64-lookup-id-or modules suffix-id -1)]
          (if (>= suffix-owner 0)
            (return suffix-owner)
            (set! suffix-id (ci.intern-dotted-tail-id suffix-id)))))
      -1)))

(define (compiler-symbols-dotted-path-owner-module-id
  [modules : (& modules sym_i64_env.SymI64Env)]
  [path-owner-id : i64]) : i64
  (let
    [exact-owner : i64
      (sym_i64_env.sym-i64-lookup-id-or modules path-owner-id -1)]
    [suffix-owner : i64
      (compiler-symbols-dotted-suffix-owner-module-id modules path-owner-id)]
    (cond [(>= exact-owner 0) exact-owner] [else suffix-owner])))

(define (compiler-symbols-dotted-modules-list
  [decls : (& ast.AstDeclList)]
  [modules : sym_i64_env.SymI64Env]) : sym_i64_env.SymI64Env
  (let
    [dotted-modules : sym_i64_env.SymI64Env modules]
    (for [index (iterator.range 0 (ast.ast-decl-list-len decls))]
      (match (ast.ast-decl-list-ref-borrowed decls index)
        [(Import _ (Spec _ _ (Some target-module) _ _))
          (set!
            dotted-modules
            (compiler-symbols-dotted-import-module-set-add-target
              dotted-modules
              target-module))]
        [(ModuleBody _ body)
          (set!
            dotted-modules
            (compiler-symbols-dotted-modules-list body dotted-modules))]
        [_ unit]))
    dotted-modules))

(define (compiler-symbols-dotted-modules [decls : (& ast.AstDeclList)]) : sym_i64_env.SymI64Env
  (compiler-symbols-dotted-modules-list decls (sym_i64_env.sym-i64-empty)))

;; Real (non-Import/Module/Test) decls grouped by their enclosing module, built
;; once so alias installation touches only a module's own decls instead of
;; rescanning every decl in the program per import. Installing aliases for M
;; imported modules over a program of N decls was O(M*N) per symbol-table build
;; (and the table is rebuilt many times across a self-compile); the index makes
;; it O(N) to build plus O(decls-in-target-module) per import.
;;
;; Fields: mod-ids[slot] and mod-head[slot] are a small module-id -> head-entry
;; association (module counts are tiny, so a linear probe beats a hashmap here);
;; num-modules is its length. Per-module entries chain forward in decl order via
;; ent-next (-1 terminates); ent-pos[k] is the decl's index in `decls` and
;; ent-ridx[k] is the global real-decl ordinal the alias handles are keyed by.
(defenum ModuleDeclIndex
  (ModuleDeclIndex
    (__tl_dyn-array i64)
    (__tl_dyn-array i64)
    i64
    (__tl_dyn-array i64)
    (__tl_dyn-array i64)
    (__tl_dyn-array i64)))

;; Linear probe for `module-id` in the first `num-modules` slots of `mod-ids`;
;; returns its slot or -1. Extracted from the index builder so that hot loop
;; keeps fewer values live at once.
(define (compiler-module-index-find-slot
  [mod-ids : (& mod-ids (__tl_dyn-array i64))]
  [num-modules : i64]
  [module-id : i64]) : i64
  (let
    [i : i64 0]
    [slot : i64 -1]
    (while (< i num-modules)
      (if (= (array-ref mod-ids i) module-id)
        (begin
          (set! slot i)
          (set! i num-modules))
        (+= i 1)))
    slot))

(define (compiler-symbols-build-module-decl-index
  [decls : (& decls ast.AstDeclList)]) : ModuleDeclIndex
  (let
    [decl-count : i64 (ast.ast-decl-list-len (& decls))]
    [cap : i64
      (if (> decl-count 0)
        decl-count
        1)]
    [decl-offset : i64 decls.offset]
    [slots : (__tl_dyn-array ast.AstDecl) decls.slots]
    [mod-ids : (__tl_dyn-array i64) (__tl_make-array i64 cap)]
    [mod-head : (__tl_dyn-array i64) (__tl_make-array i64 cap)]
    [mod-tail : (__tl_dyn-array i64) (__tl_make-array i64 cap)]
    [ent-pos : (__tl_dyn-array i64) (__tl_make-array i64 cap)]
    [ent-ridx : (__tl_dyn-array i64) (__tl_make-array i64 cap)]
    [ent-next : (__tl_dyn-array i64) (__tl_make-array i64 cap)]
    [num-modules : i64 0]
    [num-entries : i64 0]
    [real-index : i64 0]
    [cur-module : i64 (compiler-symbol-root-module-id)]
    ;; Decls arrive grouped by module, so the linear find-slot probe only
    ;; needs to run when a Module decl switches cur-module; -1 marks the
    ;; memo stale. Slot assignment order (first appearance) is unchanged.
    [cur-slot : i64 -1]
    (for [position (iterator.range 0 decl-count)]
      (match (array-ref slots (+ decl-offset position))
        [(or (Import _ _) (IncludeStr _ _) (IncludeStrComptime _ _)
             (IncludeStrLzss _ _) (IncludeBin _ _) (Test _ _ _ _))
          unit]
        [(Module next-module)
          (set! cur-module next-module)
          (set! cur-slot -1)]
        [_
          (let
            [slot : i64
              (if (>= cur-slot 0)
                cur-slot
                (compiler-module-index-find-slot
                  (& mod-ids)
                  num-modules
                  cur-module))]
            (when
              (< slot 0)
              (set! slot num-modules)
              (set! (array-ref mod-ids num-modules) cur-module)
              (set! (array-ref mod-head num-modules) -1)
              (set! (array-ref mod-tail num-modules) -1)
              (+= num-modules 1))
            (set! cur-slot slot)
            (set! (array-ref ent-pos num-entries) position)
            (set! (array-ref ent-ridx num-entries) real-index)
            (set! (array-ref ent-next num-entries) -1)
            (if (< (array-ref mod-head slot) 0)
              (begin
                (set! (array-ref mod-head slot) num-entries)
                (set! (array-ref mod-tail slot) num-entries))
              (begin
                (set!
                  (array-ref ent-next (array-ref mod-tail slot))
                  num-entries)
                (set! (array-ref mod-tail slot) num-entries)))
            (+= num-entries 1)
            (+= real-index 1))]))
    (ModuleDeclIndex mod-ids mod-head num-modules ent-pos ent-ridx ent-next)))

(define (compiler-module-decl-index-head
  [index : (& index ModuleDeclIndex)]
  [module-id : i64]) : i64
  (match index
    [(ModuleDeclIndex mod-ids mod-head num-modules _ _ _)
      (let
        [module-count : i64 num-modules]
        [i : i64 0]
        [head : i64 -1]
        (while (< i module-count)
          (if (= (array-ref mod-ids i) module-id)
            (begin
              (set! head (array-ref mod-head i))
              (set! i module-count))
            (+= i 1)))
        head)]))

(define (compiler-symbols-add-module-aliases-indexed
  [symbols : CompilerSymbols]
  [decls : (& decls ast.AstDeclList)]
  [index : (& ModuleDeclIndex)]
  [target-module-id : i64]
  [alias-id : i64]
  [handle-index-offset : i64]) : CompilerSymbols
  (let
    [head : i64 (compiler-module-decl-index-head index target-module-id)]
    (match index
      [(ModuleDeclIndex _ _ _ ent-pos ent-ridx ent-next)
        (let
          [decl-offset : i64 decls.offset]
          [slots : (__tl_dyn-array ast.AstDecl) decls.slots]
          [cur-symbols : CompilerSymbols symbols]
          [k : i64 head]
          (while (>= k 0)
            (set!
              cur-symbols
              (compiler-symbols-add-decl-alias-in-module
                cur-symbols
                alias-id
                (& (array-ref slots (+ decl-offset (array-ref ent-pos k))))
                (+ handle-index-offset (array-ref ent-ridx k))))
            (set! k (array-ref ent-next k)))
          cur-symbols)])))

(define (compiler-symbols-import-alias-key-id
  [importer-module : i64]
  [alias : i64]) : i64
  (if (= alias cbi.compiler-builtin-id-fix-empty)
    importer-module
    alias))

(define (compiler-symbols-add-selected-item-alias
  [symbols : CompilerSymbols]
  [target-module-id : i64]
  [item-id : i64]
  [importer-module-id : i64]
  [alias-id : i64]) : CompilerSymbols
  (let
    [alias-key : i64
      (compiler-symbol-module-key-id-by-id importer-module-id alias-id)]
    [value-handle : option_i64.Option
      (compiler-symbols-lookup-value-in-module-id
        symbols
        target-module-id
        item-id)]
    [type-handle : option_i64.Option
      (compiler-symbols-lookup-type-in-module-id
        symbols
        target-module-id
        item-id)]
    [macro-handle : i64
      (compiler-symbols-module-own-macro-handle
        symbols
        target-module-id
        item-id)]
    ;; A selected value takes precedence over tentative bare aliases from
    ;; other modules, including the target module's own name for the alias.
    ;; The loader diagnoses actual name collisions.
    (match symbols
      [(CompilerSymbols values types macros decls owner-names decl-count)
        (match value-handle
          [(Some handle)
            (compiler-symbol-map-bind-id! (&mut values) alias-key handle)]
          [(None) unit])
        (match type-handle
          [(Some handle)
            (compiler-symbol-map-bind-id! (&mut types) alias-key handle)]
          [(None) unit])
        (when
          (compiler-symbols-handle-found? macro-handle)
          (compiler-symbol-map-bind-id! (&mut macros) alias-key macro-handle))
        (CompilerSymbols values types macros decls owner-names decl-count)])))

(define (build-compiler-symbol-aliases-list-with-index-offset
  [all-decls : (& ast.AstDeclList)]
  [decls : (& ast.AstDeclList)]
  [symbols : CompilerSymbols]
  [module-id : i64]
  [handle-index-offset : i64]) : CompilerSymbols
  (let
    [cur-symbols : CompilerSymbols symbols]
    [cur-module-id : i64 module-id]
    [decl-count : i64 (ast.ast-decl-list-len decls)]
    [decl-offset : i64 decls.offset]
    [decl-index : ModuleDeclIndex
      (compiler-symbols-build-module-decl-index all-decls)]
    [has-selected-item : bool false]
    (for [index (iterator.range 0 decl-count)]
      (let
        [next-symbols : CompilerSymbols
          (match (& (array-ref decls.slots (+ decl-offset index)))
            [(Module next-module)
              (set! cur-module-id next-module)
              cur-symbols]
            [(Import _ (Spec (ModuleItem _) _ (Some _) (Some _) _))
              (set! has-selected-item true)
              cur-symbols]
            [(Import
                decl-meta
                (Spec kind _ (Some target-module-id) (Some alias) _))
              (if (= alias cbi.compiler-builtin-id-fix-empty)
                (compiler-symbols-add-module-aliases-indexed
                  (match kind
                    [(Module)
                      (compiler-symbols-record-flat-import
                        cur-symbols
                        cur-module-id
                        target-module-id)]
                    [_ cur-symbols])
                  all-decls
                  (& decl-index)
                  target-module-id
                  cur-module-id
                  handle-index-offset)
                cur-symbols)]
            [_ cur-symbols])]
        (set! cur-symbols next-symbols)))
    ;; A selected item binds over the aliases the wildcard imports installed.
    (when
      has-selected-item
      (set! cur-module-id module-id)
      (for [index (iterator.range 0 decl-count)]
        (match (& (array-ref decls.slots (+ decl-offset index)))
          [(Import
              _
              (Spec (ModuleItem item) _ (Some target-module) (Some alias) _))
            (set!
              cur-symbols
              (compiler-symbols-add-selected-item-alias
                cur-symbols
                target-module
                item
                cur-module-id
                alias))]
          [(Module next-module) (set! cur-module-id next-module)]
          [_ unit])))
    cur-symbols))

(define (build-compiler-symbol-aliases-list
  [all-decls : (& ast.AstDeclList)]
  [decls : (& ast.AstDeclList)]
  [symbols : CompilerSymbols]
  [module-id : i64]) : CompilerSymbols
  (build-compiler-symbol-aliases-list-with-index-offset
    all-decls
    decls
    symbols
    module-id
    0))

(define (compiler-symbol-decl-counts-for-index? [decl : (& ast.AstDecl)]) : bool
  (match decl
    [(or (Import _ _) (IncludeStr _ _) (IncludeStrComptime _ _)
         (IncludeStrLzss _ _) (IncludeBin _ _) (Module _) (ModuleBody _ _)
         (Test _ _ _ _))
      false]
    [_ true]))

(define (compiler-symbol-path-list-repeat
  [decls : (& decls ast.AstDeclList)]
  [path : (& str)]
  [owner-id : i64]) : ast.AstDeclPathList
  (compiler-symbol-path-list-repeat-with-provenance
    decls
    path
    owner-id
    owner-id))

(define (compiler-symbol-path-list-repeat-with-provenance
  [decls : (& decls ast.AstDeclList)]
  [path : (& str)]
  [owner-id : i64]
  [provenance-id : i64]) : ast.AstDeclPathList
  (let
    [count : i64 (ast.ast-decl-list-len (& decls))]
    [out : ast.AstDeclPathList (ast.ast-decl-path-list-with-capacity count)]
    (for [index (iterator.range 0 count)]
      (ast.ast-decl-path-list-push-with-owner-and-provenance-id
        (&mut out)
        (string.copy path)
        owner-id
        provenance-id))
    out))

(define (compiler-symbol-path-at-index
  [decls : (& ast.AstDeclList)]
  [paths : (& ast.AstDeclPathList)]
  [target : i64]
  [index : i64]) : String
  (let
    [cur-index : i64 index]
    (for [position (iterator.range 0 (ast.ast-decl-list-len decls))]
      (let
        [decl (ast.ast-decl-list-ref-borrowed decls position)]
        (match decl
          [(ModuleBody _ body)
            (let
              [body-count : i64 (compiler-decl-list-index-count body)]
              (when
                (< target (+ cur-index body-count))
                (let
                  [path : String (ast.ast-decl-path-list-get paths position "")]
                  [owner-id : i64
                    (ast.ast-decl-path-list-owner-id
                      paths
                      position
                      cbi.compiler-builtin-id-fix-empty)]
                  (return
                    (compiler-symbol-path-at-index
                      body
                      (&
                        (compiler-symbol-path-list-repeat
                          body
                          (& path)
                          owner-id))
                      target
                      cur-index))))
              (+= cur-index body-count))]
          [_
            (when
              (compiler-symbol-decl-counts-for-index? decl)
              (when
                (= target cur-index)
                (return (ast.ast-decl-path-list-get paths position "")))
              (+= cur-index 1))])))
    ""))

(define (compiler-symbols-duplicate-location-suffix
  [first-path : String]
  [duplicate-path : String]) : String
  (if (> (string.string-length first-path) 0)
    (if (> (string.string-length duplicate-path) 0)
      (str_cat.str-cat
        " (first declared in "
        first-path
        "; duplicate in "
        duplicate-path
        ")")
      (str_cat.str-cat " (first declared in " first-path ")"))
    (if (> (string.string-length duplicate-path) 0)
      (str_cat.str-cat " (duplicate in " duplicate-path ")")
      "")))

(define (compiler-symbols-duplicate-value-message-with-paths
  [symbols : (& symbols CompilerSymbols)]
  [all-decls : (& ast.AstDeclList)]
  [all-paths : (& ast.AstDeclPathList)]
  [module-id : i64]
  [name-id : i64]
  [_index : i64]
  [decl-path : (& str)]) : CompilerMaybeString
  (match (compiler-symbols-lookup-value-in-module-id symbols module-id name-id)
    [(Some existing)
      (if (and
        (compiler-symbol-root-module-id? module-id)
        (compiler-symbols-handle-from-nonroot-owner? symbols existing))
        CompilerNoString
        (let
          [first-path : String
            (compiler-symbol-path-at-index
              all-decls
              all-paths
              (compiler-symbol-handle-index existing)
              0)]
          [display-name : String
            (compiler-symbol-module-key-by-id module-id name-id)]
          (CompilerSomeString
            (str_cat.str-cat
              (compiler-symbols-duplicate-value-message display-name)
              (compiler-symbols-duplicate-location-suffix
                first-path
                (string.copy decl-path))))))]
    [(None) CompilerNoString]))

(define (compiler-symbols-duplicate-value-message-for-decl-with-paths-id
  [symbols : (& symbols CompilerSymbols)]
  [all-decls : (& ast.AstDeclList)]
  [all-paths : (& ast.AstDeclPathList)]
  [module-id : i64]
  [decl : (& ast.AstDecl)]
  [index : i64]
  [decl-path : (& str)]) : CompilerMaybeString
  (match decl
    [(or (Def _ name _ _) (DefFn _ name _ _ _ _) (Extern _ name _ _ _)
         (DefDispatch _ name _))
      (compiler-symbols-duplicate-value-message-with-paths
        symbols
        all-decls
        all-paths
        module-id
        name
        index
        decl-path)]
    [(Unsafe inner)
      (compiler-symbols-duplicate-value-message-for-decl-with-paths-id
        symbols
        all-decls
        all-paths
        module-id
        inner
        index
        decl-path)]
    [_ CompilerNoString]))

;; The declared name of a declaration that owns a nominal module/name key.
;; `compiler-symbol-owner-id-for-decl` matches the same declaration kinds.
(define (compiler-symbol-owner-decl-name-id [decl : (& ast.AstDecl)]) : option_i64.Option
  (match decl
    [(or (Def _ name _ _) (DefFn _ name _ _ _ _) (Extern _ name _ _ _)
         (DefMacro _ name _ _ _) (DefDispatch _ name _) (DefEnum _ name _ _)
         (DefEnumLifetimes _ name _ _ _) (DefStruct _ name _ _ _)
         (DefStructLifetimes _ name _ _ _ _))
      (Some name)]
    [_ None]))

(define (compiler-symbol-owner-name-for-decl
  [decl : (& ast.AstDecl)]
  [module-id : i64]) : String
  (match (compiler-symbol-owner-decl-name-id decl)
    [(Some name) (compiler-symbol-module-key-by-id module-id name)]
    [(None) ""]))

(define (compiler-symbol-owner-id-for-decl
  [decl : (& ast.AstDecl)]
  [module-id : i64]) : i64
  (match decl
    [(or (Def _ name _ _) (DefFn _ name _ _ _ _) (Extern _ name _ _ _)
         (DefMacro _ name _ _ _) (DefDispatch _ name _) (DefEnum _ name _ _)
         (DefEnumLifetimes _ name _ _ _) (DefStruct _ name _ _ _)
         (DefStructLifetimes _ name _ _ _ _))
      (compiler-symbol-module-key-id-by-id module-id name)]
    [_ -1]))

(define (compiler-symbols-index-decl
  [symbols : CompilerSymbols]
  [decl : (& ast.AstDecl)]
  [index : i64]
  [module-id : i64]
  [provenance-id : i64]) : CompilerSymbols
  (match symbols
    [(CompilerSymbols values types macros decls owner-module-ids decl-count)
      (let
        [source (ast.ast-decl-unwrapped-ref decl)]
        (+= compiler-symbols-revision 1)
        (compiler-symbol-map-mutated! (&mut types))
        (set! (array-ref decls index) (ast.clone-ast-decl source))
        (set! (array-ref owner-module-ids index) module-id)
        (set!
          (array-ref owner-module-ids (+ (array-length decls) index))
          provenance-id)
        (CompilerSymbols values types macros decls owner-module-ids decl-count))]))

(define (compiler-symbols-owner-module-id-at-index-or
  [symbols : (& symbols CompilerSymbols)]
  [target : i64]
  [fallback : i64]) : i64
  (let
    [owner-module-ids : (& symbols (__tl_dyn-array i64))
      (compiler-symbols-owner-module-ids symbols)]
    (if (or (< target 0) (>= target (compiler-symbols-decl-count symbols)))
      fallback
      (array-ref owner-module-ids target))))

;; The first declaration of module MODULE-ID at or after index FROM, or the
;; declaration count.
(define (compiler-symbols-module-index-from
  [symbols : (& symbols CompilerSymbols)]
  [module-id : i64]
  [from : i64]) : i64
  (let
    [owners : (& symbols (__tl_dyn-array i64))
      (compiler-symbols-owner-module-ids symbols)]
    [count : i64 (compiler-symbols-decl-count symbols)]
    [i : i64 from]
    (while (and (< i count) (!= (array-ref owners i) module-id))
      (+= i 1))
    i))

(define (compiler-symbols-provenance-id-at-index-or
  [symbols : (& symbols CompilerSymbols)]
  [target : i64]
  [fallback : i64]) : i64
  (let
    [owner-module-ids : (& symbols (__tl_dyn-array i64))
      (compiler-symbols-owner-module-ids symbols)]
    (if (or (< target 0) (>= target (compiler-symbols-decl-count symbols)))
      fallback
      (array-ref
        owner-module-ids
        (+ (array-length (compiler-symbols-decls symbols)) target)))))

(define (compiler-symbols-owner-id-at-index-or
  [symbols : (& symbols CompilerSymbols)]
  [target : i64]
  [fallback : i64]) : i64
  (let
    [owner-module-ids : (& symbols (__tl_dyn-array i64))
      (compiler-symbols-owner-module-ids symbols)]
    (if (or (< target 0) (>= target (compiler-symbols-decl-count symbols)))
      fallback
      (let
        [owner-id : i64
          (compiler-symbol-owner-id-for-decl
            (compiler-symbols-decl-ref-at-index symbols target)
            (array-ref owner-module-ids target))]
        (if (< owner-id 0)
          fallback
          owner-id)))))

(define (compiler-symbols-owner-name-at-index
  [symbols : (& symbols CompilerSymbols)]
  [target : i64]) : CompilerMaybeString
  (let
    [owner-module-ids : (& symbols (__tl_dyn-array i64))
      (compiler-symbols-owner-module-ids symbols)]
    (if (or (< target 0) (>= target (compiler-symbols-decl-count symbols)))
      (CompilerNoString)
      (let
        [owner-name : String
          (compiler-symbol-owner-name-for-decl
            (compiler-symbols-decl-ref-at-index symbols target)
            (array-ref owner-module-ids target))]
        (if (> (string.string-length owner-name) 0)
          (CompilerSomeString owner-name)
          (CompilerNoString))))))

;; Compares the display of the nominal `nominal-id` with the name
;; `compiler-symbols-owner-name-at-index` renders for `target`, without
;; rendering that name. When the owner's declared name is renderable and its
;; module is not the root, that name is `module-text "/" name-text`. Only such
;; names with a non-empty module text that does not begin with the macro-local
;; prefix are resolved here; the prefix would make the name read as a hygienic
;; local rather than a qualified name. Every other owner is Unresolved, its
;; name must be rendered, and the display is not computed.
(define (compiler-symbols-owner-name-at-index-compare
  [symbols : (& symbols CompilerSymbols)]
  [target : i64]
  [nominal-id : i64]) : CompilerOwnerNameComparison
  (if (or (< target 0) (>= target (compiler-symbols-decl-count symbols)))
    Unresolved
    (let
      [module-id : i64
        (array-ref (compiler-symbols-owner-module-ids symbols) target)]
      (match (compiler-symbol-owner-decl-name-id
        (compiler-symbols-decl-unwrapped-ref-at-index symbols target))
        [(Some owner-name-id)
          (if (or
            (compiler-symbol-root-module-id? module-id)
            (not (ci.intern-renderable-id? owner-name-id)))
            Unresolved
            (let
              [module-text : String
                (ci.intern-syntax-name-text-or module-id "<structural-module>")]
              [module-len : i64 (string.string-length module-text)]
              (if (or
                (= module-len 0)
                (string.is-string-prefix-at
                  (& module-text)
                  (ci.intern-macro-local-prefix)
                  0))
                Unresolved
                (let
                  [name-text : String (ci.intern-str owner-name-id)]
                  [text : String (ast.ast-nominal-name-id-display nominal-id)]
                  (if (and
                    (=
                      (string.string-length text)
                      (+ module-len (+ 1 (string.string-length name-text))))
                    (string.char-eq (string.string-ref text module-len) '/')
                    (string.is-string-prefix-at (& text) (& module-text) 0)
                    (string.is-string-prefix-at
                      (& text)
                      (& name-text)
                      (+ module-len 1)))
                    Equal
                    Different)))))]
        [(None) Unresolved]))))

(define (build-compiler-symbol-list-in-module
  [decls : (& ast.AstDeclList)]
  [paths : (& ast.AstDeclPathList)]
  [symbols : CompilerSymbols]
  [index : i64]
  [module-id : i64]
  [fallback-provenance-id : i64]) : ResultCompilerSymbols
  (let
    [cur-symbols : CompilerSymbols symbols]
    [cur-index : i64 index]
    [cur-module-id : i64 module-id]
    (for [position (iterator.range 0 (ast.ast-decl-list-len decls))]
      (let
        [decl (ast.ast-decl-list-ref-borrowed decls position)]
        [provenance-id : i64
          (ast.ast-decl-path-list-provenance-id
            paths
            position
            fallback-provenance-id)]
        (match decl
          [(or (Import _ _) (IncludeStr _ _) (IncludeStrComptime _ _)
               (IncludeStrLzss _ _) (IncludeBin _ _) (Test _ _ _ _))
            unit]
          [(Module next-module) (set! cur-module-id next-module)]
          [(ModuleBody name body)
            (let
              [body-count : i64 (compiler-decl-list-index-count body)]
              (set!
                cur-symbols
                (try
                  (build-compiler-symbol-list-in-module
                    body
                    (& (ast.ast-decl-path-list-new))
                    cur-symbols
                    cur-index
                    name
                    provenance-id)))
              (+= cur-index body-count))]
          [_
            (set!
              cur-symbols
              (compiler-symbols-index-decl
                cur-symbols
                decl
                cur-index
                cur-module-id
                provenance-id))
            (set!
              cur-symbols
              (try
                (compiler-symbols-add-decl-in-module
                  cur-symbols
                  cur-module-id
                  decl
                  cur-index)))
            (+= cur-index 1)])))
    (Ok cur-symbols)))

(define (build-compiler-symbol-list-with-paths-in-module
  [all-decls : (& ast.AstDeclList)]
  [all-paths : (& ast.AstDeclPathList)]
  [decls : (& ast.AstDeclList)]
  [paths : (& ast.AstDeclPathList)]
  [symbols : CompilerSymbols]
  [dotted-modules : sym_i64_env.SymI64Env]
  [index : i64]
  [module-id : i64]) : ResultCompilerSymbols
  (let
    ;; Declaration origins use physical source slots. Symbol handles count
    ;; only indexed declarations and include members of nested modules.
    [decl-origin-key : i64 (parser.compiler-parse-decl-list-storage-key decls)]
    [cur-symbols : CompilerSymbols symbols]
    [cur-dotted-modules : sym_i64_env.SymI64Env dotted-modules]
    [cur-index : i64 index]
    [cur-module-id : i64 module-id]
    (for [position (iterator.range 0 (ast.ast-decl-list-len decls))]
      (let
        [decl (ast.ast-decl-list-ref-borrowed decls position)]
        [decl-path : String (ast.ast-decl-path-list-get paths position "")]
        [path-owner-id : i64
          (ast.ast-decl-path-list-owner-id
            paths
            position
            cbi.compiler-builtin-id-fix-empty)]
        [path-provenance-id : i64
          (ast.ast-decl-path-list-provenance-id
            paths
            position
            cbi.compiler-builtin-id-fix-empty)]
        (match decl
          [(or (Import _ _) (IncludeStr _ _) (IncludeStrComptime _ _)
               (IncludeStrLzss _ _) (IncludeBin _ _) (Test _ _ _ _))
            unit]
          [(Module next-module) (set! cur-module-id next-module)]
          [(ModuleBody name body)
            (let
              [body-count : i64 (compiler-decl-list-index-count body)]
              [body-paths : ast.AstDeclPathList
                (compiler-symbol-path-list-repeat-with-provenance
                  body
                  (& decl-path)
                  path-owner-id
                  path-provenance-id)]
              (set!
                cur-symbols
                (try
                  (build-compiler-symbol-list-with-paths-in-module
                    all-decls
                    all-paths
                    body
                    (& body-paths)
                    cur-symbols
                    cur-dotted-modules
                    cur-index
                    name)))
              (+= cur-index body-count))]
          [_
            (match (compiler-symbols-duplicate-value-message-for-decl-with-paths-id
              (& cur-symbols)
              all-decls
              all-paths
              cur-module-id
              decl
              cur-index
              (& decl-path))
              [(CompilerSomeString message)
                (compiler-symbols-note-last-error!
                  decl-origin-key
                  (+ decls.offset position)
                  decl
                  decl-path)
                (return (Err message))]
              [CompilerNoString unit])
            ;; Keep the cheap expression/member fallback current for later
            ;; registry diagnostics. Look up cold origins only on failure.
            (compiler-symbols-note-last-error-fallback! decl decl-path)
            (set!
              cur-symbols
              (compiler-symbols-index-decl
                cur-symbols
                decl
                cur-index
                (if (and
                  ;; Source nominal declarations loaded through a legacy path
                  ;; retain flat aliases and the dotted import's canonical owner.
                  (not (ast.ast-decl-comptime-only? decl))
                  (match decl
                    [(or (DefEnum _ _ _ _) (DefEnumLifetimes _ _ _ _ _)) true]
                    [_ false]))
                  (let
                    [resolved-owner : i64
                      (compiler-symbols-dotted-path-owner-module-id
                        cur-dotted-modules
                        path-owner-id)]
                    (if (>= resolved-owner 0)
                      (begin
                        (set!
                          cur-dotted-modules
                          (sym_i64_env.sym-i64-bind-id
                            cur-dotted-modules
                            path-owner-id
                            resolved-owner))
                        resolved-owner)
                      cur-module-id))
                  cur-module-id)
                path-provenance-id))
            (match (compiler-symbols-add-decl-in-module
              cur-symbols
              cur-module-id
              decl
              cur-index)
              [(Ok next-symbols)
                (set! cur-symbols next-symbols)
                (+= cur-index 1)]
              [(Err message)
                (unless
                  (compiler-symbols-last-error-at-member? decl)
                  (compiler-symbols-note-last-error!
                    decl-origin-key
                    (+ decls.offset position)
                    decl
                    (string.copy (& compiler-symbols-last-error-path))))
                (return (Err message))])])))
    (Ok cur-symbols)))

(define (build-compiler-symbols [program : (& program ast.AstProgram)]) : ResultCompilerSymbols
  (match program
    [(Program decls)
      (let
        [symbols
          (try
            (build-compiler-symbol-list-in-module
              decls
              (& (ast.ast-decl-path-list-new))
              (compiler-symbols-empty-with-decls
                (compiler-decl-list-index-count decls))
              0
              (compiler-symbol-root-module-id)
              cbi.compiler-builtin-id-fix-empty))]
        [aliased : CompilerSymbols
          (build-compiler-symbol-aliases-list
            decls
            decls
            symbols
            (compiler-symbol-root-module-id))]
        (Ok aliased))]))

(define (build-compiler-symbols-with-paths-and-capacity
  [program : (& program ast.AstProgram)]
  [paths : (& ast.AstDeclPathList)]
  [requested-capacity : i64]) : ResultCompilerSymbols
  (match program
    [(Program decls)
      (let
        [dotted-modules : sym_i64_env.SymI64Env
          (compiler-symbols-dotted-modules decls)]
        [decl-count : i64 (compiler-decl-list-index-count decls)]
        [symbols
          (try
            (build-compiler-symbol-list-with-paths-in-module
              decls
              paths
              decls
              paths
              (compiler-symbols-empty-with-decls-and-capacity
                decl-count
                (if (> requested-capacity decl-count)
                  requested-capacity
                  decl-count))
              dotted-modules
              0
              (compiler-symbol-root-module-id)))]
        [aliased : CompilerSymbols
          (build-compiler-symbol-aliases-list
            decls
            decls
            symbols
            (compiler-symbol-root-module-id))]
        (Ok aliased))]))

(define (build-compiler-symbols-with-paths
  [program : (& ast.AstProgram)]
  [paths : (& ast.AstDeclPathList)]) : ResultCompilerSymbols
  (build-compiler-symbols-with-paths-and-capacity program paths 0))

(define (build-compiler-symbols-diagnostic-with-paths
  [program : (& ast.AstProgram)]
  [paths : (& ast.AstDeclPathList)]) : ResultCompilerSymbolsDiagnostic
  (compiler-symbols-clear-last-error!)
  (match (build-compiler-symbols-with-paths program paths)
    [(Ok symbols) (Ok symbols)]
    [(Err message) (Err (box (compiler-symbols-last-error-diagnostic message)))]))

(define (build-compiler-symbols-diagnostic-with-paths-and-capacity
  [program : (& ast.AstProgram)]
  [paths : (& ast.AstDeclPathList)]
  [capacity : i64]) : ResultCompilerSymbolsDiagnostic
  (compiler-symbols-clear-last-error!)
  (match (build-compiler-symbols-with-paths-and-capacity program paths capacity)
    [(Ok symbols) (Ok symbols)]
    [(Err message) (Err (box (compiler-symbols-last-error-diagnostic message)))]))

;; Extend the owned symbol storage with one additive splice. Existing handles
;; remain stable; new declarations receive handles at the old logical end. The
;; splice-local alias pass uses the same offset, so an unqualified marker that
;; imports the freshly generated module points at the appended declarations.
;; Callers keep the whole-program rebuild as the diagnostic fallback on error.
(define (compiler-symbols-decls-declare-module-id?
  [decls : (& ast.AstDeclList)]
  [target-module-id : i64]) : bool
  (let
    [count : i64 (ast.ast-decl-list-len decls)]
    (for [index (iterator.range 0 count)]
      (let
        [decl (ast.ast-decl-list-ref-borrowed decls index)]
        (match decl
          [(Module module-id)
            (when (= module-id target-module-id) (return true))]
          [(ModuleBody module-id body-box)
            (when
              (or
                (= module-id target-module-id)
                (compiler-symbols-decls-declare-module-id?
                  body-box
                  target-module-id))
              (return true))]
          [(Unsafe inner-box)
            (match inner-box
              [(ModuleBody module-id body-box)
                (when
                  (or
                    (= module-id target-module-id)
                    (compiler-symbols-decls-declare-module-id?
                      body-box
                      target-module-id))
                  (return true))]
              [_ unit])]
          [_ unit])))
    false))

(define (compiler-symbols-insert-import-safe?
  [all-decls : (& ast.AstDeclList)]
  [target-module : i64]
  [alias : i64]) : bool
  (or
    (compiler-symbols-decls-declare-module-id? all-decls target-module)
    (not (= alias cbi.compiler-builtin-id-fix-empty))))

(define (compiler-symbols-insert-aliases-self-contained?
  [all-decls : (& ast.AstDeclList)]
  [decls : (& ast.AstDeclList)]) : bool
  (let
    [count : i64 (ast.ast-decl-list-len decls)]
    (for [index (iterator.range 0 count)]
      (let
        [decl (ast.ast-decl-list-ref-borrowed decls index)]
        (unless
          (match decl
            [(Import decl-meta (Spec _ _ (Some target-module) (Some alias) _))
              (compiler-symbols-insert-import-safe?
                all-decls
                target-module
                alias)]
            ;; File-backed imports do not install symbol/registry aliases. The
            ;; macro walk materializes them immediately afterward; that path
            ;; performs the conservative whole-program rebuild unless the import
            ;; loads no new declarations.
            [(or (Import _ (Spec _ _ (Some _) (No) _)) (Import _ _)) true]
            [(ModuleBody _ body-box)
              (compiler-symbols-insert-aliases-self-contained?
                all-decls
                body-box)]
            [(Unsafe inner-box)
              (match inner-box
                [(Import
                    decl-meta
                    (Spec _ _ (Some target-module) (Some alias) _))
                  (compiler-symbols-insert-import-safe?
                    all-decls
                    target-module
                    alias)]
                [(or (Import _ (Spec _ _ (Some _) (No) _)) (Import _ _)) true]
                [_ true])]
            [_ true])
          (return false))))
    true))

(define (compiler-symbols-insert-decls
  [symbols : CompilerSymbols]
  [decls : (& ast.AstDeclList)]
  [paths : (& ast.AstDeclPathList)]
  [module-id : i64]) : ResultCompilerSymbols
  (let
    [old-count : i64 (compiler-symbols-decl-count (& symbols))]
    [added-count : i64 (compiler-decl-list-index-count decls)]
    [grown : CompilerSymbols
      (compiler-symbols-ensure-decl-capacity symbols (+ old-count added-count))]
    [appended
      (try
        (build-compiler-symbol-list-in-module
          decls
          paths
          grown
          old-count
          module-id
          cbi.compiler-builtin-id-fix-empty))]
    ;; The alias pass reads the owner of each appended declaration.
    (Ok
      (build-compiler-symbol-aliases-list-with-index-offset
        decls
        decls
        (compiler-symbols-with-decl-count appended (+ old-count added-count))
        module-id
        old-count))))

(define (compiler-registries-lookup-variant-id
  [registries : (& registries CompilerRegistries)]
  [name-id : i64]) : option_i64.Option
  (match registries
    [(CompilerRegistries variants _ _)
      (match (compiler-symbol-map-lookup-id
        (& variants)
        (compiler-symbol-name-id-key name-id))
        [(Some handle) (Some handle)]
        [(None)
          (match (compiler-symbol-dotted-variant-key-id name-id)
            [(Some key-id) (compiler-symbol-map-lookup-id (& variants) key-id)]
            [(None) None])])]))

(define (compiler-registries-lookup-variant-key-id
  [registries : (& registries CompilerRegistries)]
  [key-id : i64]) : option_i64.Option
  (match registries
    [(CompilerRegistries variants _ _)
      (compiler-symbol-map-lookup-id (& variants) key-id)]))

(define (compiler-registries-lookup-struct-field-id
  [registries : (& registries CompilerRegistries)]
  [struct-name-id : i64]
  [field-name-id : i64]) : option_i64.Option
  (match registries
    [(CompilerRegistries _ fields _)
      (compiler-symbol-map-lookup-id
        (& fields)
        (compiler-struct-field-key-id-by-id struct-name-id field-name-id))]))

(define (compiler-registries-lookup-variant-id-or
  [registries : (& registries CompilerRegistries)]
  [name-id : i64]
  [fallback : i64]) : i64
  (match registries
    [(CompilerRegistries variants _ _)
      (let
        [handle : i64
          (compiler-symbol-map-lookup-handle-id
            (& variants)
            (compiler-symbol-name-id-key name-id))]
        (if (>= handle 0)
          handle
          (match (compiler-symbol-dotted-variant-key-id name-id)
            [(Some key-id)
              (let
                [variant-handle : i64
                  (compiler-symbol-map-lookup-handle-id (& variants) key-id)]
                (if (>= variant-handle 0)
                  variant-handle
                  fallback))]
            [(None) fallback])))]))

(define (compiler-registries-lookup-variant-key-id-or
  [registries : (& registries CompilerRegistries)]
  [key-id : i64]
  [fallback : i64]) : i64
  (match registries
    [(CompilerRegistries variants _ _)
      (let
        [handle : i64
          (compiler-symbol-map-lookup-handle-id (& variants) key-id)]
        (if (>= handle 0)
          handle
          fallback))]))

(define (compiler-registries-lookup-struct-field-id-or
  [registries : (& registries CompilerRegistries)]
  [struct-name-id : i64]
  [field-name-id : i64]
  [fallback : i64]) : i64
  (match registries
    [(CompilerRegistries _ fields _)
      (let
        [handle : i64
          (compiler-symbol-map-lookup-handle-id
            (& fields)
            (compiler-struct-field-key-id-by-id struct-name-id field-name-id))]
        (if (>= handle 0)
          handle
          fallback))]))

(define (compiler-registries-add-variant-in-module-id
  [registries : CompilerRegistries]
  [module-id : i64]
  [enum-name-id : i64]
  [name-id : i64]
  [enum-index : i64]
  [variant-index : i64]) : ResultCompilerRegistries
  (if (not (compiler-registry-indexes-encodable? enum-index variant-index))
    (Err
      (compiler-registry-limit-message
        "enum"
        (compiler-symbol-module-key-by-id module-id enum-name-id)
        "variants"
        enum-index))
    (let
      [qualified-name-id : i64
        (compiler-enum-qualified-variant-name-id enum-name-id name-id)]
      [qualified-key-id : i64
        (compiler-symbol-module-key-id-by-id module-id qualified-name-id)]
      [module-name-key-id : i64
        (compiler-symbol-module-key-id-by-id module-id name-id)]
      [name-key-id : i64 (compiler-symbol-name-id-key name-id)]
      [handle : i64
        (compiler-registry-make-handle
          (compiler-symbol-kind-enum-variant)
          enum-index
          variant-index)]
      (match registries
        [(CompilerRegistries variants fields identity)
          (if (compiler-symbol-map-contains-id? (& variants) qualified-key-id)
            (Err
              (compiler-registries-duplicate-variant-message
                (compiler-symbol-module-key-by-id module-id qualified-name-id)))
            (begin
              (compiler-symbol-map-bind-id!
                (&mut variants)
                qualified-key-id
                handle)
              (let
                [aliases1 : CompilerRegistries
                  (if (= module-name-key-id qualified-key-id)
                    (CompilerRegistries variants fields identity)
                    (compiler-registries-add-variant-alias-key-id
                      (CompilerRegistries variants fields identity)
                      module-name-key-id
                      handle))]
                [aliases2 : CompilerRegistries
                  (if (or
                    (= name-key-id qualified-key-id)
                    (= name-key-id module-name-key-id))
                    aliases1
                    (compiler-registries-add-variant-alias-key-id
                      aliases1
                      name-key-id
                      handle))]
                (Ok aliases2))))]))))

(define (compiler-registries-add-field-in-module-id
  [registries : CompilerRegistries]
  [module-id : i64]
  [struct-name-id : i64]
  [field-name-id : i64]
  [struct-index : i64]
  [field-index : i64]) : ResultCompilerRegistries
  (if (not (compiler-registry-indexes-encodable? struct-index field-index))
    (Err
      (compiler-registry-limit-message
        "struct"
        (compiler-symbol-module-key-by-id module-id struct-name-id)
        "fields"
        struct-index))
    (match registries
      [(CompilerRegistries variants fields identity)
        (let
          [key-id : i64
            (compiler-struct-field-key-id-in-module-by-id
              module-id
              struct-name-id
              field-name-id)]
          (if (compiler-symbol-map-contains-id? (& fields) key-id)
            (Err
              (compiler-registries-duplicate-field-message
                (compiler-symbol-module-key-by-id module-id struct-name-id)
                (ci.intern-str field-name-id)))
            (begin
              (compiler-symbol-map-bind-id!
                (&mut fields)
                key-id
                (compiler-registry-make-handle
                  (compiler-symbol-kind-struct-field)
                  struct-index
                  field-index))
              (Ok (CompilerRegistries variants fields identity)))))])))

(define (compiler-registries-add-field-alias
  [registries : CompilerRegistries]
  [module-id : i64]
  [struct-name-id : i64]
  [field-name-id : i64]
  [handle : i64]) : CompilerRegistries
  (match registries
    [(CompilerRegistries variants fields identity)
      (let
        [key-id : i64
          (compiler-struct-field-key-id-in-module-by-id
            module-id
            struct-name-id
            field-name-id)]
        (if (compiler-symbol-map-contains-id? (& fields) key-id)
          (CompilerRegistries variants fields identity)
          (begin
            (compiler-symbol-map-bind-id! (&mut fields) key-id handle)
            (CompilerRegistries variants fields identity))))]))

(define (compiler-registries-add-variant-aliases-list
  [registries : CompilerRegistries]
  [alias-id : i64]
  [enum-name-id : i64]
  [variants : (& ast.AstVariantDefList)]
  [enum-index : i64]
  [variant-index : i64]) : CompilerRegistries
  (if (>= variant-index (ast.ast-variant-def-list-len variants))
    registries
    (match (ast.ast-variant-def-list-get
      variants
      variant-index
      (ast.ast-variant-def-fallback))
      [(Def name _ _)
        (let
          [qualified-name-id : i64
            (compiler-enum-qualified-variant-name-id enum-name-id name)]
          [handle : i64
            (compiler-registry-make-handle
              (compiler-symbol-kind-enum-variant)
              enum-index
              variant-index)]
          (compiler-registries-add-variant-aliases-list
            (compiler-registries-add-variant-alias-key-id
              (compiler-registries-add-variant-alias-key-id
                registries
                (compiler-symbol-module-key-id-by-id alias-id name)
                handle)
              (compiler-symbol-module-key-id-by-id alias-id qualified-name-id)
              handle)
            alias-id
            enum-name-id
            variants
            enum-index
            (+ variant-index 1)))])))

(define (compiler-registries-add-field-aliases-list
  [registries : CompilerRegistries]
  [module-id : i64]
  [struct-name-id : i64]
  [fields : (& ast.AstFieldDefList)]
  [struct-index : i64]
  [field-index : i64]) : CompilerRegistries
  (if (>= field-index (ast.ast-field-def-list-len fields))
    registries
    (match (ast.ast-field-def-list-get
      fields
      field-index
      (ast.ast-field-def-fallback))
      [(Def name _ _ _)
        (compiler-registries-add-field-aliases-list
          (compiler-registries-add-field-alias
            registries
            module-id
            struct-name-id
            (ci.intern-syntax-id-value name)
            (compiler-registry-make-handle
              (compiler-symbol-kind-struct-field)
              struct-index
              field-index))
          module-id
          struct-name-id
          fields
          struct-index
          (+ field-index 1))])))

(define (compiler-registries-add-decl-alias-in-module
  [registries : CompilerRegistries]
  [alias-id : i64]
  [decl : (& ast.AstDecl)]
  [index : i64]) : CompilerRegistries
  (match decl
    [(or (DefEnum _ name _ variants) (DefEnumLifetimes _ name _ _ variants))
      (compiler-registries-add-variant-aliases-list
        registries
        alias-id
        name
        (& variants)
        index
        0)]
    [(or (DefStruct _ name _ _ fields) (DefStructLifetimes _ name _ _ _ fields))
      (compiler-registries-add-field-aliases-list
        registries
        alias-id
        name
        (& fields)
        index
        0)]
    [_ registries]))

(define (compiler-registries-add-module-aliases-indexed
  [registries : CompilerRegistries]
  [decls : (& decls ast.AstDeclList)]
  [index : (& ModuleDeclIndex)]
  [target-module-id : i64]
  [alias-id : i64]
  [handle-index-offset : i64]) : CompilerRegistries
  (let
    [head : i64 (compiler-module-decl-index-head index target-module-id)]
    (match index
      [(ModuleDeclIndex _ _ _ ent-pos ent-ridx ent-next)
        (let
          [decl-offset : i64 decls.offset]
          [slots : (__tl_dyn-array ast.AstDecl) decls.slots]
          [cur-registries : CompilerRegistries registries]
          [k : i64 head]
          (while (>= k 0)
            (set!
              cur-registries
              (compiler-registries-add-decl-alias-in-module
                cur-registries
                alias-id
                (& (array-ref slots (+ decl-offset (array-ref ent-pos k))))
                (+ handle-index-offset (array-ref ent-ridx k))))
            (set! k (array-ref ent-next k)))
          cur-registries)])))

(define (build-compiler-registry-aliases-list-with-index-offset
  [all-decls : (& ast.AstDeclList)]
  [decls : (& ast.AstDeclList)]
  [registries : CompilerRegistries]
  [module-id : i64]
  [handle-index-offset : i64]) : CompilerRegistries
  (let
    ;; The index only serves the alias walk below; the registries it feeds stay
    ;; in the caller's arena.
    [index-arena : arena.Arena (arena.make)]
    [decl-index
      (in-arena
        index-arena
        (compiler-symbols-build-module-decl-index all-decls))]
    [result : CompilerRegistries
      (let
        [cur-registries : CompilerRegistries registries]
        [cur-module-id : i64 module-id]
        [decl-count : i64 (ast.ast-decl-list-len decls)]
        [decl-offset : i64 decls.offset]
        (for [index (iterator.range 0 decl-count)]
          (let
            [next-registries : CompilerRegistries
              (match (& (array-ref decls.slots (+ decl-offset index)))
                [(Module next-module)
                  (set! cur-module-id next-module)
                  cur-registries]
                [(Import
                    decl-meta
                    (Spec _ _ (Some target-module) (Some alias) _))
                  (if (= alias cbi.compiler-builtin-id-fix-empty)
                    (compiler-registries-add-module-aliases-indexed
                      cur-registries
                      all-decls
                      (& decl-index)
                      target-module
                      (compiler-symbols-import-alias-key-id cur-module-id alias)
                      handle-index-offset)
                    cur-registries)]
                [_ cur-registries])]
            (set! cur-registries next-registries)))
        cur-registries)]
    (arena.destroy-safe! index-arena)
    result))

(define (build-compiler-registry-aliases-list
  [all-decls : (& ast.AstDeclList)]
  [decls : (& ast.AstDeclList)]
  [registries : CompilerRegistries]
  [module-id : i64]) : CompilerRegistries
  (build-compiler-registry-aliases-list-with-index-offset
    all-decls
    decls
    registries
    module-id
    0))

(define (build-compiler-variant-registry-list-in-module
  [variants : (& ast.AstVariantDefList)]
  [registries : CompilerRegistries]
  [module-id : i64]
  [path : String]
  [enum-name-id : i64]
  [enum-index : i64]
  [variant-index : i64]) : ResultCompilerRegistries
  (if (>= variant-index (ast.ast-variant-def-list-len variants))
    (Ok registries)
    (match (ast.ast-variant-def-list-get
      variants
      variant-index
      (ast.ast-variant-def-fallback))
      [(Def name _ _)
        (match (compiler-registries-add-variant-in-module-id
          registries
          module-id
          enum-name-id
          name
          enum-index
          variant-index)
          [(Ok next-registries)
            (build-compiler-variant-registry-list-in-module
              variants
              next-registries
              module-id
              path
              enum-name-id
              enum-index
              (+ variant-index 1))]
          [(Err message)
            (set! compiler-symbols-last-error-path path)
            (compiler-symbols-note-last-error-member-span!
              (parser.compiler-parse-variant-def-list-span-get
                variants
                variant-index
                (ast.ast-decl-span-fallback)))
            (Err message)])])))

(define (build-compiler-field-registry-list
  [fields : (& ast.AstFieldDefList)]
  [registries : CompilerRegistries]
  [seen : (&mut seen CompilerSymbolMap)]
  [module-id : i64]
  [path : String]
  [struct-name-id : i64]
  [struct-index : i64]
  [field-index : i64]) : ResultCompilerRegistries
  (if (>= field-index (ast.ast-field-def-list-len fields))
    (Ok registries)
    (match (ast.ast-field-def-list-get
      fields
      field-index
      (ast.ast-field-def-fallback))
      [(Def name _ _ _)
        (let
          [name-id : i64 (ci.intern-syntax-id-value name)]
          (if (not
            (compiler-symbol-map-put-if-absent! seen name-id field-index))
            (begin
              (set! compiler-symbols-last-error-path path)
              (compiler-symbols-note-last-error-member-span!
                (parser.compiler-parse-field-def-list-span-get
                  fields
                  field-index
                  (ast.ast-decl-span-fallback)))
              (Err
                (compiler-registries-duplicate-field-message
                  (compiler-symbol-module-key-by-id module-id struct-name-id)
                  (ci.intern-str name-id))))
            (match (compiler-registries-add-field-in-module-id
              registries
              module-id
              struct-name-id
              name-id
              struct-index
              field-index)
              [(Ok next-registries)
                (build-compiler-field-registry-list
                  fields
                  next-registries
                  seen
                  module-id
                  path
                  struct-name-id
                  struct-index
                  (+ field-index 1))]
              [(Err message)
                (set! compiler-symbols-last-error-path path)
                (compiler-symbols-note-last-error-member-span!
                  (parser.compiler-parse-field-def-list-span-get
                    fields
                    field-index
                    (ast.ast-decl-span-fallback)))
                (Err message)])))])))

(define (build-compiler-registry-list-in-module
  [decls : (& ast.AstDeclList)]
  [paths : (& ast.AstDeclPathList)]
  [registries : CompilerRegistries]
  [index : i64]
  [module-id : i64]) : ResultCompilerRegistries
  (let
    [cur-registries : CompilerRegistries registries]
    [cur-index : i64 index]
    [cur-module-id : i64 module-id]
    [position : i64 0]
    [decl-count : i64 (ast.ast-decl-list-len decls)]
    [decl-offset : i64 decls.offset]
    (while (< position decl-count)
      (let
        [decl (& (array-ref decls.slots (+ decl-offset position)))]
        [decl-path : String (ast.ast-decl-path-list-get paths position "")]
        (match decl
          [(or (Import _ _) (IncludeStr _ _) (IncludeStrComptime _ _)
               (IncludeStrLzss _ _) (IncludeBin _ _) (Test _ _ _ _))
            (+= position 1)]
          [(Module next-module)
            (+= position 1)
            (set! cur-module-id next-module)]
          [(ModuleBody name body)
            (let
              [body-count : i64 (compiler-decl-list-index-count body)]
              [body-paths : ast.AstDeclPathList
                (compiler-symbol-path-list-repeat
                  body
                  (& decl-path)
                  (ast.ast-decl-path-list-owner-id
                    paths
                    position
                    cbi.compiler-builtin-id-fix-empty))]
              (match (build-compiler-registry-list-in-module
                body
                (& body-paths)
                cur-registries
                cur-index
                name)
                [(Ok next-registries)
                  (+= position 1)
                  (set! cur-registries next-registries)
                  (+= cur-index body-count)]
                [(Err message) (return (Err message))]))]
          [(or (DefEnum _ name _ variants)
               (DefEnumLifetimes _ name _ _ variants))
            (match (build-compiler-variant-registry-list-in-module
              variants
              cur-registries
              cur-module-id
              decl-path
              name
              cur-index
              0)
              [(Ok next-registries)
                (+= position 1)
                (set! cur-registries next-registries)
                (+= cur-index 1)]
              [(Err message) (return (Err message))])]
          [(or (DefStruct _ name _ _ fields)
               (DefStructLifetimes _ name _ _ _ fields))
            (match (build-compiler-field-registry-list
              fields
              cur-registries
              (&mut
                (compiler-symbol-map-with-capacity
                  (* 2 (ast.ast-field-def-list-len fields))))
              cur-module-id
              decl-path
              name
              cur-index
              0)
              [(Ok next-registries)
                (+= position 1)
                (set! cur-registries next-registries)
                (+= cur-index 1)]
              [(Err message) (return (Err message))])]
          [_
            (+= position 1)
            (+= cur-index 1)])))
    (Ok cur-registries)))

(define (build-compiler-registries-for-decls-with-paths
  [decls : (& ast.AstDeclList)]
  [paths : (& ast.AstDeclPathList)]) : ResultCompilerRegistries
  (let
    [registries
      (try
        (build-compiler-registry-list-in-module
          decls
          paths
          (compiler-registries-empty)
          0
          (compiler-symbol-root-module-id)))]
    [aliased : CompilerRegistries
      (build-compiler-registry-aliases-list
        decls
        decls
        registries
        (compiler-symbol-root-module-id))]
    (Ok aliased)))

(define (build-compiler-registries-with-symbols
  [program : (& ast.AstProgram)]
  [_symbols : (& CompilerSymbols)]) : ResultCompilerRegistries
  (match program
    [(Program decls)
      (build-compiler-registries-for-decls-with-paths
        decls
        (&
          (compiler-symbol-path-list-repeat
            decls
            ""
            cbi.compiler-builtin-id-fix-empty)))]))

;; Companion to compiler-symbols-insert-decls: when symbol handles append, new
;; registry owners use the same append index and no existing owner shifts.
(define (compiler-registries-append-decls
  [registries : CompilerRegistries]
  [decls : (& ast.AstDeclList)]
  [paths : (& ast.AstDeclPathList)]
  [append-index : i64]
  [module-id : i64]) : ResultCompilerRegistries
  (let
    [appended
      (try
        (build-compiler-registry-list-in-module
          decls
          paths
          registries
          append-index
          module-id))]
    (Ok
      (build-compiler-registry-aliases-list-with-index-offset
        decls
        decls
        appended
        module-id
        append-index))))

(define (build-compiler-registries-diagnostic-with-symbols-and-paths
  [program : (& ast.AstProgram)]
  [_symbols : (& CompilerSymbols)]
  [paths : (& ast.AstDeclPathList)]) : ResultCompilerRegistriesDiagnostic
  (compiler-symbols-clear-last-error!)
  (match program
    [(Program decls)
      (match (build-compiler-registries-for-decls-with-paths decls paths)
        [(Ok registries) (Ok registries)]
        [(Err message)
          (Err (box (compiler-symbols-last-error-diagnostic message)))])]))

(define (build-compiler-registries [program : (& program ast.AstProgram)]) : ResultCompilerRegistries
  (let
    [symbols (try (build-compiler-symbols program))]
    (build-compiler-registries-with-symbols program (& symbols))))

(define (compiler-symbols-decl-valid-index?
  [symbols : (& symbols CompilerSymbols)]
  [target : i64]) : bool
  (and (>= target 0) (< target (compiler-symbols-decl-count symbols))))

(define (compiler-symbols-decl-ref-at-index
  [symbols : (& symbols CompilerSymbols)]
  [target : i64]) : (& symbols ast.AstDecl)
  (match symbols
    [(CompilerSymbols _ _ _ decls _ _)
      (let
        [decl (& (array-ref decls target))]
        (match decl
          [(Module _) (compiler-symbols-resolved-decl-ref symbols target)]
          [_ decl]))]))

;; Slot `target` after storing its deferred declaration over the placeholder.
(define (compiler-symbols-resolved-decl-ref
  [symbols : (& symbols CompilerSymbols)]
  [target : i64])
  (:cold) : (& symbols ast.AstDecl)
  (match symbols
    [(CompilerSymbols _ _ _ decls owners _)
      (let
        [address : i64 (array-ref owners (- (array-length owners) 1))]
        (when
          (!= address 0)
          (unsafe
            (let
              [deferred : CompilerDeferredDecls
                (ptr-read
                  (int->ptr (cast address : u64) : (Ptr CompilerDeferredDecls)))]
              [resolve deferred.resolve]
              (ptr-write!
                (ptr-offset
                  (ptr-cast
                    (__tl_array-data (deref decls))
                    : (MutPtr ast.AstDecl))
                  target)
                (resolve deferred.context (- target deferred.base))))))
        (& (array-ref decls target)))]))

;; The index of the first deferred declaration, or -1.
(define (compiler-symbols-deferred-base [symbols : (& CompilerSymbols)]) : i64
  (let
    [owners (compiler-symbols-owner-module-ids symbols)]
    [address : i64 (array-ref owners (- (array-length owners) 1))]
    (if (= address 0)
      -1
      (unsafe
        (ptr-read (int->ptr (cast address : u64) : (Ptr CompilerDeferredDecls))).base))))

;; Let the `Module` placeholders from `base` on resolve through `resolve`.
(define (compiler-symbols-set-deferred!
  [symbols : (& CompilerSymbols)]
  [deferred : CompilerDeferredDecls]) : unit
  (let
    [cell : (__tl_dyn-array CompilerDeferredDecls) (__tl_make-array deferred)]
    [owners (compiler-symbols-owner-module-ids symbols)]
    (unsafe
      (ptr-write!
        (ptr-offset
          (ptr-cast (__tl_array-data (deref owners)) : (MutPtr i64))
          (- (array-length owners) 1))
        (cast (ptr->int (__tl_array-data cell)) : i64)))))

(define (compiler-symbols-decl-unwrapped-ref-at-index
  [symbols : (& symbols CompilerSymbols)]
  [target : i64]) : (& symbols ast.AstDecl)
  (ast.ast-decl-unwrapped-ref
    (compiler-symbols-decl-ref-at-index symbols target)))

(define (compiler-symbols-decl-at-index
  [symbols : (& symbols CompilerSymbols)]
  [target : i64]) : parser.ResultAstDecl
  (let
    [decls : (& symbols (__tl_dyn-array ast.AstDecl))
      (compiler-symbols-decls symbols)]
    (if (or (< target 0) (>= target (compiler-symbols-decl-count symbols)))
      (Err "symbols: declaration index not found")
      (let
        [_resolved (compiler-symbols-decl-ref-at-index symbols target)]
        (Ok (owned_view.compiler-owned-element-view decls target))))))

(define (compiler-variant-types-at-index
  [variants : (& ast.AstVariantDefList)]
  [target : i64]
  [index : i64]) : parser.ResultAstTypeList
  (if (or (< target index) (>= target (ast.ast-variant-def-list-len variants)))
    (Err "symbols: variant index not found")
    (match (ast.ast-variant-def-list-get
      variants
      target
      (ast.ast-variant-def-fallback))
      [(Def _ fields _) (Ok fields)])))

(define (compiler-variant-name-id-at-index
  [variants : (& ast.AstVariantDefList)]
  [target : i64]
  [index : i64]) : option_i64.Option
  (if (>= index (ast.ast-variant-def-list-len variants))
    None
    (match (ast.ast-variant-def-list-get
      variants
      index
      (ast.ast-variant-def-fallback))
      [(Def name-id _ _)
        (if (= target index)
          (Some name-id)
          (compiler-variant-name-id-at-index variants target (+ index 1)))])))

(define (compiler-field-type-at-index
  [fields : (& ast.AstFieldDefList)]
  [target : i64]) : parser.ResultAstType
  (if (or (< target 0) (>= target (ast.ast-field-def-list-len fields)))
    (Err "symbols: field index not found")
    (match (ast.ast-field-def-list-get
      fields
      target
      (ast.ast-field-def-fallback))
      [(Def _ ty _ _) (Ok ty)])))

(define (compiler-registries-variant-fields-indexed
  [symbols : (& symbols CompilerSymbols)]
  [handle : i64]) : parser.ResultAstTypeList
  (let
    [decl
      (try
        (compiler-symbols-decl-at-index
          symbols
          (compiler-registry-handle-owner-index handle)))]
    (match decl
      [(or (DefEnum _ _ _ variants) (DefEnumLifetimes _ _ _ _ variants))
        (compiler-variant-types-at-index
          (& variants)
          (compiler-registry-handle-child-index handle)
          0)]
      [_ (Err "symbols: variant owner is not enum")])))

(define (compiler-registries-variant-name-id-indexed
  [symbols : (& symbols CompilerSymbols)]
  [handle : i64]) : option_i64.Option
  (match (compiler-symbols-decl-at-index
    symbols
    (compiler-registry-handle-owner-index handle))
    [(Ok decl)
      (match decl
        [(or (DefEnum _ _ _ variants) (DefEnumLifetimes _ _ _ _ variants))
          (compiler-variant-name-id-at-index
            (& variants)
            (compiler-registry-handle-child-index handle)
            0)]
        [_ None])]
    [(Err _) None]))

(define (compiler-registries-struct-field-type-indexed
  [symbols : (& symbols CompilerSymbols)]
  [handle : i64]) : parser.ResultAstType
  (let
    [decls : (& symbols (__tl_dyn-array ast.AstDecl))
      (compiler-symbols-decls symbols)]
    [owner-index : i64 (compiler-registry-handle-owner-index handle)]
    [child-index : i64 (compiler-registry-handle-child-index handle)]
    (if (or
      (< owner-index 0)
      (>= owner-index (compiler-symbols-decl-count symbols)))
      (Err "symbols: declaration index not found")
      (match (& (array-ref decls owner-index))
        [(or (DefStruct _ _ _ _ fields) (DefStructLifetimes _ _ _ _ _ fields))
          (compiler-field-type-at-index (& fields) child-index)]
        [_ (Err "symbols: field owner is not struct")]))))

(define (compiler-symbols-decl-name-id-at-index
  [symbols : (& symbols CompilerSymbols)]
  [target : i64]) : i64
  (unless (compiler-symbols-decl-valid-index? symbols target) (return -1))
  (let
    [decls (compiler-symbols-decls symbols)]
    (match (& (array-ref decls target))
      ;; A `Module` is a placeholder and already names its declaration.
      [(or (Def _ name _ _) (DefFn _ name _ _ _ _) (DefMacro _ name _ _ _)
           (Extern _ name _ _ _) (DefDispatch _ name _) (DefEnum _ name _ _)
           (DefEnumLifetimes _ name _ _ _) (DefStruct _ name _ _ _)
           (DefStructLifetimes _ name _ _ _ _) (Module name))
        name]
      [_ -1])))