;; Stage 1/3 shared TLI producer. The checked context and its process-local IDs stay here.
(import compiler_abi as abi)
(import compiler_tli_types as tli)
(import compiler_tli_codec as codec)
(import compiler_tli_hydrate as hydrate)
(import compiler_tli_compact_ir as compact_ir)
(import compiler_ast_types as ast)
(import compiler_backend as backend)
(import compiler_backend_operands as be_operand)
(import compiler_backend_state as be_state)
(import compiler_opt_level as opt_level)
(import compiler_load as load)
(import compiler_optimize as opt)
(import compiler_parse_core as parser)
(import compiler_profile_state as profile_state)
(import compiler_specialize as spec)
(import compiler_symbols as symbols)
(import compiler_typecheck_api as api)
(import compiler_typecheck_core as tc)
(import compiler_object_archive as archive)
(import compiler_x64_mir_object as mir_obj)
(import compiler_x64_mir_print as mir_print)
(import compiler_x64_mir_shrink as mir_shrink)
(import compiler_ffi_abi as ffi_abi)
(import compiler_global_effects as effects)
(import compiler_intern as intern)
(import compiler_diagnostic as diag)
(import compiler_lower as lower)
(import compiler_ir_types as ir)
(import sym_i64_env)
(import stdlib.math)
(import stdlib.arena)
(import stdlib.byte_buf)
(import stdlib.clone)
(import stdlib.crypto_sha256 as sha)
(import stdlib.hash)
(import stdlib.hashmap)
(import (hashmap.hashmap i64 i64) as i64_map)
(import (hashmap.hashmap (Tuple i64 i64) i64) as nodes)
(import (hashmap.hashmap String i64) as str_map)
(import stdlib.iterator)
(import stdlib.io)
(import stdlib.sort)
(import stdlib.str_cat_runtime as str_cat)
(import stdlib.string)
(import stdlib.text_buf)
(import stdlib.vector)
(import (vector.vector String) as strings)
(import (vector.vector tli.TliImport core) as imports)
(import (vector.vector tli.TliTypeDecl core) as types)
(import (vector.vector tli.TliFnDecl core) as functions)
(import (vector.vector tli.TliValueDecl core) as values)
(import (vector.vector tli.TliMacroHandle core) as macros)
(import (vector.vector tli.TliDispatchDecl core) as dispatches)
(import (vector.vector tli.TliCompactBodyEntry core) as compact_bodies)
(import (vector.vector i64) as indices)
(import (vector.vector i64 core) as effect_words)
(import (vector.vector tli.TliType core) as call_types)
(import (vector.vector (__tl_dyn-array i64) core) as call_sets)
(import (vector.vector (__tl_dyn-array tli.TliGlobalWrite) core) as write_sets)
(import (vector.vector tli.TliGlobalWrite core) as callback_rows)
(cfg embedded-stdlib-tlci (import compiler_embedded_stdlib_tlci as tlci))

(defstruct TliPackageCompanionBinding
  (package-name String)
  (has-companion bool)
  (tlci-sha256 (Array u8 32))
  (macro-identities (__tl_dyn-array String))
  ;; The modules that declare a template (`tli-extract-template-modules`).
  (template-modules i64_map.Map))

(define (tli-package-companion-binding-empty)
  (:cold) : TliPackageCompanionBinding
  (TliPackageCompanionBinding
    ""
    false
    (make-array u8 32)
    (__tl_make-array String 0)
    (i64_map.with-capacity 0)))

;; One module's object. FILE is its member name with the extension `.s`.
;; ASM-SIZE and ASM-SHA256 describe its text in `TliPartitionOutput.asm-path`.
(defstruct TliPartitionMember
  (file String)
  (object archive.Object)
  (asm-size i64)
  (asm-sha256 String))

(clone.gen-clone TliPartitionMember)

(defenum ResultTliPartitionMember
  (:must-use)
  (Ok TliPartitionMember)
  (Err String))

(clone.gen-clone ResultTliPartitionMember)

(import (vector.vector TliPartitionMember core) as members)

;; What the modules of one archive have in common, and the members so far.
(defstruct TliPartitionOutput
  ;; The file that takes every module's assembly text, or "" for no text.
  (asm-path String)
  ;; Runs over that text without the lines that name source files.
  (asm-hash sha.Sha256State)
  ;; The identity guard symbol each member needs, or "".
  (build-ref String)
  (line-tables bool)
  (members members.Vec))

(defstruct TliPartitionedEmitResult
  (members members.Vec)
  (asm-hash sha.Sha256State)
  (skipped-modules i64)
  (providers strings.Vec)
  (embedded-providers bool))

(defenum ResultTliPartitionedEmit
  (Ok TliPartitionedEmitResult)
  (Err String))

(defenum TliPartitionStatus
  (:must-use)
  (Ok)
  (Err String))

(defstruct TliSource
  (module-name String)
  (path String)
  (digest (Array u8 32)))

(import (vector.vector TliSource core) as source_rows)
(import (vector.vector tli.TliGeneratedRow core) as generated_rows)

(defstruct TliExtractModule
  (flags i64)
  (imports imports.Vec)
  (types types.Vec)
  (functions functions.Vec)
  (values values.Vec)
  (macros macros.Vec)
  (dispatches dispatches.Vec)
  ;; The record's `arena-call-types` and `arena-call-sets`, and the slots
  ;; already given to a signature type id and to an `arena-sets` node.
  (call-types call_types.Vec)
  (call-sets call_sets.Vec)
  (call-type-slots i64_map.Map)
  (call-set-slots i64_map.Map)
  ;; The first spawn call-set row given to each hash of a signature list.
  (spawn-set-slots i64_map.Map)
  ;; The record's `global-write-sets`, and the first row given to each hash
  ;; of a write list.
  (write-sets write_sets.Vec)
  (write-set-slots i64_map.Map)
  ;; The (arena-store union node, return type id) pairs that already have a
  ;; lambda callback row, flattened; the id is -1 for an undeclared return.
  (lambda-rows indices.Vec)
  (borrowed-calls indices.Vec)
  (from-source bool)
  (generated generated_rows.Vec)
  (foreign-callbacks callback_rows.Vec))

(defenum TliExtractResult
  (Ok tli.TliBundle)
  (Err String))

(define (tli-extract-sha256 [source : (& source bytes)])
  (:cold) : (Array u8 32)
  (match (sha.digest source)
    [(Sha256FinalizeOk digest) (sha.digest-bytes (& digest))]
    [(Sha256FinalizeErr _) (io.panic "TLI source exceeds SHA-256 input limit")]))

(define (tli-extract-cfg-digest [cfgs : sym_i64_env.SymI64Env])
  (:cold) : (Array u8 32)
  (hydrate.tli-hydrate-cfg-digest cfgs))

(define (tli-extract-stdlib-cfg-digest [cfgs : sym_i64_env.SymI64Env])
  (:cold) : (Array u8 32)
  (hydrate.tli-hydrate-stdlib-cfg-digest cfgs))

(define (tli-extract-name [id : i64])
  (:cold) : String
  (string.copy (ast.ast-nominal-name-id-display id)))

(define (tli-extract-lifetimes [items : (& ast.AstLifetimeList)])
  (:cold) : (__tl_dyn-array String)
  (let
    [out : (__tl_dyn-array String) (__tl_make-array String items.len)]
    (for [index (iterator.range 0 items.len)]
      (set!
        (array-ref out index)
        (tli-extract-name (array-ref items.slots index))))
    out))

(defstruct TliExtractRoots
  (:lifetimes s m o)
  (windows bool)
  (sources (& s (__tl_dyn-array TliSource)))
  (root-type-slots (& m str_map.Map))
  (root-origins (& o (__tl_dyn-array i64))))

(define (tli-extract-mode [windows : bool]) : lower.CompilerLowerMode
  (if windows
    (WindowsScalar)
    (LinuxScalar)))

(define (tli-extract-nominal-name
  [roots : (& (TliExtractRoots s m o))]
  [id : i64])
  (:cold) : String
  (let
    [raw : String (tli-extract-name id)]
    (if (string.contains (& raw) "/")
      raw
      (let
        [slot : i64
          (str_map.get-value-or roots.root-type-slots (string.copy (& raw)) -1)]
        (if (and (>= slot 0) (< slot (array-length roots.sources)))
          (symbols.compiler-symbol-module-key
            (string.copy (& (array-ref roots.sources slot).module-name))
            raw)
          raw)))))

(define (tli-extract-types-in
  [ctx : tc.TcContext]
  [roots : (& (TliExtractRoots s m o))]
  [items : (& ast.AstTypeList)])
  (:cold) : (__tl_dyn-array tli.TliType)
  (let
    [out : (__tl_dyn-array tli.TliType) (__tl_make-array tli.TliType items.len)]
    (for [index (iterator.range 0 items.len)]
      (set!
        (array-ref out index)
        (tli-extract-child-in ctx roots (array-ref items.slots index))))
    out))

(define (tli-extract-child-in
  [ctx : tc.TcContext]
  [roots : (& (TliExtractRoots s m o))]
  [id : i64])
  (:cold) : tli.TliType
  (tli-extract-type-in ctx roots (tc.tc-context-type-get ctx id)))

(define (tli-extract-type-in
  [ctx : tc.TcContext]
  [roots : (& (TliExtractRoots s m o))]
  [ty : ast.AstType])
  (:cold) : tli.TliType
  (match (tc.tc-resolve-type ctx ty)
    [(I64) (tli.TliType.I64)]
    [(I32) (tli.TliType.I32)]
    [(I16) (tli.TliType.I16)]
    [(I8) (tli.TliType.I8)]
    [(U64) (tli.TliType.U64)]
    [(U32) (tli.TliType.U32)]
    [(U16) (tli.TliType.U16)]
    [(U8) (tli.TliType.U8)]
    [(F64) (tli.TliType.F64)]
    [(F32) (tli.TliType.F32)]
    [(Bool) (tli.TliType.Bool)]
    [(Char) (tli.TliType.Char)]
    [(String) (tli.TliType.String)]
    [(Str) (tli.TliType.Str)]
    [(Bytes) (tli.TliType.Bytes)]
    [(Unit) (tli.TliType.Unit)]
    [(Never) (tli.TliType.Never)]
    [(Expr) (tli.TliType.Expr)]
    [(ExprList) (tli.TliType.ExprList)]
    [(DynArray elem)
      (tli.TliType.DynArray (box (tli-extract-child-in ctx roots elem)))]
    [(Box elem) (tli.TliType.Box (box (tli-extract-child-in ctx roots elem)))]
    [(Ptr elem) (tli.TliType.Ptr (box (tli-extract-child-in ctx roots elem)))]
    [(MutPtr elem)
      (tli.TliType.MutPtr (box (tli-extract-child-in ctx roots elem)))]
    [(ElemPtr size) (tli.TliType.ElemPtr size)]
    [(Slice elem)
      (tli.TliType.Slice (box (tli-extract-child-in ctx roots elem)))]
    [(Region life inner)
      (tli.TliType.Region
        (tli-extract-name life)
        (box (tli-extract-child-in ctx roots inner)))]
    [(Ref life inner)
      (tli.TliType.Ref
        (tli-extract-name life)
        (box (tli-extract-child-in ctx roots inner)))]
    [(MutRef life inner)
      (tli.TliType.MutRef
        (tli-extract-name life)
        (box (tli-extract-child-in ctx roots inner)))]
    [(Invalidate life inner)
      (tli.TliType.Invalidate
        (tli-extract-name life)
        (box (tli-extract-child-in ctx roots inner)))]
    [(Enum nominal) (tli.TliType.Enum (tli-extract-nominal-name roots nominal))]
    [(EnumArgs nominal lives)
      (tli.TliType.EnumArgs
        (tli-extract-nominal-name roots nominal)
        (tli-extract-lifetimes
          (&
            (ast.ast-lifetime-list-from-store
              (ast.ast-node-pool-context-type-segment-bases
                (& (tc.tc-context-pools ctx)))
              lives))))]
    [(Struct nominal)
      (tli.TliType.Struct (tli-extract-nominal-name roots nominal))]
    [(StructArgs nominal lives)
      (tli.TliType.StructArgs
        (tli-extract-nominal-name roots nominal)
        (tli-extract-lifetimes
          (&
            (ast.ast-lifetime-list-from-store
              (ast.ast-node-pool-context-type-segment-bases
                (& (tc.tc-context-pools ctx)))
              lives))))]
    [(Var nominal) (tli.TliType.Var (tli-extract-nominal-name roots nominal))]
    [(VarArgs nominal lives)
      (tli.TliType.VarArgs
        (tli-extract-nominal-name roots nominal)
        (tli-extract-lifetimes
          (&
            (ast.ast-lifetime-list-from-store
              (ast.ast-node-pool-context-type-segment-bases
                (& (tc.tc-context-pools ctx)))
              lives))))]
    [(Func params ret)
      (tli.TliType.Func
        (tli-extract-types-in
          ctx
          roots
          (& (tc.tc-context-type-list ctx params)))
        (box (tli-extract-child-in ctx roots ret)))]
    [(Tuple items)
      (tli.TliType.Tuple
        (tli-extract-types-in ctx roots (& (tc.tc-context-type-list ctx items))))]
    [(Array elem count)
      (tli.TliType.Array (box (tli-extract-child-in ctx roots elem)) count)]
    [(CFunc signature mode)
      (tli.TliType.CFunc
        (box (tli-extract-child-in ctx roots signature))
        (ast.ast-c-function-mode-key mode))]))

(define (tli-extract-type [ctx : tc.TcContext] [ty : ast.AstType])
  (:cold) : tli.TliType
  (let
    [empty-sources : (__tl_dyn-array TliSource) (__tl_make-array TliSource 0)]
    [empty-roots : str_map.Map (str_map.with-capacity 4)]
    [empty-origins : (__tl_dyn-array i64) (__tl_make-array i64 0)]
    [roots
      (TliExtractRoots
        false
        (& empty-sources)
        (& empty-roots)
        (& empty-origins))]
    (tli-extract-type-in ctx (& roots) ty)))

;; Stdlib-only SPMD bodies name no package-local type root.
(define (tli-extract-child [ctx : tc.TcContext] [id : i64])
  (:cold) : tli.TliType
  (tli-extract-type ctx (tc.tc-context-type-get ctx id)))

(define (tli-extract-cleanup-symbol
  [ctx : tc.TcContext]
  [sources : (& sources (__tl_dyn-array TliSource))]
  [root-origins : (& root-origins (__tl_dyn-array i64))]
  [name : intern.InternSyntaxId])
  (:cold) : tli.TliCleanup
  (let
    [raw : i64 (intern.intern-syntax-id-value name)]
    [resolved : i64
      (if (tc.tc-source-slash-qualified-id?
        (tc.tc-context-structural-session ctx)
        (tli-extract-name raw)
        raw)
        (tc.tc-cleanup-source-slash-alias-helper-name ctx raw)
        raw)]
    [handle : i64
      (tc.tc-move-qualified-value-symbol-handle-id
        ctx
        resolved
        (tc.tc-global-effect-handle ctx tc.TcNameIdList.Nil resolved))]
    [kind : i64 (symbols.compiler-symbol-handle-kind handle)]
    [index : i64 (symbols.compiler-symbol-handle-index handle)]
    (tli.TliCleanup.Fn
      (cond
        [(or
            (= kind (symbols.compiler-symbol-kind-function-define))
            (= kind (symbols.compiler-symbol-kind-extern)))
          (tli-extract-symbol-at ctx sources root-origins index)]
        [(or
            (= kind (symbols.compiler-symbol-kind-struct-cleanup))
            (= kind (symbols.compiler-symbol-kind-enum-cleanup)))
          (match (symbols.compiler-symbols-decl-at-index
            (tc.tc-context-symbols (& ctx))
            index)
            [(Ok decl)
              (match (ast.ast-decl-unwrapped-ref (& decl))
                [(or (DefStruct _ _ _ (Fn cleanup) _)
                     (DefStructLifetimes _ _ _ _ (Fn cleanup) _)
                     (DefEnum _ _ (Fn cleanup) _)
                     (DefEnumLifetimes _ _ _ (Fn cleanup) _))
                  (tc.macro-tlci-catalog-identity
                    (& (tli-extract-module-at ctx sources root-origins index))
                    (&
                      (tli-extract-name (intern.intern-syntax-id-value cleanup))))]
                [_ (io.panic "TLI expected a cleanup declaration")])]
            [(Err message) (io.panic message)])]
        [else
          (tc.macro-tlci-catalog-identity
            (tc.tc-context-module ctx)
            (& (tli-extract-name resolved)))]))))

(define (tli-extract-fields
  [ctx : tc.TcContext]
  [roots : (& (TliExtractRoots s m o))]
  [items : (& ast.AstFieldDefList)]
  [offsets : (& tc.TcInlineFieldLayoutList)]
  [repr : (& ast.AstStructRepr)])
  (:cold) : tli.TliTypeBody
  (let
    [out : (__tl_dyn-array tli.TliField)
      (__tl_make-array tli.TliField items.len)]
    (for [index (iterator.range 0 items.len)]
      (let
        [field : ast.AstFieldDef
          (ast.ast-field-def-list-get items index (ast.ast-field-def-fallback))]
        [opaque? : bool (ast.ast-field-def-opaque? (& field))]
        (match field
          [(Def name ty cleanup _)
            (let
              [offset : i64
                (if (< index (array-length offsets.slots))
                  (match (& (array-ref offsets.slots index))
                    [(Field _ _ n) n])
                  0)]
              [alignment : i64
                (ast.ast-struct-repr-field-declared-align repr index)]
              (set!
                (array-ref out index)
                (tli.TliField
                  (intern.intern-syntax-id-text name)
                  (tli-extract-type-in ctx roots ty)
                  (match cleanup
                    [(Fn fn-name)
                      (tli-extract-cleanup-symbol
                        ctx
                        roots.sources
                        roots.root-origins
                        fn-name)]
                    [(Owned) (tli.TliCleanup.Owned)]
                    [(No) (tli.TliCleanup.No)])
                  offset
                  alignment
                  opaque?)))])))
    (tli.TliTypeBody.Struct out)))

(define (tli-extract-variants
  [ctx : tc.TcContext]
  [roots : (& (TliExtractRoots s m o))]
  [items : (& ast.AstVariantDefList)])
  (:cold) : tli.TliTypeBody
  (let
    [out : (__tl_dyn-array tli.TliVariant)
      (__tl_make-array tli.TliVariant items.len)]
    (for [index (iterator.range 0 items.len)]
      (match (& (array-ref items.slots index))
        [(Def name items cleanups)
          (let
            [payloads : (__tl_dyn-array tli.TliPayload)
              (__tl_make-array tli.TliPayload items.len)]
            (for [slot (iterator.range 0 items.len)]
              (set!
                (array-ref payloads slot)
                (tli.TliPayload
                  (tli-extract-child-in ctx roots (array-ref items.slots slot))
                  (if (< slot cleanups.len)
                    (match (& (array-ref cleanups.slots slot))
                      [(Fn fn-name)
                        (tli-extract-cleanup-symbol
                          ctx
                          roots.sources
                          roots.root-origins
                          fn-name)]
                      [(Owned) (tli.TliCleanup.Owned)]
                      [(No) (tli.TliCleanup.No)])
                    (tli.TliCleanup.No)))))
            (set!
              (array-ref out index)
              (tli.TliVariant (tli-extract-name name) payloads)))]))
    (tli.TliTypeBody.Enum out)))

(define (tli-extract-flag [enabled : bool] [flag : i64])
  (:cold) : i64
  (if enabled
    flag
    0))

(define (tli-extract-owner [ctx : tc.TcContext] [index : i64])
  (:cold) : i64
  (symbols.compiler-symbols-owner-module-id-at-index-or
    (tc.tc-context-symbols (& ctx))
    index
    (symbols.compiler-symbol-root-module-id)))

(define (tli-extract-module-name [id : i64])
  (:cold) : String
  (if (symbols.compiler-symbol-root-module-id? id)
    ""
    (tli-extract-name id)))

;; The interface module a declaration belongs to. A moduleless (root) package
;; declaration belongs to its file's dotted module, which `root-origins` maps
;; from the declaration index to its source row.
(define (tli-extract-module-at
  [ctx : tc.TcContext]
  [sources : (& sources (__tl_dyn-array TliSource))]
  [root-origins : (& root-origins (__tl_dyn-array i64))]
  [index : i64])
  (:cold) : String
  (let
    [owner : i64 (tli-extract-owner ctx index)]
    [origin : i64
      (if (and
        (symbols.compiler-symbol-root-module-id? owner)
        (>= index 0)
        (< index (array-length root-origins)))
        (array-ref root-origins index)
        -1)]
    (if (>= origin 0)
      (string.copy (& (array-ref sources origin).module-name))
      (tli-extract-module-name owner))))

;; Index -> source row of each root-owned package declaration, or -1.
;; Precompute the declaration-index -> source-path table in one O(N) pass,
;; matching `symbols.compiler-symbol-path-at-index` without O(N^2) list walks.
(define (tli-extract-root-origins
  [ctx : tc.TcContext]
  [decl-paths : (& (__tl_dyn-array String))]
  [sources : (& sources (__tl_dyn-array TliSource))]
  [is-stdlib : bool])
  (:cold) : (__tl_dyn-array i64)
  (let
    [count : i64
      (symbols.compiler-symbols-decl-count (tc.tc-context-symbols (& ctx)))]
    [out : (__tl_dyn-array i64) (__tl_make-array i64 count)]
    (for [index (iterator.range 0 count)]
      (set!
        (array-ref out index)
        (if (or
          is-stdlib
          (not
            (symbols.compiler-symbol-root-module-id?
              (tli-extract-owner ctx index))))
          -1
          (tli-extract-source-for-path
            sources
            (& (array-ref (deref decl-paths) index))))))
    out))

(define (tli-extract-symbol-at
  [ctx : tc.TcContext]
  [sources : (& sources (__tl_dyn-array TliSource))]
  [root-origins : (& root-origins (__tl_dyn-array i64))]
  [index : i64])
  (:cold) : String
  (symbols.compiler-symbol-module-key
    (tli-extract-module-at ctx sources root-origins index)
    (tli-extract-name
      (symbols.compiler-symbols-decl-name-id-at-index
        (tc.tc-context-symbols (& ctx))
        index))))

(define (tli-extract-type-row
  [module-name : String]
  [name : i64]
  [flags : i64]
  [lifetimes : (& ast.AstLifetimeList)]
  [cleanup : tli.TliCleanup]
  [size : i64]
  [align : i64]
  [repr-kind : i64]
  [repr-align : i64]
  [body : tli.TliTypeBody])
  (:cold) : tli.TliTypeDecl
  (tli.TliTypeDecl
    (tli-extract-name name)
    module-name
    (+
      flags
      (match (& cleanup)
        [(No) 0]
        [_ tli.tli-type-has-cleanup]))
    size
    align
    repr-kind
    repr-align
    cleanup
    ""
    (tli-extract-lifetimes lifetimes)
    body))

(define (tli-extract-aggregate-cleanup
  [module-name : (& str)]
  [fn-name : intern.InternSyntaxId])
  (:cold) : tli.TliCleanup
  (tli.TliCleanup.Fn
    (tc.macro-tlci-catalog-identity
      module-name
      (& (tli-extract-name (intern.intern-syntax-id-value fn-name))))))

(define (tli-extract-aggregate-layout
  [ctx : tc.TcContext]
  [name : i64]
  [flags : i64]
  [is-struct : bool])
  (:cold) : tc.TcInlineAggregateLayoutHandle
  (let
    [id : i64
      (ast.ast-nominal-name-id-key
        (symbols.compiler-symbol-module-key-id-by-id
          (tc.tc-context-module-id ctx)
          name))]
    (match (tc.tc-inline-aggregate-layout-for-id ctx id)
      [(Ok info) info]
      [(Err message)
        (if (!= (bit-and flags 4) 0)
          (tc.TcInlineAggregateLayoutHandle.Owned
            (if is-struct
              (tc.TcInlineAggregateLayout.Struct
                0
                0
                (tc.TcInlineFieldLayoutList
                  (__tl_make-array tc.TcInlineFieldLayout 0)))
              (tc.TcInlineAggregateLayout.Enum
                0
                0
                (tc.TcInlineVariantLayoutList
                  (__tl_make-array tc.TcInlineVariantLayout 0)))))
          (io.panic message))])))

(define (tli-extract-struct!
  [out : (&mut types.Vec)]
  [ctx : tc.TcContext]
  [roots : (& (TliExtractRoots s m o))]
  [module-name : String]
  [name : i64]
  [flags : i64]
  [lifetimes : (& ast.AstLifetimeList)]
  [repr : (& ast.AstStructRepr)]
  [cleanup : ast.AstStructCleanup]
  [fields : (& ast.AstFieldDefList)])
  (:cold) : unit
  (let
    [layout-handle : tc.TcInlineAggregateLayoutHandle
      (tli-extract-aggregate-layout ctx name flags true)]
    (match (tc.tc-inline-aggregate-layout-handle-ref (& layout-handle))
      [(Struct size alignment offsets)
        (let
          [cleanup-row : tli.TliCleanup
            (match cleanup
              [(No) (tli.TliCleanup.No)]
              [(Fn fn-name)
                (tli-extract-aggregate-cleanup (& module-name) fn-name)])]
          [repr-kind : i64
            (if (ast.ast-struct-repr-c? repr)
              1
              0)]
          [repr-align : i64 (ast.ast-struct-repr-declared-align repr)]
          (types.push-ref!
            out
            (tli-extract-type-row
              module-name
              name
              flags
              lifetimes
              cleanup-row
              size
              alignment
              repr-kind
              repr-align
              (tli-extract-fields ctx roots fields offsets repr))))]
      [_ (io.panic "TLI expected a checked struct layout")])))

(define (tli-extract-enum!
  [out : (&mut types.Vec)]
  [ctx : tc.TcContext]
  [roots : (& (TliExtractRoots s m o))]
  [module-name : String]
  [name : i64]
  [flags : i64]
  [lifetimes : (& ast.AstLifetimeList)]
  [cleanup : ast.AstEnumCleanup]
  [variants : (& ast.AstVariantDefList)])
  (:cold) : unit
  (let
    [layout-handle : tc.TcInlineAggregateLayoutHandle
      (tli-extract-aggregate-layout ctx name flags false)]
    (match (tc.tc-inline-aggregate-layout-handle-ref (& layout-handle))
      [(Enum size alignment _)
        (let
          [cleanup-row : tli.TliCleanup
            (match cleanup
              [(No) (tli.TliCleanup.No)]
              [(Fn fn-name)
                (tli-extract-aggregate-cleanup (& module-name) fn-name)])]
          (types.push-ref!
            out
            (tli-extract-type-row
              module-name
              name
              flags
              lifetimes
              cleanup-row
              size
              alignment
              0
              0
              (tli-extract-variants ctx roots variants))))]
      [_ (io.panic "TLI expected a checked enum layout")])))

(defstruct TliExtractEffects
  ;; Per node, the globals it writes as `tli-extract-global-lists` packs
  ;; them; `global-symbols` names each global written or read.
  (globals (__tl_dyn-array indices.Vec))
  ;; Per node, whether it writes one of `globals`; the rest it only reads.
  (writes-global (__tl_dyn-array bool))
  (global-symbols (__tl_dyn-array String))
  ;; Per node of the spawn graph (`tc-spawn-global-collector`): declarations,
  ;; the indirect union, the wild node, then signature buckets. The globals
  ;; each node writes and reads as a spawned-task check sees it.
  (spawn-writes (__tl_dyn-array indices.Vec))
  (spawn-reads (__tl_dyn-array indices.Vec))
  ;; Per node of the spawn graph: the signature type ids of the buckets its
  ;; safe code calls through function values, transitively; -1 stands for
  ;; the whole union or a bucket no call site typed (#11168).
  (spawn-calls (__tl_dyn-array indices.Vec))
  ;; The spawn graph's collector, which names a lambda row's bucket.
  (spawn (__tl_dyn-array tc.TcGlobalEffectCollector))
  ;; Per declaration: whether safe code uses it as a value (skips `unsafe` and
  ;; direct calls from lambdas).
  (spawn-callbacks (__tl_dyn-array bool))
  ;; Per node of `routed`: nonzero when a path of length >= 1 reaches the
  ;; indirect union (`count`) or any signature bucket (`count + 2 ..`).
  (routed-indirect (__tl_dyn-array i64))
  (indirect (__tl_dyn-array i64))
  (global-arena (__tl_dyn-array i64))
  (param-arena (__tl_dyn-array i64))
  (chosen-arena (__tl_dyn-array i64))
  (hidden-arena (__tl_dyn-array i64))
  (impure (__tl_dyn-array i64))
  (arena-graph effects.Graph)
  (fnflow tc.TcFnflow)
  ;; Per declaration: nonzero when the arena-store graph reaches the whole
  ;; callable union, else the `arena-sets` node of the buckets it reaches.
  (arena-any (__tl_dyn-array i64))
  (arena-set (__tl_dyn-array i64))
  ;; A trie of bucket sets, buckets in increasing order: node 0 is the empty
  ;; set, and a node is its parent's set plus its bucket. Declarations that
  ;; reach the same buckets share a node.
  (arena-set-parent indices.Vec)
  (arena-set-bucket indices.Vec)
  ;; Per arena-store bucket: the distinct `(-> params unit)` type ids of the
  ;; call signatures that reached it (`tc-arena-store-call-node`).
  (arena-bucket-calls (__tl_dyn-array indices.Vec))
  ;; Per declaration: its row's `call-flow`.
  (call-flow (__tl_dyn-array (Array i64 5)))
  ;; Per plain graph node of a call signature: its type id. Per node: the
  ;; signature type ids of every call through a function value it reaches; -1
  ;; stands for the whole union or a node no call site typed.
  (plain-types i64_map.Map)
  (plain-calls (__tl_dyn-array indices.Vec))
  ;; Per declaration: sync return origin (0 unknown, 1 static, 2 fresh) and
  ;; whether the declaration may transitively switch the active arena.
  (sync-return-origin (__tl_dyn-array i64))
  (sync-switches-arena (__tl_dyn-array bool)))

(define (tli-extract-sync-return-flag [origin : i64])
  (:cold) : i64
  (cond
    [(= origin 1) tli.tli-fn-sync-return-static]
    [(= origin 2) tli.tli-fn-sync-return-fresh]
    [else 0]))

;; A declaration is impure on its own when comptime code may not run it: it is
;; unsafe or extern, or its body fails the comptime-purity walk.
(define (tli-extract-locally-impure?
  [ctx : tc.TcContext]
  [env : tc.TcTypeEnv]
  [index : i64])
  (:cold) : bool
  (match (symbols.compiler-symbols-decl-at-index
    (tc.tc-context-symbols (& ctx))
    index)
    [(Ok decl)
      (match decl
        [(or (Unsafe _) (DefDispatch _ _ _)) true]
        [(Extern _ _ _ _ _)
          (let
            [canonical-id : i64
              (tc.tc-tli-hydrated-decl-canonical-id ctx index)]
            [flags : i64
              (if (>= canonical-id 0)
                (tc.tc-tli-hydrated-fn-summary-flags ctx canonical-id)
                -1)]
            (not (and (>= flags 0) (!= (bit-and flags 4) 0))))]
        [(or (Def _ _ _ _) (DefFn _ _ _ _ _ _))
          (not
            (tc.tc-comptime-pure-decl?
              (tc.tc-context-with-nominal-owner-index-module ctx index)
              env
              decl))]
        [_ false])]
    [(Err _) true]))

(define (tli-extract-effects
  [ctx : tc.TcContext]
  [env : tc.TcTypeEnv]
  [sources : (& sources (__tl_dyn-array TliSource))]
  [root-origins : (& root-origins (__tl_dyn-array i64))]
  [template-modules : (& i64_map.Map)])
  (:cold) : TliExtractEffects
  (let
    [state : (MutPtr tc.TcGlobalCallEffects)
      (tc.tc-global-call-effects-ensure! ctx)]
    [count : i64
      (symbols.compiler-symbols-decl-count (tc.tc-context-symbols (& ctx)))]
    (for [index (iterator.range 0 count)]
      (tc.tc-global-call-effects-collect! ctx state index false)
      (tc.tc-global-call-effects-collect! ctx state index true))
    ;; Scan the callable union even when no body calls through a function
    ;; value: lambda bodies and escaping functions are its callbacks.
    (tc.tc-global-call-effects-collect! ctx state count false)
    (tc.tc-global-call-effects-collect! ctx state count true)
    (let
      ;; Rescan first: a rescan may add a bucket node to the arena-store
      ;; graph, so read both graphs only after it.
      [rescanned : effects.Graph (tli-extract-untagged-rescans ctx state count)]
      [graph : effects.Graph
        (unsafe
          (deref state).graph)]
      [arena-graph : effects.Graph
        (unsafe
          (deref state).arena-graph)]
      [routed : effects.Graph
        (tli-extract-routed-graph
          ctx
          count
          (& graph)
          (& arena-graph)
          (& rescanned))]
      ;; Declarations, the indirect union, then the arena-store union nodes
      ;; of lambda callback rows.
      [global-writes : (__tl_dyn-array indices.Vec)
        (tli-extract-global-lists (&mut routed) count 0)]
      [writes-global : (__tl_dyn-array bool)
        (tli-extract-add-reads!
          ctx
          (&mut routed)
          count
          (&mut global-writes)
          template-modules)]
      ;; The graph a source spawn check builds, once per library: `unsafe`
      ;; code is exempt and a call through a function value reaches the
      ;; callbacks of its parameter and return types (#11168, #11179).
      [spawn : tc.TcGlobalEffectCollector
        (tc.tc-spawn-global-collector ctx state count 0 false)]
      [spawn-writes : (__tl_dyn-array indices.Vec)
        (tli-extract-global-lists (&mut spawn.graph) count 0)]
      [spawn-reads : (__tl_dyn-array indices.Vec)
        (tli-extract-global-lists
          (&mut spawn.graph)
          count
          (tc.tc-global-effect-read-key count 0))]
      [global-symbols : (__tl_dyn-array String)
        (tli-extract-global-symbols
          ctx
          sources
          root-origins
          (& routed)
          (& spawn.graph)
          count)]
      [tli-parents : i64_map.Map
        (unsafe
          (deref state).arena-tli-parent)]
      [routed-indirect : (__tl_dyn-array i64)
        (tli-extract-routed-indirect! (&mut routed) (& tli-parents) count)]
      [spawn-calls : (__tl_dyn-array indices.Vec)
        (tli-extract-spawn-calls
          (&mut spawn.graph)
          (&
            (unsafe
              (deref (tc.tc-spawn-scan-ptr spawn.spawn-state)).call-types))
          count
          (unsafe
            (deref (tc.tc-spawn-scan-ptr spawn.spawn-state)).next-bucket))]
      [spawn-callbacks : (__tl_dyn-array bool) (__tl_make-array bool count)]
      (for [i (iterator.range 0 spawn.callback-refs.len)]
        (set!
          (array-ref
            spawn-callbacks
            (% (array-ref spawn.callback-refs.slots i) count))
          true))
      ;; Put a witness on the indirect union itself so callers are detected
      ;; even when the union has no global writer.
      (effects.add-write! (&mut graph) count count)
      (let
        [indirect : (__tl_dyn-array i64) (effects.summary! (&mut graph) count)]
        ;; Every locally impure declaration writes one synthetic key, so its
        ;; summary marks each function that can reach impure code. Readers of
        ;; any written (mutable) global are marked with the same key so `PURE`
        ;; (bit 4) stays true only for immutable-global readers (such as
        ;; `stdlib.math` lookup tables). A declaration already marked indirect
        ;; or writing a global (and every transitive caller via `graph`) is
        ;; already non-pure, so skip the purity walk for it and run each
        ;; remaining walk in a scratch arena.
        [impure-key : i64 (tc.tc-global-effect-borrow-key count count)]
        [seen-readers : (__tl_dyn-array i64)
          (__tl_make-array i64 (array-length indirect))]
        (for [global (iterator.range 0 count)]
          (when
            (effects.written? (& graph) global)
            (let
              [readers
                (effects.reach!
                  (& graph)
                  (tc.tc-global-effect-read-key count global)
                  (&mut seen-readers))]
              (for [k (iterator.range 0 (effect_words.len (& readers)))]
                (let
                  [node (effect_words.get (& readers) k 0)]
                  (set! (array-ref seen-readers node) 0)
                  (when
                    (< node count)
                    (effects.add-write! (&mut graph) node impure-key)))))))
        (for [index (iterator.range 0 count)]
          (when
            (and
              (= (array-ref indirect index) 0)
              (not (array-ref writes-global index))
              (with-scratch
                ;; unsafe: interned names live in the persistent intern arena, not this scratch arena.
                (unsafe
                  (tli-extract-locally-impure? ctx env index))))
            (effects.add-write! (&mut graph) index impure-key)))
        ;; Name each arena-store union node by a synthetic negative key, so a
        ;; summary marks every declaration that calls into it.
        ;; Declarations, then the union nodes: indirect, wild and buckets.
        (let
          [buckets : i64 (- (tc.tc-arena-store-union-nodes state) 1)]
          [nodes : i64 (+ count (+ 2 buckets))]
          [any : (__tl_dyn-array i64) (__tl_make-array i64 nodes)]
          [sets : (__tl_dyn-array i64) (__tl_make-array i64 nodes)]
          [parent : indices.Vec (indices.new)]
          [bucket-of : indices.Vec (indices.new)]
          [children : i64_map.Map (i64_map.with-capacity 0)]
          [calls : (__tl_dyn-array indices.Vec)
            (tli-extract-bucket-calls state count buckets)]
          [plain-types (i64_map.with-capacity 64)]
          [plain-calls (tli-extract-plain-calls ctx (&mut plain-types) count)]
          (indices.push-ref! (&mut parent) -1)
          (indices.push-ref! (&mut bucket-of) -1)
          (effects.add-write! (&mut arena-graph) count (- -1 count))
          ;; Mark callers of each bucket (paths of length >= 1) so a bucket does
          ;; not falsely reach itself when its lambdas make no indirect call.
          ;; Skip `param-wild` nodes (`tli-parents == -2`), which hold
          ;; unknown-return lambdas only and are never call-site targets.
          (for [bucket (iterator.range 0 buckets)]
            (let
              [node : i64 (+ count (+ 2 bucket))]
              [skip : i64 (i64_map.get-value-or (& tli-parents) node -1)]
              (when
                (!= skip -2)
                (tli-extract-mark-callers!
                  (&mut arena-graph)
                  node
                  (- -1 node)
                  skip))))
          (let
            [whole : (__tl_dyn-array i64)
              (effects.summary! (&mut arena-graph) (- -1 count))]
            (for [index
              (iterator.range 0 (math.i64-min nodes (array-length whole)))]
              (set! (array-ref any index) (array-ref whole index))))
          (for [bucket (iterator.range 0 buckets)]
            (let
              [node : i64 (+ count (+ 2 bucket))]
              (when
                (!= (i64_map.get-value-or (& tli-parents) node -1) -2)
                (let
                  [named : bool
                    (> (indices.len (& (array-ref calls bucket))) 0)]
                  [reach : (__tl_dyn-array i64)
                    (effects.summary! (&mut arena-graph) (- -1 node))]
                  (for [index
                    (iterator.range 0 (math.i64-min nodes (array-length reach)))]
                    (when
                      (and
                        (!= (array-ref reach index) 0)
                        (= (array-ref any index) 0))
                      ;; A bucket no call site named stays the whole union.
                      (if named
                        (let
                          [from : i64 (array-ref sets index)]
                          [key : i64 (+ (* from buckets) bucket)]
                          [next : i64 (i64_map.get-value-or (& children) key 0)]
                          (when
                            (= next 0)
                            (set! next (indices.len (& parent)))
                            (indices.push-ref! (&mut parent) from)
                            (indices.push-ref! (&mut bucket-of) bucket)
                            (i64_map.insert-ref! (&mut children) key next))
                          (set! (array-ref sets index) next))
                        (set! (array-ref any index) 1))))))))
          (let
            [sync-batch : tc.TcSyncOriginBatch
              (tc.tc-sync-return-origins ctx count)]
            (TliExtractEffects
              global-writes
              writes-global
              global-symbols
              spawn-writes
              spawn-reads
              spawn-calls
              (__tl_make-array spawn)
              spawn-callbacks
              routed-indirect
              indirect
              (effects.summary!
                (&mut arena-graph)
                (tc.tc-arena-store-global-key count))
              (effects.summary!
                (&mut arena-graph)
                (tc.tc-arena-store-argument-key count))
              (effects.summary! (&mut arena-graph) tc.tc-arena-store-chosen-key)
              (effects.summary! (&mut arena-graph) tc.tc-arena-store-hidden-key)
              (effects.summary! (&mut graph) impure-key)
              arena-graph
              (tc.tc-fnflow-export ctx count)
              any
              sets
              parent
              bucket-of
              calls
              (tc.tc-call-flow-rows ctx count)
              plain-types
              plain-calls
              sync-batch.origins
              sync-batch.switches-arena)))))))

;; Per node of `graph`, the globals it reaches through key `base + global`:
;; writes at base 0, reads past `tc-global-effect-read-key`. Each entry packs
;; `(+ (* global 4) flag)`: flag 1 for the node's own access (a witness of
;; -1), else 2 for a callee's. `tli-extract-write-set!` names the globals.
(define (tli-extract-global-lists
  [graph : (&mut graph effects.Graph)]
  [count : i64]
  [base : i64])
  (:cold) : (__tl_dyn-array indices.Vec)
  (let
    [nodes : i64 (array-length graph.callers)]
    [out : (__tl_dyn-array indices.Vec) (__tl_make-array indices.Vec nodes)]
    [seen : (__tl_dyn-array i64) (__tl_make-array i64 nodes)]
    (for [index (iterator.range 0 nodes)]
      (set! (array-ref out index) (indices.new)))
    (for [index (iterator.range 0 count)]
      (when
        (effects.written? graph (+ base index))
        (let
          [reached : effect_words.Vec
            (effects.reach! graph (+ base index) (&mut seen))]
          (for [at (iterator.range 0 (effect_words.len (& reached)))]
            (let
              [node : i64 (effect_words.get (& reached) at 0)]
              (indices.push-ref!
                (&mut (array-ref out node))
                (+
                  (* index 4)
                  (if (= (array-ref seen node) -1)
                    1
                    2)))
              (set! (array-ref seen node) 0))))))
    out))

;; Add the globals each node reads to those it writes, `lists`; whether it
;; writes one. A read conflicts only with a mutable borrow: leave out a global
;; that no body here borrows so and no template of its module could.
(define (tli-extract-add-reads!
  [ctx : tc.TcContext]
  [graph : (&mut graph effects.Graph)]
  [count : i64]
  [lists : (&mut lists (__tl_dyn-array indices.Vec))]
  [template-modules : (& i64_map.Map)])
  (:cold) : (__tl_dyn-array bool)
  (let
    [nodes (array-length (deref lists))]
    [writes (__tl_make-array bool nodes)]
    [wrote (__tl_make-array i64 nodes)]
    [seen (__tl_make-array i64 nodes)]
    (for [node (iterator.range 0 nodes)]
      (set! (array-ref writes node) (> (array-ref (deref lists) node).len 0)))
    (for [global (iterator.range 0 count)]
      (when
        (or
          (effects.written? graph (tc.tc-global-effect-borrow-key count global))
          (i64_map.contains? template-modules (tli-extract-owner ctx global))
          (< (tli-extract-body ctx global) 0))
        (let
          [writers (effects.reach! graph global (&mut wrote))]
          [readers
            (effects.reach!
              graph
              (tc.tc-global-effect-safe-read-key count global)
              (&mut seen))]
          (for [k (iterator.range 0 (effect_words.len (& readers)))]
            (let
              [node (effect_words.get (& readers) k 0)]
              (set! (array-ref seen node) 0)
              ;; A write covers the read.
              (when
                (= (array-ref wrote node) 0)
                (indices.push-ref!
                  (&mut (array-ref (deref lists) node))
                  (+ (* global 4) tli.tli-global-read-only)))))
          (for [k (iterator.range 0 (effect_words.len (& writers)))]
            (set! (array-ref wrote (effect_words.get (& writers) k 0)) 0)))))
    writes))

;; The symbol of each global that `routed` writes or `spawn` writes or reads,
;; resolved once per library; other declarations stay empty.
(define (tli-extract-global-symbols
  [ctx : tc.TcContext]
  [sources : (& sources (__tl_dyn-array TliSource))]
  [root-origins : (& root-origins (__tl_dyn-array i64))]
  [routed : (& routed effects.Graph)]
  [spawn : (& spawn effects.Graph)]
  [count : i64])
  (:cold) : (__tl_dyn-array String)
  (let
    [out : (__tl_dyn-array String) (__tl_make-array String count)]
    [reads : i64 (tc.tc-global-effect-read-key count 0)]
    (for [index (iterator.range 0 count)]
      (set!
        (array-ref out index)
        (if (or
          (effects.written? routed index)
          (effects.written?
            routed
            (tc.tc-global-effect-safe-read-key count index))
          (effects.written? spawn index)
          (effects.written? spawn (+ reads index)))
          (tli-extract-symbol-at ctx sources root-origins index)
          "")))
    out))

;; Per node of `graph`, the spawn graph or the plain effect graph, the signature
;; type id (`types`) of every bucket below `end` it reaches past itself: a call
;; through a function value of that signature, or a callback such a call reaches
;; making one in turn.
;; -1 stands for a bucket no call site typed, or the whole union, which
;; reaches every bucket: a node reaching it records nothing more.
(define (tli-extract-spawn-calls
  [graph : (&mut graph effects.Graph)]
  [types : (& types i64_map.Map)]
  [count : i64]
  [end : i64])
  (:cold) : (__tl_dyn-array indices.Vec)
  (let
    [nodes : i64 (array-length graph.callers)]
    [out : (__tl_dyn-array indices.Vec) (__tl_make-array indices.Vec nodes)]
    [seen : (__tl_dyn-array i64) (__tl_make-array i64 nodes)]
    (for [index (iterator.range 0 nodes)]
      (set! (array-ref out index) (indices.new)))
    ;; The union and each bucket are named by a synthetic negative key. The
    ;; union's callers stay marked in `seen`, so no bucket walk revisits them;
    ;; the wild node past the union needs no signature.
    (effects.add-write! graph count (- -1 count))
    (let
      [whole : effect_words.Vec (effects.reach! graph (- -1 count) (&mut seen))]
      (for [at (iterator.range 0 (effect_words.len (& whole)))]
        (let
          [index : i64 (effect_words.get (& whole) at 0)]
          (unless
            (= index count)
            (indices.push-ref! (&mut (array-ref out index)) -1)))))
    (for [node (iterator.range (+ count 2) (math.i64-min nodes end))]
      (when (= (i64_map.get-value-or types node -1) -2) (continue))
      (effects.add-write! graph node (- -1 node))
      (let
        [signature : i64 (i64_map.get-value-or types node -1)]
        [reached : effect_words.Vec
          (effects.reach! graph (- -1 node) (&mut seen))]
        (for [at (iterator.range 0 (effect_words.len (& reached)))]
          (let
            [index : i64 (effect_words.get (& reached) at 0)]
            (unless
              (= index node)
              (indices.push-ref! (&mut (array-ref out index)) signature))
            (set! (array-ref seen index) 0)))))
    out))

;; Per plain graph node, the signature type ids of the calls through function
;; values it reaches; `types` gets the type id of each signature's node.
(define (tli-extract-plain-calls
  [ctx : tc.TcContext]
  [types : (&mut types i64_map.Map)]
  [count : i64])
  (:cold) : (__tl_dyn-array indices.Vec)
  (let
    [state
      (unsafe
        (ptr-read (tc.tc-global-call-effects-ensure! ctx)))]
    (for [at (iterator.range 0 (i64_map.iter-end (& state.arena-call-types)))]
      (match (i64_map.entry-at (& state.arena-call-types) at)
        [(EntrySome type _)
          (i64_map.insert-ref!
            types
            (tc.tc-plain-effect-func-node!
              ctx
              (& (ast.ty-node-get type))
              true
              count)
            type)]
        [_ unit]))
    (for [at (iterator.range 0 (nodes.iter-end (& state.plain-nodes)))]
      (match (nodes.entry-at (& state.plain-nodes) at)
        [(EntrySome key node)
          ;; An even negative arity names a bucket of functions only.
          (when
            (and (< (tuple-ref key 0) 0) (= (bit-and (tuple-ref key 0) 1) 0))
            (i64_map.insert-ref! types node -2))]
        [_ unit]))
    (let
      [graph
        (tc.tc-plain-effect-query-graph (tc.tc-global-call-effects-ensure! ctx))]
      (tli-extract-spawn-calls
        (&mut graph)
        types
        count
        (array-length graph.callers)))))

;; Mark every direct caller of `target` in `graph` as writing `key` so a
;; summary reports paths of length >= 1 reaching `target`.
(define (tli-extract-mark-callers!
  [graph : (&mut graph effects.Graph)]
  [target : i64]
  [key : i64]
  [skip : i64])
  (:cold) : unit
  (let
    [cursor : i64 (array-ref graph.callers target)]
    (while (!= cursor 0)
      (let
        [edge : effects.Edge (effects.link-at (& graph.links) (- cursor 1))]
        (when (!= edge.node skip) (effects.add-write! graph edge.node key))
        (set! cursor edge.next)))))

;; Length->=1 reachability on `routed` to the indirect union (`count`) or any
;; signature bucket (`count + 2 ..`), covering untagged `in-arena` rescans and
;; bodyless extern edges into the union.
(define (tli-extract-routed-indirect!
  [routed : (&mut routed effects.Graph)]
  [parents : (& parents i64_map.Map)]
  [count : i64])
  (:cold) : (__tl_dyn-array i64)
  (let
    [nodes : i64 (array-length routed.callers)]
    (tli-extract-mark-callers! routed count -1 -1)
    (for [node (iterator.range (+ count 2) nodes)]
      (let
        [skip : i64 (i64_map.get-value-or parents node -1)]
        (when (!= skip -2) (tli-extract-mark-callers! routed node -1 skip))))
    (effects.summary! routed -1)))

;; The call graph whose global writes a row records. A source check routes a
;; call through a function value to the arena-store bucket of its signature,
;; so a row does not take every write of the library's indirect union: the
;; plain graph without its edges into the union, plus the arena-store graph,
;; whose calls reach the buckets, plus the untagged rescans
;; (`tli-extract-untagged-rescans`). A caller with no body here keeps its
;; plain edge into the union (#11168).
(define (tli-extract-routed-graph
  [ctx : tc.TcContext]
  [count : i64]
  [graph : (& graph effects.Graph)]
  [arena-graph : (& arena-graph effects.Graph)]
  [rescanned : (& rescanned effects.Graph)])
  (:cold) : effects.Graph
  (let
    [size : i64
      (math.i64-max
        (array-length graph.callers)
        (math.i64-max
          (array-length arena-graph.callers)
          (array-length rescanned.callers)))]
    [routed : effects.Graph (effects.new-with-extra count (- size (+ count 1)))]
    [cursor : i64 (array-ref graph.callers count)]
    (effects.append-except! (&mut routed) graph count)
    (effects.append! (&mut routed) arena-graph)
    (effects.append! (&mut routed) rescanned)
    (while (!= cursor 0)
      (let
        [edge : effects.Edge (effects.link-at (& graph.links) (- cursor 1))]
        (when
          (and (< edge.node count) (< (tli-extract-body ctx edge.node) 0))
          (effects.add-call! (&mut routed) edge.node count))
        (set! cursor edge.next)))
    routed))

;; The arena-store scan drops a call inside an explicit `in-arena` whose
;; arguments bring no outside value. Only a body the union scan found
;; contributing holds a call inside an arena scope: scan each one holding
;; `in-arena` again with no arena operand tagged, which keeps that call. A
;; rescan may intern a bucket node no other call site named, which grows the
;; arena-store graph in `state`.
(define (tli-extract-untagged-rescans
  [ctx : tc.TcContext]
  [state : (MutPtr tc.TcGlobalCallEffects)]
  [count : i64])
  (:cold) : effects.Graph
  (let
    [rescanned : effects.Graph (effects.new count)]
    [union-count : i64
      (unsafe
        (deref state).union-count)]
    (for [k
      (iterator.range
        0
        (if (< union-count 0)
          count
          union-count))]
      (let
        [index : i64
          (if (< union-count 0)
            k
            (unsafe
              (array-ref (deref state).union-declarations.slots k)))]
        [body : i64 (tli-extract-body ctx index)]
        (when
          (and (>= body 0) (with-scratch (tli-extract-in-arena-body? ctx body)))
          (tli-extract-untagged-scan! ctx state count index (&mut rescanned)))))
    rescanned))

;; The body of runtime declaration `index`, else -1.
(define (tli-extract-body [ctx : tc.TcContext] [index : i64])
  (:cold) : i64
  (match (symbols.compiler-symbols-decl-at-index
    (tc.tc-context-symbols (& ctx))
    index)
    [(Ok decl)
      (match (ast.ast-decl-unwrapped-ref (& decl))
        [(or (DefFn _ _ _ _ body _) (Def _ _ _ body)) body]
        [_ -1])]
    [(Err _) -1]))

;; Whether body `root` holds an `in-arena` form outside quoted code.
(define (tli-extract-in-arena-body? [ctx : tc.TcContext] [root : i64])
  (:cold) : bool
  (let
    [pending : indices.Vec (indices.new)]
    [cursor : i64 0]
    (indices.push-ref! (&mut pending) root)
    (while (< cursor (indices.len (& pending)))
      (let
        [id : i64 (indices.get (& pending) cursor -1)]
        (+= cursor 1)
        (match (tc.tc-context-expr-get ctx id)
          [(or (Quote _) (Quasiquote _) (Comptime _) (TypeLiteral _)) unit]
          [(InArena _ _) (return true)]
          [_
            (let
              [children : ast.AstExprChildList
                (ast.ast-expr-children (tc.tc-context-expr-get ctx id))]
              (for [k (iterator.range 0 children.len)]
                (match (array-ref children.slots k)
                  [(Expr child) (indices.push-ref! (&mut pending) child)]
                  [_ unit])))])))
    false))

;; Add to `out` an arena-store scan of declaration `index` with no arena
;; operand tagged: its calls reach their buckets, and every call inside an
;; explicit `in-arena` stays (see `tc-arena-store-invokes?`).
(define (tli-extract-untagged-scan!
  [ctx : tc.TcContext]
  [state : (MutPtr tc.TcGlobalCallEffects)]
  [count : i64]
  [index : i64]
  [out : (&mut out effects.Graph)])
  (:cold) : unit
  (let
    [collector : tc.TcGlobalEffectCollector
      (tc.tc-global-effect-collector
        (effects.new-with-extra count (tc.tc-arena-store-union-nodes state))
        (unsafe
          (deref state).typed-temporaries)
        (__tl_make-array i64 (+ count 1))
        (i64_map.with-capacity 0)
        true)]
    (tc.tc-global-effect-scan-declaration! ctx (&mut collector) index)
    (let
      [needed : i64 (array-length collector.graph.callers)]
      (when
        (> needed (array-length out.callers))
        (effects.reserve-node! out (- needed 1))))
    (effects.append! out (& collector.graph))))

;; The distinct call signatures recorded for each arena-store bucket, in one
;; pass over the recorded calls.
(define (tli-extract-bucket-calls
  [state : (MutPtr tc.TcGlobalCallEffects)]
  [count : i64]
  [buckets : i64])
  (:cold) : (__tl_dyn-array indices.Vec)
  (let
    [recorded : i64_map.Map
      (unsafe
        (deref state).arena-call-types)]
    [calls : (__tl_dyn-array indices.Vec) (__tl_make-array indices.Vec buckets)]
    (for [slot (iterator.range 0 (i64_map.iter-end (& recorded)))]
      (match (i64_map.entry-at (& recorded) slot)
        [(EntrySome signature node)
          (let
            [bucket : i64 (- node (+ count 2))]
            [seen : bool false]
            (when
              (and (>= bucket 0) (< bucket buckets))
              (for [k
                (iterator.range 0 (indices.len (& (array-ref calls bucket))))]
                (when
                  (tc.tc-type-eq-id
                    (indices.get (& (array-ref calls bucket)) k -1)
                    signature)
                  (set! seen true)))
              (unless
                seen
                (indices.push-ref! (&mut (array-ref calls bucket)) signature))))]
        [_ unit]))
    calls))

;; A new call-set row of the record for the buckets `buckets`: the record's
;; type slot of every signature of each bucket, and of `unit` for bucket -1:
;; any function value.
(define (tli-extract-call-set!
  [out : (&mut TliExtractModule)]
  [ctx : tc.TcContext]
  [roots : (& (TliExtractRoots s m o))]
  [facts : (& facts TliExtractEffects)]
  [buckets : (& indices.Vec)])
  (:cold) : i64
  (let
    [row : indices.Vec (indices.new)]
    [slot : i64 (call_sets.len (& out.call-sets))]
    (for [k (iterator.range 0 (indices.len buckets))]
      (when
        (< (indices.get buckets k -1) 0)
        (indices.push-ref!
          (&mut row)
          (tli-extract-call-type-slot!
            out
            ctx
            roots
            (ast.ty-node-push (& (ast.AstType.Unit)))))
        (continue))
      (let
        [signatures : (& facts indices.Vec)
          (& (array-ref facts.arena-bucket-calls (indices.get buckets k -1)))]
        (for [j (iterator.range 0 (indices.len signatures))]
          (indices.push-ref!
            (&mut row)
            (tli-extract-call-type-slot!
              out
              ctx
              roots
              (indices.get signatures j -1))))))
    (call_sets.push-ref!
      (&mut out.call-sets)
      (tli-extract-finish-vector i64 row))
    slot))

;; The record's `arena-call-types` slot of signature type id `signature`.
(define (tli-extract-call-type-slot!
  [out : (&mut TliExtractModule)]
  [ctx : tc.TcContext]
  [roots : (& (TliExtractRoots s m o))]
  [signature : i64])
  (:cold) : i64
  (let
    [type-slot : i64
      (i64_map.get-value-or (& out.call-type-slots) signature -1)]
    (when
      (< type-slot 0)
      (set! type-slot (call_types.len (& out.call-types)))
      (call_types.push-ref!
        (&mut out.call-types)
        (tli-extract-type-in ctx roots (ast.ty-node-get signature)))
      (i64_map.insert-ref! (&mut out.call-type-slots) signature type-slot))
    type-slot))

;; The record's `arena-call-sets` row of the signatures `signatures` that
;; `tli-extract-spawn-calls` found in either graph, else -1 when there is none
;; or one is -1 (any signature). Summaries with the same signatures share a row.
(define (tli-extract-spawn-call-set!
  [out : (&mut TliExtractModule)]
  [ctx : tc.TcContext]
  [roots : (& (TliExtractRoots s m o))]
  [signatures : (& indices.Vec)])
  (:cold) : i64
  (when
    (or
      (= (indices.len signatures) 0)
      (tli-extract-spawn-calls-any? signatures))
    (return -1))
  (let
    [row : indices.Vec (indices.new)]
    [key : i64 (indices.len signatures)]
    (for [k (iterator.range 0 (indices.len signatures))]
      (let
        [slot : i64
          (tli-extract-call-type-slot!
            out
            ctx
            roots
            (indices.get signatures k -1))]
        (unless
          (indices.contains? (& row) slot)
          (indices.push-ref! (&mut row) slot)
          (set! key (hash.combine key slot)))))
    (let
      [found : i64 (i64_map.get-value-or (& out.spawn-set-slots) key -1)]
      (when
        (and
          (>= found 0)
          (tli-extract-same-slots?
            (& (array-ref out.call-sets.slots found))
            (& row)))
        (return found))
      (let
        [slot : i64 (call_sets.len (& out.call-sets))]
        (call_sets.push-ref!
          (&mut out.call-sets)
          (tli-extract-finish-vector i64 row))
        (when
          (< found 0)
          (i64_map.insert-ref! (&mut out.spawn-set-slots) key slot))
        slot))))

;; Whether spawn call signatures `signatures` reach the whole union.
(define (tli-extract-spawn-calls-any? [signatures : (& indices.Vec)])
  (:cold) : bool
  (for [k (iterator.range 0 (indices.len signatures))]
    (when (< (indices.get signatures k 0) 0) (return true)))
  false)

;; Whether call-set row `row` lists exactly the type slots of `slots`.
(define (tli-extract-same-slots?
  [row : (& (__tl_dyn-array i64))]
  [slots : (& indices.Vec)])
  (:cold) : bool
  (when (!= (array-length (deref row)) (indices.len slots)) (return false))
  (for [k (iterator.range 0 (indices.len slots))]
    (when
      (!= (array-ref (deref row) k) (indices.get slots k -1))
      (return false)))
  true)

;; The buckets of trie node `node`, appended to `out`.
(define (tli-extract-set-buckets!
  [facts : (& facts TliExtractEffects)]
  [node : i64]
  [out : (&mut indices.Vec)]) : unit
  (let
    [at : i64 node]
    (while (> at 0)
      (indices.push-ref! out (indices.get (& facts.arena-set-bucket) at -1))
      (set! at (indices.get (& facts.arena-set-parent) at 0)))))

;; The buckets whose function values the library's arena checks took to
;; store nothing where it would outlive an arena (`tc-arena-store-assume!`,
;; #11694), walking the uncollapsed query DAG so helpers and wrapping lambdas
;; export the indirect call buckets they actually reach without merging peers.
;; Of bucket `b`, element `b + 1` is the mask of the stores asked about, 0 when
;; not assumed. Bucket -1 stands for every function value of the program: a root
;; that reaches the whole union, as C code does that may call one back (#13226).
;; It is only asked about stores into a global: a stdlib function that stores
;; through an argument would refuse programs that one file accepts. The union's
;; own buckets are named only for a root whose check itself asked more than that.
(define (tli-extract-assumed
  [ctx : tc.TcContext]
  [cnt : i64]
  [facts : (& facts TliExtractEffects)])
  (:cold) : (__tl_dyn-array i64)
  (let
    [st (tc.tc-global-call-effects-ensure! ctx)]
    [roots
      (unsafe
        (deref st).arena-assumed)]
    [none (__tl_make-array i64 0)]
    (when (= (effect_words.len (& roots)) 0) (return none))
    (let
      [qg (tc.tc-arena-store-query-graph st)]
      [rm
        (unsafe
          (deref st).arena-bucket-to-tli)]
      [nb (array-length facts.arena-bucket-calls)]
      [n (array-length qg.callers)]
      [lam (__tl_make-array bool n)]
      [out (__tl_make-array i64 (+ nb 1))]
      [lams (effect_words.new)]
      [union (__tl_make-array bool (+ cnt 1))]
      (tc.tc-arena-store-lambda-nodes! st (&mut lams))
      (for [i (iterator.range 0 lams.len)]
        (let
          [d (effect_words.get (& lams) i -1)]
          (when (and (>= d 0) (< d n)) (set! (array-ref lam d) true))))
      (for [bit
        (array
          tli.tli-assumed-global
          tli.tli-assumed-argument
          tli.tli-assumed-chosen)]
        (let
          [vis (__tl_make-array bool n)]
          [whole? false]
          (set! (array-ref union cnt) false)
          (for [pass (iterator.range 0 2)]
            (for [i (iterator.range 0 roots.len)]
              (let
                [entry (effect_words.get (& roots) i 0)]
                [r (shr entry 3)]
                ;; First the roots asked about more than one kind of store.
                [more? (> (bit-and entry 7) tli.tli-assumed-argument)]
                (when
                  (or (= (bit-and entry bit) 0) (!= more? (= pass 0)))
                  (continue))
                (when
                  (or
                    (< r 0)
                    (and (< r cnt) (!= (array-ref facts.arena-any r) 0)))
                  (set! (array-ref out 0) tli.tli-assumed-global))
                (when
                  (and
                    (>= r 0)
                    (< r n)
                    (or
                      (>= r cnt)
                      (!= (bit-and (array-ref facts.fnflow.ext r) 3) 0)))
                  (set! (array-ref vis r) true))))
            (tc.tc-arena-store-reach! (& qg) (&mut vis) (& union))
            (when
              (= pass 0)
              (set! whole? (and (< cnt n) (array-ref vis cnt)))
              (set! (array-ref union cnt) true)))
          (when
            (and (< cnt n) (array-ref vis cnt))
            (set! (array-ref out 0) tli.tli-assumed-global))
          (for [u (iterator.range cnt n)]
            (when
              (and
                (array-ref vis u)
                (not (array-ref lam u))
                (or whole? (!= u cnt)))
              (let
                [lo : i64
                  (- (tc.tc-arena-store-remap-node cnt (& rm) u) (+ cnt 2))]
                [hi : i64 (+ lo 1)]
                (when (= u cnt) (set! lo 0) (set! hi nb))
                (for [bi (iterator.range lo hi)]
                  (when
                    (and
                      (>= bi 0)
                      (< bi nb)
                      (>
                        (indices.len
                          (& (array-ref facts.arena-bucket-calls bi)))
                        0))
                    (set!
                      (array-ref out (+ bi 1))
                      (bit-or (array-ref out (+ bi 1)) bit)))))))))
      out)))

;; The record's `assumed-calls`: a new row for the buckets of each mask in
;; `assumed`, so rows ascend and name a bucket once.
(define (tli-extract-assumed-calls!
  [out : (&mut TliExtractModule)]
  [ctx : tc.TcContext]
  [roots : (& (TliExtractRoots s m o))]
  [facts : (& facts TliExtractEffects)]
  [assumed : (& (__tl_dyn-array i64))])
  (:cold) : (__tl_dyn-array i64)
  (let
    [calls : indices.Vec (indices.new)]
    (for [mask (iterator.range 1 8)]
      (let
        [buckets : indices.Vec (indices.new)]
        (for [at (iterator.range 0 (array-length (deref assumed)))]
          (when
            (= (array-ref (deref assumed) at) mask)
            (indices.push-ref! (&mut buckets) (- at 1))))
        (when
          (> buckets.len 0)
          (indices.push-ref!
            (&mut calls)
            (tli-extract-call-set! out ctx roots facts (& buckets)))
          (indices.push-ref! (&mut calls) mask))))
    (tli-extract-finish-vector i64 calls)))

;; The record's call-set row of declaration `index`, else -1. Declarations
;; that reach the same buckets share it.
(define (tli-extract-fn-call-set!
  [out : (&mut TliExtractModule)]
  [ctx : tc.TcContext]
  [roots : (& (TliExtractRoots s m o))]
  [facts : (& facts TliExtractEffects)]
  [index : i64])
  (:cold) : i64
  (let
    [node : i64 (array-ref facts.arena-set index)]
    (when (or (!= (array-ref facts.arena-any index) 0) (= node 0)) (return -1))
    (let
      [found : i64 (i64_map.get-value-or (& out.call-set-slots) node -1)]
      (when (>= found 0) (return found))
      (let
        [buckets : indices.Vec (indices.new)]
        (tli-extract-set-buckets! facts node (&mut buckets))
        (let
          [slot : i64 (tli-extract-call-set! out ctx roots facts (& buckets))]
          (i64_map.insert-ref! (&mut out.call-set-slots) node slot)
          slot)))))

;; Whether a union node of the arena-store graph calls declaration `index`:
;; its value escapes, so a call through a function value may reach it.
(define (tli-extract-arena-callback?
  [graph : (& graph effects.Graph)]
  [index : i64])
  (:cold) : bool
  (let
    [cursor : i64 (array-ref graph.callers index)]
    [found : bool false]
    (while (and (not found) (!= cursor 0))
      (let
        [edge : effects.Edge (effects.link-at (& graph.links) (- cursor 1))]
        (when (>= edge.node graph.indirect) (set! found true))
        (set! cursor edge.next)))
    found))

(define (tli-extract-summary
  [facts : (& facts TliExtractEffects)]
  [index : i64]
  [call-set : i64]
  [write-set : i64]
  [spawn-write-set : i64]
  [spawn-read-set : i64]
  [spawn-call-set : i64]
  [plain-call-set : i64]
  [params : i64]
  [ret : (& ast.AstType)]
  [comptime-only : bool]
  [unsafe-decl : bool]
  [must-use : bool]
  [cold? : bool])
  (:cold) : tli.TliFnSummary
  (let
    [mask : i64 0]
    [extra : indices.Vec (indices.new)]
    (for [param (iterator.range 0 params)]
      (when
        (tc.tc-fnflow-argument? (& facts.fnflow) index param)
        (if (< param 64)
          (set! mask (bit-or mask (shl 1 param)))
          (indices.push-ref! (&mut extra) param))))
    (tli.TliFnSummary
      (+
        (tli-extract-flag unsafe-decl 1)
        (tli-extract-flag comptime-only 2)
        ;; PURE: a checked comptime declaration, or a runtime function that
        ;; returns, writes no global, makes no indirect call and reaches no
        ;; unsafe, extern or walk-rejected declaration.
        (tli-extract-flag
          (and
            (not unsafe-decl)
            (or
              comptime-only
              (and
                (= (array-ref facts.impure index) 0)
                (= (array-ref facts.indirect index) 0)
                (not (array-ref facts.writes-global index))
                (match ret
                  [(Never) false]
                  [_ true]))))
          4)
        (tli-extract-flag
          (match ret
            [(Never) true]
            [_ false])
          8)
        (tli-extract-flag (!= (array-ref facts.global-arena index) 0) 16)
        (tli-extract-flag
          (!= (array-ref facts.indirect index) 0)
          tli.tli-fn-has-indirect-effects)
        (tli-extract-flag must-use 128)
        (tli-extract-flag cold? tli.tli-fn-cold)
        (tli-extract-flag
          (!= (array-ref facts.param-arena index) 0)
          tli.tli-fn-stores-ambient-arena-arg)
        (tli-extract-flag
          (!= (array-ref facts.chosen-arena index) 0)
          tli.tli-fn-stores-chosen-arena)
        (tli-extract-flag
          (!= (array-ref facts.hidden-arena index) 0)
          tli.tli-fn-hides-arena-store)
        (tli-extract-flag
          (!= (array-ref facts.arena-any index) 0)
          tli.tli-fn-arena-calls-any)
        (tli-extract-flag
          (tli-extract-arena-callback? (& facts.arena-graph) index)
          tli.tli-fn-arena-callback)
        (tli-extract-flag
          (array-ref facts.spawn-callbacks index)
          tli.tli-fn-spawn-callback)
        (tli-extract-flag
          (tli-extract-spawn-calls-any? (& (array-ref facts.spawn-calls index)))
          tli.tli-fn-spawn-calls-any)
        (if comptime-only
          0
          (+
            (tli-extract-sync-return-flag
              (array-ref facts.sync-return-origin index))
            (tli-extract-flag
              (array-ref facts.sync-switches-arena index)
              tli.tli-fn-sync-switches-arena))))
      mask
      (tli-extract-finish-vector i64 extra)
      call-set
      write-set
      spawn-write-set
      spawn-read-set
      spawn-call-set
      plain-call-set
      (array-ref facts.call-flow index)
      -1
      (cast 0 : u8)
      0
      0
      0
      (make-array u8 32))))

;; A source check adds every runtime lambda body to the arena-store bucket of
;; its parameter types and to the plain indirect union, whether or not the
;; lambda escapes. A prebuilt record has no bodies, so each bucket a module's
;; lambdas join gets one never-called ARENA_CALLBACK row with that bucket's
;; arena-store effects and global writes, and the spawn writes and reads of
;; spawn bucket `spawn-node`, which a consumer seeds as it seeds an escaping
;; function (#11068). An unknown bucket takes the whole union's.
(define (tli-extract-lambda-summary
  [out : (&mut TliExtractModule)]
  [ctx : tc.TcContext]
  [roots : (& (TliExtractRoots s m o))]
  [facts : (& facts TliExtractEffects)]
  [node : i64]
  [spawn-node : i64]
  [plain-node : i64])
  (:cold) : tli.TliFnSummary
  (let
    [indirect : i64 facts.arena-graph.indirect]
    ;; A bucket the effect scan never saw may call anything.
    [known : bool (< node (array-length facts.arena-set))]
    ;; A spawn bucket no scanned lambda joined (every one is in `unsafe`
    ;; code) reaches nothing, as for a source spawn check.
    [spawn-known : bool (< spawn-node (array-length facts.spawn-writes))]
    [spawn-calls-any? : bool
      (and
        spawn-known
        (tli-extract-spawn-calls-any?
          (& (array-ref facts.spawn-calls spawn-node))))]
    [spawn-write-set : i64
      (if spawn-known
        (tli-extract-write-set!
          out
          facts
          (& (array-ref facts.spawn-writes spawn-node)))
        -1)]
    [spawn-read-set : i64
      (if spawn-known
        (tli-extract-write-set!
          out
          facts
          (& (array-ref facts.spawn-reads spawn-node)))
        -1)]
    [spawn-call-set : i64
      (if spawn-known
        (tli-extract-spawn-call-set!
          out
          ctx
          roots
          (& (array-ref facts.spawn-calls spawn-node)))
        -1)]
    [spawn-callback? : bool
      (or
        (>= spawn-write-set 0)
        (>= spawn-read-set 0)
        (>= spawn-call-set 0)
        spawn-calls-any?)]
    ;; A plain bucket the effect scan never saw may call anything.
    [plain-known : bool (< plain-node (array-length facts.plain-calls))]
    ;; Its own type counts: the lists leave out a node's way back to itself.
    [plain-calls : indices.Vec (indices.new)]
    [own : i64 (i64_map.get-value-or (& facts.plain-types) plain-node -1)]
    (when (>= own 0) (indices.push-ref! (&mut plain-calls) own))
    (if plain-known
      (tli-extract-append-globals!
        (&mut plain-calls)
        (& (array-ref facts.plain-calls plain-node)))
      (indices.push-ref! (&mut plain-calls) -1))
    (tli.TliFnSummary
      (+
        tli.tli-fn-arena-callback
        (tli-extract-flag spawn-callback? tli.tli-fn-spawn-callback)
        (tli-extract-flag
          (or
            (not known)
            (not plain-known)
            (> (indices.len (& (array-ref facts.plain-calls plain-node))) 0)
            (tli-extract-node-fact? facts.routed-indirect node))
          tli.tli-fn-has-indirect-effects)
        (tli-extract-flag (tli-extract-node-fact? facts.global-arena node) 16)
        (tli-extract-flag
          (tli-extract-node-fact? facts.chosen-arena node)
          tli.tli-fn-stores-chosen-arena)
        (tli-extract-flag
          (tli-extract-node-fact? facts.hidden-arena node)
          tli.tli-fn-hides-arena-store)
        (tli-extract-flag
          (tli-extract-node-fact? facts.param-arena node)
          tli.tli-fn-stores-ambient-arena-arg)
        (tli-extract-flag
          (or (not known) (!= (array-ref facts.arena-any node) 0))
          tli.tli-fn-arena-calls-any)
        (tli-extract-flag spawn-calls-any? tli.tli-fn-spawn-calls-any))
      0
      (__tl_make-array i64 0)
      (if known
        (tli-extract-fn-call-set! out ctx roots facts node)
        -1)
      (tli-extract-write-set!
        out
        facts
        (&
          (array-ref
            facts.globals
            (if (and known (< node (array-length facts.globals)))
              node
              indirect))))
      spawn-write-set
      spawn-read-set
      spawn-call-set
      (tli-extract-spawn-call-set! out ctx roots (& plain-calls))
      (tli.tli-call-flow-opaque)
      -1
      (cast 0 : u8)
      0
      0
      0
      (make-array u8 32))))

;; Whether arena-store summary `reach` marks `node`; a union node past its
;; end was never reached.
(define (tli-extract-node-fact? [reach : (& (__tl_dyn-array i64))] [node : i64])
  (:cold) : bool
  (and
    (< node (array-length (deref reach)))
    (!= (array-ref (deref reach) node) 0)))

;; The callback row of the lambdas with parameters `params` and return `ret`,
;; once per arena-store bucket, return type and module. A consumer's spawn
;; check files a callback under its parameter and return types, as a source
;; lambda joins them, so the row declares the lambda's return (#11201). An
;; undeclared return makes a source lambda a wild candidate, which every
;; bucket reaches: its row returns a type variable no source spells, which a
;; consumer files there too. All rows of one arena-store bucket share its
;; summary.
(define (tli-extract-lambda-row!
  [out : (&mut TliExtractModule)]
  [ctx : tc.TcContext]
  [roots : (& (TliExtractRoots s m o))]
  [facts : (& facts TliExtractEffects)]
  [module-name : (& str)]
  [raw-module-name : (& str)]
  [decl-path : (& str)]
  [is-stdlib : bool]
  [package-archive : bool]
  [params : (& ast.AstParamList)]
  [ret : (& ast.AstMaybeType)])
  (:cold) : unit
  (let
    [node : i64
      (tc.tc-arena-store-tli-lambda-node
        ctx
        facts.arena-graph.indirect
        params
        ret)]
    [resolved : ast.AstType
      (match ret
        [(Some ty) (tc.tc-resolve-type-ref ctx ty)]
        [(No) (ast.AstType.Unit)])]
    [ret-id : i64
      (match ret
        [(Some _) (ast.ty-node-push (& resolved))]
        [(No) -1])]
    [rows : i64 (/ (indices.len (& out.lambda-rows)) 2)]
    (for [k (iterator.range 0 rows)]
      (let
        [seen : i64 (indices.get (& out.lambda-rows) (+ (* k 2) 1) -1)]
        (when
          (and
            (= (indices.get (& out.lambda-rows) (* k 2) -1) node)
            (if (or (< seen 0) (< ret-id 0))
              (= seen ret-id)
              (tc.tc-type-eq-id seen ret-id)))
          (return unit))))
    (let
      [spelling : String (tli.tli-lambda-callback-name module-name rows)]
      [fn-symbol : String
        (tli-extract-native-symbol
          is-stdlib
          package-archive
          module-name
          raw-module-name
          decl-path
          (& (tli.tli-lambda-callback-symbol module-name rows)))]
      ;; The lambdas' bucket of the spawn graph: their parameter and return
      ;; types, or the wild node without a declared return. A copy of the
      ;; collector looks it up; the lists are already summarized.
      [spawn : tc.TcGlobalEffectCollector
        (unsafe
          (ptr-read (__tl_array-data facts.spawn)))]
      [spawn-node : i64
        (tc.tc-spawn-global-param-bucket!
          ctx
          (&mut spawn)
          params
          ret
          (tc.tc-spawn-scan-wild spawn.spawn-state))]
      [summary : tli.TliFnSummary
        (tli-extract-lambda-summary
          out
          ctx
          roots
          facts
          node
          spawn-node
          (tc.tc-plain-effect-param-bucket!
            ctx
            params
            ret
            false
            (tc.tc-plain-effect-wild-node facts.arena-graph.indirect)))]
      (indices.push-ref! (&mut out.lambda-rows) node)
      (indices.push-ref! (&mut out.lambda-rows) ret-id)
      (functions.push-ref!
        (&mut out.functions)
        (tli.TliFnDecl
          spelling
          (string.copy module-name)
          fn-symbol
          0
          0
          ""
          false
          0
          (__tl_make-array tli.TliExternLinkInput 0)
          (tli-extract-params ctx roots params)
          (if (< ret-id 0)
            (tli.TliType.Var (tli.tli-lambda-callback-return-var))
            (tli-extract-type-in ctx roots resolved))
          summary)))))

;; Whether body `root` holds a lambda, and with `emit` the callback rows of
;; its lambdas. Quoted and comptime code holds no runtime lambda, as for the
;; source effect scan.
(define (tli-extract-lambda-rows!
  [out : (&mut TliExtractModule)]
  [ctx : tc.TcContext]
  [roots : (& (TliExtractRoots s m o))]
  [facts : (& facts TliExtractEffects)]
  [module-name : (& str)]
  [raw-module-name : (& str)]
  [decl-path : (& str)]
  [is-stdlib : bool]
  [package-archive : bool]
  [root : i64]
  [emit : bool])
  (:cold) : bool
  (let
    [pending : indices.Vec (indices.new)]
    [cursor : i64 0]
    [found : bool false]
    (indices.push-ref! (&mut pending) root)
    (while (< cursor (indices.len (& pending)))
      (let
        [id : i64 (indices.get (& pending) cursor -1)]
        [walk : bool
          (match (tc.tc-context-expr-get ctx id)
            [(or (Quote _) (Quasiquote _) (Comptime _) (TypeLiteral _)) false]
            [(Lambda payload)
              (set! found true)
              (when
                emit
                (match (__tl-box-place payload)
                  [(Lambda params ret _)
                    (tli-extract-lambda-row!
                      out
                      ctx
                      roots
                      facts
                      module-name
                      raw-module-name
                      decl-path
                      is-stdlib
                      package-archive
                      (& params)
                      (& ret))]))
              emit]
            [_ true])]
        (+= cursor 1)
        (when
          walk
          (let
            [children : ast.AstExprChildList
              (ast.ast-expr-children (tc.tc-context-expr-get ctx id))]
            (for [k (iterator.range 0 children.len)]
              (match (array-ref children.slots k)
                [(Expr child) (indices.push-ref! (&mut pending) child)]
                [_ unit]))))))
    found))

;; A dispatch call runs exactly one of its variants, so its summary is their
;; join: NEVER only when every variant has it (a runtime dispatch is never
;; comptime PURE), every other effect and arena-argument store when any variant
;; has it. An unresolved variant keeps only conservative facts. ARENA_CALLBACK
;; is the dispatch's own: its value escapes when a union node of the arena-store
;; graph calls it.
(define (tli-extract-dispatch-summary
  [out : (&mut TliExtractModule)]
  [ctx : tc.TcContext]
  [roots : (& (TliExtractRoots s m o))]
  [facts : (& facts TliExtractEffects)]
  [index : i64]
  [variant-indices : (& (__tl_dyn-array i64))]
  [sig : (& ast.AstType)]
  [unsafe-decl : bool]
  [must-use : bool])
  (:cold) : tli.TliFnSummary
  (let
    [params : i64
      (match sig
        [(Func args _) (ast.ty-node-list-len args)]
        [_ 0])]
    [ret : ast.AstType
      (match sig
        [(Func _ result-id) (ast.ty-node-get result-id)]
        [_ (ast.AstType.Unit)])]
    [all-flags : i64 8]
    [sync-origin : i64 (array-ref facts.sync-return-origin index)]
    [sync-switches? : bool (array-ref facts.sync-switches-arena index)]
    [sync-mask : i64
      (bit-or
        (bit-or tli.tli-fn-sync-return-static tli.tli-fn-sync-return-fresh)
        tli.tli-fn-sync-switches-arena)]
    [any-flags : i64
      (+
        (tli-extract-flag unsafe-decl 1)
        (tli-extract-flag must-use 128)
        (tli-extract-flag
          (tli-extract-arena-callback? (& facts.arena-graph) index)
          tli.tli-fn-arena-callback)
        (tli-extract-flag
          (array-ref facts.spawn-callbacks index)
          tli.tli-fn-spawn-callback))]
    [mask : i64 0]
    [extra : indices.Vec (indices.new)]
    [writes-out : indices.Vec (indices.new)]
    [spawn-writes-out : indices.Vec (indices.new)]
    [spawn-reads-out : indices.Vec (indices.new)]
    [spawn-calls-out : indices.Vec (indices.new)]
    [plain-calls-out : indices.Vec (indices.new)]
    [reached : indices.Vec (indices.new)]
    [seen : i64_map.Map (i64_map.with-capacity 0)]
    (for [slot (iterator.range 0 (array-length (deref variant-indices)))]
      (let
        [index : i64 (array-ref (deref variant-indices) slot)]
        (if (< index 0)
          (begin
            (set! all-flags 0)
            (indices.push-ref! (&mut plain-calls-out) -1)
            (set!
              any-flags
              (bit-or
                any-flags
                (bit-or
                  tli.tli-fn-has-indirect-effects
                  (bit-or tli.tli-fn-arena-calls-any tli.tli-fn-spawn-calls-any)))))
          (let
            [row : tli.TliFnSummary
              (tli-extract-summary
                facts
                index
                -1
                -1
                -1
                -1
                -1
                -1
                params
                (& ret)
                false
                unsafe-decl
                must-use
                false)]
            (set! all-flags (bit-and all-flags row.effect-flags))
            (set!
              any-flags
              (bit-or
                any-flags
                (bit-and
                  row.effect-flags
                  (bit-not
                    (bit-or
                      12
                      (bit-or
                        sync-mask
                        (bit-or
                          tli.tli-fn-arena-callback
                          tli.tli-fn-spawn-callback)))))))
            (set! mask (bit-or mask row.arena-arg-store-mask))
            (let
              [buckets : indices.Vec (indices.new)]
              (tli-extract-set-buckets!
                facts
                (array-ref facts.arena-set index)
                (&mut buckets))
              (for [k (iterator.range 0 (indices.len (& buckets)))]
                (let
                  [bucket : i64 (indices.get (& buckets) k -1)]
                  (unless
                    (i64_map.contains? (& seen) bucket)
                    (i64_map.insert-ref! (&mut seen) bucket bucket)
                    (indices.push-ref! (&mut reached) bucket)))))
            (for [k (iterator.range 0 (array-length row.arena-arg-store-extra))]
              (indices.push-ref!
                (&mut extra)
                (array-ref row.arena-arg-store-extra k)))
            (tli-extract-append-globals!
              (&mut writes-out)
              (& (array-ref facts.globals index)))
            (tli-extract-append-globals!
              (&mut spawn-writes-out)
              (& (array-ref facts.spawn-writes index)))
            (tli-extract-append-globals!
              (&mut spawn-reads-out)
              (& (array-ref facts.spawn-reads index)))
            (tli-extract-append-globals!
              (&mut plain-calls-out)
              (& (array-ref facts.plain-calls index)))
            (let
              [calls (& (array-ref facts.spawn-calls index))]
              (for [k (iterator.range 0 (indices.len calls))]
                (indices.push-ref!
                  (&mut spawn-calls-out)
                  (indices.get calls k -1))))))))
    (tli.TliFnSummary
      (bit-or
        (bit-or any-flags all-flags)
        (+
          (tli-extract-sync-return-flag sync-origin)
          (tli-extract-flag sync-switches? tli.tli-fn-sync-switches-arena)))
      mask
      (tli-extract-finish-vector i64 extra)
      (if (or
        (!= (bit-and any-flags tli.tli-fn-arena-calls-any) 0)
        (= (indices.len (& reached)) 0))
        -1
        (tli-extract-call-set! out ctx roots facts (& reached)))
      (tli-extract-write-set! out facts (& writes-out))
      (tli-extract-write-set! out facts (& spawn-writes-out))
      (tli-extract-write-set! out facts (& spawn-reads-out))
      (tli-extract-spawn-call-set! out ctx roots (& spawn-calls-out))
      (tli-extract-spawn-call-set! out ctx roots (& plain-calls-out))
      (array-ref facts.call-flow index)
      -1
      (cast 0 : u8)
      0
      0
      0
      (make-array u8 32))))

(define (tli-extract-params
  [ctx : tc.TcContext]
  [roots : (& (TliExtractRoots s m o))]
  [params : (& ast.AstParamList)])
  (:cold) : (__tl_dyn-array tli.TliParam)
  (let
    [out : (__tl_dyn-array tli.TliParam)
      (__tl_make-array tli.TliParam params.len)]
    (for [index (iterator.range 0 params.len)]
      (match (ast.ast-param-list-get params index (ast.ast-param-fallback))
        [(Param name ty mut?)
          (set!
            (array-ref out index)
            (tli.TliParam
              (tli-extract-name name)
              (tli-extract-type-in ctx roots ty)
              mut?))]))
    out))

;; Extern ASTs retain parameter types only. The final anonymous parameter
;; carries the homogeneous tail type when the ABI tag is CVarargsTyped.
(define (tli-extract-extern-params
  [ctx : tc.TcContext]
  [roots : (& (TliExtractRoots s m o))]
  [params : (& ast.AstTypeList)]
  [abi : ast.AstExternAbi])
  (:cold) : (__tl_dyn-array tli.TliParam)
  (let
    [typed-tail : bool
      (match (& abi)
        [(CVarargsTyped _) true]
        [_ false])]
    [out : (__tl_dyn-array tli.TliParam)
      (__tl_make-array
        tli.TliParam
        (+ params.len (tli-extract-flag typed-tail 1)))]
    (for [index (iterator.range 0 params.len)]
      (set!
        (array-ref out index)
        (tli.TliParam
          ""
          (tli-extract-child-in ctx roots (array-ref params.slots index))
          false)))
    (match abi
      [(CVarargsTyped tail)
        (set!
          (array-ref out params.len)
          (tli.TliParam "" (tli-extract-type-in ctx roots tail) false))]
      [_ unit])
    out))

(define (tli-extract-link-inputs [items : (& ast.AstExternLinkInputList)])
  (:cold) : (__tl_dyn-array tli.TliExternLinkInput)
  (let
    [out : (__tl_dyn-array tli.TliExternLinkInput)
      (__tl_make-array tli.TliExternLinkInput items.len)]
    (for [index (iterator.range 0 items.len)]
      (let
        [item (& (array-ref items.slots index))]
        (set!
          (array-ref out index)
          (tli.TliExternLinkInput
            (ast.ast-extern-link-kind-tag (& item.kind))
            (string.copy (& item.text))))))
    out))

(define (tli-extract-bytes [text : (& str)])
  (:cold) : tli.TliConst
  (tli.TliConst.Bytes
    (byte_buf.to-array (byte_buf.from-bytes (byte_buf.str-as-bytes text)))))

(define (tli-extract-const
  [init : (& ir.CompilerIrGlobalInit)]
  [ty : ast.AstType])
  (:cold) : tli.TliConst
  (match init
    [(Const value) (tli-extract-value-const (& value) ty)]
    [(StaticArray bytes)
      (tli-extract-bytes (& (ir.compiler-ir-payload-text bytes)))]
    [(Runtime _) (tli.TliConst.None)]))

(define (tli-extract-value-const
  [value : (& ir.CompilerIrValue)]
  [ty : ast.AstType])
  (:cold) : tli.TliConst
  (match value
    [(I64 n)
      (match (tc.tc-type-strip-region ty)
        [(U64) (tli.TliConst.U64 n)]
        [(U32) (tli.TliConst.U64 (cast (cast n : u32) : i64))]
        [(U16) (tli.TliConst.U64 (cast (cast n : u16) : i64))]
        [(U8) (tli.TliConst.U64 (cast (cast n : u8) : i64))]
        [(I32) (tli.TliConst.I64 (cast (cast n : i32) : i64))]
        [(I16) (tli.TliConst.I64 (cast (cast n : i16) : i64))]
        [(I8) (tli.TliConst.I64 (cast (cast n : i8) : i64))]
        [_ (tli.TliConst.I64 n)])]
    [(Char c) (tli.TliConst.U64 (cast c : i64))]
    [(F64 bits)
      (tli.TliConst.F64Bits
        (match (tc.tc-type-strip-region ty)
          [(F32)
            (cast
              (math.f64-to-bits
                (cast (math.f32-from-bits (cast bits : u32)) : f64))
              : i64)]
          [_ (cast bits : i64)]))]
    [(Bool value) (tli.TliConst.Bool value)]
    [(String value)
      (tli.TliConst.String
        (string.copy (& (ir.compiler-ir-payload-text value))))]
    [(Bytes value) (tli-extract-bytes (& (ir.compiler-ir-payload-text value)))]
    [_ (tli.TliConst.None)]))

(define (tli-extract-macro-params
  [ctx : tc.TcContext]
  [roots : (& (TliExtractRoots s m o))]
  [items : (& ast.AstMacroParamList)])
  (:cold) : (__tl_dyn-array tli.TliMacroParam)
  (let
    [out : (__tl_dyn-array tli.TliMacroParam)
      (__tl_make-array tli.TliMacroParam items.len)]
    (for [index (iterator.range 0 items.len)]
      (match (ast.ast-macro-param-list-get
        items
        index
        (ast.ast-macro-param-fallback))
        [(Param name ty by-ref kinds)
          (let
            [tags : (__tl_dyn-array u8) (__tl_make-array u8 kinds.len)]
            (for [kind (iterator.range 0 kinds.len)]
              (set!
                (array-ref tags kind)
                (tli.tli-macro-type-kind-tag
                  (& (intern.intern-str (array-ref kinds.slots kind))))))
            (set!
              (array-ref out index)
              (tli.TliMacroParam
                (tli-extract-name name)
                (tli-extract-type-in ctx roots ty)
                by-ref
                tags)))]))
    out))

(cfg
  embedded-stdlib-tlci
  (define (tli-extract-native-catalog-digest [generation : i64])
    (:cold) : (Array u8 32)
    (let
      [frame : i64
        (tlci.compiler-embedded-stdlib-tlci-session-index generation)]
      (unless
        (tlci.compiler-embedded-stdlib-tlci-frame-present? frame)
        (io.panic "TLI native macro catalog is unavailable"))
      (tlci.compiler-embedded-stdlib-tlci-frame-sha256 frame))))

(define (tli-extract-companion-macro-index
  [companion : (& TliPackageCompanionBinding)]
  [identity : (& str)])
  (:cold) : i64
  (when (not companion.has-companion) (return -1))
  (for [i (iterator.range 0 (array-length companion.macro-identities))]
    (when
      (string.eq (& (array-ref companion.macro-identities i)) identity)
      (return i)))
  -1)

(define (tli-extract-macro
  [ctx : tc.TcContext]
  [roots : (& (TliExtractRoots s m o))]
  [companion : (& TliPackageCompanionBinding)]
  [is-stdlib : bool]
  [module-name : String]
  [name : String]
  [params : (& ast.AstMacroParamList)]
  [ret : ast.AstType]
  [body-box : i64])
  (:cold) : tli.TliMacroHandle
  (let
    [identity : String
      (tc.macro-tlci-catalog-identity (& module-name) (& name))]
    [result-kind : u8
      (cast
        (cond
          [(tc.tc-macro-result-module? (& ret)) 2]
          [(tc.tc-macro-result-decls? (& ret)) 1]
          [else 0])
        : u8)]
    [uses-expr-type? : bool
      (tc.macro-expr-uses-expr-type?
        (tc.tc-context-expr-bases ctx)
        (tc.tc-context-expr-get ctx body-box))]
    [flags : i64
      (+
        4
        (tli-extract-flag (!= result-kind (cast 0 : u8)) 8)
        (tli-extract-flag uses-expr-type? tli.tli-macro-uses-expr-type))]
    [index : i64 -1]
    [digest : (Array u8 32) (make-array u8 32)]
    (if is-stdlib
      (cfg
        embedded-stdlib-tlci
        (match (tlci.compiler-embedded-stdlib-tlci-catalog-lookup (& identity))
          [(Resolved entry)
            (set! index entry.entry-index)
            (set!
              digest
              (tli-extract-native-catalog-digest entry.catalog-generation))
            (+= flags 1)]
          [(Shell entry)
            (set!
              digest
              (tli-extract-native-catalog-digest entry.catalog-generation))
            (+= flags 2)]
          [_ unit]))
      (let
        [companion-index : i64
          (tli-extract-companion-macro-index companion (& identity))]
        (when
          (>= companion-index 0)
          (set! index companion-index)
          (set! digest companion.tlci-sha256)
          (+= flags 1))))
    (tli.TliMacroHandle
      name
      module-name
      identity
      flags
      result-kind
      (tli-extract-macro-params ctx roots params)
      index
      digest)))

(define (tli-extract-archive-link-symbol
  [package-archive : bool]
  [decl-path : (& str)]
  [raw-module-name : (& str)]
  [spelling : (& str)])
  (:cold) : String
  (let
    [logical : String
      (if (= (string.string-length raw-module-name) 0)
        (if (> (string.string-length decl-path) 0)
          (str_cat.str-cat (string.copy decl-path) "::" (string.copy spelling))
          (string.copy spelling))
        (if (> (string.string-length decl-path) 0)
          (str_cat.str-cat
            (string.copy decl-path)
            "::"
            (string.copy raw-module-name)
            "/"
            (string.copy spelling))
          (symbols.compiler-symbol-module-key
            (string.copy raw-module-name)
            (string.copy spelling))))]
    (hydrate.tli-hydrate-archive-user-symbol
      (&
        (if package-archive
          (tli.tli-package-runtime-name (& logical))
          logical)))))

(define (tli-extract-native-symbol
  [is-stdlib : bool]
  [package-archive : bool]
  [module-name : (& str)]
  [raw-module-name : (& str)]
  [decl-path : (& str)]
  [spelling : (& str)]) : String
  (if is-stdlib
    (symbols.compiler-symbol-module-key
      (string.copy module-name)
      (string.copy spelling))
    (tli-extract-archive-link-symbol
      package-archive
      decl-path
      raw-module-name
      spelling)))

(define (tli-extract-value!
  [out : (&mut TliExtractModule)]
  [ctx : tc.TcContext]
  [roots : (& (TliExtractRoots s m o))]
  [env : tc.TcTypeEnv]
  [names : lower.LowerNameCache]
  [decl : (& ast.AstDecl)]
  [module-name : String]
  [raw-module-name : (& str)]
  [decl-path : (& str)]
  [is-stdlib : bool]
  [package-archive : bool]
  [name : i64]
  [expr : i64]
  [flags : i64])
  (:cold) : unit
  (let
    [spelling : String (tli-extract-name name)]
    [symbol : String
      (tli-extract-native-symbol
        is-stdlib
        package-archive
        (& module-name)
        raw-module-name
        decl-path
        (& spelling))]
    [ty : ast.AstType
      (match (tc.tc-lookup-id
        env
        (symbols.compiler-symbol-module-key-id-by-id
          (tc.tc-context-module-id ctx)
          name))
        [(Ok ty) ty]
        [(Err _)
          (match (tc.tc-top-decl-type-with-env-ref
            ctx
            env
            (ast.ast-decl-unwrapped-ref decl))
            [(Ok ty) ty]
            [(Err message) (io.panic message)])])]
    [const : tli.TliConst (tli.TliConst.None)]
    [runtime-init : bool false]
    (match (lower.lower-global-init
      ctx
      (tli-extract-mode roots.windows)
      (& names)
      (& (tc.tc-context-expr-get ctx expr))
      (tc.tc-type-without-regions (deref (& ty))))
      [(Ok init) (set! const (tli-extract-const (& init) (deref (& ty))))]
      [(Err _) (set! runtime-init (= (bit-and flags 1) 0))])
    (when runtime-init (set! out.flags (bit-or out.flags 1)))
    (values.push-ref!
      (&mut out.values)
      (tli.TliValueDecl
        spelling
        module-name
        symbol
        (tli-extract-type-in ctx roots ty)
        (+
          flags
          (tli-extract-flag runtime-init 4)
          (match (& const)
            [(None) 0]
            [_ 8]))
        false
        (__tl_make-array tli.TliExternLinkInput 0)
        const))))

(defmacro (tli-extract-finish-vector [element-type : Expr] [source : Expr]) : Expr
  `(let
    [v ,source]
    [count v.len]
    [rows (__tl_make-array ,element-type count)]
    [live (__tl_make-array bool count)]
    [index : i64 0]
    (while (< index count)
      (set! (array-ref live index) true)
      (set! index (+ index 1)))
    (set! index 0)
    (while (< index count)
      (set!
        (array-ref rows index)
        (tuple-ref (__tl_array-take! v.slots live index) 1))
      (set! index (+ index 1)))
    rows))

;; The `global-write-sets` row of packed globals `items` (see
;; `tli-extract-global-lists`), named by `symbols`.
(define (tli-extract-copy-writes
  [symbols : (& symbols (__tl_dyn-array String))]
  [items : (& items indices.Vec)])
  (:cold) : (__tl_dyn-array tli.TliGlobalWrite)
  (let
    [count : i64 (indices.len items)]
    [out : (__tl_dyn-array tli.TliGlobalWrite)
      (__tl_make-array tli.TliGlobalWrite count)]
    (for [index (iterator.range 0 count)]
      (let
        [item : i64 (indices.get items index 0)]
        (set!
          (array-ref out index)
          (tli.TliGlobalWrite
            (string.copy (& (array-ref (deref symbols) (/ item 4))))
            (cast (bit-and item 3) : u8)))))
    out))

(define (tli-extract-writes-eq?
  [left : (& left (__tl_dyn-array tli.TliGlobalWrite))]
  [symbols : (& symbols (__tl_dyn-array String))]
  [right : (& right indices.Vec)])
  (:cold) : bool
  (unless (= (array-length (deref left)) (indices.len right)) (return false))
  (for [index (iterator.range 0 (indices.len right))]
    (let
      [a (& (array-ref (deref left) index))]
      [item : i64 (indices.get right index 0)]
      (unless
        (and
          (= (cast a.flags : i64) (bit-and item 3))
          (string.eq (& a.symbol) (& (array-ref (deref symbols) (/ item 4)))))
        (return false))))
  true)

;; Append each packed global of `items` to `out`.
(define (tli-extract-append-globals!
  [out : (&mut indices.Vec)]
  [items : (& items indices.Vec)])
  (:cold) : unit
  (for [k (iterator.range 0 (indices.len items))]
    (indices.push-ref! out (indices.get items k 0))))

;; The record's `global-write-sets` row listing packed globals `items` of
;; `facts`, else -1 when empty. Summaries that write, or read, the same
;; globals share a row; its symbols are copied once.
(define (tli-extract-write-set!
  [out : (&mut TliExtractModule)]
  [facts : (& facts TliExtractEffects)]
  [items : (& items indices.Vec)])
  (:cold) : i64
  (let
    [count : i64 (indices.len items)]
    [key : i64 count]
    [symbols (& facts.global-symbols)]
    (when (= count 0) (return -1))
    (for [index (iterator.range 0 count)]
      (let
        [item : i64 (indices.get items index 0)]
        (set!
          key
          (hash.combine
            (hash.combine
              key
              (hash.string-key (& (array-ref (deref symbols) (/ item 4)))))
            (bit-and item 3)))))
    (let
      [found : i64 (i64_map.get-value-or (& out.write-set-slots) key -1)]
      (when
        (and
          (>= found 0)
          (tli-extract-writes-eq?
            (& (array-ref out.write-sets.slots found))
            symbols
            items))
        (return found))
      (let
        [slot : i64 (write_sets.len (& out.write-sets))]
        (write_sets.push-ref!
          (&mut out.write-sets)
          (tli-extract-copy-writes symbols items))
        (when
          (< found 0)
          (i64_map.insert-ref! (&mut out.write-set-slots) key slot))
        slot))))

;; Generated declarations carry comptime provenance. The handwritten
;; stdlib.comptime surface is also compile-time by module identity.
(define (tli-extract-comptime? [ctx : tc.TcContext] [decl : (& ast.AstDecl)])
  (:cold) : bool
  (or
    (symbols.compiler-symbols-comptime-module-id? (tc.tc-context-module-id ctx))
    (and
      (ast.ast-decl-comptime-only? decl)
      (match (ast.ast-decl-generated-meta-ref decl)
        [(No) true]
        [_ false]))))

(define (tli-extract-spmd-type-ok? [ty : (& tli.TliType)])
  (:cold) : bool
  (match ty
    [(or (Char) (Unit)) true]
    [_ (tli.tli-spmd-lane-type? ty)]))

(define (tli-extract-spmd-sig-ok?
  [params : (& (__tl_dyn-array tli.TliParam))]
  [ret : (& tli.TliType)])
  (:cold) : bool
  (unless (tli-extract-spmd-type-ok? ret) (return false))
  (for [i (iterator.range 0 (array-length params))]
    (unless
      (tli-extract-spmd-type-ok? (& (array-ref params i).ty))
      (return false)))
  true)

(defenum TliSpmdExprExtractResult
  (Ok tli.TliSpmdExpr)
  (Err unit))

(defenum TliSpmdExprListExtractResult
  (Ok (__tl_dyn-array tli.TliSpmdExpr))
  (Err unit))

(define (tli-extract-binop-tag [op : ast.AstBinOp])
  (:cold) : i64
  (match op
    [(Add) 0]
    [(Sub) 1]
    [(Mul) 2]
    [(Div) 3]
    [(Mod) 4]
    [(Eq) 5]
    [(Ne) 6]
    [(Lt) 7]
    [(Le) 8]
    [(Gt) 9]
    [(Ge) 10]
    [(And) 11]
    [(Or) 12]
    [(BitAnd) 13]
    [(BitOr) 14]
    [(BitXor) 15]
    [(Shl) 16]
    [(Shr) 17]))

(define (tli-extract-unop-tag [op : ast.AstUnOp])
  (:cold) : i64
  (match op
    [(Neg) 0]
    [(Not) 1]
    [(BitNot) 2]))

(defstruct TliSpmdExtractCtx
  (module-id i64)
  (budget i64)
  (depth i64))

(define (tli-extract-spmd-child
  [ctx : tc.TcContext]
  [st : (&mut TliSpmdExtractCtx)]
  [locals : sym_i64_env.SymI64Env]
  [expr-id : i64])
  (:cold) : TliSpmdExprExtractResult
  (+= st.depth 1)
  (let
    [res : TliSpmdExprExtractResult
      (tli-extract-spmd-expr-node ctx st locals expr-id)]
    (-= st.depth 1)
    res))

(define (tli-extract-spmd-expr-list
  [ctx : tc.TcContext]
  [st : (&mut TliSpmdExtractCtx)]
  [locals : sym_i64_env.SymI64Env]
  [items : (& ast.AstExprList)])
  (:cold) : TliSpmdExprListExtractResult
  (let
    [out : (__tl_dyn-array tli.TliSpmdExpr)
      (__tl_make-array tli.TliSpmdExpr items.len)]
    (for [i (iterator.range 0 items.len)]
      (set!
        (array-ref out i)
        (try
          (tli-extract-spmd-child
            ctx
            st
            locals
            (ast.ast-expr-list-get items i 0)))))
    (Ok out)))

(define (tli-extract-spmd-name-ok? [ctx : tc.TcContext] [name-id : i64])
  (:cold) : bool
  (let
    [session (tc.tc-context-structural-session ctx)]
    (and
      (intern.intern-renderable-id? name-id)
      (not (tc.tc-hygiene-local-name-id? session name-id))
      (not (tc.tc-hygiene-global-name-id? session name-id)))))

(define (tli-extract-spmd-expr-node
  [ctx : tc.TcContext]
  [st : (&mut TliSpmdExtractCtx)]
  [locals : sym_i64_env.SymI64Env]
  [expr-id : i64])
  (:cold) : TliSpmdExprExtractResult
  (when (or (<= st.budget 0) (> st.depth 48)) (return (Err unit)))
  (-= st.budget 1)
  (match (tc.tc-context-expr-get ctx expr-id)
    [(or (Spanned inner-id _) (MacroExpansion inner-id _ _))
      (+= st.budget 1)
      (tli-extract-spmd-expr-node ctx st locals inner-id)]
    [(Literal lit)
      (Ok
        (tli.TliSpmdExpr.Literal
          (match lit
            [(Int n text-id)
              (tli.TliSpmdLiteral.Int
                n
                (string.copy (& (ast.ast-lit-text text-id))))]
            [(Float text-id)
              (tli.TliSpmdLiteral.Float
                (string.copy (& (ast.ast-lit-text text-id))))]
            [(Bool b) (tli.TliSpmdLiteral.Bool b)]
            [(Char c) (tli.TliSpmdLiteral.Char (cast c : i64))]
            [(String sid) (tli.TliSpmdLiteral.String (tli-extract-name sid))]
            [(Unit) (tli.TliSpmdLiteral.Unit)])))]
    [(Var name-id)
      (unless (tli-extract-spmd-name-ok? ctx name-id) (return (Err unit)))
      (let
        [raw : String (tli-extract-name name-id)]
        [resolved : String
          (if (or
            (sym_i64_env.sym-i64-contains-id (& locals) name-id)
            (symbols.compiler-symbol-root-module-id? st.module-id))
            raw
            (let
              [qual-id : i64
                (symbols.compiler-symbol-module-key-id-by-id
                  st.module-id
                  name-id)]
              [handle : i64
                (symbols.compiler-symbols-lookup-value-id-or
                  (tc.tc-context-symbols (& ctx))
                  qual-id
                  (symbols.compiler-symbols-missing-handle))]
              (if (symbols.compiler-symbols-handle-found? handle)
                (str_cat.str-cat (tli-extract-name st.module-id) "." raw)
                raw)))]
        (Ok (tli.TliSpmdExpr.Var resolved)))]
    [(Unary op inner-id)
      (Ok
        (tli.TliSpmdExpr.Unary
          (tli-extract-unop-tag op)
          (box (try (tli-extract-spmd-child ctx st locals inner-id)))))]
    [(Binary op lhs-id rhs-id)
      (let
        [lhs : tli.TliSpmdExpr
          (try (tli-extract-spmd-child ctx st locals lhs-id))]
        [rhs : tli.TliSpmdExpr
          (try (tli-extract-spmd-child ctx st locals rhs-id))]
        (Ok
          (tli.TliSpmdExpr.Binary
            (tli-extract-binop-tag op)
            (box lhs)
            (box rhs))))]
    [(Call callee-id args)
      (let
        [callee : tli.TliSpmdExpr
          (try (tli-extract-spmd-child ctx st locals callee-id))]
        [out : (__tl_dyn-array tli.TliSpmdExpr)
          (try (tli-extract-spmd-expr-list ctx st locals (& args)))]
        (Ok (tli.TliSpmdExpr.Call (box callee) out)))]
    [(If cond-id then-id else-id)
      (let
        [c : tli.TliSpmdExpr
          (try (tli-extract-spmd-child ctx st locals cond-id))]
        [t : tli.TliSpmdExpr
          (try (tli-extract-spmd-child ctx st locals then-id))]
        [e : tli.TliSpmdExpr
          (try (tli-extract-spmd-child ctx st locals else-id))]
        (Ok (tli.TliSpmdExpr.If (box c) (box t) (box e))))]
    [(Let let-box)
      (match (& (__tl-box-place let-box))
        [(Let bindings body-id)
          (let
            [bcount : i64 (ast.ast-let-binding-list-len bindings)]
            [out-bindings : (__tl_dyn-array tli.TliSpmdLetBinding)
              (__tl_make-array)]
            [cur-locals : sym_i64_env.SymI64Env locals]
            (for [i (iterator.range 0 bcount)]
              (match (ast.ast-let-binding-list-get
                bindings
                i
                (ast.ast-let-binding-fallback))
                [(Binding bname maybe-ty init-id)
                  (unless
                    (tli-extract-spmd-name-ok? ctx bname)
                    (return (Err unit)))
                  (let
                    [init-e : tli.TliSpmdExpr
                      (try (tli-extract-spmd-child ctx st cur-locals init-id))]
                    [has-ty : bool
                      (match (& maybe-ty)
                        [(Some _) true]
                        [(No) false])]
                    [bty : tli.TliType
                      (match maybe-ty
                        [(Some ty) (tli-extract-type ctx ty)]
                        [(No) (tli.TliType.Unit)])]
                    (__tl_array-push!
                      out-bindings
                      (tli.TliSpmdLetBinding
                        (tli-extract-name bname)
                        has-ty
                        bty
                        (box init-e)))
                    (set!
                      cur-locals
                      (sym_i64_env.sym-i64-bind-id cur-locals bname 1)))]))
            (Ok
              (tli.TliSpmdExpr.Let
                out-bindings
                (box (try (tli-extract-spmd-child ctx st cur-locals body-id))))))])]
    [(Begin items)
      (Ok
        (tli.TliSpmdExpr.Begin
          (try (tli-extract-spmd-expr-list ctx st locals (& items)))))]
    [(Ann inner-id ty-id)
      (Ok
        (tli.TliSpmdExpr.Ann
          (box (try (tli-extract-spmd-child ctx st locals inner-id)))
          (tli-extract-child ctx ty-id)))]
    [(Cast inner-id ty-id)
      (Ok
        (tli.TliSpmdExpr.Cast
          (box (try (tli-extract-spmd-child ctx st locals inner-id)))
          (tli-extract-child ctx ty-id)))]
    [(ArrayRef base-id idx-id)
      (let
        [base : tli.TliSpmdExpr
          (try (tli-extract-spmd-child ctx st locals base-id))]
        [idx : tli.TliSpmdExpr
          (try (tli-extract-spmd-child ctx st locals idx-id))]
        (Ok (tli.TliSpmdExpr.ArrayRef (box base) (box idx))))]
    [(StructGet base-id field-id)
      (unless (tli-extract-spmd-name-ok? ctx field-id) (return (Err unit)))
      (Ok
        (tli.TliSpmdExpr.StructGet
          (box (try (tli-extract-spmd-child ctx st locals base-id)))
          (tli-extract-name field-id)))]
    [(Tuple items)
      (Ok
        (tli.TliSpmdExpr.Tuple
          (try (tli-extract-spmd-expr-list ctx st locals (& items)))))]
    [(TupleRef base-id idx)
      (Ok
        (tli.TliSpmdExpr.TupleRef
          (box (try (tli-extract-spmd-child ctx st locals base-id)))
          idx))]
    [_ (Err unit)]))

(define (tli-extract-local-fn!
  [out : (&mut TliExtractModule)]
  [bodies-out : (&mut compact_bodies.Vec)]
  [ctx : tc.TcContext]
  [roots : (& (TliExtractRoots s m o))]
  [env : tc.TcTypeEnv]
  [module-name : String]
  [raw-module-name : (& str)]
  [decl-path : (& str)]
  [is-stdlib : bool]
  [package-archive : bool]
  [index : i64]
  [name : i64]
  [params : (& params ast.AstParamList)]
  [ret : ast.AstType]
  [body-box : i64]
  [meta : (& ast.AstFnMetadata)]
  [facts : (& facts TliExtractEffects)]
  [original : (& ast.AstDecl)]
  [unsafe-decl : bool])
  (:cold) : unit
  ;; Provider code links to its own archive instances. Importers specialize
  ;; the template independently, so the TLI omits callable rows for instances.
  (when
    (and package-archive (spec.spec-specialization-instance-id? name))
    (return unit))
  (let
    [signature : tc.TcElidedSignature
      (match (tc.tc-elide-function-signature
        (tc.tc-context-type-bases ctx)
        params
        ret)
        [(Ok signature) signature]
        [(Err message) (io.panic message)])]
    [spelling : String (tli-extract-name name)]
    [fn-symbol : String
      (tli-extract-native-symbol
        is-stdlib
        package-archive
        (& module-name)
        raw-module-name
        decl-path
        (& spelling))]
    [result : ast.AstType (tc.tc-resolve-type ctx signature.ret)]
    [call-set : i64 (tli-extract-fn-call-set! out ctx roots facts index)]
    [write-set : i64
      (tli-extract-write-set! out facts (& (array-ref facts.globals index)))]
    [spawn-write-set : i64
      (tli-extract-write-set!
        out
        facts
        (& (array-ref facts.spawn-writes index)))]
    [spawn-read-set : i64
      (tli-extract-write-set! out facts (& (array-ref facts.spawn-reads index)))]
    [spawn-call-set : i64
      (tli-extract-spawn-call-set!
        out
        ctx
        roots
        (& (array-ref facts.spawn-calls index)))]
    [summary : tli.TliFnSummary
      (tli-extract-summary
        facts
        index
        call-set
        write-set
        spawn-write-set
        spawn-read-set
        spawn-call-set
        (tli-extract-spawn-call-set!
          out
          ctx
          roots
          (& (array-ref facts.plain-calls index)))
        signature.params.len
        (& result)
        (tli-extract-comptime? ctx original)
        unsafe-decl
        (ast.ast-decl-must-use? original)
        (ast.ast-decl-meta-cold? (ast.ast-decl-meta-ref original)))]
    [meta-kind : i64
      (match meta
        [(No) 0]
        [(or (Export symbol) (CExport symbol))
          (if (lower.lower-c-export-needs-wrapper?
            ctx
            (tli-extract-mode roots.windows)
            (intern.intern-id-value symbol)
            params
            (& ret))
            tli.tli-fn-meta-wrapped-export
            1)]
        [(SpmdCallable _) 2])]
    [export : String
      (match meta
        [(or (Export symbol) (CExport symbol))
          (string.copy (intern.intern-id-str symbol))]
        [_ ""])]
    [tli-params : (__tl_dyn-array tli.TliParam)
      (tli-extract-params ctx roots (& signature.params))]
    [tli-ret : tli.TliType (tli-extract-type-in ctx roots (deref (& result)))]
    (when
      (and
        (not unsafe-decl)
        (= meta-kind 0)
        (= (bit-and summary.effect-flags 3) 0)
        (not (array-ref facts.writes-global index)))
      (set!
        summary.effect-flags
        (bit-or
          summary.effect-flags
          (tc.tc-spmd-scalar-proof-flags ctx env index result))))
    ;; Only the stdlib bundle carries compact bodies; package bundles keep
    ;; `tli-has-compact-ir` clear so loads skip the compact-IR decode.
    (when
      (and
        is-stdlib
        (not unsafe-decl)
        (= (bit-and summary.effect-flags 2) 0)
        (!= (bit-and summary.effect-flags 4) 0)
        (= (bit-and summary.effect-flags 8) 0)
        (tli-extract-spmd-sig-ok? (& tli-params) (& tli-ret)))
      (let
        [locals : sym_i64_env.SymI64Env (sym_i64_env.sym-i64-empty)]
        (for [pi (iterator.range 0 signature.params.len)]
          (match (ast.ast-param-list-get
            (& signature.params)
            pi
            (ast.ast-param-fallback))
            [(Param pname _ _)
              (set! locals (sym_i64_env.sym-i64-bind-id locals pname 1))]))
        (let
          [spmd-st : TliSpmdExtractCtx
            (TliSpmdExtractCtx (tc.tc-context-module-id ctx) 48 1)]
          (match (tli-extract-spmd-expr-node ctx (&mut spmd-st) locals body-box)
            [(Ok spmd-expr)
              (set!
                summary.effect-flags
                (bit-or summary.effect-flags tli.tli-fn-spmd-inlineable))
              (compact_bodies.push-ref!
                bodies-out
                (tli.TliCompactBodyEntry
                  (string.copy (& module-name))
                  (string.copy (& spelling))
                  (string.copy (& fn-symbol))
                  (tli.TliCompactBody
                    tli.tli-compact-body-has-spmd-expr
                    (tli.tli-compact-ir-body-empty)
                    spmd-expr)))]
            [(Err _) unit]))))
    (functions.push-ref!
      (&mut out.functions)
      (tli.TliFnDecl
        spelling
        module-name
        fn-symbol
        0
        meta-kind
        export
        false
        0
        (__tl_make-array tli.TliExternLinkInput 0)
        tli-params
        tli-ret
        summary))))

(define (tli-extract-extern!
  [out : (&mut TliExtractModule)]
  [ctx : tc.TcContext]
  [roots : (& (TliExtractRoots s m o))]
  [module-name : String]
  [index : i64]
  [name : i64]
  [kind : ast.AstExternKind]
  [meta : (& meta ast.AstExternMetadata)]
  [ty : ast.AstType]
  [facts : (& facts TliExtractEffects)]
  [original : (& ast.AstDecl)]
  [unsafe-decl : bool])
  (:cold) : unit
  (let
    [spelling : String (tli-extract-name name)]
    [comptime-only : bool (tli-extract-comptime? ctx original)]
    (match meta
      [(Metadata abi symbol links flags _)
        (let
          [link : String (string.copy (intern.intern-id-str symbol))]
          (when (> links.len 0) (set! out.flags (bit-or out.flags 8)))
          (match kind
            [(Function)
              (match (tc.tc-resolve-type ctx ty)
                [(Func params ret)
                  (let
                    [result : ast.AstType (tc.tc-context-type-get ctx ret)]
                    [abi-tag : i64
                      (match (& abi)
                        [(TypeLisp) 0]
                        [(C) 1]
                        [(CVarargsOpen) 2]
                        [(CVarargsTyped _) 3])]
                    [call-set : i64
                      (tli-extract-fn-call-set! out ctx roots facts index)]
                    [write-set : i64
                      (tli-extract-write-set!
                        out
                        facts
                        (& (array-ref facts.globals index)))]
                    [spawn-write-set : i64
                      (tli-extract-write-set!
                        out
                        facts
                        (& (array-ref facts.spawn-writes index)))]
                    [spawn-read-set : i64
                      (tli-extract-write-set!
                        out
                        facts
                        (& (array-ref facts.spawn-reads index)))]
                    [spawn-call-set : i64
                      (tli-extract-spawn-call-set!
                        out
                        ctx
                        roots
                        (& (array-ref facts.spawn-calls index)))]
                    [plain-call-set : i64
                      (tli-extract-spawn-call-set!
                        out
                        ctx
                        roots
                        (& (array-ref facts.plain-calls index)))]
                    (functions.push-ref!
                      (&mut out.functions)
                      (tli.TliFnDecl
                        spelling
                        module-name
                        link
                        abi-tag
                        0
                        ""
                        true
                        flags
                        (tli-extract-link-inputs links)
                        (tli-extract-extern-params
                          ctx
                          roots
                          (& (tc.tc-context-type-list ctx params))
                          abi)
                        (tli-extract-type-in ctx roots (deref (& result)))
                        (tli-extract-summary
                          facts
                          index
                          call-set
                          write-set
                          spawn-write-set
                          spawn-read-set
                          spawn-call-set
                          plain-call-set
                          0
                          (& result)
                          comptime-only
                          unsafe-decl
                          (ast.ast-decl-must-use? original)
                          (ast.ast-decl-meta-cold?
                            (ast.ast-decl-meta-ref original))))))]
                [_ (io.panic "TLI expected an extern function signature")])]
            [(Value)
              (values.push-ref!
                (&mut out.values)
                (tli.TliValueDecl
                  spelling
                  module-name
                  link
                  (tli-extract-type-in ctx roots ty)
                  (+
                    (tli-extract-flag comptime-only 1)
                    (tli-extract-flag unsafe-decl 2))
                  true
                  (tli-extract-link-inputs links)
                  (tli.TliConst.None)))]))])))

(define (tli-extract-decl!
  [out : (&mut TliExtractModule)]
  [bodies-out : (&mut compact_bodies.Vec)]
  [ctx : tc.TcContext]
  [roots : (& (TliExtractRoots s m o))]
  [env : tc.TcTypeEnv]
  [companion : (& TliPackageCompanionBinding)]
  [module-name : String]
  [raw-module-name : (& str)]
  [decl-path : (& str)]
  [is-stdlib : bool]
  [package-archive : bool]
  [index : i64]
  [unsafe-decl : bool]
  [decl : (& ast.AstDecl)]
  [lower-state : lower.CompilerLowerState]
  [facts : (& facts TliExtractEffects)])
  (:cold) : unit
  (let
    [first-type : i64 out.types.len]
    [comptime-only : bool (tli-extract-comptime? ctx decl)]
    [type-flags : i64
      (+
        (ast.ast-decl-aggregate-markers decl)
        (tli-extract-flag comptime-only 4)
        (tli-extract-flag unsafe-decl 8))]
    (when (!= (bit-and type-flags 2) 0) (set! out.flags (bit-or out.flags 4)))
    ;; The source effect scan skips only uninstantiated templates.
    (unless
      (and
        (ast.ast-decl-comptime-only? decl)
        (match (ast.ast-decl-generated-meta-ref decl)
          [(No) true]
          [_ false]))
      (match (ast.ast-decl-unwrapped-ref decl)
        [(or (DefFn _ _ _ _ body _) (Def _ _ _ body))
          ;; Few bodies hold a lambda: find them without keeping the walk.
          (when
            (with-scratch
              ;; unsafe: interned names live in the persistent intern arena, not this scratch arena.
              (unsafe
                (tli-extract-lambda-rows!
                  out
                  ctx
                  roots
                  facts
                  (& module-name)
                  raw-module-name
                  decl-path
                  is-stdlib
                  package-archive
                  body
                  false)))
            (begin
              (tli-extract-lambda-rows!
                out
                ctx
                roots
                facts
                (& module-name)
                raw-module-name
                decl-path
                is-stdlib
                package-archive
                body
                true)
              unit))]
        [_ unit]))
    (match (ast.ast-decl-unwrapped-ref decl)
      [(Def _ name _ expr)
        (tli-extract-value!
          out
          ctx
          roots
          env
          (lower.lower-name-cache-overlay
            lower-state
            lower.LowerNameEnv.Nil
            (tc.tc-context-module-id ctx))
          decl
          module-name
          raw-module-name
          decl-path
          is-stdlib
          package-archive
          name
          expr
          (+
            (tli-extract-flag comptime-only 1)
            (tli-extract-flag unsafe-decl 2)))]
      [(DefFn _ name params ret body-box meta)
        (tli-extract-local-fn!
          out
          bodies-out
          ctx
          roots
          env
          module-name
          raw-module-name
          decl-path
          is-stdlib
          package-archive
          index
          name
          params
          ret
          body-box
          meta
          facts
          decl
          unsafe-decl)]
      [(Extern _ name kind meta ty)
        (tli-extract-extern!
          out
          ctx
          roots
          module-name
          index
          name
          kind
          meta
          ty
          facts
          decl
          unsafe-decl)]
      [(DefStruct _ name repr cleanup fields)
        (tli-extract-struct!
          (&mut out.types)
          ctx
          roots
          module-name
          name
          type-flags
          (& (ast.ast-lifetime-list-new))
          repr
          cleanup
          fields)]
      [(DefStructLifetimes _ name lives repr cleanup fields)
        (tli-extract-struct!
          (&mut out.types)
          ctx
          roots
          module-name
          name
          type-flags
          lives
          repr
          cleanup
          fields)]
      [(DefEnum _ name cleanup variants)
        (tli-extract-enum!
          (&mut out.types)
          ctx
          roots
          module-name
          name
          type-flags
          (& (ast.ast-lifetime-list-new))
          cleanup
          variants)]
      [(DefEnumLifetimes _ name lives cleanup variants)
        (tli-extract-enum!
          (&mut out.types)
          ctx
          roots
          module-name
          name
          type-flags
          lives
          cleanup
          variants)]
      [(DefMacro _ name params ret body-box)
        (set! out.flags (bit-or out.flags 2))
        (macros.push-ref!
          (&mut out.macros)
          (tli-extract-macro
            ctx
            roots
            companion
            is-stdlib
            module-name
            (tli-extract-name name)
            params
            ret
            body-box))]
      [(DefDispatch _ name variants)
        (let
          [spelling : String (tli-extract-name name)]
          [symbol : String
            (tli-extract-native-symbol
              is-stdlib
              package-archive
              (& module-name)
              raw-module-name
              decl-path
              (& spelling))]
          [variant-indices : (__tl_dyn-array i64)
            (tc.tc-dispatch-variant-decl-indices ctx variants)]
          [sig-ast : ast.AstType
            (match (tc.tc-dispatch-decl-type ctx name variants)
              [(Ok ty) ty]
              [(Err message) (io.panic message)])]
          [summary : tli.TliFnSummary
            (tli-extract-dispatch-summary
              out
              ctx
              roots
              facts
              index
              (& variant-indices)
              (& sig-ast)
              unsafe-decl
              (ast.ast-decl-must-use? decl))]
          [sig-tli : tli.TliType (tli-extract-type-in ctx roots sig-ast)]
          (dispatches.push-ref!
            (&mut out.dispatches)
            (tli.TliDispatchDecl
              spelling
              module-name
              symbol
              (tli-extract-flag unsafe-decl 1)
              sig-tli
              summary)))]
      [_ unit])
    ;; Only the package producer knows the path and raw module used for its archive.
    ;; A moduleless declaration still has a qualified public interface name.
    (when
      (and package-archive (> out.types.len first-type))
      (match (& (array-ref out.types.slots first-type).cleanup)
        [(Fn name)
          (set!
            (array-ref out.types.slots first-type).cleanup-link-symbol
            (tli-extract-archive-link-symbol
              package-archive
              decl-path
              raw-module-name
              (& (hydrate.tli-hydrate-symbol-leaf name))))]
        [_ unit]))))

(define (tli-extract-find-module
  [sources : (& sources (__tl_dyn-array TliSource))]
  [name : (& str)])
  (:cold) : i64
  (for [index (iterator.range 0 (array-length sources))]
    (when
      (string.eq name (& (array-ref sources index).module-name))
      (return index)))
  -1)

(define (tli-extract-push-import!
  [out : (&mut out imports.Vec)]
  [name : String]
  [tag : i64]
  [alias : String]
  [item : String])
  (:cold) : unit
  (for [index (iterator.range 0 out.len)]
    (let
      [row (& (array-ref out.slots index))]
      (when
        (and
          (= row.kind tag)
          (string.eq (& row.module-name) (& name))
          (string.eq (& row.alias) (& alias))
          (string.eq (& row.item) (& item)))
        (return unit))))
  (imports.push-ref! out (tli.TliImport name tag alias item (make-array u8 32))))

(define (tli-extract-import-alias
  [decls : (& decls ast.AstDeclList)]
  [initial-owner : i64]
  [owner : i64]
  [qualifier : (& str)])
  (:cold) : String
  (let
    [current : i64 initial-owner]
    (for [index (iterator.range 0 (ast.ast-decl-list-len decls))]
      (match (ast.ast-decl-list-ref-borrowed decls index)
        [(Module name) (set! current name)]
        [(Import _ (Spec kind path expected (Some alias) _))
          (when
            (and
              (= current owner)
              (string.eq qualifier (tli-extract-name alias)))
            (match kind
              [(or (Module) (ModuleAll) (ModuleItem _))
                (return
                  (match expected
                    [(Some id) (tli-extract-name id)]
                    [(No) (string.copy path)]))]
              [(Macro _)
                ;; A generated-module alias `(import (mk) as gm)` has no target
                ;; module before expansion; its resolved `Module` import is
                ;; recorded from the expanded declarations.
                (return "")]
              [_ unit]))]
        [_ unit]))
    (string.copy qualifier)))

(define (tli-extract-macro-import-name
  [decls : (& ast.AstDeclList)]
  [initial-owner : i64]
  [owner : i64]
  [expr-bases : i64]
  [call : i64])
  (:cold) : String
  (match (ast.ast-expr-segment-bases-get-unspanned expr-bases call)
    [(Call callee _)
      (let
        [id : i64
          (tc.tc-expr-var-name-id
            expr-bases
            (& (ast.ast-expr-segment-bases-get expr-bases callee)))]
        (if (< id 0)
          ""
          (let
            [name : String (tli-extract-name id)]
            [dot : i64 (tc.macro-call-callee-last-dot (& name))]
            (if (< dot 0)
              ""
              (tli-extract-import-alias
                decls
                initial-owner
                owner
                (& (string.substring (& name) 0 dot)))))))]
    [_ ""]))

;; Import aliases belong to the current Module marker. Path owners describe
;; source-file provenance, which can differ from the logical importer.
(define (tli-extract-imports!
  [records : (&mut (__tl_dyn-array TliExtractModule))]
  [sources : (& sources (__tl_dyn-array TliSource))]
  [decls : (& decls ast.AstDeclList)]
  [paths : (& ast.AstDeclPathList)]
  [has-paths : bool]
  [initial-owner : i64]
  [expr-bases : i64])
  (:cold) : unit
  (let
    [current : i64 initial-owner]
    (for [index (iterator.range 0 (ast.ast-decl-list-len decls))]
      (match (ast.ast-decl-list-get decls index (ast.ast-decl-fallback))
        [(Module owner) (set! current owner)]
        [(ModuleBody owner body)
          (tli-extract-imports!
            records
            sources
            (& (__tl-box-place body))
            paths
            false
            owner
            expr-bases)]
        [(Import _ spec)
          (let
            [mod-name : String (tli-extract-module-name current)]
            [slot : i64
              (if (> (string.string-length (& mod-name)) 0)
                (tli-extract-find-module sources (& mod-name))
                (if has-paths
                  (let
                    [decl-path : String
                      (ast.ast-decl-path-list-get paths index "")]
                    (tli-extract-source-for-path sources (& decl-path)))
                  -1))]
            (when
              (>= slot 0)
              (match spec
                [(Spec kind path expected alias _)
                  (let
                    [tag : i64
                      (match (& kind)
                        [(Module) 0]
                        [(ModuleAll) 1]
                        [(ModuleItem _) 2]
                        [(Macro _) 3]
                        [(MacroDecls _) 4])]
                    [item-name : String
                      (match (& kind)
                        [(ModuleItem id) (tli-extract-name id)]
                        [_ ""])]
                    [name : String
                      (match kind
                        [(or (Macro info) (MacroDecls info))
                          (tli-extract-macro-import-name
                            decls
                            initial-owner
                            current
                            expr-bases
                            (deref info).call)]
                        [_
                          (match expected
                            [(Some id) (tli-extract-name id)]
                            [(No) (string.copy path)])])]
                    (when
                      (> (string.string-length (& name)) 0)
                      (tli-extract-push-import!
                        (&mut (array-ref records slot).imports)
                        name
                        tag
                        (match alias
                          [(Some id) (tli-extract-name id)]
                          [(No) ""])
                        item-name)))])))]
        [_ unit]))))

;; Give each record what the Module macros of this program generated into its
;; module.
(define (tli-extract-generated!
  [records : (&mut records (__tl_dyn-array TliExtractModule))]
  [ctx : tc.TcContext]
  [sources : (& (__tl_dyn-array TliSource))])
  (:cold) : unit
  (let
    [state : tc.TcMacroState (tc.tc-context-macro-state ctx)]
    [memo (tc.tc-macro-generated-decls-state-ref (& state))]
    (for [i (iterator.range 0 memo.rows.len)]
      (let
        [row : tc.TcMacroGeneratedRow (array-ref memo.rows.slots i)]
        (when
          (< row.generation 0)
          (let
            [module : String (tli-extract-module-name row.owner)]
            [slot : i64 (tli-extract-find-module sources (& module))]
            (when
              (>= slot 0)
              (generated_rows.push-ref!
                (&mut (array-ref (deref records) slot).generated)
                (tli.TliGeneratedRow
                  module
                  (tli-extract-name row.name)
                  row.digest)))))))))

;; Give each record its `borrowed-calls`: the borrows of its globals, and of
;; those of no record, held across calls reaching a function value. They are
;; the check's queries, which found no conflict in the library (#12551).
(define (tli-extract-borrowed!
  [records : (&mut records (__tl_dyn-array TliExtractModule))]
  [ctx : tc.TcContext]
  [roots : (& (TliExtractRoots s m o))]
  [facts : (& facts TliExtractEffects)])
  (:cold) : unit
  (let
    [state
      (unsafe
        (ptr-read (tc.tc-global-call-effects-ensure! ctx)))]
    [count state.count]
    [head state.pending]
    (when (= head 0) (return unit))
    (while (!= head 0)
      (let
        [query (tc.tc-state-cell-read head tc.TcGlobalBorrowQuery)]
        [item : i64 (* 4 query.global)]
        [reached (indices.new)]
        [write (indices.new)]
        [read (indices.new)]
        (indices.push-ref! (&mut write) (+ item 1))
        (indices.push-ref! (&mut read) (+ item tli.tli-global-read-only))
        (tli-extract-append-globals!
          (&mut reached)
          (& (array-ref facts.plain-calls query.callee)))
        (when
          (>= query.callee count)
          (indices.push-ref!
            (&mut reached)
            (i64_map.get-value-or (& facts.plain-types) query.callee -1)))
        (when
          (> reached.len 0)
          (let
            [owner
              (tli-extract-find-module
                roots.sources
                (&
                  (tli-extract-module-at
                    ctx
                    roots.sources
                    roots.root-origins
                    (/ item 4))))]
            (for [slot (iterator.range 0 (array-length (deref records)))]
              (when
                (or (< owner 0) (= owner slot))
                (let
                  [out (&mut (array-ref (deref records) slot))]
                  [row (tli-extract-write-set! out facts (& write))]
                  [set (tli-extract-spawn-call-set! out ctx roots (& reached))]
                  (indices.push-ref! (&mut out.borrowed-calls) row)
                  (indices.push-ref! (&mut out.borrowed-calls) set)
                  (when
                    query.exclusive?
                    (set! row (tli-extract-write-set! out facts (& read)))
                    (indices.push-ref! (&mut out.borrowed-calls) row)
                    (indices.push-ref! (&mut out.borrowed-calls) set)))))))
        (set! head query.next)))))

;; Give each record its `foreign-callbacks`. A module of the same bundle counts
;; as another one: `tli-extract-prune-attached-generated-modules!` may drop its
;; record, and with it the flags of its own rows.
(define (tli-extract-foreign-callbacks!
  [records : (&mut records (__tl_dyn-array TliExtractModule))]
  [ctx : tc.TcContext]
  [roots : (& (TliExtractRoots s m o))]
  [facts : (& facts TliExtractEffects)])
  (:cold) : unit
  (let
    [count : i64
      (symbols.compiler-symbols-decl-count (tc.tc-context-symbols (& ctx)))]
    [arena-refs
      (unsafe
        (deref (tc.tc-global-call-effects-ensure! ctx)).arena-callback-refs)]
    [spawn-refs (& (array-ref facts.spawn 0).callback-refs)]
    ;; (owner's record, function) -> the row's bits.
    [rows : i64_map.Map (i64_map.with-capacity 8)]
    (for [i (iterator.range 0 (+ arena-refs.len spawn-refs.len))]
      (let
        [arena? : bool (< i arena-refs.len)]
        [ref : i64
          (if arena?
            (array-ref arena-refs.slots i)
            (array-ref spawn-refs.slots (- i arena-refs.len)))]
        [target : i64 (% ref count)]
        [owner : String
          (tli-extract-module-at
            ctx
            roots.sources
            roots.root-origins
            (/ ref count))]
        [slot : i64 (tli-extract-find-module roots.sources (& owner))]
        (when
          (and
            (>= slot 0)
            (not
              (string.eq
                (& owner)
                (&
                  (tli-extract-module-at
                    ctx
                    roots.sources
                    roots.root-origins
                    target)))))
          (let
            [key : i64 (+ (* slot count) target)]
            (i64_map.insert-ref!
              (&mut rows)
              key
              (bit-or
                (i64_map.get-value-or (& rows) key 0)
                (if arena?
                  1
                  2)))))))
    (for [at (iterator.range 0 (i64_map.iter-end (& rows)))]
      (match (i64_map.entry-at (& rows) at)
        [(EntrySome key bits)
          (callback_rows.push-ref!
            (&mut (array-ref (deref records) (/ key count)).foreign-callbacks)
            (tli.TliGlobalWrite
              (tli-extract-symbol-at
                ctx
                roots.sources
                roots.root-origins
                (% key count))
              (cast bits : u8)))]
        [_ unit]))))

(define (tli-extract-finish-module
  [source : (& TliSource)]
  [path : String]
  [cfg-digest : (& (Array u8 32))]
  [package-name : (& str)]
  [assumed : (__tl_dyn-array i64)]
  [record : TliExtractModule])
  (:cold) : tli.TliModuleRecord
  (match record
    [(TliExtractModule
        flags
        imps
        tys
        fns
        vals
        macs
        disps
        calls
        sets
        _
        _
        _
        wsets
        _
        _
        borrowed
        _
        generated
        foreign-callbacks)
      (let
        [inits : (__tl_dyn-array String)
          (__tl_make-array String (bit-and flags 1))]
        (when
          (> (array-length inits) 0)
          (set!
            (array-ref inits 0)
            (tli.tli-module-init-symbol package-name (& source.module-name))))
        (tli.TliModuleRecord
          (string.copy (& source.module-name))
          path
          source.digest
          (deref cfg-digest)
          flags
          (tli-extract-finish-vector tli.TliImport imps)
          inits
          (tli-extract-finish-vector tli.TliTypeDecl tys)
          (tli-extract-finish-vector tli.TliFnDecl fns)
          (tli.tli-fn-rows-empty)
          (tli-extract-finish-vector tli.TliValueDecl vals)
          (tli-extract-finish-vector tli.TliMacroHandle macs)
          (tli-extract-finish-vector tli.TliDispatchDecl disps)
          (tli-extract-finish-vector tli.TliType calls)
          (tli-extract-finish-vector (__tl_dyn-array i64) sets)
          assumed
          (tli-extract-finish-vector i64 borrowed)
          (tli-extract-finish-vector (__tl_dyn-array tli.TliGlobalWrite) wsets)
          (tli-extract-finish-vector tli.TliGeneratedRow generated)
          (tli-extract-finish-vector tli.TliGlobalWrite foreign-callbacks)
          (tli.tli-template-payload-empty)))]))

(define (tli-extract-empty-module [path : (& str)] [from-source : bool])
  (:cold) : TliExtractModule
  (TliExtractModule
    (tli-extract-flag
      (or
        (string.eq path "stdlib/runtime.tl")
        (string.eq path "stdlib/core_macros.tl"))
      16)
    (imports.new)
    (types.new)
    (functions.new)
    (values.new)
    (macros.new)
    (dispatches.new)
    (call_types.new)
    (call_sets.new)
    (i64_map.with-capacity 0)
    (i64_map.with-capacity 0)
    (i64_map.with-capacity 0)
    (write_sets.new)
    (i64_map.with-capacity 0)
    (indices.new)
    (indices.new)
    from-source
    (generated_rows.new)
    (callback_rows.new)))

(define (tli-extract-open-modules-for-program
  [program : (& ast.AstProgram)]
  [paths : (& ast.AstDeclPathList)]
  [pools : (& ast.AstNodePoolContext)]
  [sources : (& sources (__tl_dyn-array TliSource))])
  (:cold) : (__tl_dyn-array TliExtractModule)
  (let
    [count : i64 (array-length sources)]
    [records : (__tl_dyn-array TliExtractModule)
      (__tl_make-array TliExtractModule count)]
    (for [slot (iterator.range 0 count)]
      (let
        [path (& (array-ref sources slot).path)]
        (set! (array-ref records slot) (tli-extract-empty-module path true))))
    (match program
      [(Program decls)
        (tli-extract-imports!
          (&mut records)
          sources
          (& (deref decls))
          paths
          true
          (symbols.compiler-symbol-root-module-id)
          (ast.ast-node-pool-context-expr-segment-bases pools))])
    records))

(define (tli-extract-open-modules
  [request : (& request api.TypecheckRequest)]
  [sources : (& sources (__tl_dyn-array TliSource))])
  (:cold) : (__tl_dyn-array TliExtractModule)
  (tli-extract-open-modules-for-program
    (& request.program)
    (& request.paths)
    (& request.pools)
    sources))

(defenum ResultTliPin
  (Ok)
  (Err String))

;; Hash each dependency SCC before its importers using the same pool and record
;; encoding as the final bundle. Intra-SCC edges (including self-loops) carry
;; an all-zero interface digest so mutual imports terminate deterministically;
;; cross-SCC edges remain pinned to the target module's finalized SHA-256.
;; Acyclic bundles have singleton SCCs with no self-loops and remain
;; byte-identical to a strict postorder pin.
(define (tli-extract-pin-imports! [bundle : (&mut bundle tli.TliBundle)])
  (:cold) : ResultTliPin
  (let
    [count : i64 (array-length bundle.modules)]
    [pool (codec.tli-collect-pool bundle)]
    [encoded-ir : codec.TliEncodedCompactIr
      (codec.tli-encode-compact-ir-section (& pool) bundle)]
    [ctx : codec.TliWriteContext
      (codec.tli-write-context-new pool encoded-ir.metas)]
    [name-to-slot : str_map.Map (str_map.with-capacity (+ (* count 2) 4))]
    [disc : (__tl_dyn-array i64) (__tl_make-array i64 count)]
    [low : (__tl_dyn-array i64) (__tl_make-array i64 count)]
    [scc-id : (__tl_dyn-array i64) (__tl_make-array i64 count)]
    [on-stack : (__tl_dyn-array bool) (__tl_make-array bool count)]
    [tarjan-stack : indices.Vec (indices.new)]
    [call-node : (__tl_dyn-array i64) (__tl_make-array i64 count)]
    [call-edge : (__tl_dyn-array i64) (__tl_make-array i64 count)]
    [digests : (__tl_dyn-array sha.Sha256Digest)
      (__tl_make-array sha.Sha256Digest count)]
    [next-disc : i64 0]
    [next-scc : i64 0]
    (for [slot (iterator.range 0 count)]
      (set! (array-ref disc slot) -1)
      (set! (array-ref scc-id slot) -1)
      (set! (array-ref on-stack slot) false)
      (str_map.insert-ref!
        (&mut name-to-slot)
        (string.copy (& (array-ref bundle.modules slot).name))
        slot))
    (for [start (iterator.range 0 count)]
      (when
        (< (array-ref disc start) 0)
        (let
          [depth : i64 1]
          (set! (array-ref disc start) next-disc)
          (set! (array-ref low start) next-disc)
          (+= next-disc 1)
          (set! (array-ref on-stack start) true)
          (indices.push-ref! (&mut tarjan-stack) start)
          (set! (array-ref call-node 0) start)
          (set! (array-ref call-edge 0) 0)
          (while (> depth 0)
            (let
              [top : i64 (- depth 1)]
              [u : i64 (array-ref call-node top)]
              [ei : i64 (array-ref call-edge top)]
              [imp-count : i64
                (array-length (array-ref bundle.modules u).imports)]
              (if (< ei imp-count)
                (let
                  [target : i64
                    (str_map.get-value-or
                      (& name-to-slot)
                      (string.copy
                        (&
                          (array-ref (array-ref bundle.modules u).imports ei).module-name))
                      -1)]
                  (set! (array-ref call-edge top) (+ ei 1))
                  (when
                    (>= target 0)
                    (if (< (array-ref disc target) 0)
                      (begin
                        (set! (array-ref disc target) next-disc)
                        (set! (array-ref low target) next-disc)
                        (+= next-disc 1)
                        (set! (array-ref on-stack target) true)
                        (indices.push-ref! (&mut tarjan-stack) target)
                        (set! (array-ref call-node depth) target)
                        (set! (array-ref call-edge depth) 0)
                        (+= depth 1))
                      (when
                        (and
                          (array-ref on-stack target)
                          (< (array-ref disc target) (array-ref low u)))
                        (set! (array-ref low u) (array-ref disc target))))))
                (begin
                  (-= depth 1)
                  (when
                    (and
                      (> depth 0)
                      (<
                        (array-ref low u)
                        (array-ref low (array-ref call-node (- depth 1)))))
                    (set!
                      (array-ref low (array-ref call-node (- depth 1)))
                      (array-ref low u)))
                  (when
                    (= (array-ref low u) (array-ref disc u))
                    (let
                      [scc : i64 next-scc]
                      [scc-members : indices.Vec (indices.new)]
                      [done : bool false]
                      (+= next-scc 1)
                      (while (not done)
                        (let
                          [w : i64
                            (array-ref
                              tarjan-stack.slots
                              (- tarjan-stack.len 1))]
                          (-= tarjan-stack.len 1)
                          (set! (array-ref on-stack w) false)
                          (set! (array-ref scc-id w) scc)
                          (indices.push-ref! (&mut scc-members) w)
                          (when (= w u) (set! done true))))
                      (for [mi (iterator.range 0 scc-members.len)]
                        (let
                          [w : i64 (array-ref scc-members.slots mi)]
                          [w-imps : i64
                            (array-length (array-ref bundle.modules w).imports)]
                          (for [idx (iterator.range 0 w-imps)]
                            (let
                              [target : i64
                                (str_map.get-value-or
                                  (& name-to-slot)
                                  (string.copy
                                    (&
                                      (array-ref
                                        (array-ref bundle.modules w).imports
                                        idx).module-name))
                                  -1)]
                              (when
                                (>= target 0)
                                (set!
                                  (array-ref
                                    (array-ref bundle.modules w).imports
                                    idx).interface-sha256
                                  (if (= (array-ref scc-id target) scc)
                                    (make-array u8 32)
                                    (sha.digest-bytes
                                      (& (array-ref digests target))))))))))
                      (for [mi (iterator.range 0 scc-members.len)]
                        (let
                          [w : i64 (array-ref scc-members.slots mi)]
                          (set! ctx.out.len 0)
                          (codec.tli-write-module!
                            (&mut ctx)
                            (& (array-ref bundle.modules w)))
                          (set!
                            (array-ref digests w)
                            (sha.Sha256Digest
                              (codec.tli-module-digest
                                (& ctx.out.slots)
                                0
                                ctx.out.len))))))))))))))
    (Ok)))

;; The positional symbol table unwraps Unsafe declarations. Walk the
;; checked program in the same index order to retain the outer wrapper.
(define (tli-extract-unsafe-decls!
  [flags : (&mut flags (__tl_dyn-array bool))]
  [decls : (& decls ast.AstDeclList)]
  [start : i64])
  (:cold) : i64
  (let
    [next : i64 start]
    (for [index (iterator.range 0 (ast.ast-decl-list-len decls))]
      (let
        [decl : ast.AstDecl
          (ast.ast-decl-list-get decls index (ast.ast-decl-fallback))]
        (cond
          [(symbols.compiler-symbol-decl-counts-for-index? (& decl))
            (set!
              (array-ref flags next)
              (match (& decl)
                [(Unsafe _) true]
                [_ false]))
            (+= next 1)]
          [else
            (match decl
              [(ModuleBody _ body)
                (set!
                  next
                  (tli-extract-unsafe-decls!
                    flags
                    (& (__tl-box-place body))
                    next))]
              [_ unit])])))
    next))

(define (tli-extract-source-for-path
  [sources : (& sources (__tl_dyn-array TliSource))]
  [path : (& str)])
  (:cold) : i64
  (for [index (iterator.range 0 (array-length sources))]
    (when (string.eq path (& (array-ref sources index).path)) (return index)))
  -1)

;; The first declaration index each non-root module owns. A stdlib bundle
;; records this declaration's path as the module's one source path.
(define (tli-extract-owner-first-indices [table : (& symbols.CompilerSymbols)])
  (:cold) : i64_map.Map
  (let
    [out : i64_map.Map (i64_map.with-capacity 16)]
    (for [index (iterator.range 0 (symbols.compiler-symbols-decl-count table))]
      (let
        [id : i64
          (symbols.compiler-symbols-owner-module-id-at-index-or
            table
            index
            (symbols.compiler-symbol-root-module-id))]
        (unless
          (or
            (symbols.compiler-symbol-root-module-id? id)
            (i64_map.contains? (& out) id))
          (i64_map.insert-ref! (&mut out) id index))))
    out))

;; A program hydrates every function of a stdlib module under the module's one
;; source path (`tli-hydrate-archive-fn-symbol-with-mode`), but lowering names
;; each declaration after its own path. A generated instance can gain
;; declarations from a later module (`(sort.vec String)` adds `sort!` to
;; `stdlib.vector.generated.String`), so the sysroot lowers with these paths:
;; each declaration of a module carries that module's recorded source path.
(define (tli-extract-stdlib-owner-paths
  [ctx : tc.TcContext]
  [paths : (& ast.AstDeclPathList)])
  (:cold) : ast.AstDeclPathList
  (let
    [table (tc.tc-context-symbols (& ctx))]
    [decls : ast.AstDeclList
      (match (tc.tc-context-program ctx)
        [(Program decls) (deref decls)])]
    [count : i64 (ast.ast-decl-list-len (& decls))]
    [decl-paths : (__tl_dyn-array String)
      (tc.tc-decl-paths-by-index
        (& decls)
        paths
        (symbols.compiler-symbols-decl-count table))]
    [firsts : i64_map.Map (tli-extract-owner-first-indices table)]
    [out : ast.AstDeclPathList (ast.ast-decl-path-list-with-capacity count)]
    [module-id : i64 (symbols.compiler-symbol-root-module-id)]
    (for [index (iterator.range 0 count)]
      (let
        [owner : i64
          (if (symbols.compiler-symbol-root-module-id? module-id)
            (ast.ast-decl-path-list-owner-id paths index module-id)
            module-id)]
        [first : i64 (i64_map.get-value-or (& firsts) owner -1)]
        (ast.ast-decl-path-list-push-with-owner-and-provenance-id
          (&mut out)
          (if (>= first 0)
            (string.copy (& (array-ref decl-paths first)))
            (ast.ast-decl-path-list-get paths index ""))
          (ast.ast-decl-path-list-owner-id paths index -1)
          (ast.ast-decl-path-list-provenance-id paths index -1))
        (match (ast.ast-decl-list-ref-borrowed (& decls) index)
          [(Module next-module) (set! module-id next-module)]
          [_ unit])))
    out))

(define (tli-extract-add-program-sources
  [table : (& symbols.CompilerSymbols)]
  [program : (& ast.AstProgram)]
  [paths : (& ast.AstDeclPathList)]
  [sources : (& sources (__tl_dyn-array TliSource))]
  [include-stdlib? : bool])
  (:cold) : (__tl_dyn-array TliSource)
  (let
    [firsts : i64_map.Map (tli-extract-owner-first-indices table)]
    [out : source_rows.Vec (source_rows.new)]
    [count : i64 (symbols.compiler-symbols-decl-count table)]
    [decl-paths : (__tl_dyn-array String)
      (match program
        [(Program decls) (tc.tc-decl-paths-by-index decls paths count)])]
    (for [index (iterator.range 0 (array-length sources))]
      (let
        [source (& (array-ref sources index))]
        (source_rows.push-ref!
          (&mut out)
          (TliSource
            (string.copy (& source.module-name))
            (string.copy (& source.path))
            source.digest))))
    (for [index (iterator.range 0 count)]
      (let
        [id : i64
          (symbols.compiler-symbols-owner-module-id-at-index-or
            table
            index
            (symbols.compiler-symbol-root-module-id))]
        (when
          (= (i64_map.get-value-or (& firsts) id -1) index)
          (let
            [name : String (tli-extract-module-name id)]
            (when
              (< (tli-extract-find-module sources (& name)) 0)
              (let
                [path : String (string.copy (& (array-ref decl-paths index)))]
                [origin : i64 (tli-extract-source-for-path sources (& path))]
                (cond
                  [(>= origin 0)
                    (source_rows.push-ref!
                      (&mut out)
                      (TliSource name path (array-ref sources origin).digest))]
                  ;; A specialization can be materialized first by stdlib
                  ;; source omitted from a metadata-only bundle. Its owner
                  ;; still needs an interface if other records import it. A
                  ;; package's importers read it from the stdlib (#12609).
                  [include-stdlib?
                    (match (symbols.compiler-symbols-decl-at-index table index)
                      [(Ok decl)
                        (match (ast.ast-decl-generated-meta-ref (& decl))
                          [(Some _ _ _ _)
                            (let
                              [source-path : String
                                (tc.tc-diagnostic-path-for-provenance
                                  (string.copy (& path))
                                  (symbols.compiler-symbols-provenance-id-at-index-or
                                    table
                                    index
                                    -1))]
                              (match (load.compiler-load-canonical-source
                                (& source-path))
                                [(or (CanonicalDisk source)
                                     (CanonicalEmbedded source))
                                  (source_rows.push-ref!
                                    (&mut out)
                                    (TliSource
                                      name
                                      (diag.compiler-diagnostic-shown-path
                                        (& source-path))
                                      (tli-extract-sha256
                                        (byte_buf.str-as-bytes (& source)))))]
                                [(CanonicalUnavailable _) unit]))]
                          [(No) unit])]
                      [(Err _) unit])]
                  [else unit])))))))
    (tli-extract-finish-vector TliSource out)))

(define (tli-extract-add-generated-sources
  [ctx : tc.TcContext]
  [paths : (& ast.AstDeclPathList)]
  [sources : (& (__tl_dyn-array TliSource))]
  [include-stdlib? : bool])
  (:cold) : (__tl_dyn-array TliSource)
  (tli-extract-add-program-sources
    (tc.tc-context-symbols (& ctx))
    (& (tc.tc-context-program ctx))
    paths
    sources
    include-stdlib?))

(define (tli-extract-inherit-generated!
  [modules : (&mut (__tl_dyn-array tli.TliModuleRecord))]
  [live : (& (__tl_dyn-array bool))]
  [to : i64]
  [from : i64])
  (:cold) : unit
  (when
    (and
      (array-ref (deref live) to)
      (not (array-ref (deref live) from))
      (any? [i
        (iterator.range 0 (array-length (array-ref (deref modules) to).imports))]
        (string.eq
          (& (array-ref (array-ref (deref modules) to).imports i).module-name)
          (& (array-ref (deref modules) from).name))))
    (for [i
      (iterator.range
        0
        (array-length (array-ref (deref modules) from).generated))]
      (__tl_array-push!
        (array-ref (deref modules) to).generated
        (tli.tli-clone-generated
          (& (array-ref (array-ref (deref modules) from).generated i)))))))

;; A generated module already provided by an attached bundle (such as the
;; prebuilt stdlib) has that bundle as its single TLI owner. Drop its record
;; from this bundle; its local compiled objects stay in a package archive. What
;; this program generated into it moves to the records that import it: the owner
;; knows nothing of an addition.
(define (tli-extract-prune-attached-generated-modules!
  [bundle : (&mut tli.TliBundle)]
  [load-state : (& load.CompilerLoadSessionState)]
  [pre-count : i64]
  [sources : (& (__tl_dyn-array TliSource))])
  (:cold) : unit
  (let
    [source-count : i64 (array-length (deref sources))]
    (unless (> source-count pre-count) (return unit))
    (let
      [drop : str_map.Map (str_map.with-capacity 8)]
      (for [i (iterator.range pre-count source-count)]
        (when
          (load.compiler-load-session-state-tli-has-module?
            load-state
            (& (array-ref (deref sources) i).module-name))
          (str_map.insert-ref!
            (&mut drop)
            (string.copy (& (array-ref (deref sources) i).module-name))
            1)))
      (let
        [total : i64 (array-length bundle.modules)]
        [live : (__tl_dyn-array bool) (__tl_make-array bool total)]
        [kept : i64 0]
        (for [i (iterator.range 0 total)]
          (let
            [ok : bool
              (not
                (str_map.contains?
                  (& drop)
                  (string.copy (& (array-ref bundle.modules i).name))))]
            (set! (array-ref live i) ok)
            (when ok (+= kept 1))))
        (for [at (iterator.range 0 (* total total))]
          (tli-extract-inherit-generated!
            (&mut bundle.modules)
            (& live)
            (/ at total)
            (% at total)))
        (when
          (< kept total)
          (let
            [out : (__tl_dyn-array tli.TliModuleRecord)
              (__tl_make-array tli.TliModuleRecord kept)]
            [dst : i64 0]
            (for [i (iterator.range 0 total)]
              (when
                (array-ref live i)
                (set!
                  (array-ref out dst)
                  (tuple-ref (__tl_array-take! bundle.modules live i) 1))
                (+= dst 1)))
            (set! bundle.modules out)))))))

(define (tli-extract-extend-records
  [original : (__tl_dyn-array TliExtractModule)]
  [sources : (& sources (__tl_dyn-array TliSource))])
  (:cold) : (__tl_dyn-array TliExtractModule)
  (let
    [count : i64 (array-length original)]
    [records : (__tl_dyn-array TliExtractModule)
      (__tl_make-array TliExtractModule (array-length sources))]
    [live : (__tl_dyn-array bool) (__tl_make-array bool count)]
    (for [index (iterator.range 0 count)]
      (set! (array-ref live index) true))
    (for [index (iterator.range 0 count)]
      (set!
        (array-ref records index)
        (tuple-ref (__tl_array-take! original live index) 1)))
    (for [index (iterator.range count (array-length sources))]
      (set!
        (array-ref records index)
        (tli-extract-empty-module (& (array-ref sources index).path) false)))
    records))

(define (tli-extract-checked-with-companion
  [ctx : tc.TcContext]
  [env : tc.TcTypeEnv]
  [paths : (& ast.AstDeclPathList)]
  [sources : (& sources (__tl_dyn-array TliSource))]
  [records : (__tl_dyn-array TliExtractModule)]
  [cfg-digest : (& (Array u8 32))]
  [bundle-flags : i64]
  [build : String]
  [target : String]
  [package-archive : bool]
  [companion : (& TliPackageCompanionBinding)])
  (:cold) : tli.TliBundle
  ;; Macro-expansion CTFE probes aggregate layouts before generated-instance
  ;; import aliases resolve, and caches what it saw. Recorded layouts must match
  ;; the ones lowering emits, so start from the same clean view lowering uses.
  (tc.tc-agg-caches-reset-for-job! (tc.tc-context-job-state ctx))
  (tc.tc-nominal-owner-cache-reset-for-job! (tc.tc-context-job-state ctx))
  (let
    [is-stdlib : bool (!= (bit-and bundle-flags tli.tli-is-stdlib-bundle) 0)]
    [decls : ast.AstDeclList
      (match (tc.tc-context-program ctx)
        [(Program decls) (deref decls)])]
    [decl-count : i64
      (symbols.compiler-symbols-decl-count (tc.tc-context-symbols (& ctx)))]
    [decl-paths : (__tl_dyn-array String)
      (tc.tc-decl-paths-by-index (& decls) paths decl-count)]
    [root-origins : (__tl_dyn-array i64)
      (tli-extract-root-origins ctx (& decl-paths) sources is-stdlib)]
    [facts : TliExtractEffects
      (tli-extract-effects
        ctx
        env
        sources
        (& root-origins)
        (& companion.template-modules))]
    [count : i64 (array-length sources)]
    [unsafe-decls : (__tl_dyn-array bool) (__tl_make-array bool decl-count)]
    [has-handwritten-decl : (__tl_dyn-array bool) (__tl_make-array bool count)]
    [live : (__tl_dyn-array bool) (__tl_make-array bool count)]
    [paths-out : (__tl_dyn-array String) (__tl_make-array String count)]
    [modules : (__tl_dyn-array tli.TliModuleRecord)
      (__tl_make-array tli.TliModuleRecord count)]
    [root-type-slots : str_map.Map (str_map.with-capacity 16)]
    [extracted-bodies : compact_bodies.Vec (compact_bodies.new)]
    [lower-state : lower.CompilerLowerState (lower.compiler-lower-state-new)]
    [names : lower.LowerNameCache
      (lower.lower-name-cache-from-env
        lower-state
        (lower.lower-name-env-from-decls-with-state
          lower-state
          (& decls)
          paths
          ""
          lower.LowerNameEnv.Nil))]
    (lower.compiler-lower-state-set-active-global-name-cache! lower-state names)
    (for [slot (iterator.range 0 count)]
      (let
        [path (& (array-ref sources slot).path)]
        (set! (array-ref paths-out slot) (string.copy path))
        (set! (array-ref live slot) true)))
    (tli-extract-imports!
      (&mut records)
      sources
      (& decls)
      paths
      true
      (symbols.compiler-symbol-root-module-id)
      (tc.tc-context-expr-segment-bases ctx))
    (when
      (!=
        (tli-extract-unsafe-decls! (&mut unsafe-decls) (& decls) 0)
        decl-count)
      (io.panic "TLI source and symbol declaration indices disagree"))
    (unless
      is-stdlib
      (for [index (iterator.range 0 decl-count)]
        (let
          [raw-owner-id : i64 (tli-extract-owner ctx index)]
          (when
            (symbols.compiler-symbol-root-module-id? raw-owner-id)
            (let
              [decl-path : String
                (string.copy (& (array-ref decl-paths index)))]
              [origin : i64 (tli-extract-source-for-path sources (& decl-path))]
              (when
                (>= origin 0)
                (match (symbols.compiler-symbols-decl-at-index
                  (tc.tc-context-symbols (& ctx))
                  index)
                  [(Ok decl)
                    (match (ast.ast-decl-unwrapped-ref (& decl))
                      [(or (DefStruct _ name _ _ _)
                           (DefStructLifetimes _ name _ _ _ _)
                           (DefEnum _ name _ _) (DefEnumLifetimes _ name _ _ _))
                        (str_map.insert-ref!
                          (&mut root-type-slots)
                          (tli-extract-name name)
                          origin)]
                      [_ unit])]
                  [(Err _) unit])))))))
    (for [index (iterator.range 0 decl-count)]
      (let
        [module-id : i64 (tli-extract-owner ctx index)]
        [raw-module-name : String (tli-extract-module-name module-id)]
        [decl-path : String (string.copy (& (array-ref decl-paths index)))]
        [slot : i64
          (if (> (string.string-length (& raw-module-name)) 0)
            (tli-extract-find-module sources (& raw-module-name))
            (if is-stdlib
              (tli-extract-find-module sources (& raw-module-name))
              (tli-extract-source-for-path sources (& decl-path))))]
        [module-name : String
          (if (> (string.string-length (& raw-module-name)) 0)
            (string.copy (& raw-module-name))
            (if (and (not is-stdlib) (>= slot 0))
              (string.copy (& (array-ref sources slot).module-name))
              (string.copy (& raw-module-name))))]
        (when
          (>= slot 0)
          (when
            (= (string.string-length (& (array-ref paths-out slot))) 0)
            (set! (array-ref paths-out slot) (string.copy (& decl-path))))
          (match (symbols.compiler-symbols-decl-at-index
            (tc.tc-context-symbols (& ctx))
            index)
            [(Ok decl)
              (match (ast.ast-decl-generated-meta-ref (& decl))
                [(No) (set! (array-ref has-handwritten-decl slot) true)]
                [(Some _ _ _ _) unit])
              (let
                [roots
                  (TliExtractRoots
                    (string.contains (& target) "windows")
                    sources
                    (& root-type-slots)
                    (& root-origins))]
                (tli-extract-decl!
                  (&mut (array-ref records slot))
                  (&mut extracted-bodies)
                  (tc.tc-context-with-nominal-owner-index-module ctx index)
                  (& roots)
                  env
                  companion
                  module-name
                  (& raw-module-name)
                  (& decl-path)
                  is-stdlib
                  package-archive
                  index
                  (array-ref unsafe-decls index)
                  (& decl)
                  lower-state
                  (& facts)))]
            [(Err message) (io.panic message)]))))
    (lower.lower-canonical-path-memo-reset! lower-state)
    (let
      [assumed : (__tl_dyn-array i64)
        (tli-extract-assumed ctx decl-count (& facts))]
      [roots
        (TliExtractRoots
          (string.contains (& target) "windows")
          sources
          (& root-type-slots)
          (& root-origins))]
      (tli-extract-borrowed! (&mut records) ctx (& roots) (& facts))
      (tli-extract-generated! (&mut records) ctx sources)
      (tli-extract-foreign-callbacks! (&mut records) ctx (& roots) (& facts))
      (for [slot (iterator.range 0 count)]
        (when
          (and
            (not (array-ref records slot).from-source)
            (or
              (not (array-ref has-handwritten-decl slot))
              (> (array-ref records slot).generated.len 0))
            (>
              (string.string-length (& (array-ref sources slot).module-name))
              0)
            (not
              (tc.tc-macro-module-handwritten?
                (tc.tc-context-macro-state ctx)
                (intern.intern-borrowed
                  (& (array-ref sources slot).module-name)))))
          (set!
            (array-ref records slot).flags
            (bit-or (array-ref records slot).flags tli.tli-module-is-generated)))
        (set!
          (array-ref modules slot)
          (tli-extract-finish-module
            (& (array-ref sources slot))
            (string.copy (& (array-ref paths-out slot)))
            cfg-digest
            (& companion.package-name)
            ;; The standard library names none: checking them again would
            ;; collect every program's whole arena-store graph.
            (if is-stdlib
              (__tl_make-array i64 0)
              (tli-extract-assumed-calls!
                (&mut (array-ref records slot))
                ctx
                (& roots)
                (& facts)
                (& assumed)))
            (tuple-ref (__tl_array-take! records live slot) 1)))))
    (let
      [sorted : (__tl_dyn-array tli.TliModuleRecord)
        (__tl_make-array tli.TliModuleRecord count)]
      [avail : (__tl_dyn-array bool) (__tl_make-array bool count)]
      (for [i (iterator.range 0 count)]
        (set! (array-ref avail i) true))
      (for [out-idx (iterator.range 0 count)]
        (let
          [best : i64 -1]
          (for [cand (iterator.range 0 count)]
            (when
              (array-ref avail cand)
              (when
                (or
                  (< best 0)
                  (sort.string-less-borrowed?
                    (& (array-ref modules cand).name)
                    (& (array-ref modules best).name)))
                (set! best cand))))
          (set!
            (array-ref sorted out-idx)
            (tuple-ref (__tl_array-take! modules avail best) 1))))
      (let
        [bodies-arr : (__tl_dyn-array tli.TliCompactBodyEntry)
          (tli-extract-finish-vector tli.TliCompactBodyEntry extracted-bodies)]
        [final-flags : i64
          (if (> (array-length bodies-arr) 0)
            (bit-or bundle-flags tli.tli-has-compact-ir)
            bundle-flags)]
        (tli.TliBundle
          final-flags
          build
          target
          sorted
          (__tl_make-array tli.TliCompactGlobal 0)
          bodies-arr)))))

(define (tli-extract-checked
  [ctx : tc.TcContext]
  [env : tc.TcTypeEnv]
  [paths : (& ast.AstDeclPathList)]
  [sources : (& sources (__tl_dyn-array TliSource))]
  [records : (__tl_dyn-array TliExtractModule)]
  [cfg-digest : (& (Array u8 32))]
  [bundle-flags : i64]
  [build : String]
  [target : String])
  (:cold) : tli.TliBundle
  (let
    [empty-companion : TliPackageCompanionBinding
      (tli-package-companion-binding-empty)]
    (tli-extract-checked-with-companion
      ctx
      env
      paths
      sources
      records
      cfg-digest
      bundle-flags
      build
      target
      false
      (& empty-companion))))

(define (tli-extract
  [request : api.TypecheckRequest]
  [sources : (& sources (__tl_dyn-array TliSource))]
  [bundle-flags : i64]
  [build : String]
  [target : String])
  (:cold) : TliExtractResult
  (let
    [saved : ast.AstPoolSelection (ast.ast-pool-selection-save)]
    [_select : unit
      (unsafe
        (ast.ast-node-pool-context-install! request.pools))]
    [cfg-digest : (Array u8 32)
      (if (!= (bit-and bundle-flags tli.tli-is-stdlib-bundle) 0)
        (tli-extract-stdlib-cfg-digest request.cfgs)
        (tli-extract-cfg-digest request.cfgs))]
    [records : (__tl_dyn-array TliExtractModule)
      (tli-extract-open-modules (& request) sources)]
    [job : tc.TcJobState request.job-state]
    (set! request.retain-global-call-effects true)
    (let
      [result : TliExtractResult
        (match (api.typecheck-compiler-request-checked request)
          [(Ok _ ctx env paths)
            (let
              [all-sources : (__tl_dyn-array TliSource)
                (tli-extract-add-generated-sources ctx (& paths) sources true)]
              [all-records : (__tl_dyn-array TliExtractModule)
                (tli-extract-extend-records records (& all-sources))]
              [bundle : tli.TliBundle
                (tli-extract-checked
                  ctx
                  env
                  (& paths)
                  (& all-sources)
                  all-records
                  (& cfg-digest)
                  bundle-flags
                  build
                  target)]
              (match (tli-extract-pin-imports! (&mut bundle))
                [(Ok) (Ok bundle)]
                [(Err message) (Err message)]))]
          [(or (Partial diagnostics _ _ _) (Err diagnostics))
            (Err
              (diag.compiler-diagnostic-render
                (&
                  (diag.compiler-diagnostic-list-first
                    (& (__tl-box-place diagnostics))))))])]
      (tc.tc-global-call-effects-finish! job)
      (cfg
        embedded-stdlib-tlci
        (tlci.compiler-embedded-stdlib-tlci-session-close!))
      (unsafe
        (ast.ast-pool-selection-restore! saved))
      result)))

;; --- Shared single-pass typecheck + partitioned module emitter ---------------
(define (tli-partition-sanitize-module-filename [name : (& str)])
  (:cold) : String
  (let
    [buf : text_buf.TextBuf (text_buf.empty)]
    [n : i64 (string.string-length name)]
    (for [i (iterator.range 0 n)]
      (let
        [c : char (string.string-ref name i)]
        [ok : bool
          (or
            (and (>= c 'a') (<= c 'z'))
            (and (>= c 'A') (<= c 'Z'))
            (and (>= c '0') (<= c '9'))
            (= c '_')
            (= c '-'))]
        (if ok
          (set! buf (text_buf.append buf (string.substring name i 1)))
          (set! buf (text_buf.append buf "_")))))
    (text_buf.render buf)))

(define (tli-partition-pad3 [n : i64])
  (:cold) : String
  (let
    [s : String (string.int->string n)]
    (cond
      [(< n 10) (str_cat.str-cat "00" s)]
      [(< n 100) (str_cat.str-cat "0" s)]
      [else s])))

(define (tli-partition-sort-strings! [items : (&mut (__tl_dyn-array String))])
  (:cold) : unit
  (let
    [n : i64 (array-length (deref items))]
    (for [i (iterator.range 1 n)]
      (let
        [j : i64 i]
        (while (> j 0)
          (let
            [left-gt : bool
              (sort.string-less-borrowed?
                (& (array-ref (deref items) j))
                (& (array-ref (deref items) (- j 1))))]
            (if left-gt
              (let
                [a : String (string.copy (& (array-ref (deref items) (- j 1))))]
                [b : String (string.copy (& (array-ref (deref items) j)))]
                (set! (array-ref (deref items) (- j 1)) b)
                (set! (array-ref (deref items) j) a)
                (-= j 1))
              (break))))))))

(define (tli-partition-fn-physical-signature
  [pools : ast.AstNodePoolContext]
  [params : (& ir.CompilerIrParamSeq)]
  [ret : (& ast.AstType)])
  (:cold) : ast.AstType
  (let
    [list : ast.AstTypeList (ast.ast-type-list-with-capacity params.len)]
    (for [i (iterator.range 0 params.len)]
      (match (& (array-ref params.slots i))
        [(ir.CompilerIrParam.Param _ pty _)
          (ast.ast-type-list-push
            (&mut list)
            (ast.ast-node-pool-context-type-push
              pools
              (ir.compiler-ir-clone-type pools pty)))]))
    (let
      [ret-copy : ast.AstType (ir.compiler-ir-clone-type pools (deref ret))]
      (ast.ast-ty-func-with-pools pools list (& ret-copy)))))

(define (tli-partition-intern-symbol!
  [interns : (&mut intern.InternCompatState)]
  [text : String])
  (:cold) : i64
  (let
    [id : i64 (intern.intern-compat-state-intern interns text)]
    (intern.intern-compat-state-install! (& (deref interns)))
    id))

(define (tli-partition-note-ref! [refs : (&mut i64_map.Map)] [symbol-id : i64])
  (:cold) : unit
  (i64_map.insert-ref! refs (ir.compiler-ir-symbol-id symbol-id) 1))

(define (tli-partition-collect-value-refs!
  [refs : (&mut i64_map.Map)]
  [value : (& ir.CompilerIrValue)])
  (:cold) : unit
  (match value
    [(ir.CompilerIrValue.Function name) (tli-partition-note-ref! refs name)]
    [(ir.CompilerIrValue.GlobalAddr name) (tli-partition-note-ref! refs name)]
    [_ unit]))

(define (tli-partition-collect-instr-refs
  [refs : (&mut i64_map.Map)]
  [instr : (& ir.CompilerIrInstr)]
  [uses : (&mut uses ir.CompilerIrUseList)])
  (:cold) : unit
  (match instr
    [(or (ir.CompilerIrInstr.Call _ name _ _)
         (ir.CompilerIrInstr.TailCall name _ _))
      (tli-partition-note-ref! refs name)]
    [(ir.CompilerIrInstr.CallCAbiStoreResult payload-box)
      (tli-partition-note-ref! refs (deref payload-box).name)]
    [(ir.CompilerIrInstr.SpmdCall payload-box)
      (tli-partition-note-ref! refs (deref payload-box).callee)]
    [(ir.CompilerIrInstr.Store name _ _) (tli-partition-note-ref! refs name)]
    [_ unit])
  (set! uses.len 0)
  (ir.compiler-ir-instr-symbol-uses-into! instr uses)
  (for [use (& uses)]
    (tli-partition-collect-value-refs! refs (& (ir.compiler-ir-use-value use)))))

(defstruct TliPartitionModuleRefs
  (refs i64_map.Map))

(define (tli-partition-module-refs-contains?
  [mrefs : (& TliPartitionModuleRefs)]
  [symbol-id : i64])
  (:cold) : bool
  (i64_map.contains? (& mrefs.refs) (ir.compiler-ir-symbol-id symbol-id)))

(define (tli-partition-function-add-refs!
  [refs : (&mut i64_map.Map)]
  [func : (& ir.CompilerIrFunction)])
  (:cold) : unit
  (let
    [uses : ir.CompilerIrUseList (ir.compiler-ir-use-list-new)]
    (match func
      [(ir.CompilerIrFunction.Function _ _ _ _ blocks _ _)
        (match blocks
          [(ir.CompilerIrBlockList.Array block-seq)
            (for [bi (iterator.range 0 block-seq.len)]
              (match (& (array-ref block-seq.slots bi))
                [(ir.CompilerIrBlock.Block _ instrs)
                  (for [ii (iterator.range 0 instrs.len)]
                    (tli-partition-collect-instr-refs
                      refs
                      (ir.compiler-ir-instr-seq-borrow instrs ii)
                      (&mut uses)))]))])])))

(define (tli-partition-function-collect-refs [func : (& ir.CompilerIrFunction)])
  (:cold) : i64_map.Map
  (let
    [refs : i64_map.Map (i64_map.with-capacity 32)]
    (tli-partition-function-add-refs! (&mut refs) func)
    refs))

;; The runtime-prelude function leaf of one of its fixed C-ABI helper symbols.
(define (tli-partition-runtime-prelude-helper-leaf [symbol : (& str)])
  (:cold) : String
  (cond
    [(string.eq symbol "tl_string_concat") "string-concat"]
    [(string.eq symbol "tl_string_concat3") "string-concat3"]
    [(string.eq symbol "tl_string_concat4") "string-concat4"]
    [(string.eq symbol "tl_string_concat5") "string-concat5"]
    [(string.eq symbol "tl_int_to_string") "int-to-string"]
    [(string.eq symbol "tl_substring") "substring"]
    [(string.eq symbol "tl_str_view") "str-view"]
    [(string.eq symbol "tl_atomic_i64_load_ptr") "atomic-i64-load-ptr"]
    [(string.eq symbol "tl_atomic_i64_store_ptr") "atomic-i64-store-ptr!"]
    [(string.eq symbol "tl_atomic_i64_add_ptr") "atomic-i64-add-ptr!"]
    [(string.eq symbol "tl_atomic_i64_fetch_add_ptr")
      "atomic-i64-fetch-add-ptr!"]
    [(string.eq symbol "tl_atomic_i64_cas_ptr") "atomic-i64-cas-ptr!"]
    [(string.eq symbol "tl_atomic_i32_load_ptr") "atomic-i32-load-ptr"]
    [(string.eq symbol "tl_atomic_i32_store_ptr") "atomic-i32-store-ptr!"]
    [(string.eq symbol "tl_atomic_i32_add_ptr") "atomic-i32-add-ptr!"]
    [(string.eq symbol "tl_atomic_i32_fetch_add_ptr")
      "atomic-i32-fetch-add-ptr!"]
    [(string.eq symbol "tl_atomic_i32_cas_ptr") "atomic-i32-cas-ptr!"]
    [else ""]))

(define (tli-partition-function-link-exists?
  [fn-link-syms : (& (__tl_dyn-array String))]
  [symbol : (& str)])
  (:cold) : bool
  (for [i (iterator.range 0 (array-length (deref fn-link-syms)))]
    (when
      (string.eq (& (array-ref (deref fn-link-syms) i)) symbol)
      (return true)))
  false)

;; The link symbol of a function's exported or TypeLisp implementation.
(define (tli-partition-function-link-symbol
  [windows? : bool]
  [provided-by-fn : (& i64_map.Map)]
  [whole-externs : (& ir.CompilerIrExternSeq)]
  [interns : (& intern.InternCompatState)]
  [fn-name : i64]
  [fn-name-str : String])
  (:cold) : String
  (let
    [provided-idx : i64 (i64_map.get-value-or provided-by-fn fn-name -1)]
    (if (>= provided-idx 0)
      (match (& (array-ref whole-externs.slots provided-idx))
        [(ir.CompilerIrExtern.Extern _ _ _ _ prov-abi prov-sym _ _ _ _ _ _)
          (let
            [raw : String (intern.intern-compat-state-str interns prov-sym)]
            (if (and windows? (ast.ast-extern-abi-c? prov-abi))
              (abi.compiler-abi-c-export-body-symbol raw)
              raw))])
      (let
        [rt-sym : String
          (be_operand.compiler-backend-runtime-prelude-string-helper-symbol
            (string.copy (& fn-name-str)))]
        (if (> (string.string-length (& rt-sym)) 0)
          rt-sym
          (be_state.compiler-backend-user-symbol-uncached
            (string.copy (& fn-name-str))))))))

;; Drop the code in provider SLOT that no other slot reaches, as a bin prunes
;; its providers from its roots (#12395). A kept global that needs startup init
;; keeps its module's wrapper, one of WRAPPERS by module id, for the library's
;; constructor to call.
(define (tli-partition-drop-unreached-providers!
  [fn-owners : (&mut (__tl_dyn-array i64))]
  [gl-owners : (&mut (__tl_dyn-array i64))]
  [functions : (& ir.CompilerIrFunctionSeq)]
  [globals : (& ir.CompilerIrGlobalSeq)]
  [slot : i64]
  [lower-state : lower.CompilerLowerState]
  [wrappers : (& i64_map.Map)]
  [windows? : bool]
  [provided-by-fn : (& i64_map.Map)]
  [whole-externs : (& ir.CompilerIrExternSeq)]
  [interns : (&mut intern.InternCompatState)])
  (:cold) : unit
  (let
    [refs : i64_map.Map (i64_map.with-capacity 256)]
    [fn-kept : (__tl_dyn-array bool) (__tl_make-array bool functions.len)]
    [gl-kept : (__tl_dyn-array bool) (__tl_make-array bool globals.len)]
    [changed : bool true]
    (while changed
      (set! changed false)
      (for [i (iterator.range 0 globals.len)]
        (match (& (array-ref globals.slots i))
          [(ir.CompilerIrGlobal.Global name _ value _)
            (when
              (and
                (not (array-ref gl-kept i))
                (or
                  (!= (array-ref gl-owners i) slot)
                  (i64_map.contains? (& refs) (ir.compiler-ir-symbol-id name))))
              (set! (array-ref gl-kept i) true)
              (set! changed true)
              (match (& value)
                [(ir.CompilerIrGlobalInit.Runtime init)
                  (tli-partition-note-ref! (&mut refs) init)
                  (let
                    [wrapper : i64
                      (i64_map.get-value-or
                        wrappers
                        (lower.compiler-lower-state-global-owner-module-id
                          lower-state
                          name)
                        -1)]
                    (when
                      (= wrapper -1)
                      (io.panic
                        (str_cat.str-cat
                          "tli-partition: no startup init for global "
                          (ir.compiler-ir-symbol-text name))))
                    (tli-partition-note-ref! (&mut refs) wrapper))]
                [(ir.CompilerIrGlobalInit.Const initial)
                  (tli-partition-collect-value-refs! (&mut refs) (& initial))]
                [(ir.CompilerIrGlobalInit.StaticArray _) unit]))]))
      (for [i (iterator.range 0 functions.len)]
        (match (& (array-ref functions.slots i))
          [(ir.CompilerIrFunction.Function name _ _ _ _ _ _)
            (when
              (and
                (not (array-ref fn-kept i))
                (or
                  (!= (array-ref fn-owners i) slot)
                  (i64_map.contains? (& refs) (ir.compiler-ir-symbol-id name))
                  (and
                    (= (array-ref fn-owners i) slot)
                    (i64_map.contains?
                      (& refs)
                      (tli-partition-intern-symbol!
                        interns
                        (tli-partition-function-link-symbol
                          windows?
                          provided-by-fn
                          whole-externs
                          (& (deref interns))
                          (ir.compiler-ir-symbol-id name)
                          (ir.compiler-ir-symbol-text name)))))))
              (set! (array-ref fn-kept i) true)
              (set! changed true)
              (tli-partition-function-add-refs!
                (&mut refs)
                (& (array-ref functions.slots i))))])))
    (for [i (iterator.range 0 functions.len)]
      (when
        (and (= (array-ref fn-owners i) slot) (not (array-ref fn-kept i)))
        (set! (array-ref fn-owners i) -1)))
    (for [i (iterator.range 0 globals.len)]
      (when
        (and (= (array-ref gl-owners i) slot) (not (array-ref gl-kept i)))
        (set! (array-ref gl-owners i) -1)))))

;; Add edges from provider node FROM to the provider nodes named in REFS.
(define (tli-partition-provider-add-ref-edges!
  [adj : (&mut (__tl_dyn-array indices.Vec))]
  [node-of-symbol : (& i64_map.Map)]
  [from : i64]
  [refs : (& i64_map.Map)])
  (:cold) : unit
  (for [at (iterator.range 0 (i64_map.iter-end refs))]
    (match (i64_map.entry-at refs at)
      [(EntrySome symbol-id _)
        (let
          [to : i64 (i64_map.get-value-or node-of-symbol symbol-id -1)]
          (when
            (>= to 0)
            (indices.push-ref! (&mut (array-ref (deref adj) from)) to)))]
      [_ unit])))

;; The provider group of SYMBOL, or -1 when it is not a provider symbol.
(define (tli-partition-provider-group-of
  [provider-slot-of-symbol : (& i64_map.Map)]
  [module-count : i64]
  [provider-groups : i64]
  [symbol-id : i64])
  (:cold) : i64
  (let
    [slot : i64
      (i64_map.get-value-or
        provider-slot-of-symbol
        (ir.compiler-ir-symbol-id symbol-id)
        -1)]
    (if (and (>= slot module-count) (< (- slot module-count) provider-groups))
      (- slot module-count)
      -1)))

(defstruct TliPartitionGroupBuckets
  (offsets (__tl_dyn-array i64))
  (items (__tl_dyn-array i64)))

;; Bucket item indices 0..N by their non-negative group in ITEM-GROUPS into
;; one dense CSR table in O(N + G).
(define (tli-partition-group-buckets
  [item-groups : (& (__tl_dyn-array i64))]
  [group-count : i64])
  (:cold) : TliPartitionGroupBuckets
  (let
    [item-count : i64 (array-length (deref item-groups))]
    [offsets : (__tl_dyn-array i64) (__tl_make-array i64 (+ group-count 1))]
    [cursor : (__tl_dyn-array i64) (__tl_make-array i64 group-count)]
    (for [i (iterator.range 0 (+ group-count 1))]
      (set! (array-ref offsets i) 0))
    (for [i (iterator.range 0 item-count)]
      (let
        [g : i64 (array-ref (deref item-groups) i)]
        (when
          (and (>= g 0) (< g group-count))
          (set! (array-ref offsets (+ g 1)) (+ (array-ref offsets (+ g 1)) 1)))))
    (for [g (iterator.range 0 group-count)]
      (set!
        (array-ref offsets (+ g 1))
        (+ (array-ref offsets (+ g 1)) (array-ref offsets g)))
      (set! (array-ref cursor g) (array-ref offsets g)))
    (let
      [items : (__tl_dyn-array i64)
        (__tl_make-array i64 (array-ref offsets group-count))]
      (for [i (iterator.range 0 item-count)]
        (let
          [g : i64 (array-ref (deref item-groups) i)]
          (when
            (and (>= g 0) (< g group-count))
            (let
              [at : i64 (array-ref cursor g)]
              (set! (array-ref items at) i)
              (set! (array-ref cursor g) (+ at 1))))))
      (TliPartitionGroupBuckets offsets items))))

;; Give each kept provider item its own SCC slot after PROVIDER-SLOT, one slot
;; per strongly connected component. Two archives built from the same stdlib
;; then agree on the member holding every shared provider symbol: a member is
;; closed under mutual dependencies and no member mixes an SCC shared with
;; another archive with one only this archive reaches. Returns the group count.
(define (tli-partition-assign-provider-groups!
  [fn-owners : (&mut (__tl_dyn-array i64))]
  [gl-owners : (&mut (__tl_dyn-array i64))]
  [functions : (& ir.CompilerIrFunctionSeq)]
  [globals : (& ir.CompilerIrGlobalSeq)]
  [provider-slot : i64]
  [lower-state : lower.CompilerLowerState]
  [wrappers : (& i64_map.Map)])
  (:cold) : i64
  (let
    [fn-count : i64 functions.len]
    [gl-count : i64 globals.len]
    [fn-node : (__tl_dyn-array i64) (__tl_make-array i64 fn-count)]
    [gl-node : (__tl_dyn-array i64) (__tl_make-array i64 gl-count)]
    [node-of-symbol : i64_map.Map (i64_map.with-capacity 128)]
    [texts : strings.Vec (strings.new)]
    (for [i (iterator.range 0 fn-count)]
      (set! (array-ref fn-node i) -1))
    (for [i (iterator.range 0 gl-count)]
      (set! (array-ref gl-node i) -1))
    (let
      [node-count : i64 0]
      (for [i (iterator.range 0 fn-count)]
        (when
          (= (array-ref fn-owners i) provider-slot)
          (match (& (array-ref functions.slots i))
            [(ir.CompilerIrFunction.Function name _ _ _ _ _ _)
              (set! (array-ref fn-node i) node-count)
              (i64_map.insert-ref!
                (&mut node-of-symbol)
                (ir.compiler-ir-symbol-id name)
                node-count)
              (strings.push-ref! (&mut texts) (ir.compiler-ir-symbol-text name))
              (+= node-count 1)])))
      (for [i (iterator.range 0 gl-count)]
        (when
          (= (array-ref gl-owners i) provider-slot)
          (match (& (array-ref globals.slots i))
            [(ir.CompilerIrGlobal.Global name _ _ _)
              (set! (array-ref gl-node i) node-count)
              (i64_map.insert-ref!
                (&mut node-of-symbol)
                (ir.compiler-ir-symbol-id name)
                node-count)
              (strings.push-ref! (&mut texts) (ir.compiler-ir-symbol-text name))
              (+= node-count 1)])))
      (when (= node-count 0) (return 0))
      (let
        [adj : (__tl_dyn-array indices.Vec)
          (__tl_make-array indices.Vec node-count)]
        (for [i (iterator.range 0 node-count)]
          (set! (array-ref adj i) (indices.new)))
        (for [i (iterator.range 0 fn-count)]
          (when
            (>= (array-ref fn-node i) 0)
            (let
              [refs : i64_map.Map (i64_map.with-capacity 32)]
              (tli-partition-function-add-refs!
                (&mut refs)
                (& (array-ref functions.slots i)))
              (tli-partition-provider-add-ref-edges!
                (&mut adj)
                (& node-of-symbol)
                (array-ref fn-node i)
                (& refs)))))
        (for [i (iterator.range 0 gl-count)]
          (when
            (>= (array-ref gl-node i) 0)
            (let
              [node : i64 (array-ref gl-node i)]
              (match (& (array-ref globals.slots i))
                [(ir.CompilerIrGlobal.Global name _ value _)
                  (match (& value)
                    [(ir.CompilerIrGlobalInit.Runtime init)
                      (let
                        [init-node : i64
                          (i64_map.get-value-or
                            (& node-of-symbol)
                            (ir.compiler-ir-symbol-id init)
                            -1)]
                        (when
                          (>= init-node 0)
                          (indices.push-ref!
                            (&mut (array-ref adj node))
                            init-node)))
                      (let
                        [wrapper : i64
                          (i64_map.get-value-or
                            wrappers
                            (lower.compiler-lower-state-global-owner-module-id
                              lower-state
                              name)
                            -1)]
                        (when
                          (>= wrapper 0)
                          (let
                            [wrapper-node : i64
                              (i64_map.get-value-or
                                (& node-of-symbol)
                                (ir.compiler-ir-symbol-id wrapper)
                                -1)]
                            (when
                              (>= wrapper-node 0)
                              (indices.push-ref!
                                (&mut (array-ref adj node))
                                wrapper-node)))))]
                    [(ir.CompilerIrGlobalInit.Const initial)
                      (let
                        [refs : i64_map.Map (i64_map.with-capacity 4)]
                        (tli-partition-collect-value-refs!
                          (&mut refs)
                          (& initial))
                        (tli-partition-provider-add-ref-edges!
                          (&mut adj)
                          (& node-of-symbol)
                          node
                          (& refs)))]
                    [(ir.CompilerIrGlobalInit.StaticArray _) unit])]))))
        (let
          [index : (__tl_dyn-array i64) (__tl_make-array i64 node-count)]
          [low : (__tl_dyn-array i64) (__tl_make-array i64 node-count)]
          [on-stack : (__tl_dyn-array bool) (__tl_make-array bool node-count)]
          [scc : (__tl_dyn-array i64) (__tl_make-array i64 node-count)]
          [next-index : i64 0]
          [scc-count : i64 0]
          [tarjan-stack : indices.Vec (indices.new)]
          [dfs-nodes : indices.Vec (indices.new)]
          [dfs-edges : indices.Vec (indices.new)]
          (for [i (iterator.range 0 node-count)]
            (set! (array-ref index i) -1)
            (set! (array-ref scc i) -1))
          (for [root (iterator.range 0 node-count)]
            (when
              (= (array-ref index root) -1)
              (set! (array-ref index root) next-index)
              (set! (array-ref low root) next-index)
              (+= next-index 1)
              (set! (array-ref on-stack root) true)
              (indices.push-ref! (&mut tarjan-stack) root)
              (indices.push-ref! (&mut dfs-nodes) root)
              (indices.push-ref! (&mut dfs-edges) 0)
              (while (> (indices.len (& dfs-nodes)) 0)
                (let
                  [depth : i64 (- (indices.len (& dfs-nodes)) 1)]
                  [u : i64 (indices.get (& dfs-nodes) depth -1)]
                  [edge : i64 (indices.get (& dfs-edges) depth 0)]
                  [edge-count : i64 (indices.len (& (array-ref adj u)))]
                  (if (< edge edge-count)
                    (begin
                      (indices.set-ref! (&mut dfs-edges) depth (+ edge 1))
                      (let
                        [target : i64
                          (indices.get (& (array-ref adj u)) edge -1)]
                        (if (= (array-ref index target) -1)
                          (begin
                            (set! (array-ref index target) next-index)
                            (set! (array-ref low target) next-index)
                            (+= next-index 1)
                            (set! (array-ref on-stack target) true)
                            (indices.push-ref! (&mut tarjan-stack) target)
                            (indices.push-ref! (&mut dfs-nodes) target)
                            (indices.push-ref! (&mut dfs-edges) 0))
                          (when
                            (array-ref on-stack target)
                            (when
                              (< (array-ref index target) (array-ref low u))
                              (set! (array-ref low u) (array-ref index target)))))))
                    (begin
                      (when
                        (= (array-ref low u) (array-ref index u))
                        (let
                          [done : bool false]
                          (while (not done)
                            (let
                              [top : i64
                                (indices.get
                                  (& tarjan-stack)
                                  (- (indices.len (& tarjan-stack)) 1)
                                  -1)]
                              (set! tarjan-stack.len (- tarjan-stack.len 1))
                              (set! (array-ref on-stack top) false)
                              (set! (array-ref scc top) scc-count)
                              (when (= top u) (set! done true)))))
                        (+= scc-count 1))
                      (set! dfs-nodes.len (- dfs-nodes.len 1))
                      (set! dfs-edges.len (- dfs-edges.len 1))
                      (when
                        (> (indices.len (& dfs-nodes)) 0)
                        (let
                          [parent : i64
                            (indices.get
                              (& dfs-nodes)
                              (- (indices.len (& dfs-nodes)) 1)
                              -1)]
                          (when
                            (< (array-ref low u) (array-ref low parent))
                            (set! (array-ref low parent) (array-ref low u)))))))))))
          ;; Order groups by their smallest symbol text so member numbering is
          ;; independent of package code order.
          (let
            [group-text : (__tl_dyn-array String)
              (__tl_make-array String scc-count)]
            (for [g (iterator.range 0 scc-count)]
              (set! (array-ref group-text g) ""))
            (for [node (iterator.range 0 node-count)]
              (let
                [g : i64 (array-ref scc node)]
                [text : String (strings.get (& texts) node "")]
                (when
                  (or
                    (= (string.string-length (& (array-ref group-text g))) 0)
                    (sort.string-less-borrowed?
                      (& text)
                      (& (array-ref group-text g))))
                  (set! (array-ref group-text g) (string.copy (& text))))))
            (let
              [order : (__tl_dyn-array i64) (__tl_make-array i64 scc-count)]
              [scratch : (__tl_dyn-array i64) (__tl_make-array i64 scc-count)]
              (for [g (iterator.range 0 scc-count)]
                (set! (array-ref order g) g))
              (let
                [width : i64 1]
                (while (< width scc-count)
                  (let
                    [left : i64 0]
                    (while (< left scc-count)
                      (let
                        [mid : i64
                          (if (> width (- scc-count left))
                            scc-count
                            (+ left width))]
                        [right : i64
                          (if (> width (- scc-count mid))
                            scc-count
                            (+ mid width))]
                        [i : i64 left]
                        [j : i64 mid]
                        [out : i64 left]
                        (while (< out right)
                          (let
                            [take-left : bool
                              (if (< i mid)
                                (if (< j right)
                                  (not
                                    (sort.string-less-borrowed?
                                      (&
                                        (array-ref
                                          group-text
                                          (array-ref order j)))
                                      (&
                                        (array-ref
                                          group-text
                                          (array-ref order i)))))
                                  true)
                                false)]
                            (if take-left
                              (begin
                                (set!
                                  (array-ref scratch out)
                                  (array-ref order i))
                                (+= i 1))
                              (begin
                                (set!
                                  (array-ref scratch out)
                                  (array-ref order j))
                                (+= j 1)))
                            (+= out 1)))
                        (for [k (iterator.range left right)]
                          (set! (array-ref order k) (array-ref scratch k)))
                        (set! left right))))
                  (set!
                    width
                    (if (>= width (- scc-count width))
                      scc-count
                      (* width 2)))))
              (let
                [rank : (__tl_dyn-array i64) (__tl_make-array i64 scc-count)]
                (for [pos (iterator.range 0 scc-count)]
                  (set! (array-ref rank (array-ref order pos)) pos))
                (for [i (iterator.range 0 fn-count)]
                  (let
                    [node : i64 (array-ref fn-node i)]
                    (when
                      (>= node 0)
                      (set!
                        (array-ref fn-owners i)
                        (+ provider-slot (array-ref rank (array-ref scc node)))))))
                (for [i (iterator.range 0 gl-count)]
                  (let
                    [node : i64 (array-ref gl-node i)]
                    (when
                      (>= node 0)
                      (set!
                        (array-ref gl-owners i)
                        (+ provider-slot (array-ref rank (array-ref scc node)))))))
                scc-count))))))))

(define (tli-partition-windows-syscall-skip-mask
  [functions : (& ir.CompilerIrFunctionSeq)])
  (:cold) : (__tl_dyn-array bool)
  (let
    [fn-count : i64 functions.len]
    [skip : (__tl_dyn-array bool) (__tl_make-array bool fn-count)]
    [fn-ids : (__tl_dyn-array i64) (__tl_make-array i64 fn-count)]
    [fn-refs : (__tl_dyn-array i64_map.Map)
      (__tl_make-array i64_map.Map fn-count)]
    [changed : bool false]
    (for [i (iterator.range 0 fn-count)]
      (match (& (array-ref functions.slots i))
        [(ir.CompilerIrFunction.Function fn-name _ _ _ _ _ _)
          (set! (array-ref fn-ids i) (ir.compiler-ir-symbol-id fn-name))])
      (set!
        (array-ref fn-refs i)
        (tli-partition-function-collect-refs (& (array-ref functions.slots i))))
      (when
        (ir.compiler-ir-function-has-syscall? (& (array-ref functions.slots i)))
        (set! (array-ref skip i) true)
        (set! changed true)))
    (while changed
      (set! changed false)
      (for [i (iterator.range 0 fn-count)]
        (when
          (not (array-ref skip i))
          (let
            [hit : bool false]
            (for [j (iterator.range 0 fn-count)]
              (when
                (and
                  (not hit)
                  (array-ref skip j)
                  (i64_map.contains?
                    (& (array-ref fn-refs i))
                    (array-ref fn-ids j)))
                (set! hit true)))
            (when hit (set! (array-ref skip i) true) (set! changed true))))))
    skip))

(define (tli-partition-collect-module-refs
  [globals : (& ir.CompilerIrGlobalSeq)]
  [functions : (& ir.CompilerIrFunctionSeq)])
  (:cold) : TliPartitionModuleRefs
  (let
    [refs : i64_map.Map (i64_map.with-capacity 256)]
    [uses : ir.CompilerIrUseList (ir.compiler-ir-use-list-new)]
    (for [gi (iterator.range 0 globals.len)]
      (match (& (array-ref globals.slots gi))
        [(ir.CompilerIrGlobal.Global _ _ (Const value) _)
          (tli-partition-collect-value-refs! (&mut refs) (& value))]
        [_ unit]))
    (for [fi (iterator.range 0 functions.len)]
      (match (& (array-ref functions.slots fi))
        [(ir.CompilerIrFunction.Function _ _ _ _ blocks _ _)
          (match blocks
            [(ir.CompilerIrBlockList.Array block-seq)
              (for [bi (iterator.range 0 block-seq.len)]
                (match (& (array-ref block-seq.slots bi))
                  [(ir.CompilerIrBlock.Block _ instrs)
                    (for [ii (iterator.range 0 instrs.len)]
                      (tli-partition-collect-instr-refs
                        (&mut refs)
                        (ir.compiler-ir-instr-seq-borrow instrs ii)
                        (&mut uses)))]))])]))
    (TliPartitionModuleRefs refs)))

(defenum TliPackageTemplates
  (None)
  (Expanded ast.AstProgram ast.AstDeclPathList symbols.CompilerSymbols))

;; The modules that declare a template. Their instances are another program's to
;; check, and only a module itself may borrow its globals mutably.
(define (tli-extract-template-modules [captured : (& TliPackageTemplates)])
  (:cold) : i64_map.Map
  (let
    [modules (i64_map.with-capacity 0)]
    (match captured
      [(Expanded _ _ table)
        (for [index
          (iterator.range 0 (symbols.compiler-symbols-decl-count table))]
          (match (symbols.compiler-symbols-decl-at-index table index)
            [(Ok decl)
              (when
                (hydrate.tli-template-decl? (& decl))
                (i64_map.insert-ref!
                  (&mut modules)
                  (symbols.compiler-symbols-owner-module-id-at-index-or
                    table
                    index
                    (symbols.compiler-symbol-root-module-id))
                  1))]
            [(Err _) unit]))]
      [(None) unit])
    modules))

(cfg
  (any compiler-surface-producer compiler-build-identity embedded-stdlib-tlci)
  (define (tli-extract-add-package-template-sources
    [captured : (& TliPackageTemplates)]
    [sources : (__tl_dyn-array TliSource)])
    (:cold) : (__tl_dyn-array TliSource)
    (match captured
      [(None) sources]
      [(Expanded program paths table)
        (tli-extract-add-program-sources
          (& table)
          (& program)
          (& paths)
          (& sources)
          false)])))

(cfg
  (any compiler-surface-producer compiler-build-identity embedded-stdlib-tlci)
  (define (tli-package-specialize
    [program : ast.AstProgram]
    [paths : ast.AstDeclPathList]
    [pools : ast.AstNodePoolContext]
    [interns : (&mut intern.InternCompatState)]
    [templates : (&mut TliPackageTemplates)]
    [job-state : tc.TcJobState])
    (:cold) : spec.ResultSpecProgramWithPaths
    (match (symbols.build-compiler-symbols-diagnostic-with-paths
      (& program)
      (& paths))
      [(Err diagnostic) (Err diagnostic)]
      [(Ok table)
        (ast.ast-node-pool-context-capture-active! pools)
        (intern.intern-compat-state-capture-from-globals! interns)
        (let
          [result : spec.ResultSpecProgramWithPaths
            (spec.compiler-specialize-program-with-paths-and-pools-and-intern-state
              (& program)
              (& paths)
              ""
              pools
              interns
              (tc.tc-spec-comptime-checker job-state pools))]
          (set!
            (deref templates)
            (TliPackageTemplates.Expanded program paths table))
          result)])))

(define (tli-typecheck-for-extract-and-lower-with-templates
  [request : (api.TypecheckBorrowedRequest load prefix)]
  [capture-templates? : bool]
  [templates : (&mut TliPackageTemplates)])
  (:cold) : tc.ResultCompilerTypecheckChecked
  (let
    [saved : ast.AstPoolSelection (ast.ast-pool-selection-save)]
    [_select : unit
      (unsafe
        (ast.ast-node-pool-context-install! request.pools))]
    [result : tc.ResultCompilerTypecheckChecked
      (tli-typecheck-for-extract-and-lower-bound
        request
        capture-templates?
        templates)]
    (unsafe
      (ast.ast-pool-selection-restore! saved))
    result))

(define (tli-typecheck-for-extract-and-lower-bound
  [request : (api.TypecheckBorrowedRequest load prefix)]
  [_capture-templates? : bool]
  [_templates : (&mut TliPackageTemplates)])
  (:cold) : tc.ResultCompilerTypecheckChecked
  (let
    [observer-job : tc.TcJobState request.job-state]
    (tc.tc-job-state-set-parser-control!
      observer-job
      (parser.compiler-parse-control-from-cfg request.cfgs))
    (match request
      [(api.TypecheckBorrowedRequest
          load-state
          prefix-cache
          job-state
          program
          paths
          stdlib-roots
          source-root
          cfgs
          cache-scope
          pools
          request-intern-state
          _semantic-observer
          retain-global-call-effects
          _clear-source-caches)
        (let
          [intern-state : intern.InternCompatState request-intern-state]
          (tc.tc-spmd-inline-helper-stack-reset-for-job! job-state)
          (tc.tc-macro-call-site-state-reset!
            (tc.tc-job-state-macro-call-sites job-state))
          (tc.tc-typecheck-checked-result-with-pool-check
            job-state
            (let
              [owner-context : spec.SpecOwnerContext
                (spec.spec-owner-context-with-comptime-fuel
                  (spec.spec-owner-context-new pools (& intern-state))
                  (tc.tc-job-state-comptime-fuel job-state))]
              [generated-result : spec.ResultGenProgramWithPaths
                (spec.gen-normalize-program-with-paths-and-pools-and-intern-state
                  (& program)
                  (& paths)
                  ""
                  owner-context)]
              (ast.ast-node-pool-context-publish-to-compat! pools)
              (intern.intern-compat-state-capture-from-globals!
                (&mut intern-state))
              (intern.intern-compat-state-install! (& intern-state))
              (match generated-result
                [(Err diag-box)
                  (tc.ResultCompilerTypecheckChecked.Err
                    (diag.compiler-diagnostic-list-box-single diag-box))]
                [(Ok generated generated-paths)
                  (let
                    [macro-result : tc.ResultMacroExpand
                      (tc.macro-expand-program-with-paths-and-pools-roots-cfg-with-load-state-and-job-state-and-intern-state
                        load-state
                        job-state
                        generated
                        generated-paths
                        pools
                        (& stdlib-roots)
                        (& source-root)
                        cfgs
                        (&mut intern-state))]
                    (intern.intern-compat-state-capture-from-globals!
                      (&mut intern-state))
                    (match macro-result
                      [(Err diag-box)
                        (tc.ResultCompilerTypecheckChecked.Err
                          (diag.compiler-diagnostic-list-box-single diag-box))]
                      [(Ok expanded expanded-paths)
                        (let
                          [checked-input : spec.ResultSpecProgramWithPaths
                            (cfg
                              (any
                                compiler-surface-producer
                                compiler-build-identity
                                embedded-stdlib-tlci)
                              (if (and
                                _capture-templates?
                                (spec.compiler-specialize-needed? (& expanded)))
                                (tli-package-specialize
                                  expanded
                                  expanded-paths
                                  pools
                                  (&mut intern-state)
                                  _templates
                                  job-state)
                                (Ok expanded expanded-paths))
                              (Ok expanded expanded-paths))]
                          (unsafe
                            (ast.ast-node-pool-context-install! pools))
                          (intern.intern-compat-state-install! (& intern-state))
                          (match checked-input
                            [(Err diag-box)
                              (tc.ResultCompilerTypecheckChecked.Err
                                (diag.compiler-diagnostic-list-box-single
                                  diag-box))]
                            [(Ok specialized specialized-paths)
                              (let
                                [_begin : unit
                                  (tc.tc-checked-expr-type-fact-recording-begin!)]
                                [source-names : intern.InternSourceNameSessionHandle
                                  (intern.intern-source-name-session-handle-from-state
                                    (& intern-state))]
                                [checked : tc.ResultCompilerTypecheckChecked
                                  (ffi_abi.ffi-abi-validate-checked-result
                                    (tc.tc-typecheck-specialized-program-with-selected-lowering
                                      load-state
                                      prefix-cache
                                      job-state
                                      (&mut specialized)
                                      specialized-paths
                                      stdlib-roots
                                      cache-scope
                                      pools
                                      source-names
                                      (&mut intern-state)
                                      true
                                      retain-global-call-effects))]
                                (tc.tc-checked-expr-type-fact-recording-end!)
                                checked)]))]))]))))])))

(define (tli-typecheck-for-extract-and-lower [request : api.TypecheckRequest])
  (:cold) : tc.ResultCompilerTypecheckChecked
  (let
    [templates : TliPackageTemplates (None)]
    (match request
      [(api.TypecheckRequest
          load-state
          prefix-cache
          job-state
          program
          paths
          stdlib-roots
          source-root
          cfgs
          cache-scope
          pools
          intern-state
          semantic-observer
          retain-global-call-effects
          clear-source-caches)
        (tli-typecheck-for-extract-and-lower-with-templates
          (api.TypecheckBorrowedRequest
            (&mut load-state)
            (& prefix-cache)
            job-state
            program
            paths
            stdlib-roots
            source-root
            cfgs
            cache-scope
            pools
            intern-state
            semantic-observer
            retain-global-call-effects
            clear-source-caches)
          false
          (&mut templates))])))

(cfg
  (any compiler-surface-producer compiler-build-identity embedded-stdlib-tlci)
  (defenum TliPackageTemplateExportResult
    (Ok)
    (Err String)))

(cfg
  (any compiler-surface-producer compiler-build-identity embedded-stdlib-tlci)
  (define (tli-extract-package-templates!
    [bundle : (&mut bundle tli.TliBundle)]
    [sources : (& (__tl_dyn-array TliSource))]
    [package-name : (& str)]
    [captured : (& TliPackageTemplates)]
    [pools : ast.AstNodePoolContext])
    (:cold) : TliPackageTemplateExportResult
    (match captured
      [(None) (Ok)]
      [(Expanded program paths table)
        (let
          [count : i64 (symbols.compiler-symbols-decl-count (& table))]
          [decl-paths : (__tl_dyn-array String)
            (match (& program)
              [(Program decls)
                (tc.tc-decl-paths-by-index decls (& paths) count)])]
          [modules : i64 (array-length bundle.modules)]
          [slots : str_map.Map (str_map.with-capacity modules)]
          [groups : (__tl_dyn-array ast.AstDeclList)
            (__tl_make-array ast.AstDeclList modules)]
          (for [slot (iterator.range 0 modules)]
            (str_map.insert-ref!
              (&mut slots)
              (string.copy (& (array-ref bundle.modules slot).name))
              slot)
            (set! (array-ref groups slot) (ast.ast-decl-list-new)))
          (for [index (iterator.range 0 count)]
            (match (symbols.compiler-symbols-decl-at-index (& table) index)
              [(Err _) unit]
              [(Ok decl)
                (when
                  (hydrate.tli-template-decl? (& decl))
                  (let
                    [path (& (array-ref decl-paths index))]
                    [origin : i64 (tli-extract-source-for-path sources path)]
                    (when
                      (>= origin 0)
                      (let
                        [owner : i64
                          (symbols.compiler-symbols-owner-module-id-at-index-or
                            (& table)
                            index
                            (symbols.compiler-symbol-root-module-id))]
                        [name : String
                          (if (symbols.compiler-symbol-root-module-id? owner)
                            (string.copy
                              (& (array-ref sources origin).module-name))
                            (tli-extract-module-name owner))]
                        [slot : i64 (str_map.get-value-or (& slots) name -1)]
                        (when
                          (< slot 0)
                          (return
                            (Err
                              "TLI comptime template has no package module record")))
                        (ast.ast-decl-list-push
                          (&mut (array-ref groups slot))
                          decl)))))]))
          (for [slot (iterator.range 0 modules)]
            (let
              [group (& (array-ref groups slot))]
              (when
                (> (ast.ast-decl-list-len group) 0)
                (match (hydrate.tli-template-encode
                  (& (array-ref bundle.modules slot))
                  package-name
                  (& bundle.compiler-build)
                  group
                  pools)
                  [(Err message) (return (Err message))]
                  [(Ok payload)
                    (set! (array-ref bundle.modules slot).templates payload)
                    (set!
                      (array-ref bundle.modules slot).flags
                      (bit-or
                        (array-ref bundle.modules slot).flags
                        tli.tli-module-has-templates))]))))
          (Ok))])))

(define (tli-partition-owner-slot
  [name-to-slot : (& str_map.Map)]
  [owner-name : (& str)])
  (:cold) : i64
  (let
    [direct : i64
      (str_map.get-value-or name-to-slot (string.copy owner-name) -1)]
    (if (>= direct 0)
      direct
      (if (> (string.string-length owner-name) 0)
        (let
          [canonical : String
            (load.compiler-load-canonical-module-id-from-path owner-name)]
          (str_map.get-value-or name-to-slot canonical -1))
        -1))))

;; The member stem of a final archive's provider SCC GROUP. Package module
;; names are dotted, so none sanitizes to it.
(define (tli-partition-providers-module [group : i64]) : String
  (if (= group 0)
    "stdlib-providers"
    (str_cat.str-cat "stdlib-providers-" (string.int->string group))))

;; The partition slot of code owned by SLOT. Unowned code is a source-stdlib
;; provider: a dependency archive drops it for its bin to re-link, while a
;; final archive emits it in one extra slot after its MODULES (#12395).
(define (tli-partition-emit-slot
  [slot : i64]
  [modules : i64]
  [embed-providers? : bool])
  (:cold) : i64
  (if (and (< slot 0) embed-providers?)
    modules
    slot))

(define (tli-partition-noexecstack-note)
  (:cold) : String
  "\n    .section .note.GNU-stack,\"\",@progbits\n")

(define (tli-partition-cross-module-tiny-helper?
  [blocks : (& ir.CompilerIrBlockList)])
  (:cold) : bool
  (match blocks
    [(ir.CompilerIrBlockList.Array block-seq)
      (if (> block-seq.len 4)
        false
        (let
          [total : i64 0]
          [ok : bool true]
          (for [bi (iterator.range 0 block-seq.len)]
            (when
              ok
              (match (& (array-ref block-seq.slots bi))
                [(ir.CompilerIrBlock.Block _ instrs)
                  (+= total (opt.opt-inline-seq-size instrs))
                  (if (> total 16)
                    (set! ok false)
                    (for [ii (iterator.range 0 instrs.len)]
                      (match (& (array-ref instrs.slots ii))
                        [(or (ir.CompilerIrInstr.Call _ _ _ _)
                             (ir.CompilerIrInstr.CallIndirect _)
                             (ir.CompilerIrInstr.CallIndirectC _)
                             (ir.CompilerIrInstr.TailCall _ _ _)
                             (ir.CompilerIrInstr.TailCallIndirect _ _ _))
                          (set! ok false)]
                        [_ unit])))])))
          ok))]))

(define (tli-partition-strings [items : (& strings.Vec)])
  (:cold) : (__tl_dyn-array String)
  (let
    [out : (__tl_dyn-array String) (__tl_make-array String (strings.len items))]
    (for [i (iterator.range 0 (strings.len items))]
      (set! (array-ref out i) (strings.get items i "")))
    out))

;; The runtime input fields, once each, of the SYMBOLS that name a source-stdlib
;; provider, `stdlib/<suffix>::<declared module>/<name>` (#11970).
(define (tli-partition-providers [symbols : (& strings.Vec)])
  (:cold) : strings.Vec
  (let
    [out (strings.new)]
    (for [symbol symbols]
      (when
        (and
          (hydrate.tli-hydrate-string-starts-with? symbol "stdlib/")
          (not (strings.contains? (& out) symbol)))
        (strings.push-ref! (&mut out) (string.copy symbol))))
    out))

(define (tli-partition-member-file
  [slot : i64]
  [module-name : (& str)]
  [is-stdlib? : bool])
  (:cold) : String
  (str_cat.str-cat
    (tli-partition-pad3 slot)
    (if is-stdlib?
      "-"
      "_")
    (tli-partition-sanitize-module-filename module-name)
    ".s"))

;; Append one module's TEXT to the archive's assembly file and digest.
(define (tli-partition-append-asm!
  [asm-path : (& str)]
  [asm-hash : (&mut sha.Sha256State)]
  [text : (& str)])
  (:cold) : TliPartitionStatus
  (let
    [len : i64 (string.string-length text)]
    [pos : i64 0]
    (while (< pos len)
      (let
        [nl : i64 (string.index-of-byte text pos (cast 10 : u8))]
        [end : i64
          (if (< nl 0)
            len
            (+ nl 1))]
        [line (string.substring-view text pos (- end pos))]
        [trim (string.trim-view line)]
        (set! pos end)
        (unless
          (or
            (string.is-string-prefix-at trim ".file " 0)
            (string.is-string-prefix-at trim ".cv_file " 0))
          (match (sha.update! asm-hash (byte_buf.str-as-bytes line))
            [(Sha256UpdateOk) unit]
            [_ (return (Err "cannot digest module assembly"))]))))
    (match (io.try-append-file asm-path (byte_buf.str-as-bytes text))
      [(OkIoUnit) (Ok)]
      [(ErrIoUnit error)
        (Err
          (str_cat.str-cat
            "cannot write module assembly: "
            (io.error-message error)))])))

(define (tli-partition-assemble-member!
  [asm-path : (& str)]
  [asm-hash : (&mut sha.Sha256State)]
  [line-tables? : bool]
  [build-ref : (& str)]
  [object-unit : (& mir_obj.MirObjectUnit)]
  [file-name : (& str)]
  [is-stdlib? : bool])
  (:cold) : ResultTliPartitionMember
  (let
    [member
      (TliPartitionMember
        (string.copy file-name)
        (try
          (mir_print.mir-object-unit-assemble-member-verified
            object-unit
            line-tables?
            build-ref))
        0
        "")]
    (when
      (> (string.string-length asm-path) 0)
      (let
        [printed : String (mir_print.mir-object-unit-print-asm object-unit)]
        [text : String
          (if (or
            object-unit.coff
            is-stdlib?
            (string.contains (& printed) ".note.GNU-stack"))
            printed
            (str_cat.str-cat printed (tli-partition-noexecstack-note)))]
        (match (tli-partition-append-asm! asm-path asm-hash (& text))
          [(Ok) unit]
          [(Err message) (return (Err message))])
        (set! member.asm-size (string.string-length (& text)))
        (set!
          member.asm-sha256
          (match (sha.digest (byte_buf.str-as-bytes (& text)))
            [(Sha256FinalizeOk digest) (sha.to-hex (& digest))]
            [_ (return (Err "cannot digest module assembly"))]))))
    (Ok member)))

;; The object unit lives in its own arena, which is gone before the next module.
(define (tli-partition-emit-module!
  [be-state-mod : be_state.CompilerBackendState]
  [pools : ast.AstNodePoolContext]
  [program : ir.CompilerIrProgram]
  [spans : ir.CompilerSourceSpans]
  [backend-target : be_state.CompilerBackendTarget]
  [backend-mode : be_state.CompilerBackendMode]
  [prof : profile_state.CompilerProfileState]
  [output : (&mut TliPartitionOutput)]
  [file-name : (& str)]
  [is-stdlib? : bool])
  (:cold) : ResultTliPartitionMember
  (let
    [caller-arena : arena.Arena (arena.current)]
    [mir-arena : arena.Arena (arena.make)]
    [mir-handle : i64 (arena.raw-handle mir-arena)]
    (unsafe
      (arena.set! mir-arena))
    (let
      [emitted
        (backend.compiler-backend-emit-program-mir-object-with-pools-and-crt-and-profile-state-backend-state
          be-state-mod
          pools
          program
          backend-target
          backend-mode
          spans
          false
          false
          prof)]
      (unsafe
        (arena.set! caller-arena))
      (backend.compiler-backend-state-reset-stream-home-arena!
        be-state-mod
        caller-arena)
      (let
        [result : ResultTliPartitionMember
          (match emitted
            [(Err diag-box)
              (Err
                (str_cat.str-cat
                  "tli-partition: backend failed for module "
                  (string.copy file-name)
                  ": "
                  (diag.compiler-diagnostic-render
                    (& (__tl-box-place diag-box)))))]
            [(Ok object-unit)
              (with-scratch
                (tli-partition-assemble-member!
                  (& output.asm-path)
                  (&mut output.asm-hash)
                  output.line-tables
                  (& output.build-ref)
                  (& object-unit)
                  file-name
                  is-stdlib?))])]
        (backend.compiler-backend-state-release-final-arenas! be-state-mod)
        (unsafe
          (arena.tl_arena_destroy mir-handle))
        result))))

;; Emit one archive member with a fresh backend state and append it to OUTPUT.
;; Package modules pass WITH-STARTUP-INITS?; provider SCC members leave it
;; false so only package members own `tl_library_init`.
(define (tli-partition-emit-member!
  [slot : i64]
  [module-name : (& str)]
  [program : ir.CompilerIrProgram]
  [spans : ir.CompilerSourceSpans]
  [representations : ir.CompilerIrRepresentationIndex]
  [pools : ast.AstNodePoolContext]
  [init-symbols : (& strings.Vec)]
  [with-startup-inits? : bool]
  [backend-target : be_state.CompilerBackendTarget]
  [backend-mode : be_state.CompilerBackendMode]
  [prof : profile_state.CompilerProfileState]
  [opt-level : i64]
  [is-stdlib? : bool]
  [output : (&mut TliPartitionOutput)])
  (:cold) : TliPartitionStatus
  (let
    [be-state : be_state.CompilerBackendState
      (be_state.compiler-backend-state-new
        (intern.intern-compat-state-capture-active))]
    (when
      with-startup-inits?
      (be_state.compiler-backend-state-set-startup-init-symbols!
        be-state
        (tli-partition-strings init-symbols)))
    (be_state.compiler-backend-state-set-opt-level! be-state opt-level)
    (be_state.compiler-backend-state-set-optimize-for-size!
      be-state
      (opt_level.opt-level-size? opt-level))
    (be_state.compiler-backend-state-set-representations-for-pools!
      be-state
      (& pools)
      representations)
    (let
      [file-name : String
        (tli-partition-member-file slot module-name is-stdlib?)]
      (match (tli-partition-emit-module!
        be-state
        pools
        program
        spans
        backend-target
        backend-mode
        prof
        output
        (& file-name)
        is-stdlib?)
        [(Ok member)
          (members.push-ref! (&mut output.members) member)
          (Ok)]
        [(Err message) (Err message)]))))

(define (tli-emit-partitioned-modules!
  [bundle : (&mut tli.TliBundle)]
  [tli-out : (& str)]
  [producer-identity : (& str)]
  [target-triple : (& str)]
  [whole-program : ir.CompilerIrProgram]
  [whole-spans : ir.CompilerSourceSpans]
  [lower-state : lower.CompilerLowerState]
  [pools : ast.AstNodePoolContext]
  [job : tc.TcJobState]
  [output : TliPartitionOutput]
  [backend-target : be_state.CompilerBackendTarget]
  [backend-mode : be_state.CompilerBackendMode]
  [windows? : bool]
  [opt-level : i64]
  [is-stdlib? : bool]
  [embed-providers? : bool]
  ;; The startup wrappers the program needs from prebuilt modules.
  [prebuilt-inits : (& (__tl_dyn-array String))])
  (:cold) : ResultTliPartitionedEmit
  (let
    [interns : intern.InternCompatState
      (lower.compiler-lower-state-interns lower-state)]
    [type-segment-bases : i64
      (ast.ast-node-pool-context-type-segment-bases (& pools))]
    [module-count : i64 (array-length bundle.modules)]
    [sorted-names : (__tl_dyn-array String)
      (__tl_make-array String module-count)]
    [name-to-slot : str_map.Map
      (str_map.with-capacity (+ (* module-count 2) 4))]
    [expected-inits : (__tl_dyn-array bool) (__tl_make-array bool module-count)]
    (intern.intern-compat-state-install! (& interns))
    (unsafe
      (ast.ast-node-pool-context-install! pools))
    (for [i (iterator.range 0 module-count)]
      (set!
        (array-ref sorted-names i)
        (string.copy (& (array-ref bundle.modules i).name))))
    (tli-partition-sort-strings! (&mut sorted-names))
    (for [i (iterator.range 0 module-count)]
      (str_map.insert-ref!
        (&mut name-to-slot)
        (string.copy (& (array-ref sorted-names i)))
        i))
    (for [i (iterator.range 0 module-count)]
      (let
        [slot : i64
          (str_map.get-value-or
            (& name-to-slot)
            (string.copy (& (array-ref bundle.modules i).name))
            -1)]
        (when (< slot 0) (return (Err "tli-partition: missing module slot")))
        (set!
          (array-ref expected-inits slot)
          (> (array-length (array-ref bundle.modules i).global-inits) 0))))
    (match whole-program
      [(ir.CompilerIrProgram.Program
          whole-globals
          whole-functions
          whole-externs
          _)
        (let
          [fn-count : i64 whole-functions.len]
          [gl-count : i64 whole-globals.len]
          [ex-count : i64 whole-externs.len]
          [fn-owners : (__tl_dyn-array i64) (__tl_make-array i64 fn-count)]
          [fn-skip : (__tl_dyn-array bool)
            (if (and windows? is-stdlib?)
              (tli-partition-windows-syscall-skip-mask (& whole-functions))
              (__tl_make-array bool fn-count))]
          [gl-owners : (__tl_dyn-array i64) (__tl_make-array i64 gl-count)]
          [provided-by-fn : i64_map.Map (i64_map.with-capacity 64)]
          [found-inits : (__tl_dyn-array bool)
            (__tl_make-array bool module-count)]
          ;; Each emitted module's startup wrapper, by module id and by index.
          [wrappers : i64_map.Map (i64_map.with-capacity 16)]
          [fn-wrapper : (__tl_dyn-array bool) (__tl_make-array bool fn-count)]
          (for [i (iterator.range 0 ex-count)]
            (match (& (array-ref whole-externs.slots i))
              [(ir.CompilerIrExtern.Extern name-id _ _ _ _ _ _ provided _ _ _ _)
                (when
                  provided
                  (i64_map.insert-ref!
                    (&mut provided-by-fn)
                    (ir.compiler-ir-symbol-id name-id)
                    i))]))
          (for [i (iterator.range 0 fn-count)]
            (match (& (array-ref whole-functions.slots i))
              [(ir.CompilerIrFunction.Function fn-name _ _ _ _ _ _)
                (let
                  [owner-id : i64
                    (lower.compiler-lower-state-function-owner-module-id
                      lower-state
                      fn-name)]
                  [owner-name : String
                    (if (>= owner-id 0)
                      (lower.lower-name-id-text lower-state owner-id)
                      "")]
                  [slot : i64
                    (tli-partition-owner-slot (& name-to-slot) (& owner-name))]
                  (when
                    (and (< slot 0) is-stdlib?)
                    (return
                      (Err
                        (str_cat.str-cat
                          "build-stdlib-sysroot: unowned function "
                          (ir.compiler-ir-symbol-text fn-name)
                          " (owner="
                          owner-name
                          ")"))))
                  (set!
                    (array-ref fn-owners i)
                    (tli-partition-emit-slot slot module-count embed-providers?))
                  (when
                    (and (>= owner-id 0) (>= (array-ref fn-owners i) 0))
                    (let
                      [fn-text : String (ir.compiler-ir-symbol-text fn-name)]
                      [expected-wrapper : String
                        (tli.tli-module-init-symbol
                          (&
                            (lower.compiler-lower-state-spmd-package-name
                              lower-state))
                          (&
                            (lower.lower-init-module-name lower-state owner-id)))]
                      (when
                        (string.eq (& fn-text) (& expected-wrapper))
                        (when
                          (array-ref fn-skip i)
                          (return
                            (Err
                              (str_cat.str-cat
                                "build-stdlib-sysroot: startup init uses Linux syscall on Windows: "
                                fn-text))))
                        (when
                          (>= slot 0)
                          (set! (array-ref found-inits slot) true))
                        (set! (array-ref fn-wrapper i) true)
                        (i64_map.insert-ref! (&mut wrappers) owner-id fn-name)))))]))
          (for [i (iterator.range 0 gl-count)]
            (match (& (array-ref whole-globals.slots i))
              [(ir.CompilerIrGlobal.Global gl-name _ _ _)
                (let
                  [owner-id : i64
                    (lower.compiler-lower-state-global-owner-module-id
                      lower-state
                      gl-name)]
                  [owner-name : String
                    (if (>= owner-id 0)
                      (lower.lower-name-id-text lower-state owner-id)
                      "")]
                  [slot : i64
                    (tli-partition-owner-slot (& name-to-slot) (& owner-name))]
                  (when
                    (and (< slot 0) is-stdlib?)
                    (return
                      (Err
                        (str_cat.str-cat
                          "build-stdlib-sysroot: unowned global "
                          (ir.compiler-ir-symbol-text gl-name)
                          " (owner="
                          owner-name
                          ")"))))
                  (set!
                    (array-ref gl-owners i)
                    (tli-partition-emit-slot slot module-count embed-providers?)))]))
          (for [m (iterator.range 0 module-count)]
            (when
              (!= (array-ref expected-inits m) (array-ref found-inits m))
              (return
                (Err
                  (str_cat.str-cat
                    "tli-partition: .tli and archive disagree on startup init for module "
                    (string.copy (& (array-ref sorted-names m))))))))
          ;; Precompute cross-module extern descriptors for all functions and
          ;; globals.
          (let
            [provider-groups : i64
              (if embed-providers?
                (begin
                  (tli-partition-drop-unreached-providers!
                    (&mut fn-owners)
                    (&mut gl-owners)
                    (& whole-functions)
                    (& whole-globals)
                    module-count
                    lower-state
                    (& wrappers)
                    windows?
                    (& provided-by-fn)
                    (& whole-externs)
                    (&mut interns))
                  (tli-partition-assign-provider-groups!
                    (&mut fn-owners)
                    (&mut gl-owners)
                    (& whole-functions)
                    (& whole-globals)
                    module-count
                    lower-state
                    (& wrappers)))
                0)]
            [init-symbols : strings.Vec (strings.new)]
            [fn-cross-externs : (__tl_dyn-array ir.CompilerIrExtern)
              (__tl_make-array ir.CompilerIrExtern fn-count)]
            [gl-cross-externs : (__tl_dyn-array ir.CompilerIrExtern)
              (__tl_make-array ir.CompilerIrExtern gl-count)]
            [fn-link-syms : (__tl_dyn-array String)
              (__tl_make-array String fn-count)]
            [gl-link-syms : (__tl_dyn-array String)
              (__tl_make-array String gl-count)]
            [provider-slot-of-symbol : i64_map.Map
              (let
                [out : i64_map.Map (i64_map.with-capacity 128)]
                (for [i (iterator.range 0 fn-count)]
                  (when
                    (>= (array-ref fn-owners i) module-count)
                    (match (& (array-ref whole-functions.slots i))
                      [(ir.CompilerIrFunction.Function name _ _ _ _ _ _)
                        (i64_map.insert-ref!
                          (&mut out)
                          (ir.compiler-ir-symbol-id name)
                          (array-ref fn-owners i))])))
                (for [i (iterator.range 0 gl-count)]
                  (when
                    (>= (array-ref gl-owners i) module-count)
                    (match (& (array-ref whole-globals.slots i))
                      [(ir.CompilerIrGlobal.Global name _ _ _)
                        (i64_map.insert-ref!
                          (&mut out)
                          (ir.compiler-ir-symbol-id name)
                          (array-ref gl-owners i))])))
                out)]
            [fn-origin-by-sym : i64_map.Map
              (let
                [out : i64_map.Map (i64_map.with-capacity fn-count)]
                (for [i (iterator.range 0 fn-count)]
                  (match (& (array-ref whole-functions.slots i))
                    [(ir.CompilerIrFunction.Function name _ _ _ _ _ _)
                      (i64_map.insert-ref!
                        (&mut out)
                        (ir.compiler-ir-symbol-id name)
                        i)]))
                out)]
            [gl-origin-by-sym : i64_map.Map
              (let
                [out : i64_map.Map (i64_map.with-capacity gl-count)]
                (for [i (iterator.range 0 gl-count)]
                  (match (& (array-ref whole-globals.slots i))
                    [(ir.CompilerIrGlobal.Global name _ _ _)
                      (i64_map.insert-ref!
                        (&mut out)
                        (ir.compiler-ir-symbol-id name)
                        i)]))
                out)]
            [base-reps : ir.CompilerIrRepresentationIndex
              (lower.lower-representation-index-from-layouts
                type-segment-bases
                job
                (ir.compiler-ir-representation-index-empty))]
            ;; Unowned kept references and stdlib imports name its providers.
            [provider-symbols : strings.Vec (strings.new)]
            [skipped-modules : i64 0]
            (for [i (iterator.range 0 fn-count)]
              (match (& (array-ref whole-functions.slots i))
                [(ir.CompilerIrFunction.Function
                    fn-name
                    fn-params
                    fn-ret
                    _
                    _
                    _
                    cold?)
                  (let
                    [fn-name-str : String (ir.compiler-ir-symbol-text fn-name)]
                    [fn-sig : ast.AstType
                      (tli-partition-fn-physical-signature
                        pools
                        fn-params
                        fn-ret)]
                    [link-sym-str : String
                      (tli-partition-function-link-symbol
                        windows?
                        (& provided-by-fn)
                        (& whole-externs)
                        (& interns)
                        (ir.compiler-ir-symbol-id fn-name)
                        (string.copy (& fn-name-str)))]
                    [link-sym-id : i64
                      (tli-partition-intern-symbol!
                        (&mut interns)
                        (string.copy (& link-sym-str)))]
                    (set! (array-ref fn-link-syms i) link-sym-str)
                    (set!
                      (array-ref fn-cross-externs i)
                      (ir.CompilerIrExtern.Extern
                        fn-name
                        fn-name
                        fn-name-str
                        fn-sig
                        (ast.AstExternAbi.TypeLisp)
                        link-sym-id
                        (ast.ast-extern-link-input-list-new)
                        false
                        (ir.CompilerIrReturnStorage.None)
                        false
                        (ir.CompilerIrGlobalStorage.Word)
                        cold?)))]))
            (for [i (iterator.range 0 gl-count)]
              (match (& (array-ref whole-globals.slots i))
                [(ir.CompilerIrGlobal.Global gl-name gl-ty _ gl-storage)
                  (let
                    [gl-name-str : String (ir.compiler-ir-symbol-text gl-name)]
                    [link-sym-str : String
                      (be_state.compiler-backend-user-symbol-uncached
                        (string.copy (& gl-name-str)))]
                    [link-sym-id : i64
                      (tli-partition-intern-symbol!
                        (&mut interns)
                        (string.copy (& link-sym-str)))]
                    (set! (array-ref gl-link-syms i) link-sym-str)
                    (set!
                      (array-ref gl-cross-externs i)
                      (ir.CompilerIrExtern.Extern
                        gl-name
                        gl-name
                        gl-name-str
                        (ir.compiler-ir-clone-type pools gl-ty)
                        (ast.AstExternAbi.TypeLisp)
                        link-sym-id
                        (ast.ast-extern-link-input-list-new)
                        false
                        (ir.CompilerIrReturnStorage.None)
                        false
                        ;; Another module reads this cell; an inline one is
                        ;; read by address.
                        (ir.compiler-ir-global-storage-clone (& gl-storage))
                        false)))]))
            ;; The stdlib sysroot attaches v3 compact_ir + packed optimizer
            ;; summaries, pins module digests, verifies, and writes its `.tli`
            ;; here. Package builders write their own `.tli` (no `compact_ir`).
            (when
              (> (string.string-length tli-out) 0)
              (compact_ir.tli-attach-compact-ir!
                bundle
                pools
                (& interns)
                (& whole-globals)
                (& whole-functions)
                (& whole-externs)
                (& whole-spans)
                (& fn-skip)
                (& fn-link-syms)
                (& gl-link-syms))
              (try (tli-extract-pin-imports! bundle))
              (let
                [encoded : (__tl_dyn-array u8) (codec.tli-encode-bundle bundle)]
                (match (codec.tli-decode-directory-for
                  (& encoded)
                  producer-identity
                  target-triple
                  codec.TliTrust.Verify)
                  [(Err fail) (return (Err fail.message))]
                  [(Ok dir)
                    (when
                      (!=
                        (array-length dir.entries)
                        (array-length bundle.modules))
                      (return (Err "TLI directory count mismatch")))])
                (let
                  [encoded-buf : byte_buf.ByteBuf (byte_buf.from-array encoded)]
                  (match (io.try-write-file
                    tli-out
                    (byte_buf.as-bytes (& encoded-buf)))
                    [(OkIoUnit) unit]
                    [(ErrIoUnit _)
                      (return
                        (Err
                          (str_cat.str-cat
                            "cannot write stdlib.tli: "
                            (string.copy tli-out))))]))))
            ;; What a C program that enters the library must run (#12406). No
            ;; prebuilt module imports a source one, and lowering puts each source
            ;; module after its imports.
            (when
              embed-providers?
              (for [i (iterator.range 0 (array-length prebuilt-inits))]
                (strings.push-ref!
                  (&mut init-symbols)
                  (string.copy (& (array-ref prebuilt-inits i)))))
              (for [i (iterator.range 0 fn-count)]
                (match (& (array-ref whole-functions.slots i))
                  [(ir.CompilerIrFunction.Function name _ _ _ _ _ _)
                    (when
                      (and
                        (array-ref fn-wrapper i)
                        (>= (array-ref fn-owners i) 0))
                      (strings.push-ref!
                        (&mut init-symbols)
                        (be_state.compiler-backend-user-symbol-uncached
                          (ir.compiler-ir-symbol-text name))))])))
            ;; Emit each non-empty module independently, then any embedded
            ;; providers.
            (for [m
              (iterator.range
                0
                (+
                  module-count
                  (if (> provider-groups 0)
                    1
                    0)))]
              (let
                [combined-providers? : bool
                  (and (> provider-groups 0) (= m module-count))]
                [mod-name : String
                  (if (< m module-count)
                    (string.copy (& (array-ref sorted-names m)))
                    (tli-partition-providers-module (- m module-count)))]
                ;; The backend keeps crypto code in its fixed -O2 shape, so
                ;; the -Os sysroot archive only lists such a member, without
                ;; an object, and the builder reuses the other archive's.
                [shared? : bool
                  (and
                    (not combined-providers?)
                    is-stdlib?
                    (opt_level.opt-level-size? opt-level)
                    (mir_shrink.crypto-symbol?
                      (&
                        (be_state.compiler-backend-user-symbol-uncached
                          (string.copy (& mod-name))))))]
                [g-builder : ir.CompilerIrGlobalBuilder
                  (ir.compiler-ir-global-builder-with-capacity 16)]
                [f-builder : ir.CompilerIrFunctionBuilder
                  (ir.compiler-ir-function-builder-with-capacity 32)]
                (for [i (iterator.range 0 gl-count)]
                  (when
                    (if combined-providers?
                      (>= (array-ref gl-owners i) module-count)
                      (= (array-ref gl-owners i) m))
                    (ir.compiler-ir-global-builder-push!
                      (&mut g-builder)
                      (ir.compiler-ir-clone-global
                        pools
                        (& (array-ref whole-globals.slots i))))))
                (for [i (iterator.range 0 fn-count)]
                  (when
                    (and
                      (if combined-providers?
                        (>= (array-ref fn-owners i) module-count)
                        (= (array-ref fn-owners i) m))
                      (not (array-ref fn-skip i)))
                    (ir.compiler-ir-function-builder-push!
                      (&mut f-builder)
                      (ir.compiler-ir-clone-function
                        pools
                        (& (array-ref whole-functions.slots i))))))
                (if (or (= (+ g-builder.len f-builder.len) 0) shared?)
                  (if (= (+ g-builder.len f-builder.len) 0)
                    (+= skipped-modules 1)
                    (members.push-ref!
                      (&mut output.members)
                      (TliPartitionMember
                        (tli-partition-member-file m (& mod-name) is-stdlib?)
                        (archive.Object "" (archive.empty-summary))
                        0
                        "")))
                  (let
                    [init-globals : ir.CompilerIrGlobalSeq
                      (ir.compiler-ir-global-builder-snapshot-seq (& g-builder))]
                    [init-functions : ir.CompilerIrFunctionSeq
                      (ir.compiler-ir-function-builder-snapshot (& f-builder))]
                    [init-refs : TliPartitionModuleRefs
                      (tli-partition-collect-module-refs
                        (& init-globals)
                        (& init-functions))]
                    [cross-avail : i64_map.Map (i64_map.with-capacity 64)]
                    ;; At O2, attach small call-free cross-module `compact_ir`
                    ;; helpers (`<= 16` instrs, `<= 4` blocks) with
                    ;; `body-available = true` so `libstdlib.a` modules inline
                    ;; trivial accessors (e.g. `string.string-length` inside
                    ;; `formatter-write-raw-at!`) without bloating cold paths
                    ;; or altering cross-module call boundaries.
                    [_cross-hydrate : unit
                      (when
                        (and is-stdlib? (>= opt-level 2))
                        (for [i (iterator.range 0 fn-count)]
                          (when
                            (and
                              (!= (array-ref fn-owners i) m)
                              (not (array-ref fn-skip i)))
                            (match (& (array-ref whole-functions.slots i))
                              [(ir.CompilerIrFunction.Function
                                  fn-name
                                  _
                                  _
                                  _
                                  fn-blocks
                                  _
                                  _)
                                (when
                                  (and
                                    (tli-partition-module-refs-contains?
                                      (& init-refs)
                                      fn-name)
                                    (opt.opt-inline-compact-ir-eligible?
                                      (& (array-ref whole-functions.slots i)))
                                    (tli-partition-cross-module-tiny-helper?
                                      (& fn-blocks)))
                                  (i64_map.insert-ref! (&mut cross-avail) i 1)
                                  (ir.compiler-ir-function-builder-push!
                                    (&mut f-builder)
                                    (ir.compiler-ir-clone-function
                                      pools
                                      (& (array-ref whole-functions.slots i)))))]))))]
                    [mod-functions : ir.CompilerIrFunctionSeq
                      (ir.compiler-ir-function-builder-snapshot (& f-builder))]
                    [refs : TliPartitionModuleRefs
                      (if (= cross-avail.len 0)
                        init-refs
                        (tli-partition-collect-module-refs
                          (& init-globals)
                          (& mod-functions)))]
                    ;; A library does not load the runtime prelude, but its
                    ;; lowered C-ABI helper calls still name the runtime
                    ;; function consumer binaries must link (#12949).
                    [_runtime-provider-symbols : unit
                      (for [at
                        (iterator.range 0 (i64_map.iter-end (& refs.refs)))]
                        (match (i64_map.entry-at (& refs.refs) at)
                          [(EntrySome symbol-id _)
                            (let
                              [text : String
                                (ir.compiler-ir-symbol-text symbol-id)]
                              [leaf : String
                                (tli-partition-runtime-prelude-helper-leaf
                                  (& text))]
                              (when
                                (and
                                  (> (string.string-length (& leaf)) 0)
                                  (not
                                    (tli-partition-function-link-exists?
                                      (& fn-link-syms)
                                      (& text))))
                                (strings.push-ref!
                                  (&mut provider-symbols)
                                  (str_cat.str-cat
                                    (string.copy
                                      (&
                                        load.compiler-load-runtime-prelude-path))
                                    "::stdlib.runtime/"
                                    leaf))))]
                          [_ unit]))]
                    [e-builder : ir.CompilerIrExternBuilder
                      (ir.compiler-ir-extern-builder-with-capacity 64)]
                    [added-externs : i64_map.Map (i64_map.with-capacity 128)]
                    ;; 1. Keep provided externs owned by this module.
                    (for [i (iterator.range 0 fn-count)]
                      (when
                        (and
                          (if combined-providers?
                            (>= (array-ref fn-owners i) module-count)
                            (= (array-ref fn-owners i) m))
                          (not (array-ref fn-skip i)))
                        (match (& (array-ref whole-functions.slots i))
                          [(ir.CompilerIrFunction.Function fn-name _ _ _ _ _ _)
                            (let
                              [pidx : i64
                                (i64_map.get-value-or
                                  (& provided-by-fn)
                                  (ir.compiler-ir-symbol-id fn-name)
                                  -1)]
                              (when
                                (>= pidx 0)
                                (i64_map.insert-ref!
                                  (&mut added-externs)
                                  (ir.compiler-ir-symbol-id fn-name)
                                  1)
                                (ir.compiler-ir-extern-builder-push!
                                  (&mut e-builder)
                                  (ir.compiler-ir-clone-extern
                                    pools
                                    (& (array-ref whole-externs.slots pidx))))))])))
                    ;; 2. Keep referenced base non-provided externs (e.g. C FFI).
                    (for [i (iterator.range 0 ex-count)]
                      (match (& (array-ref whole-externs.slots i))
                        [(ir.CompilerIrExtern.Extern
                            name-id
                            src-id
                            _
                            _
                            _
                            link-id
                            _
                            provided
                            _
                            _
                            _
                            _)
                          (when
                            (and
                              (not provided)
                              (not
                                (i64_map.contains?
                                  (& added-externs)
                                  (ir.compiler-ir-symbol-id name-id)))
                              (or
                                (tli-partition-module-refs-contains?
                                  (& refs)
                                  name-id)
                                (tli-partition-module-refs-contains?
                                  (& refs)
                                  src-id)
                                (tli-partition-module-refs-contains?
                                  (& refs)
                                  link-id)))
                            (i64_map.insert-ref!
                              (&mut added-externs)
                              (ir.compiler-ir-symbol-id name-id)
                              1)
                            (ir.compiler-ir-extern-builder-push!
                              (&mut e-builder)
                              (ir.compiler-ir-clone-extern
                                pools
                                (& (array-ref whole-externs.slots i)))))]))
                    ;; 3. Other modules' functions referenced by this module.
                    (for [i (iterator.range 0 fn-count)]
                      (when
                        (if combined-providers?
                          (< (array-ref fn-owners i) module-count)
                          (!= (array-ref fn-owners i) m))
                        (match (& (array-ref whole-functions.slots i))
                          [(ir.CompilerIrFunction.Function fn-name _ _ _ _ _ _)
                            (let
                              [fid : i64 (ir.compiler-ir-symbol-id fn-name)]
                              [link-id : i64
                                (match (& (array-ref fn-cross-externs i))
                                  [(ir.CompilerIrExtern.Extern
                                      _
                                      _
                                      _
                                      _
                                      _
                                      link
                                      _
                                      _
                                      _
                                      _
                                      _
                                      _)
                                    link])]
                              (when
                                (and
                                  (or
                                    (tli-partition-module-refs-contains?
                                      (& refs)
                                      fn-name)
                                    (tli-partition-module-refs-contains?
                                      (& refs)
                                      link-id))
                                  (not
                                    (i64_map.contains? (& added-externs) fid)))
                                (i64_map.insert-ref! (&mut added-externs) fid 1)
                                (when
                                  (< (array-ref fn-owners i) 0)
                                  (strings.push-ref!
                                    (&mut provider-symbols)
                                    (ir.compiler-ir-symbol-text fn-name)))
                                (let
                                  [cloned-ext : ir.CompilerIrExtern
                                    (ir.compiler-ir-clone-extern
                                      pools
                                      (& (array-ref fn-cross-externs i)))]
                                  (if (i64_map.contains? (& cross-avail) i)
                                    (match cloned-ext
                                      [(ir.CompilerIrExtern.Extern
                                          en
                                          es
                                          enm
                                          ety
                                          eabi
                                          elink
                                          elinks
                                          eprov
                                          estor
                                          _
                                          ecell
                                          cold?)
                                        (ir.compiler-ir-extern-builder-push!
                                          (&mut e-builder)
                                          (ir.CompilerIrExtern.Extern
                                            en
                                            es
                                            enm
                                            ety
                                            eabi
                                            elink
                                            elinks
                                            eprov
                                            estor
                                            true
                                            ecell
                                            cold?))])
                                    (ir.compiler-ir-extern-builder-push!
                                      (&mut e-builder)
                                      cloned-ext)))))])))
                    ;; 4. Other modules' globals referenced by this module.
                    (for [i (iterator.range 0 gl-count)]
                      (when
                        (if combined-providers?
                          (< (array-ref gl-owners i) module-count)
                          (!= (array-ref gl-owners i) m))
                        (match (& (array-ref whole-globals.slots i))
                          [(ir.CompilerIrGlobal.Global gl-name _ _ _)
                            (let
                              [gid : i64 (ir.compiler-ir-symbol-id gl-name)]
                              (when
                                (and
                                  (tli-partition-module-refs-contains?
                                    (& refs)
                                    gl-name)
                                  (not
                                    (i64_map.contains? (& added-externs) gid)))
                                (i64_map.insert-ref! (&mut added-externs) gid 1)
                                (when
                                  (< (array-ref gl-owners i) 0)
                                  (strings.push-ref!
                                    (&mut provider-symbols)
                                    (ir.compiler-ir-symbol-text gl-name)))
                                (ir.compiler-ir-extern-builder-push!
                                  (&mut e-builder)
                                  (ir.compiler-ir-clone-extern
                                    pools
                                    (& (array-ref gl-cross-externs i))))))])))
                    (let
                      [mod-globals : ir.CompilerIrGlobalSeq
                        (ir.compiler-ir-global-builder-snapshot-seq
                          (& g-builder))]
                      [mod-externs : ir.CompilerIrExternSeq
                        (ir.compiler-ir-extern-builder-snapshot-seq
                          (& e-builder))]
                      [claims : ir.CompilerIrReturnStorageIndex
                        (ir.compiler-ir-return-storage-index-claims
                          type-segment-bases
                          (ir.compiler-ir-type-pool-count pools)
                          (& mod-functions)
                          (& mod-externs))]
                      [authority : ir.CompilerIrReturnStorageAuthority
                        (ir.compiler-ir-return-storage-authority-capture
                          pools
                          (& interns)
                          (if windows?
                            1
                            0)
                          claims)]
                      [mod-program : ir.CompilerIrProgram
                        (ir.CompilerIrProgram.Program
                          mod-globals
                          mod-functions
                          mod-externs
                          authority)]
                      [prof : profile_state.CompilerProfileState
                        (profile_state.compiler-profile-state-new)]
                      [mod-reps : ir.CompilerIrRepresentationIndex
                        (ir.compiler-ir-representation-index-with-authority
                          pools
                          (& interns)
                          (if windows?
                            1
                            0)
                          (& mod-program)
                          (ir.compiler-ir-clone-representation-index
                            pools
                            (& base-reps)))]
                      (match (opt.optimize-program-with-representations
                        mod-program
                        (ir.compiler-source-spans-escape (& whole-spans))
                        (opt.OptimizeRequest
                          pools
                          (intern.intern-compat-state-capture-active)
                          opt-level
                          prof
                          (opt.OptInputRetirement.Retain)
                          (__tl_make-array i64 0)
                          (opt.opt-external-summaries-empty)
                          true)
                        (& mod-reps))
                        [(opt.CompilerOptimizedProgram.Program
                            opt-program
                            opt-spans)
                          (if combined-providers?
                            (match (& opt-program)
                              [(ir.CompilerIrProgram.Program
                                  opt-globals
                                  opt-functions
                                  opt-externs
                                  _)
                                (let
                                  [global-groups : (__tl_dyn-array i64)
                                    (__tl_make-array i64 opt-globals.len)]
                                  [function-groups : (__tl_dyn-array i64)
                                    (__tl_make-array i64 opt-functions.len)]
                                  [provided-extern-groups : (__tl_dyn-array i64)
                                    (__tl_make-array i64 opt-externs.len)]
                                  [non-provided-externs : ir.CompilerIrLane
                                    (ir.ir-lane-empty)]
                                  (for [gi (iterator.range 0 opt-globals.len)]
                                    (set!
                                      (array-ref global-groups gi)
                                      (match (&
                                        (array-ref opt-globals.slots gi))
                                        [(ir.CompilerIrGlobal.Global
                                            gl-name
                                            _
                                            _
                                            _)
                                          (tli-partition-provider-group-of
                                            (& provider-slot-of-symbol)
                                            module-count
                                            provider-groups
                                            (ir.compiler-ir-symbol-id gl-name))])))
                                  (for [fi (iterator.range 0 opt-functions.len)]
                                    (set!
                                      (array-ref function-groups fi)
                                      (match (&
                                        (array-ref opt-functions.slots fi))
                                        [(ir.CompilerIrFunction.Function
                                            fn-name
                                            _
                                            _
                                            _
                                            _
                                            _
                                            _)
                                          (tli-partition-provider-group-of
                                            (& provider-slot-of-symbol)
                                            module-count
                                            provider-groups
                                            (ir.compiler-ir-symbol-id fn-name))])))
                                  (for [ei (iterator.range 0 opt-externs.len)]
                                    (match (& (array-ref opt-externs.slots ei))
                                      [(ir.CompilerIrExtern.Extern
                                          name-id
                                          src-id
                                          _
                                          _
                                          _
                                          link-id
                                          _
                                          provided
                                          _
                                          _
                                          _
                                          _)
                                        (if provided
                                          (set!
                                            (array-ref
                                              provided-extern-groups
                                              ei)
                                            (tli-partition-provider-group-of
                                              (& provider-slot-of-symbol)
                                              module-count
                                              provider-groups
                                              name-id))
                                          (begin
                                            (set!
                                              (array-ref
                                                provided-extern-groups
                                                ei)
                                              -1)
                                            (let
                                              [nid : i64
                                                (ir.compiler-ir-symbol-id
                                                  name-id)]
                                              (when
                                                (<
                                                  (ir.ir-lane-find
                                                    (& non-provided-externs)
                                                    nid)
                                                  0)
                                                (ir.ir-lane-set!
                                                  (&mut non-provided-externs)
                                                  nid
                                                  ei))
                                              (when
                                                (and
                                                  (!= src-id name-id)
                                                  (<
                                                    (ir.ir-lane-find
                                                      (& non-provided-externs)
                                                      src-id)
                                                    0))
                                                (ir.ir-lane-set!
                                                  (&mut non-provided-externs)
                                                  src-id
                                                  ei))
                                              (when
                                                (and
                                                  (!= link-id name-id)
                                                  (!= link-id src-id)
                                                  (<
                                                    (ir.ir-lane-find
                                                      (& non-provided-externs)
                                                      link-id)
                                                    0))
                                                (ir.ir-lane-set!
                                                  (&mut non-provided-externs)
                                                  link-id
                                                  ei)))))]))
                                  (let
                                    [global-buckets : TliPartitionGroupBuckets
                                      (tli-partition-group-buckets
                                        (& global-groups)
                                        provider-groups)]
                                    [function-buckets : TliPartitionGroupBuckets
                                      (tli-partition-group-buckets
                                        (& function-groups)
                                        provider-groups)]
                                    [provided-extern-buckets : TliPartitionGroupBuckets
                                      (tli-partition-group-buckets
                                        (& provided-extern-groups)
                                        provider-groups)]
                                    (for [group
                                      (iterator.range 0 provider-groups)]
                                      (let
                                        [group-slot : i64
                                          (+ module-count group)]
                                        [group-mod-name : String
                                          (tli-partition-providers-module group)]
                                        [group-g-builder : ir.CompilerIrGlobalBuilder
                                          (ir.compiler-ir-global-builder-with-capacity
                                            16)]
                                        [group-f-builder : ir.CompilerIrFunctionBuilder
                                          (ir.compiler-ir-function-builder-with-capacity
                                            32)]
                                        (for [at
                                          (iterator.range
                                            (array-ref
                                              global-buckets.offsets
                                              group)
                                            (array-ref
                                              global-buckets.offsets
                                              (+ group 1)))]
                                          (let
                                            [gi : i64
                                              (array-ref
                                                global-buckets.items
                                                at)]
                                            (ir.compiler-ir-global-builder-push!
                                              (&mut group-g-builder)
                                              (ir.compiler-ir-clone-global
                                                pools
                                                (&
                                                  (array-ref
                                                    opt-globals.slots
                                                    gi))))))
                                        (for [at
                                          (iterator.range
                                            (array-ref
                                              function-buckets.offsets
                                              group)
                                            (array-ref
                                              function-buckets.offsets
                                              (+ group 1)))]
                                          (let
                                            [fi : i64
                                              (array-ref
                                                function-buckets.items
                                                at)]
                                            (ir.compiler-ir-function-builder-push!
                                              (&mut group-f-builder)
                                              (ir.compiler-ir-clone-function
                                                pools
                                                (&
                                                  (array-ref
                                                    opt-functions.slots
                                                    fi))))))
                                        (let
                                          [group-globals : ir.CompilerIrGlobalSeq
                                            (ir.compiler-ir-global-builder-snapshot-seq
                                              (& group-g-builder))]
                                          [group-functions : ir.CompilerIrFunctionSeq
                                            (ir.compiler-ir-function-builder-snapshot
                                              (& group-f-builder))]
                                          [group-refs : TliPartitionModuleRefs
                                            (tli-partition-collect-module-refs
                                              (& group-globals)
                                              (& group-functions))]
                                          [group-e-builder : ir.CompilerIrExternBuilder
                                            (ir.compiler-ir-extern-builder-with-capacity
                                              64)]
                                          [group-added-externs : i64_map.Map
                                            (i64_map.with-capacity 128)]
                                          (for [bi
                                            (iterator.range
                                              (array-ref
                                                provided-extern-buckets.offsets
                                                group)
                                              (array-ref
                                                provided-extern-buckets.offsets
                                                (+ group 1)))]
                                            (let
                                              [ei : i64
                                                (array-ref
                                                  provided-extern-buckets.items
                                                  bi)]
                                              (match (&
                                                (array-ref opt-externs.slots ei))
                                                [(ir.CompilerIrExtern.Extern
                                                    name-id
                                                    _
                                                    _
                                                    _
                                                    _
                                                    _
                                                    _
                                                    _
                                                    _
                                                    _
                                                    _
                                                    _)
                                                  (let
                                                    [nid : i64
                                                      (ir.compiler-ir-symbol-id
                                                        name-id)]
                                                    (unless
                                                      (i64_map.contains?
                                                        (& group-added-externs)
                                                        nid)
                                                      (i64_map.insert-ref!
                                                        (&mut
                                                          group-added-externs)
                                                        nid
                                                        1)
                                                      (ir.compiler-ir-extern-builder-push!
                                                        (&mut group-e-builder)
                                                        (ir.compiler-ir-clone-extern
                                                          pools
                                                          (&
                                                            (array-ref
                                                              opt-externs.slots
                                                              ei))))))])))
                                          (for [at
                                            (iterator.range
                                              0
                                              (i64_map.iter-end
                                                (& group-refs.refs)))]
                                            (match (i64_map.entry-at
                                              (& group-refs.refs)
                                              at)
                                              [(EntrySome symbol-id _)
                                                (let
                                                  [ei : i64
                                                    (ir.ir-lane-find
                                                      (& non-provided-externs)
                                                      symbol-id)]
                                                  (when
                                                    (>= ei 0)
                                                    (match (&
                                                      (array-ref
                                                        opt-externs.slots
                                                        ei))
                                                      [(ir.CompilerIrExtern.Extern
                                                          name-id
                                                          _
                                                          _
                                                          _
                                                          _
                                                          _
                                                          _
                                                          _
                                                          _
                                                          _
                                                          _
                                                          _)
                                                        (let
                                                          [nid : i64
                                                            (ir.compiler-ir-symbol-id
                                                              name-id)]
                                                          (unless
                                                            (i64_map.contains?
                                                              (&
                                                                group-added-externs)
                                                              nid)
                                                            (i64_map.insert-ref!
                                                              (&mut
                                                                group-added-externs)
                                                              nid
                                                              1)
                                                            (ir.compiler-ir-extern-builder-push!
                                                              (&mut
                                                                group-e-builder)
                                                              (ir.compiler-ir-clone-extern
                                                                pools
                                                                (&
                                                                  (array-ref
                                                                    opt-externs.slots
                                                                    ei))))))])))]
                                              [_ unit]))
                                          (for [at
                                            (iterator.range
                                              0
                                              (i64_map.iter-end
                                                (& group-refs.refs)))]
                                            (match (i64_map.entry-at
                                              (& group-refs.refs)
                                              at)
                                              [(EntrySome symbol-id _)
                                                (let
                                                  [slot : i64
                                                    (i64_map.get-value-or
                                                      (&
                                                        provider-slot-of-symbol)
                                                      symbol-id
                                                      -1)]
                                                  (when
                                                    (and
                                                      (>= slot module-count)
                                                      (!= slot group-slot)
                                                      (not
                                                        (i64_map.contains?
                                                          (&
                                                            group-added-externs)
                                                          symbol-id)))
                                                    (let
                                                      [fn-idx : i64
                                                        (i64_map.get-value-or
                                                          (& fn-origin-by-sym)
                                                          symbol-id
                                                          -1)]
                                                      (if (>= fn-idx 0)
                                                        (begin
                                                          (i64_map.insert-ref!
                                                            (&mut
                                                              group-added-externs)
                                                            symbol-id
                                                            1)
                                                          (ir.compiler-ir-extern-builder-push!
                                                            (&mut
                                                              group-e-builder)
                                                            (ir.compiler-ir-clone-extern
                                                              pools
                                                              (&
                                                                (array-ref
                                                                  fn-cross-externs
                                                                  fn-idx)))))
                                                        (let
                                                          [gl-idx : i64
                                                            (i64_map.get-value-or
                                                              (&
                                                                gl-origin-by-sym)
                                                              symbol-id
                                                              -1)]
                                                          (when
                                                            (>= gl-idx 0)
                                                            (i64_map.insert-ref!
                                                              (&mut
                                                                group-added-externs)
                                                              symbol-id
                                                              1)
                                                            (ir.compiler-ir-extern-builder-push!
                                                              (&mut
                                                                group-e-builder)
                                                              (ir.compiler-ir-clone-extern
                                                                pools
                                                                (&
                                                                  (array-ref
                                                                    gl-cross-externs
                                                                    gl-idx))))))))))]
                                              [_ unit]))
                                          (let
                                            [group-externs : ir.CompilerIrExternSeq
                                              (ir.compiler-ir-extern-builder-snapshot-seq
                                                (& group-e-builder))]
                                            [group-claims : ir.CompilerIrReturnStorageIndex
                                              (ir.compiler-ir-return-storage-index-claims
                                                type-segment-bases
                                                (ir.compiler-ir-type-pool-count
                                                  pools)
                                                (& group-functions)
                                                (& group-externs))]
                                            [group-authority : ir.CompilerIrReturnStorageAuthority
                                              (ir.compiler-ir-return-storage-authority-capture
                                                pools
                                                (& interns)
                                                (if windows?
                                                  1
                                                  0)
                                                group-claims)]
                                            [group-program : ir.CompilerIrProgram
                                              (ir.CompilerIrProgram.Program
                                                group-globals
                                                group-functions
                                                group-externs
                                                group-authority)]
                                            [group-reps : ir.CompilerIrRepresentationIndex
                                              (ir.compiler-ir-representation-index-with-authority
                                                pools
                                                (& interns)
                                                (if windows?
                                                  1
                                                  0)
                                                (& group-program)
                                                (ir.compiler-ir-clone-representation-index
                                                  pools
                                                  (& base-reps)))]
                                            [group-prof : profile_state.CompilerProfileState
                                              (profile_state.compiler-profile-state-new)]
                                            (match (tli-partition-emit-member!
                                              group-slot
                                              (& group-mod-name)
                                              group-program
                                              (ir.compiler-source-spans-escape
                                                (& opt-spans))
                                              group-reps
                                              pools
                                              (& init-symbols)
                                              false
                                              backend-target
                                              backend-mode
                                              group-prof
                                              opt-level
                                              is-stdlib?
                                              (&mut output))
                                              [(Ok) unit]
                                              [(Err message)
                                                (return (Err message))])))))))])
                            (match (tli-partition-emit-member!
                              m
                              (& mod-name)
                              opt-program
                              opt-spans
                              mod-reps
                              pools
                              (& init-symbols)
                              embed-providers?
                              backend-target
                              backend-mode
                              prof
                              opt-level
                              is-stdlib?
                              (&mut output))
                              [(Ok) unit]
                              [(Err message) (return (Err message))]))]))))))
            (Ok
              (TliPartitionedEmitResult
                output.members
                output.asm-hash
                skipped-modules
                (tli-partition-providers (& provider-symbols))
                (> provider-groups 0)))))])))