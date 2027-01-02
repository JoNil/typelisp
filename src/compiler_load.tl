(import package_archive as pa)
(import native_tool_config_core as native_tools)
(import package_lock_core as package_edit)
(import package_profile_core as pkg_profile)
(import package_dep_core)
(import package_git_remote as git_remote)
(import compiler_target_cfg_core as target_cfg)
(import cli_option_core as cli_option)
(import host_fs_link as link)

;; compiler_load.tl - Shared selfhost compiler source/import loader.
(import stdlib.clone as clone_gen)
(import stdlib.iterator)
(import stdlib.arena)
(import stdlib.byte_buf)
(import stdlib.crypto_sha256 as manifest_sha256)
(import stdlib.io)
(import compiler_parse_core as parser)
(import compiler_ast_types as ast)
(import compiler_builtin_ids as cbi)
(import compiler_diagnostic as cdiag)
(import lex as lexer)
(import read as reader)
(import compiler_intern as ci)
(import compiler_intern_state as cis)
(import compiler_cfg_core as cfg_core)
(import compiler_tli_types as tli)
(import compiler_tli_codec as tli_codec)
(import compiler_tli_hydrate as tli_hydrate)
(import sym_i64_env)
(import stdlib.fs)
(import stdlib.hashmap)
(import (hashmap.hashmap i64 i64) as load_i64_i64_map)
(import (hashmap.hashmap String i64) as load_path_map)
(import stdlib.vector)
(import (vector.vector String) as svec)
(import compiler_embedded_stdlib as ces)
(import stdlib.sort)
(import stdlib.string)
(import stdlib.string_utf8 as utf8)
(import stdlib.str_cat_runtime as str_cat)
(import token)
(import lint_config_schema as lint_schema)
(import (vector.vector lint_schema.SpannedLintDeclaration core) as lint_decls)
(import lint_core)
(import tlci_core as tlci)
(import tlci_loader as tlci_loader_support)
(import compiler_abort as abort)
(import compiler_owned_view as owned_view)
(import compiler_source_overlay as source_overlay)
(import package_cache_core)

;; CompilerProfileState slot 350 is the load lifetime ledger's exact source
;; payload count. The active loader session already owns an explicit interner
;; whose profile-metrics address names that job's storage, so this adds no
;; process-global counter and no field/allocation to ordinary loader state.
(cfg
  (any compile-profile test)
  (define compiler-load-profile-input-bytes-metric : i64
    350))

(cfg
  (any compile-profile test)
  (define (compiler-load-profile-note-input-bytes-for-state!
    [state : (& state CompilerLoadSessionState)]
    [count : i64]) : unit
    ;; Standalone `check`, manifest, and test readers intentionally use the
    ;; compatibility session, whose interner may expose a narrower leaf metric
    ;; view. Only an installed driver-owned load session carries the full
    ;; CompilerProfileState address used by slot 350.
    (if (compiler-load-session-state-standalone-reset-safe? state)
      unit
      (let
        [intern-state : ci.InternCompatState
          (compiler-load-session-state-interns state)]
        [metrics-address : u64
          (ci.intern-compat-state-profile-metrics-address-ref (& intern-state))]
        (if (= metrics-address (cast 0 : u64))
          unit
          (unsafe
            (let
              [slot : (MutPtr i64)
                (ptr-offset
                  (int->ptr metrics-address : (MutPtr i64))
                  compiler-load-profile-input-bytes-metric)]
              (ptr-write! slot (+ (ptr-read slot) count)))))))))

(cfg
  (any compile-profile test)
  (define (compiler-load-profile-note-input-bytes! [count : i64]) : unit
    (compiler-load-profile-note-input-bytes-for-state!
      (& compiler-load-active-session-state)
      count)))

;; Sources, manifests, and include payloads are interpreted as text here.
;; Make that conversion explicit at the binary IO boundary.
(define (compiler-load-read-file-text [path : (& path str)]) : String
  (compiler-load-file-bytes-to-source (io.read-file (string.copy path))))

(define (compiler-load-file-bytes-to-source-core
  [contents : byte_buf.ByteBuf]
  [count : i64]) : String
  (if (= count 0)
    ""
    ;; `contents` is a fresh, unaliased read result and is never mutated or
    ;; exposed after this point. Transfer its active-arena backing storage
    ;; into the immutable String view instead of copying every source byte a
    ;; second time through the general-purpose `ByteBuf.to-string` boundary.
    (unsafe
      (string-from-bytes
        (byte_buf.bytes-data (byte_buf.as-bytes (& contents)))
        count))))

(define (compiler-load-file-bytes-to-source [contents : byte_buf.ByteBuf]) : String
  (let
    [count : i64 (byte_buf.len contents)]
    [_profile-input : unit
      (cfg compile-profile (compiler-load-profile-note-input-bytes! count) unit)]
    (compiler-load-file-bytes-to-source-core contents count)))

(define (compiler-load-file-bytes-to-source-for-state
  [state : (& state CompilerLoadSessionState)]
  [contents : byte_buf.ByteBuf]) : String
  (let
    [count : i64 (byte_buf.len contents)]
    [_profile-input : unit
      (cfg
        compile-profile
        (compiler-load-profile-note-input-bytes-for-state! state count)
        unit)]
    (compiler-load-file-bytes-to-source-core contents count)))

(define (compiler-load-try-read-disk-text [path : (& source str)]) : io.ResultIoString
  (match (io.try-read-file path)
    [(OkIoBytes contents)
      (let
        [text : String (compiler-load-file-bytes-to-source contents)]
        (when
          (compiler-load-disk-observer-active?)
          (compiler-load-disk-observer-note-present!
            path
            (compiler-load-disk-fingerprint-text (& text))))
        (OkIoString text))]
    [(ErrIoBytes error)
      (compiler-load-disk-observer-note-read-error! path)
      (ErrIoString error)]))

(define (compiler-load-try-read-disk-text-for-state
  [state : (& state CompilerLoadSessionState)]
  [path : (& source str)]) : io.ResultIoString
  (match (io.try-read-file path)
    [(OkIoBytes contents)
      (let
        [text : String
          (compiler-load-file-bytes-to-source-for-state state contents)]
        (when
          (or
            (compiler-load-session-state-disk-observer-active? state)
            (compiler-load-session-state-program-cache-verify-disk? state))
          (let
            [fp : CompilerLoadDiskFingerprint
              (compiler-load-disk-fingerprint-text (& text))]
            (when
              (compiler-load-session-state-program-cache-verify-disk? state)
              (owned_view.compiler-owned-cell-set!
                (compiler-load-session-data state).last-disk-read-fingerprint
                0
                fp))
            (when
              (compiler-load-session-state-disk-observer-active? state)
              (compiler-load-session-state-disk-observer-note-present!
                state
                path
                fp))))
        (OkIoString text))]
    [(ErrIoBytes error)
      (compiler-load-session-state-disk-observer-note-read-error! state path)
      (ErrIoString error)]))

;; Only a confirmed absence permits fallback. Let the checked reader
;; diagnose a failed probe.
(define (compiler-load-source-absent-with-state?
  [state : (& CompilerLoadSessionState)]
  [path : (& path str)]) : bool
  (match (io.try-file-exists? path)
    [(OkIoBool exists)
      (when
        (and
          (not exists)
          (compiler-load-session-state-disk-observer-active? state))
        (compiler-load-session-state-disk-observer-note-absent! state path))
      (not exists)]
    [(ErrIoBool _)
      (when
        (compiler-load-session-state-disk-observer-active? state)
        (compiler-load-session-state-disk-observer-note-unreadable! state path))
      false]))

(define (compiler-load-source-absent? [path : (& path str)]) : bool
  (compiler-load-source-absent-with-state?
    (& compiler-load-active-session-state)
    path))

;; The message for a PATH no source supplies. A stdlib module's spelling is also
;; a path a `stdlib/` directory may hold, which is not searched (#12744).
(define (compiler-load-cannot-read-message [path : (& str)])
  (:cold) : String
  (string.concat3-borrowed
    "compiler-load: cannot read import "
    (cdiag.compiler-diagnostic-shown-path path)
    (if (compiler-load-embedded-path? path)
      "; to use a stdlib directory of your own, name it with --stdlib-root"
      "")))

(define (compiler-load-source-read-diagnostic [path : (& path str)]) : (Box
    cdiag.CompilerDiagnostic)
  (box
    (cdiag.compiler-diagnostic-load
      SourceRead
      (cdiag.compiler-diagnostic-at-start
        (string.copy path)
        (compiler-load-cannot-read-message path)))))

(define (compiler-load-lex-token-buffer-arena-handle) : i64
  (lexer.spanned-token-buffer-arena-handle-value))

(define (compiler-load-reader-node-pool-arena-handle) : i64
  (reader.sp-node-pool-base-arena-handle-value))

;; Retire the frontend token buffer once a whole-program load has returned its
;; `ast.AstDeclList`. It is pure scan scratch whose contents were already copied
;; out by value; see the no-dangling argument at its release site in `lex.tl`.
;; Only single-entry compile paths call this: a session that reuses loader
;; state across jobs would just pay the regrow.
;;
;; The spanned reader pool (`reader-node-pool`) is deliberately NOT released
;; here. It doubles as the declaration/member origin side table: the parser
;; compacts `__tl_decl_origin` and `__tl_member_origin` runs below each form's
;; mark, and `compiler_symbols.tl`, `compiler_semantic_index.tl`, and the
;; `tc-typecheck-diag-with-*path` error paths in `compiler_typecheck_core.tl`
;; scan those records long after load. Releasing it would silently downgrade
;; every origin lookup to `None`, so those records must live as long as the
;; declarations they describe.
(define (compiler-load-release-frontend-scan-arenas!) : unit
  (lexer.spanned-token-buffer-release!))

;; Whole-program uncached handoff: release pure scan storage and transfer the
;; compact declaration/member-origin prefix out of the reader arena
;; whose capacity was sized by the largest transient source form.  Source text,
;; token rows and reader builders are not part of this graph;
;; the stable row ids and by-value spans are the only data later diagnostics,
;; symbol collection, semantic indexing, and macro/typecheck paths consume.
(define (compiler-load-transfer-frontend-handoff!) : unit
  (compiler-load-release-frontend-scan-arenas!)
  (reader.sp-node-pool-compact-retained!))

(defenum ResultCompilerLoad
  (:must-use)
  (Ok ast.AstDeclList sym_i64_env.SymI64Env)
  (Err (Box cdiag.CompilerDiagnostic)))

(defenum ResultCompilerLoadWithPaths
  (:must-use)
  (Ok
    ast.AstDeclList
    ast.AstDeclPathList
    ast.AstDeclModuleList
    sym_i64_env.SymI64Env)
  (Err (Box cdiag.CompilerDiagnostic)))

(defenum CompilerLoadMaybePath
  (CompilerLoadNoPath)
  (CompilerLoadSomePath String))

(defenum CompilerLoadRootPath
  (RootAbsent)
  (RootFound String)
  (RootProbeFailed String))

;; The error carries the original spelling needed for a source diagnostic.
(defenum ResultCompilerLoadFilePath
  (:must-use)
  (Ok String)
  (Err String)
  (ManifestError (Box cdiag.CompilerDiagnostic)))

(defenum CompilerLoadMaybeString
  (CompilerLoadNoString)
  (CompilerLoadSomeString String))

(defenum ResultPkgResolve
  (:must-use)
  (Ok String)
  (Err String)
  (ManifestError (Box cdiag.CompilerDiagnostic)))

(defstruct CompilerLoadResolvedImport
  (resolved String)
  (kind ast.AstImportKind)
  ;; Canonical dotted identity of the file-backed module, without a selected
  ;; item or wildcard suffix.
  (module-name String)
  (expected-module ast.AstMaybeModuleName)
  (alias ast.AstMaybeImportAlias))

(defenum ResultCompilerLoadResolvedImport
  (:must-use)
  (Ok CompilerLoadResolvedImport)
  (Err String)
  (ManifestError (Box cdiag.CompilerDiagnostic)))

(defstruct CompilerLoadPackageEntry
  (entry-path String)
  (manifest-dir String)
  (owner String)
  (version String)
  (settings CompilerPkgSettings))

(defenum ResultCompilerLoadPackageEntry
  (:must-use)
  (Ok CompilerLoadPackageEntry)
  (Err (Box cdiag.CompilerDiagnostic)))

(defenum CompilerLoadPackageSpmdInterface
  (Unavailable)
  (Available String tlci.TlciSpmdCallables))

(defenum ResultCompilerLoadPackageSpmdInterface
  (:must-use)
  (Ok CompilerLoadPackageSpmdInterface)
  (Err String))

(defenum CompilerLoadMaybeModuleId
  (CompilerLoadNoModuleId)
  (CompilerLoadSomeModuleId String i64))

(defenum ResultCompilerLoadInclude
  (:must-use)
  (Ok ast.AstDecl)
  (Err (Box cdiag.CompilerDiagnostic)))

(defenum ResultCompilerLoadModuleId
  (:must-use)
  (Ok String i64)
  (Err (Box cdiag.CompilerDiagnostic)))

(defstruct CompilerLoadParseIdentity
  (source-path-id i64)
  (module-fallback-id i64)
  (decl-owner-id i64))

;; The module a loaded source falls back to when it declares none: its
;; stdlib.<module> identity under a configured stdlib root, else the caller's.
(defstruct CompilerLoadModuleFallback
  (module String)
  (module-id i64)
  (stdlib-source? bool))

(defenum ResultCompilerLoadAliasCheck
  (:must-use)
  (Ok)
  (Err (Box cdiag.CompilerDiagnostic)))

(defstruct CompilerLoadUnqualifiedImportState
  (source-ids load_i64_i64_map.Map)
  (source-modules load_i64_i64_map.Map)
  ;; Declaration index of each name a module declares itself. Only modules
  ;; with unqualified imports are recorded: no other module can collide.
  (local-decls load_i64_i64_map.Map))

(defstruct CompilerLoadUnqualifiedImportCollision
  (name String)
  (first-module String)
  (second-module String)
  ;; Declaration index of the importing module's own declaration of `name`,
  ;; or -1 when both bindings are imports.
  (local-index i64))

(defenum CompilerLoadUnqualifiedImportStep
  (Ok)
  (Collision CompilerLoadUnqualifiedImportCollision))

(defenum CompilerLoadSurfaceMaybeString
  (CompilerLoadSurfaceNoString)
  (CompilerLoadSurfaceSomeString String))

(defenum CompilerLoadSurfaceImportKind
  (CompilerLoadSurfaceImportModule)
  (CompilerLoadSurfaceImportMacro)
  (CompilerLoadSurfaceImportMacroDecls))

(defstruct CompilerLoadSurfaceImport
  (kind CompilerLoadSurfaceImportKind)
  ;; The lexical module that owns this import. Surface summaries can contain
  ;; nested module bodies, so the source path alone is not enough to recover
  ;; the definition environment of a retained macro body.
  (module i64)
  (source-path String)
  (import-path String)
  (module-name CompilerLoadSurfaceMaybeString)
  (alias CompilerLoadSurfaceMaybeString)
  (default-alias CompilerLoadSurfaceMaybeString)
  (span ast.AstSourceSpan))

(defstruct CompilerLoadSurfaceImportList
  ;; Surface builders count first and retain a right-sized array in source
  ;; order. `len` stays explicit so consumers never derive logical shape from
  ;; a boxed tail.
  (slots (__tl_dyn-array CompilerLoadSurfaceImport))
  (len i64))

(defenum CompilerLoadSurfaceMacroResultKind
  (CompilerLoadSurfaceMacroExpr)
  (CompilerLoadSurfaceMacroModule)
  (CompilerLoadSurfaceMacroDecls)
  (CompilerLoadSurfaceMacroOther))

;; A summary determines which structurally-observed uses make a lazy alias
;; materialize. Ordinary module surfaces need either an alias-qualified use or
;; a visible declaration name; a declaration-macro-only surface needs an
;; alias-qualified use, while all observable surfaces stay eager.
(defenum CompilerLoadLazyImportPolicy
  (CompilerLoadLazyImportEager)
  (CompilerLoadLazyImportQualified)
  (CompilerLoadLazyImportDirect))

;; This remains the loader's compact observation. In addition to its existing
;; policy bits, it carries the exact first member of each qualified use. Direct
;; or unresolved observations convert to conservative full structural demand.
(defstruct CompilerLoadLazyAliasDemand
  (qualified bool)
  (direct bool)
  (unknown bool)
  (members sym_i64_env.SymI64Env))

(defenum CompilerLoadSurfaceDeclKind
  (CompilerLoadSurfaceValue)
  (CompilerLoadSurfaceFunction)
  (CompilerLoadSurfaceExtern)
  (CompilerLoadSurfaceStruct)
  (CompilerLoadSurfaceEnum)
  (CompilerLoadSurfaceMacro)
  (CompilerLoadSurfaceDispatch)
  (CompilerLoadSurfaceTest)
  (CompilerLoadSurfaceIncludeStr)
  (CompilerLoadSurfaceIncludeStrComptime)
  (CompilerLoadSurfaceIncludeBin))

(defenum CompilerLoadSurfaceSignature
  (CompilerLoadSurfaceNoSignature)
  (CompilerLoadSurfaceValueSignature ast.AstMaybeType)
  (CompilerLoadSurfaceFunctionSignature ast.AstParamList ast.AstType)
  (CompilerLoadSurfaceExternSignature
    ast.AstExternKind
    ast.AstExternMetadata
    ast.AstType)
  (CompilerLoadSurfaceStructSignature
    ast.AstLifetimeList
    ast.AstStructRepr
    ast.AstStructCleanup
    i64
    ast.AstFieldDefList)
  (CompilerLoadSurfaceEnumSignature
    ast.AstLifetimeList
    ast.AstEnumCleanup
    i64
    ast.AstVariantDefList)
  (CompilerLoadSurfaceMacroSignature ast.AstMacroParamList ast.AstType i64)
  (CompilerLoadSurfaceDispatchSignature ast.AstDispatchVariantList))

(defstruct CompilerLoadSurfaceDecl
  (kind CompilerLoadSurfaceDeclKind)
  (name i64)
  (module i64)
  (signature CompilerLoadSurfaceSignature)
  (macro-result CompilerLoadSurfaceMacroResultKind)
  (has-cleanup bool)
  (has-export bool)
  (has-generated-meta bool)
  (was-unsafe bool)
  (span ast.AstSourceSpan))

(defstruct CompilerLoadSurfaceDeclList
  ;; Declarations are stored in source order, including declarations flattened
  ;; from nested module bodies.
  (slots (__tl_dyn-array CompilerLoadSurfaceDecl))
  (len i64))

(defstruct CompilerLoadSurfaceBuild
  (import-slots (__tl_dyn-array CompilerLoadSurfaceImport))
  (import-len i64)
  (decl-slots (__tl_dyn-array CompilerLoadSurfaceDecl))
  (decl-len i64)
  (has-tests bool)
  (has-export-metadata bool)
  (has-generated-decls bool)
  (has-decl-emitting-macro bool))

(defstruct CompilerLoadSurfaceCounts
  (imports i64)
  (decls i64))

(defstruct CompilerLoadSurfaceSummary
  ;; `module-id` is the load/dedup identity; aliases target the separate
  ;; `declaration-module-id` when a source declares an explicit module.
  (module-id i64)
  (declaration-module-id i64)
  (explicit-module bool)
  ;; True when this source was established through a module-qualified identity.
  (qualified-load bool)
  (source-path-id i64)
  (source-path String)
  (root-id String)
  (imports CompilerLoadSurfaceImportList)
  (decls CompilerLoadSurfaceDeclList)
  (has-tests bool)
  (has-export-metadata bool)
  (has-generated-decls bool)
  (has-decl-emitting-macro bool)
  (lazy-policy CompilerLoadLazyImportPolicy))

(defstruct CompilerLoadSurfaceSummaryList
  ;; Physical order is oldest-to-newest so recording is amortized O(1).
  ;; Accessors expose the previous logical newest-to-oldest order.
  (slots (__tl_dyn-array CompilerLoadSurfaceSummary))
  (len i64))

(define (compiler-load-surface-import-list-empty) : CompilerLoadSurfaceImportList
  (CompilerLoadSurfaceImportList
    (__tl_make-array CompilerLoadSurfaceImport 0)
    0))

(define (compiler-load-surface-import-list-count
  [imports : (& imports CompilerLoadSurfaceImportList)]) : i64
  imports.len)

(define (clone-compiler-load-surface-maybe-string
  [value : (& CompilerLoadSurfaceMaybeString)]) : CompilerLoadSurfaceMaybeString
  (match value
    [(CompilerLoadSurfaceNoString) CompilerLoadSurfaceNoString]
    [(CompilerLoadSurfaceSomeString text)
      (CompilerLoadSurfaceSomeString (string.copy text))]))

(define (clone-compiler-load-surface-import-kind
  [kind : (& CompilerLoadSurfaceImportKind)]) : CompilerLoadSurfaceImportKind
  (match kind
    [(CompilerLoadSurfaceImportModule) CompilerLoadSurfaceImportModule]
    [(CompilerLoadSurfaceImportMacro) CompilerLoadSurfaceImportMacro]
    [(CompilerLoadSurfaceImportMacroDecls) CompilerLoadSurfaceImportMacroDecls]))

(define (clone-compiler-load-surface-decl-kind
  [kind : (& CompilerLoadSurfaceDeclKind)]) : CompilerLoadSurfaceDeclKind
  (match kind
    [(CompilerLoadSurfaceValue) CompilerLoadSurfaceValue]
    [(CompilerLoadSurfaceFunction) CompilerLoadSurfaceFunction]
    [(CompilerLoadSurfaceExtern) CompilerLoadSurfaceExtern]
    [(CompilerLoadSurfaceStruct) CompilerLoadSurfaceStruct]
    [(CompilerLoadSurfaceEnum) CompilerLoadSurfaceEnum]
    [(CompilerLoadSurfaceMacro) CompilerLoadSurfaceMacro]
    [(CompilerLoadSurfaceDispatch) CompilerLoadSurfaceDispatch]
    [(CompilerLoadSurfaceTest) CompilerLoadSurfaceTest]
    [(CompilerLoadSurfaceIncludeStr) CompilerLoadSurfaceIncludeStr]
    [(CompilerLoadSurfaceIncludeStrComptime)
      CompilerLoadSurfaceIncludeStrComptime]
    [(CompilerLoadSurfaceIncludeBin) CompilerLoadSurfaceIncludeBin]))

(define (clone-compiler-load-surface-macro-result-kind
  [kind : (& CompilerLoadSurfaceMacroResultKind)]) : CompilerLoadSurfaceMacroResultKind
  (match kind
    [(CompilerLoadSurfaceMacroExpr) CompilerLoadSurfaceMacroExpr]
    [(CompilerLoadSurfaceMacroModule) CompilerLoadSurfaceMacroModule]
    [(CompilerLoadSurfaceMacroDecls) CompilerLoadSurfaceMacroDecls]
    [(CompilerLoadSurfaceMacroOther) CompilerLoadSurfaceMacroOther]))

(define (clone-compiler-load-lazy-import-policy
  [policy : (& CompilerLoadLazyImportPolicy)]) : CompilerLoadLazyImportPolicy
  (match policy
    [(CompilerLoadLazyImportEager) CompilerLoadLazyImportEager]
    [(CompilerLoadLazyImportQualified) CompilerLoadLazyImportQualified]
    [(CompilerLoadLazyImportDirect) CompilerLoadLazyImportDirect]))

(define (clone-compiler-load-surface-import
  [item : (& CompilerLoadSurfaceImport)]) : CompilerLoadSurfaceImport
  (CompilerLoadSurfaceImport
    (clone-compiler-load-surface-import-kind (& item.kind))
    item.module
    (string.copy (& item.source-path))
    (string.copy (& item.import-path))
    (clone-compiler-load-surface-maybe-string (& item.module-name))
    (clone-compiler-load-surface-maybe-string (& item.alias))
    (clone-compiler-load-surface-maybe-string (& item.default-alias))
    (ast.clone-ast-source-span (& item.span))))

(define (clone-compiler-load-surface-import-list
  [items : (& CompilerLoadSurfaceImportList)]) : CompilerLoadSurfaceImportList
  (let
    [count : i64 items.len]
    [slots : (__tl_dyn-array CompilerLoadSurfaceImport)
      (__tl_make-array CompilerLoadSurfaceImport count)]
    (for [index (iterator.range 0 count)]
      (set!
        (array-ref slots index)
        (clone-compiler-load-surface-import (& (array-ref items.slots index)))))
    (CompilerLoadSurfaceImportList slots count)))

(define (clone-compiler-load-surface-signature
  [sig : (& CompilerLoadSurfaceSignature)]) : CompilerLoadSurfaceSignature
  (match sig
    [(CompilerLoadSurfaceNoSignature) CompilerLoadSurfaceNoSignature]
    [(CompilerLoadSurfaceValueSignature maybe-ty)
      (CompilerLoadSurfaceValueSignature maybe-ty)]
    [(CompilerLoadSurfaceFunctionSignature params ret)
      (CompilerLoadSurfaceFunctionSignature
        (ast.clone-ast-param-list params)
        ret)]
    [(CompilerLoadSurfaceExternSignature kind meta ty)
      (CompilerLoadSurfaceExternSignature
        kind
        (ast.clone-ast-extern-metadata meta)
        ty)]
    [(CompilerLoadSurfaceStructSignature lifetimes repr cleanup markers fields)
      (CompilerLoadSurfaceStructSignature
        (ast.ast-lifetime-list-copy lifetimes)
        (ast.ast-struct-repr-copy repr)
        cleanup
        markers
        (ast.clone-ast-field-def-list fields))]
    [(CompilerLoadSurfaceEnumSignature lifetimes cleanup markers variants)
      (CompilerLoadSurfaceEnumSignature
        (ast.ast-lifetime-list-copy lifetimes)
        cleanup
        markers
        (ast.clone-ast-variant-def-list variants))]
    [(CompilerLoadSurfaceMacroSignature params ret body)
      (CompilerLoadSurfaceMacroSignature
        (ast.clone-ast-macro-param-list params)
        ret
        body)]
    [(CompilerLoadSurfaceDispatchSignature variants)
      (CompilerLoadSurfaceDispatchSignature
        (ast.clone-ast-dispatch-variant-list variants))]))

(define (clone-compiler-load-surface-decl [item : (& CompilerLoadSurfaceDecl)]) : CompilerLoadSurfaceDecl
  (CompilerLoadSurfaceDecl
    (clone-compiler-load-surface-decl-kind (& item.kind))
    item.name
    item.module
    (clone-compiler-load-surface-signature (& item.signature))
    (clone-compiler-load-surface-macro-result-kind (& item.macro-result))
    item.has-cleanup
    item.has-export
    item.has-generated-meta
    item.was-unsafe
    (ast.clone-ast-source-span (& item.span))))

(define (clone-compiler-load-surface-decl-list
  [items : (& CompilerLoadSurfaceDeclList)]) : CompilerLoadSurfaceDeclList
  (let
    [count : i64 items.len]
    [slots : (__tl_dyn-array CompilerLoadSurfaceDecl)
      (__tl_make-array CompilerLoadSurfaceDecl count)]
    (for [index (iterator.range 0 count)]
      (set!
        (array-ref slots index)
        (clone-compiler-load-surface-decl (& (array-ref items.slots index)))))
    (CompilerLoadSurfaceDeclList slots count)))

(define (clone-compiler-load-surface-summary
  [summary : (& CompilerLoadSurfaceSummary)]) : CompilerLoadSurfaceSummary
  (CompilerLoadSurfaceSummary
    summary.module-id
    summary.declaration-module-id
    summary.explicit-module
    summary.qualified-load
    summary.source-path-id
    (string.copy (& summary.source-path))
    (string.copy (& summary.root-id))
    (clone-compiler-load-surface-import-list (& summary.imports))
    (clone-compiler-load-surface-decl-list (& summary.decls))
    summary.has-tests
    summary.has-export-metadata
    summary.has-generated-decls
    summary.has-decl-emitting-macro
    (clone-compiler-load-lazy-import-policy (& summary.lazy-policy))))

(define (compiler-load-surface-import-list-at
  [imports : (& imports CompilerLoadSurfaceImportList)]
  [index : i64]) : CompilerLoadSurfaceImport
  (clone-compiler-load-surface-import (& (array-ref imports.slots index))))

(define (compiler-load-surface-decl-list-empty) : CompilerLoadSurfaceDeclList
  (CompilerLoadSurfaceDeclList (__tl_make-array CompilerLoadSurfaceDecl 0) 0))

(define (compiler-load-surface-decl-list-count
  [decls : (& decls CompilerLoadSurfaceDeclList)]) : i64
  decls.len)

(define (compiler-load-surface-decl-list-at
  [decls : (& decls CompilerLoadSurfaceDeclList)]
  [index : i64]) : CompilerLoadSurfaceDecl
  (clone-compiler-load-surface-decl (& (array-ref decls.slots index))))

;; Read-only searches borrow candidates; retained payloads use the owning accessor.
(define (compiler-load-surface-decl-list-borrow-at
  [decls : (& decls CompilerLoadSurfaceDeclList)]
  [index : i64]) : (& decls CompilerLoadSurfaceDecl)
  (& (array-ref decls.slots index)))

(define (compiler-load-surface-summary-list-empty) : CompilerLoadSurfaceSummaryList
  (CompilerLoadSurfaceSummaryList
    (__tl_make-array CompilerLoadSurfaceSummary 0)
    0))

(define (compiler-load-surface-summary-list-count
  [summaries : (& summaries CompilerLoadSurfaceSummaryList)]) : i64
  summaries.len)

(define (compiler-load-surface-summary-list-at
  [summaries : (& summaries CompilerLoadSurfaceSummaryList)]
  [index : i64]) : CompilerLoadSurfaceSummary
  (owned_view.compiler-owned-element-view
    summaries.slots
    (- (- summaries.len index) 1)))

(defenum ResultCompilerLoadSurfaceSummary
  (:must-use)
  (Ok CompilerLoadSurfaceSummary)
  (Err (Box cdiag.CompilerDiagnostic)))

(defenum CompilerLoadMaybeSurfaceSummary
  (CompilerLoadNoSurfaceSummary)
  (CompilerLoadSomeSurfaceSummary CompilerLoadSurfaceSummary))

(defenum CompilerLoadPreludeCacheLookup
  (CompilerLoadPreludeCacheMiss)
  (CompilerLoadPreludeCacheHit
    ast.AstDeclList
    ast.AstDeclPathList
    ast.AstDeclModuleList
    sym_i64_env.SymI64Env))

(defstruct CompilerLoadInternIdSeq
  (slots (__tl_dyn-array i64))
  (len i64))

(defstruct CompilerLoadPreludeCacheKey
  (root-ids CompilerLoadInternIdSeq)
  (cfgs sym_i64_env.SymI64Env))

(defenum CompilerLoadPreludeCacheSlot
  (CompilerLoadPreludeCacheEmpty)
  (CompilerLoadPreludeCacheFull
    CompilerLoadPreludeCacheKey
    ast.AstDeclList
    ast.AstDeclPathList
    ast.AstDeclModuleList
    sym_i64_env.SymI64Env))

(defstruct CompilerLoadDiskFingerprint
  (byte-len i64)
  (hash-a i64)
  (hash-b i64))

(defenum CompilerLoadDiskInputState
  (CompilerLoadDiskInputPresent)
  (CompilerLoadDiskInputAbsent)
  (CompilerLoadDiskInputUnreadable))

(defstruct CompilerLoadDiskInput
  (path String)
  (state CompilerLoadDiskInputState)
  (fingerprint CompilerLoadDiskFingerprint))

(defstruct CompilerLoadDiskInputs
  (slots (__tl_dyn-array CompilerLoadDiskInput))
  (len i64))

(defstruct CompilerLoadDiskObserver
  (active bool)
  (owner-arena i64)
  (cwd String)
  (inputs CompilerLoadDiskInputs))

(defenum CompilerLoadProgramCacheLookup
  (CompilerLoadProgramCacheMiss)
  (CompilerLoadProgramCacheHit ast.AstProgram))

(defenum CompilerLoadProgramSourceKind
  (CompilerLoadProgramFile)
  (CompilerLoadProgramEmbedded))

(defstruct CompilerLoadProgramCacheKey
  (kind CompilerLoadProgramSourceKind)
  (path-id i64)
  (cfgs sym_i64_env.SymI64Env))

(defenum CompilerLoadProgramCacheSlot
  (CompilerLoadProgramCacheEmpty)
  (CompilerLoadProgramCacheFull
    CompilerLoadProgramCacheKey
    ast.AstProgram
    CompilerLoadDiskFingerprint))

(defenum CompilerLoadProgramAdmissionSlot
  (CompilerLoadProgramAdmissionEmpty)
  (CompilerLoadProgramAdmissionFull CompilerLoadProgramCacheKey))

;; A program the top-level load in progress parsed (#10495). One load reaches
;; a shared source once per importer, and both walkers parse before their
;; seen-module check, so each source is parsed once per load and reused. The
;; program points into the load's node pools (named by their base arena, with
;; the pool length after the parse), so the table is emptied when the depth-0
;; frame exits and whenever the pools are reset. Typecheck rewrites parsed
;; nodes in place (dotted fields, bare variants, macro hygiene), so the
;; declarations of one parse reach at most one consumer that keeps them
;; (`claimed`); a consumer that finds the module already loaded only reads it.
(defenum CompilerLoadParsedProgramSlot
  (CompilerLoadParsedProgramEmpty)
  (CompilerLoadParsedProgram CompilerLoadProgramCacheKey i64 i64 ast.AstProgram))

(defstruct CompilerLoadParsedPrograms
  (slots (__tl_dyn-array CompilerLoadParsedProgramSlot))
  (claimed (__tl_dyn-array bool))
  ;; Source path id -> index of its latest slot.
  (by-path load_i64_i64_map.Map)
  (len i64))

(defenum CompilerLoadParsedProgramUse
  (CompilerLoadParsedProgramParse)
  (CompilerLoadParsedProgramReuse ast.AstProgram))

;; Who asks for a parsed program: a surface summary only reads it; a loading
;; frame (`loads`) keeps its declarations unless the module it names, from
;; `path` and the module fallback, is already in `seen`.
(defstruct CompilerLoadParsedProgramConsumer
  (loads bool)
  (path String)
  (seen sym_i64_env.SymI64Env)
  (module-fallback String)
  (module-fallback-id i64))

(define compiler-load-program-cache-capacity : i64
  256)
(define compiler-load-local-program-cache-node-limit : i64
  2048)
(define compiler-load-runtime-prelude-cache-capacity : i64
  16)
(define compiler-load-dotted-path-cache-capacity : i64
  256)

(defstruct CompilerLoadLazyQualifiedObserverFrame
  (active bool)
  (exhaustive bool)
  (root-id i64)
  (members sym_i64_env.SymI64Env)
  (secondary-root-id i64)
  (secondary-members sym_i64_env.SymI64Env)
  (secondary-qualified bool)
  (secondary-direct bool))

;; Strict-LIFO observer snapshots. The contiguous `slots[0 .. len)` prefix is
;; live and ordered oldest-to-newest; the newest frame is always `len - 1`.
;; Reset replaces this value instead of retaining capacity because traversal
;; slots may belong to the just-reclaimed entry arena.
(defstruct CompilerLoadLazyQualifiedObserverStack
  (slots (__tl_dyn-array CompilerLoadLazyQualifiedObserverFrame))
  (len i64))

(defstruct CompilerLoadLazyQualifiedObserverState
  ;; flags: active, exhaustive, secondary-qualified, secondary-direct.
  (flags (__tl_dyn-array bool))
  ;; root-ids/member-sets: primary, secondary.
  (root-ids (__tl_dyn-array i64))
  (member-sets (__tl_dyn-array sym_i64_env.SymI64Env))
  (stack (__tl_dyn-array CompilerLoadLazyQualifiedObserverStack)))

;; One stdlib module's proof that its disk text matched its embedded copy
;; (#8765), kept as the spans the payload dropped from that text: with the
;; payload they determine the text exactly, so a later read equal to it matches
;; too, from any root, and a read that differs anywhere is proved afresh. A
;; mismatch is not kept.
(defstruct CompilerLoadStdlibProof
  (suffix String)
  (dropped ces.CompilerEmbeddedStdlibDroppedSpans))

;; Proofs a batch keeps across its entries, one per suffix, in `arena`, which
;; outlives the per-entry provenance reset. `arena` is 0 unless the batch
;; driver enabled retention: a single compile has no later entry to serve and
;; retains nothing.
(defstruct CompilerLoadStdlibProofs
  (slots (__tl_dyn-array CompilerLoadStdlibProof))
  (len i64)
  (arena i64))

;; Embedded-stdlib route trust belongs to the load session whose intern table
;; produced these ids. Keeping the map heads in the session prevents a batch
;; reset or an interleaved job from reinterpreting a numeric id under another
;; intern generation.
(defstruct CompilerLoadPreludeFailure
  (suffix-id i64)
  (primary? bool))

(defstruct CompilerLoadEmbeddedStdlibProvenanceState
  (module-ids (__tl_dyn-array sym_i64_env.SymI64Env))
  (embedded-source-paths (__tl_dyn-array sym_i64_env.SymI64Env))
  (equivalence-cache (__tl_dyn-array sym_i64_env.SymI64Env))
  ;; Absolute source path -> stdlib suffix, for each stdlib module read from a
  ;; path not already spelled `stdlib/<suffix>` (#8430). The module's name
  ;; identity is `stdlib/<suffix>` wherever its root lies relative to the cwd;
  ;; its path stays physical. -1 marks a path whose suffix another file also
  ;; claimed.
  (canonical-paths (__tl_dyn-array sym_i64_env.SymI64Env))
  ;; Stdlib suffix -> the first physical path noted for it.
  (suffix-claims (__tl_dyn-array sym_i64_env.SymI64Env))
  ;; Each explicitly configured stdlib root (`--stdlib-root` /
  ;; `TYPELISP_STDLIB_ROOT`). A source anywhere under one has the stdlib
  ;; provider (#8733, #11186). Unconfigured `stdlib/` directories are
  ;; never promoted here: verified embedded-equivalent disk files authenticate
  ;; only their own parsed declarations via `<embedded-stdlib>:` provenance.
  ;; Kept as text: interning a checkout path would put it into the embedded
  ;; image. The cell holds `compiler-load-no-stdlib-roots` until a root is
  ;; noted, so a reset allocates nothing that an arena reset could leave
  ;; dangling.
  (roots (__tl_dyn-array (__tl_dyn-array String)))
  ;; Interned `<tli-stdlib>:...` provenance IDs hydrated from a prebuilt
  ;; stdlib `.tli` in this session (#8733). Distinct from disk paths under a
  ;; cwd `stdlib/`, and reset when the TLI catalog releases or provenance resets.
  (tli-stdlib-provenance-ids (__tl_dyn-array sym_i64_env.SymI64Env))
  (noted (__tl_dyn-array bool))
  ;; The configured prelude that failed directly or while loading an import.
  (prelude-failure (__tl_dyn-array CompilerLoadPreludeFailure))
  ;; Not cleared by the per-entry reset; see CompilerLoadStdlibProofs.
  (retained-proofs (__tl_dyn-array CompilerLoadStdlibProofs)))

;; A dependency catalog is admitted once for the load job and then selected by
;; the defining declaration's physical source provenance. The stable key keeps
;; reuse conservative across package builds, source edits, artifact rewrites,
;; hosts, callback ABIs, and producer compilers.
(defstruct CompilerLoadDependencyCatalogKey
  (canonical-root String)
  (package-name String)
  (package-version String)
  (component-identity String)
  (source-digest i64)
  (image-content-hash i64)
  (host-platform i64)
  (callback-abi-version i64)
  (compiler-identity String))

(defenum CompilerLoadDependencyCatalogFailure
  (Missing String)
  (UnreadableSource String String)
  (StaleSource i64 i64)
  (PackageMismatch String String String String)
  (WrongPlatform i64 i64)
  (Unsupported String)
  (Malformed String)
  (MappingFailure String))

(defenum CompilerLoadDependencyCatalogImage
  (None)
  (Some tlci.TlciImage))

(defenum CompilerLoadDependencyCatalogStatus
  (Unavailable CompilerLoadDependencyCatalogFailure)
  (TrustedMetadataOnly)
  (TrustedCode tlci_loader_support.TlciLoadedImage))

(defstruct CompilerLoadDependencyCatalogEntry
  (key CompilerLoadDependencyCatalogKey)
  (image CompilerLoadDependencyCatalogImage)
  ;; Metadata parser strings are reader-session views. Admission deep-copies
  ;; the SPMD interface into the registry owner before that session retires.
  (spmd-callables tlci.TlciSpmdCallables)
  (catalog-sha256 (Array u8 32))
  (status CompilerLoadDependencyCatalogStatus))

(defstruct CompilerLoadDependencyCatalogList
  (slots (__tl_dyn-array CompilerLoadDependencyCatalogEntry))
  (len i64))

(defstruct CompilerLoadDependencyCatalogData
  (id u64)
  ;; The registry owns parsed image/key storage. Native mappings must be
  ;; released before this arena is destroyed.
  (owner-arena (__tl_dyn-array i64))
  (entries (__tl_dyn-array CompilerLoadDependencyCatalogList))
  (generation (__tl_dyn-array i64))
  ;; The first failed release of a replaced mapping, copied into the owner
  ;; arena; empty when none failed. Session release reports it once.
  (deferred-release-error (__tl_dyn-array String)))

;; Copy handle into `compiler-load-slot-registry.catalog-slots` so a package
;; child session shares its enclosing package's admitted dependency catalog by
;; value without aliasing or copying the underlying storage.
(defstruct CompilerLoadDependencyCatalogRegistry
  (slot i64)
  (id u64))

;; Small lifetime-bound capability used by typechecking after dependency
;; discovery is complete. The address points at the registry's stable one-slot
;; `entries` and `generation` cells; it avoids embedding the much wider
;; load-session value in the hot macro-walk record while retaining the session
;; ownership boundary.
(defstruct CompilerLoadDependencyCatalogHandle
  (entries-address i64)
  (generation-address i64))

;; A resolved entry is meaningful only inside the exact registry generation
;; and stable package image that produced it. Keep that complete capability
;; together until dispatch; the registry-owned APIs below revalidate every
;; component before reading the mapping.
(defstruct CompilerLoadDependencyCatalogCapability
  (handle CompilerLoadDependencyCatalogHandle)
  (slot i64)
  (key CompilerLoadDependencyCatalogKey)
  (registry-generation i64)
  ;; Diagnostic spellings use the compiler job's intern owner rather than the
  ;; catalog arena, so stale/released capabilities can fail without reading a
  ;; key whose mapping owner has already been retired.
  (package-name-id i64)
  (package-version-id i64)
  (component-identity-id i64)
  (catalog-sha256 (Array u8 32))
  (resolved tlci_loader_support.TlciResolvedMacroEntry))

(defenum CompilerLoadDependencyCatalogLookup
  (NoCatalog)
  (MetadataOnly)
  (Resolved CompilerLoadDependencyCatalogCapability)
  (Shell CompilerLoadDependencyCatalogCapability)
  (Missing)
  (Unavailable CompilerLoadDependencyCatalogFailure))

(defenum CompilerLoadDependencyCatalogAdmittedImage
  (NoCatalog)
  (Unavailable CompilerLoadDependencyCatalogFailure)
  (TrustedMetadataOnly tlci.TlciImage)
  (TrustedCode tlci.TlciImage tlci_loader_support.TlciLoadedImage))

;; Stable verification summary for a job-owned dependency catalog and multi-
;; bundle TLI session.
(defstruct CompilerLoadDependencyCatalogObservation
  (entries i64)
  (generation i64)
  (unavailable i64)
  (metadata-only i64)
  (trusted-code i64)
  (code-bytes i64)
  (fixup-bytes i64)
  (entry-bytes i64)
  (import-bytes i64)
  (tli-active bool)
  (tli-package-bundles i64)
  (tli-hydrated-package-bundles i64)
  (tli-hydrated-modules i64)
  (tli-package-hits i64)
  (tli-force-source bool))

(defenum ResultCompilerLoadDependencyCatalogUnit
  (:must-use)
  (Ok)
  (Err String))

(define (compiler-load-dependency-catalog-empty-list) : CompilerLoadDependencyCatalogList
  (CompilerLoadDependencyCatalogList
    (__tl_make-array CompilerLoadDependencyCatalogEntry 0)
    0))

(define (compiler-load-dependency-catalog-data-empty) : CompilerLoadDependencyCatalogData
  (CompilerLoadDependencyCatalogData
    (cast 0 : u64)
    (__tl_make-array i64 0)
    (__tl_make-array CompilerLoadDependencyCatalogList 0)
    (__tl_make-array i64 0)
    (__tl_make-array String 0)))

;; What answers a session's source reads during an overlay check (#7455). While
;; `active`, an admitted overlay entry answers its canonical path, every other
;; source is read as usual, and each consumed source is recorded in `ledger`,
;; which allocates in `owner-arena` so it outlives per-file scratch arenas.
(defstruct CompilerLoadSourceProvider
  (active bool)
  (overlay source_overlay.CompilerSourceOverlay)
  (ledger source_overlay.CompilerSourceLedger)
  (owner-arena i64))

;; Job-scoped multi-bundle TLI catalog (sysroot stdlib.tli + transitive package
;; dependency .tli bundles) and hydrated semantic sidecar. Each bundle owns its
;; own arena so `compiler-load-session-state-tli-release!` destroys every byte
;; deterministically at job end or reset.
(defstruct CompilerLoadTliCatalogBox
  (multi tli_hydrate.TliMultiCatalog)
  (facts tli_hydrate.TliHydratedFacts)
  ;; The source-stdlib symbols the dependency archives link (#11970).
  (source-providers svec.Vec)
  (package-tli-hits i64))

(defenum ResultCompilerLoadPackageTliHydrate
  (:must-use)
  (Ok
    ast.AstDeclList
    ast.AstDeclPathList
    ast.AstDeclModuleList
    sym_i64_env.SymI64Env
    i64)
  (Missing)
  (Err (Box cdiag.CompilerDiagnostic)))

(defenum ResultCompilerLoadPackageDepImport
  (:must-use)
  (Ok
    ast.AstDeclList
    ast.AstDeclPathList
    ast.AstDeclModuleList
    sym_i64_env.SymI64Env
    i64)
  (Err (Box cdiag.CompilerDiagnostic)))

(define (compiler-load-tli-ptr-cell) : (__tl_dyn-array i64)
  (__tl_make-array i64 6))

;; Loader cache and traversal data is owned by an explicit session state. The
;; no-argument compatibility helpers below are serial/test-only adapters over
;; the active state pointer. State-owned driver reset paths use the explicit
;; APIs so resetting one job cannot mutate another job's storage.
;; These graph-wide inputs are copied into the existing TLI catalog arena.
;; Keep spellings rather than intern IDs across package parsing boundaries.
(defenum CompilerLoadPackageGraphInputs
  (Absent)
  (Present
    target_cfg.CompilerTargetCfg
    cfg_core.CompilerCfgSnapshot
    svec.Vec
    bool))

;: A module view of a multi-view (package-graph) load (#12266): a module read
;: from one source under one set of roots and cfgs, identified by its canonical
;: name, the arm each cfg site kept, its includes and each import's declared
;: module and canonical name. NAMES are the cfgs its closure read. Its import
;: CONTEXT counts only when the closure read through it (LOCAL?).
(defstruct CompilerLoadModuleView
  (key i64)
  (path-id i64)
  (module-id i64)
  (owned-id i64)
  (names sym_i64_env.SymI64Env)
  (identity i64)
  (context i64)
  (local? bool))

;; The cfgs a loader parse of PATH-ID read, and the arms it kept.
(defstruct CompilerLoadParseLog
  (path-id i64)
  (names sym_i64_env.SymI64Env)
  (outcomes i64))

;; ROOT is the root package load's cfgs (prelude first). TESTED are the stdlib
;; directories inside the root package: its own `stdlib/` and its roots there.
(defstruct CompilerLoadModuleViews
  (views (__tl_dyn-array CompilerLoadModuleView))
  (open (__tl_dyn-array i64))
  (depth i64)
  (parses (__tl_dyn-array CompilerLoadParseLog))
  (root sym_i64_env.SymI64Env)
  (tested (__tl_dyn-array String)))

;; Views hold for one package load, parse logs for the session.
(define (compiler-load-module-views-new
  [parses : (__tl_dyn-array CompilerLoadParseLog)]
  [root : sym_i64_env.SymI64Env]
  [tested : (__tl_dyn-array String)]) : CompilerLoadModuleViews
  (CompilerLoadModuleViews
    (__tl_make-array CompilerLoadModuleView 0)
    (__tl_make-array i64 0)
    0
    parses
    root
    tested))

(defstruct CompilerLoadPackageSourceOptions
  (cfgs sym_i64_env.SymI64Env)
  (stdlib-roots svec.Vec))

;; A lazy-skipped import kept for replay when reflection becomes observable.
(defstruct CompilerLoadDeferredImport
  (package? bool)
  (resolved String)
  (resolved-id i64)
  (import-path String)
  (expected-module ast.AstMaybeModuleName)
  (import-root String)
  (cfgs sym_i64_env.SymI64Env)
  (importer-source-module String)
  (importer-source-module-id i64)
  (manifest-dir String)
  (source-root String)
  (fallback String)
  (source-fallback String)
  (source-fallback-id-hint i64))

(clone_gen.gen-clone CompilerLoadDeferredImport)

(defstruct CompilerLoadDeferredImportList
  (slots (__tl_dyn-array CompilerLoadDeferredImport))
  (len i64))

(define (compiler-load-deferred-import-list-empty) : CompilerLoadDeferredImportList
  (CompilerLoadDeferredImportList
    (__tl_make-array CompilerLoadDeferredImport 0)
    0))

;; Copy handle into `compiler-load-slot-registry.session-slots`.
;; `shared-address` carries the single monotonic per-session identity validated
;; on every slot access, install, and retire. `abi-pad` (always 0) keeps the
;; `Copy` handle at 24 bytes (> 16 bytes) so TypeLisp classifies it as
;; memory-backed and permits `(&mut load CompilerLoadSessionState)` borrows
;; retained inside driver and lowering context records (E0207).
(defstruct CompilerLoadSessionState
  (slot i64)
  (shared-address u64)
  (abi-pad u64))

(defstruct CompilerLoadSessionData
  (cache-enabled (__tl_dyn-array bool))
  (program-cache-enabled (__tl_dyn-array bool))
  (ast-floor (__tl_dyn-array i64))
  (ty-floor (__tl_dyn-array i64))
  (intern-floor (__tl_dyn-array i64))
  (program-cache (__tl_dyn-array CompilerLoadProgramCacheSlot))
  (program-admission (__tl_dyn-array CompilerLoadProgramAdmissionSlot))
  (program-cache-ready (__tl_dyn-array bool))
  (program-admission-ready (__tl_dyn-array bool))
  (program-cache-hit-count (__tl_dyn-array i64))
  (program-cache-miss-count (__tl_dyn-array i64))
  (program-cache-store-count (__tl_dyn-array i64))
  (runtime-prelude-cache (__tl_dyn-array CompilerLoadPreludeCacheSlot))
  (runtime-prelude-cache-ready (__tl_dyn-array bool))
  (dotted-path-cache-ready (__tl_dyn-array bool))
  (dotted-path-cache-keys (__tl_dyn-array i64))
  (dotted-path-cache-values (__tl_dyn-array String))
  (dotted-path-cache-generation (__tl_dyn-array i64))
  (surface-summaries (__tl_dyn-array CompilerLoadSurfaceSummaryList))
  (surface-summary-load-depth (__tl_dyn-array i64))
  (lazy-import-skip-record-count (__tl_dyn-array i64))
  (deferred-imports (__tl_dyn-array CompilerLoadDeferredImportList))
  (reflection-observable (__tl_dyn-array bool))
  (lazy-qualified-observer CompilerLoadLazyQualifiedObserverState)
  (embedded-stdlib-provenance CompilerLoadEmbeddedStdlibProvenanceState)
  (dependency-catalog CompilerLoadDependencyCatalogRegistry)
  (owns-dependency-catalog bool)
  ;; Verification policy is snapshotted per package build before admission.
  ;; A process environment lookup must never become mutable route state shared
  ;; by interleaved compiler jobs.
  (dependency-tlci-force-source (__tl_dyn-array bool))
  (package-release (__tl_dyn-array bool))
  (invocation-paths (__tl_dyn-array cli_option.CompilerInvocationPaths))
  (manifests (__tl_dyn-array CompilerPackageManifestInput))
  ;; Intern table this session's floor bookkeeping is bound to once
  ;; `compiler-load-session-state-use-with-intern-state!` installs it; the
  ;; ready flag keeps legacy sessions on the compatibility-global floor path.
  (intern-state (__tl_dyn-array ci.InternCompatState))
  (intern-state-ready (__tl_dyn-array bool))
  ;; Standalone tools own the compatibility default session and may retire all
  ;; of its process-global state before compiling. Driver-owned sessions must
  ;; instead keep every id-keyed cache valid until the driver retires them.
  (standalone-reset-safe (__tl_dyn-array bool))
  ;; Surface summaries must outlive macro scratch, but no summary payload may
  ;; accumulate in the process-lived session owner across batch entries. The
  ;; mutable handle names a dedicated, resettable payload arena.
  (surface-summary-owner-arena (__tl_dyn-array i64))
  ;; Owner arena captured when this session was allocated.
  (owner-arena i64)
  (owner-arena-handle arena.Arena)
  (shared-address u64)
  (dotted-path-cache-owner-arena (__tl_dyn-array i64))
  (embedded-provenance-owner-arena (__tl_dyn-array i64))
  (source-provider (__tl_dyn-array CompilerLoadSourceProvider))
  (tli-catalog-ptr (__tl_dyn-array i64))
  (package-graph-inputs (__tl_dyn-array CompilerLoadPackageGraphInputs))
  (module-views (__tl_dyn-array CompilerLoadModuleViews))
  ;; Independent failures of the top-level load in progress, in traversal
  ;; order: recovered parse diagnostics and unknown-import diagnostics. The
  ;; depth-0 frame empties it and fails with the last one (or its fatal error,
  ;; appended).
  (partial-diagnostics (__tl_dyn-array cdiag.CompilerDiagnosticList))
  ;; The deduplicated list of the last depth-0 load that failed that way, kept
  ;; for `compiler-load-session-take-load-diagnostics`.
  (load-diagnostics (__tl_dyn-array cdiag.CompilerDiagnosticList))
  ;; Programs parsed by the top-level load in progress; see
  ;; CompilerLoadParsedProgramSlot. Slot storage lives in `owner-arena`.
  (parsed-programs (__tl_dyn-array CompilerLoadParsedPrograms))
  (entry-sources (__tl_dyn-array i64))
  (file-modules (__tl_dyn-array i64))
  (program-cache-verify-disk (__tl_dyn-array bool))
  (last-disk-read-fingerprint (__tl_dyn-array CompilerLoadDiskFingerprint))
  (disk-observer (__tl_dyn-array CompilerLoadDiskObserver)))

;; Process-lifetime arena (`0`) captured at module startup so persistent slot
;; tables and free lists never allocate inside transient compile/job arenas.
(define compiler-load-session-slot-arena : arena.Arena
  (arena.current))

(define (compiler-load-session-data-empty) : CompilerLoadSessionData
  (CompilerLoadSessionData
    (__tl_make-array bool 0)
    (__tl_make-array bool 0)
    (__tl_make-array i64 0)
    (__tl_make-array i64 0)
    (__tl_make-array i64 0)
    (__tl_make-array CompilerLoadProgramCacheSlot 0)
    (__tl_make-array CompilerLoadProgramAdmissionSlot 0)
    (__tl_make-array bool 0)
    (__tl_make-array bool 0)
    (__tl_make-array i64 0)
    (__tl_make-array i64 0)
    (__tl_make-array i64 0)
    (__tl_make-array CompilerLoadPreludeCacheSlot 0)
    (__tl_make-array bool 0)
    (__tl_make-array bool 0)
    (__tl_make-array i64 0)
    (__tl_make-array String 0)
    (__tl_make-array i64 0)
    (__tl_make-array CompilerLoadSurfaceSummaryList 0)
    (__tl_make-array i64 0)
    (__tl_make-array i64 0)
    (__tl_make-array CompilerLoadDeferredImportList 0)
    (__tl_make-array bool 0)
    (CompilerLoadLazyQualifiedObserverState
      (__tl_make-array bool 0)
      (__tl_make-array i64 0)
      (__tl_make-array sym_i64_env.SymI64Env 0)
      (__tl_make-array CompilerLoadLazyQualifiedObserverStack 0))
    (CompilerLoadEmbeddedStdlibProvenanceState
      (__tl_make-array sym_i64_env.SymI64Env 0)
      (__tl_make-array sym_i64_env.SymI64Env 0)
      (__tl_make-array sym_i64_env.SymI64Env 0)
      (__tl_make-array sym_i64_env.SymI64Env 0)
      (__tl_make-array sym_i64_env.SymI64Env 0)
      (__tl_make-array (__tl_dyn-array String) 0)
      (__tl_make-array sym_i64_env.SymI64Env 0)
      (__tl_make-array bool 0)
      (__tl_make-array CompilerLoadPreludeFailure 0)
      (__tl_make-array CompilerLoadStdlibProofs 0))
    (CompilerLoadDependencyCatalogRegistry 0 (cast 0 : u64))
    false
    (__tl_make-array bool 0)
    (__tl_make-array bool 0)
    (__tl_make-array cli_option.CompilerInvocationPaths 0)
    (__tl_make-array CompilerPackageManifestInput 0)
    (__tl_make-array ci.InternCompatState 0)
    (__tl_make-array bool 0)
    (__tl_make-array bool 0)
    (__tl_make-array i64 0)
    0
    compiler-load-session-slot-arena
    (cast 0 : u64)
    (__tl_make-array i64 0)
    (__tl_make-array i64 0)
    (__tl_make-array CompilerLoadSourceProvider 0)
    (__tl_make-array i64 0)
    (__tl_make-array CompilerLoadPackageGraphInputs 0)
    (__tl_make-array CompilerLoadModuleViews 0)
    (__tl_make-array cdiag.CompilerDiagnosticList 0)
    (__tl_make-array cdiag.CompilerDiagnosticList 0)
    (__tl_make-array CompilerLoadParsedPrograms 0)
    (__tl_make-array i64 0)
    (__tl_make-array i64 0)
    (__tl_make-array bool 0)
    (__tl_make-array CompilerLoadDiskFingerprint 0)
    (__tl_make-array CompilerLoadDiskObserver 0)))

(define (compiler-load-session-slots-make [cap : i64]) : (__tl_dyn-array
    CompilerLoadSessionData)
  (let
    [slots : (__tl_dyn-array CompilerLoadSessionData)
      (__tl_make-array (compiler-load-session-data-empty))]
    (for [_index (iterator.range 1 cap)]
      (__tl_array-push! slots (compiler-load-session-data-empty)))
    slots))

(defstruct CompilerLoadSlotFreeList
  (slots (__tl_dyn-array i64))
  (count i64))

;; Process-lifetime arena (`0`) slot tables and free lists consolidated into
;; one registry so persistent tables never allocate inside transient compile
;; arenas and module state stays behind a single mutable root.
;; `free-lists` slot 0 tracks recycled dependency catalog slots; slot 1 tracks
;; recycled session slots.
(defstruct CompilerLoadSlotRegistry
  (catalog-slots (__tl_dyn-array CompilerLoadDependencyCatalogData))
  (catalog-slot-count i64)
  (catalog-next-id u64)
  (session-slots (__tl_dyn-array CompilerLoadSessionData))
  (session-slot-count i64)
  (session-next-id u64)
  (free-lists (__tl_dyn-array CompilerLoadSlotFreeList)))

(define (compiler-load-slot-registry-init) : CompilerLoadSlotRegistry
  (let
    [free-lists : (__tl_dyn-array CompilerLoadSlotFreeList)
      (__tl_make-array (CompilerLoadSlotFreeList (__tl_make-array i64 16) 0))]
    (__tl_array-push!
      free-lists
      (CompilerLoadSlotFreeList (__tl_make-array i64 16) 0))
    (CompilerLoadSlotRegistry
      (__tl_make-array CompilerLoadDependencyCatalogData 16)
      1
      (cast 1 : u64)
      (compiler-load-session-slots-make 16)
      1
      (cast 1 : u64)
      free-lists)))

(define compiler-load-slot-registry : CompilerLoadSlotRegistry
  (compiler-load-slot-registry-init))

(define (compiler-load-slot-free-pop! [kind : i64]) : i64
  (let
    [count : i64 (array-ref compiler-load-slot-registry.free-lists kind).count]
    (if (> count 0)
      (let
        [next-count : i64 (- count 1)]
        (set!
          (array-ref compiler-load-slot-registry.free-lists kind).count
          next-count)
        (array-ref
          (array-ref compiler-load-slot-registry.free-lists kind).slots
          next-count))
      0)))

(define (compiler-load-slot-free-push! [kind : i64] [slot : i64]) : unit
  (in-arena
    compiler-load-session-slot-arena
    (let
      [count : i64
        (array-ref compiler-load-slot-registry.free-lists kind).count]
      [old-cap : i64
        (array-length
          (array-ref compiler-load-slot-registry.free-lists kind).slots)]
      (when
        (>= count old-cap)
        (let
          [next-cap : i64
            (if (< old-cap 16)
              16
              (* old-cap 2))]
          [next : (__tl_dyn-array i64) (__tl_make-array i64 next-cap)]
          (for [index (iterator.range 0 count)]
            (set!
              (array-ref next index)
              (array-ref
                (array-ref compiler-load-slot-registry.free-lists kind).slots
                index)))
          (set!
            (array-ref compiler-load-slot-registry.free-lists kind).slots
            next)))
      (set!
        (array-ref
          (array-ref compiler-load-slot-registry.free-lists kind).slots
          count)
        slot)
      (set!
        (array-ref compiler-load-slot-registry.free-lists kind).count
        (+ count 1)))))

(define (compiler-load-session-slot-abort)
  (:cold) : never
  (abort.compiler-abort
    "tl: compiler_load: stale or invalid CompilerLoadSessionState handle\n"))

(define (compiler-load-catalog-slot-abort)
  (:cold) : never
  (abort.compiler-abort
    "tl: compiler_load: stale or invalid CompilerLoadDependencyCatalogRegistry handle\n"))

(define (compiler-load-session-validated-slot
  [slot : i64]
  [shared-address : u64]) : i64
  (if (and
    (> slot 0)
    (< slot compiler-load-slot-registry.session-slot-count)
    (!= shared-address (cast 0 : u64))
    (=
      (array-ref compiler-load-slot-registry.session-slots slot).shared-address
      shared-address))
    slot
    (compiler-load-session-slot-abort)))

(define (compiler-load-catalog-validated-slot [slot : i64] [id : u64]) : i64
  (if (and
    (> slot 0)
    (< slot compiler-load-slot-registry.catalog-slot-count)
    (!= id (cast 0 : u64))
    (= (array-ref compiler-load-slot-registry.catalog-slots slot).id id))
    slot
    (compiler-load-catalog-slot-abort)))

(define (compiler-load-catalog-validated-slot-for-handle
  [catalog : CompilerLoadDependencyCatalogRegistry]) : i64
  (compiler-load-catalog-validated-slot catalog.slot catalog.id))

(defmacro (compiler-load-session-data [state : Expr]) : Expr
  `(array-ref
    compiler-load-slot-registry.session-slots
    (compiler-load-session-validated-slot
      (__tl-project-field ,state slot)
      (__tl-project-field ,state shared-address))))

(defmacro (compiler-load-session-invocation-paths-ref [state : Expr]) : Expr
  `(array-ref
    (__tl-project-field (compiler-load-session-data ,state) invocation-paths)
    0))

(defmacro (compiler-load-session-catalog-data [state : Expr]) : Expr
  `(array-ref
    compiler-load-slot-registry.catalog-slots
    (compiler-load-catalog-validated-slot-for-handle
      (__tl-project-field
        (compiler-load-session-data ,state)
        dependency-catalog))))

(define (compiler-load-dependency-catalog-slots-move!
  [old : (&mut (__tl_dyn-array CompilerLoadDependencyCatalogData))]
  [next : (&mut (__tl_dyn-array CompilerLoadDependencyCatalogData))]
  [count : i64]) : unit
  (for [index (iterator.range 0 count)]
    (set!
      (array-ref next index)
      (replace!
        (array-ref old index)
        (compiler-load-dependency-catalog-data-empty)))))

(define (compiler-load-dependency-catalog-slots-grow!) : unit
  (in-arena
    compiler-load-session-slot-arena
    (let
      [old-cap : i64 (array-length compiler-load-slot-registry.catalog-slots)]
      [next-cap : i64
        (if (< old-cap 16)
          16
          (* old-cap 2))]
      [next : (__tl_dyn-array CompilerLoadDependencyCatalogData)
        (__tl_make-array CompilerLoadDependencyCatalogData next-cap)]
      (compiler-load-dependency-catalog-slots-move!
        (&mut compiler-load-slot-registry.catalog-slots)
        (&mut next)
        compiler-load-slot-registry.catalog-slot-count)
      (set! compiler-load-slot-registry.catalog-slots next))))

(define (compiler-load-dependency-catalog-slot-alloc!
  [data : CompilerLoadDependencyCatalogData]) : CompilerLoadDependencyCatalogRegistry
  (let
    [recycled : i64 (compiler-load-slot-free-pop! 0)]
    [slot : i64
      (if (> recycled 0)
        recycled
        (let
          [next : i64 compiler-load-slot-registry.catalog-slot-count]
          (when
            (>= next (array-length compiler-load-slot-registry.catalog-slots))
            (compiler-load-dependency-catalog-slots-grow!))
          (set! compiler-load-slot-registry.catalog-slot-count (+ next 1))
          next))]
    [id : u64 compiler-load-slot-registry.catalog-next-id]
    (set! compiler-load-slot-registry.catalog-next-id (+ id (cast 1 : u64)))
    (set! data.id id)
    (set! (array-ref compiler-load-slot-registry.catalog-slots slot) data)
    (CompilerLoadDependencyCatalogRegistry slot id)))

(define (compiler-load-dependency-catalog-registry-new) : CompilerLoadDependencyCatalogRegistry
  (compiler-load-dependency-catalog-slot-alloc!
    (CompilerLoadDependencyCatalogData
      (cast 0 : u64)
      (__tl_make-array 0)
      (__tl_make-array (compiler-load-dependency-catalog-empty-list))
      (__tl_make-array 0)
      (__tl_make-array ""))))

(define (compiler-load-session-slots-move!
  [old : (&mut (__tl_dyn-array CompilerLoadSessionData))]
  [next : (&mut (__tl_dyn-array CompilerLoadSessionData))]
  [count : i64]) : unit
  (for [index (iterator.range 0 count)]
    (set!
      (array-ref next index)
      (replace! (array-ref old index) (compiler-load-session-data-empty)))))

(define (compiler-load-session-slots-grow!) : unit
  (in-arena
    compiler-load-session-slot-arena
    (let
      [old-cap : i64 (array-length compiler-load-slot-registry.session-slots)]
      [next-cap : i64
        (if (< old-cap 16)
          16
          (* old-cap 2))]
      [next : (__tl_dyn-array CompilerLoadSessionData)
        (compiler-load-session-slots-make next-cap)]
      (compiler-load-session-slots-move!
        (&mut compiler-load-slot-registry.session-slots)
        (&mut next)
        compiler-load-slot-registry.session-slot-count)
      (set! compiler-load-slot-registry.session-slots next))))

(define (compiler-load-session-slot-alloc! [data : CompilerLoadSessionData]) : CompilerLoadSessionState
  (let
    [recycled : i64 (compiler-load-slot-free-pop! 1)]
    [slot : i64
      (if (> recycled 0)
        recycled
        (let
          [next : i64 compiler-load-slot-registry.session-slot-count]
          (when
            (>= next (array-length compiler-load-slot-registry.session-slots))
            (compiler-load-session-slots-grow!))
          (set! compiler-load-slot-registry.session-slot-count (+ next 1))
          next))]
    [id : u64 compiler-load-slot-registry.session-next-id]
    (set! compiler-load-slot-registry.session-next-id (+ id (cast 1 : u64)))
    (set! data.shared-address id)
    (set! (array-ref compiler-load-slot-registry.session-slots slot) data)
    (CompilerLoadSessionState slot id (cast 0 : u64))))

;; Per-source traversal data stays explicit without widening the hot recursive
;; declaration-loader call for each independently owned field.
(defstruct CompilerLoadTraversalContext
  (:lifetimes scan)
  (importer-path-id i64)
  (importer-decl-owner-id i64)
  ;; The owner id of the markers that resume the module being walked.
  (marker-owner-id i64)
  (importer-scan-decls (& scan ast.AstDeclList)))

(define (compiler-load-session-state-bool-cell [value : bool]) : (__tl_dyn-array
    bool)
  (__tl_make-array value))

(define (compiler-load-session-state-flags-new) : (__tl_dyn-array bool)
  ;; Slot 0 is cache-enabled; slot 1 records embedded-stdlib source use; slot 2
  ;; enables lazy imports. Keep the flags in one allocation so the published
  ;; seed backend does not cross its per-function aggregate-allocation label
  ;; limit here.
  (let
    [flags : (__tl_dyn-array bool) (__tl_make-array bool 3)]
    (set! (array-ref flags 2) true)
    flags))

(define (compiler-load-session-state-i64-cell [value : i64]) : (__tl_dyn-array
    i64)
  (__tl_make-array value))

(define (compiler-load-lazy-qualified-observer-stack-empty) : CompilerLoadLazyQualifiedObserverStack
  (CompilerLoadLazyQualifiedObserverStack
    (__tl_make-array CompilerLoadLazyQualifiedObserverFrame 0)
    0))

(define (compiler-load-lazy-qualified-observer-state-new) : CompilerLoadLazyQualifiedObserverState
  (let
    [flags : (__tl_dyn-array bool) (__tl_make-array bool 4)]
    [root-ids : (__tl_dyn-array i64) (__tl_make-array i64 2)]
    [member-sets : (__tl_dyn-array sym_i64_env.SymI64Env)
      (__tl_make-array sym_i64_env.SymI64Env 2)]
    [stack : (__tl_dyn-array CompilerLoadLazyQualifiedObserverStack)
      (__tl_make-array (compiler-load-lazy-qualified-observer-stack-empty))]
    (set! (array-ref member-sets 0) (sym_i64_env.sym-i64-empty))
    (set! (array-ref member-sets 1) (sym_i64_env.sym-i64-empty))
    (CompilerLoadLazyQualifiedObserverState flags root-ids member-sets stack)))

(define (compiler-load-session-state-bool-cell-get
  [cell : (& cell (__tl_dyn-array bool))]) : bool
  (array-ref cell 0))

(define compiler-load-no-stdlib-roots-cell : (__tl_dyn-array String)
  (__tl_make-array String 0))

;: The process-lived empty stdlib root list.
(define (compiler-load-no-stdlib-roots) : (__tl_dyn-array String)
  (unsafe
    (ptr-read (ptr-addr-of compiler-load-no-stdlib-roots-cell))))

(define (compiler-load-embedded-stdlib-provenance-state-new) : CompilerLoadEmbeddedStdlibProvenanceState
  (CompilerLoadEmbeddedStdlibProvenanceState
    (__tl_make-array (sym_i64_env.sym-i64-empty))
    (__tl_make-array (sym_i64_env.sym-i64-empty))
    (__tl_make-array (sym_i64_env.sym-i64-empty))
    (__tl_make-array (sym_i64_env.sym-i64-empty))
    (__tl_make-array (sym_i64_env.sym-i64-empty))
    (__tl_make-array (compiler-load-no-stdlib-roots))
    (__tl_make-array (sym_i64_env.sym-i64-empty))
    (compiler-load-session-state-bool-cell false)
    (__tl_make-array (CompilerLoadPreludeFailure -1 false))
    (__tl_make-array
      (CompilerLoadStdlibProofs (__tl_make-array CompilerLoadStdlibProof 0) 0 0))))

(define (compiler-load-source-provider-inactive) : CompilerLoadSourceProvider
  (CompilerLoadSourceProvider
    false
    (source_overlay.compiler-source-overlay-empty "")
    (source_overlay.compiler-source-ledger-new
      (source_overlay.compiler-source-overlay-default-limits))
    0))

(define (compiler-load-source-provider-cell) : (__tl_dyn-array
    CompilerLoadSourceProvider)
  (__tl_make-array (compiler-load-source-provider-inactive)))

(define (compiler-load-session-package-profile
  [state : (& CompilerLoadSessionState)]) : pkg_profile.PackageProfile
  (if (array-ref (compiler-load-session-data state).package-release 0)
    (pkg_profile.PackageProfile.Release)
    (pkg_profile.PackageProfile.Dev)))

(define (compiler-load-session-set-package-profile!
  [state : CompilerLoadSessionState]
  [profile : pkg_profile.PackageProfile]) : unit
  (set!
    (array-ref (compiler-load-session-data state).package-release 0)
    (pkg_profile.package-profile-release? (& profile))))

(define (compiler-load-session-state-new-with-reset-safety-and-catalog
  [standalone-reset-safe : bool]
  [catalog : CompilerLoadDependencyCatalogRegistry]
  [owns-dependency-catalog : bool]
  [profile : pkg_profile.PackageProfile]
  [invocation-paths : cli_option.CompilerInvocationPaths]
  [manifests : (__tl_dyn-array CompilerPackageManifestInput)]) : CompilerLoadSessionState
  (let
    [surface-summaries : (__tl_dyn-array CompilerLoadSurfaceSummaryList)
      (__tl_make-array (compiler-load-surface-summary-list-empty))]
    [surface-summary-load-depth : (__tl_dyn-array i64)
      (compiler-load-session-state-i64-cell 0)]
    [lazy-import-skip-record-count : (__tl_dyn-array i64)
      (compiler-load-session-state-i64-cell 0)]
    [deferred-imports : (__tl_dyn-array CompilerLoadDeferredImportList)
      (__tl_make-array (compiler-load-deferred-import-list-empty))]
    [reflection-observable : (__tl_dyn-array bool)
      (compiler-load-session-state-bool-cell false)]
    [lazy-qualified-observer : CompilerLoadLazyQualifiedObserverState
      (compiler-load-lazy-qualified-observer-state-new)]
    [initial : CompilerLoadSessionData
      (CompilerLoadSessionData
        (compiler-load-session-state-flags-new)
        (compiler-load-session-state-bool-cell true)
        (compiler-load-session-state-i64-cell 0)
        (compiler-load-session-state-i64-cell 0)
        (compiler-load-session-state-i64-cell 0)
        (__tl_make-array CompilerLoadProgramCacheSlot 256)
        (__tl_make-array CompilerLoadProgramAdmissionSlot 256)
        (compiler-load-session-state-bool-cell false)
        (compiler-load-session-state-bool-cell false)
        (compiler-load-session-state-i64-cell 0)
        (compiler-load-session-state-i64-cell 0)
        (compiler-load-session-state-i64-cell 0)
        (__tl_make-array CompilerLoadPreludeCacheSlot 16)
        (compiler-load-session-state-bool-cell false)
        (__tl_make-array bool compiler-load-dotted-path-cache-capacity)
        (__tl_make-array i64 compiler-load-dotted-path-cache-capacity)
        (__tl_make-array String compiler-load-dotted-path-cache-capacity)
        (compiler-load-session-state-i64-cell 0)
        surface-summaries
        surface-summary-load-depth
        lazy-import-skip-record-count
        deferred-imports
        reflection-observable
        lazy-qualified-observer
        (compiler-load-embedded-stdlib-provenance-state-new)
        catalog
        owns-dependency-catalog
        (compiler-load-session-state-bool-cell false)
        (compiler-load-session-state-bool-cell
          (pkg_profile.package-profile-release? (& profile)))
        (__tl_make-array invocation-paths)
        manifests
        (__tl_make-array ci.InternCompatState 1)
        (compiler-load-session-state-bool-cell false)
        (compiler-load-session-state-bool-cell standalone-reset-safe)
        (compiler-load-session-state-i64-cell 0)
        (arena.tl_arena_current)
        (arena.current)
        (cast 0 : u64)
        (compiler-load-session-state-i64-cell 0)
        (compiler-load-session-state-i64-cell 0)
        (compiler-load-source-provider-cell)
        (compiler-load-tli-ptr-cell)
        (__tl_make-array CompilerLoadPackageGraphInputs.Absent)
        (__tl_make-array
          (compiler-load-module-views-new
            (__tl_make-array CompilerLoadParseLog 0)
            (sym_i64_env.sym-i64-empty)
            (__tl_make-array String 0)))
        (__tl_make-array (cdiag.compiler-diagnostic-list-empty))
        (__tl_make-array (cdiag.compiler-diagnostic-list-empty))
        (__tl_make-array (compiler-load-parsed-programs-empty))
        (compiler-load-session-state-i64-cell 0)
        (compiler-load-session-state-i64-cell 0)
        (compiler-load-session-state-bool-cell false)
        (__tl_make-array (CompilerLoadDiskFingerprint 0 0 0))
        (__tl_make-array (compiler-load-disk-observer-empty)))]
    (compiler-load-session-slot-alloc! initial)))

(define (compiler-load-session-state-new-with-standalone-reset-safety
  [standalone-reset-safe : bool]) : CompilerLoadSessionState
  (compiler-load-session-state-new-with-reset-safety-and-catalog
    standalone-reset-safe
    (compiler-load-dependency-catalog-registry-new)
    true
    (pkg_profile.package-default-profile)
    (cli_option.compiler-invocation-paths)
    (__tl_make-array CompilerPackageManifestInput 0)))

(define (compiler-load-session-state-new-with-paths
  [standalone : bool]
  [paths : (& cli_option.CompilerInvocationPaths)]) : CompilerLoadSessionState
  (compiler-load-session-state-new-with-reset-safety-and-catalog
    standalone
    (compiler-load-dependency-catalog-registry-new)
    true
    (pkg_profile.package-default-profile)
    (cli_option.clone-compiler-invocation-paths paths)
    (__tl_make-array CompilerPackageManifestInput 0)))

;; Serial CLI helpers reset to the default session between input files. Keep
;; both selectors inside the invocation, then restore their previous owners.
(defstruct CompilerCommandSession
  (active CompilerLoadSessionState)
  (previous-default CompilerLoadSessionState)
  (inherited-disk-observer bool))

(define (compiler-command-session-enter
  [paths : (& cli_option.CompilerInvocationPaths)]) : CompilerCommandSession
  (compiler-command-session-enter-with-manifests
    paths
    (__tl_make-array CompilerPackageManifestInput 0)))

(define (compiler-command-session-enter-with-manifests
  [paths : (& cli_option.CompilerInvocationPaths)]
  [manifests : (__tl_dyn-array CompilerPackageManifestInput)]) : CompilerCommandSession
  (let
    [active : CompilerLoadSessionState
      (compiler-load-serial-test-session-state)]
    [_default-installed : unit (compiler-load-default-session-use!)]
    [previous-default : CompilerLoadSessionState
      (compiler-load-serial-test-session-state)]
    [child : CompilerLoadSessionState
      (compiler-load-session-state-new-with-reset-safety-and-catalog
        true
        (compiler-load-dependency-catalog-registry-new)
        true
        (pkg_profile.package-default-profile)
        (cli_option.clone-compiler-invocation-paths paths)
        manifests)]
    [inherited-observer : bool
      (if (compiler-load-session-state-disk-observer-active? (& active))
        (let
          [obs : CompilerLoadDiskObserver
            (owned_view.compiler-owned-element-view
              (compiler-load-session-data active).disk-observer
              0)]
          (owned_view.compiler-owned-cell-set!
            (compiler-load-session-data active).disk-observer
            0
            (compiler-load-disk-observer-empty))
          (owned_view.compiler-owned-cell-set!
            (compiler-load-session-data child).disk-observer
            0
            obs)
          true)
        false)]
    (compiler-load-default-session-state-set! child)
    (compiler-load-default-session-use!)
    (CompilerCommandSession active previous-default inherited-observer)))

(define (compiler-command-session-finish
  [previous : CompilerCommandSession]
  [status : i64]) : i64
  (let
    [displaced-active : CompilerLoadSessionState
      compiler-load-active-session-state]
    (compiler-load-default-session-use!)
    (compiler-load-tli-release!)
    (let
      [child : CompilerLoadSessionState
        (compiler-load-serial-test-session-state)]
      [released
        (compiler-load-session-state-dependency-catalog-release!
          (&mut (compiler-load-serial-test-session-state)))]
      (compiler-load-session-state-surface-summaries-reset! (& child))
      (compiler-load-session-state-embedded-provenance-reset! (& child))
      (compiler-load-session-state-dotted-path-cache-reset! child)
      (when
        (and
          previous.inherited-disk-observer
          (compiler-load-session-state-disk-observer-active? (& child)))
        (let
          [obs : CompilerLoadDiskObserver
            (owned_view.compiler-owned-element-view
              (compiler-load-session-data child).disk-observer
              0)]
          (owned_view.compiler-owned-cell-set!
            (compiler-load-session-data child).disk-observer
            0
            (compiler-load-disk-observer-empty))
          (when
            (>
              (array-length
                (compiler-load-session-data previous.active).disk-observer)
              0)
            (owned_view.compiler-owned-cell-set!
              (compiler-load-session-data previous.active).disk-observer
              0
              obs))))
      (compiler-load-default-session-state-set! previous.previous-default)
      (compiler-load-session-state-restore! previous.active)
      (compiler-load-session-state-retire! (& child))
      (compiler-load-session-state-retire! (& displaced-active))
      (match released
        [(Ok) status]
        [(Err message)
          (io.print-error message)
          1]))))

(define (compiler-load-clone-manifest-inputs
  [source : (& (__tl_dyn-array CompilerPackageManifestInput))]) : (__tl_dyn-array
    CompilerPackageManifestInput)
  (let
    [inputs : (__tl_dyn-array CompilerPackageManifestInput)
      (__tl_make-array CompilerPackageManifestInput (array-length source))]
    (for [i (iterator.range 0 (array-length inputs))]
      (set!
        (array-ref inputs i)
        (clone-compiler-package-manifest-input (& (array-ref source i)))))
    inputs))

(define (compiler-load-session-state-new-for-invocation
  [parent : (& CompilerLoadSessionState)]) : CompilerLoadSessionState
  (compiler-load-session-state-new-with-reset-safety-and-catalog
    true
    (compiler-load-dependency-catalog-registry-new)
    true
    (compiler-load-session-package-profile parent)
    (cli_option.clone-compiler-invocation-paths
      (& (compiler-load-session-invocation-paths-ref parent)))
    (compiler-load-clone-manifest-inputs
      (& (compiler-load-session-data parent).manifests))))

(define (compiler-load-session-state-new-for-package-child-with-owned-paths
  [parent : (& CompilerLoadSessionState)]
  [paths : cli_option.CompilerInvocationPaths]) : CompilerLoadSessionState
  (let
    [force-source : bool
      (compiler-load-session-state-dependency-tlci-force-source? parent)]
    [profile : pkg_profile.PackageProfile
      (compiler-load-session-package-profile parent)]
    [state : CompilerLoadSessionState
      (compiler-load-session-state-new-with-reset-safety-and-catalog
        true
        (compiler-load-session-data parent).dependency-catalog
        false
        profile
        paths
        (compiler-load-clone-manifest-inputs
          (& (compiler-load-session-data parent).manifests)))]
    (set!
      (array-ref
        (compiler-load-session-data state).dependency-tlci-force-source
        0)
      force-source)
    state))

;; A package child owns fresh parse caches and hydrated surfaces, but borrows the
;; enclosing package's admitted images. Its teardown must release only those
;; derived surfaces, never the enclosing catalog or its executable mappings.
(define (compiler-load-session-state-new-for-package-child
  [parent : (& CompilerLoadSessionState)]
  [paths : (& cli_option.CompilerInvocationPaths)]) : CompilerLoadSessionState
  (compiler-load-session-state-new-for-package-child-with-owned-paths
    parent
    (cli_option.clone-compiler-invocation-paths paths)))

(define (compiler-load-session-state-new) : CompilerLoadSessionState
  (compiler-load-session-state-new-with-standalone-reset-safety false))

(define (compiler-load-session-state-tli-active?
  [state : (& CompilerLoadSessionState)]) : bool
  (!= (array-ref (compiler-load-session-data state).tli-catalog-ptr 0) 0))

(define (compiler-load-session-state-tli-arena
  [state : (& CompilerLoadSessionState)]) : i64
  (let
    [addr : i64
      (array-ref (compiler-load-session-data state).tli-catalog-ptr 0)]
    (if (= addr 0)
      0
      (unsafe
        (deref (int->ptr (cast addr : u64) : (Ptr CompilerLoadTliCatalogBox))).multi.root-arena))))

(define (compiler-load-session-state-tli-arenas
  [state : (& CompilerLoadSessionState)]) : (__tl_dyn-array i64)
  (let
    [addr : i64
      (array-ref (compiler-load-session-data state).tli-catalog-ptr 0)]
    (if (= addr 0)
      (__tl_make-array i64 0)
      (unsafe
        (let
          [holder : CompilerLoadTliCatalogBox
            (ptr-read
              (int->ptr (cast addr : u64) : (Ptr CompilerLoadTliCatalogBox)))]
          (tli_hydrate.tli-multi-catalog-arenas (& holder.multi)))))))

(define (compiler-load-session-state-tli-release!
  [state : (& CompilerLoadSessionState)]) : unit
  (owned_view.compiler-owned-cell-set!
    (compiler-load-session-data state).embedded-stdlib-provenance.tli-stdlib-provenance-ids
    0
    (sym_i64_env.sym-i64-empty))
  (owned_view.compiler-owned-cell-set!
    (compiler-load-session-data state).package-graph-inputs
    0
    CompilerLoadPackageGraphInputs.Absent)
  (let
    [addr : i64
      (array-ref (compiler-load-session-data state).tli-catalog-ptr 0)]
    (when
      (!= addr 0)
      (unsafe
        (let
          [holder : CompilerLoadTliCatalogBox
            (ptr-read
              (int->ptr (cast addr : u64) : (Ptr CompilerLoadTliCatalogBox)))]
          [total-bundles : i64
            (tli_hydrate.tli-multi-bundle-count (& holder.multi))]
          [pkg-bundles : i64
            (if holder.multi.has-stdlib-bundle
              (- total-bundles 1)
              total-bundles)]
          [hydrated-pkg : i64
            (tli_hydrate.tli-multi-hydrated-package-bundle-count
              (& holder.multi))]
          [base : (MutPtr i64)
            (ptr-cast
              (__tl_array-data
                (compiler-load-session-data state).tli-catalog-ptr)
              : (MutPtr i64))]
          (ptr-write! (ptr-offset base 1) 1)
          (ptr-write! (ptr-offset base 2) pkg-bundles)
          (ptr-write! (ptr-offset base 3) hydrated-pkg)
          (ptr-write! (ptr-offset base 4) holder.facts.hydrated-module-count)
          (ptr-write! (ptr-offset base 5) holder.package-tli-hits)
          (ptr-write! base 0)
          (tli_hydrate.tli-multi-catalog-release! (& holder.multi)))))))

(define (compiler-load-session-state-tli-ensure-box!
  [state : (& CompilerLoadSessionState)]) : i64
  (let
    [existing : i64
      (array-ref (compiler-load-session-data state).tli-catalog-ptr 0)]
    (if (!= existing 0)
      existing
      (let
        [enclosing : i64 (arena.tl_arena_current)]
        [root-arena : i64 (arena.tl_arena_make)]
        (unsafe
          (arena.tl_arena_set root-arena))
        (let
          [multi : tli_hydrate.TliMultiCatalog
            (tli_hydrate.tli-multi-catalog-new root-arena)]
          [facts : tli_hydrate.TliHydratedFacts
            (tli_hydrate.tli-hydrated-facts-new 0)]
          [cell : (__tl_dyn-array CompilerLoadTliCatalogBox)
            (__tl_make-array CompilerLoadTliCatalogBox 1)]
          (set!
            (array-ref cell 0)
            (CompilerLoadTliCatalogBox multi facts (svec.new) 0))
          (let
            [addr : i64
              (unsafe
                (cast (ptr->int (__tl_array-data cell)) : i64))]
            ;; On-demand O2 / SPMD compact-IR hydration reads every attached
            ;; bundle through the box's multi-catalog.
            (set!
              (array-ref cell 0).facts.catalog-ptr
              (+
                addr
                (comptime (offset-of (type CompilerLoadTliCatalogBox) multi))))
            (set!
              (array-ref cell 0).facts.self-ptr
              (+
                addr
                (comptime (offset-of (type CompilerLoadTliCatalogBox) facts))))
            (unsafe
              (arena.tl_arena_set enclosing)
              (let
                [base : (MutPtr i64)
                  (ptr-cast
                    (__tl_array-data
                      (compiler-load-session-data state).tli-catalog-ptr)
                    : (MutPtr i64))]
                (ptr-write! base addr)
                (ptr-write! (ptr-offset base 1) 0)
                (ptr-write! (ptr-offset base 2) 0)
                (ptr-write! (ptr-offset base 3) 0)
                (ptr-write! (ptr-offset base 4) 0)
                (ptr-write! (ptr-offset base 5) 0)))
            addr))))))

(define (compiler-load-session-graph-debug-disabled?
  [state : (& CompilerLoadSessionState)]) : bool
  (match (&
    (array-ref (compiler-load-session-data state).package-graph-inputs 0))
    [(Absent) false]
    [(Present _ _ _ disabled) disabled]))

(define (compiler-load-session-state-set-package-graph-inputs!
  [state : (& CompilerLoadSessionState)]
  [target : target_cfg.CompilerTargetCfg]
  [cfgs : sym_i64_env.SymI64Env]
  [roots : (& svec.Vec)]
  [disable-debug : bool]) : unit
  (compiler-load-session-state-tli-ensure-box! state)
  (in-arena
    (unsafe
      (arena.from-raw-handle (compiler-load-session-state-tli-arena state)))
    (owned_view.compiler-owned-cell-set!
      (compiler-load-session-data state).package-graph-inputs
      0
      (CompilerLoadPackageGraphInputs.Present
        target
        (cfg_core.compiler-cfg-snapshot-from-env cfgs)
        (svec.clone-vec roots)
        disable-debug))))

(define (compiler-load-session-state-tli-attach-bundle!
  [state : (& CompilerLoadSessionState)]
  [bundle-arena : i64]
  [is-stdlib : bool]
  [package-name : String]
  [package-version : String]
  [package-root : String]
  [archive-path : String]
  [spmd-callables : tlci.TlciSpmdCallables]
  [directory : tli_codec.TliDirectory]
  [cfg-digest : (& (Array u8 32))]
  [cfgs : sym_i64_env.SymI64Env]) : tli_hydrate.TliMultiAttachResult
  (let
    [addr : i64 (compiler-load-session-state-tli-ensure-box! state)]
    (unsafe
      (let
        [p-ro : (Ptr CompilerLoadTliCatalogBox)
          (int->ptr (cast addr : u64) : (Ptr CompilerLoadTliCatalogBox))]
        [p-rw : (MutPtr CompilerLoadTliCatalogBox)
          (int->ptr (cast addr : u64) : (MutPtr CompilerLoadTliCatalogBox))]
        [holder : CompilerLoadTliCatalogBox (ptr-read p-ro)]
        (match holder
          [(CompilerLoadTliCatalogBox multi-v facts-v needed-v hits-v)
            (let
              [res : tli_hydrate.TliMultiAttachResult
                (tli_hydrate.tli-multi-catalog-attach-bundle!
                  (&mut multi-v)
                  bundle-arena
                  is-stdlib
                  package-name
                  package-version
                  package-root
                  archive-path
                  spmd-callables
                  directory
                  cfg-digest
                  cfgs)]
              (ptr-write!
                p-rw
                (CompilerLoadTliCatalogBox multi-v facts-v needed-v hits-v))
              res)])))))

(define (compiler-load-session-state-tli-attach!
  [state : (& CompilerLoadSessionState)]
  [tli-arena : i64]
  [_sysroot-dir : String]
  [archive-path : String]
  [catalog : tli_hydrate.TliCatalog]
  [cfgs : sym_i64_env.SymI64Env]) : unit
  (let
    [storage-arena : arena.Arena
      (unsafe
        (arena.from-raw-handle tli-arena))]
    [decoded : (__tl_dyn-array bool)
      (in-arena
        storage-arena
        (tli_hydrate.tli-catalog-decoded-flags (& catalog)))]
    [owned-cell : (__tl_dyn-array i64)
      (in-arena storage-arena (__tl_make-array catalog.owned-bytes))]
    (compiler-load-session-state-tli-attach-stdlib!
      state
      tli-arena
      true
      archive-path
      catalog.directory
      (& catalog.cfg-digest)
      cfgs
      catalog.records
      decoded
      owned-cell)))

(define (compiler-load-session-state-tli-attach-stdlib!
  [state : (& CompilerLoadSessionState)]
  [tli-arena : i64]
  [owns-arena : bool]
  [archive-path : String]
  [directory : tli_codec.TliDirectory]
  [cfg-digest : (& (Array u8 32))]
  [cfgs : sym_i64_env.SymI64Env]
  [records : (__tl_dyn-array tli.TliModuleRecord)]
  [record-decoded : (__tl_dyn-array bool)]
  [owned-bytes-cell : (__tl_dyn-array i64)]) : unit
  (compiler-load-session-state-tli-release! state)
  (let
    [addr : i64 (compiler-load-session-state-tli-ensure-box! state)]
    (unsafe
      (let
        [p-ro : (Ptr CompilerLoadTliCatalogBox)
          (int->ptr (cast addr : u64) : (Ptr CompilerLoadTliCatalogBox))]
        [p-rw : (MutPtr CompilerLoadTliCatalogBox)
          (int->ptr (cast addr : u64) : (MutPtr CompilerLoadTliCatalogBox))]
        [holder : CompilerLoadTliCatalogBox (ptr-read p-ro)]
        (match holder
          [(CompilerLoadTliCatalogBox multi-v facts-v needed-v hits-v)
            (let
              [res : tli_hydrate.TliMultiAttachResult
                (tli_hydrate.tli-multi-catalog-attach-stdlib-bundle!
                  (&mut multi-v)
                  tli-arena
                  owns-arena
                  archive-path
                  directory
                  cfg-digest
                  cfgs
                  records
                  record-decoded
                  owned-bytes-cell)]
              (ptr-write!
                p-rw
                (CompilerLoadTliCatalogBox multi-v facts-v needed-v hits-v))
              (match res
                [(Ok _) unit]
                [(Err _)
                  (compiler-load-session-state-tli-release! state)
                  (when
                    (and owns-arena (> tli-arena 0))
                    (arena.tl_arena_destroy tli-arena))]))])))))

(define (compiler-load-session-state-tli-attach-borrowed-bundle!
  [state : (& CompilerLoadSessionState)]
  [bundle-arena : i64]
  [is-stdlib : bool]
  [package-name : String]
  [package-version : String]
  [package-root : String]
  [archive-path : String]
  [directory : tli_codec.TliDirectory]
  [cfg-digest : (& (Array u8 32))]
  [cfgs : sym_i64_env.SymI64Env]
  [records : (__tl_dyn-array tli.TliModuleRecord)]
  [record-decoded : (__tl_dyn-array bool)]
  [owned-bytes-cell : (__tl_dyn-array i64)]) : tli_hydrate.TliMultiAttachResult
  (let
    [addr : i64 (compiler-load-session-state-tli-ensure-box! state)]
    (unsafe
      (let
        [p-ro : (Ptr CompilerLoadTliCatalogBox)
          (int->ptr (cast addr : u64) : (Ptr CompilerLoadTliCatalogBox))]
        [p-rw : (MutPtr CompilerLoadTliCatalogBox)
          (int->ptr (cast addr : u64) : (MutPtr CompilerLoadTliCatalogBox))]
        [holder : CompilerLoadTliCatalogBox (ptr-read p-ro)]
        (match holder
          [(CompilerLoadTliCatalogBox multi-v facts-v needed-v hits-v)
            (let
              [res : tli_hydrate.TliMultiAttachResult
                (tli_hydrate.tli-multi-catalog-attach-borrowed-bundle!
                  (&mut multi-v)
                  bundle-arena
                  is-stdlib
                  package-name
                  package-version
                  package-root
                  archive-path
                  directory
                  cfg-digest
                  cfgs
                  records
                  record-decoded
                  owned-bytes-cell)]
              (ptr-write!
                p-rw
                (CompilerLoadTliCatalogBox multi-v facts-v needed-v hits-v))
              res)])))))

(define (compiler-load-session-state-tli-hydrated-any?
  [state : (& CompilerLoadSessionState)]) : bool
  (let
    [addr : i64
      (array-ref (compiler-load-session-data state).tli-catalog-ptr 0)]
    (if (= addr 0)
      false
      (unsafe
        (let
          [holder : CompilerLoadTliCatalogBox
            (ptr-read
              (int->ptr (cast addr : u64) : (Ptr CompilerLoadTliCatalogBox)))]
          (> holder.facts.hydrated-module-count 0))))))

(define (compiler-load-session-state-tli-archives
  [state : (& CompilerLoadSessionState)]) : (__tl_dyn-array pa.Archive)
  (let
    [addr : i64
      (array-ref (compiler-load-session-data state).tli-catalog-ptr 0)]
    (if (= addr 0)
      (__tl_make-array pa.Archive 0)
      (unsafe
        (let
          [holder : CompilerLoadTliCatalogBox
            (ptr-read
              (int->ptr (cast addr : u64) : (Ptr CompilerLoadTliCatalogBox)))]
          (if (> holder.facts.hydrated-module-count 0)
            (tli_hydrate.tli-multi-hydrated-archives (& holder.multi))
            (__tl_make-array pa.Archive 0)))))))

(define (compiler-load-session-state-tli-stdlib-hydrated?
  [state : (& CompilerLoadSessionState)]) : bool
  (let
    [addr : i64
      (array-ref (compiler-load-session-data state).tli-catalog-ptr 0)]
    (if (= addr 0)
      false
      (unsafe
        (let
          [holder : CompilerLoadTliCatalogBox
            (ptr-read
              (int->ptr (cast addr : u64) : (Ptr CompilerLoadTliCatalogBox)))]
          (tli_hydrate.tli-multi-stdlib-hydrated? (& holder.multi)))))))

(define (compiler-load-session-state-hydrated-stdlib-sha256
  [state : (& CompilerLoadSessionState)]) : String
  (unless (compiler-load-session-state-tli-stdlib-hydrated? state) (return ""))
  (unsafe
    (let
      [holder : CompilerLoadTliCatalogBox
        (ptr-read
          (int->ptr
            (cast
              (array-ref (compiler-load-session-data state).tli-catalog-ptr 0)
              : u64)
            : (Ptr CompilerLoadTliCatalogBox)))]
      (tli_codec.tli-directory-snapshot-sha256
        (&
          (array-ref
            holder.multi.bundles.slots
            holder.multi.stdlib-bundle-index).directory)))))

(define (compiler-load-session-state-tli-startup-symbols
  [state : (& CompilerLoadSessionState)]) : (__tl_dyn-array String)
  (let
    [addr : i64
      (array-ref (compiler-load-session-data state).tli-catalog-ptr 0)]
    (if (= addr 0)
      (__tl_make-array String 0)
      (unsafe
        (let
          [holder : CompilerLoadTliCatalogBox
            (ptr-read
              (int->ptr (cast addr : u64) : (Ptr CompilerLoadTliCatalogBox)))]
          (if (> holder.facts.hydrated-module-count 0)
            (tli_hydrate.tli-multi-startup-archive-symbols (& holder.multi))
            (__tl_make-array String 0)))))))

(define (compiler-load-session-state-tli-facts-ptr
  [state : (& CompilerLoadSessionState)]) : i64
  (let
    [addr : i64
      (array-ref (compiler-load-session-data state).tli-catalog-ptr 0)]
    (if (= addr 0)
      0
      (unsafe
        (let
          [box-ptr : (Ptr CompilerLoadTliCatalogBox)
            (int->ptr (cast addr : u64) : (Ptr CompilerLoadTliCatalogBox))]
          [holder : CompilerLoadTliCatalogBox (ptr-read box-ptr)]
          (if (> holder.facts.hydrated-module-count 0)
            (+
              addr
              (-
                (cast (ptr->int (ptr-addr-of holder.facts)) : i64)
                (cast (ptr->int (ptr-addr-of holder)) : i64)))
            0))))))

;; Only the executable file driver runs the matching post-expansion projection.
;; Arm the next parsed file after the implicit prelude, never a dependency.
(define (compiler-load-plan-entry-projection!
  [state : (& CompilerLoadSessionState)]) : unit
  (let
    [addr : i64 (compiler-load-session-state-tli-facts-ptr state)]
    (when
      (!= addr 0)
      (unsafe
        (set!
          (deref
            (int->ptr (cast addr : u64) : (MutPtr tli_hydrate.TliHydratedFacts))).projection-end
          -2)))))

;; A closed entry has only named access to the modules it imports. Keep the
;; ordinary full declaration route for open imports, generators and source
;; dependencies. Exports need even unused externs for linker symbol collision
;; checks, and SPMD callables and templates can introduce new references after
;; expansion.
(define (compiler-load-entry-projection!
  [state : (& CompilerLoadSessionState)]
  [decls : (& ast.AstDeclList)]) : unit
  (let
    [addr : i64
      (array-ref (compiler-load-session-data state).tli-catalog-ptr 0)]
    (when (= addr 0) (return unit))
    (unsafe
      (let
        [holder : (MutPtr CompilerLoadTliCatalogBox)
          (int->ptr (cast addr : u64) : (MutPtr CompilerLoadTliCatalogBox))]
        [roots : (__tl_dyn-array i64) (__tl_make-array i64 0)]
        (unless (= (deref holder).facts.projection-end -2) (return unit))
        (set! (deref holder).facts.projection-end -1)
        (let
          [held : CompilerLoadTliCatalogBox
            (ptr-read
              (int->ptr (cast addr : u64) : (Ptr CompilerLoadTliCatalogBox)))]
          (for [i (iterator.range 0 decls.len)]
            (match (ast.ast-decl-list-ref-borrowed decls i)
              [(Import _ (Spec (Module) path _ _ _))
                (let
                  [root : i64
                    (tli_hydrate.tli-multi-catalog-find-module
                      (& held.multi)
                      path)]
                  (when (< root 0) (return unit))
                  (__tl_array-push! roots root))]
              [(DefFn _ _ params _ _ (No))
                (when
                  (or
                    (ast.ast-decl-comptime-only?
                      (ast.ast-decl-list-ref-borrowed decls i))
                    (parser.ast-param-list-has-comptime? params))
                  (return unit))]
              [(or (Def _ _ _ _) (DefStruct _ _ _ _ _) (DefEnum _ _ _ _))
                (when
                  (ast.ast-decl-comptime-only?
                    (ast.ast-decl-list-ref-borrowed decls i))
                  (return unit))]
              [_ (return unit)]))
          (tli_hydrate.tli-multi-plan-deferral!
            (&mut held.multi)
            (&mut held.facts)
            (& roots))
          (ptr-write! holder held))))))

(define (compiler-load-session-state-tli-catalog-ptr
  [state : (& CompilerLoadSessionState)]) : i64
  (let
    [addr : i64
      (array-ref (compiler-load-session-data state).tli-catalog-ptr 0)]
    (if (= addr 0)
      0
      (unsafe
        (let
          [holder : CompilerLoadTliCatalogBox
            (ptr-read
              (int->ptr (cast addr : u64) : (Ptr CompilerLoadTliCatalogBox)))]
          (if (> holder.facts.hydrated-module-count 0)
            (+
              addr
              (comptime (offset-of (type CompilerLoadTliCatalogBox) multi)))
            0))))))

(define (compiler-load-tli-addr-has-module?
  [addr : i64]
  [module-name : (& str)]) : bool
  (if (= addr 0)
    false
    (unsafe
      (let
        [holder : CompilerLoadTliCatalogBox
          (ptr-read
            (int->ptr (cast addr : u64) : (Ptr CompilerLoadTliCatalogBox)))]
        (tli_hydrate.tli-multi-catalog-has-module? (& holder.multi) module-name)))))

(define (compiler-load-tli-addr-has-handwritten-module?
  [addr : i64]
  [module-name : (& str)]) : bool
  (if (= addr 0)
    false
    (unsafe
      (let
        [holder : CompilerLoadTliCatalogBox
          (ptr-read
            (int->ptr (cast addr : u64) : (Ptr CompilerLoadTliCatalogBox)))]
        (tli_hydrate.tli-multi-catalog-has-handwritten-module?
          (& holder.multi)
          module-name)))))

(define (compiler-load-session-state-tli-module-sha256
  [state : (& CompilerLoadSessionState)]
  [module-name : (& str)]) : tli_hydrate.TliOptionalDigest
  (let
    [addr : i64
      (array-ref (compiler-load-session-data state).tli-catalog-ptr 0)]
    (if (= addr 0)
      (tli_hydrate.TliOptionalDigest.None)
      (unsafe
        (let
          [holder : CompilerLoadTliCatalogBox
            (ptr-read
              (int->ptr (cast addr : u64) : (Ptr CompilerLoadTliCatalogBox)))]
          (tli_hydrate.tli-multi-catalog-module-sha256
            (& holder.multi)
            module-name))))))

(define (compiler-load-session-state-tli-has-package-root?
  [state : (& CompilerLoadSessionState)]
  [package-root : (& str)]) : bool
  (let
    [addr : i64
      (array-ref (compiler-load-session-data state).tli-catalog-ptr 0)]
    (if (= addr 0)
      false
      (unsafe
        (let
          [holder : CompilerLoadTliCatalogBox
            (ptr-read
              (int->ptr (cast addr : u64) : (Ptr CompilerLoadTliCatalogBox)))]
          (tli_hydrate.tli-multi-catalog-has-package-root?
            (& holder.multi)
            package-root))))))

;; Bundled modules that the bundled MODULE-NAME imports, as indices into
;; INDEX-OF.
(define (compiler-load-tli-addr-import-indices
  [addr : i64]
  [index-of : (& load_path_map.Map)]
  [module-name : (& str)]) : (__tl_dyn-array i64)
  (let
    [imports : svec.Vec
      (unsafe
        (let
          [holder : CompilerLoadTliCatalogBox
            (ptr-read
              (int->ptr (cast addr : u64) : (Ptr CompilerLoadTliCatalogBox)))]
          (tli_hydrate.tli-multi-catalog-module-import-names
            (& holder.multi)
            module-name)))]
    [out : (__tl_dyn-array i64) (__tl_make-array i64 (svec.len (& imports)))]
    (for [k (iterator.range 0 (svec.len (& imports)))]
      (set!
        (array-ref out k)
        (load_path_map.get-value-or index-of (svec.get (& imports) k "") -1)))
    out))

;; Load each `--extra-tli` module from source when ENTRY-PATH's import resolves
;; it to a readable file. A bundle is built for its own compile's cfg, so it
;; lacks the `(cfg test ...)` items that test code reaches. A module without
;; readable source stays served by its bundle, and when another bundled module
;; imports it, so does everything it imports: hydrating it needs them. A bundle
;; root (the producer's entry, imported by no bundled module) does not pin its
;; imports, or the producer's `main` would pin the whole bundle.
(define (compiler-load-session-state-tli-prefer-readable-sources!
  [state : (& CompilerLoadSessionState)]
  [entry-path : (& str)]
  [stdlib-roots : (& svec.Vec)]) : unit
  (let
    [addr : i64
      (array-ref (compiler-load-session-data state).tli-catalog-ptr 0)]
    (when
      (!= addr 0)
      (let
        [p-ro : (Ptr CompilerLoadTliCatalogBox)
          (unsafe
            (int->ptr (cast addr : u64) : (Ptr CompilerLoadTliCatalogBox)))]
        [names : svec.Vec
          (unsafe
            (let
              [holder : CompilerLoadTliCatalogBox (ptr-read p-ro)]
              (tli_hydrate.tli-multi-catalog-extra-module-names
                (& holder.multi))))]
        [count : i64 (svec.len (& names))]
        [index-of : load_path_map.Map (load_path_map.with-capacity count)]
        [readable : (__tl_dyn-array bool) (__tl_make-array bool count)]
        [imported : (__tl_dyn-array bool) (__tl_make-array bool count)]
        [kept : (__tl_dyn-array bool) (__tl_make-array bool count)]
        [pending : (__tl_dyn-array i64) (__tl_make-array i64 count)]
        [pending-len : i64 0]
        [deps-of : (__tl_dyn-array (__tl_dyn-array i64))
          (__tl_make-array (__tl_dyn-array i64) count)]
        [import-root : String (compiler-load-dirname entry-path)]
        (for [i (iterator.range 0 count)]
          (let
            [name : String (svec.get (& names) i "")]
            (load_path_map.insert-ref! (&mut index-of) (string.copy (& name)) i)
            (set!
              (array-ref readable i)
              (match (compiler-load-resolve-module-import-with-roots
                entry-path
                (string.copy (& import-root))
                (& name)
                stdlib-roots)
                [(Ok path)
                  (match (io.try-file-exists? (& path))
                    [(OkIoBool found) found]
                    [(ErrIoBool _) false])]
                [_ false]))))
        (for [i (iterator.range 0 count)]
          (let
            [deps : (__tl_dyn-array i64)
              (compiler-load-tli-addr-import-indices
                addr
                (& index-of)
                (& (svec.get (& names) i "")))]
            (for [k (iterator.range 0 (array-length deps))]
              (when
                (>= (array-ref deps k) 0)
                (set! (array-ref imported (array-ref deps k)) true)))
            (set! (array-ref deps-of i) deps)))
        (for [i (iterator.range 0 count)]
          (when
            (and (not (array-ref readable i)) (array-ref imported i))
            (set! (array-ref kept i) true)
            (set! (array-ref pending pending-len) i)
            (+= pending-len 1)))
        (let
          [head : i64 0]
          (while (< head pending-len)
            (let
              [deps : (& deps-of (__tl_dyn-array i64))
                (& (array-ref deps-of (array-ref pending head)))]
              (for [k (iterator.range 0 (array-length deps))]
                (let
                  [j : i64 (array-ref deps k)]
                  (when
                    (and (>= j 0) (not (array-ref kept j)))
                    (set! (array-ref kept j) true)
                    (set! (array-ref pending pending-len) j)
                    (+= pending-len 1))))
              (+= head 1))))
        (for [i (iterator.range 0 count)]
          (when
            (and (array-ref readable i) (not (array-ref kept i)))
            (unsafe
              (let
                [p-rw : (MutPtr CompilerLoadTliCatalogBox)
                  (int->ptr
                    (cast addr : u64)
                    : (MutPtr CompilerLoadTliCatalogBox))]
                [holder : CompilerLoadTliCatalogBox (ptr-read p-ro)]
                (match holder
                  [(CompilerLoadTliCatalogBox multi-v facts-v needed-v hits-v)
                    (tli_hydrate.tli-multi-catalog-forget-module!
                      (&mut multi-v)
                      (& (svec.get (& names) i "")))
                    (ptr-write!
                      p-rw
                      (CompilerLoadTliCatalogBox
                        multi-v
                        facts-v
                        needed-v
                        hits-v))])))))))))

(define (compiler-load-tli-addr-module-path
  [addr : i64]
  [module-name : (& str)]) : String
  (if (compiler-load-tli-addr-has-module? addr module-name)
    (if (compiler-load-string-prefix-at? module-name "stdlib." 0)
      (compiler-load-embedded-stdlib-provenance-path
        (& (compiler-load-dotted-module-path-uncached module-name)))
      (str_cat.str-cat "tli:" (string.copy module-name)))
    ""))

(define (compiler-load-tli-addr-contains-path? [addr : i64] [path : (& str)]) : bool
  (cond
    [(= addr 0) false]
    [(compiler-load-string-prefix-at? path "tli:" 0)
      (let
        [mod-name : String
          (string.substring path 4 (- (string.string-length path) 4))]
        (compiler-load-tli-addr-has-module? addr (& mod-name)))]
    [(compiler-load-embedded-path? path)
      (let
        [mod-name : String (compiler-load-canonical-module-id-from-path path)]
        (compiler-load-tli-addr-has-module? addr (& mod-name)))]
    [else false]))

(define (compiler-load-session-state-tli-has-module?
  [state : (& CompilerLoadSessionState)]
  [module-name : (& str)]) : bool
  (compiler-load-tli-addr-has-module?
    (array-ref (compiler-load-session-data state).tli-catalog-ptr 0)
    module-name))

(define (compiler-load-session-state-tli-has-handwritten-module?
  [state : (& CompilerLoadSessionState)]
  [module-name : (& str)]) : bool
  (compiler-load-tli-addr-has-handwritten-module?
    (array-ref (compiler-load-session-data state).tli-catalog-ptr 0)
    module-name))

(define (compiler-load-session-state-has-handwritten-source?
  [state : (& CompilerLoadSessionState)]
  [import-path : (& str)]
  [resolved : (& str)]) : bool
  (or
    (compiler-load-session-state-tli-has-handwritten-module? state import-path)
    (compiler-load-module-source-on-disk-with-state? state resolved)
    (match (compiler-load-embedded-stdlib-source-for-path resolved)
      [(CompilerEmbeddedStdlibSomeSource _) true]
      [(CompilerEmbeddedStdlibNoSource) false])))

(define compiler-load-tli-hydration-error-prefix : String
  "compiler-load: TLI hydration failed: ")

(define (compiler-load-tli-hydration-diagnostic
  [diag : (& cdiag.CompilerDiagnostic)]) : (Box cdiag.CompilerDiagnostic)
  (box
    (cdiag.compiler-diagnostic-with-message
      diag
      (str_cat.str-cat
        (string.copy (& compiler-load-tli-hydration-error-prefix))
        (cdiag.compiler-diagnostic-message diag)))))

(define (compiler-load-session-state-tli-hydrate-module!
  [state : (&mut state CompilerLoadSessionState)]
  [module-name : (& str)]
  [seen : sym_i64_env.SymI64Env]
  [stdlib-roots : (& svec.Vec)]
  [pools : ast.AstNodePoolContext]) : ResultCompilerLoadWithPaths
  (let
    [addr : i64
      (array-ref (compiler-load-session-data state).tli-catalog-ptr 0)]
    [macros-before : i64 (compiler-load-tli-facts-macro-count state)]
    (if (= addr 0)
      (Err
        (box
          (cdiag.compiler-diagnostic-at-start
            ""
            "compiler-load: TLI hydration failed: catalog is inactive")))
      (let
        [enclosing : i64 (arena.tl_arena_current)]
        [prev-pools : ast.AstPoolSelection (ast.ast-pool-selection-save)]
        ;; Ensure builtin intern IDs (such as `cbi.compiler-builtin-id-fix-empty`)
        ;; match the active intern table before hydrating preludes without parsing.
        (cbi.compiler-builtin-initialize-for-parse!)
        (unsafe
          (ast.ast-node-pool-context-install! pools))
        (let
          [projected : tli_hydrate.TliProjectClosureResult
            (unsafe
              (let
                [p-ro : (Ptr CompilerLoadTliCatalogBox)
                  (int->ptr (cast addr : u64) : (Ptr CompilerLoadTliCatalogBox))]
                [p-rw : (MutPtr CompilerLoadTliCatalogBox)
                  (int->ptr
                    (cast addr : u64)
                    : (MutPtr CompilerLoadTliCatalogBox))]
                [holder : CompilerLoadTliCatalogBox (ptr-read p-ro)]
                (match holder
                  [(CompilerLoadTliCatalogBox multi-v facts-v providers hits-v)
                    (let
                      [out : tli_hydrate.TliProjectClosureResult
                        (tli_hydrate.tli-multi-project-module-closure!
                          (&mut multi-v)
                          (&mut facts-v)
                          module-name
                          seen
                          pools)]
                      (ptr-write!
                        p-rw
                        (CompilerLoadTliCatalogBox
                          multi-v
                          facts-v
                          providers
                          hits-v))
                      out)])))]
          (ast.ast-node-pool-context-capture-writes! pools)
          (unsafe
            (ast.ast-pool-selection-restore! prev-pools))
          (unsafe
            (arena.tl_arena_set enclosing))
          (match projected
            [(Ok decls paths modules next-seen)
              (compiler-load-session-state-note-tli-macros! state macros-before)
              (compiler-load-session-state-note-tli-stdlib-paths!
                state
                (& decls)
                (& paths))
              (try
                (compiler-load-check-imported-closure
                  (& (deref state))
                  (& decls)
                  (& paths)
                  seen
                  false))
              (compiler-load-tli-complete-source-stdlib!
                state
                stdlib-roots
                pools
                decls
                paths
                modules
                next-seen)]
            [(Err failure)
              (Err
                (box
                  (cdiag.compiler-diagnostic-at-start
                    (string.copy module-name)
                    (str_cat.str-cat
                      (string.copy (& compiler-load-tli-hydration-error-prefix))
                      (string.copy (& failure.message))))))]))))))

(define (compiler-load-session-state-tli-hydrate-package-file!
  [state : (& state CompilerLoadSessionState)]
  [package-root : (& str)]
  [owned-path : (& str)]
  [candidate-module : (& str)]
  [seen : sym_i64_env.SymI64Env]
  [pools : ast.AstNodePoolContext]) : ResultCompilerLoadPackageTliHydrate
  (let
    [addr : i64
      (array-ref (compiler-load-session-data state).tli-catalog-ptr 0)]
    [macros-before : i64 (compiler-load-tli-facts-macro-count state)]
    (if (= addr 0)
      (ResultCompilerLoadPackageTliHydrate.Missing)
      (let
        [enclosing : i64 (arena.tl_arena_current)]
        [prev-pools : ast.AstPoolSelection (ast.ast-pool-selection-save)]
        (cbi.compiler-builtin-initialize-for-parse!)
        (unsafe
          (ast.ast-node-pool-context-install! pools))
        (let
          [result : ResultCompilerLoadPackageTliHydrate
            (unsafe
              (let
                [p-ro : (Ptr CompilerLoadTliCatalogBox)
                  (int->ptr (cast addr : u64) : (Ptr CompilerLoadTliCatalogBox))]
                [p-rw : (MutPtr CompilerLoadTliCatalogBox)
                  (int->ptr
                    (cast addr : u64)
                    : (MutPtr CompilerLoadTliCatalogBox))]
                [holder : CompilerLoadTliCatalogBox (ptr-read p-ro)]
                (match holder
                  [(CompilerLoadTliCatalogBox multi-v facts-v needed-v hits-v)
                    (let
                      [gids : (__tl_dyn-array i64)
                        (tli_hydrate.tli-multi-catalog-find-package-gids
                          (& multi-v)
                          package-root
                          owned-path
                          candidate-module)]
                      (if (= (array-length gids) 0)
                        (begin
                          (ptr-write!
                            p-rw
                            (CompilerLoadTliCatalogBox
                              multi-v
                              facts-v
                              needed-v
                              hits-v))
                          (ResultCompilerLoadPackageTliHydrate.Missing))
                        (let
                          [primary-name : String
                            (tli_hydrate.tli-multi-catalog-module-name-at
                              (& multi-v)
                              (array-ref gids 0))]
                          [primary-mod-id : i64 (ci.intern primary-name)]
                          [projected : tli_hydrate.TliProjectClosureResult
                            (tli_hydrate.tli-multi-project-gids-closure!
                              (&mut multi-v)
                              (&mut facts-v)
                              (& gids)
                              seen
                              pools)]
                          [next-hits : i64
                            (match (& projected)
                              [(Ok _ _ _ _) (+ hits-v 1)]
                              [_ hits-v])]
                          (ptr-write!
                            p-rw
                            (CompilerLoadTliCatalogBox
                              multi-v
                              facts-v
                              needed-v
                              next-hits))
                          (match projected
                            [(Ok decls paths modules next-seen)
                              (ResultCompilerLoadPackageTliHydrate.Ok
                                decls
                                paths
                                modules
                                next-seen
                                primary-mod-id)]
                            [(Err failure)
                              (ResultCompilerLoadPackageTliHydrate.Err
                                (box
                                  (cdiag.compiler-diagnostic-package-at-start
                                    CacheIntegrity
                                    (string.copy owned-path)
                                    (str_cat.str-cat
                                      (string.copy
                                        (&
                                          compiler-load-tli-hydration-error-prefix))
                                      (string.copy (& failure.message))))))]))))])))]
          (ast.ast-node-pool-context-capture-writes! pools)
          (unsafe
            (ast.ast-pool-selection-restore! prev-pools))
          (unsafe
            (arena.tl_arena_set enclosing))
          (match result
            [(ResultCompilerLoadPackageTliHydrate.Ok
              decls
              paths
              modules
              next-seen
              primary-mod-id)
              (compiler-load-session-state-note-tli-macros! state macros-before)
              (compiler-load-session-state-note-tli-stdlib-paths!
                state
                (& decls)
                (& paths))
              (ResultCompilerLoadPackageTliHydrate.Ok
                decls
                paths
                modules
                next-seen
                primary-mod-id)]
            [(ResultCompilerLoadPackageTliHydrate.Missing)
              (ResultCompilerLoadPackageTliHydrate.Missing)]
            [(ResultCompilerLoadPackageTliHydrate.Err diag)
              (ResultCompilerLoadPackageTliHydrate.Err diag)]))))))

;; STATE's catalog box, which the caller knows exists.
(define (compiler-load-tli-catalog [state : (& CompilerLoadSessionState)]) : (MutPtr
    CompilerLoadTliCatalogBox)
  (unsafe
    (int->ptr
      (cast
        (array-ref (compiler-load-session-data state).tli-catalog-ptr 0)
        : u64)
      : (MutPtr CompilerLoadTliCatalogBox))))

;: Part PART of a provider symbol `<owner>::<declared module>/<name>`
;: (#11970): 0 its owner, 1 its declared module, 2 its name; "" when malformed.
(define (compiler-load-provider-symbol-part [symbol : (& str)] [part : i64]) : String
  (let
    [colon : i64 (string.index-of-byte symbol 0 (cast 58 : u8))]
    [slash : i64 (string.index-of-byte symbol (+ colon 1) (cast 47 : u8))]
    (cond
      [(or (< colon 1) (< slash (+ colon 2))) ""]
      [(= part 0) (string.substring symbol 0 colon)]
      [(= part 1) (string.substring symbol (+ colon 2) (- slash (+ colon 2)))]
      [else
        (string.substring
          symbol
          (+ slash 1)
          (- (string.string-length symbol) (+ slash 1)))])))

;: The `source-provider` fields of a library's runtime inputs TEXT (#11970).
(define (compiler-load-session-state-tli-add-providers!
  [state : (& CompilerLoadSessionState)]
  [bundle : i64]
  [roots : (& svec.Vec)]
  [providers : (& svec.Vec)]
  [archive : (& pa.Archive)]) : unit
  (in-arena
    (unsafe
      (arena.from-raw-handle (compiler-load-session-state-tli-arena state)))
    (let
      [p : (MutPtr CompilerLoadTliCatalogBox) (compiler-load-tli-catalog state)]
      [catalog : CompilerLoadTliCatalogBox
        (unsafe
          (ptr-read p))]
      (set!
        (array-ref catalog.multi.bundles.slots bundle).stdlib-roots
        (svec.clone-vec roots))
      (set!
        (array-ref catalog.multi.bundles.slots bundle).archive
        (pa.clone-archive archive))
      (for [symbol providers]
        (svec.push-ref! (&mut catalog.source-providers) (string.copy symbol)))
      (unsafe
        (ptr-write! p catalog)))))

(define (compiler-load-provider-roots) : svec.Vec
  (if (compiler-load-tli-active?)
    (unsafe
      (ptr-read
        (compiler-load-tli-catalog (& compiler-load-active-session-state)))).source-providers
    (svec.new)))

(define (compiler-load-tli-active?) : bool
  (compiler-load-session-state-tli-active?
    (& compiler-load-active-session-state)))

(define (compiler-load-tli-release!) : unit
  (compiler-load-session-state-tli-release!
    (& compiler-load-active-session-state)))

(define (compiler-load-tli-facts-ptr) : i64
  (compiler-load-session-state-tli-facts-ptr
    (& compiler-load-active-session-state)))

(define (compiler-load-tli-has-module? [module-name : (& str)]) : bool
  (compiler-load-session-state-tli-has-module?
    (& compiler-load-active-session-state)
    module-name))

(define (compiler-load-standalone-session-state-new) : CompilerLoadSessionState
  (compiler-load-session-state-new-with-standalone-reset-safety true))

(define (compiler-load-session-state-set-dependency-tlci-force-source!
  [state : (& state CompilerLoadSessionState)]
  [force-source : bool]) : unit
  (owned_view.compiler-owned-cell-set!
    (compiler-load-session-data state).dependency-tlci-force-source
    0
    force-source))

(define (compiler-load-session-state-dependency-tlci-force-source?
  [state : (& state CompilerLoadSessionState)]) : bool
  (compiler-load-session-state-bool-cell-get
    (compiler-load-session-data state).dependency-tlci-force-source))

(define (compiler-load-dependency-tlci-force-source?) : bool
  (compiler-load-session-state-dependency-tlci-force-source?
    (& compiler-load-active-session-state)))

(define (compiler-load-session-state-dependency-catalog-handle
  [state : (& CompilerLoadSessionState)]) : CompilerLoadDependencyCatalogHandle
  (CompilerLoadDependencyCatalogHandle
    (cast
      (unsafe
        (ptr->int
          (ptr-cast
            (__tl_array-data (compiler-load-session-catalog-data state).entries)
            : (Ptr CompilerLoadDependencyCatalogList))))
      : i64)
    (cast
      (unsafe
        (ptr->int
          (ptr-cast
            (__tl_array-data
              (compiler-load-session-catalog-data state).generation)
            : (Ptr i64))))
      : i64)))

(define (compiler-load-dependency-catalog-handle-items
  [handle : (& CompilerLoadDependencyCatalogHandle)]) : CompilerLoadDependencyCatalogList
  (unsafe
    (ptr-read
      (int->ptr
        (cast handle.entries-address : u64)
        : (Ptr CompilerLoadDependencyCatalogList)))))

(define (compiler-load-dependency-catalog-handle-generation
  [handle : (& CompilerLoadDependencyCatalogHandle)]) : i64
  (unsafe
    (ptr-read (int->ptr (cast handle.generation-address : u64) : (Ptr i64)))))

(define (compiler-load-dependency-catalog-owner-arena
  [state : (& state CompilerLoadSessionState)]) : i64
  (array-ref (compiler-load-session-catalog-data state).owner-arena 0))

(define (compiler-load-dependency-catalog-owner-arena-ensure!
  [state : (& state CompilerLoadSessionState)]) : i64
  (let
    [owner : i64 (compiler-load-dependency-catalog-owner-arena state)]
    (if (> owner 0)
      owner
      (let
        [next : i64 (arena.tl_arena_make_small)]
        (owned_view.compiler-owned-cell-set!
          (compiler-load-session-catalog-data state).owner-arena
          0
          next)
        next))))

(define (compiler-load-dependency-catalog-key-copy
  [key : (& CompilerLoadDependencyCatalogKey)]) : CompilerLoadDependencyCatalogKey
  (CompilerLoadDependencyCatalogKey
    (string.copy (& key.canonical-root))
    (string.copy (& key.package-name))
    (string.copy (& key.package-version))
    (string.copy (& key.component-identity))
    key.source-digest
    key.image-content-hash
    key.host-platform
    key.callback-abi-version
    (string.copy (& key.compiler-identity))))

(define (compiler-load-dependency-catalog-generation
  [state : (& CompilerLoadSessionState)]) : i64
  (array-ref (compiler-load-session-catalog-data state).generation 0))

(define (compiler-load-dependency-catalog-entry-count
  [state : (& CompilerLoadSessionState)]) : i64
  (array-ref (compiler-load-session-catalog-data state).entries 0).len)

(define (compiler-load-dependency-catalog-key-eq?
  [left : (& left CompilerLoadDependencyCatalogKey)]
  [right : (& CompilerLoadDependencyCatalogKey)]) : bool
  (and
    (string.eq left.canonical-root right.canonical-root)
    (string.eq left.package-name right.package-name)
    (string.eq left.package-version right.package-version)
    (string.eq left.component-identity right.component-identity)
    (= left.source-digest right.source-digest)
    (= left.image-content-hash right.image-content-hash)
    (= left.host-platform right.host-platform)
    (= left.callback-abi-version right.callback-abi-version)
    (string.eq left.compiler-identity right.compiler-identity)))

(define (compiler-load-dependency-catalog-entry-release-mapping!
  [entry : CompilerLoadDependencyCatalogEntry]) : ResultCompilerLoadDependencyCatalogUnit
  (match entry.status
    [(TrustedCode loaded)
      (let
        [_ (try (tlci_loader_support.tlci-loader-release loaded))]
        Ok)]
    [_ Ok]))

(define (compiler-load-dependency-catalog-find-root-slot
  [items : (& items CompilerLoadDependencyCatalogList)]
  [canonical-root : (& canonical-root str)]) : i64
  (for [index (iterator.range 0 items.len)]
    (let
      [entry : (& items CompilerLoadDependencyCatalogEntry)
        (& (array-ref items.slots index))]
      (when (string.eq entry.key.canonical-root canonical-root) (return index))))
  -1)

(define (compiler-load-dependency-catalog-find-key-slot
  [state : (& state CompilerLoadSessionState)]
  [key : (& CompilerLoadDependencyCatalogKey)]) : i64
  (let
    [items (& (array-ref (compiler-load-session-catalog-data state).entries 0))]
    [slot : i64
      (compiler-load-dependency-catalog-find-root-slot items key.canonical-root)]
    (if (and
      (>= slot 0)
      (let
        [entry (& (array-ref items.slots slot))]
        (compiler-load-dependency-catalog-key-eq? entry.key key)))
      slot
      -1)))

(define (compiler-load-dependency-catalog-grow
  [owner : i64]
  [items : (& CompilerLoadDependencyCatalogList)]) : CompilerLoadDependencyCatalogList
  (let
    [old-capacity : i64 (array-length items.slots)]
    [capacity : i64
      (if (< old-capacity 4)
        4
        (* old-capacity 2))]
    [slots : (__tl_dyn-array CompilerLoadDependencyCatalogEntry)
      (in-arena
        (unsafe
          (arena.from-raw-handle owner))
        (__tl_make-array CompilerLoadDependencyCatalogEntry capacity))]
    (for [index (iterator.range 0 items.len)]
      (set!
        (array-ref slots index)
        (owned_view.compiler-owned-element-view items.slots index)))
    (CompilerLoadDependencyCatalogList slots items.len)))

;; `entry` and everything reachable from it must be allocated in the owner
;; arena returned by `compiler-load-dependency-catalog-owner-arena-ensure!`.
;; Exact stable-key matches reuse an existing mapping. A changed artifact for
;; the same package root replaces it after releasing the old mapping. A failed
;; release is secondary cleanup: it never replaces the load's own diagnostic.
;; The registry keeps the first such error and session release reports it once.
(define (compiler-load-dependency-catalog-record-owned!
  [state : (& state CompilerLoadSessionState)]
  [entry : CompilerLoadDependencyCatalogEntry]) : i64
  (let
    [items : CompilerLoadDependencyCatalogList
      (owned_view.compiler-owned-element-view
        (compiler-load-session-catalog-data state).entries
        0)]
    [slot : i64
      (compiler-load-dependency-catalog-find-root-slot
        (& items)
        entry.key.canonical-root)]
    (if (>= slot 0)
      (let
        [old : CompilerLoadDependencyCatalogEntry
          (owned_view.compiler-owned-element-view items.slots slot)]
        (if (compiler-load-dependency-catalog-key-eq? old.key (& entry.key))
          slot
          (begin
            (match (compiler-load-dependency-catalog-entry-release-mapping! old)
              [(Ok) unit]
              [(Err message)
                (when
                  (=
                    (string.string-length
                      (&
                        (array-ref
                          (compiler-load-session-catalog-data state).deferred-release-error
                          0)))
                    0)
                  (set!
                    (array-ref
                      (compiler-load-session-catalog-data state).deferred-release-error
                      0)
                    (in-arena
                      (unsafe
                        (arena.from-raw-handle
                          (compiler-load-dependency-catalog-owner-arena-ensure!
                            state)))
                      (string.copy (& message)))))])
            (set! (array-ref items.slots slot) entry)
            (set!
              (array-ref
                (compiler-load-session-catalog-data state).generation
                0)
              (+
                (array-ref
                  (compiler-load-session-catalog-data state).generation
                  0)
                1))
            slot)))
      (let
        [owner : i64
          (compiler-load-dependency-catalog-owner-arena-ensure! state)]
        [ready : CompilerLoadDependencyCatalogList
          (if (< items.len (array-length items.slots))
            items
            (compiler-load-dependency-catalog-grow owner (& items)))]
        [next-slot : i64 ready.len]
        (set! (array-ref ready.slots next-slot) entry)
        (+= ready.len 1)
        (set!
          (array-ref (compiler-load-session-catalog-data state).entries 0)
          ready)
        (set!
          (array-ref (compiler-load-session-catalog-data state).generation 0)
          (+
            (array-ref (compiler-load-session-catalog-data state).generation 0)
            1))
        next-slot))))

(define (compiler-load-dependency-catalog-release-from!
  [items : (& CompilerLoadDependencyCatalogList)]
  [index : i64]
  [first-error : String]) : String
  (if (>= index items.len)
    first-error
    (match (compiler-load-dependency-catalog-entry-release-mapping!
      (owned_view.compiler-owned-element-view items.slots index))
      [(Ok)
        (compiler-load-dependency-catalog-release-from!
          items
          (+ index 1)
          first-error)]
      [(Err message)
        (compiler-load-dependency-catalog-release-from!
          items
          (+ index 1)
          (if (= (string.string-length first-error) 0)
            message
            first-error))])))

(define (compiler-load-session-state-dependency-catalog-release!
  [state : (&mut state CompilerLoadSessionState)]) : ResultCompilerLoadDependencyCatalogUnit
  (let
    [owner : i64
      (array-ref (compiler-load-session-catalog-data state).owner-arena 0)]
    ;; Copy the deferred error out of the owner arena before destroying it.
    [error : String
      (compiler-load-dependency-catalog-release-from!
        (& (array-ref (compiler-load-session-catalog-data state).entries 0))
        0
        (string.copy
          (&
            (array-ref
              (compiler-load-session-catalog-data state).deferred-release-error
              0))))]
    (if (> owner 0)
      (unsafe
        (arena.tl_arena_destroy owner))
      unit)
    (set!
      (array-ref (compiler-load-session-catalog-data state).owner-arena 0)
      0)
    (set!
      (array-ref
        (compiler-load-session-catalog-data state).deferred-release-error
        0)
      "")
    (set!
      (array-ref (compiler-load-session-catalog-data state).entries 0)
      (compiler-load-dependency-catalog-empty-list))
    (set!
      (array-ref (compiler-load-session-catalog-data state).generation 0)
      (+ (array-ref (compiler-load-session-catalog-data state).generation 0) 1))
    (if (= (string.string-length error) 0)
      Ok
      (Err error))))

;: PATH normalized and, when relative, joined onto CWD.
(define (compiler-load-canonical-path-at [cwd : (& str)] [path : (& str)]) : String
  (let
    [normalized : String (compiler-load-normalize-path path)]
    (if (fs.path-absolute? (& normalized))
      normalized
      (compiler-load-normalize-path
        (compiler-load-join-root-path cwd normalized)))))

(define (compiler-load-canonical-path [path : (& str)]) : String
  (compiler-load-canonical-path-at
    (&
      (compiler-load-session-invocation-paths-ref
        compiler-load-active-session-state).cwd)
    path))

(define (compiler-load-dependency-catalog-slot-for-provenance-id
  [state : (& CompilerLoadSessionState)]
  [provenance-id : i64]) : i64
  (if (< provenance-id 0)
    -1
    (compiler-load-dependency-catalog-handle-slot-for-provenance-path
      (compiler-load-session-state-dependency-catalog-handle state)
      (& (ci.intern-str provenance-id)))))

(define (compiler-load-dependency-catalog-handle-slot-for-provenance-path
  [handle : CompilerLoadDependencyCatalogHandle]
  [provenance-path : (& str)]) : i64
  (if (compiler-load-synthetic-provenance-path? provenance-path)
    -1
    (let
      [path : String (compiler-load-canonical-path provenance-path)]
      [items : CompilerLoadDependencyCatalogList
        (compiler-load-dependency-catalog-handle-items handle)]
      [best : i64 -1]
      [best-len : i64 -1]
      (for [index (iterator.range 0 items.len)]
        (let
          [entry : (& items CompilerLoadDependencyCatalogEntry)
            (& (array-ref items.slots index))]
          [root : String entry.key.canonical-root]
          [root-len : i64 (string.string-length root)]
          (when
            (and
              (> root-len best-len)
              (or
                (string.eq path root)
                (compiler-load-path-under-root? path root)))
            (set! best index)
            (set! best-len root-len))))
      best)))

(define (compiler-load-dependency-catalog-lookup-macro
  [state : (& CompilerLoadSessionState)]
  [slot : i64]
  [identity : (& str)]) : CompilerLoadDependencyCatalogLookup
  (compiler-load-dependency-catalog-handle-lookup-macro
    (compiler-load-session-state-dependency-catalog-handle state)
    slot
    identity))

(define (compiler-load-dependency-catalog-handle-lookup-macro
  [handle : CompilerLoadDependencyCatalogHandle]
  [slot : i64]
  [identity : (& str)]) : CompilerLoadDependencyCatalogLookup
  (let
    [items : CompilerLoadDependencyCatalogList
      (compiler-load-dependency-catalog-handle-items handle)]
    (if (or (< slot 0) (>= slot items.len))
      NoCatalog
      (let
        [entry : CompilerLoadDependencyCatalogEntry
          (owned_view.compiler-owned-element-view items.slots slot)]
        (match entry.status
          [(Unavailable failure) (Unavailable failure)]
          [(TrustedMetadataOnly) MetadataOnly]
          [(TrustedCode loaded)
            (let
              [generation : i64
                (compiler-load-dependency-catalog-handle-generation handle)]
              [package-name-id : i64
                (ci.intern-slice
                  (& entry.key.package-name)
                  0
                  (string.string-length entry.key.package-name))]
              [package-version-id : i64
                (ci.intern-slice
                  (& entry.key.package-version)
                  0
                  (string.string-length entry.key.package-version))]
              [component-identity-id : i64
                (ci.intern-slice
                  (& entry.key.component-identity)
                  0
                  (string.string-length entry.key.component-identity))]
              (match (tlci_loader_support.tlci-loader-resolve-macro-entry
                (& loaded)
                identity)
                [(Resolved resolved)
                  (Resolved
                    (CompilerLoadDependencyCatalogCapability
                      handle
                      slot
                      entry.key
                      generation
                      package-name-id
                      package-version-id
                      component-identity-id
                      entry.catalog-sha256
                      resolved))]
                [(Shell resolved)
                  (Shell
                    (CompilerLoadDependencyCatalogCapability
                      handle
                      slot
                      entry.key
                      generation
                      package-name-id
                      package-version-id
                      component-identity-id
                      entry.catalog-sha256
                      resolved))]
                [(Missing) Missing]
                [(Err message) (Unavailable (MappingFailure message))]))])))))

(define (compiler-load-dependency-catalog-capability-error
  [capability : (& CompilerLoadDependencyCatalogCapability)]
  [identity : (& str)]
  [message : String])
  (:cold) : String
  (str_cat.str-cat
    "dependency tlci: package "
    (ci.intern-str capability.package-name-id)
    "@"
    (ci.intern-str capability.package-version-id)
    ", image "
    (ci.intern-str capability.component-identity-id)
    ", macro "
    identity
    ": "
    message))

(define (compiler-load-dependency-catalog-capability-current?
  [capability : (& CompilerLoadDependencyCatalogCapability)]) : bool
  (if (not
    (=
      (compiler-load-dependency-catalog-handle-generation capability.handle)
      capability.registry-generation))
    false
    (let
      [items : CompilerLoadDependencyCatalogList
        (compiler-load-dependency-catalog-handle-items capability.handle)]
      (and
        (>= capability.slot 0)
        (< capability.slot items.len)
        (let
          [entry : (& items CompilerLoadDependencyCatalogEntry)
            (& (array-ref items.slots capability.slot))]
          (compiler-load-dependency-catalog-key-eq?
            entry.key
            (& capability.key)))))))

;; Revalidate the complete registry capability immediately before entering
;; mapped code. No loaded-image value crosses this API boundary.
(define (compiler-load-dependency-catalog-capability-dispatch
  [capability : (& CompilerLoadDependencyCatalogCapability)]
  [identity : (& str)]
  [session-cookie : i64]) : tlci_loader_support.ResultTlciMacroDispatch
  (if (not (compiler-load-dependency-catalog-capability-current? capability))
    (Err
      (compiler-load-dependency-catalog-capability-error
        capability
        identity
        "selected catalog capability is stale"))
    (let
      [items : CompilerLoadDependencyCatalogList
        (compiler-load-dependency-catalog-handle-items capability.handle)]
      [entry : (& items CompilerLoadDependencyCatalogEntry)
        (& (array-ref items.slots capability.slot))]
      (match entry.status
        [(TrustedCode loaded)
          (match (tlci_loader_support.tlci-loader-dispatch-resolved-macro
            (& loaded)
            capability.resolved
            session-cookie
            (& (__tl_make-array i64 0))
            0)
            [(Ok dispatch) (Ok dispatch)]
            [(Err message)
              (Err
                (compiler-load-dependency-catalog-capability-error
                  capability
                  identity
                  message))])]
        [_
          (Err
            (compiler-load-dependency-catalog-capability-error
              capability
              identity
              "selected catalog is no longer executable"))]))))

(define (compiler-load-dependency-catalog-capability-mark-shell!
  [capability : (& CompilerLoadDependencyCatalogCapability)]
  [identity : (& str)]) : tlci_loader_support.ResultTlciLoaderUnit
  (if (not (compiler-load-dependency-catalog-capability-current? capability))
    (Err
      (compiler-load-dependency-catalog-capability-error
        capability
        identity
        "selected catalog capability is stale"))
    (let
      [items : CompilerLoadDependencyCatalogList
        (compiler-load-dependency-catalog-handle-items capability.handle)]
      [entry : (& items CompilerLoadDependencyCatalogEntry)
        (& (array-ref items.slots capability.slot))]
      (match entry.status
        [(TrustedCode loaded)
          (match (tlci_loader_support.tlci-loader-mark-macro-entry-shell!
            (& loaded)
            capability.resolved)
            [(Ok) Ok]
            [(Err message)
              (Err
                (compiler-load-dependency-catalog-capability-error
                  capability
                  identity
                  message))])]
        [_
          (Err
            (compiler-load-dependency-catalog-capability-error
              capability
              identity
              "selected catalog is no longer executable"))]))))

(define (compiler-load-dependency-catalog-admitted-image
  [state : (& state CompilerLoadSessionState)]
  [slot : i64]) : CompilerLoadDependencyCatalogAdmittedImage
  (let
    [items (& (array-ref (compiler-load-session-catalog-data state).entries 0))]
    (if (or (< slot 0) (>= slot items.len))
      NoCatalog
      (let
        [entry : CompilerLoadDependencyCatalogEntry
          (owned_view.compiler-owned-element-view items.slots slot)]
        (match entry.status
          [(Unavailable failure) (Unavailable failure)]
          [(TrustedMetadataOnly)
            (match entry.image
              [(Some image) (TrustedMetadataOnly image)]
              [(None)
                (Unavailable
                  (Malformed
                    "dependency catalog: trusted metadata entry has no image"))])]
          [(TrustedCode loaded)
            (match entry.image
              [(Some image) (TrustedCode image loaded)]
              [(None)
                (Unavailable
                  (Malformed
                    "dependency catalog: trusted code entry has no image"))])])))))

(define (compiler-load-copy-spmd-specializations
  [source : (& tlci.TlciSpmdSpecializations)]) : tlci.TlciSpmdSpecializations
  (let
    [count : i64 (tlci.tlci-spmd-specializations-len source)]
    [out : tlci.TlciSpmdSpecializations
      (tlci.tlci-spmd-specializations-with-capacity count)]
    (for [index (iterator.range 0 count)]
      (let
        [item : tlci.TlciSpmdSpecialization
          (tlci.tlci-spmd-specializations-ref source index)]
        (tlci.tlci-spmd-specializations-push!
          (&mut out)
          (tlci.TlciSpmdSpecialization
            (string.copy (& item.abi))
            (string.copy (& item.backend))
            item.lanes
            (string.copy (& item.args))
            (string.copy (& item.result))
            item.index-param
            (string.copy (& item.symbol))))))
    out))

(define (compiler-load-copy-spmd-callables
  [source : (& source tlci.TlciSpmdCallables)]) : tlci.TlciSpmdCallables
  (let
    [count : i64 (tlci.tlci-spmd-callables-len source)]
    [out : tlci.TlciSpmdCallables
      (tlci.tlci-spmd-callables-with-capacity count)]
    (for [index (iterator.range 0 count)]
      (let
        [item : tlci.TlciSpmdCallable
          (tlci.tlci-spmd-callables-ref source index)]
        (tlci.tlci-spmd-callables-push!
          (&mut out)
          (tlci.TlciSpmdCallable
            (string.copy (& item.name))
            (string.copy (& item.signature))
            (compiler-load-copy-spmd-specializations (& item.specializations))))))
    out))

(define (compiler-load-session-state-structural-session
  [state : (& state CompilerLoadSessionState)]) : cis.InternStructuralSessionHandle
  (if (array-ref (compiler-load-session-data state).intern-state-ready 0)
    (let
      [intern-state
        (& (array-ref (compiler-load-session-data state).intern-state 0))]
      (cis.intern-structural-session-handle-from-source-names
        (ci.intern-source-name-session-handle-from-state intern-state)))
    (cis.InternStructuralSessionHandle 0)))

(define (compiler-load-dependency-catalog-observe
  [state : (& state CompilerLoadSessionState)]) : CompilerLoadDependencyCatalogObservation
  (let
    [items (& (array-ref (compiler-load-session-catalog-data state).entries 0))]
    [unavailable : i64 0]
    [metadata-only : i64 0]
    [trusted-code : i64 0]
    [code-bytes : i64 0]
    [fixup-bytes : i64 0]
    [entry-bytes : i64 0]
    [import-bytes : i64 0]
    (for [index (iterator.range 0 items.len)]
      (match (compiler-load-dependency-catalog-admitted-image state index)
        [(NoCatalog) unit]
        [(Unavailable _) (+= unavailable 1)]
        [(TrustedMetadataOnly image)
          (+= metadata-only 1)
          (+= code-bytes (array-length image.code))
          (+= fixup-bytes (array-length image.fixups))
          (+= entry-bytes (array-length image.entries))
          (+= import-bytes (array-length image.imports))]
        [(TrustedCode image _)
          (+= trusted-code 1)
          (+= code-bytes (array-length image.code))
          (+= fixup-bytes (array-length image.fixups))
          (+= entry-bytes (array-length image.entries))
          (+= import-bytes (array-length image.imports))]))
    (let
      [tli-addr : i64
        (array-ref (compiler-load-session-data state).tli-catalog-ptr 0)]
      [tli-active : bool
        (or
          (!= tli-addr 0)
          (and
            (>=
              (array-length (compiler-load-session-data state).tli-catalog-ptr)
              6)
            (!=
              (array-ref (compiler-load-session-data state).tli-catalog-ptr 1)
              0)))]
      [tli-pkg-bundles : i64
        (if (and
          (= tli-addr 0)
          (>=
            (array-length (compiler-load-session-data state).tli-catalog-ptr)
            6))
          (array-ref (compiler-load-session-data state).tli-catalog-ptr 2)
          0)]
      [tli-hydrated-pkg-bundles : i64
        (if (and
          (= tli-addr 0)
          (>=
            (array-length (compiler-load-session-data state).tli-catalog-ptr)
            6))
          (array-ref (compiler-load-session-data state).tli-catalog-ptr 3)
          0)]
      [tli-hydrated-modules : i64
        (if (and
          (= tli-addr 0)
          (>=
            (array-length (compiler-load-session-data state).tli-catalog-ptr)
            6))
          (array-ref (compiler-load-session-data state).tli-catalog-ptr 4)
          0)]
      [tli-pkg-hits : i64
        (if (and
          (= tli-addr 0)
          (>=
            (array-length (compiler-load-session-data state).tli-catalog-ptr)
            6))
          (array-ref (compiler-load-session-data state).tli-catalog-ptr 5)
          0)]
      (when
        (!= tli-addr 0)
        (unsafe
          (let
            [holder : CompilerLoadTliCatalogBox
              (ptr-read
                (int->ptr
                  (cast tli-addr : u64)
                  : (Ptr CompilerLoadTliCatalogBox)))]
            [total-bundles : i64
              (tli_hydrate.tli-multi-bundle-count (& holder.multi))]
            (set!
              tli-pkg-bundles
              (if holder.multi.has-stdlib-bundle
                (- total-bundles 1)
                total-bundles))
            (set!
              tli-hydrated-pkg-bundles
              (tli_hydrate.tli-multi-hydrated-package-bundle-count
                (& holder.multi)))
            (set! tli-hydrated-modules holder.facts.hydrated-module-count)
            (set! tli-pkg-hits holder.package-tli-hits))))
      (CompilerLoadDependencyCatalogObservation
        items.len
        (array-ref (compiler-load-session-catalog-data state).generation 0)
        unavailable
        metadata-only
        trusted-code
        code-bytes
        fixup-bytes
        entry-bytes
        import-bytes
        tli-active
        tli-pkg-bundles
        tli-hydrated-pkg-bundles
        tli-hydrated-modules
        tli-pkg-hits
        (compiler-load-session-state-dependency-tlci-force-source? state)))))

;; Environment, cwd and argv as the process saw them at startup. Probing them
;; walks native-tool bindings, so the startup sessions and the compile command
;; share this one snapshot instead of each probing again.
(define compiler-load-process-invocation-paths : cli_option.CompilerInvocationPaths
  (cli_option.compiler-invocation-paths))
(define compiler-load-default-session-state : (__tl_dyn-array
    CompilerLoadSessionState)
  (__tl_make-array
    (compiler-load-session-state-new-with-paths
      true
      (& compiler-load-process-invocation-paths))))

;; Install the process-lifetime compatibility default session. Only this module
;; writes its globals; test harnesses swap the default through this function.
(define (compiler-load-default-session-state-set!
  [state : CompilerLoadSessionState]) : unit
  (let
    [_valid : i64
      (compiler-load-session-validated-slot state.slot state.shared-address)]
    (set! (array-ref compiler-load-default-session-state 0) state)))

;; Serial/test compatibility selector. Production call sites are migrated to
;; explicit state APIs incrementally; do not add new compile-job dependencies.
(define compiler-load-active-session-state : CompilerLoadSessionState
  (compiler-load-session-state-new-with-paths
    true
    (& compiler-load-process-invocation-paths)))

;; Serial compatibility adapters intentionally share this process-lifetime
;; state through a visibly unsafe shallow read.
(define (compiler-load-invocation-extra-tli-candidates?) : bool
  (and
    (compiler-load-session-invocation-paths-ref
      compiler-load-active-session-state).extra-tli-select-cfg
    (not
      (svec.is-empty?
        (&
          (compiler-load-session-invocation-paths-ref
            compiler-load-active-session-state).extra-tli-paths)))))

(define (compiler-load-invocation-cwd) : String
  (string.copy
    (&
      (compiler-load-session-invocation-paths-ref
        compiler-load-active-session-state).cwd)))

(define (compiler-load-native-bindings [target : target_cfg.CompilerTargetCfg]) : native_tools.SourceToolBindings
  (native_tools.bindings
    (&
      (compiler-load-session-invocation-paths-ref
        compiler-load-active-session-state).native-tools)
    target))

(define (compiler-load-invocation-git) : String
  (string.copy
    (&
      (compiler-load-session-invocation-paths-ref
        compiler-load-active-session-state).native-tools.git)))

(define (compiler-load-active-invocation-paths) : cli_option.CompilerInvocationPaths
  (cli_option.clone-compiler-invocation-paths
    (&
      (compiler-load-session-invocation-paths-ref
        compiler-load-active-session-state))))

(define (compiler-load-invocation-temp-root) : String
  (string.copy
    (&
      (compiler-load-session-invocation-paths-ref
        compiler-load-active-session-state).temp-root)))

(define (compiler-load-invocation-debug-info?) : bool
  (compiler-load-session-invocation-paths-ref
    compiler-load-active-session-state).debug-info)

(define (compiler-load-invocation-debug-path-remap) : String
  (string.copy
    (&
      (compiler-load-session-invocation-paths-ref
        compiler-load-active-session-state).debug-path-remap)))

;; Serial/test compatibility accessor. Production jobs pass their owned state
;; directly; adapters that cannot yet own a job context use this accessor so
;; stateful compiler modules do not depend on the selector variable itself.
(define (compiler-load-serial-test-session-state) : CompilerLoadSessionState
  compiler-load-active-session-state)

(define (compiler-load-dependency-catalog-retire!
  [catalog : CompilerLoadDependencyCatalogRegistry]) : unit
  (in-arena
    compiler-load-session-slot-arena
    (let
      [default-session : CompilerLoadSessionState
        (array-ref compiler-load-default-session-state 0)]
      (when
        (and
          (> catalog.slot 0)
          (< catalog.slot compiler-load-slot-registry.catalog-slot-count)
          (!= catalog.id (cast 0 : u64))
          (=
            (array-ref compiler-load-slot-registry.catalog-slots catalog.slot).id
            catalog.id)
          (!=
            catalog.id
            (compiler-load-session-data compiler-load-active-session-state).dependency-catalog.id)
          (!=
            catalog.id
            (compiler-load-session-data default-session).dependency-catalog.id))
        (set!
          (array-ref compiler-load-slot-registry.catalog-slots catalog.slot)
          (compiler-load-dependency-catalog-data-empty))
        (compiler-load-slot-free-push! 0 catalog.slot)))))

(define (compiler-load-session-state-retire!
  [state : (& CompilerLoadSessionState)]) : unit
  (in-arena
    compiler-load-session-slot-arena
    (let
      [default-session : CompilerLoadSessionState
        (array-ref compiler-load-default-session-state 0)]
      (when
        (and
          (> state.slot 0)
          (< state.slot compiler-load-slot-registry.session-slot-count)
          (!= state.shared-address (cast 0 : u64))
          (!=
            state.shared-address
            compiler-load-active-session-state.shared-address)
          (!= state.shared-address default-session.shared-address)
          (=
            (array-ref compiler-load-slot-registry.session-slots state.slot).shared-address
            state.shared-address))
        (compiler-load-session-state-disk-observer-cancel! state)
        (let
          [owns-catalog : bool
            (array-ref compiler-load-slot-registry.session-slots state.slot).owns-dependency-catalog]
          [catalog : CompilerLoadDependencyCatalogRegistry
            (array-ref compiler-load-slot-registry.session-slots state.slot).dependency-catalog]
          (set!
            (array-ref compiler-load-slot-registry.session-slots state.slot)
            (compiler-load-session-data-empty))
          (when owns-catalog (compiler-load-dependency-catalog-retire! catalog))
          (compiler-load-slot-free-push! 1 state.slot))))))

(define (compiler-load-session-state-new-for-package-child-inheriting-paths
  [parent : (& CompilerLoadSessionState)]) : CompilerLoadSessionState
  (let
    [paths : cli_option.CompilerInvocationPaths
      (cli_option.clone-compiler-invocation-paths
        (& (compiler-load-session-invocation-paths-ref parent)))]
    (compiler-load-session-state-new-for-package-child-with-owned-paths
      parent
      paths)))

(define (compiler-load-session-state-verify-dependency-tlci?
  [state : (& CompilerLoadSessionState)]) : bool
  (compiler-load-session-invocation-paths-ref state).verify-dependency-tlci)

(define (compiler-load-session-state-force-dependency-source?
  [state : (& CompilerLoadSessionState)]) : bool
  (compiler-load-session-invocation-paths-ref state).force-dependency-source)

(define (compiler-load-session-state-force-stdlib-source?
  [state : (& CompilerLoadSessionState)]
  [debug-link? : bool]) : bool
  (let
    [paths (& (compiler-load-session-invocation-paths-ref state))]
    (or
      paths.force-stdlib-source
      (and debug-link? (not (string.eq paths.debug-path-remap ""))))))

(define (compiler-load-session-state-debug-info?
  [state : (& CompilerLoadSessionState)]) : bool
  (compiler-load-session-invocation-paths-ref state).debug-info)

(define (compiler-load-session-state-debug-path-remap
  [state : (& CompilerLoadSessionState)]) : String
  (string.copy
    (& (compiler-load-session-invocation-paths-ref state).debug-path-remap)))

(define (compiler-load-session-state-max-errors
  [state : (& CompilerLoadSessionState)]) : i64
  (compiler-load-session-invocation-paths-ref state).max-errors)

(define (compiler-load-session-state-comptime-fuel
  [state : (& CompilerLoadSessionState)]) : i64
  (compiler-load-session-invocation-paths-ref state).comptime-fuel)

(define (compiler-load-session-state-extra-tli-select-cfg?
  [state : (& CompilerLoadSessionState)]) : bool
  (compiler-load-session-invocation-paths-ref state).extra-tli-select-cfg)

(define (compiler-load-session-state-extra-tli-path-count
  [state : (& CompilerLoadSessionState)]) : i64
  (svec.len
    (& (compiler-load-session-invocation-paths-ref state).extra-tli-paths)))

(define (compiler-load-session-state-extra-tli-path-at
  [state : (& CompilerLoadSessionState)]
  [index : i64]) : String
  (string.copy
    (&
      (array-ref
        (compiler-load-session-invocation-paths-ref state).extra-tli-paths.slots
        index))))

(define (compiler-load-session-state-sysroot-options
  [state : (& CompilerLoadSessionState)]) : cli_option.TliSysrootOptions
  (cli_option.tli-sysroot-options-clone
    (& (compiler-load-session-invocation-paths-ref state).sysroot)))

(define (compiler-load-session-state-fetched-source
  [state : (& CompilerLoadSessionState)]
  [path : (& str)]) : package_cache_core.PackageSourceMembership
  (compiler-load-fetched-source
    (& (compiler-load-session-invocation-paths-ref state))
    path))

(define (compiler-load-session-state-manifest-count
  [state : (& CompilerLoadSessionState)]) : i64
  (array-length (compiler-load-session-data state).manifests))

(define (compiler-load-session-state-manifest-clone
  [state : (& CompilerLoadSessionState)]
  [index : i64]) : CompilerPackageManifestInput
  (clone-compiler-package-manifest-input
    (& (array-ref (compiler-load-session-data state).manifests index))))

(define (compiler-load-session-has-remote-dep?) : bool
  (let
    [ms
      (&
        (compiler-load-session-data compiler-load-active-session-state).manifests)]
    (for [i (iterator.range 1 (array-length ms))]
      (match (& (array-ref ms i).value)
        [(Admitted m)
          (for [j
            (iterator.range 0 (compiler-pkg-dep-list-count (& m.deps.ordered)))]
            (let
              [d (compiler-pkg-dep-list-at (& m.deps.ordered) j)]
              (when (and (not d.activation.test-only) d.remote) (return true))))]
        [_ unit]))
    false))

(define (compiler-load-session-set-graph-manifests!
  [paths : (& cli_option.CompilerInvocationPaths)]
  [manifests : (__tl_dyn-array CompilerPackageManifestInput)]) : unit
  (let
    [s (&mut (compiler-load-session-data compiler-load-active-session-state))]
    (in-arena
      s.owner-arena-handle
      (set!
        (array-ref s.invocation-paths 0)
        (cli_option.clone-compiler-invocation-paths paths))
      (set! s.manifests (compiler-load-clone-manifest-inputs (& manifests))))))

(define (compiler-load-session-state-intern-state-ready?
  [state : (& CompilerLoadSessionState)]) : bool
  (array-ref (compiler-load-session-data state).intern-state-ready 0))

(define (compiler-load-session-state-embedded-module-ids
  [state : (& CompilerLoadSessionState)]) : sym_i64_env.SymI64Env
  (array-ref
    (compiler-load-session-data state).embedded-stdlib-provenance.module-ids
    0))

(define (compiler-load-session-state-set-embedded-provenance-noted!
  [state : (& CompilerLoadSessionState)]
  [noted : bool]) : unit
  (set!
    (array-ref
      (compiler-load-session-data state).embedded-stdlib-provenance.noted
      0)
    noted))

(define (compiler-load-session-state-embedded-provenance-owner-arena
  [state : (& CompilerLoadSessionState)]) : i64
  (array-ref
    (compiler-load-session-data state).embedded-provenance-owner-arena
    0))

(define (compiler-load-session-state-dotted-path-cache-owner-arena
  [state : (& CompilerLoadSessionState)]) : i64
  (array-ref (compiler-load-session-data state).dotted-path-cache-owner-arena 0))

(define (compiler-load-session-state-surface-summary-load-depth-reset!
  [state : (& CompilerLoadSessionState)]) : unit
  (set!
    (array-ref (compiler-load-session-data state).surface-summary-load-depth 0)
    0))

(define (compiler-load-session-state-tli-box-ptr
  [state : (& CompilerLoadSessionState)]) : i64
  (array-ref (compiler-load-session-data state).tli-catalog-ptr 0))

(define (compiler-load-session-state-lazy-qualified-observer-flag
  [state : (& CompilerLoadSessionState)]
  [index : i64]) : bool
  (array-ref
    (compiler-load-session-data state).lazy-qualified-observer.flags
    index))

(define (compiler-load-session-state-lazy-qualified-observer-flag-set!
  [state : (&mut CompilerLoadSessionState)]
  [index : i64]
  [value : bool]) : unit
  (set!
    (array-ref
      (compiler-load-session-data state).lazy-qualified-observer.flags
      index)
    value))

(define (compiler-load-session-state-lazy-qualified-observer-root-id
  [state : (& CompilerLoadSessionState)]
  [index : i64]) : i64
  (array-ref
    (compiler-load-session-data state).lazy-qualified-observer.root-ids
    index))

(define (compiler-load-session-state-lazy-qualified-observer-root-id-set!
  [state : (&mut CompilerLoadSessionState)]
  [index : i64]
  [value : i64]) : unit
  (set!
    (array-ref
      (compiler-load-session-data state).lazy-qualified-observer.root-ids
      index)
    value))

(define (compiler-load-session-state-lazy-qualified-observer-members
  [state : (& CompilerLoadSessionState)]
  [index : i64]) : sym_i64_env.SymI64Env
  (array-ref
    (compiler-load-session-data state).lazy-qualified-observer.member-sets
    index))

(define (compiler-load-session-state-lazy-qualified-observer-members-set!
  [state : (&mut CompilerLoadSessionState)]
  [index : i64]
  [value : sym_i64_env.SymI64Env]) : unit
  (set!
    (array-ref
      (compiler-load-session-data state).lazy-qualified-observer.member-sets
      index)
    value))

(define (compiler-load-session-state-lazy-qualified-observer-stack-len
  [state : (& CompilerLoadSessionState)]) : i64
  (array-ref (compiler-load-session-data state).lazy-qualified-observer.stack 0).len)

(define (compiler-load-session-state-lazy-qualified-observer-stack-capacity
  [state : (& CompilerLoadSessionState)]) : i64
  (array-length
    (array-ref
      (compiler-load-session-data state).lazy-qualified-observer.stack
      0).slots))

(define (compiler-load-session-state-lazy-qualified-observer-stack-push!
  [state : (&mut CompilerLoadSessionState)]
  [frame : CompilerLoadLazyQualifiedObserverFrame]) : unit
  (let
    [stack
      (&mut
        (array-ref
          (compiler-load-session-data state).lazy-qualified-observer.stack
          0))]
    [len : i64 stack.len]
    [cap : i64 (array-length stack.slots)]
    (when
      (>= len cap)
      (let
        [next-cap : i64
          (if (< cap 4)
            4
            (* cap 2))]
        [next : (__tl_dyn-array CompilerLoadLazyQualifiedObserverFrame)
          (__tl_make-array CompilerLoadLazyQualifiedObserverFrame next-cap)]
        (for [index (iterator.range 0 len)]
          (set! (array-ref next index) (array-ref stack.slots index)))
        (set! stack.slots next)))
    (set! (array-ref stack.slots len) frame)
    (set! stack.len (+ len 1))))

(define (compiler-load-session-state-lazy-qualified-observer-stack-pop!
  [state : (&mut CompilerLoadSessionState)]) : CompilerLoadLazyQualifiedObserverFrame
  (let
    [stack
      (&mut
        (array-ref
          (compiler-load-session-data state).lazy-qualified-observer.stack
          0))]
    [next-len : i64 (- stack.len 1)]
    [frame : CompilerLoadLazyQualifiedObserverFrame
      (array-ref stack.slots next-len)]
    (set! stack.len next-len)
    frame))

(define (compiler-load-session-state-kept-diagnostic-count
  [state : (& CompilerLoadSessionState)]) : i64
  (cdiag.compiler-diagnostic-list-count
    (& (array-ref (compiler-load-session-data state).load-diagnostics 0))))

(define (compiler-load-session-state-set-cache-enabled!
  [state : (& CompilerLoadSessionState)]
  [enabled : bool]) : unit
  (set! (array-ref (compiler-load-session-data state).cache-enabled 0) enabled))

(define (compiler-load-session-state-program-cache-ready?
  [state : (& CompilerLoadSessionState)]) : bool
  (array-ref (compiler-load-session-data state).program-cache-ready 0))

(define (compiler-load-session-state-program-admission-ready?
  [state : (& CompilerLoadSessionState)]) : bool
  (array-ref (compiler-load-session-data state).program-admission-ready 0))

(define (compiler-load-session-state-runtime-prelude-cache-ready?
  [state : (& CompilerLoadSessionState)]) : bool
  (array-ref (compiler-load-session-data state).runtime-prelude-cache-ready 0))

(define (compiler-load-session-state-set-program-cache-hit-count!
  [state : (& CompilerLoadSessionState)]
  [count : i64]) : unit
  (set!
    (array-ref (compiler-load-session-data state).program-cache-hit-count 0)
    count))

(define (compiler-load-session-state-set-runtime-prelude-cache-ready!
  [state : (& CompilerLoadSessionState)]
  [ready : bool]) : unit
  (set!
    (array-ref (compiler-load-session-data state).runtime-prelude-cache-ready 0)
    ready))

;; Source provider (#7455). Installing one makes every source read of the
;; session answer admitted overlay entries from the overlay and record each
;; consumed source in the provider's ledger; finishing hands the ledger back.
(define (compiler-load-session-state-source-provider
  [state : (& state CompilerLoadSessionState)]) : CompilerLoadSourceProvider
  (owned_view.compiler-owned-element-view
    (compiler-load-session-data state).source-provider
    0))

(define (compiler-load-session-state-source-provider-active?
  [state : (& state CompilerLoadSessionState)]) : bool
  (let
    [provider : CompilerLoadSourceProvider
      (compiler-load-session-state-source-provider state)]
    provider.active))

;; Start answering `state`'s source reads from `overlay`. The ledger allocates
;; in the caller's current arena, which must outlive the provider.
(define (compiler-load-session-state-source-provider-install!
  [state : (&mut CompilerLoadSessionState)]
  [overlay : source_overlay.CompilerSourceOverlay]) : unit
  (let
    [ledger : source_overlay.CompilerSourceLedger
      (source_overlay.compiler-source-ledger-new overlay.limits)]
    (set!
      (array-ref (compiler-load-session-data state).source-provider 0)
      (CompilerLoadSourceProvider true overlay ledger (arena.tl_arena_current)))))

;; Stop the provider and return its ledger.
(define (compiler-load-session-state-source-provider-finish!
  [state : (&mut CompilerLoadSessionState)]) : source_overlay.CompilerSourceLedger
  (let
    [provider : CompilerLoadSourceProvider
      (compiler-load-session-state-source-provider state)]
    (in-arena
      (unsafe
        (arena.from-raw-handle (compiler-load-session-data state).owner-arena))
      (set!
        (array-ref (compiler-load-session-data state).source-provider 0)
        (compiler-load-source-provider-inactive)))
    provider.ledger))

;; Record one consumed source whose content identity is already known.
(define (compiler-load-session-state-source-record!
  [state : (& CompilerLoadSessionState)]
  [class : source_overlay.CompilerSourceClass]
  [canonical : (& canonical str)]
  [path : (& path str)]
  [content : (& source_overlay.CompilerSourceContent)]) : unit
  (let
    [provider : CompilerLoadSourceProvider
      (compiler-load-session-state-source-provider state)]
    (if provider.active
      (in-arena
        (unsafe
          (arena.from-raw-handle provider.owner-arena))
        (source_overlay.compiler-source-ledger-record!
          (&mut provider.ledger)
          class
          canonical
          path
          (source_overlay.compiler-source-content-copy content))
        (owned_view.compiler-owned-cell-set!
          (compiler-load-session-data state).source-provider
          0
          provider))
      unit)))

;; Record `text` as consumed from `path` under `class` and `canonical`.
(define (compiler-load-session-state-source-note!
  [state : (& CompilerLoadSessionState)]
  [class : source_overlay.CompilerSourceClass]
  [canonical : (& canonical str)]
  [path : (& path str)]
  [text : (& text str)]) : unit
  (let
    [provider : CompilerLoadSourceProvider
      (compiler-load-session-state-source-provider state)]
    (if provider.active
      (in-arena
        (unsafe
          (arena.from-raw-handle provider.owner-arena))
        (source_overlay.compiler-source-ledger-record-text!
          (&mut provider.ledger)
          class
          canonical
          path
          text)
        (owned_view.compiler-owned-cell-set!
          (compiler-load-session-data state).source-provider
          0
          provider))
      unit)))

(define (compiler-load-source-provider-canonical-path
  [provider : (& provider CompilerLoadSourceProvider)]
  [path : (& path str)]) : String
  (source_overlay.compiler-source-canonical-path (& provider.overlay.cwd) path))

(define (compiler-load-fetched-source-index
  [paths : (& paths cli_option.CompilerInvocationPaths)]
  [canonical : (& str)])
  (:cold) : i64
  (for [i (iterator.range 0 paths.fetched-sources.indexes.len)]
    (when
      (source_overlay.compiler-source-path-under?
        (& (array-ref paths.fetched-sources.indexes.slots i).root)
        canonical)
      (return i)))
  -1)

(define (compiler-load-fetched-packages?) : bool
  (>
    (compiler-load-session-invocation-paths-ref
      (& compiler-load-active-session-state)).fetched-sources.indexes.len
    0))

(define (compiler-load-origin-path-untrusted? [path : (& str)])
  (:cold) : bool
  (and
    (compiler-load-fetched-packages?)
    (not (compiler-load-stdlib-provider-path? path))
    (or
      (compiler-load-synthetic-provenance-path? path)
      (>=
        (compiler-load-fetched-source-index
          (&
            (compiler-load-session-invocation-paths-ref
              (& compiler-load-active-session-state)))
          (& (compiler-load-canonical-path path)))
        0))))

(define (compiler-load-fetched-index-member
  [index : (& package_cache_core.PackageSourceIndex)]
  [canonical : (& str)])
  (:cold) : package_cache_core.PackageSourceMembership
  (let
    [length (string.string-length canonical)]
    [start (+ (string.string-length (& index.root)) 1)]
    (if (> start length)
      Untracked
      (package_cache_core.package-source-index-member
        index
        (string.substring-view canonical start (- length start))))))

(define (compiler-load-fetched-source
  [paths : (& paths cli_option.CompilerInvocationPaths)]
  [path : (& str)])
  (:cold) : package_cache_core.PackageSourceMembership
  (when (= paths.fetched-sources.indexes.len 0) (return OutsideCheckout))
  (let
    [canonical
      (source_overlay.compiler-source-canonical-path (& paths.cwd) path)]
    [index (compiler-load-fetched-source-index paths (& canonical))]
    (if (< index 0)
      OutsideCheckout
      (compiler-load-fetched-index-member
        (& (array-ref paths.fetched-sources.indexes.slots index))
        (& canonical)))))

(define (compiler-load-expected-source-blob
  [state : (& CompilerLoadSessionState)]
  [path : (& str)]) : io.ResultIoString
  (match (compiler-load-fetched-source
    (& (compiler-load-session-invocation-paths-ref state))
    path)
    [(OutsideCheckout) (OkIoString "")]
    [(Tracked id) (OkIoString id)]
    [(Untracked) (ErrIoString (IoInvalidPath (string.copy path)))]))

(define (compiler-load-check-source-blob
  [id : (& str)]
  [path : (& str)]
  [text : String]) : io.ResultIoString
  (if (or
    (= (string.string-length id) 0)
    (package_cache_core.package-source-blob-matches? id (& text)))
    (OkIoString text)
    (ErrIoString (IoInvalidPath (string.copy path)))))

;; Disk-only source consumers, including hydrated macro fallback, use the same
;; admission as the loader. Generated compiler artifacts have their own readers.
(define (compiler-load-checked-disk-source
  [expected : io.ResultIoString]
  [path : (& str)]) : io.ResultIoString
  (let
    [id (try expected)]
    (compiler-load-check-source-blob
      (& id)
      path
      (try (compiler-load-try-read-disk-text path)))))

(define (compiler-load-checked-disk-source-for-state
  [state : (& state CompilerLoadSessionState)]
  [expected : io.ResultIoString]
  [path : (& str)]) : io.ResultIoString
  (let
    [id (try expected)]
    (compiler-load-check-source-blob
      (& id)
      path
      (try (compiler-load-try-read-disk-text-for-state state path)))))

(define (compiler-load-try-read-file-text-with-state
  [state : (& state CompilerLoadSessionState)]
  [path : (& str)]) : io.ResultIoString
  (compiler-load-checked-disk-source-for-state
    state
    (compiler-load-expected-source-blob state path)
    path))

(define (compiler-load-try-read-file-text [path : (& str)]) : io.ResultIoString
  (compiler-load-try-read-file-text-with-state
    (& compiler-load-active-session-state)
    path))

;; Optional preflight tolerates unavailable local files. A fetched source is
;; required to produce the bytes bound to its inventory entry.
(define (compiler-load-try-read-optional-file-text [path : (& str)])
  (:cold) : io.ResultIoString
  (let
    [id
      (try
        (compiler-load-expected-source-blob
          (& compiler-load-active-session-state)
          path))]
    (if (= (string.string-length (& id)) 0)
      (match (compiler-load-try-read-disk-text path)
        [(OkIoString text) (OkIoString text)]
        [(ErrIoString _) (OkIoString "")])
      (compiler-load-checked-disk-source (OkIoString id) path))))

(define (compiler-load-session-state-selected-source
  [state : (& CompilerLoadSessionState)]
  [path : (& path str)]) : io.ResultIoString
  (let
    [provider : CompilerLoadSourceProvider
      (compiler-load-session-state-source-provider state)]
    (if (not provider.active)
      (compiler-load-try-read-disk-text-for-state state path)
      (let
        [canonical : String
          (compiler-load-source-provider-canonical-path (& provider) path)]
        [index : i64
          (source_overlay.compiler-source-overlay-find
            (& provider.overlay)
            (& canonical))]
        (if (< index 0)
          (let
            [text (try (compiler-load-try-read-disk-text-for-state state path))]
            (compiler-load-session-state-source-note!
              state
              (Disk)
              (& canonical)
              path
              (& text))
            (OkIoString text))
          (begin
            (compiler-load-session-state-source-record!
              state
              (Overlay)
              (& canonical)
              path
              (&
                (source_overlay.compiler-source-overlay-entry-content
                  (& provider.overlay)
                  index)))
            (OkIoString
              (source_overlay.compiler-source-overlay-entry-bytes
                (& provider.overlay)
                index))))))))

(define (compiler-load-session-state-read-source-with-blob
  [state : (& CompilerLoadSessionState)]
  [path : (& str)]
  [id : (& str)]) : io.ResultIoString
  (compiler-load-check-source-blob
    id
    path
    (try (compiler-load-session-state-selected-source state path))))

(define (compiler-load-session-state-try-read-source-text
  [state : (& CompilerLoadSessionState)]
  [path : (& str)]) : io.ResultIoString
  (let
    [id (try (compiler-load-expected-source-blob state path))]
    (compiler-load-session-state-read-source-with-blob state path (& id))))

;; Read the source text that will be parsed for PATH without recording an
;; overlay-ledger read, so equivalence checks see active overlays too (#11186).
(define (compiler-load-session-state-peek-source-text
  [state : (& CompilerLoadSessionState)]
  [path : (& str)]) : io.ResultIoString
  (let
    [provider : CompilerLoadSourceProvider
      (compiler-load-session-state-source-provider state)]
    (if (not provider.active)
      (compiler-load-checked-disk-source-for-state
        state
        (compiler-load-expected-source-blob state path)
        path)
      (let
        [canonical : String
          (compiler-load-source-provider-canonical-path (& provider) path)]
        [index : i64
          (source_overlay.compiler-source-overlay-find
            (& provider.overlay)
            (& canonical))]
        (if (< index 0)
          (compiler-load-checked-disk-source-for-state
            state
            (compiler-load-expected-source-blob state path)
            path)
          (let
            [id (try (compiler-load-expected-source-blob state path))]
            (compiler-load-check-source-blob
              (& id)
              path
              (source_overlay.compiler-source-overlay-entry-bytes
                (& provider.overlay)
                index))))))))

(define (compiler-load-require-source-text [result : io.ResultIoString]) : String
  (match result
    [(OkIoString text) text]
    [(ErrIoString _) (io.panic "tl: read-file failed\n")]))

(define (compiler-load-session-state-read-source-text
  [state : CompilerLoadSessionState]
  [path : (& path str)]) : String
  (compiler-load-require-source-text
    (compiler-load-session-state-try-read-source-text (& state) path)))

(define (compiler-load-session-source-provider-active?) : bool
  (compiler-load-session-state-source-provider-active?
    (& compiler-load-active-session-state)))

(define (compiler-load-session-try-read-source-text [path : (& str)]) : io.ResultIoString
  (compiler-load-session-state-try-read-source-text
    (& compiler-load-active-session-state)
    path))

(define (compiler-load-session-read-source-text [path : (& path str)]) : String
  (compiler-load-require-source-text
    (compiler-load-session-try-read-source-text path)))

;; Record a disk input in the active provider. Manifests and hydrated macro
;; sources require source admission. A generated TLCI image has its own checks.
(define (compiler-load-session-try-read-input-text
  [path : (& path str)]
  [source-input : bool]) : io.ResultIoString
  (compiler-load-note-input-text
    path
    (if source-input
      (compiler-load-try-read-file-text path)
      (compiler-load-try-read-disk-text path))))

(define (compiler-load-note-input-text-with-state
  [state : (& state CompilerLoadSessionState)]
  [path : (& str)]
  [result : io.ResultIoString]) : io.ResultIoString
  (let
    [text (try result)]
    [provider : CompilerLoadSourceProvider
      (compiler-load-session-state-source-provider state)]
    (if provider.active
      (let
        [canonical : String
          (compiler-load-source-provider-canonical-path (& provider) path)]
        (compiler-load-session-state-source-note!
          state
          (Disk)
          (& canonical)
          path
          (& text)))
      unit)
    (OkIoString text)))

(define (compiler-load-note-input-text
  [path : (& str)]
  [result : io.ResultIoString]) : io.ResultIoString
  (compiler-load-note-input-text-with-state
    (& compiler-load-active-session-state)
    path
    result))

;; Record an embedded stdlib source the session parsed. Embedded sources are no
;; file, so their identity is `embedded:` and the stdlib path.
(define (compiler-load-session-state-note-embedded-source!
  [state : (& CompilerLoadSessionState)]
  [path : (& path str)]
  [text : (& text str)]) : unit
  (if (compiler-load-session-state-source-provider-active? state)
    (let
      [label : String (cdiag.compiler-diagnostic-shown-path path)]
      (compiler-load-session-state-source-note!
        state
        (Embedded)
        (& (str_cat.str-cat "embedded:" (string.copy (& label))))
        (& label)
        text))
    unit))

;; Record the embedded stdlib source for `path` when a provider is active.
(define (compiler-load-session-state-note-embedded-path!
  [state : (& CompilerLoadSessionState)]
  [path : (& path str)]) : unit
  (if (compiler-load-session-state-source-provider-active? state)
    (match (compiler-load-embedded-stdlib-source-for-path
      (& (string.copy path)))
      [(CompilerEmbeddedStdlibSomeSource text)
        (compiler-load-session-state-note-embedded-source! state path (& text))]
      [(CompilerEmbeddedStdlibNoSource) unit])
    unit))

(define (compiler-load-session-state-standalone-reset-safe?
  [state : (& CompilerLoadSessionState)]) : bool
  (compiler-load-session-state-bool-cell-get
    (compiler-load-session-data state).standalone-reset-safe))

;; Resetting compiler entries own the compatibility default session. Running
;; one while a driver-owned session is selected would invalidate the driver's
;; intern-id keyed caches and floors behind its back.
(define (compiler-load-active-session-live?) : bool
  (not
    (compiler-load-session-state-standalone-reset-safe?
      (& compiler-load-active-session-state))))

;; Global compatibility entry points must not retain a state-owned session
;; after its driver arena is retired. Stateful driver paths install their own
;; session explicitly; legacy resets return to this process-lifetime owner.
(define (compiler-load-default-session-use!) : unit
  (set!
    compiler-load-active-session-state
    (array-ref compiler-load-default-session-state 0)))

(define (compiler-load-session-state-cache-enabled?
  [state : (& state CompilerLoadSessionState)]) : bool
  (compiler-load-session-state-bool-cell-get
    (compiler-load-session-data state).cache-enabled))

(define (compiler-load-session-state-program-cache-set-enabled-cell!
  [state : CompilerLoadSessionState]
  [enabled : bool]) : unit
  (set!
    (array-ref (compiler-load-session-data state).program-cache-enabled 0)
    enabled))

(define (compiler-load-session-state-program-cache-fill!
  [state : (& state CompilerLoadSessionState)]
  [index : i64]) : unit
  (unless
    (>= index compiler-load-program-cache-capacity)
    (owned_view.compiler-owned-cell-set!
      (compiler-load-session-data state).program-cache
      index
      (CompilerLoadProgramCacheEmpty))
    (compiler-load-session-state-program-cache-fill! state (+ index 1))))

(define (compiler-load-session-state-program-cache-stats-reset!
  [state : (& state CompilerLoadSessionState)]) : unit
  (owned_view.compiler-owned-cell-set!
    (compiler-load-session-data state).program-cache-hit-count
    0
    0)
  (owned_view.compiler-owned-cell-set!
    (compiler-load-session-data state).program-cache-miss-count
    0
    0)
  (owned_view.compiler-owned-cell-set!
    (compiler-load-session-data state).program-cache-store-count
    0
    0))

(define (compiler-load-session-state-program-cache-clear!
  [state : (& state CompilerLoadSessionState)]) : unit
  (compiler-load-session-state-program-cache-fill! state 0)
  (owned_view.compiler-owned-cell-set!
    (compiler-load-session-data state).program-cache-ready
    0
    true)
  (compiler-load-session-state-program-admission-clear! state)
  (compiler-load-session-state-program-cache-stats-reset! state))

(define (compiler-load-program-cache-clear!) : unit
  (compiler-load-session-state-program-cache-clear!
    (& compiler-load-active-session-state)))

(define (compiler-load-session-state-program-cache-ensure!
  [state : (& CompilerLoadSessionState)]) : unit
  (if (array-ref (compiler-load-session-data state).program-cache-ready 0)
    unit
    (compiler-load-session-state-program-cache-clear! state)))

(define (compiler-load-session-state-program-cache-note-hit!
  [state : (& CompilerLoadSessionState)]) : unit
  (owned_view.compiler-owned-cell-set!
    (compiler-load-session-data state).program-cache-hit-count
    0
    (+ (compiler-load-session-state-program-cache-hit-count-value state) 1)))

(define (compiler-load-program-cache-note-hit!) : unit
  (compiler-load-session-state-program-cache-note-hit!
    (& compiler-load-active-session-state)))

(define (compiler-load-session-state-program-cache-note-miss!
  [state : (& CompilerLoadSessionState)]) : unit
  (owned_view.compiler-owned-cell-set!
    (compiler-load-session-data state).program-cache-miss-count
    0
    (+ (compiler-load-session-state-program-cache-miss-count-value state) 1)))

(define (compiler-load-program-cache-note-miss!) : unit
  (compiler-load-session-state-program-cache-note-miss!
    (& compiler-load-active-session-state)))

(define (compiler-load-session-state-program-cache-note-store!
  [state : (& CompilerLoadSessionState)]) : unit
  (owned_view.compiler-owned-cell-set!
    (compiler-load-session-data state).program-cache-store-count
    0
    (+ (compiler-load-session-state-program-cache-store-count-value state) 1)))

(define (compiler-load-session-state-program-cache-hit-count-value
  [state : (& state CompilerLoadSessionState)]) : i64
  (array-ref (compiler-load-session-data state).program-cache-hit-count 0))

(define (compiler-load-session-state-program-cache-miss-count-value
  [state : (& state CompilerLoadSessionState)]) : i64
  (array-ref (compiler-load-session-data state).program-cache-miss-count 0))

(define (compiler-load-session-state-program-cache-store-count-value
  [state : (& state CompilerLoadSessionState)]) : i64
  (array-ref (compiler-load-session-data state).program-cache-store-count 0))

(define (compiler-load-cfg-key-equal?
  [left : (& left sym_i64_env.SymI64Env)]
  [right : (& right sym_i64_env.SymI64Env)]) : bool
  (match (sym_i64_env.sym-i64-view (deref left))
    [(SymI64ViewNil)
      (match (sym_i64_env.sym-i64-view (deref right))
        [(SymI64ViewNil) true]
        [(SymI64ViewBind _ _ _) false])]
    [(SymI64ViewBind left-key left-value left-rest)
      (match (sym_i64_env.sym-i64-view (deref right))
        [(SymI64ViewNil) false]
        [(SymI64ViewBind right-key right-value right-rest)
          (and
            (= left-key right-key)
            (= left-value right-value)
            (compiler-load-cfg-key-equal? left-rest right-rest))])]))

(define (compiler-load-program-source-kind-equal?
  [left : CompilerLoadProgramSourceKind]
  [right : CompilerLoadProgramSourceKind]) : bool
  (match left
    [(CompilerLoadProgramFile)
      (match right
        [(CompilerLoadProgramFile) true]
        [(CompilerLoadProgramEmbedded) false])]
    [(CompilerLoadProgramEmbedded)
      (match right
        [(CompilerLoadProgramFile) false]
        [(CompilerLoadProgramEmbedded) true])]))

(define (clone-compiler-load-program-source-kind
  [kind : (& CompilerLoadProgramSourceKind)]) : CompilerLoadProgramSourceKind
  (match kind
    [(CompilerLoadProgramFile) CompilerLoadProgramFile]
    [(CompilerLoadProgramEmbedded) CompilerLoadProgramEmbedded]))

(define (compiler-load-program-cache-key-equal?
  [left : (& left CompilerLoadProgramCacheKey)]
  [right : (& right CompilerLoadProgramCacheKey)]) : bool
  (and
    (compiler-load-program-source-kind-equal?
      (clone-compiler-load-program-source-kind (& left.kind))
      (clone-compiler-load-program-source-kind (& right.kind)))
    (= left.path-id right.path-id)
    (compiler-load-cfg-key-equal? left.cfgs right.cfgs)))

(define (compiler-load-cfg-key-copy [cfgs : (& cfgs sym_i64_env.SymI64Env)]) : sym_i64_env.SymI64Env
  (match (sym_i64_env.sym-i64-view (deref cfgs))
    [(SymI64ViewNil) (sym_i64_env.sym-i64-empty)]
    [(SymI64ViewBind key value rest)
      (sym_i64_env.sym-i64-bind-id
        (compiler-load-cfg-key-copy (& rest))
        key
        value)]))

(define (compiler-load-program-cache-key-copy
  [key : (& key CompilerLoadProgramCacheKey)]) : CompilerLoadProgramCacheKey
  (CompilerLoadProgramCacheKey
    (clone-compiler-load-program-source-kind (& key.kind))
    key.path-id
    (compiler-load-cfg-key-copy (& key.cfgs))))

(define (compiler-load-disk-fingerprint-empty) : CompilerLoadDiskFingerprint
  (CompilerLoadDiskFingerprint 0 0 0))

(define (compiler-load-disk-fingerprint-eq?
  [left : (& CompilerLoadDiskFingerprint)]
  [right : (& CompilerLoadDiskFingerprint)]) : bool
  (and
    (= left.byte-len right.byte-len)
    (= left.hash-a right.hash-a)
    (= left.hash-b right.hash-b)))

(define (compiler-load-disk-fingerprint-text [text : (& str)]) : CompilerLoadDiskFingerprint
  (let
    [n : i64 (string.string-length text)]
    [mod-a1 : i64 2147483647]
    [mod-a2 : i64 2147483629]
    [mod-b1 : i64 2147483587]
    [mod-b2 : i64 2147483579]
    [h-a1 : i64 17]
    [h-a2 : i64 29]
    [h-b1 : i64 43]
    [h-b2 : i64 59]
    (for [index (iterator.range 0 n)]
      (let
        [value : i64 (cast (string.string-ref text index) : i64)]
        (set! h-a1 (% (+ (* h-a1 131) value) mod-a1))
        (set! h-a2 (% (+ (* h-a2 137) value) mod-a2))
        (set! h-b1 (% (+ (* h-b1 149) value) mod-b1))
        (set! h-b2 (% (+ (* h-b2 151) value) mod-b2))))
    (CompilerLoadDiskFingerprint
      n
      (+ (* h-a1 mod-a2) h-a2)
      (+ (* h-b1 mod-b2) h-b2))))

(define (compiler-load-disk-fingerprint-matches-path?
  [path : (& str)]
  [expected : (& CompilerLoadDiskFingerprint)]) : bool
  (with-scratch
    (match (io.try-read-file path)
      [(ErrIoBytes _) false]
      [(OkIoBytes contents)
        (let
          [count : i64 (byte_buf.len contents)]
          (if (!= count expected.byte-len)
            false
            (let
              [text : String
                (compiler-load-file-bytes-to-source-core contents count)]
              [actual : CompilerLoadDiskFingerprint
                (compiler-load-disk-fingerprint-text (& text))]
              (compiler-load-disk-fingerprint-eq? (& actual) expected))))])))

(define (compiler-load-disk-input-state-copy
  [state : (& CompilerLoadDiskInputState)]) : CompilerLoadDiskInputState
  (match state
    [(CompilerLoadDiskInputPresent) CompilerLoadDiskInputPresent]
    [(CompilerLoadDiskInputAbsent) CompilerLoadDiskInputAbsent]
    [(CompilerLoadDiskInputUnreadable) CompilerLoadDiskInputUnreadable]))

(define (compiler-load-disk-inputs-empty) : CompilerLoadDiskInputs
  (CompilerLoadDiskInputs (__tl_make-array CompilerLoadDiskInput 0) 0))

(define (compiler-load-disk-inputs-copy
  [inputs : (& inputs CompilerLoadDiskInputs)]) : CompilerLoadDiskInputs
  (let
    [n : i64 inputs.len]
    [slots : (__tl_dyn-array CompilerLoadDiskInput)
      (__tl_make-array CompilerLoadDiskInput n)]
    (for [i (iterator.range 0 n)]
      (let
        [entry : (& inputs CompilerLoadDiskInput)
          (& (array-ref inputs.slots i))]
        (set!
          (array-ref slots i)
          (CompilerLoadDiskInput
            (string.copy (& entry.path))
            (compiler-load-disk-input-state-copy (& entry.state))
            (CompilerLoadDiskFingerprint
              entry.fingerprint.byte-len
              entry.fingerprint.hash-a
              entry.fingerprint.hash-b)))))
    (CompilerLoadDiskInputs slots n)))

;; Union two observed disk-input tables by canonical path. Entries in `newer`
;; replace matching paths from `previous`.
(define (compiler-load-disk-inputs-merge
  [previous : (& previous CompilerLoadDiskInputs)]
  [newer : (& newer CompilerLoadDiskInputs)]) : CompilerLoadDiskInputs
  (let
    [cap : i64 (+ previous.len newer.len)]
    [slots : (__tl_dyn-array CompilerLoadDiskInput)
      (__tl_make-array CompilerLoadDiskInput cap)]
    [len : i64 0]
    (for [i (iterator.range 0 newer.len)]
      (let
        [entry : (& newer CompilerLoadDiskInput) (& (array-ref newer.slots i))]
        (set!
          (array-ref slots len)
          (CompilerLoadDiskInput
            (string.copy (& entry.path))
            (compiler-load-disk-input-state-copy (& entry.state))
            (CompilerLoadDiskFingerprint
              entry.fingerprint.byte-len
              entry.fingerprint.hash-a
              entry.fingerprint.hash-b)))
        (+= len 1)))
    (for [i (iterator.range 0 previous.len)]
      (let
        [entry : (& previous CompilerLoadDiskInput)
          (& (array-ref previous.slots i))]
        [seen : bool false]
        (for [j (iterator.range 0 newer.len)]
          (when
            (source_overlay.compiler-source-path-eq?
              (& (array-ref slots j).path)
              (& entry.path))
            (set! seen true)
            (break)))
        (unless
          seen
          (set!
            (array-ref slots len)
            (CompilerLoadDiskInput
              (string.copy (& entry.path))
              (compiler-load-disk-input-state-copy (& entry.state))
              (CompilerLoadDiskFingerprint
                entry.fingerprint.byte-len
                entry.fingerprint.hash-a
                entry.fingerprint.hash-b)))
          (+= len 1))))
    (CompilerLoadDiskInputs slots len)))

(define (compiler-load-disk-input-changed? [entry : (& CompilerLoadDiskInput)]) : bool
  (match (& entry.state)
    [(CompilerLoadDiskInputPresent)
      (not
        (compiler-load-disk-fingerprint-matches-path?
          (& entry.path)
          (& entry.fingerprint)))]
    [(CompilerLoadDiskInputAbsent)
      (with-scratch
        (match (io.try-file-exists? (& entry.path))
          [(OkIoBool exists) exists]
          [(ErrIoBool _) true]))]
    [(CompilerLoadDiskInputUnreadable) true]))

(define (compiler-load-disk-inputs-changed?
  [inputs : (& inputs CompilerLoadDiskInputs)]) : bool
  (for [i (iterator.range 0 inputs.len)]
    (when
      (compiler-load-disk-input-changed? (& (array-ref inputs.slots i)))
      (return true)))
  false)

(define (compiler-load-path-eq? [left : (& str)] [right : (& str)]) : bool
  (source_overlay.compiler-source-path-eq? left right))

(define (compiler-load-disk-inputs-contains-path?
  [inputs : (& inputs CompilerLoadDiskInputs)]
  [path : (& str)]) : bool
  (with-scratch
    (let
      [wanted : String (compiler-load-canonical-path path)]
      (for [i (iterator.range 0 inputs.len)]
        (when
          (source_overlay.compiler-source-path-eq?
            (& (array-ref inputs.slots i).path)
            (& wanted))
          (return true)))
      false)))

(define (compiler-load-disk-inputs-evict-changed!
  [inputs : (& inputs CompilerLoadDiskInputs)]) : bool
  (let
    [changed : bool false]
    (for [i (iterator.range 0 inputs.len)]
      (let
        [entry : (& inputs CompilerLoadDiskInput)
          (& (array-ref inputs.slots i))]
        (when
          (compiler-load-disk-input-changed? entry)
          (set! changed true)
          (compiler-load-program-cache-evict-path! (& entry.path)))))
    changed))

(define (compiler-load-session-state-program-cache-verify-disk?
  [state : (& CompilerLoadSessionState)]) : bool
  (and
    (>
      (array-length
        (compiler-load-session-data state).program-cache-verify-disk)
      0)
    (array-ref (compiler-load-session-data state).program-cache-verify-disk 0)))

(define (compiler-load-program-cache-verify-disk-set! [enabled : bool]) : unit
  (when
    (>
      (array-length
        (compiler-load-session-data compiler-load-active-session-state).program-cache-verify-disk)
      0)
    (set!
      (array-ref
        (compiler-load-session-data compiler-load-active-session-state).program-cache-verify-disk
        0)
      enabled)))

;; Request-scoped disk-input observer cell stored on `CompilerLoadSessionData`
;; (a 1-element cell holding a transient per-analysis arena). Keeping the
;; observer payload in its own transient arena lets low-level existence probes
;; record paths without growing the session owner arena or aliasing `&mut`
;; session state.
(define (compiler-load-disk-observer-empty) : CompilerLoadDiskObserver
  (CompilerLoadDiskObserver
    false
    0
    ""
    (CompilerLoadDiskInputs (__tl_make-array CompilerLoadDiskInput 0) 0)))

(define (compiler-load-session-state-disk-observer-active?
  [state : (& CompilerLoadSessionState)]) : bool
  (and
    (> (array-length (compiler-load-session-data state).disk-observer) 0)
    (array-ref (compiler-load-session-data state).disk-observer 0).active))

(define (compiler-load-disk-observer-active?) : bool
  (compiler-load-session-state-disk-observer-active?
    (& compiler-load-active-session-state)))

(define (compiler-load-session-state-disk-observer-cancel!
  [state : (& CompilerLoadSessionState)]) : unit
  (when
    (compiler-load-session-state-disk-observer-active? state)
    (let
      [owner-arena : i64
        (array-ref (compiler-load-session-data state).disk-observer 0).owner-arena]
      (owned_view.compiler-owned-cell-set!
        (compiler-load-session-data state).disk-observer
        0
        (compiler-load-disk-observer-empty))
      (when
        (> owner-arena 0)
        (unsafe
          (arena.tl_arena_destroy owner-arena))))))

(define (compiler-load-disk-observer-cancel!) : unit
  (compiler-load-session-state-disk-observer-cancel!
    (& compiler-load-active-session-state)))

(define (compiler-load-disk-observer-begin!) : unit
  (compiler-load-disk-observer-cancel!)
  (when
    (>
      (array-length
        (compiler-load-session-data compiler-load-active-session-state).disk-observer)
      0)
    (let
      [owner : i64 (arena.tl_arena_make_small)]
      [owner-handle : arena.Arena
        (unsafe
          (arena.from-raw-handle owner))]
      [cwd : String
        (in-arena
          owner-handle
          (string.copy
            (&
              (compiler-load-session-invocation-paths-ref
                compiler-load-active-session-state).cwd)))]
      [inputs : CompilerLoadDiskInputs
        (in-arena owner-handle (compiler-load-disk-inputs-empty))]
      (owned_view.compiler-owned-cell-set!
        (compiler-load-session-data compiler-load-active-session-state).disk-observer
        0
        (CompilerLoadDiskObserver true owner cwd inputs)))))

(define (compiler-load-disk-observer-take-into-current!) : CompilerLoadDiskInputs
  (if (not (compiler-load-disk-observer-active?))
    (compiler-load-disk-inputs-empty)
    (let
      [obs : CompilerLoadDiskObserver
        (owned_view.compiler-owned-element-view
          (compiler-load-session-data compiler-load-active-session-state).disk-observer
          0)]
      [copied : CompilerLoadDiskInputs
        (compiler-load-disk-inputs-copy (& obs.inputs))]
      (owned_view.compiler-owned-cell-set!
        (compiler-load-session-data compiler-load-active-session-state).disk-observer
        0
        (compiler-load-disk-observer-empty))
      (when
        (> obs.owner-arena 0)
        (unsafe
          (arena.tl_arena_destroy obs.owner-arena)))
      copied)))

(define (compiler-load-disk-observer-slots-ensure
  [slots : (__tl_dyn-array CompilerLoadDiskInput)]
  [n : i64]) : (__tl_dyn-array CompilerLoadDiskInput)
  (if (< n (array-length slots))
    slots
    (let
      [next-cap : i64
        (if (< (array-length slots) 8)
          8
          (* (array-length slots) 2))]
      [grown : (__tl_dyn-array CompilerLoadDiskInput)
        (__tl_make-array CompilerLoadDiskInput next-cap)]
      (for [j (iterator.range 0 n)]
        (set!
          (array-ref grown j)
          (owned_view.compiler-owned-element-view slots j)))
      grown)))

(define (compiler-load-session-state-disk-observer-record-in-owner!
  [state : (& CompilerLoadSessionState)]
  [path : (& str)]
  [input-state : CompilerLoadDiskInputState]
  [fp : CompilerLoadDiskFingerprint]) : unit
  (let
    [obs : CompilerLoadDiskObserver
      (owned_view.compiler-owned-element-view
        (compiler-load-session-data state).disk-observer
        0)]
    [canonical : String (compiler-load-canonical-path-at (& obs.cwd) path)]
    [n : i64 obs.inputs.len]
    (for [i (iterator.range 0 n)]
      (when
        (source_overlay.compiler-source-path-eq?
          (& (array-ref obs.inputs.slots i).path)
          (& canonical))
        (match (& input-state)
          [(CompilerLoadDiskInputUnreadable)
            (set!
              (array-ref obs.inputs.slots i)
              (CompilerLoadDiskInput
                (string.copy (& (array-ref obs.inputs.slots i).path))
                CompilerLoadDiskInputUnreadable
                (compiler-load-disk-fingerprint-empty)))]
          [(CompilerLoadDiskInputPresent)
            (match (& (array-ref obs.inputs.slots i).state)
              [(CompilerLoadDiskInputUnreadable) unit]
              [_
                (set!
                  (array-ref obs.inputs.slots i)
                  (CompilerLoadDiskInput
                    (string.copy (& (array-ref obs.inputs.slots i).path))
                    CompilerLoadDiskInputPresent
                    fp))])]
          [(CompilerLoadDiskInputAbsent) unit])
        (return unit)))
    (let
      [slots : (__tl_dyn-array CompilerLoadDiskInput)
        (compiler-load-disk-observer-slots-ensure obs.inputs.slots n)]
      (set!
        (array-ref slots n)
        (CompilerLoadDiskInput canonical input-state fp))
      (owned_view.compiler-owned-cell-set!
        (compiler-load-session-data state).disk-observer
        0
        (CompilerLoadDiskObserver
          true
          obs.owner-arena
          obs.cwd
          (CompilerLoadDiskInputs slots (+ n 1)))))))

(define (compiler-load-session-state-disk-observer-record!
  [state : (& CompilerLoadSessionState)]
  [path : (& str)]
  [input-state : CompilerLoadDiskInputState]
  [fp : CompilerLoadDiskFingerprint]) : unit
  (when
    (and
      (compiler-load-session-state-disk-observer-active? state)
      (not (compiler-load-synthetic-provenance-path? path)))
    (let
      [owner-arena : i64
        (array-ref (compiler-load-session-data state).disk-observer 0).owner-arena]
      (when
        (> owner-arena 0)
        (in-arena
          (unsafe
            (arena.from-raw-handle owner-arena))
          (compiler-load-session-state-disk-observer-record-in-owner!
            state
            path
            input-state
            fp))))))

(define (compiler-load-session-state-disk-observer-note-present!
  [state : (& CompilerLoadSessionState)]
  [path : (& str)]
  [fp : CompilerLoadDiskFingerprint]) : unit
  (compiler-load-session-state-disk-observer-record!
    state
    path
    CompilerLoadDiskInputPresent
    fp))

(define (compiler-load-session-state-disk-observer-note-absent!
  [state : (& CompilerLoadSessionState)]
  [path : (& str)]) : unit
  (compiler-load-session-state-disk-observer-record!
    state
    path
    CompilerLoadDiskInputAbsent
    (compiler-load-disk-fingerprint-empty)))

(define (compiler-load-session-state-disk-observer-note-unreadable!
  [state : (& CompilerLoadSessionState)]
  [path : (& str)]) : unit
  (compiler-load-session-state-disk-observer-record!
    state
    path
    CompilerLoadDiskInputUnreadable
    (compiler-load-disk-fingerprint-empty)))

(define (compiler-load-session-state-disk-observer-note-read-error!
  [state : (& CompilerLoadSessionState)]
  [path : (& str)]) : unit
  (when
    (compiler-load-session-state-disk-observer-active? state)
    (match (io.try-file-exists? path)
      [(OkIoBool false)
        (compiler-load-session-state-disk-observer-note-absent! state path)]
      [_
        (compiler-load-session-state-disk-observer-note-unreadable! state path)])))

(define (compiler-load-disk-observer-note-present!
  [path : (& str)]
  [fp : CompilerLoadDiskFingerprint]) : unit
  (compiler-load-session-state-disk-observer-note-present!
    (& compiler-load-active-session-state)
    path
    fp))

(define (compiler-load-disk-observer-note-absent! [path : (& str)]) : unit
  (compiler-load-session-state-disk-observer-note-absent!
    (& compiler-load-active-session-state)
    path))

(define (compiler-load-disk-observer-note-unreadable! [path : (& str)]) : unit
  (compiler-load-session-state-disk-observer-note-unreadable!
    (& compiler-load-active-session-state)
    path))

(define (compiler-load-disk-observer-note-read-error! [path : (& str)]) : unit
  (compiler-load-session-state-disk-observer-note-read-error!
    (& compiler-load-active-session-state)
    path))

(define (compiler-load-session-state-program-cache-evict-path!
  [state : (& CompilerLoadSessionState)]
  [path : (& str)]) : unit
  (compiler-load-session-state-program-cache-ensure! state)
  (compiler-load-session-state-program-admission-ensure! state)
  (let
    [cwd (& (compiler-load-session-invocation-paths-ref state).cwd)]
    [write-cache : i64 0]
    [end-cache : i64 0]
    (for [read-index (iterator.range 0 compiler-load-program-cache-capacity)]
      (let
        [slot : CompilerLoadProgramCacheSlot
          (owned_view.compiler-owned-element-view
            (compiler-load-session-data state).program-cache
            read-index)]
        (match slot
          [(CompilerLoadProgramCacheEmpty) (break)]
          [(CompilerLoadProgramCacheFull slot-key program slot-fp)
            (set! end-cache (+ read-index 1))
            (let
              [drop? : bool
                (match (& slot-key.kind)
                  [(CompilerLoadProgramFile)
                    (with-scratch
                      (source_overlay.compiler-source-path-eq?
                        (&
                          (compiler-load-canonical-path-at
                            cwd
                            (& (ci.intern-str slot-key.path-id))))
                        (& (compiler-load-canonical-path-at cwd path))))]
                  [_ false])]
              (unless
                drop?
                (when
                  (!= write-cache read-index)
                  (in-arena
                    (compiler-load-session-data state).owner-arena-handle
                    (owned_view.compiler-owned-cell-set!
                      (compiler-load-session-data state).program-cache
                      write-cache
                      (CompilerLoadProgramCacheFull slot-key program slot-fp))))
                (+= write-cache 1)))])))
    (for [clear-index (iterator.range write-cache end-cache)]
      (in-arena
        (compiler-load-session-data state).owner-arena-handle
        (owned_view.compiler-owned-cell-set!
          (compiler-load-session-data state).program-cache
          clear-index
          (CompilerLoadProgramCacheEmpty))))
    (let
      [write-adm : i64 0]
      [end-adm : i64 0]
      (for [read-index (iterator.range 0 compiler-load-program-cache-capacity)]
        (let
          [slot : CompilerLoadProgramAdmissionSlot
            (owned_view.compiler-owned-element-view
              (compiler-load-session-data state).program-admission
              read-index)]
          (match slot
            [(CompilerLoadProgramAdmissionEmpty) (break)]
            [(CompilerLoadProgramAdmissionFull slot-key)
              (set! end-adm (+ read-index 1))
              (let
                [drop? : bool
                  (match (& slot-key.kind)
                    [(CompilerLoadProgramFile)
                      (with-scratch
                        (source_overlay.compiler-source-path-eq?
                          (&
                            (compiler-load-canonical-path-at
                              cwd
                              (& (ci.intern-str slot-key.path-id))))
                          (& (compiler-load-canonical-path-at cwd path))))]
                    [_ false])]
                (unless
                  drop?
                  (when
                    (!= write-adm read-index)
                    (in-arena
                      (compiler-load-session-data state).owner-arena-handle
                      (owned_view.compiler-owned-cell-set!
                        (compiler-load-session-data state).program-admission
                        write-adm
                        (CompilerLoadProgramAdmissionFull slot-key))))
                  (+= write-adm 1)))])))
      (for [clear-index (iterator.range write-adm end-adm)]
        (in-arena
          (compiler-load-session-data state).owner-arena-handle
          (owned_view.compiler-owned-cell-set!
            (compiler-load-session-data state).program-admission
            clear-index
            (CompilerLoadProgramAdmissionEmpty)))))))

(define (compiler-load-program-cache-evict-path! [path : (& str)]) : unit
  (compiler-load-session-state-program-cache-evict-path!
    (& compiler-load-active-session-state)
    path))

(define (compiler-load-session-state-program-cache-lookup-from
  [state : (& CompilerLoadSessionState)]
  [key : (& key CompilerLoadProgramCacheKey)]) : CompilerLoadProgramCacheLookup
  (for [index (iterator.range 0 compiler-load-program-cache-capacity)]
    (match (&
      (array-ref (compiler-load-session-data state).program-cache index))
      [(CompilerLoadProgramCacheEmpty) (break)]
      [(CompilerLoadProgramCacheFull slot-key program slot-fp)
        (when
          (compiler-load-program-cache-key-equal? (& slot-key) key)
          (let
            [is-file : bool
              (match (& slot-key.kind)
                [(CompilerLoadProgramFile) true]
                [_ false])]
            (when
              (and
                is-file
                (compiler-load-session-state-program-cache-verify-disk? state))
              (unless
                (compiler-load-disk-fingerprint-matches-path?
                  (& (ci.intern-str slot-key.path-id))
                  (& slot-fp))
                (compiler-load-session-state-program-cache-evict-path!
                  state
                  (& (ci.intern-str slot-key.path-id)))
                (return (CompilerLoadProgramCacheMiss))))
            (when
              (and
                is-file
                (compiler-load-session-state-disk-observer-active? state))
              (compiler-load-session-state-disk-observer-note-present!
                state
                (& (ci.intern-str slot-key.path-id))
                slot-fp)))
          (return (CompilerLoadProgramCacheHit (ast.clone-ast-program program))))]))
  (CompilerLoadProgramCacheMiss))

(define (compiler-load-session-state-program-cache-lookup
  [state : (& CompilerLoadSessionState)]
  [key : (& key CompilerLoadProgramCacheKey)]) : CompilerLoadProgramCacheLookup
  (compiler-load-session-state-program-cache-ensure! state)
  (compiler-load-session-state-program-cache-lookup-from state key))

(define (compiler-load-session-state-program-cache-lookup-with-pools
  [state : (& CompilerLoadSessionState)]
  [key : (& CompilerLoadProgramCacheKey)]
  [pools : ast.AstNodePoolContext]) : CompilerLoadProgramCacheLookup
  (in-arena
    (unsafe
      (arena.from-raw-handle (ast.ast-node-pool-context-payload-arena pools)))
    (compiler-load-session-state-program-cache-lookup state key)))

(define (compiler-load-program-cache-lookup
  [key : (& key CompilerLoadProgramCacheKey)]) : CompilerLoadProgramCacheLookup
  (compiler-load-session-state-program-cache-lookup
    (& compiler-load-active-session-state)
    key))

;; The cache owns an independent declaration-list array; the parsed nodes
;; themselves are immutable until a lookup clones the cached program.
(define (compiler-load-program-cache-copy [program : (& ast.AstProgram)]) : ast.AstProgram
  (match program
    [(Program decls-box)
      (ast.ast-program
        (compiler-load-decl-list-append decls-box (& (ast.ast-decl-list-new))))]))

(define (compiler-load-session-state-program-cache-store-at
  [state : (& CompilerLoadSessionState)]
  [key : CompilerLoadProgramCacheKey]
  [program : (& ast.AstProgram)]) : bool
  (for [index (iterator.range 0 compiler-load-program-cache-capacity)]
    (let
      [store? : bool
        (match (&
          (array-ref (compiler-load-session-data state).program-cache index))
          [(CompilerLoadProgramCacheEmpty) true]
          [(CompilerLoadProgramCacheFull slot-key _ _)
            (compiler-load-program-cache-key-equal? (& slot-key) (& key))])]
      (when
        store?
        (let
          [slot-fp : CompilerLoadDiskFingerprint
            (match (& key.kind)
              [(CompilerLoadProgramFile)
                (if (compiler-load-session-state-program-cache-verify-disk?
                  state)
                  (array-ref
                    (compiler-load-session-data state).last-disk-read-fingerprint
                    0)
                  (compiler-load-disk-fingerprint-empty))]
              [_ (compiler-load-disk-fingerprint-empty)])]
          (in-arena
            (compiler-load-session-data state).owner-arena-handle
            (owned_view.compiler-owned-cell-set!
              (compiler-load-session-data state).program-cache
              index
              (CompilerLoadProgramCacheFull
                key
                (compiler-load-program-cache-copy program)
                slot-fp))
            (compiler-load-session-state-program-cache-note-store! state)))
        (return true))))
  false)

(define (compiler-load-session-state-program-cache-store
  [state : (&mut CompilerLoadSessionState)]
  [key : CompilerLoadProgramCacheKey]
  [program : (& ast.AstProgram)]) : bool
  (in-arena
    (compiler-load-session-data state).owner-arena-handle
    (compiler-load-session-state-program-cache-ensure! state)
    (compiler-load-session-state-program-cache-store-at state key program)))

(define (compiler-load-program-cache-store
  [key : CompilerLoadProgramCacheKey]
  [program : (& ast.AstProgram)]) : bool
  (compiler-load-session-state-program-cache-store
    (&mut compiler-load-active-session-state)
    key
    program))

(define (compiler-load-session-state-program-cache-can-store-at
  [state : (& CompilerLoadSessionState)]
  [key : (& key CompilerLoadProgramCacheKey)]) : bool
  (for [index (iterator.range 0 compiler-load-program-cache-capacity)]
    (match (&
      (array-ref (compiler-load-session-data state).program-cache index))
      [(CompilerLoadProgramCacheEmpty) (return true)]
      [(CompilerLoadProgramCacheFull slot-key _ _)
        (when
          (compiler-load-program-cache-key-equal? (& slot-key) key)
          (return true))]))
  false)

(define (compiler-load-session-state-program-cache-can-store
  [state : (& CompilerLoadSessionState)]
  [key : (& key CompilerLoadProgramCacheKey)]) : bool
  (compiler-load-session-state-program-cache-ensure! state)
  (compiler-load-session-state-program-cache-can-store-at state key))

(define (compiler-load-program-cache-can-store
  [key : (& key CompilerLoadProgramCacheKey)]) : bool
  (compiler-load-session-state-program-cache-can-store
    (& compiler-load-active-session-state)
    key))

(define (compiler-load-parsed-programs-empty) : CompilerLoadParsedPrograms
  (CompilerLoadParsedPrograms
    (__tl_make-array CompilerLoadParsedProgramSlot 0)
    (__tl_make-array bool 0)
    (load_i64_i64_map.new)
    0))

(define (compiler-load-session-state-parsed-programs-clear!
  [state : (& CompilerLoadSessionState)]) : unit
  (let
    [table : CompilerLoadParsedPrograms
      (owned_view.compiler-owned-element-view
        (compiler-load-session-data state).parsed-programs
        0)]
    (set! table.len 0)
    (load_i64_i64_map.clear-ref! (&mut table.by-path))
    (owned_view.compiler-owned-cell-set!
      (compiler-load-session-data state).parsed-programs
      0
      table)))

;; Only a load inside a frame that the session program cache does not serve
;; shares parsed programs; a source provider must see every read.
(define (compiler-load-session-state-parsed-programs-serve?
  [state : (& CompilerLoadSessionState)]
  [cache-current : bool]) : bool
  (and
    (>
      (array-ref
        (compiler-load-session-data state).surface-summary-load-depth
        0)
      0)
    (not (compiler-load-session-state-source-provider-active? state))
    (not
      (and
        cache-current
        (compiler-load-session-state-cache-enabled? state)
        (compiler-load-session-state-program-cache-enabled? state)))))

(define (compiler-load-session-state-parsed-program-index
  [state : (& CompilerLoadSessionState)]
  [key : (& key CompilerLoadProgramCacheKey)]
  [pools : ast.AstNodePoolContext]) : i64
  (let
    [table : CompilerLoadParsedPrograms
      (owned_view.compiler-owned-element-view
        (compiler-load-session-data state).parsed-programs
        0)]
    (match (load_i64_i64_map.get (& table.by-path) key.path-id)
      [(LookupFound index)
        (match (& (array-ref table.slots index))
          [(CompilerLoadParsedProgram slot-key slot-pool slot-len _)
            (if (and
              (= slot-pool (ast.ast-node-pool-context-base-arena pools))
              (<= slot-len (ast.ast-node-pool-context-expr-len pools))
              (compiler-load-program-cache-key-equal? (& slot-key) key))
              index
              -1)]
          [(CompilerLoadParsedProgramEmpty) -1])]
      [(LookupMissing) -1])))

;; Whether `consumer` keeps the declarations of `program`: a loading frame
;; does unless the module the program names is already loaded.
(define (compiler-load-parsed-program-reader) : CompilerLoadParsedProgramConsumer
  (CompilerLoadParsedProgramConsumer
    false
    ""
    (sym_i64_env.sym-i64-empty)
    ""
    cbi.compiler-builtin-id-fix-empty))

(define (compiler-load-parsed-program-keeps-decls?
  [state : (& CompilerLoadSessionState)]
  [consumer : (& CompilerLoadParsedProgramConsumer)]
  [program : (& ast.AstProgram)]
  [stdlib-roots : (& svec.Vec)]) : bool
  (if consumer.loads
    (let
      [module-fallback : CompilerLoadModuleFallback
        (compiler-load-module-fallback-from-roots-at
          state
          (& consumer.path)
          stdlib-roots
          (string.copy (& consumer.module-fallback))
          consumer.module-fallback-id)]
      (match program
        [(Program decls-box)
          (match (compiler-load-decls-module-id-with-fallback
            (string.copy (& consumer.path))
            decls-box
            module-fallback.module
            module-fallback.module-id)
            [(Ok _ module-name-id)
              (not
                (sym_i64_env.sym-i64-contains-id
                  (& consumer.seen)
                  module-name-id))]
            [(Err _) false])]))
    false))

;; A copy of a parsed program. Declaration spans are keyed by the storage of
;; their list, so the copy aliases the original's.
(define (compiler-load-parsed-program-copy [program : (& ast.AstProgram)]) : ast.AstProgram
  (let
    [copy : ast.AstProgram (ast.clone-ast-program program)]
    (match program
      [(Program decls-box)
        (match (& copy)
          [(Program copy-box)
            (parser.compiler-parse-decl-origin-register-list-aliases!
              copy-box
              0
              decls-box)])])
    copy))

;; Records a program parsed for `key`, `claimed` when its parser keeps its
;; declarations.
(define (compiler-load-session-state-parsed-program-record!
  [state : (& CompilerLoadSessionState)]
  [key : CompilerLoadProgramCacheKey]
  [pools : ast.AstNodePoolContext]
  [program : (& ast.AstProgram)]
  [claimed : bool]) : unit
  (let
    [table : CompilerLoadParsedPrograms
      (owned_view.compiler-owned-element-view
        (compiler-load-session-data state).parsed-programs
        0)]
    [index : i64 table.len]
    ;; Slot storage outlives every load, so it grows in the session's owner
    ;; arena and is reused by the next load.
    (in-arena
      (unsafe
        (arena.from-raw-handle (compiler-load-session-data state).owner-arena))
      (when
        (>= index (array-length table.slots))
        (let
          [capacity : i64
            (if (< index 64)
              64
              (* index 2))]
          [slots : (__tl_dyn-array CompilerLoadParsedProgramSlot)
            (__tl_make-array CompilerLoadParsedProgramSlot capacity)]
          [flags : (__tl_dyn-array bool) (__tl_make-array bool capacity)]
          (for [old (iterator.range 0 index)]
            (set!
              (array-ref slots old)
              (owned_view.compiler-owned-element-view table.slots old))
            (set! (array-ref flags old) (array-ref table.claimed old)))
          (set! table.slots slots)
          (set! table.claimed flags)))
      (load_i64_i64_map.insert-ref! (&mut table.by-path) key.path-id index))
    (set!
      (array-ref table.slots index)
      (CompilerLoadParsedProgram
        key
        (ast.ast-node-pool-context-base-arena pools)
        (ast.ast-node-pool-context-expr-len pools)
        (compiler-load-parsed-program-copy program)))
    (set! (array-ref table.claimed index) claimed)
    (set! table.len (+ index 1))
    (owned_view.compiler-owned-cell-set!
      (compiler-load-session-data state).parsed-programs
      0
      table)))

;; A shared parse runs in three steps, so no borrow of the session state spans
;; the parse, which may reach it: look up the program this load parsed for
;; the source, parse on a miss, and record what was parsed. A reader always
;; reuses a recorded program; a frame that keeps declarations reuses it only
;; while no other has claimed them, and parses its own copy otherwise.
(define (compiler-load-session-state-parsed-program-lookup
  [state : (& CompilerLoadSessionState)]
  [serve : bool]
  [key : (& key CompilerLoadProgramCacheKey)]
  [pools : ast.AstNodePoolContext]
  [consumer : (& CompilerLoadParsedProgramConsumer)]
  [stdlib-roots : (& svec.Vec)]) : CompilerLoadParsedProgramUse
  (let
    [index : i64
      (if serve
        (compiler-load-session-state-parsed-program-index state key pools)
        -1)]
    [table : CompilerLoadParsedPrograms
      (owned_view.compiler-owned-element-view
        (compiler-load-session-data state).parsed-programs
        0)]
    (when
      (>= index 0)
      (match (& (array-ref table.slots index))
        [(CompilerLoadParsedProgram _ _ _ program)
          (let
            [keeps : bool
              (compiler-load-parsed-program-keeps-decls?
                state
                consumer
                program
                stdlib-roots)]
            (unless
              (and keeps (array-ref table.claimed index))
              (when keeps (set! (array-ref table.claimed index) true))
              (return
                (CompilerLoadParsedProgramReuse
                  (compiler-load-parsed-program-copy program)))))]
        [(CompilerLoadParsedProgramEmpty) unit]))
    (CompilerLoadParsedProgramParse)))

;; Records a successful parse of a source this load has not recorded yet.
(define (compiler-load-session-state-parsed-program-note!
  [state : (& CompilerLoadSessionState)]
  [serve : bool]
  [key : CompilerLoadProgramCacheKey]
  [pools : ast.AstNodePoolContext]
  [parsed : (& parser.ResultAstProgramDiagnostic)]
  [consumer : (& CompilerLoadParsedProgramConsumer)]
  [stdlib-roots : (& svec.Vec)]) : unit
  (match parsed
    [(Ok program)
      (when
        (and
          serve
          (<
            (compiler-load-session-state-parsed-program-index
              state
              (& key)
              pools)
            0))
        (compiler-load-session-state-parsed-program-record!
          state
          key
          pools
          program
          (compiler-load-parsed-program-keeps-decls?
            state
            consumer
            program
            stdlib-roots)))]
    [(Err _) unit]))

;; A shared parse into `pools`, through the session program cache when
;; `cache-current`. Failures are left to the caller to recover.
(define (compiler-load-session-state-parse-shared
  [state : (&mut CompilerLoadSessionState)]
  [serve : bool]
  [cache-current : bool]
  [kind : CompilerLoadProgramSourceKind]
  [path : (& str)]
  [path-id : i64]
  [source : (& str)]
  [cfgs : sym_i64_env.SymI64Env]
  [pools : ast.AstNodePoolContext]
  [consumer : (& CompilerLoadParsedProgramConsumer)]
  [stdlib-roots : (& svec.Vec)]) : parser.ResultAstProgramDiagnostic
  (let
    [embedded : bool
      (match (& kind)
        [(CompilerLoadProgramEmbedded) true]
        [(CompilerLoadProgramFile) false])]
    [key : CompilerLoadProgramCacheKey
      (CompilerLoadProgramCacheKey kind path-id cfgs)]
    (match (compiler-load-session-state-parsed-program-lookup
      state
      serve
      (& key)
      pools
      consumer
      stdlib-roots)
      [(CompilerLoadParsedProgramReuse program)
        (parser.ResultAstProgramDiagnostic.Ok program)]
      [(CompilerLoadParsedProgramParse)
        (let
          [parsed : parser.ResultAstProgramDiagnostic
            (cond
              [(and embedded cache-current)
                (compiler-load-parse-embedded-source-diagnostic-session-id-with-pools
                  state
                  (string.copy path)
                  path-id
                  source
                  cfgs
                  pools)]
              [embedded
                (compiler-load-parse-source-diagnostic-escaping-with-pools
                  state
                  (string.copy path)
                  source
                  cfgs
                  pools
                  true)]
              [cache-current
                (compiler-load-parse-file-diagnostic-session-id-with-pools
                  state
                  (string.copy path)
                  path-id
                  stdlib-roots
                  cfgs
                  pools)]
              [else
                (compiler-load-parse-file-diagnostic-detached-with-pools
                  state
                  (string.copy path)
                  cfgs
                  pools)])]
          (compiler-load-session-state-parsed-program-note!
            state
            serve
            key
            pools
            (& parsed)
            consumer
            stdlib-roots)
          parsed)])))

(define (compiler-load-session-state-program-admission-fill!
  [state : (& state CompilerLoadSessionState)]
  [index : i64]) : unit
  (unless
    (>= index compiler-load-program-cache-capacity)
    (owned_view.compiler-owned-cell-set!
      (compiler-load-session-data state).program-admission
      index
      (CompilerLoadProgramAdmissionEmpty))
    (compiler-load-session-state-program-admission-fill! state (+ index 1))))

(define (compiler-load-session-state-program-admission-clear!
  [state : (& state CompilerLoadSessionState)]) : unit
  (compiler-load-session-state-program-admission-fill! state 0)
  (owned_view.compiler-owned-cell-set!
    (compiler-load-session-data state).program-admission-ready
    0
    true))

(define (compiler-load-session-state-program-admission-ensure!
  [state : (& state CompilerLoadSessionState)]) : unit
  (if (array-ref (compiler-load-session-data state).program-admission-ready 0)
    unit
    (compiler-load-session-state-program-admission-clear! state)))

(define (compiler-load-session-state-program-admission-contains-from?
  [state : (& CompilerLoadSessionState)]
  [key : (& key CompilerLoadProgramCacheKey)]) : bool
  (for [index (iterator.range 0 compiler-load-program-cache-capacity)]
    (match (array-ref
      (compiler-load-session-data state).program-admission
      index)
      [(CompilerLoadProgramAdmissionEmpty) (break)]
      [(CompilerLoadProgramAdmissionFull slot-key)
        (when
          (compiler-load-program-cache-key-equal? (& slot-key) key)
          (return true))]))
  false)

(define (compiler-load-session-state-program-admission-contains?
  [state : (& CompilerLoadSessionState)]
  [key : (& key CompilerLoadProgramCacheKey)]) : bool
  (compiler-load-session-state-program-admission-ensure! state)
  (compiler-load-session-state-program-admission-contains-from? state key))

(define (compiler-load-program-admission-contains?
  [key : CompilerLoadProgramCacheKey]) : bool
  (compiler-load-session-state-program-admission-contains?
    (& compiler-load-active-session-state)
    key))

(define (compiler-load-session-state-program-admission-record-at
  [state : (& state CompilerLoadSessionState)]
  [key : CompilerLoadProgramCacheKey]) : bool
  (for [index (iterator.range 0 compiler-load-program-cache-capacity)]
    (match (array-ref
      (compiler-load-session-data state).program-admission
      index)
      [(CompilerLoadProgramAdmissionEmpty)
        (owned_view.compiler-owned-cell-set!
          (compiler-load-session-data state).program-admission
          index
          (CompilerLoadProgramAdmissionFull key))
        (return true)]
      [(CompilerLoadProgramAdmissionFull slot-key)
        (when
          (compiler-load-program-cache-key-equal? (& slot-key) (& key))
          (return true))]))
  false)

(define (compiler-load-session-state-program-admission-record
  [state : (& state CompilerLoadSessionState)]
  [key : CompilerLoadProgramCacheKey]) : bool
  (compiler-load-session-state-program-admission-ensure! state)
  (compiler-load-session-state-program-admission-record-at state key))

(define (compiler-load-cfg-env-below-floor?
  [cfgs : (& cfgs sym_i64_env.SymI64Env)]
  [floor : i64]) : bool
  (match (sym_i64_env.sym-i64-view (deref cfgs))
    [(SymI64ViewNil) true]
    [(SymI64ViewBind key _ rest)
      (let
        [name-id : i64 (cfg_core.compiler-cfg-name-id key)]
        (and
          (cond
            [(>= name-id 0) (< name-id floor)]
            [(< key 0) true]
            [else (< key floor)])
          (compiler-load-cfg-env-below-floor? rest floor)))]))

(define (compiler-load-program-cache-key-below-floor?
  [state : (& CompilerLoadSessionState)]
  [key : (& CompilerLoadProgramCacheKey)]) : bool
  (let
    [floor : i64 (compiler-load-session-state-intern-floor-value state)]
    (and
      (< key.path-id floor)
      (compiler-load-cfg-env-below-floor? (& key.cfgs) floor))))

(define (compiler-load-session-state-program-admission-record-persistent
  [state : (&mut CompilerLoadSessionState)]
  [key : CompilerLoadProgramCacheKey]) : bool
  (if (compiler-load-session-state-program-admission-contains? state key)
    true
    (let
      [persistent-key : CompilerLoadProgramCacheKey
        (in-arena
          (unsafe
            (arena.from-raw-handle ast.node-pool-base-arena))
          (compiler-load-program-cache-key-copy key))]
      [recorded : bool
        (compiler-load-session-state-program-admission-record
          state
          persistent-key)]
      (when
        (and
          recorded
          (not
            (compiler-load-program-cache-key-below-floor?
              state
              (& persistent-key))))
        (compiler-load-session-state-note-persistent-interns! state))
      recorded)))

(define (compiler-load-program-admission-record-persistent
  [key : CompilerLoadProgramCacheKey]) : bool
  (compiler-load-session-state-program-admission-record-persistent
    (&mut compiler-load-active-session-state)
    key))

;; Refresh the session's intern floor when the bound table grew past it. A
;; session wired to an intern state reads that state's own cells, so floor
;; bookkeeping for a non-installed state never consults whichever table is
;; globally active; when the wired state is the installed one the live
;; compatibility count is authoritative for it, matching the legacy path
;; exactly. Legacy (unwired) sessions keep the compatibility-global path.
(define (compiler-load-session-state-note-persistent-interns!
  [state : (&mut state CompilerLoadSessionState)]) : unit
  (let
    [wired : bool
      (array-ref (compiler-load-session-data state).intern-state-ready 0)]
    [floor : i64
      (if wired
        (let
          [interns
            (& (array-ref (compiler-load-session-data state).intern-state 0))]
          (if (=
            (ci.intern-active-table-id)
            (ci.intern-compat-state-table-id interns))
            (ci.intern-pool-len)
            (ci.intern-compat-state-pool-len interns)))
        (ci.intern-pool-len))]
    (when
      (> floor (compiler-load-session-state-intern-floor-value state))
      (if wired
        (ci.intern-compat-state-persistent-arena-floor-refresh!
          (&mut (array-ref (compiler-load-session-data state).intern-state 0)))
        (ci.intern-persistent-arena-floor-refresh!))
      (set! (array-ref (compiler-load-session-data state).intern-floor 0) floor))))

(defstruct CompilerLoadReaderFloor
  (publication i64)
  (reader-generation i64)
  (rows i64)
  (origin-generation i64)
  (origins parser.CompilerParseOriginCheckpoint))

;; The spanned reader pool is shared even by nested load sessions. A cold
;; import or prelude published in any such session can retain the intervening
;; rows. Only a terminal caller with an unchanged publication may rewind.
(define compiler-load-reader-publication : i64
  0)

(define (compiler-load-reader-floor-at [storage : i64]) : CompilerLoadReaderFloor
  (CompilerLoadReaderFloor
    compiler-load-reader-publication
    (reader.sp-node-pool-reset-generation-value)
    (reader.sp-node-pool-len)
    (parser.compiler-parse-origin-word storage 1)
    (parser.compiler-parse-origin-checkpoint storage)))

(define (compiler-load-session-reader-floor) : CompilerLoadReaderFloor
  (compiler-load-reader-floor-at
    (parser.compiler-parse-origin-storage
      (parser.compiler-parse-control-from-cfg (sym_i64_env.sym-i64-empty)))))

;; A serial edit appends to the same pool as its cold imports. The durable
;; prefix includes everything allocated before the last admission, since its
;; pooled rows may reference those addresses. The suffix belongs to the edit.
(define compiler-load-edit-owner : i64
  0)
(define compiler-load-edit-mark : i64
  0)
(define compiler-load-edit-can-rewind : bool
  false)
(define compiler-load-edit-reader-floor : CompilerLoadReaderFloor
  (CompilerLoadReaderFloor 0 0 0 0 (parser.CompilerParseOriginCheckpoint 0 0 0)))
(define compiler-load-edit-expansion-floor : ci.InternExpansionCheckpoint
  (ci.intern-expansion-checkpoint))

(define (compiler-load-edit-storage-checkpoint! [owner : i64]) : unit
  ;; A nested import can publish while its caller is using scratch. Capture
  ;; the expansion descriptors and edit mark at the serial edit boundary.
  (in-arena
    (unsafe
      (arena.from-raw-handle owner))
    (set! compiler-load-edit-expansion-floor (ci.intern-expansion-checkpoint))
    (set! compiler-load-edit-mark (arena.tl_region_mark))))

(define (compiler-load-edit-checkpoint!) : unit
  (when
    (> compiler-load-edit-owner 0)
    ;; A nested parser may have installed a different interner. Observe the
    ;; standalone sidecar without synchronizing it to that temporary table.
    (set!
      compiler-load-edit-reader-floor
      (compiler-load-reader-floor-at
        (parser.compiler-parse-standalone-origin-storage)))
    (compiler-load-edit-storage-checkpoint! compiler-load-edit-owner)))

(define (compiler-load-edit-begin! [owner : i64]) : unit
  (ast.ast-node-pool-edit-owner-set! owner)
  (parser.compiler-parse-edit-owner-set! owner)
  (set! compiler-load-edit-owner owner)
  (set! compiler-load-edit-can-rewind true)
  (compiler-load-edit-storage-checkpoint! owner))

(define (compiler-load-edit-end!) : unit
  (ast.ast-node-pool-edit-owner-set! 0)
  (parser.compiler-parse-edit-owner-set! 0)
  (when
    compiler-load-edit-can-rewind
    (ci.intern-expansion-rollback!
      (unsafe
        (ptr-read (ptr-addr-of compiler-load-edit-expansion-floor))))
    (in-arena
      (unsafe
        (arena.from-raw-handle compiler-load-edit-owner))
      (unsafe
        (arena.tl_region_reset compiler-load-edit-mark))))
  (set! compiler-load-edit-owner 0))

(define (compiler-load-session-state-note-persistent!
  [state : (&mut CompilerLoadSessionState)]) : unit
  (+= compiler-load-reader-publication 1)
  (compiler-load-edit-checkpoint!)
  (if (>
    (ast.ast-node-pool-len)
    (compiler-load-session-state-ast-floor-value state))
    (begin
      (owned_view.compiler-owned-cell-set!
        (compiler-load-session-data state).ast-floor
        0
        (ast.ast-node-pool-len))
      (ast.ast-node-protected-floor-set! (ast.ast-node-pool-len)))
    unit)
  (if (>
    (ast.ty-node-pool-len)
    (compiler-load-session-state-ty-floor-value state))
    (owned_view.compiler-owned-cell-set!
      (compiler-load-session-data state).ty-floor
      0
      (ast.ty-node-pool-len))
    unit)
  (compiler-load-session-state-note-persistent-interns! state))

(define (compiler-load-session-note-persistent!) : unit
  (compiler-load-session-state-note-persistent!
    (&mut compiler-load-active-session-state)))

(define (compiler-load-session-state-note-persistent-with-pools!
  [state : (&mut CompilerLoadSessionState)]
  [pools : ast.AstNodePoolContext]) : unit
  (+= compiler-load-reader-publication 1)
  (compiler-load-edit-checkpoint!)
  (if (>
    (ast.ast-node-pool-context-expr-len pools)
    (compiler-load-session-state-ast-floor-value state))
    (begin
      (owned_view.compiler-owned-cell-set!
        (compiler-load-session-data state).ast-floor
        0
        (ast.ast-node-pool-context-expr-len pools))
      (ast.ast-node-protected-floor-set!
        (ast.ast-node-pool-context-expr-len pools)))
    unit)
  (if (>
    (ast.ast-node-pool-context-type-len pools)
    (compiler-load-session-state-ty-floor-value state))
    (owned_view.compiler-owned-cell-set!
      (compiler-load-session-data state).ty-floor
      0
      (ast.ast-node-pool-context-type-len pools))
    unit)
  (compiler-load-session-state-note-persistent-interns! state))

(define (compiler-load-session-state-ast-floor-value
  [state : (& state CompilerLoadSessionState)]) : i64
  (array-ref (compiler-load-session-data state).ast-floor 0))

(define (compiler-load-session-ast-floor-value) : i64
  (compiler-load-session-state-ast-floor-value
    (& compiler-load-active-session-state)))

(define (compiler-load-session-state-ty-floor-value
  [state : (& state CompilerLoadSessionState)]) : i64
  (array-ref (compiler-load-session-data state).ty-floor 0))

(define (compiler-load-session-ty-floor-value) : i64
  (compiler-load-session-state-ty-floor-value
    (& compiler-load-active-session-state)))

(define (compiler-load-session-state-intern-floor-value
  [state : (& state CompilerLoadSessionState)]) : i64
  (array-ref (compiler-load-session-data state).intern-floor 0))

(define (compiler-load-session-intern-floor-value) : i64
  (compiler-load-session-state-intern-floor-value
    (& compiler-load-active-session-state)))

(define (compiler-load-session-state-floors-set!
  [state : (& CompilerLoadSessionState)]
  [ast-floor : i64]
  [ty-floor : i64]
  [intern-floor : i64]) : unit
  (owned_view.compiler-owned-cell-set!
    (compiler-load-session-data state).ast-floor
    0
    ast-floor)
  (ast.ast-node-protected-floor-set! ast-floor)
  (owned_view.compiler-owned-cell-set!
    (compiler-load-session-data state).ty-floor
    0
    ty-floor)
  (owned_view.compiler-owned-cell-set!
    (compiler-load-session-data state).intern-floor
    0
    intern-floor))

(define (compiler-load-session-floors-set!
  [ast-floor : i64]
  [ty-floor : i64]
  [intern-floor : i64]) : unit
  (compiler-load-session-state-floors-set!
    (& compiler-load-active-session-state)
    ast-floor
    ty-floor
    intern-floor))

(define (compiler-load-session-state-use!
  [state : (& state CompilerLoadSessionState)]) : unit
  (let
    [handle : CompilerLoadSessionState
      (CompilerLoadSessionState state.slot state.shared-address (cast 0 : u64))]
    (set!
      (array-ref (compiler-load-session-data handle).intern-state-ready 0)
      false)
    (set! compiler-load-active-session-state handle)))

;; Reinstall a displaced session exactly as it was saved, without touching its
;; intern-state flags. Only this module may write the active-session global.
(define (compiler-load-session-state-restore!
  [state : CompilerLoadSessionState]) : unit
  (let
    [_valid : i64
      (compiler-load-session-validated-slot state.slot state.shared-address)]
    (set! compiler-load-active-session-state state)))

(define (compiler-load-session-state-use-with-intern-state!
  [state : (& state CompilerLoadSessionState)]
  [intern-state : ci.InternCompatState]) : unit
  (let
    [handle : CompilerLoadSessionState
      (CompilerLoadSessionState state.slot state.shared-address (cast 0 : u64))]
    (set!
      (array-ref (compiler-load-session-data handle).intern-state 0)
      intern-state)
    (set!
      (array-ref (compiler-load-session-data handle).intern-state-ready 0)
      true)
    (set! compiler-load-active-session-state handle)))

;; Read the interner that defines this session's id domain. Production driver
;; sessions bind an explicit owner before load starts; the active-table capture
;; is retained only for standalone/test sessions created through the legacy
;; `compiler-load-session-state-use!` adapter.
(define (compiler-load-session-state-interns
  [state : (& state CompilerLoadSessionState)]) : ci.InternCompatState
  (if (array-ref (compiler-load-session-data state).intern-state-ready 0)
    (owned_view.compiler-owned-element-view
      (compiler-load-session-data state).intern-state
      0)
    (ci.intern-compat-state-capture-active)))

;; Intern into the table that gives this load session's id-keyed caches their
;; meaning. Explicit driver sessions never intern through a compatibility
;; table another job installed; standalone adapters retain the historical
;; active-table fallback until they bind an owner.
(define (compiler-load-session-state-intern
  [state : (&mut state CompilerLoadSessionState)]
  [name : String]) : i64
  (if (array-ref (compiler-load-session-data state).intern-state-ready 0)
    (let
      [interns
        (&mut (array-ref (compiler-load-session-data state).intern-state 0))]
      ;; The compatibility bridge keeps its active scalar cursor outside the
      ;; state record. While this session owns the installed table, that live
      ;; cursor is authoritative; recapture it after the insertion. A session
      ;; whose owner is not installed stays entirely explicit and cannot touch
      ;; an unrelated job's table.
      (if (=
        (ci.intern-active-table-id)
        (ci.intern-compat-state-table-id interns))
        (let
          [id : i64 (ci.intern name)]
          (ci.intern-compat-state-capture-from-globals! interns)
          id)
        (ci.intern-compat-state-intern interns (& name))))
    (ci.intern name)))

(define (compiler-load-session-cache-enable!) : unit
  (set!
    (array-ref
      (compiler-load-session-data compiler-load-active-session-state).cache-enabled
      0)
    true))

(define (compiler-load-session-state-program-cache-disable!
  [state : CompilerLoadSessionState]) : unit
  (set!
    (array-ref (compiler-load-session-data state).program-cache-enabled 0)
    false)
  (set!
    (array-ref (compiler-load-session-data state).program-cache-ready 0)
    false)
  (set!
    (array-ref (compiler-load-session-data state).program-admission-ready 0)
    false)
  (set!
    (array-ref (compiler-load-session-data state).program-cache-hit-count 0)
    0)
  (set!
    (array-ref (compiler-load-session-data state).program-cache-miss-count 0)
    0)
  (set!
    (array-ref (compiler-load-session-data state).program-cache-store-count 0)
    0))

(define (compiler-load-session-program-cache-disable!) : unit
  (set!
    (array-ref
      (compiler-load-session-data compiler-load-active-session-state).program-cache-enabled
      0)
    false)
  (compiler-load-program-cache-clear!))

(define (compiler-load-session-state-program-cache-enabled?
  [state : (& state CompilerLoadSessionState)]) : bool
  (array-ref (compiler-load-session-data state).program-cache-enabled 0))

(define (compiler-load-session-program-cache-enabled?) : bool
  (compiler-load-session-state-program-cache-enabled?
    (& compiler-load-active-session-state)))

(define (compiler-load-session-program-cache-enable!) : unit
  (set!
    (array-ref
      (compiler-load-session-data compiler-load-active-session-state).program-cache-enabled
      0)
    true))

(define (compiler-load-session-cache-disable-for-test!) : unit
  (let
    [previous : CompilerLoadSessionState compiler-load-active-session-state]
    (set!
      compiler-load-active-session-state
      (compiler-load-session-state-new-for-invocation (& previous)))
    (compiler-load-session-state-retire! (& previous)))
  (set!
    (array-ref
      (compiler-load-session-data compiler-load-active-session-state).cache-enabled
      0)
    false)
  (set!
    (array-ref
      (compiler-load-session-data compiler-load-active-session-state).program-cache-enabled
      0)
    true)
  (compiler-load-session-floors-set! 0 0 0)
  (compiler-load-program-cache-clear!)
  (compiler-load-runtime-prelude-cache-clear!))

;; Retire every cache and floor owned by the active serial compiler session.
;; The replacement state is installed before the global pool/intern reset so
;; those resets cannot preserve the old session's floors. Callers must invoke
;; this while allocating in the arena that will outlive the retired session.
(define (compiler-load-session-fresh-reset!) : unit
  (let
    [previous : CompilerLoadSessionState compiler-load-active-session-state]
    (set!
      compiler-load-active-session-state
      (compiler-load-session-state-new-for-invocation (& previous)))
    (compiler-load-session-state-retire! (& previous)))
  (compiler-load-session-reset-pools!)
  ;; Fresh sessions retire every cached AST owner, so no declaration-origin
  ;; sidecar keyed by a retired storage address may survive into the next run.
  (reader.sp-node-pool-reset!)
  (compiler-load-session-reset-interns!)
  (ci.intern-persistent-arena-reset!)
  (compiler-load-session-floors-set! 0 0 0)
  (compiler-load-program-cache-clear!)
  (compiler-load-runtime-prelude-cache-clear!))

(define (compiler-load-session-cache-enabled?) : bool
  (array-ref
    (compiler-load-session-data compiler-load-active-session-state).cache-enabled
    0))

(define (compiler-load-session-state-embedded-stdlib-source-used?
  [state : (& CompilerLoadSessionState)]) : bool
  (array-ref (compiler-load-session-data state).cache-enabled 1))

(define (compiler-load-session-state-note-embedded-stdlib-source!
  [state : (& CompilerLoadSessionState)]) : unit
  (owned_view.compiler-owned-cell-set!
    (compiler-load-session-data state).cache-enabled
    1
    true))

;; Canonical ids of modules whose source matches the embedded stdlib payload.
;; The owning session's intern table gives these ids meaning: embedded source
;; and disk source byte-identical to it once prepared as the payload prepares
;; it (inline tests blanked, #8713; prose comments cut, #8659) may use the
;; catalog, while modified or otherwise untrusted roots must expand from their
;; own source.
(define (compiler-load-session-state-provenance-arena-value
  [state : CompilerLoadSessionState]) : i64
  (if (array-ref (compiler-load-session-data state).intern-state-ready 0)
    (ci.intern-compat-state-persistent-arena-current-head
      (array-ref (compiler-load-session-data state).intern-state 0))
    (array-ref
      (compiler-load-session-data state).embedded-provenance-owner-arena
      0)))

(cfg
  test
  (define compiler-load-test-live-cache-owners : i64
    0))

;; These cache owners belong to one load session, including short-lived
;; package command sessions created by the editor.
(define (compiler-load-cache-arena-make) : i64
  (cfg test (+= compiler-load-test-live-cache-owners 1) unit)
  (arena.tl_arena_make_small))

(define (compiler-load-cache-arena-destroy! [owner : i64]) : unit
  (cfg test (-= compiler-load-test-live-cache-owners 1) unit)
  (unsafe
    (arena.tl_arena_destroy owner)))

(define (compiler-load-session-state-embedded-provenance-arena
  [state : (& state CompilerLoadSessionState)]) : i64
  (if (array-ref (compiler-load-session-data state).intern-state-ready 0)
    (ci.intern-compat-state-persistent-arena-current-head
      (array-ref (compiler-load-session-data state).intern-state 0))
    (begin
      (if (=
        (array-ref
          (compiler-load-session-data state).embedded-provenance-owner-arena
          0)
        0)
        (owned_view.compiler-owned-cell-set!
          (compiler-load-session-data state).embedded-provenance-owner-arena
          0
          (compiler-load-cache-arena-make))
        unit)
      (array-ref
        (compiler-load-session-data state).embedded-provenance-owner-arena
        0))))

(define (compiler-load-session-state-embedded-provenance-noted?
  [state : (& CompilerLoadSessionState)]) : bool
  (array-ref
    (compiler-load-session-data state).embedded-stdlib-provenance.noted
    0))

;; End the current load's stdlib resolution on STATE. The resolver keeps a
;; load's local tree on the session active as it resolves,
;; and one load can span STATE, the active session and the default one serial
;; helpers fall back to (a driver loads its prelude on the default session,
;; then its entry on its own), so they end on each and the next in-process
;; load starts clean.
(define (compiler-load-session-state-load-resolution-end!
  [state : (& state CompilerLoadSessionState)]) : unit
  (compiler-load-session-state-load-resolution-reset! state)
  (compiler-load-session-state-load-resolution-reset!
    (& compiler-load-active-session-state))
  (compiler-load-session-state-load-resolution-reset!
    (& (array-ref compiler-load-default-session-state 0))))

;; Drop the programs parsed for the current load.
(define (compiler-load-session-state-load-resolution-reset!
  [state : (& state CompilerLoadSessionState)]) : unit
  (compiler-load-session-state-parsed-programs-clear! state))

(define (compiler-load-session-state-embedded-provenance-reset!
  [state : (& state CompilerLoadSessionState)]) : unit
  (compiler-load-session-state-embedded-provenance-clear! state)
  (compiler-load-session-state-load-resolution-end! state))

;; Reset STATE's embedded provenance and destroy its owner arena, touching no
;; other session.
(define (compiler-load-session-state-embedded-provenance-clear!
  [state : (& state CompilerLoadSessionState)]) : unit
  (owned_view.compiler-owned-cell-set!
    (compiler-load-session-data state).embedded-stdlib-provenance.module-ids
    0
    (sym_i64_env.sym-i64-empty))
  (owned_view.compiler-owned-cell-set!
    (compiler-load-session-data state).embedded-stdlib-provenance.embedded-source-paths
    0
    (sym_i64_env.sym-i64-empty))
  (owned_view.compiler-owned-cell-set!
    (compiler-load-session-data state).embedded-stdlib-provenance.equivalence-cache
    0
    (sym_i64_env.sym-i64-empty))
  (owned_view.compiler-owned-cell-set!
    (compiler-load-session-data state).embedded-stdlib-provenance.canonical-paths
    0
    (sym_i64_env.sym-i64-empty))
  (owned_view.compiler-owned-cell-set!
    (compiler-load-session-data state).embedded-stdlib-provenance.suffix-claims
    0
    (sym_i64_env.sym-i64-empty))
  (owned_view.compiler-owned-cell-set!
    (compiler-load-session-data state).embedded-stdlib-provenance.roots
    0
    (compiler-load-no-stdlib-roots))
  (compiler-load-session-state-load-resolution-reset! state)
  (owned_view.compiler-owned-cell-set!
    (compiler-load-session-data state).embedded-stdlib-provenance.tli-stdlib-provenance-ids
    0
    (sym_i64_env.sym-i64-empty))
  (owned_view.compiler-owned-cell-set!
    (compiler-load-session-data state).embedded-stdlib-provenance.noted
    0
    false)
  (owned_view.compiler-owned-cell-set!
    (compiler-load-session-data state).embedded-stdlib-provenance.prelude-failure
    0
    (CompilerLoadPreludeFailure -1 false))
  (let
    [owner : i64
      (array-ref
        (compiler-load-session-data state).embedded-provenance-owner-arena
        0)]
    (owned_view.compiler-owned-cell-set!
      (compiler-load-session-data state).embedded-provenance-owner-arena
      0
      0)
    (if (> owner 0)
      (compiler-load-cache-arena-destroy! owner)
      unit)))

;; Retire the cache owners a package child session creates lazily, its
;; dotted-path cache and embedded provenance owners, with the session; nothing
;; else releases them once the child is dropped (#8529). Only the child's own
;; state changes: its parent may still be in a load.
(define (compiler-load-session-state-retire-child-cache-owners!
  [state : CompilerLoadSessionState]) : unit
  (compiler-load-session-state-embedded-provenance-clear! (& state))
  (compiler-load-session-state-dotted-path-cache-reset! state))

(define compiler-load-stdlib-origin-trusted : i64
  1)
(define compiler-load-stdlib-origin-embedded : i64
  2)

(define (compiler-load-session-state-note-stdlib-origin!
  [state : (&mut state CompilerLoadSessionState)]
  [tagged : (& str)]
  [embedded? : bool]) : unit
  (let
    [source-path : String (cdiag.compiler-diagnostic-shown-path tagged)]
    [id : i64
      (compiler-load-session-state-intern
        state
        (compiler-load-canonical-module-id-from-path (& source-path)))]
    (when
      embedded?
      (compiler-load-session-state-note-embedded-path!
        state
        (& (compiler-load-embedded-stdlib-provenance-path tagged))))
    ;; The map head belongs to this session. Its nodes outlive load-scoped
    ;; scratch arenas and remain valid until the next session intern reset.
    (in-arena
      (unsafe
        (arena.from-raw-handle
          (compiler-load-session-state-embedded-provenance-arena state)))
      (when
        embedded?
        (let
          [paths : sym_i64_env.SymI64Env
            (array-ref
              (compiler-load-session-data state).embedded-stdlib-provenance.embedded-source-paths
              0)]
          [path-id : i64
            (compiler-load-session-state-intern
              state
              (compiler-load-normalize-path (& source-path)))]
          (unless
            (sym_i64_env.sym-i64-contains-id (& paths) path-id)
            (set!
              (array-ref
                (compiler-load-session-data state).embedded-stdlib-provenance.embedded-source-paths
                0)
              (sym_i64_env.sym-i64-bind-id paths path-id 1)))))
      (set!
        (array-ref
          (compiler-load-session-data state).embedded-stdlib-provenance.module-ids
          0)
        (sym_i64_env.sym-i64-bind-id
          (array-ref
            (compiler-load-session-data state).embedded-stdlib-provenance.module-ids
            0)
          id
          (if embedded?
            compiler-load-stdlib-origin-embedded
            (sym_i64_env.sym-i64-lookup-id-or
              (&
                (array-ref
                  (compiler-load-session-data state).embedded-stdlib-provenance.module-ids
                  0))
              id
              compiler-load-stdlib-origin-trusted)))))))

;; Hydrated and source-equivalent modules are trusted for macro routing,
;; but hydration did not read the canonical text of their declarations.
(define (compiler-load-session-state-note-embedded-module!
  [state : (&mut state CompilerLoadSessionState)]
  [path : (& str)]) : unit
  (compiler-load-session-state-note-stdlib-origin! state path false))

(define (compiler-load-note-embedded-module! [path : (& str)]) : unit
  (compiler-load-session-state-note-stdlib-origin!
    (&mut compiler-load-active-session-state)
    path
    true))

;: A stdlib module resolved from a root (or the working directory) whose
;: source, prepared as the payload prepares it (inline tests blanked, #8713;
;: prose comments cut, #8659), is byte-identical to the embedded payload's
;: copy carries embedded provenance for the macro route: the source-bound
;: catalog is exact for it by construction, since inline tests define nothing
;: outside `--cfg test` and comments define nothing, and any other user
;: modification breaks the equality and keeps that module on source
;: interpretation. Cached per suffix; the compare runs
;: once per module per session, and in a batch that retains proofs, once per
;: module per process while its disk text is unchanged (#8765). Every call
;: also notes the module's canonical name identity, whether or not the source
;: matches.
(define (compiler-load-session-state-note-embedded-equivalent-if-matching!
  [state : (&mut CompilerLoadSessionState)]
  [suffix : String]
  [disk-path : (& str)]) : unit
  (let
    [key : i64 (compiler-load-session-state-intern state (string.copy suffix))]
    [_canonical : unit
      (compiler-load-session-state-note-stdlib-path!
        state
        key
        (string.copy suffix)
        (& (string.copy disk-path)))]
    [cache : sym_i64_env.SymI64Env
      (array-ref
        (compiler-load-session-data state).embedded-stdlib-provenance.equivalence-cache
        0)]
    (if (sym_i64_env.sym-i64-contains-id cache key)
      unit
      (let
        [outcome : i64
          (compiler-load-session-state-stdlib-equivalence-outcome
            state
            (& (string.copy suffix))
            (& (string.copy disk-path)))]
        (in-arena
          (unsafe
            (arena.from-raw-handle
              (compiler-load-session-state-embedded-provenance-arena state)))
          (owned_view.compiler-owned-cell-set!
            (compiler-load-session-data state).embedded-stdlib-provenance.equivalence-cache
            0
            (sym_i64_env.sym-i64-bind-id
              (array-ref
                (compiler-load-session-data state).embedded-stdlib-provenance.equivalence-cache
                0)
              key
              outcome)))
        (when
          (= outcome 1)
          (compiler-load-session-state-note-stdlib-origin!
            state
            (& (str_cat.str-cat "stdlib/" suffix))
            false)
          (owned_view.compiler-owned-cell-set!
            (compiler-load-session-data state).embedded-stdlib-provenance.noted
            0
            true))))))

(define (compiler-load-session-state-stdlib-proofs
  [state : (& state CompilerLoadSessionState)]) : CompilerLoadStdlibProofs
  (owned_view.compiler-owned-element-view
    (compiler-load-session-data state).embedded-stdlib-provenance.retained-proofs
    0))

;: Keep stdlib trusted-source proofs across this session's later batch entries.
(define (compiler-load-session-state-retain-stdlib-proofs!
  [state : (& state CompilerLoadSessionState)]) : unit
  (when
    (= (compiler-load-session-state-stdlib-proofs state).arena 0)
    (owned_view.compiler-owned-cell-set!
      (compiler-load-session-data state).embedded-stdlib-provenance.retained-proofs
      0
      (CompilerLoadStdlibProofs
        (__tl_make-array CompilerLoadStdlibProof 0)
        0
        (arena.tl_arena_make_small)))))

;: Drop the retained proofs and stop retaining.
(define (compiler-load-session-state-release-stdlib-proofs!
  [state : (& state CompilerLoadSessionState)]) : unit
  (let
    [owner : i64 (compiler-load-session-state-stdlib-proofs state).arena]
    (owned_view.compiler-owned-cell-set!
      (compiler-load-session-data state).embedded-stdlib-provenance.retained-proofs
      0
      (CompilerLoadStdlibProofs (__tl_make-array CompilerLoadStdlibProof 0) 0 0))
    (when
      (> owner 0)
      (unsafe
        (arena.tl_arena_destroy owner)))))

(define (compiler-load-stdlib-proof-index
  [proofs : (& proofs CompilerLoadStdlibProofs)]
  [suffix : (& suffix str)]) : i64
  (let
    [index : i64 0]
    [found : i64 -1]
    (while (and (< found 0) (< index proofs.len))
      (when
        (string.eq (& (array-ref proofs.slots index).suffix) suffix)
        (set! found index))
      (+= index 1))
    found))

;: Record SUFFIX's proof from DISK-TEXT, which matched its embedded copy, when
;: the session retains proofs. It replaces an older proof for the same suffix.
(define (compiler-load-session-state-retain-stdlib-proof!
  [state : (& state CompilerLoadSessionState)]
  [suffix : (& suffix str)]
  [disk-text : (& disk-text str)]) : unit
  (let
    [proofs : CompilerLoadStdlibProofs
      (compiler-load-session-state-stdlib-proofs state)]
    (when
      (> proofs.arena 0)
      (in-arena
        (unsafe
          (arena.from-raw-handle proofs.arena))
        (match (ces.compiler-embedded-stdlib-dropped-spans disk-text)
          [(NoDropped) unit]
          [(SomeDropped dropped)
            (let
              [proof : CompilerLoadStdlibProof
                (CompilerLoadStdlibProof (string.copy suffix) dropped)]
              [slot : i64 (compiler-load-stdlib-proof-index (& proofs) suffix)]
              (if (>= slot 0)
                (set! (array-ref proofs.slots slot) proof)
                (let
                  [capacity : i64 (array-length proofs.slots)]
                  [slots : (__tl_dyn-array CompilerLoadStdlibProof)
                    (if (< proofs.len capacity)
                      proofs.slots
                      (let
                        [grown : (__tl_dyn-array CompilerLoadStdlibProof)
                          (__tl_make-array
                            CompilerLoadStdlibProof
                            (if (< capacity 16)
                              16
                              (* capacity 2)))]
                        (for [index (iterator.range 0 proofs.len)]
                          (set!
                            (array-ref grown index)
                            (owned_view.compiler-owned-element-view
                              proofs.slots
                              index)))
                        grown))]
                  (set! (array-ref slots proofs.len) proof)
                  (owned_view.compiler-owned-cell-set!
                    (compiler-load-session-data state).embedded-stdlib-provenance.retained-proofs
                    0
                    (CompilerLoadStdlibProofs
                      slots
                      (+ proofs.len 1)
                      proofs.arena)))))])))))

;: Whether DISK-TEXT is exactly the text of SUFFIX's retained proof, given the
;: embedded copy BLANKED.
(define (compiler-load-session-state-stdlib-proof-matches?
  [state : (& state CompilerLoadSessionState)]
  [suffix : (& suffix str)]
  [disk-text : (& disk-text str)]
  [blanked : (& blanked str)]) : bool
  (let
    [proofs : CompilerLoadStdlibProofs
      (compiler-load-session-state-stdlib-proofs state)]
    [slot : i64 (compiler-load-stdlib-proof-index (& proofs) suffix)]
    (and
      (>= slot 0)
      (ces.compiler-embedded-stdlib-source-matches-dropped?
        disk-text
        blanked
        (& (array-ref proofs.slots slot).dropped)))))

;: Whether SUFFIX's disk text at DISK-PATH matches its embedded copy: 1 when
;: the payload-prepared text equals the copy, -1 otherwise or with no copy. A
;: retained proof for the exact same text answers without scanning it.
(define (compiler-load-session-state-stdlib-equivalence-outcome
  [state : (& state CompilerLoadSessionState)]
  [suffix : (& str)]
  [disk-path : (& str)]) : i64
  (match (compiler-load-embedded-stdlib-source (string.copy suffix))
    [(CompilerEmbeddedStdlibSomeSource embedded-text)
      (let
        [disk-text : String
          (match (compiler-load-session-state-peek-source-text state disk-path)
            [(OkIoString text) text]
            [(ErrIoString _) (return -1)])]
        (cond
          [(compiler-load-session-state-stdlib-proof-matches?
              state
              suffix
              (& disk-text)
              (& embedded-text))
            1]
          [(ces.compiler-embedded-stdlib-source-matches-blanked?
            (& disk-text)
            (& embedded-text))
            (compiler-load-session-state-retain-stdlib-proof!
              state
              suffix
              (& disk-text))
            1]
          [else -1]))]
    [(CompilerEmbeddedStdlibNoSource) -1]))

;: Whether canonical stdlib ROOT owns the file at canonical SOURCE: it owns every
;: file below it, also when ROOT itself holds a `typelisp.pkg`. Only a manifest in
;: a directory strictly below ROOT takes that directory's files away from it, so a
;: dependency there never gets stdlib rights (#12744).
(define (compiler-load-stdlib-root-owns?
  [state : (& CompilerLoadSessionState)]
  [root : (& str)]
  [source : (& str)]) : bool
  (and
    (not (string.eq root ""))
    (source_overlay.compiler-source-path-under? root source)
    (match (compiler-load-discover-manifest-up-to-with-state
      state
      (compiler-load-dirname source)
      (& (string.substring source 0 (string.string-length root)))
      (string.string-length source))
      [(CompilerLoadSomePath manifest)
        (source_overlay.compiler-source-path-under?
          (& (compiler-load-normalized-dirname (& manifest)))
          root)]
      [(CompilerLoadNoPath) true])))

;: The path STATE first read the module `stdlib/<suffix>` from, or -1.
(define (compiler-load-session-state-stdlib-claimant
  [state : (& CompilerLoadSessionState)]
  [stdlib-path : (& str)]) : i64
  (let
    [claims : sym_i64_env.SymI64Env
      (array-ref
        (compiler-load-session-data state).embedded-stdlib-provenance.suffix-claims
        0)]
    (if (compiler-load-stdlib-import? stdlib-path)
      (match (ci.intern-lookup (compiler-load-stdlib-suffix stdlib-path))
        [(InternLookupFound id)
          (sym_i64_env.sym-i64-lookup-id-or (& claims) id -1)]
        [(InternLookupMissing) -1])
      -1)))

;; Verify that SOURCE matches the embedded stdlib projection for SUFFIX via
;; retained proof or blanked equivalence, returning the trusted embedded
;; projection text itself so callers never parse untrusted disk bytes under
;; `<embedded-stdlib>:` provenance (#11186).
(define (compiler-load-verified-embedded-projection-for-disk
  [load-state : (& CompilerLoadSessionState)]
  [suffix : (& str)]
  [source : (& str)]) : ces.CompilerEmbeddedStdlibSource
  (match (compiler-load-embedded-stdlib-source (string.copy suffix))
    [(CompilerEmbeddedStdlibSomeSource embedded-text)
      (if (or
        (compiler-load-session-state-stdlib-proof-matches?
          load-state
          suffix
          source
          (& embedded-text))
        (ces.compiler-embedded-stdlib-source-matches-blanked?
          source
          (& embedded-text)))
        (CompilerEmbeddedStdlibSomeSource embedded-text)
        (CompilerEmbeddedStdlibNoSource))]
    [(CompilerEmbeddedStdlibNoSource) (CompilerEmbeddedStdlibNoSource)]))

;: Record that the stdlib module SUFFIX, interned as SUFFIX-ID, was read from
;: DISK-PATH. Every stdlib module resolution notes its module here, so the
;: name identity does not depend on how the root is spelled relative to the
;: cwd. A path already spelled `stdlib/<suffix>` is its own canonical form and
;: is not mapped, so the table stays empty unless a root lies elsewhere. A
;: suffix names one file per session: when a second file claims it, neither
;: file takes the shared name, and both keep their path-derived names. A
;: multi-view load names every copy `stdlib/<suffix>`; its module views decide
;: whether two copies are one module.
(define (compiler-load-session-state-note-stdlib-path!
  [state : (&mut CompilerLoadSessionState)]
  [suffix-id : i64]
  [suffix : String]
  [disk-path : (& str)]) : unit
  (let
    [path : String (compiler-load-normalize-path disk-path)]
    [identity? : bool (string.eq path (str_cat.str-cat "stdlib/" suffix))]
    [path-id : i64 (compiler-load-session-state-intern state path)]
    [cwd : String
      (string.copy (& (compiler-load-session-invocation-paths-ref state).cwd))]
    [claims : sym_i64_env.SymI64Env
      (array-ref
        (compiler-load-session-data state).embedded-stdlib-provenance.suffix-claims
        0)]
    [paths : sym_i64_env.SymI64Env
      (array-ref
        (compiler-load-session-data state).embedded-stdlib-provenance.canonical-paths
        0)]
    [claimant : i64
      (sym_i64_env.sym-i64-lookup-id-or (& claims) suffix-id path-id)]
    ;; The stdlib image records every interned name, so no checkout path here.
    [key : i64
      (if (and identity? (= claimant path-id))
        path-id
        (compiler-load-session-state-intern
          state
          (compiler-load-canonical-path-at (& cwd) disk-path)))]
    [claimant-key : i64
      (if (= claimant path-id)
        key
        (compiler-load-session-state-intern
          state
          (compiler-load-canonical-path-at (& cwd) (& (ci.intern-str claimant)))))]
    (in-arena
      (unsafe
        (arena.from-raw-handle
          (compiler-load-session-state-embedded-provenance-arena state)))
      (when
        (= (sym_i64_env.sym-i64-lookup-id-or (& claims) suffix-id -1) -1)
        (owned_view.compiler-owned-cell-set!
          (compiler-load-session-data state).embedded-stdlib-provenance.suffix-claims
          0
          (sym_i64_env.sym-i64-bind-id claims suffix-id path-id)))
      (cond
        [(= (sym_i64_env.sym-i64-lookup-id-or (& paths) key 0) -1) unit]
        [(or (= claimant-key key) (compiler-load-multi-view? state))
          (unless
            identity?
            (owned_view.compiler-owned-cell-set!
              (compiler-load-session-data state).embedded-stdlib-provenance.canonical-paths
              0
              (sym_i64_env.sym-i64-bind-id paths key suffix-id)))]
        [else
          (owned_view.compiler-owned-cell-set!
            (compiler-load-session-data state).embedded-stdlib-provenance.canonical-paths
            0
            (sym_i64_env.sym-i64-bind-id
              (sym_i64_env.sym-i64-bind-id paths claimant-key -1)
              key
              -1))]))))

(define (compiler-load-provider-path? [path : (& str)]) : bool
  (or
    (compiler-load-embedded-path? path)
    (compiler-load-stdlib-import? path)
    (compiler-load-stdlib-provider-path? path)))

;: A module resolved from a stdlib root is read as the one stdlib of the link
;: is built, whichever package imports it: with the root package's
;: `compiler-backtrace`, and without `test` (#12260) unless the root package's
;: own stdlib directories hold its `stdlib/<suffix>`, so every copy of it reads
;: alike. Other cfgs stay per package.
(define (compiler-load-provider-cfgs
  [path : (& str)]
  [cfgs : sym_i64_env.SymI64Env]) : sym_i64_env.SymI64Env
  (unless (compiler-load-provider-path? path) (return cfgs))
  (let
    [views : CompilerLoadModuleViews
      (compiler-load-module-views (& compiler-load-active-session-state))]
    [test : i64 (ci.intern "test")]
    [backtrace : i64 (ci.intern "compiler-backtrace")]
    [out : sym_i64_env.SymI64Env
      (cfg_core.compiler-cfg-remove-id
        (cfg_core.compiler-cfg-remove-id cfgs test)
        backtrace)]
    (when
      (!= (parser.compiler-cfg-value views.root backtrace) 0)
      (set! out (cfg_core.compiler-cfg-enable-id out backtrace)))
    (when
      (!= (parser.compiler-cfg-value views.root test) 0)
      (let
        [logical : String
          (compiler-load-canonical-stdlib-path
            (cdiag.compiler-diagnostic-shown-path path))]
        [canonical : String (compiler-load-canonical-path path)]
        (when
          (any? [index (iterator.range 0 (array-length views.tested))]
            (or
              (source_overlay.compiler-source-path-under?
                (& (array-ref views.tested index))
                (& canonical))
              (and
                ;; The first one is the package's own directory, not a root.
                (> index 0)
                (compiler-load-stdlib-import? (& logical))
                (let
                  [source : String
                    (compiler-load-join-root-path
                      (& (array-ref views.tested index))
                      (compiler-load-stdlib-suffix (& logical)))]
                  (and
                    (io.file-exists? (string.copy (& source)))
                    (compiler-load-stdlib-root-owns?
                      (& compiler-load-active-session-state)
                      (& (array-ref views.tested index))
                      (& source)))))))
          (set! out (cfg_core.compiler-cfg-enable-id out test)))))
    out))

(define (compiler-load-multi-view? [state : (& CompilerLoadSessionState)]) : bool
  (match (&
    (array-ref (compiler-load-session-data state).package-graph-inputs 0))
    [(Absent) false]
    [_ true]))

(define (compiler-load-module-views [state : (& CompilerLoadSessionState)]) : CompilerLoadModuleViews
  (owned_view.compiler-owned-element-view
    (compiler-load-session-data state).module-views
    0))

(define (compiler-load-module-views-set!
  [state : (& CompilerLoadSessionState)]
  [views : CompilerLoadModuleViews]) : unit
  (owned_view.compiler-owned-cell-set!
    (compiler-load-session-data state).module-views
    0
    views))

;; Whether CFGS give every cfg name in NAMES the value it had.
(define (compiler-load-cfgs-agree?
  [names : sym_i64_env.SymI64Env]
  [cfgs : sym_i64_env.SymI64Env]) : bool
  (match (sym_i64_env.sym-i64-view names)
    [(SymI64ViewNil) true]
    [(SymI64ViewBind key value rest)
      (and
        (= (parser.compiler-cfg-value cfgs key) value)
        (compiler-load-cfgs-agree? rest cfgs))]))

(define (compiler-load-names-union
  [into : sym_i64_env.SymI64Env]
  [names : sym_i64_env.SymI64Env]) : sym_i64_env.SymI64Env
  (match (sym_i64_env.sym-i64-view names)
    [(SymI64ViewNil) into]
    [(SymI64ViewBind key value rest)
      (compiler-load-names-union
        (if (sym_i64_env.sym-i64-contains-id into key)
          into
          (sym_i64_env.sym-i64-bind-id into key value))
        rest)]))

;; Open the view of MODULE-ID read from PATH under CFGS, ROOTS and the import
;; CONTEXT (package directory or import root). A view of the same source and
;; roots whose closure read cfgs these agree with, and no other context, is
;; reused and pushed as `(- -2 index)`; a new view is pushed as its index. -1
;; outside a multi-view load.
(define (compiler-load-module-view-open!
  [path : (& str)]
  [path-id : i64]
  [module-id : i64]
  [cfgs : sym_i64_env.SymI64Env]
  [roots : (& svec.Vec)]
  [context : (& str)]) : i64
  (unless
    (compiler-load-multi-view? (& compiler-load-active-session-state))
    (return -1))
  (in-arena
    (compiler-load-session-data compiler-load-active-session-state).owner-arena-handle
    (let
      [views : CompilerLoadModuleViews
        (compiler-load-module-views (& compiler-load-active-session-state))]
      [key : i64
        (ci.intern-composite-pair-id
          (ci.intern-composite-pair-id path-id module-id)
          (ci.intern (compiler-load-roots-cache-key roots)))]
      [context-id : i64 (ci.intern (string.copy context))]
      [frame : i64 -1]
      (for [index (iterator.range 0 (array-length views.views))]
        (when
          (and
            (= frame -1)
            (= (array-ref views.views index).key key)
            (or
              (not (array-ref views.views index).local?)
              (= (array-ref views.views index).context context-id))
            (compiler-load-cfgs-agree? (array-ref views.views index).names cfgs))
          (set! frame (- -2 index))))
      (when
        (= frame -1)
        (let
          ;; An entry under a stdlib root is that root's `stdlib/<suffix>`.
          [owned-id : i64
            (ci.intern
              (compiler-load-stdlib-owned-path-from-roots
                (compiler-load-stdlib-decl-path
                  (string.copy path)
                  (& (ci.intern-str module-id)))
                roots))]
          ;; A root's prelude is parsed under its label.
          [parsed-id : i64 (compiler-load-source-path-id path)]
          [parse : CompilerLoadParseLog
            (CompilerLoadParseLog path-id (sym_i64_env.sym-i64-empty) -1)]
          (for [index (iterator.range 0 (array-length views.parses))]
            (when
              (and
                (= (array-ref views.parses index).path-id parsed-id)
                (compiler-load-cfgs-agree?
                  (array-ref views.parses index).names
                  cfgs))
              (set! parse (array-ref views.parses index))))
          (set! frame (array-length views.views))
          (__tl_array-push!
            views.views
            (CompilerLoadModuleView
              key
              path-id
              module-id
              owned-id
              parse.names
              (ci.intern-composite-pair-id owned-id parse.outcomes)
              context-id
              false))))
      (if (< views.depth (array-length views.open))
        (set! (array-ref views.open views.depth) frame)
        (__tl_array-push! views.open frame))
      (+= views.depth 1)
      (compiler-load-module-views-set!
        (& compiler-load-active-session-state)
        views)
      frame)))

;; The innermost new view read an include's CONTENTS or a module, LOCAL? if so.
(define (compiler-load-module-view-read!
  [state : (& CompilerLoadSessionState)]
  [local? : bool]
  [contents : (& str)]) : unit
  (let
    [views : CompilerLoadModuleViews (compiler-load-module-views state)]
    [frame : i64
      (if (> views.depth 0)
        (array-ref views.open (- views.depth 1))
        -1)]
    (when
      (>= frame 0)
      (when local? (set! (array-ref views.views frame).local? true))
      (unless
        (= (string.string-length contents) 0)
        (match (manifest_sha256.digest (byte_buf.str-as-bytes contents))
          [(Sha256FinalizeOk digest)
            (set!
              (array-ref views.views frame).identity
              (ci.intern-composite-pair-id
                (array-ref views.views frame).identity
                (ci.intern (manifest_sha256.to-hex (& digest)))))]
          [(Sha256FinalizeErr _) unit])))))

;; The source a view of PATH-ID parsed, as its load resolved it: an embedded
;; module's original text, so a byte-identical disk copy reads the same.
(define (compiler-load-module-source-text [path-id : i64]) : String
  (match (compiler-load-canonical-source (& (ci.intern-str path-id)))
    [(or (CanonicalDisk text) (CanonicalEmbedded text)) text]
    [(CanonicalUnavailable _) ""]))

;; Close the innermost view into its importer's. A view loaded only to identify
;; it (SHADOW?) yields SKIP unless its load failed.
(define (compiler-load-module-view-close!
  [frame : i64]
  [result : ResultCompilerLoadWithPaths]
  [skip : ResultCompilerLoadWithPaths]
  [shadow? : bool]) : ResultCompilerLoadWithPaths
  (unless
    (= frame -1)
    (in-arena
      (compiler-load-session-data compiler-load-active-session-state).owner-arena-handle
      (let
        [views : CompilerLoadModuleViews
          (compiler-load-module-views (& compiler-load-active-session-state))]
        [view : CompilerLoadModuleView
          (array-ref
            views.views
            (if (< frame -1)
              (- -2 frame)
              frame))]
        (-= views.depth 1)
        (let
          [parent : i64
            (if (> views.depth 0)
              (array-ref views.open (- views.depth 1))
              -1)]
          (when
            (>= parent 0)
            (set!
              (array-ref views.views parent).names
              (compiler-load-names-union
                (array-ref views.views parent).names
                view.names))
            (set!
              (array-ref views.views parent).identity
              (ci.intern-composite-pair-id
                (ci.intern-composite-pair-id
                  (array-ref views.views parent).identity
                  view.module-id)
                view.owned-id))
            (when view.local? (set! (array-ref views.views parent).local? true))))
        (compiler-load-module-views-set!
          (& compiler-load-active-session-state)
          views))))
  (if (and
    shadow?
    (match (& result)
      [(Ok _ _ _ _) true]
      [_ false]))
    skip
    result))

;; Two views of one declared module with different identities are one E0305,
;; for the smallest such module; identical copies in two roots are one module.
(define (compiler-load-check-provider-conflicts
  [entry-path : (& str)]
  [result : ResultCompilerLoadWithPaths]) : ResultCompilerLoadWithPaths
  (let
    [views : CompilerLoadModuleViews
      (compiler-load-module-views (& compiler-load-active-session-state))]
    [clash : i64 -1]
    (for [i (iterator.range 0 (array-length views.views))]
      (for [j (iterator.range 0 i)]
        (let
          [a : CompilerLoadModuleView (array-ref views.views j)]
          [b : CompilerLoadModuleView (array-ref views.views i)]
          (when
            (and
              (= a.module-id b.module-id)
              (not
                (and
                  (= a.identity b.identity)
                  (or
                    (= a.path-id b.path-id)
                    (string.eq
                      (& (compiler-load-module-source-text a.path-id))
                      (& (compiler-load-module-source-text b.path-id))))))
              (or
                (< clash 0)
                (sort.string-less-borrowed?
                  (& (ci.intern-str b.module-id))
                  (& (ci.intern-str clash)))))
            (set! clash b.module-id)))))
    (if (and
      (>= clash 0)
      (match (& result)
        [(Ok _ _ _ _) true]
        [_ false]))
      (Err
        (box
          (cdiag.compiler-diagnostic-load
            AmbiguousImport
            (cdiag.compiler-diagnostic-at-start
              (string.copy entry-path)
              (compiler-load-incompatible-message clash)))))
      result)))

(define (compiler-load-stdlib-module-id? [module-id : i64]) : bool
  (compiler-load-string-prefix-at? (& (ci.intern-str module-id)) "stdlib." 0))

(define (compiler-load-incompatible-message [module-id : i64]) : String
  (str_cat.str-cat
    "compiler-load: incompatible sources for module "
    (ci.intern-str module-id)
    " (different source, cfg selection or resolved input)"))

;: The name identity of the module read from PATH: `stdlib/<suffix>` when a
;: stdlib root resolved it, else PATH itself. The path keeps naming the real
;: file everywhere else, for diagnostics and reads. The lookup does not intern.
;: Lowering asks once per declaration, so the table is read in place rather
;: than through a copy of the whole session. Ids are the active interner's;
;: the driver installs the session's own table as the active one.
(define (compiler-load-canonical-stdlib-path [path : String]) : String
  (let
    [suffix-id : i64
      (compiler-load-session-state-stdlib-suffix-id
        (& compiler-load-active-session-state)
        (& path))]
    (if (< suffix-id 0)
      path
      (str_cat.str-cat "stdlib/" (ci.intern-str suffix-id)))))

(define (compiler-load-session-state-stdlib-suffix-id
  [state : (& CompilerLoadSessionState)]
  [path : (& str)]) : i64
  (let
    [paths : sym_i64_env.SymI64Env
      (array-ref
        (compiler-load-session-data state).embedded-stdlib-provenance.canonical-paths
        0)]
    (if (or (< paths.head 0) (compiler-load-stdlib-import? path))
      -1
      (match (ci.intern-lookup (compiler-load-canonical-path path))
        [(InternLookupFound key)
          (sym_i64_env.sym-i64-lookup-id-or (& paths) key -1)]
        [(InternLookupMissing) -1]))))

;: The name identity of a declaration of MODULE read from PATH. One file can be
;: both `stdlib.<name>` and a package's own module: only the former is stdlib.
;: Under roots of different depth it is several of them, and each keeps its name.
;: A module generated into the file, which no file was read as, is the file's.
(define (compiler-load-stdlib-decl-path [path : String] [module : (& str)]) : String
  (let
    [file : String (compiler-load-canonical-stdlib-path (string.copy path))]
    (if (string.eq (& file) path)
      path
      (let
        [own : String (compiler-load-dotted-module-path-uncached module)]
        (cond
          [(>=
              (compiler-load-session-state-stdlib-claimant
                (& compiler-load-active-session-state)
                (& own))
              0)
            own]
          [(or
              (compiler-load-path-suffix?
                (& (compiler-load-canonical-path path))
                (& own))
              (compiler-load-declared-module? module))
            path]
          [else file])))))

;: Whether a file this session read declares itself MODULE.
(define (compiler-load-declared-module? [module : (& str)]) : bool
  (let
    [summaries : CompilerLoadSurfaceSummaryList
      (compiler-load-surface-summaries)]
    (match (ci.intern-lookup (string.copy module))
      [(InternLookupFound id)
        (any? [index
          (iterator.range
            0
            (compiler-load-surface-summary-list-count (& summaries)))]
          (=
            (__tl-project-field
              (compiler-load-surface-summary-list-at (& summaries) index)
              declaration-module-id)
            id))]
      [(InternLookupMissing) false])))

;: The file this session read the prelude displayed at PATH from. A prelude
;: keeps its canonical path whichever root supplied it, so source-quoting routes
;: ask here rather than opening that spelling in the working directory. Any
;: other path, and a prelude no root supplied, comes back unchanged. An entry,
;: import or include can also read a working-directory file at that path, so a
;: load failure is the configured prelude's only when that prelude's own load
;: failed. Later diagnostics can only be the prelude's: those files' declarations
;: are dropped against it.
(define (compiler-load-prelude-diagnostic-source-path
  [path : (& path str)]
  [load-failure? : bool]
  [secondary? : bool]) : String
  (when
    (or
      (compiler-load-embedded-path? path)
      (compiler-load-string-prefix-at? path "<tli-stdlib>:stdlib/" 0))
    (return (string.copy path)))
  (if (compiler-load-prelude-importer? path)
    (match (ci.intern-lookup
      (compiler-load-stdlib-suffix (& (compiler-load-normalize-path path))))
      [(InternLookupFound suffix-id)
        (let
          [failure : CompilerLoadPreludeFailure
            (array-ref
              (compiler-load-session-data compiler-load-active-session-state).embedded-stdlib-provenance.prelude-failure
              0)]
          [claim : i64
            (compiler-load-session-state-stdlib-claimant
              (& compiler-load-active-session-state)
              (& (compiler-load-normalize-path path)))]
          ;; A transitive load failure still quotes its configured importer.
          ;; Its primary may name a working-directory file at a prelude path.
          [from-prelude? : bool
            (and
              (= failure.suffix-id suffix-id)
              (or secondary? failure.primary?))]
          (if (or (< claim 0) (and load-failure? (not from-prelude?)))
            (string.copy path)
            (ci.intern-str claim)))]
      [(InternLookupMissing) (string.copy path)])
    (string.copy path)))

(define (compiler-load-prelude-source-path
  [path : (& path str)]
  [load-failure? : bool]) : String
  (compiler-load-prelude-diagnostic-source-path path load-failure? false))

(define (compiler-load-note-prelude-load-result
  [path : (& path str)]
  [result : ResultCompilerLoadWithPaths]) : ResultCompilerLoadWithPaths
  (match result
    [(Ok decls paths modules seen) (Ok decls paths modules seen)]
    [(Err diag)
      (match (ci.intern-lookup (compiler-load-stdlib-suffix (string.copy path)))
        [(InternLookupFound suffix-id)
          (set!
            (array-ref
              (compiler-load-session-data compiler-load-active-session-state).embedded-stdlib-provenance.prelude-failure
              0)
            (CompilerLoadPreludeFailure
              suffix-id
              (string.eq (cdiag.compiler-diagnostic-path (& (deref diag))) path)))]
        [(InternLookupMissing) unit])
      (Err diag)]))

(define (compiler-load-session-note-embedded-stdlib-source!) : unit
  (compiler-load-session-state-note-embedded-stdlib-source!
    (& compiler-load-active-session-state)))

(define (compiler-load-session-reset-pools!) : unit
  (parser.compiler-parse-decl-origin-cache-reset!)
  ;; Reset pools end every load whose programs they held.
  (compiler-load-session-state-load-resolution-end!
    (& compiler-load-active-session-state))
  ;; Global resets do not own the previously installed context cells. Detach
  ;; before truncating so stale scratch-owned cells are not updated.
  (ast.ast-node-pool-active-context-clear!)
  (compiler-load-surface-summaries-reset!)
  (compiler-load-session-state-lazy-qualified-observer-reset!
    (&mut compiler-load-active-session-state))
  (set!
    (array-ref
      (compiler-load-session-data compiler-load-active-session-state).surface-summary-load-depth
      0)
    0)
  (if (compiler-load-session-cache-enabled?)
    (begin
      ;; Cached programs below the floor go back to their parsed form (#8757).
      (ast.ast-node-protected-restore!)
      (ast.ast-node-pool-reset-to! (compiler-load-session-ast-floor-value))
      (ast.ty-node-pool-reset-to! (compiler-load-session-ty-floor-value)))
    (begin
      ;; Standalone sessions own no cached AST whose cold parse sidecars must
      ;; survive. Clear the spanned reader pool before their arena is retired,
      ;; matching compiler-load-session-state-reset-pools-with-pools! below.
      (reader.sp-node-pool-reset!)
      (ast.ast-node-protected-floor-set! 0)
      (ast.ast-node-pool-reset!)
      (ast.ty-node-pool-reset!))))

(define (compiler-load-session-reset-pools-to-reader-floor!
  [start : CompilerLoadReaderFloor]) : unit
  ;; Call only after the default parser's reader-backed results have been
  ;; consumed. Mid-check resets can occur inside lint with an outer tree live.
  (compiler-load-session-reset-pools!)
  (let
    [floor : CompilerLoadReaderFloor
      (if (and
        (> compiler-load-edit-owner 0)
        (!= start.publication compiler-load-reader-publication))
        compiler-load-edit-reader-floor
        start)]
    (when
      (and
        (compiler-load-session-cache-enabled?)
        (= compiler-load-reader-publication floor.publication)
        (= (reader.sp-node-pool-reset-generation-value) floor.reader-generation)
        (>= (reader.sp-node-pool-len) floor.rows))
      (let
        [storage : i64
          (parser.compiler-parse-origin-storage
            (parser.compiler-parse-control-from-cfg (sym_i64_env.sym-i64-empty)))]
        [now : parser.CompilerParseOriginCheckpoint
          (parser.compiler-parse-origin-checkpoint storage)]
        (when
          (and
            (=
              (parser.compiler-parse-origin-word storage 1)
              floor.origin-generation)
            (>= now.occurrences floor.origins.occurrences)
            (>= now.runs floor.origins.runs)
            (>= now.wide-spans floor.origins.wide-spans))
          (parser.compiler-parse-origin-rollback! storage floor.origins)
          (reader.sp-node-pool-truncate! floor.rows)
          (return unit))))
    ;; Sidecars still visible after a generation switch can carry slot keys
    ;; into this edit. Keep their addresses until the session is retired.
    (when
      (> compiler-load-edit-owner 0)
      (set! compiler-load-edit-can-rewind false))))

(define (compiler-load-session-state-reset-pools-with-pools!
  [state : CompilerLoadSessionState]
  [pools : ast.AstNodePoolContext]) : unit
  (parser.compiler-parse-decl-origin-cache-reset!)
  (compiler-load-session-state-load-resolution-end! (& state))
  (compiler-load-session-state-surface-summaries-reset! (& state))
  (compiler-load-session-state-lazy-qualified-observer-reset! (&mut state))
  (set!
    (array-ref (compiler-load-session-data state).surface-summary-load-depth 0)
    0)
  (if (compiler-load-session-state-cache-enabled? state)
    (begin
      ;; Cached programs below the floor go back to their parsed form (#8757).
      (ast.ast-node-protected-restore!)
      (ast.ast-node-pool-context-reset-to!
        pools
        (compiler-load-session-state-ast-floor-value state)
        (compiler-load-session-state-ty-floor-value state)))
    (begin
      (reader.sp-node-pool-reset!)
      (ast.ast-node-protected-floor-set! 0)
      (ast.ast-node-pool-context-reset-to! pools 0 0))))

(define (compiler-load-session-reset-interns!) : unit
  (compiler-load-session-state-embedded-provenance-reset!
    (& compiler-load-active-session-state))
  (compiler-load-surface-summaries-reset!)
  (compiler-load-session-state-lazy-qualified-observer-reset!
    (&mut compiler-load-active-session-state))
  (set!
    (array-ref
      (compiler-load-session-data compiler-load-active-session-state).surface-summary-load-depth
      0)
    0)
  (if (compiler-load-session-cache-enabled?)
    (begin
      (ci.intern-reset-to! (compiler-load-session-intern-floor-value))
      (ci.intern-persistent-arena-reset-to-floor!))
    (ci.intern-reset!)))

(define (compiler-load-session-state-reset-interns-with-state!
  [load-state : CompilerLoadSessionState]
  [intern-state : (&mut intern-state ci.InternCompatState)]) : unit
  (compiler-load-session-state-embedded-provenance-reset! (& load-state))
  (compiler-load-session-state-surface-summaries-reset! (& load-state))
  (compiler-load-session-state-lazy-qualified-observer-reset! (&mut load-state))
  (set!
    (array-ref
      (compiler-load-session-data load-state).surface-summary-load-depth
      0)
    0)
  (if (compiler-load-session-state-cache-enabled? load-state)
    (begin
      (ci.intern-compat-state-reset-to!
        intern-state
        (compiler-load-session-state-intern-floor-value load-state))
      (ci.intern-compat-state-persistent-arena-reset-to-floor! intern-state))
    (ci.intern-compat-state-reset! intern-state)))

(define (compiler-load-session-state-runtime-prelude-cache-fill!
  [state : (& state CompilerLoadSessionState)]
  [index : i64]) : unit
  (unless
    (>= index compiler-load-runtime-prelude-cache-capacity)
    (owned_view.compiler-owned-cell-set!
      (compiler-load-session-data state).runtime-prelude-cache
      index
      (CompilerLoadPreludeCacheEmpty))
    (compiler-load-session-state-runtime-prelude-cache-fill! state (+ index 1))))

(define (compiler-load-session-state-runtime-prelude-cache-clear!
  [state : (& state CompilerLoadSessionState)]) : unit
  (compiler-load-session-state-runtime-prelude-cache-fill! state 0)
  (owned_view.compiler-owned-cell-set!
    (compiler-load-session-data state).runtime-prelude-cache-ready
    0
    true))

(define (compiler-load-runtime-prelude-cache-clear!) : unit
  (compiler-load-session-state-runtime-prelude-cache-clear!
    (& compiler-load-active-session-state)))

(define (compiler-load-session-state-runtime-prelude-cache-ensure!
  [state : (& state CompilerLoadSessionState)]) : unit
  (if (array-ref
    (compiler-load-session-data state).runtime-prelude-cache-ready
    0)
    unit
    (compiler-load-session-state-runtime-prelude-cache-clear! state)))

(define (compiler-load-intern-id-seq-equal?
  [left : (& left CompilerLoadInternIdSeq)]
  [right : (& right CompilerLoadInternIdSeq)]) : bool
  (let
    [count : i64 left.len]
    [same : bool (= count right.len)]
    [index : i64 0]
    (while (and same (< index count))
      (set! same (= (array-ref left.slots index) (array-ref right.slots index)))
      (+= index 1))
    same))

;; The copy runs under whichever arena the caller made current, so the cached
;; key's ids land in the same long-lived arena the cons spine used to.
(define (compiler-load-intern-id-seq-copy [ids : (& CompilerLoadInternIdSeq)]) : CompilerLoadInternIdSeq
  (let
    [count : i64 ids.len]
    [slots : (__tl_dyn-array i64) (__tl_make-array i64 count)]
    (for [index (iterator.range 0 count)]
      (set! (array-ref slots index) (array-ref ids.slots index)))
    (CompilerLoadInternIdSeq slots count)))

(define (compiler-load-prelude-cache-key-equal?
  [left : (& left CompilerLoadPreludeCacheKey)]
  [right : (& right CompilerLoadPreludeCacheKey)]) : bool
  (and
    (compiler-load-intern-id-seq-equal? left.root-ids right.root-ids)
    (compiler-load-cfg-key-equal? left.cfgs right.cfgs)))

(define (compiler-load-prelude-cache-key-copy
  [key : (& key CompilerLoadPreludeCacheKey)]) : CompilerLoadPreludeCacheKey
  (CompilerLoadPreludeCacheKey
    (compiler-load-intern-id-seq-copy (& key.root-ids))
    (compiler-load-cfg-key-copy (& key.cfgs))))

(define (compiler-load-session-state-runtime-prelude-cache-lookup-from
  [state : (&mut CompilerLoadSessionState)]
  [key : (& key CompilerLoadPreludeCacheKey)]) : CompilerLoadPreludeCacheLookup
  (let
    [result : CompilerLoadPreludeCacheLookup (CompilerLoadPreludeCacheMiss)]
    (for [index (iterator.range 0 compiler-load-runtime-prelude-cache-capacity)]
      (match (&
        (array-ref
          (compiler-load-session-data state).runtime-prelude-cache
          index))
        [(CompilerLoadPreludeCacheEmpty) (break)]
        [(CompilerLoadPreludeCacheFull slot-key decls paths modules seen)
          (when
            (compiler-load-prelude-cache-key-equal? slot-key key)
            (set!
              result
              (CompilerLoadPreludeCacheHit
                (ast.clone-ast-decl-list decls)
                (ast.clone-ast-decl-path-list paths)
                (ast.clone-ast-decl-module-list modules)
                seen))
            (break))]))
    (match (& result)
      [(CompilerLoadPreludeCacheHit _ paths _ _)
        (compiler-load-session-state-note-embedded-stdlib-paths! state paths)
        result]
      [(CompilerLoadPreludeCacheMiss) result])))

(define (compiler-load-session-state-runtime-prelude-cache-lookup
  [state : (&mut CompilerLoadSessionState)]
  [key : (& key CompilerLoadPreludeCacheKey)]) : CompilerLoadPreludeCacheLookup
  (compiler-load-session-state-runtime-prelude-cache-ensure! state)
  (compiler-load-session-state-runtime-prelude-cache-lookup-from state key))

(define (compiler-load-session-state-runtime-prelude-cache-store-at
  [state : (& state CompilerLoadSessionState)]
  [key : (& CompilerLoadPreludeCacheKey)]
  [decls : (& ast.AstDeclList)]
  [paths : (& ast.AstDeclPathList)]
  [modules : (& ast.AstDeclModuleList)]
  [seen : sym_i64_env.SymI64Env]) : bool
  (compiler-load-session-state-runtime-prelude-cache-ensure! state)
  (for [index (iterator.range 0 compiler-load-runtime-prelude-cache-capacity)]
    (let
      [store? : bool
        (match (&
          (array-ref
            (compiler-load-session-data state).runtime-prelude-cache
            index))
          [(CompilerLoadPreludeCacheEmpty) true]
          [(CompilerLoadPreludeCacheFull slot-key _ _ _ _)
            (compiler-load-prelude-cache-key-equal? slot-key key)])]
      (when
        store?
        (in-arena
          (compiler-load-session-data state).owner-arena-handle
          (owned_view.compiler-owned-cell-set!
            (compiler-load-session-data state).runtime-prelude-cache
            index
            (CompilerLoadPreludeCacheFull
              (compiler-load-prelude-cache-key-copy key)
              (compiler-load-decl-list-append decls (& (ast.ast-decl-list-new)))
              (compiler-load-decl-path-list-append
                paths
                (& (ast.ast-decl-path-list-new)))
              (compiler-load-decl-module-list-append
                modules
                (& (ast.ast-decl-module-list-new)))
              seen)))
        (return true))))
  false)

(define (compiler-load-session-state-runtime-prelude-cache-store
  [state : (&mut CompilerLoadSessionState)]
  [key : (& CompilerLoadPreludeCacheKey)]
  [decls : (& ast.AstDeclList)]
  [paths : (& ast.AstDeclPathList)]
  [modules : (& ast.AstDeclModuleList)]
  [seen : sym_i64_env.SymI64Env]) : unit
  (in-arena
    (compiler-load-session-data state).owner-arena-handle
    (compiler-load-session-state-runtime-prelude-cache-ensure! state)
    (when
      (compiler-load-session-state-runtime-prelude-cache-store-at
        state
        key
        decls
        paths
        modules
        seen)
      (compiler-load-session-state-note-persistent! state))))

(define (compiler-load-session-state-runtime-prelude-cache-store-with-pools
  [state : (&mut CompilerLoadSessionState)]
  [key : (& CompilerLoadPreludeCacheKey)]
  [decls : (& ast.AstDeclList)]
  [paths : (& ast.AstDeclPathList)]
  [modules : (& ast.AstDeclModuleList)]
  [seen : sym_i64_env.SymI64Env]
  [pools : ast.AstNodePoolContext]) : unit
  (in-arena
    (compiler-load-session-data state).owner-arena-handle
    (compiler-load-session-state-runtime-prelude-cache-ensure! state)
    (when
      (compiler-load-session-state-runtime-prelude-cache-store-at
        state
        key
        decls
        paths
        modules
        seen)
      (compiler-load-session-state-note-persistent-with-pools! state pools))))

(define (compiler-load-root-cache-ids-from
  [roots : (& roots svec.Vec)]
  [index : i64]
  [count : i64]) : CompilerLoadInternIdSeq
  (let
    [len : i64
      (if (< index count)
        (- count index)
        0)]
    [slots : (__tl_dyn-array i64) (__tl_make-array i64 len)]
    (for [cursor (iterator.range 0 len)]
      (let
        [root : String
          (compiler-load-normalize-path (svec.get roots (+ index cursor) ""))]
        (set! (array-ref slots cursor) (compiler-load-source-path-id root))))
    (CompilerLoadInternIdSeq slots len)))

(define (compiler-load-session-state-runtime-prelude-cache-key
  [state : (& CompilerLoadSessionState)]
  [stdlib-roots : (& svec.Vec)]
  [cfgs : sym_i64_env.SymI64Env]) : CompilerLoadPreludeCacheKey
  (compiler-load-session-state-note-configured-stdlib-roots! state stdlib-roots)
  (let
    [effective-roots : svec.Vec
      (compiler-load-roots-with-fallback
        stdlib-roots
        (& (compiler-load-session-invocation-paths-ref state).stdlib-fallback))]
    [root-ids : CompilerLoadInternIdSeq
      (compiler-load-root-cache-ids-from
        effective-roots
        0
        (svec.len (& effective-roots)))]
    (CompilerLoadPreludeCacheKey root-ids cfgs)))

(define (compiler-load-runtime-prelude-cache-key
  [stdlib-roots : (& svec.Vec)]
  [cfgs : sym_i64_env.SymI64Env]) : CompilerLoadPreludeCacheKey
  (compiler-load-session-state-runtime-prelude-cache-key
    (& compiler-load-active-session-state)
    stdlib-roots
    cfgs))

(define (compiler-load-runtime-prelude-cache-lookup
  [key : (& CompilerLoadPreludeCacheKey)]) : CompilerLoadPreludeCacheLookup
  (compiler-load-session-state-runtime-prelude-cache-lookup
    (&mut compiler-load-active-session-state)
    key))

(define (compiler-load-runtime-prelude-cache-store
  [key : (& CompilerLoadPreludeCacheKey)]
  [decls : (& ast.AstDeclList)]
  [paths : (& ast.AstDeclPathList)]
  [modules : (& ast.AstDeclModuleList)]
  [seen : sym_i64_env.SymI64Env]) : unit
  ;; The arena-store effect summary needs this explicit persistent arena at the
  ;; wrapper boundary: the state-taking store's own in-arena does not cover its
  ;; write through the global active-session state argument.
  (in-arena
    (compiler-load-session-data compiler-load-active-session-state).owner-arena-handle
    (compiler-load-session-state-runtime-prelude-cache-store
      (&mut compiler-load-active-session-state)
      key
      decls
      paths
      modules
      seen)))

(define (compiler-load-roots-cache-key-from
  [roots : (& roots svec.Vec)]
  [index : i64]
  [count : i64]
  [out : String]) : String
  (if (>= index count)
    out
    (let
      [root : String (svec.get roots index "")]
      (compiler-load-roots-cache-key-from
        roots
        (+ index 1)
        count
        (str_cat.str-cat
          out
          (string.int->string (string.string-length root))
          ":"
          root
          ";")))))

(define (compiler-load-roots-cache-key [roots : (& roots svec.Vec)]) : String
  (compiler-load-roots-cache-key-from roots 0 (svec.len roots) ""))

(define (compiler-load-cfg-cache-key-from
  [cfgs : sym_i64_env.SymI64Env]
  [out : String]) : String
  (match (sym_i64_env.sym-i64-view cfgs)
    [(SymI64ViewNil) out]
    [(SymI64ViewBind key value rest)
      (if (< key 0)
        (compiler-load-cfg-cache-key-from rest out)
        (compiler-load-cfg-cache-key-from
          rest
          (str_cat.str-cat
            out
            (cfg_core.compiler-cfg-key-name key)
            "="
            (string.int->string value)
            ";")))]))

(define (compiler-load-cfg-cache-key [cfgs : sym_i64_env.SymI64Env]) : String
  (compiler-load-cfg-cache-key-from cfgs ""))

(define (compiler-load-prelude-cache-key
  [kind : String]
  [stdlib-roots : (& svec.Vec)]
  [cfgs : sym_i64_env.SymI64Env]) : String
  (let
    [effective-roots : svec.Vec (compiler-load-roots-with-env stdlib-roots)]
    (str_cat.str-cat
      kind
      "|roots:"
      (compiler-load-roots-cache-key effective-roots)
      "|cfg:"
      (compiler-load-cfg-cache-key cfgs))))

(define (compiler-load-session-state-program-cache-key-id
  [state : (& CompilerLoadSessionState)]
  [kind : CompilerLoadProgramSourceKind]
  [path-id : i64]
  [cfgs : sym_i64_env.SymI64Env]) : CompilerLoadProgramCacheKey
  ;; Who may write what changes during a session, with a manifest below a root.
  ;; Lookup-only key construction must not raise `intern-floor`; cache and
  ;; admission stores persist their keys' intern IDs when writing.
  (CompilerLoadProgramCacheKey
    kind
    path-id
    (match kind
      [(CompilerLoadProgramEmbedded) cfgs]
      [_
        (compiler-load-source-parse-cfgs state (& (ci.intern-str path-id)) cfgs)])))

(define (compiler-load-program-cache-key-id
  [kind : CompilerLoadProgramSourceKind]
  [path-id : i64]
  [cfgs : sym_i64_env.SymI64Env]) : CompilerLoadProgramCacheKey
  (compiler-load-session-state-program-cache-key-id
    (& compiler-load-active-session-state)
    kind
    path-id
    cfgs))

(define (compiler-load-char-code-at [text : (& text str)] [idx : i64]) : i64
  (cast (string.string-ref text idx) : i64))

(define (compiler-load-path-separator? [c : char]) : bool
  (fs.path-separator? c))

(define (compiler-load-absolute-path? [path : (& path str)]) : bool
  (fs.path-absolute? path))

(define (compiler-load-dirname [path : (& path str)]) : String
  (let
    [n : i64 (string.string-length path)]
    [last : i64 -1]
    (for [i (iterator.range 0 n)]
      (if (compiler-load-path-separator? (string.string-ref path i))
        (set! last i)
        (set! last last)))
    (if (< last 0)
      ""
      (string.substring path 0 (+ last 1)))))

(define (compiler-load-join-import-path
  [importer-path : (& str)]
  [import-path : String]) : String
  (if (compiler-load-absolute-path? import-path)
    import-path
    (str_cat.str-cat (compiler-load-dirname importer-path) import-path)))

(define (compiler-load-normalize-path [path : (& path str)]) : String
  (fs.path-normalize path))

(define (compiler-load-safe-relative? [path : (& path str)]) : bool
  (fs.path-safe-relative? path))

(define (compiler-load-string-prefix-at?
  [text : (& text str)]
  [prefix : (& prefix str)]
  [start : i64]) : bool
  (let
    [text-len : i64 (string.string-length text)]
    [prefix-len : i64 (string.string-length prefix)]
    (if (< start 0)
      false
      (if (> (+ start prefix-len) text-len)
        false
        (let
          [i : i64 0]
          [ok : bool true]
          (while ok
            (if (< i prefix-len)
              (if (=
                (compiler-load-char-code-at text (+ start i))
                (compiler-load-char-code-at prefix i))
                (+= i 1)
                (set! ok false))
              (set! ok false)))
          (= i prefix-len))))))

(define (compiler-load-string-contains-from?
  [text : (& text str)]
  [needle : (& needle str)]
  [start : i64]) : bool
  (let
    [text-len : i64 (string.string-length text)]
    [needle-len : i64 (string.string-length needle)]
    [i : i64 start]
    [found : bool false]
    (while (and (not found) (<= (+ i needle-len) text-len))
      (if (compiler-load-string-prefix-at? text needle i)
        (set! found true)
        (+= i 1)))
    found))

(define (compiler-load-string-contains?
  [text : (& text str)]
  [needle : (& needle str)]) : bool
  (compiler-load-string-contains-from? text needle 0))

(define (compiler-load-session-state-lazy-import-mode-enabled?
  [state : (& CompilerLoadSessionState)]) : bool
  (array-ref (compiler-load-session-data state).cache-enabled 2))

(define (compiler-load-session-state-lazy-import-mode-set-enabled!
  [state : CompilerLoadSessionState]
  [enabled : bool]) : unit
  (set! (array-ref (compiler-load-session-data state).cache-enabled 2) enabled))

(define (compiler-load-session-state-lazy-imports-enabled?
  [state : (& CompilerLoadSessionState)]) : bool
  (and
    (compiler-load-session-state-lazy-import-mode-enabled? state)
    (compiler-load-session-invocation-paths-ref state).lazy-imports))

(define (compiler-load-prelude-importer? [path : (& str)]) : bool
  (let
    [normalized : String
      (compiler-load-normalize-path
        (& (cdiag.compiler-diagnostic-shown-path path)))]
    (or
      (compiler-load-path-suffix? (& normalized) "stdlib/runtime.tl")
      (compiler-load-path-suffix?
        (& normalized)
        compiler-load-core-macro-prelude-path))))

(define (compiler-load-stdlib-import? [path : (& path str)]) : bool
  (or
    (compiler-load-string-prefix-at? path "stdlib/" 0)
    (compiler-load-string-prefix-at? path "stdlib\\" 0)))

(define (compiler-load-embedded-path? [path : (& str)]) : bool
  (compiler-load-string-prefix-at? path "<embedded-stdlib>:stdlib/" 0))

(define (compiler-load-stdlib-test-import? [path : (& path str)]) : bool
  (or
    (compiler-load-string-prefix-at? path "stdlib/tests/" 0)
    (compiler-load-string-prefix-at? path "stdlib\\tests\\" 0)))

(define (compiler-load-stdlib-source-module-import? [path : (& path str)]) : bool
  (and
    (compiler-load-stdlib-import? path)
    (not (compiler-load-stdlib-test-import? path))
    (compiler-load-tl-path? path)))

(define (compiler-load-stdlib-suffix [path : (& path str)]) : String
  (string.substring path 7 (- (string.string-length path) 7)))

(define (compiler-load-join-root-path [root : (& str)] [suffix : String]) : String
  (let
    [n : i64 (string.string-length root)]
    (if (= n 0)
      suffix
      (let
        [last : char (string.string-ref root (- n 1))]
        (if (compiler-load-path-separator? last)
          (str_cat.str-cat root suffix)
          (str_cat.str-cat root "/" suffix))))))

;; Resolved git checkouts may live under a machine-local cache directory.
(define (compiler-load-dependency-root [manifest-dir : (& str)] [path : String]) : String
  (if (compiler-load-absolute-path? (& path))
    path
    (compiler-load-join-root-path manifest-dir path)))

(define (compiler-load-string-vec-push-copy [roots : svec.Vec] [root : String]) : svec.Vec
  (let
    [next-roots : svec.Vec roots]
    (svec.push-ref! (&mut next-roots) root)
    next-roots))

(define (compiler-load-roots-with-fallback
  [roots : (& roots svec.Vec)]
  [fallback : (& str)]) : svec.Vec
  (if (or (= (string.string-length fallback) 0) (svec.contains? roots fallback))
    (svec.clone-vec roots)
    (compiler-load-string-vec-push-copy
      (svec.clone-vec roots)
      (string.copy fallback))))

(define (compiler-load-roots-with-env [roots : (& svec.Vec)]) : svec.Vec
  (compiler-load-roots-with-fallback
    roots
    (&
      (compiler-load-session-invocation-paths-ref
        compiler-load-active-session-state).stdlib-fallback)))

(define (compiler-load-stdlib-root-configured? [roots : (& svec.Vec)]) : bool
  (or
    (> (svec.len roots) 0)
    (>
      (string.string-length
        (&
          (compiler-load-session-invocation-paths-ref
            compiler-load-active-session-state).stdlib-fallback))
      0)))

(define (compiler-load-cache-root-prefix [root : (& str)]) : String
  (compiler-load-join-root-path (compiler-load-normalize-path root) ""))

(define (compiler-load-cache-path-under-root?
  [normalized-path : (& normalized-path str)]
  [root : (& str)]) : bool
  (if (= (string.string-length root) 0)
    false
    (compiler-load-string-prefix-at?
      normalized-path
      (compiler-load-cache-root-prefix root)
      0)))

(define (compiler-load-path-under-roots-from?
  [normalized-path : (& normalized-path str)]
  [roots : (& svec.Vec)]
  [count : i64]) : bool
  (for [index (iterator.range 0 count)]
    (when
      (compiler-load-cache-path-under-root?
        normalized-path
        (& (svec.get roots index "")))
      (return true)))
  false)

(define (compiler-load-session-file-cache-immediate-stdlib?
  [path : (& str)]
  [stdlib-roots : (& svec.Vec)]
  [stdlib-fallback : (& str)]) : bool
  (let
    [normalized : String (compiler-load-normalize-path path)]
    (if (compiler-load-stdlib-import? (& normalized))
      true
      (let
        [effective-roots : svec.Vec
          (compiler-load-roots-with-fallback stdlib-roots stdlib-fallback)]
        (for [i (iterator.range 0 (svec.len (& effective-roots)))]
          (let
            [root : String
              (compiler-load-normalize-path (svec.get (& effective-roots) i ""))]
            (when
              (compiler-load-cache-path-under-root? (& normalized) (& root))
              (let
                [root-len : i64 (string.string-length (& root))]
                [norm-len : i64 (string.string-length (& normalized))]
                [start : i64
                  (if (and
                    (< root-len norm-len)
                    (compiler-load-path-separator?
                      (string.string-ref (& normalized) root-len)))
                    (+ root-len 1)
                    root-len)]
                [suffix : String
                  (string.substring (& normalized) start (- norm-len start))]
                (when
                  (compiler-load-embedded-stdlib-contains? suffix)
                  (return true))))))
        false))))

(define (compiler-load-session-file-cache-immediate?
  [path : (& str)]
  [stdlib-roots : (& svec.Vec)]
  [stdlib-fallback : (& str)]) : bool
  (let
    [normalized : String (compiler-load-normalize-path path)]
    (if (compiler-load-stdlib-import? normalized)
      true
      (let
        [effective-roots : svec.Vec
          (compiler-load-roots-with-fallback stdlib-roots stdlib-fallback)]
        (compiler-load-path-under-roots-from?
          normalized
          (& effective-roots)
          (svec.len (& effective-roots)))))))

(define (compiler-load-root-source-path
  [root : (& str)]
  [suffix : (& str)]
  [candidate : String]
  [paths : (& cli_option.CompilerInvocationPaths)]) : String
  ;; The cwd's `stdlib` has one spelling, the one its files have as entries.
  (let
    [own : String (str_cat.str-cat "stdlib/" (string.copy suffix))]
    (when
      (and
        (string.eq (& paths.cwd) (fs.current-dir))
        (string.eq
          (compiler-load-canonical-path-at (& paths.cwd) (& candidate))
          (compiler-load-canonical-path-at (& paths.cwd) (& own))))
      (return own)))
  ;; Retain the first CLI spelling of the selected physical root. A relative
  ;; source path can be reopened only from the directory that bound it.
  (when
    (fs.path-absolute? root)
    (for [i (iterator.range 0 (svec.len (& paths.stdlib-root-spellings)))]
      (let
        [spelling : String (svec.get (& paths.stdlib-root-spellings) i "")]
        [path : String
          (compiler-load-normalize-path
            (compiler-load-join-root-path spelling (string.copy suffix)))]
        (when
          (string.eq
            root
            (cli_option.compiler-invocation-path (& spelling) (& paths.cwd)))
          (if (or
            (fs.path-absolute? (& spelling))
            (not (string.eq (& paths.cwd) (fs.current-dir)))
            ;; It would spell another module.
            (compiler-load-stdlib-import? (& path)))
            (return candidate)
            (return path))))))
  candidate)

(define (compiler-load-resolve-stdlib-root-raw-with-state
  [state : (& state CompilerLoadSessionState)]
  [suffix : (& str)]
  [roots : (& svec.Vec)]) : CompilerLoadRootPath
  (when
    (compiler-load-safe-relative? suffix)
    (for [i (iterator.range 0 (svec.len roots))]
      (let
        [cwd (& (compiler-load-session-invocation-paths-ref state).cwd)]
        [root : String (svec.get roots i "")]
        [candidate : String
          (compiler-load-join-root-path (& root) (string.copy suffix))]
        [probe : io.ResultIoBool
          (match (io.try-file-exists? (& candidate))
            [(OkIoBool true)
              (OkIoBool
                (compiler-load-stdlib-root-owns?
                  state
                  (& (cli_option.compiler-stdlib-path (& root) cwd))
                  (& (cli_option.compiler-stdlib-path (& candidate) cwd))))]
            [(OkIoBool false)
              (when
                (compiler-load-session-state-disk-observer-active? state)
                (compiler-load-session-state-disk-observer-note-absent!
                  state
                  (& candidate)))
              (OkIoBool false)]
            [(ErrIoBool error) (ErrIoBool error)])]
        (match probe
          [(OkIoBool false) unit]
          [_
            (let
              [source-path : String
                (compiler-load-root-source-path
                  (& root)
                  suffix
                  candidate
                  (& (compiler-load-session-invocation-paths-ref state)))]
              ;; A failed probe reserves this candidate just like a hit.
              (return
                (match probe
                  [(ErrIoBool _) (RootProbeFailed source-path)]
                  [_ (RootFound source-path)])))]))))
  (RootAbsent))

(define (compiler-load-resolve-stdlib-root-raw
  [suffix : (& str)]
  [roots : (& svec.Vec)]) : CompilerLoadRootPath
  (compiler-load-resolve-stdlib-root-raw-with-state
    (& compiler-load-active-session-state)
    suffix
    roots))

(define (compiler-load-resolve-stdlib-root-with-state
  [state : (& state CompilerLoadSessionState)]
  [suffix : (& str)]
  [roots : (& svec.Vec)]) : CompilerLoadRootPath
  (compiler-load-session-state-note-configured-stdlib-roots! state roots)
  (compiler-load-resolve-stdlib-root-raw-with-state
    state
    suffix
    (&
      (compiler-load-roots-with-fallback
        roots
        (& (compiler-load-session-invocation-paths-ref state).stdlib-fallback)))))

(define (compiler-load-resolve-stdlib-root
  [suffix : (& str)]
  [roots : (& svec.Vec)]) : CompilerLoadRootPath
  (compiler-load-resolve-stdlib-root-with-state
    (& compiler-load-active-session-state)
    suffix
    roots))

(define (compiler-load-embedded-stdlib-source [suffix : String]) : ces.CompilerEmbeddedStdlibSource
  (if (compiler-load-safe-relative? suffix)
    (ces.compiler-embedded-stdlib-lookup suffix)
    (CompilerEmbeddedStdlibNoSource)))

;; Whether the embedded stdlib has `suffix`, under the same guard as
;; `compiler-load-embedded-stdlib-source` but without decoding it.
(define (compiler-load-embedded-stdlib-contains? [suffix : String]) : bool
  (if (compiler-load-safe-relative? suffix)
    (ces.compiler-embedded-stdlib-contains? suffix)
    false))

(define (compiler-load-embedded-stdlib-source-for-path [path : (& str)]) : ces.CompilerEmbeddedStdlibSource
  (if (compiler-load-embedded-path? path)
    (compiler-load-embedded-stdlib-source
      (compiler-load-stdlib-suffix (cdiag.compiler-diagnostic-shown-path path)))
    (CompilerEmbeddedStdlibNoSource)))

(define (compiler-load-embedded-stdlib-contains-path? [path : (& str)]) : bool
  (if (compiler-load-embedded-path? path)
    (compiler-load-embedded-stdlib-contains?
      (compiler-load-stdlib-suffix (cdiag.compiler-diagnostic-shown-path path)))
    false))

(define (compiler-load-resolve-import-with-roots
  [importer-path : (& str)]
  [import-path : String]
  [stdlib-roots : (& svec.Vec)]) : String
  (match (compiler-load-resolve-import-result-with-roots-with-state
    (&mut compiler-load-active-session-state)
    (& (string.copy importer-path))
    (string.copy import-path)
    stdlib-roots)
    [(Ok resolved) resolved]
    [_ import-path]))

;; A relative path names the file next to the importer. Only an embedded
;; importer has no such file: its siblings and includes, and a path spelled
;; `stdlib/...` that names nothing there, resolve through the stdlib resolver
;; like a dotted stdlib import (#10843).
(define (compiler-load-resolve-ordinary-file-path-with-state
  [state : (&mut CompilerLoadSessionState)]
  [importer-path : (& str)]
  [import-path : String]
  [stdlib-roots : (& svec.Vec)]) : ResultCompilerLoadFilePath
  (let
    ;; Probe the joined spelling itself: normalizing `dir/..` away first would
    ;; skip a directory the host cannot traverse.
    [joined : String
      (compiler-load-join-import-path
        (& (cdiag.compiler-diagnostic-shown-path importer-path))
        (string.copy import-path))]
    [bundled? : bool (compiler-load-embedded-path? importer-path)]
    [primary : String (compiler-load-normalize-path (& joined))]
    [beside-bundled? : bool
      (and
        bundled?
        (not (compiler-load-stdlib-import? (& import-path)))
        (compiler-load-stdlib-import? (& primary)))]
    [exists? : bool
      (and
        (not bundled?)
        (match (io.try-file-exists? (& joined))
          [(OkIoBool exists)
            (when
              (and
                (not exists)
                (compiler-load-session-state-disk-observer-active? state))
              (compiler-load-session-state-disk-observer-note-absent!
                state
                (& joined)))
            exists]
          [(ErrIoBool _) (return (Err joined))]))]
    (if (and
      (not exists?)
      (or beside-bundled? (compiler-load-stdlib-import? (& import-path))))
      (match (compiler-load-resolve-stdlib-module-path-probing-with-state
        state
        (if beside-bundled?
          (string.copy (& primary))
          (compiler-load-normalize-path (& import-path)))
        stdlib-roots)
        [(Ok resolved)
          ;; Nothing supplies the module: keep the importer-relative
          ;; spelling for the read diagnostic.
          (Ok
            (if (or
              beside-bundled?
              (compiler-load-module-source-on-disk-with-state?
                state
                (& resolved))
              (compiler-load-embedded-stdlib-contains-path? (& resolved)))
              resolved
              primary))]
        [(Err unreadable) (Err unreadable)]
        [(ManifestError diag) (ManifestError diag)])
      (Ok primary))))

(define (compiler-load-resolve-import-result-with-roots-with-state
  [state : (&mut CompilerLoadSessionState)]
  [importer-path : (& str)]
  [import-path : String]
  [stdlib-roots : (& svec.Vec)]) : ResultPkgResolve
  (if (compiler-load-pkg-import? (string.copy import-path))
    (compiler-load-resolve-pkg-import-from-disk-with-state
      state
      importer-path
      import-path)
    (match (compiler-load-resolve-ordinary-file-path-with-state
      state
      importer-path
      (string.copy import-path)
      stdlib-roots)
      [(Ok resolved) (Ok resolved)]
      [(Err resolved) (Ok resolved)]
      [(ManifestError diag) (ManifestError diag)])))

(define (compiler-load-session-state-dotted-path-cache-clear-ready!
  [state : (& state CompilerLoadSessionState)]
  [index : i64]) : unit
  (unless
    (>= index compiler-load-dotted-path-cache-capacity)
    (owned_view.compiler-owned-cell-set!
      (compiler-load-session-data state).dotted-path-cache-ready
      index
      false)
    (owned_view.compiler-owned-cell-set!
      (compiler-load-session-data state).dotted-path-cache-values
      index
      "")
    (compiler-load-session-state-dotted-path-cache-clear-ready!
      state
      (+ index 1))))

(define (compiler-load-session-state-dotted-path-arena-ensure!
  [state : (& state CompilerLoadSessionState)]) : i64
  (if (=
    (array-ref
      (compiler-load-session-data state).dotted-path-cache-owner-arena
      0)
    0)
    (owned_view.compiler-owned-cell-set!
      (compiler-load-session-data state).dotted-path-cache-owner-arena
      0
      (compiler-load-cache-arena-make))
    unit)
  (array-ref (compiler-load-session-data state).dotted-path-cache-owner-arena 0))

(define (compiler-load-session-state-dotted-path-cache-reset!
  [state : (& CompilerLoadSessionState)]) : unit
  (compiler-load-session-state-dotted-path-cache-clear-ready! state 0)
  (let
    [owner : i64
      (array-ref
        (compiler-load-session-data state).dotted-path-cache-owner-arena
        0)]
    (owned_view.compiler-owned-cell-set!
      (compiler-load-session-data state).dotted-path-cache-owner-arena
      0
      0)
    (if (> owner 0)
      (compiler-load-cache-arena-destroy! owner)
      unit))
  (owned_view.compiler-owned-cell-set!
    (compiler-load-session-data state).dotted-path-cache-generation
    0
    (ci.intern-generation)))

(define (compiler-load-dotted-path-cache-reset!) : unit
  (compiler-load-session-state-dotted-path-cache-reset!
    (& compiler-load-active-session-state)))

(define (compiler-load-session-state-dotted-path-cache-ensure!
  [state : (& state CompilerLoadSessionState)]) : unit
  (if (=
    (array-ref
      (compiler-load-session-data state).dotted-path-cache-generation
      0)
    (ci.intern-generation))
    unit
    (compiler-load-session-state-dotted-path-cache-reset! state)))

(define (compiler-load-dotted-path-cache-bucket [module-id : i64]) : i64
  (bit-and module-id (- compiler-load-dotted-path-cache-capacity 1)))

(define (compiler-load-session-state-dotted-path-cache-lookup
  [state : (& state CompilerLoadSessionState)]
  [module-id : i64]) : CompilerLoadMaybeString
  (let
    [bucket : i64 (compiler-load-dotted-path-cache-bucket module-id)]
    (if (if (array-ref
      (compiler-load-session-data state).dotted-path-cache-ready
      bucket)
      (=
        (array-ref
          (compiler-load-session-data state).dotted-path-cache-keys
          bucket)
        module-id)
      false)
      (CompilerLoadSomeString
        (string.copy
          (array-ref
            (compiler-load-session-data state).dotted-path-cache-values
            bucket)))
      (CompilerLoadNoString))))

(define (compiler-load-session-state-dotted-path-cache-store!
  [state : (& state CompilerLoadSessionState)]
  [module-id : i64]
  [path : String]) : unit
  (let
    [bucket : i64 (compiler-load-dotted-path-cache-bucket module-id)]
    (owned_view.compiler-owned-cell-set!
      (compiler-load-session-data state).dotted-path-cache-ready
      bucket
      true)
    (owned_view.compiler-owned-cell-set!
      (compiler-load-session-data state).dotted-path-cache-keys
      bucket
      module-id)
    (owned_view.compiler-owned-cell-set!
      (compiler-load-session-data state).dotted-path-cache-values
      bucket
      path)))

(define (compiler-load-dotted-module-path-uncached [module-name : (& str)]) : String
  (let
    [n : i64 (string.string-length module-name)]
    [out : String ""]
    (for [i (iterator.range 0 n)]
      (if (string.char-eq (string.string-ref module-name i) '.')
        (set! out (str_cat.str-cat out "/" ""))
        (set! out (str_cat.str-cat out (string.substring module-name i 1) ""))))
    (str_cat.str-cat out ".tl" "")))

(define (compiler-load-session-state-dotted-module-path-id
  [state : (& state CompilerLoadSessionState)]
  [module-id : i64]
  [module-name : (& str)]) : String
  (compiler-load-session-state-dotted-path-cache-ensure! state)
  (match (compiler-load-session-state-dotted-path-cache-lookup state module-id)
    [(CompilerLoadSomeString path) path]
    [(CompilerLoadNoString)
      ;; Cache payloads own a generation independent of caller scratch.
      ;; Both hit and miss paths copy results into the caller's arena before
      ;; a later cache generation can retire this private storage.
      (let
        [retained : String
          (in-arena
            (unsafe
              (arena.from-raw-handle
                (compiler-load-session-state-dotted-path-arena-ensure! state)))
            (let
              [path : String
                (compiler-load-dotted-module-path-uncached module-name)]
              (compiler-load-session-state-dotted-path-cache-store!
                state
                module-id
                (string.copy path))
              path))]
        (string.copy retained))]))

(define (compiler-load-dotted-module-path-id-with-state
  [state : (& state CompilerLoadSessionState)]
  [module-id : i64]
  [module-name : (& str)]) : String
  (compiler-load-session-state-dotted-module-path-id
    state
    module-id
    module-name))

(define (compiler-load-dotted-module-path-id
  [module-id : i64]
  [module-name : (& str)]) : String
  (compiler-load-dotted-module-path-id-with-state
    (& compiler-load-active-session-state)
    module-id
    module-name))

(define (compiler-load-dotted-module-path [module-name : (& str)]) : String
  (compiler-load-dotted-module-path-uncached module-name))

(define (compiler-load-dotted-module-path-from-ast-with-state
  [state : (& state CompilerLoadSessionState)]
  [module-name : (& str)]
  [expected-module : ast.AstMaybeModuleName]) : String
  (match expected-module
    [(Some module-id)
      (compiler-load-dotted-module-path-id-with-state
        state
        module-id
        module-name)]
    [(No) (compiler-load-dotted-module-path-uncached module-name)]))

(define (compiler-load-dotted-module-first-len [module-name : (& str)]) : i64
  (let
    [n : i64 (string.string-length module-name)]
    [i : i64 0]
    [done : bool false]
    (while (and (not done) (< i n))
      (if (string.char-eq (string.string-ref module-name i) '.')
        (set! done true)
        (+= i 1)))
    i))

(define (compiler-load-dotted-module-first [module-name : (& str)]) : String
  (let
    [first-len : i64
      (compiler-load-dotted-module-first-len (& (string.copy module-name)))]
    (string.substring module-name 0 first-len)))

(define (compiler-load-dotted-module-rest
  [module-name : (& str)]
  [first-len : i64]) : String
  (let
    [n : i64 (string.string-length module-name)]
    [rest-start : i64 (+ first-len 1)]
    (if (>= rest-start n)
      ""
      (string.substring module-name rest-start (- n rest-start)))))

(define (compiler-load-dotted-module-last-dot
  [module-name : (& module-name str)]) : i64
  (let
    [index : i64 (- (string.string-length module-name) 1)]
    [found : i64 -1]
    (while (and (< found 0) (>= index 0))
      (if (string.char-eq (string.string-ref module-name index) '.')
        (set! found index)
        (-= index 1)))
    found))

(define (compiler-load-resolved-source-exists-for-tli?
  [state : (& state CompilerLoadSessionState)]
  [tli-addr : i64]
  [path : (& str)]) : bool
  (or
    (compiler-load-tli-addr-contains-path? tli-addr path)
    (compiler-load-module-source-on-disk-with-state? state path)
    (compiler-load-embedded-stdlib-contains-path? path)))

(define (compiler-load-import-module-id [module-name : (& module-name str)]) : i64
  (compiler-load-parse-context-name-id module-name))

(define (compiler-load-selected-item-id
  [expected-module : ast.AstMaybeModuleName]
  [fallback : (& str)]) : i64
  (match expected-module
    [(Some full-import-id) (ci.intern-dotted-final-id full-import-id)]
    [(No) (compiler-load-import-module-id fallback)]))

(define (compiler-load-resolved-import
  [resolved : String]
  [kind : ast.AstImportKind]
  [module-name : String]
  [alias : ast.AstMaybeImportAlias]) : ResultCompilerLoadResolvedImport
  (let
    [module-id : i64 (compiler-load-import-module-id module-name)]
    (Ok
      (CompilerLoadResolvedImport
        resolved
        kind
        module-name
        (Some module-id)
        alias))))

;; The dotted identity a source PATH has below ROOT when both compare as
;; CWD-joined normalized paths, or "" when PATH lies outside ROOT or a
;; directory or file name below ROOT holds a dot.
(define (compiler-load-source-identity-below-root-at
  [cwd : (& str)]
  [path : (& str)]
  [root : (& str)]) : String
  (let
    [canonical-path : String (compiler-load-canonical-path-at cwd path)]
    [canonical-root : String (compiler-load-canonical-path-at cwd root)]
    [prefix : String
      (if (compiler-load-cwd-directory? (& canonical-root))
        ""
        (compiler-load-root-prefix (& canonical-root)))]
    [prefix-len : i64 (string.string-length (& prefix))]
    [path-len : i64 (string.string-length (& canonical-path))]
    [relative : String
      (cond
        [(> prefix-len 0)
          (if (cfg
            windows
            (compiler-load-string-prefix-at?
              (& (source_overlay.compiler-source-path-fold (& canonical-path)))
              (& (source_overlay.compiler-source-path-fold (& prefix)))
              0)
            (compiler-load-string-prefix-at? (& canonical-path) (& prefix) 0))
            (string.substring
              (& canonical-path)
              prefix-len
              (- path-len prefix-len))
            "")]
        [(or
            (compiler-load-absolute-path? (& canonical-path))
            (fs.path-normalized-escapes? (& canonical-path)))
          ""]
        [else (string.copy (& canonical-path))])]
    (if (compiler-load-tl-path? (& relative))
      (let
        [stem : String
          (compiler-load-strip-tl-extension (string.copy (& relative)))]
        (if (>= (compiler-load-dotted-module-last-dot (& stem)) 0)
          ""
          (compiler-load-module-id-from-path-text (& relative))))
      "")))

;; The identity PATH has below the root of a dependency that the manifest at
;; MANIFEST-PATH names, qualified by its alias as a dependency import spells
;; it; a dependency's own dependencies (DEPTH levels deep) name theirs. ""
;; when no such root holds PATH as a dotted path.
(define (compiler-load-source-identity-below-dependency
  [state : (& state CompilerLoadSessionState)]
  [path : (& str)]
  [manifest-path : (& str)]
  [depth : i64]) : String
  (match (compiler-load-read-manifest-with-state state manifest-path)
    [(Err _) ""]
    [(Ok manifest)
      (let
        [manifest-dir : String (compiler-load-dirname manifest-path)]
        (for [index
          (iterator.range
            0
            (compiler-pkg-dep-list-count (& manifest.deps.ordered)))]
          (let
            [dep : CompilerPkgDep
              (compiler-pkg-dep-list-at (& manifest.deps.ordered) index)]
            [dep-root : String
              (compiler-load-normalize-path
                (compiler-load-dependency-root
                  manifest-dir
                  (string.copy dep.path)))]
            [nested : String
              (if (> depth 0)
                (compiler-load-source-identity-below-dependency
                  state
                  path
                  (& (compiler-load-join-root-path dep-root "typelisp.pkg"))
                  (- depth 1))
                "")]
            [below : String
              (compiler-load-source-identity-below-root-at
                (& (compiler-load-session-invocation-paths-ref state).cwd)
                path
                (& dep-root))]
            (cond
              [(> (string.string-length nested) 0) (return nested)]
              [(> (string.string-length below) 0)
                (return (str_cat.str-cat dep.alias "." below))]
              [else unit])))
        "")]))

;; The identity PATH has below a stdlib root when both compare as CWD-joined
;; normalized paths; "" when none holds it.
(define (compiler-load-source-identity-below-stdlib-root
  [state : (& state CompilerLoadSessionState)]
  [path : (& str)]
  [stdlib-roots : (& svec.Vec)]) : String
  (let
    [cwd (& (compiler-load-session-invocation-paths-ref state).cwd)]
    (for [i (iterator.range 0 (svec.len stdlib-roots))]
      (let
        [root : String (svec.get stdlib-roots i "")]
        (when
          (> (string.string-length (& root)) 0)
          (let
            [below : String
              (compiler-load-source-identity-below-root-at cwd path (& root))]
            (when (> (string.string-length (& below)) 0) (return below))))))
    ""))

;; The module identity of a moduleless source at normalized PATH: its dotted
;; path below SOURCE-ROOT, the directory of the load's entry, or below a stdlib
;; root; else the alias-qualified path below a dependency root; else its path
;; below the manifest directory, where package imports fall back. Spelled
;; imports never cross a dotted directory below a root, so these names are
;; the spellings that reach the file from its root. "" when no root names it.
(define (compiler-load-source-identity
  [state : (& state CompilerLoadSessionState)]
  [path : (& str)]
  [source-root : (& str)]
  [stdlib-roots : (& svec.Vec)]) : String
  (let
    [cwd (& (compiler-load-session-invocation-paths-ref state).cwd)]
    [below-root : String
      (compiler-load-source-identity-below-root-at cwd path source-root)]
    (when (> (string.string-length (& below-root)) 0) (return below-root))
    (let
      [below-stdlib-root : String
        (compiler-load-source-identity-below-stdlib-root
          state
          path
          stdlib-roots)]
      (when
        (> (string.string-length (& below-stdlib-root)) 0)
        (return below-stdlib-root)))
    (match (compiler-load-discover-manifest-with-state
      state
      (& (compiler-load-join-root-path source-root "typelisp.pkg")))
      [(CompilerLoadNoPath) ""]
      [(CompilerLoadSomePath manifest-path)
        (let
          [below-dependency : String
            (compiler-load-source-identity-below-dependency
              state
              path
              (& manifest-path)
              8)]
          (if (> (string.string-length (& below-dependency)) 0)
            below-dependency
            (compiler-load-source-identity-below-root-at
              cwd
              path
              (& (compiler-load-dirname (& manifest-path))))))])))

;; A dotted import resolves beside its importer before the load root, so its
;; spelling alone does not name the file: `helper` from `src/nested/user.tl`
;; and from `src/main.tl` are different sources (#11301). A module found
;; beside a nested importer takes its source identity
;; (`compiler-load-source-identity`, here `nested.helper`), whatever module
;; the importer declares; root files keep the spelling, which is that
;; identity. A declared module still overrides this loader identity. An
;; import no root names fails rather than share a spelling.
(define (compiler-load-resolved-import-beside-importer-with-state
  [result : ResultCompilerLoadResolvedImport]
  [state : (& state CompilerLoadSessionState)]
  [importer-path : (& str)]
  [source-root : (& str)]
  [stdlib-roots : (& svec.Vec)]) : ResultCompilerLoadResolvedImport
  (match result
    [(Ok import)
      (compiler-load-name-import-beside-importer
        state
        import
        importer-path
        (& (compiler-load-normalize-path source-root))
        stdlib-roots)]
    [(Err message) (Err message)]
    [(ManifestError diag) (ManifestError diag)]))

(define (compiler-load-resolved-import-beside-importer
  [result : ResultCompilerLoadResolvedImport]
  [importer-path : (& str)]
  [source-root : (& str)]
  [stdlib-roots : (& svec.Vec)]) : ResultCompilerLoadResolvedImport
  (compiler-load-resolved-import-beside-importer-with-state
    result
    (& compiler-load-active-session-state)
    importer-path
    source-root
    stdlib-roots))

(define (compiler-load-name-import-beside-importer
  [state : (& state CompilerLoadSessionState)]
  [import : CompilerLoadResolvedImport]
  [importer-path : (& str)]
  [root : (& str)]
  [stdlib-roots : (& svec.Vec)]) : ResultCompilerLoadResolvedImport
  (if (or
    (compiler-load-string-prefix-at? (& import.module-name) "stdlib." 0)
    (match import.kind
      [(or (Module) (ModuleAll) (ModuleItem _)) false]
      [_ true]))
    (Ok import)
    (let
      [importer-dir : String (compiler-load-dirname importer-path)]
      (if (string.eq
        (compiler-load-root-prefix
          (& (compiler-load-normalize-path (& importer-dir))))
        (compiler-load-root-prefix root))
        (Ok import)
        (let
          [module-path : String
            (compiler-load-dotted-module-path-uncached (& import.module-name))]
          (if (not
            (and
              (string.eq
                import.resolved
                (compiler-load-normalize-path
                  (compiler-load-join-root-path
                    importer-dir
                    (string.copy module-path))))
              (not
                (string.eq
                  import.resolved
                  (compiler-load-normalize-path
                    (compiler-load-join-root-path root module-path))))))
            (Ok import)
            (let
              [module-name : String
                (compiler-load-source-identity
                  state
                  (& import.resolved)
                  root
                  stdlib-roots)]
              (cond
                [(= (string.string-length module-name) 0)
                  (Err
                    (str_cat.str-cat
                      "compiler-load: import "
                      import.module-name
                      " resolves beside its importer to "
                      import.resolved
                      ", which no source or dependency root names as a dotted path"))]
                [(string.eq module-name import.module-name) (Ok import)]
                [else
                  (Ok
                    (CompilerLoadResolvedImport
                      import.resolved
                      import.kind
                      (string.copy module-name)
                      (Some (compiler-load-import-module-id (& module-name)))
                      import.alias))]))))))))

(define (compiler-load-invalid-selected-import-message
  [import-path : (& str)]
  [module-name : String]) : String
  (str_cat.str-cat
    "compiler-load: import '"
    import-path
    (str_cat.str-cat
      "' leaves more than one segment after loadable module '"
      module-name
      "'; only one selected item is supported")))

;; A selected item is called by its bare local name, which the parser claims
;; when it is a built-in form's (#11718).
(define (compiler-load-form-name-import-message
  [import-path : (& str)]
  [name : i64])
  (:cold) : String
  (str_cat.str-cat
    "compiler-load: import '"
    import-path
    (str_cat.str-cat
      "' cannot bind built-in form `"
      (ci.intern-str name)
      "`; import the module and use the qualified name")))

(define (compiler-load-cwd-directory? [dir : (& str)]) : bool
  (let
    [normalized : String (compiler-load-normalize-path dir)]
    (or (= (string.string-length (& normalized)) 0) (string.eq normalized "."))))

;; Synthetic provenance tags (`<embedded-stdlib>:...`, `<tli-stdlib>:...`,
;; `<generated>`, `tli:...`, empty) never name physical disk files. On Windows,
;; probing `<` / `>` / `:` names via `io.try-file-exists?` returns
;; `ERROR_INVALID_NAME` (`ErrIoBool`) rather than expected absence, which would
;; otherwise make `compiler-load-source-absent?` return `false`.
(define (compiler-load-synthetic-provenance-path? [path : (& str)]) : bool
  (or
    (= (string.string-length path) 0)
    (compiler-load-string-prefix-at? path "<" 0)
    (compiler-load-string-prefix-at? path "tli:" 0)))

;; Whether the loader reads PATH from disk. A bundled file's path never names
;; one, whatever the cwd holds (#10843), nor does another synthetic tag.
(define (compiler-load-module-source-on-disk-with-state?
  [state : (& CompilerLoadSessionState)]
  [path : (& str)]) : bool
  (not
    (or
      (compiler-load-synthetic-provenance-path? path)
      (compiler-load-source-absent-with-state? state path))))

(define (compiler-load-module-source-on-disk? [path : (& str)]) : bool
  (compiler-load-module-source-on-disk-with-state?
    (& compiler-load-active-session-state)
    path))

(define (compiler-load-resolved-source-conflict-diagnostic
  [path : (& path str)]
  [other : (& str)]) : (Box cdiag.CompilerDiagnostic)
  (box
    (cdiag.compiler-diagnostic-load
      SourceRead
      (cdiag.compiler-diagnostic-at-start
        (string.copy path)
        (str_cat.str-cat
          "compiler-load: "
          (string.copy path)
          " names two files: the one of that path, and the stdlib module from "
          (string.copy other)
          "; name the file by its full path to use it as an ordinary program, or its directory with --stdlib-root to use it as the stdlib module")))))

;; A named root must not supply another file as the stdlib module that the entry
;; PATH, spelled `stdlib/x.tl`, is to its importers (#12744). A prelude's path is
;; logical and names no entry. A package's sources are not checked: `test` loads
;; each of them so, and nobody spelled those.
(define (compiler-load-check-entry-stdlib-source
  [state : (& CompilerLoadSessionState)]
  [path : (& str)]
  [stdlib-roots : (& svec.Vec)]) : ResultCompilerLoadAliasCheck
  (when
    (and
      (compiler-load-stdlib-import? path)
      (not (compiler-load-implicit-prelude-module-path? path)))
    (match (compiler-load-resolve-stdlib-root-with-state
      state
      (& (compiler-load-stdlib-suffix path))
      stdlib-roots)
      [(RootFound other)
        (when
          (= (link.same-disk-file path (& other)) 0)
          (return
            (Err
              (compiler-load-resolved-source-conflict-diagnostic path (& other)))))]
      [_ unit]))
  (Ok))

;; Resolve the stdlib module MODULE-PATH (`stdlib/<suffix>`). One order serves
;; every importer of a load: the configured and environment roots, then the
;; embedded stdlib. A `stdlib/` directory of the cwd or the program is none of
;; them (#12744).
(define (compiler-load-resolve-stdlib-module-path-with-state
  [state : (&mut CompilerLoadSessionState)]
  [module-path : String]
  [stdlib-roots : (& svec.Vec)]) : ResultPkgResolve
  (match (compiler-load-resolve-stdlib-module-path-probing-with-state
    state
    module-path
    stdlib-roots)
    [(Ok resolved) (Ok resolved)]
    [(Err unreadable)
      (ManifestError (compiler-load-source-read-diagnostic (& unreadable)))]
    [(ManifestError diag) (ManifestError diag)]))

;; As above, but a candidate the host cannot probe comes back as `Err` with its
;; path, for a caller that reports it in its own words.
(define (compiler-load-resolve-stdlib-module-path-probing-with-state
  [state : (&mut CompilerLoadSessionState)]
  [module-path : String]
  [stdlib-roots : (& svec.Vec)]) : ResultPkgResolve
  (compiler-load-session-state-note-configured-stdlib-roots! state stdlib-roots)
  (let
    [suffix : String (compiler-load-stdlib-suffix (string.copy module-path))]
    (match (compiler-load-resolve-stdlib-root-with-state
      state
      (& (string.copy suffix))
      stdlib-roots)
      [(RootFound root-path)
        (compiler-load-session-state-note-embedded-equivalent-if-matching!
          state
          suffix
          (& root-path))
        (Ok root-path)]
      [(RootProbeFailed root-path) (Err root-path)]
      [(RootAbsent)
        ;; A module the embedded stdlib lacks fails to read: the spelling is also
        ;; a path below the cwd, which never supplies one.
        (Ok (compiler-load-embedded-stdlib-provenance-path (& module-path)))])))

;; Probe a resolver candidate without aborting: a failed host probe (such as
;; an overlong path or a permission error) is neither a hit nor an absence.
(define (compiler-load-probe-candidate
  [state : (& CompilerLoadSessionState)]
  [path : String]) : CompilerLoadRootPath
  (match (io.try-file-exists? (& path))
    [(OkIoBool false)
      (when
        (compiler-load-session-state-disk-observer-active? state)
        (compiler-load-session-state-disk-observer-note-absent! state (& path)))
      (RootAbsent)]
    [(OkIoBool true) (RootFound path)]
    [(ErrIoBool _) (RootProbeFailed path)]))

;; Settle a local candidate probe, or resolve MODULE-PATH under the stdlib
;; roots with FALLBACK when the candidate is absent.
(define (compiler-load-resolve-candidate-or-root-with-state
  [state : (& state CompilerLoadSessionState)]
  [candidate : CompilerLoadRootPath]
  [module-path : (& str)]
  [stdlib-roots : (& svec.Vec)]
  [fallback : String]) : ResultPkgResolve
  (match candidate
    [(RootFound path) (Ok path)]
    [(RootProbeFailed path)
      (ManifestError (compiler-load-source-read-diagnostic (& path)))]
    [(RootAbsent)
      (compiler-load-resolve-root-module-path-with-state
        state
        module-path
        stdlib-roots
        fallback)]))

(define (compiler-load-resolve-root-module-path-with-state
  [state : (& state CompilerLoadSessionState)]
  [module-path : (& str)]
  [stdlib-roots : (& svec.Vec)]
  [fallback : String]) : ResultPkgResolve
  (match (compiler-load-resolve-stdlib-root-raw-with-state
    state
    module-path
    stdlib-roots)
    [(RootFound root-path) (Ok root-path)]
    [(RootProbeFailed root-path)
      (ManifestError (compiler-load-source-read-diagnostic (& root-path)))]
    [(RootAbsent) (Ok fallback)]))

(define (compiler-load-nested-import-root? [root : (& root str)]) : bool
  (or
    (compiler-load-string-contains? root "/")
    (compiler-load-string-contains? root "\\")))

(define (compiler-load-resolve-module-path-with-roots-with-state
  [state : (&mut CompilerLoadSessionState)]
  [importer-path : (& str)]
  [import-root : (& str)]
  [module-path : String]
  [stdlib-roots : (& svec.Vec)]) : ResultPkgResolve
  (if (compiler-load-stdlib-import? module-path)
    (compiler-load-resolve-stdlib-module-path-with-state
      state
      module-path
      stdlib-roots)
    (let
      [root-primary : String
        (compiler-load-normalize-path
          (compiler-load-join-root-path import-root (string.copy module-path)))]
      (if (compiler-load-nested-import-root? import-root)
        (match (compiler-load-probe-candidate state (string.copy root-primary))
          [(RootAbsent)
            (let
              [importer-dir : String (compiler-load-dirname importer-path)]
              [importer-primary : String
                (compiler-load-normalize-path
                  (compiler-load-join-root-path
                    importer-dir
                    (string.copy module-path)))]
              (compiler-load-resolve-candidate-or-root-with-state
                state
                (if (and
                  (not (string.eq importer-dir import-root))
                  (compiler-load-nested-import-root? importer-dir))
                  (compiler-load-probe-candidate state importer-primary)
                  (RootAbsent))
                (& module-path)
                stdlib-roots
                root-primary))]
          [(RootFound path) (Ok path)]
          [(RootProbeFailed path)
            (ManifestError (compiler-load-source-read-diagnostic (& path)))])
        (compiler-load-resolve-root-module-path-with-state
          state
          (& module-path)
          stdlib-roots
          root-primary)))))

(define (compiler-load-resolve-module-import-with-roots
  [importer-path : (& str)]
  [import-root : String]
  [module-name : (& str)]
  [stdlib-roots : (& svec.Vec)]) : ResultPkgResolve
  (compiler-load-resolve-module-path-with-roots-with-state
    (&mut compiler-load-active-session-state)
    importer-path
    import-root
    (compiler-load-dotted-module-path-uncached module-name)
    stdlib-roots))

(define (compiler-load-resolve-dotted-import-spec-with-roots-with-state
  [state : (&mut CompilerLoadSessionState)]
  [importer-path : (& str)]
  [import-root : (& str)]
  [import-path : (& str)]
  [expected-module : ast.AstMaybeModuleName]
  [stdlib-roots : (& svec.Vec)]) : ResultPkgResolve
  (let
    [module-path : String
      (compiler-load-dotted-module-path-from-ast-with-state
        state
        (& (string.copy import-path))
        expected-module)]
    [first-len : i64
      (compiler-load-dotted-module-first-len (& (string.copy import-path)))]
    [first : String (string.substring (string.copy import-path) 0 first-len)]
    [rest : String
      (compiler-load-dotted-module-rest (& (string.copy import-path)) first-len)]
    (if (or
      (compiler-load-stdlib-import? (string.copy module-path))
      (= (string.string-length rest) 0))
      ;; stdlib or a bare single-segment (local) import: local/roots resolution.
      (compiler-load-resolve-module-path-with-roots-with-state
        state
        importer-path
        import-root
        module-path
        stdlib-roots)
      ;; A nested dotted import whose first segment may be a package alias:
      ;; consult the nearest manifest's deps before local/roots resolution so
      ;; dependency sources can import their own dependencies (#2453).
      (match (compiler-load-discover-manifest-with-state
        state
        (& (string.copy importer-path)))
        [(CompilerLoadNoPath)
          (compiler-load-resolve-module-path-with-roots-with-state
            state
            importer-path
            import-root
            module-path
            stdlib-roots)]
        [(CompilerLoadSomePath manifest-path)
          (match (compiler-load-read-manifest-with-state
            state
            (& manifest-path))
            [(Err diag) (ManifestError diag)]
            [(Ok manifest)
              (match (compiler-load-pkg-dep-lookup (& manifest.deps) first)
                [(CompilerLoadNoPath)
                  (compiler-load-resolve-module-path-with-roots-with-state
                    state
                    importer-path
                    import-root
                    module-path
                    stdlib-roots)]
                [(CompilerLoadSomePath dep-path)
                  (if (compiler-load-git-dependency-path?
                    (& (string.copy dep-path)))
                    (Err
                      (str_cat.str-cat
                        "compiler-load: GitHub dependency '"
                        first
                        "' requires fetch support: "
                        import-path))
                    (Ok
                      (compiler-load-normalize-path
                        (compiler-load-join-root-path
                          (compiler-load-dependency-root
                            (compiler-load-dirname manifest-path)
                            dep-path)
                          (compiler-load-dotted-module-path-uncached (& rest))))))])])]))))

;; A package-local module: the importer's directory first (when nested), then
;; the manifest directory, then the stdlib roots.
(define (compiler-load-resolve-package-local-module-path-with-state
  [state : (& state CompilerLoadSessionState)]
  [importer-dir : (& str)]
  [primary : String]
  [fallback : String]
  [module-path : (& str)]
  [stdlib-roots : (& svec.Vec)]) : ResultPkgResolve
  (compiler-load-resolve-candidate-or-root-with-state
    state
    (match (if (compiler-load-nested-import-root? importer-dir)
      (compiler-load-probe-candidate state primary)
      (RootAbsent))
      [(RootAbsent)
        (compiler-load-probe-candidate state (string.copy fallback))]
      [(RootFound path) (RootFound path)]
      [(RootProbeFailed path) (RootProbeFailed path)])
    module-path
    stdlib-roots
    fallback))

(define (compiler-load-resolve-package-local-module-path
  [importer-dir : (& str)]
  [primary : String]
  [fallback : String]
  [module-path : (& str)]
  [stdlib-roots : (& svec.Vec)]) : ResultPkgResolve
  (compiler-load-resolve-package-local-module-path-with-state
    (& compiler-load-active-session-state)
    importer-dir
    primary
    fallback
    module-path
    stdlib-roots))

(define (compiler-load-transitive-dep-alias?
  [st : (& CompilerLoadSessionState)]
  [want : (& str)]) : bool
  (let
    [ms (& (compiler-load-session-data st).manifests)]
    (for [i (iterator.range 1 (array-length ms))]
      (match (& (array-ref ms i).value)
        [(Admitted m)
          (when
            (and
              (not
                (string.eq (& (array-ref ms i).path) (& (array-ref ms 0).path)))
              (or
                (string.eq (& m.name) want)
                (compiler-pkg-deps-alias-seen? (& m.deps) want)))
            (return true))]
        [_ unit]))
    false))

(define (compiler-load-resolve-package-module-import-with-state
  [state : (&mut CompilerLoadSessionState)]
  [module-name : (& str)]
  [expected-module : ast.AstMaybeModuleName]
  [importer-path : (& str)]
  [manifest-dir : (& str)]
  [deps : (& CompilerPkgDeps)]
  [stdlib-roots : (& svec.Vec)]) : ResultPkgResolve
  (let
    [first-len : i64
      (compiler-load-dotted-module-first-len (& (string.copy module-name)))]
    [first : String (string.substring module-name 0 first-len)]
    [module-path : String
      (compiler-load-dotted-module-path-from-ast-with-state
        state
        (& (string.copy module-name))
        expected-module)]
    (if (compiler-load-stdlib-import? (string.copy module-path))
      (compiler-load-resolve-stdlib-module-path-with-state
        state
        module-path
        stdlib-roots)
      (let
        [rest : String
          (compiler-load-dotted-module-rest
            (& (string.copy module-name))
            first-len)]
        [importer-dir : String (compiler-load-dirname importer-path)]
        [primary : String
          (compiler-load-normalize-path
            (compiler-load-join-root-path
              importer-dir
              (string.copy module-path)))]
        [fallback : String
          (compiler-load-normalize-path
            (compiler-load-join-root-path
              manifest-dir
              (string.copy module-path)))]
        (if (= (string.string-length rest) 0)
          ;; A bare single-segment import names a local module first; the
          ;; package alias only disambiguates nested paths.
          (compiler-load-resolve-package-local-module-path-with-state
            state
            (& importer-dir)
            primary
            fallback
            (& module-path)
            stdlib-roots)
          (match (compiler-load-pkg-dep-lookup deps first)
            [(CompilerLoadNoPath)
              (let
                [local
                  (compiler-load-resolve-package-local-module-path-with-state
                    state
                    (& importer-dir)
                    primary
                    fallback
                    (& module-path)
                    stdlib-roots)]
                (match (& local)
                  [(Ok cand)
                    (if (and
                      (not
                        (compiler-load-module-source-on-disk-with-state?
                          state
                          cand))
                      (compiler-load-transitive-dep-alias? state (& first)))
                      (Err
                        (str_cat.str-cat
                          "compiler-load: transitive dependency `"
                          (string.copy (& first))
                          "` is not declared in this package's manifest; add `"
                          first
                          "` to `dependencies` in typelisp.pkg to import `"
                          (string.copy module-name)
                          "` directly"))
                      local)]
                  [_ local]))]
            [(CompilerLoadSomePath dep-path)
              (if (compiler-load-git-dependency-path?
                (& (string.copy dep-path)))
                (Err
                  (str_cat.str-cat
                    "compiler-load: GitHub dependency '"
                    first
                    "' requires fetch support: "
                    module-name))
                (Ok
                  (compiler-load-normalize-path
                    (compiler-load-join-root-path
                      (compiler-load-dependency-root manifest-dir dep-path)
                      (compiler-load-dotted-module-path-uncached (& rest))))))]))))))

(defenum CompilerLoadImportResolverMode
  (:lifetimes root deps)
  (Ordinary (& root str))
  (Package (& root str) (& deps CompilerPkgDeps)))

(defstruct CompilerLoadImportResolver
  (:lifetimes path roots root deps)
  (importer-path (& path str))
  (stdlib-roots (& roots svec.Vec))
  (mode (CompilerLoadImportResolverMode root deps))
  (tli-catalog-addr i64))

;; Resolve exactly one candidate module while keeping ordinary-root and
;; package/dependency path policy in explicit typed arms. Import grammar and
;; dotted selected-item fallback are shared below this boundary.
(define (compiler-load-resolve-import-candidate-with-state
  [state : (&mut CompilerLoadSessionState)]
  [resolver : (& (CompilerLoadImportResolver path roots root deps))]
  [module-name : (& str)]
  [expected-module : ast.AstMaybeModuleName]) : ResultPkgResolve
  (if (and
    (or
      (compiler-load-string-prefix-at? module-name "stdlib." 0)
      (match (& resolver.mode)
        [(Ordinary _) true]
        [(Package _ _) false]))
    (compiler-load-tli-addr-has-module? resolver.tli-catalog-addr module-name))
    (Ok
      (compiler-load-tli-addr-module-path resolver.tli-catalog-addr module-name))
    (match (& resolver.mode)
      [(Ordinary import-root)
        (compiler-load-resolve-dotted-import-spec-with-roots-with-state
          state
          resolver.importer-path
          import-root
          module-name
          expected-module
          resolver.stdlib-roots)]
      [(Package manifest-dir deps)
        (compiler-load-resolve-package-module-import-with-state
          state
          module-name
          expected-module
          resolver.importer-path
          manifest-dir
          deps
          resolver.stdlib-roots)])))

(define (compiler-load-search-import-prefix-with-state
  [state : (&mut CompilerLoadSessionState)]
  [resolver : (& (CompilerLoadImportResolver path roots root deps))]
  [original-import-path : (& str)]
  [candidate : String]
  [selected-item : i64]
  [remaining-segments : i64]
  [alias : ast.AstMaybeImportAlias]) : ResultCompilerLoadResolvedImport
  (let
    [candidate-id : i64 (compiler-load-import-module-id candidate)]
    (match (compiler-load-resolve-import-candidate-with-state
      state
      resolver
      (& candidate)
      (Some candidate-id))
      [(Ok resolved)
        (if (compiler-load-resolved-source-exists-for-tli?
          state
          resolver.tli-catalog-addr
          (& resolved))
          (if (= remaining-segments 1)
            (let
              [form : i64
                (parser.compiler-parse-form-name-id
                  (match alias
                    [(Some name) name]
                    [(No) selected-item]))]
              (if (< form 0)
                (compiler-load-resolved-import
                  resolved
                  (ModuleItem selected-item)
                  candidate
                  alias)
                (Err
                  (compiler-load-form-name-import-message
                    original-import-path
                    form))))
            (Err
              (compiler-load-invalid-selected-import-message
                original-import-path
                candidate)))
          (let
            [dot : i64 (compiler-load-dotted-module-last-dot candidate)]
            (if (< dot 0)
              (Err "")
              (compiler-load-search-import-prefix-with-state
                state
                resolver
                original-import-path
                (string.substring candidate 0 dot)
                selected-item
                (+ remaining-segments 1)
                alias))))]
      [(ManifestError diag) (ManifestError diag)]
      [(Err _)
        (let
          [dot : i64 (compiler-load-dotted-module-last-dot candidate)]
          (if (< dot 0)
            (Err "")
            (compiler-load-search-import-prefix-with-state
              state
              resolver
              original-import-path
              (string.substring candidate 0 dot)
              selected-item
              (+ remaining-segments 1)
              alias)))])))

(define (compiler-load-resolve-import-spec-classified-with-state
  [state : (&mut CompilerLoadSessionState)]
  [resolver : (& (CompilerLoadImportResolver path roots root deps))]
  [kind : ast.AstImportKind]
  [import-path : String]
  [expected-module : ast.AstMaybeModuleName]
  [alias : ast.AstMaybeImportAlias]) : ResultCompilerLoadResolvedImport
  (match kind
    [(ModuleAll)
      (let
        [resolved
          (match (compiler-load-resolve-import-candidate-with-state
            state
            resolver
            (& import-path)
            expected-module)
            [(Ok resolved) resolved]
            [(Err message) (return (Err message))]
            [(ManifestError diag) (return (ManifestError diag))])]
        (compiler-load-resolved-import resolved ModuleAll import-path alias))]
    [(ModuleItem _)
      (let
        [resolved
          (match (compiler-load-resolve-import-candidate-with-state
            state
            resolver
            (& import-path)
            expected-module)
            [(Ok resolved) resolved]
            [(Err message) (return (Err message))]
            [(ManifestError diag) (return (ManifestError diag))])]
        (compiler-load-resolved-import resolved kind import-path alias))]
    [(Module)
      (let
        [original : ResultPkgResolve
          (compiler-load-resolve-import-candidate-with-state
            state
            resolver
            (& import-path)
            expected-module)]
        (match original
          [(Ok resolved)
            (if (compiler-load-resolved-source-exists-for-tli?
              state
              resolver.tli-catalog-addr
              (& resolved))
              (compiler-load-resolved-import resolved Module import-path alias)
              (let
                [dot : i64 (compiler-load-dotted-module-last-dot import-path)]
                (if (< dot 0)
                  (compiler-load-resolved-import
                    resolved
                    Module
                    import-path
                    alias)
                  (let
                    [item-text : String
                      (string.substring
                        import-path
                        (+ dot 1)
                        (- (string.string-length import-path) (+ dot 1)))]
                    (match (compiler-load-search-import-prefix-with-state
                      state
                      resolver
                      (& import-path)
                      (string.substring import-path 0 dot)
                      (compiler-load-selected-item-id
                        expected-module
                        (& item-text))
                      1
                      alias)
                      [(Ok selected) (Ok selected)]
                      [(ManifestError diag) (ManifestError diag)]
                      [(Err message)
                        (if (= (string.string-length message) 0)
                          (compiler-load-resolved-import
                            resolved
                            Module
                            import-path
                            alias)
                          (Err message))])))))]
          [(ManifestError diag) (ManifestError diag)]
          [(Err original-message)
            (let
              [dot : i64 (compiler-load-dotted-module-last-dot import-path)]
              (if (< dot 0)
                (Err original-message)
                (let
                  [item-text : String
                    (string.substring
                      import-path
                      (+ dot 1)
                      (- (string.string-length import-path) (+ dot 1)))]
                  (match (compiler-load-search-import-prefix-with-state
                    state
                    resolver
                    (& import-path)
                    (string.substring import-path 0 dot)
                    (compiler-load-selected-item-id
                      expected-module
                      (& item-text))
                    1
                    alias)
                    [(Ok selected) (Ok selected)]
                    [(ManifestError diag) (ManifestError diag)]
                    [(Err message)
                      (if (= (string.string-length message) 0)
                        (Err original-message)
                        (Err message))]))))]))]
    [(or (Macro _) (MacroDecls _))
      (Err
        "compiler-load: module macro imports must be expanded before import resolution")]))

;; Semantic consumers that already know whether an import selects a module or
;; item still need the raw ordinary-root candidate. Keep that API on the same
;; typed resolver boundary without duplicating dotted fallback classification.
(define (compiler-load-resolve-import-spec-with-roots
  [importer-path : (& str)]
  [import-root : (& str)]
  [kind : (& ast.AstImportKind)]
  [import-path : (& str)]
  [expected-module : ast.AstMaybeModuleName]
  [stdlib-roots : (& svec.Vec)]) : ResultPkgResolve
  (if (compiler-load-macro-import-kind? kind)
    (Err
      "compiler-load: module macro imports must be expanded before import resolution")
    (compiler-load-resolve-import-candidate-with-state
      (&mut compiler-load-active-session-state)
      (&
        (CompilerLoadImportResolver
          importer-path
          stdlib-roots
          (Ordinary import-root)
          (array-ref
            (compiler-load-session-data compiler-load-active-session-state).tli-catalog-ptr
            0)))
      import-path
      expected-module)))

(define (compiler-load-resolve-package-import-spec
  [importer-path : (& str)]
  [kind : (& ast.AstImportKind)]
  [import-path : String]
  [expected-module : ast.AstMaybeModuleName]
  [stdlib-roots : (& svec.Vec)]
  [manifest-dir : (& str)]
  [deps : (& CompilerPkgDeps)]) : ResultPkgResolve
  (if (compiler-load-macro-import-kind? kind)
    (Err
      "compiler-load: module macro imports must be expanded before import resolution")
    (compiler-load-resolve-import-candidate-with-state
      (&mut compiler-load-active-session-state)
      (&
        (CompilerLoadImportResolver
          importer-path
          stdlib-roots
          (Package manifest-dir deps)
          (array-ref
            (compiler-load-session-data compiler-load-active-session-state).tli-catalog-ptr
            0)))
      (& import-path)
      expected-module)))

(define (compiler-load-resolve-import-spec-with-tli-and-roots-classified-with-state
  [state : (&mut CompilerLoadSessionState)]
  [tli-addr : i64]
  [importer-path : (& str)]
  [import-root : (& str)]
  [kind : ast.AstImportKind]
  [import-path : String]
  [expected-module : ast.AstMaybeModuleName]
  [alias : ast.AstMaybeImportAlias]
  [stdlib-roots : (& svec.Vec)]) : ResultCompilerLoadResolvedImport
  (compiler-load-resolve-import-spec-classified-with-state
    state
    (&
      (CompilerLoadImportResolver
        importer-path
        stdlib-roots
        (Ordinary import-root)
        tli-addr))
    kind
    import-path
    expected-module
    alias))

(define (compiler-load-resolve-import-spec-with-roots-classified
  [importer-path : (& str)]
  [import-root : (& str)]
  [kind : ast.AstImportKind]
  [import-path : String]
  [expected-module : ast.AstMaybeModuleName]
  [alias : ast.AstMaybeImportAlias]
  [stdlib-roots : (& svec.Vec)]) : ResultCompilerLoadResolvedImport
  (compiler-load-resolve-import-spec-with-tli-and-roots-classified-with-state
    (&mut compiler-load-active-session-state)
    (array-ref
      (compiler-load-session-data compiler-load-active-session-state).tli-catalog-ptr
      0)
    importer-path
    import-root
    kind
    import-path
    expected-module
    alias
    stdlib-roots))

(define (compiler-load-package-import-externs?
  [kind : (& ast.AstImportKind)]
  [import-path : (& str)]
  [expected-module : ast.AstMaybeModuleName]
  [deps : (& CompilerPkgDeps)]) : bool
  (match kind
    [(Module)
      (let
        [module-path : String
          (compiler-load-dotted-module-path-from-ast-with-state
            (& compiler-load-active-session-state)
            (& (string.copy import-path))
            expected-module)]
        [first : String
          (compiler-load-dotted-module-first (& (string.copy import-path)))]
        [rest : String
          (compiler-load-dotted-module-rest
            (& (string.copy import-path))
            (compiler-load-dotted-module-first-len import-path))]
        ;; A bare single-segment import names a local module first; only a
        ;; nested path under a dependency alias is package-extern.
        (if (or
          (compiler-load-stdlib-import? module-path)
          (= (string.string-length rest) 0))
          false
          (match (compiler-load-pkg-dep-lookup deps first)
            [(CompilerLoadSomePath _) true]
            [(CompilerLoadNoPath) false])))]
    [(or (ModuleAll) (ModuleItem _))
      (compiler-load-package-import-externs?
        (& (ast.AstImportKind.Module))
        import-path
        expected-module
        deps)]
    [(or (Macro _) (MacroDecls _)) false]))

(define (compiler-load-package-source-expected-module
  [kind : (& ast.AstImportKind)]
  [expected-module : ast.AstMaybeModuleName]
  [package-externs : bool]) : ast.AstMaybeModuleName
  (if package-externs
    (match kind
      ;; A dependency alias selects a package root and source path; it is not
      ;; the dependency source's public module identity. Let an explicit module
      ;; declaration win, while a moduleless source keeps the dotted fallback.
      [(or (Module) (ModuleAll) (ModuleItem _)) No]
      [_ expected-module])
    expected-module))

(define (compiler-load-macro-import-kind? [kind : (& ast.AstImportKind)]) : bool
  (match kind
    [(or (Macro _) (MacroDecls _)) true]
    [_ false]))

(defenum CompilerLoadIncludeKind
  (RuntimeString)
  (ComptimeString)
  (LzssString)
  (Binary))

(define (compiler-load-include-kind [decl : (& ast.AstDecl)]) : CompilerLoadIncludeKind
  (match decl
    [(IncludeStr _ _) RuntimeString]
    [(IncludeStrComptime _ _) ComptimeString]
    [(IncludeStrLzss _ _) LzssString]
    [(IncludeBin _ _) Binary]
    [_ (io.panic "compiler-load: expected include declaration")]))

(define (compiler-load-include-str-def-with-pools
  [pools : ast.AstNodePoolContext]
  [name : i64]
  [contents : String]) : ast.AstDecl
  (ast.ast-decl-def-id
    name
    (Some (String))
    (ast.ast-node-pool-context-expr-push
      pools
      (Literal (ast.ast-lit-generated-string contents)))))

;; Comptime includes retain their macro declaration and transformer-only bytes.
(define (compiler-load-include-str-comptime-def-with-pools
  [pools : ast.AstNodePoolContext]
  [name : i64]
  [contents : String]) : ast.AstDecl
  (let
    [args : ast.AstExprList (ast.ast-expr-list-with-capacity 1)]
    [literal : i64
      (ast.ast-node-pool-context-expr-push
        pools
        (Literal (ast.ast-lit-generated-string contents)))]
    (ast.ast-expr-list-push (&mut args) literal)
    (ast.ast-decl-def-macro-id
      name
      (ast.ast-macro-param-list-new)
      (String)
      (ast.ast-node-pool-context-expr-push
        pools
        (Call
          (ast.ast-node-pool-context-expr-push
            pools
            (Var (cbi.compiler-builtin-ctfe "expr-string")))
          args)))))

(define (compiler-load-include-bin-def-with-pools
  [pools : ast.AstNodePoolContext]
  [name : i64]
  [contents : ast.AstBinaryData]) : ast.AstDecl
  (ast.ast-decl-def-id
    name
    (Some (ast.ast-ty-dyn-array-with-pools pools (& (U8))))
    (ast.ast-node-pool-context-expr-push pools (BinaryData (box contents)))))

(define (compiler-load-include-def-with-pools
  [kind : CompilerLoadIncludeKind]
  [pools : ast.AstNodePoolContext]
  [name : i64]
  [contents : String]
  [importer-path : (& str)]
  [include-path : (& str)]
  [resolved : (& str)]
  [history : String]) : ResultCompilerLoadInclude
  ;; Runtime text includes promise the same UTF-8 contents as source literals.
  ;; Comptime and compressed includes are compiler-owned byte payloads.
  (when
    (match kind
      [(RuntimeString) true]
      [_ false])
    (match (utf8.validate (& contents))
      [(Valid) unit]
      [(Invalid error)
        (return
          (Err
            (box
              (cdiag.compiler-diagnostic-load
                IncludeRead
                (cdiag.compiler-diagnostic-from-source-error
                  (string.copy resolved)
                  (lexer.source-error-at
                    (& contents)
                    error.failure-offset
                    (str_cat.str-cat
                      "compiler-load: invalid UTF-8 include-str "
                      (string.copy include-path)
                      " from "
                      (string.copy importer-path)
                      " at byte "
                      (string.int->string error.failure-offset)
                      " ("
                      (utf8.error-kind-name error.kind)
                      ")")))))))]))
  (Ok
    (match kind
      [(RuntimeString)
        (compiler-load-include-str-def-with-pools pools name contents)]
      [(ComptimeString)
        (compiler-load-include-str-comptime-def-with-pools pools name contents)]
      [(LzssString)
        (compiler-load-include-bin-def-with-pools
          pools
          name
          (LzssSource contents history))]
      [(Binary)
        (compiler-load-include-bin-def-with-pools pools name (Stored contents))])))

(define (compiler-load-include-site-diagnostic
  [site : (& ast.AstDeclList)]
  [site-index : i64]
  [importer-path : String]
  [message : String])
  (:cold) : cdiag.CompilerDiagnostic
  (match (parser.compiler-parse-decl-origin-span site site-index)
    [(Some span)
      (cdiag.compiler-diagnostic-from-ast-span importer-path span message)]
    ;; Virtual include requests have no parsed declaration origin.
    [(None) (cdiag.compiler-diagnostic-at-start importer-path message)]))

(define (compiler-load-include-read-error
  [kind : CompilerLoadIncludeKind]
  [site : (& ast.AstDeclList)]
  [site-index : i64]
  [importer-path : String]
  [include-path : String]
  [resolved : String])
  (:cold) : cdiag.CompilerDiagnostic
  (cdiag.compiler-diagnostic-load
    IncludeRead
    (compiler-load-include-site-diagnostic
      site
      site-index
      (string.copy importer-path)
      (str_cat.str-cat
        "compiler-load: cannot read "
        (match kind
          [(Binary) "include-bin"]
          [_ "include-str"])
        " "
        include-path
        " from "
        importer-path
        " (resolved "
        resolved
        ")"))))

;; The manifest's sibling stdlib inputs also name an embedded suffix when
;; resolved from an absolute path or a cwd below the checkout root.
(define (compiler-load-packed-stdlib-embedded-path
  [include-path : (& str)]
  [resolved : (& str)]) : String
  (let
    [input : String (compiler-load-normalize-path include-path)]
    (if (compiler-load-string-prefix-at? (& input) "../stdlib/" 0)
      (compiler-load-embedded-stdlib-provenance-path
        (&
          (string.substring (& input) 3 (- (string.string-length (& input)) 3))))
      (string.copy resolved))))

;; Read canonical bytes for the manifest, including when a successor is
;; built from embedded source. A projection-only seed can still bootstrap,
;; but its bytes must stay a projection-only frame until disk source is used.
(define (compiler-load-include-embedded-contents
  [state : (& CompilerLoadSessionState)]
  [path : (& str)]
  [pack? : bool]) : io.ResultIoString
  (when
    (and pack? (compiler-load-embedded-stdlib-contains-path? path))
    (match (ces.compiler-embedded-stdlib-lookup-view
      (compiler-load-stdlib-suffix (cdiag.compiler-diagnostic-shown-path path))
      true)
      [(CompilerEmbeddedStdlibSomeSource canonical)
        (let
          [packed : String
            (ces.compiler-embedded-stdlib-source-views (& canonical))]
          (compiler-load-session-state-note-embedded-source!
            state
            path
            (& canonical))
          (return (OkIoString packed)))]
      [(CompilerEmbeddedStdlibNoSource) unit]))
  (match (compiler-load-embedded-stdlib-source-for-path path)
    [(CompilerEmbeddedStdlibSomeSource projection)
      (compiler-load-session-state-note-embedded-source!
        state
        path
        (& projection))
      (OkIoString projection)]
    [(CompilerEmbeddedStdlibNoSource)
      (ErrIoString (IoNotFound (string.copy path)))]))

(defenum ResultCompilerLoadIncludeHistory
  (:must-use)
  (Ok String)
  (Err (Box cdiag.CompilerDiagnostic)))

;; The optional dictionary shares the importer's snapshot. An inventory entry
;; makes its bytes mandatory even after the corresponding file disappears.
(define (compiler-load-include-lzss-history
  [state : (& state CompilerLoadSessionState)]
  [site : (& ast.AstDeclList)]
  [site-index : i64]
  [importer-path : (& str)]
  [include-path : (& str)]) : ResultCompilerLoadIncludeHistory
  (unless
    (and
      (compiler-load-tl-path? include-path)
      (compiler-load-tl-path? importer-path))
    (return (Ok "")))
  (let
    [dictionary
      (str_cat.str-cat
        (string.substring
          importer-path
          0
          (- (string.string-length importer-path) 3))
        ".tlsd")]
    [contents : io.ResultIoString
      (match (compiler-load-fetched-source
        (& (compiler-load-session-invocation-paths-ref state))
        (& dictionary))
        [(Untracked) (OkIoString "")]
        [(Tracked _)
          (compiler-load-session-state-try-read-source-text
            state
            (& dictionary))]
        [(OutsideCheckout)
          ;; An embedded importer has no dictionary beside it on disk.
          (if (or
            (not
              (compiler-load-module-source-on-disk-with-state?
                state
                importer-path))
            (compiler-load-source-absent-with-state? state (& dictionary)))
            (OkIoString "")
            (compiler-load-session-state-try-read-source-text
              state
              (& dictionary)))])]
    (match contents
      [(OkIoString text) (Ok text)]
      [(ErrIoString _)
        (Err
          (box
            (compiler-load-include-read-error
              LzssString
              site
              site-index
              (string.copy importer-path)
              (string.copy include-path)
              dictionary)))])))

(define (compiler-load-include-resolved-contents
  [state : (& CompilerLoadSessionState)]
  [kind : CompilerLoadIncludeKind]
  [importer-path : (& str)]
  [include-path : (& str)]
  [resolved : (& str)]
  [checkout : i64]) : io.ResultIoString
  (let
    [lzss-source? : bool
      (and
        (compiler-load-tl-path? include-path)
        (match kind
          [(LzssString) true]
          [_ false]))]
    ;; The build selects one resolved manifest for this invocation.
    [pack? : bool
      (and
        lzss-source?
        (not
          (string.eq
            (compiler-load-session-invocation-paths-ref state).embedded-stdlib-source-manifest
            ""))
        (let
          [canonical : String
            (compiler-load-canonical-path-at
              (& (compiler-load-session-invocation-paths-ref state).cwd)
              importer-path)]
          (string.eq
            (&
              (compiler-load-session-invocation-paths-ref state).embedded-stdlib-source-manifest)
            (& canonical))))]
    [source
      (try
        (if (>= checkout 0)
          (match (compiler-load-fetched-index-member
            (&
              (array-ref
                (compiler-load-session-invocation-paths-ref state).fetched-sources.indexes.slots
                checkout))
            resolved)
            [(Tracked id)
              (compiler-load-session-state-read-source-with-blob
                state
                resolved
                (& id))]
            [_
              (return
                (compiler-load-include-embedded-contents
                  state
                  (&
                    (if (compiler-load-stdlib-import? include-path)
                      (compiler-load-embedded-stdlib-provenance-path
                        include-path)
                      (string.copy include-path)))
                  pack?))])
          (match (compiler-load-fetched-source
            (& (compiler-load-session-invocation-paths-ref state))
            resolved)
            [(OutsideCheckout)
              (if (not
                (compiler-load-module-source-on-disk-with-state? state resolved))
                (return
                  (compiler-load-include-embedded-contents
                    state
                    (&
                      (if pack?
                        (compiler-load-packed-stdlib-embedded-path
                          include-path
                          resolved)
                        (string.copy resolved)))
                    pack?))
                (compiler-load-session-state-try-read-source-text
                  state
                  resolved))]
            [_
              (compiler-load-session-state-try-read-source-text state resolved)])))]
    (OkIoString
      (cond
        [pack? (ces.compiler-embedded-stdlib-source-views (& source))]
        [lzss-source? (ces.compiler-embedded-stdlib-payload-source source)]
        [else source]))))

(define (compiler-load-include-from-resolved-with-pools-with-state
  [state : (& state CompilerLoadSessionState)]
  [kind : CompilerLoadIncludeKind]
  [site : (& ast.AstDeclList)]
  [site-index : i64]
  [importer-path : String]
  [include-path : String]
  [resolved : String]
  [name : i64]
  [pools : ast.AstNodePoolContext]
  [checkout : i64]) : ResultCompilerLoadInclude
  (match (compiler-load-include-resolved-contents
    state
    kind
    (& importer-path)
    (& include-path)
    (& resolved)
    checkout)
    [(OkIoString source)
      (compiler-load-module-view-read! state true (& source))
      (let
        [history
          (try
            (match kind
              [(LzssString)
                (compiler-load-include-lzss-history
                  state
                  site
                  site-index
                  (& importer-path)
                  (& include-path))]
              [_ (ResultCompilerLoadIncludeHistory.Ok "")]))]
        (compiler-load-include-def-with-pools
          kind
          pools
          name
          source
          (& importer-path)
          (& include-path)
          (& resolved)
          history))]
    [(ErrIoString _)
      (Err
        (box
          (compiler-load-include-read-error
            kind
            site
            site-index
            importer-path
            include-path
            resolved)))]))

(define (compiler-load-include-from-resolved-with-pools
  [kind : CompilerLoadIncludeKind]
  [site : (& ast.AstDeclList)]
  [importer-path : String]
  [include-path : String]
  [resolved : String]
  [name : i64]
  [pools : ast.AstNodePoolContext]
  [checkout : i64]) : ResultCompilerLoadInclude
  (compiler-load-include-from-resolved-with-pools-with-state
    (& compiler-load-active-session-state)
    kind
    site
    0
    importer-path
    include-path
    resolved
    name
    pools
    checkout))

(define (compiler-load-include-from-resolved-with-pools-at
  [kind : CompilerLoadIncludeKind]
  [site : (& ast.AstDeclList)]
  [site-index : i64]
  [importer-path : String]
  [include-path : String]
  [resolved : String]
  [name : i64]
  [pools : ast.AstNodePoolContext]
  [checkout : i64]) : ResultCompilerLoadInclude
  (compiler-load-include-from-resolved-with-pools-with-state
    (& compiler-load-active-session-state)
    kind
    site
    site-index
    importer-path
    include-path
    resolved
    name
    pools
    checkout))

(define (compiler-load-include-from-resolved
  [kind : CompilerLoadIncludeKind]
  [site : (& ast.AstDeclList)]
  [site-index : i64]
  [importer-path : String]
  [include-path : String]
  [resolved : String]
  [name : i64]) : ResultCompilerLoadInclude
  (let
    [pools : ast.AstNodePoolContext (ast.ast-node-pool-context-capture-active)]
    [result : ResultCompilerLoadInclude
      (compiler-load-include-from-resolved-with-pools-at
        kind
        site
        site-index
        importer-path
        include-path
        resolved
        name
        pools
        -1)]
    (unsafe
      (ast.ast-node-pool-context-install! pools))
    result))

(define (compiler-load-resolve-ordinary-include-with-state
  [state : (&mut CompilerLoadSessionState)]
  [kind : CompilerLoadIncludeKind]
  [site : (& ast.AstDeclList)]
  [site-index : i64]
  [importer-path : (& str)]
  [include-path : (& str)]
  [stdlib-roots : (& svec.Vec)]) : ResultPkgResolve
  (match (compiler-load-resolve-ordinary-file-path-with-state
    state
    importer-path
    (string.copy include-path)
    stdlib-roots)
    [(Ok resolved) (Ok resolved)]
    [(ManifestError diag) (ManifestError diag)]
    [(Err resolved)
      (ManifestError
        (box
          (compiler-load-include-read-error
            kind
            site
            site-index
            (string.copy importer-path)
            (string.copy include-path)
            resolved)))]))

(define (compiler-load-expand-include-with-pools
  [kind : CompilerLoadIncludeKind]
  [site : (& ast.AstDeclList)]
  [importer-path : String]
  [include-path : String]
  [name : i64]
  [stdlib-roots : (& svec.Vec)]
  [pools : ast.AstNodePoolContext]) : ResultCompilerLoadInclude
  (compiler-load-expand-include-with-pools-with-state
    (&mut compiler-load-active-session-state)
    kind
    site
    0
    importer-path
    include-path
    name
    stdlib-roots
    pools))

(define (compiler-load-expand-include-with-pools-with-state
  [state : (&mut CompilerLoadSessionState)]
  [kind : CompilerLoadIncludeKind]
  [site : (& ast.AstDeclList)]
  [site-index : i64]
  [importer-path : String]
  [include-path : String]
  [name : i64]
  [stdlib-roots : (& svec.Vec)]
  [pools : ast.AstNodePoolContext]) : ResultCompilerLoadInclude
  (unless
    (or
      (=
        (compiler-load-session-invocation-paths-ref state).fetched-sources.indexes.len
        0)
      (compiler-load-pkg-import? (& include-path)))
    (let
      [canonical
        (source_overlay.compiler-source-canonical-path
          (& (compiler-load-session-invocation-paths-ref state).cwd)
          (& importer-path))]
      [index
        (compiler-load-fetched-source-index
          (& (compiler-load-session-invocation-paths-ref state))
          (& canonical))]
      (when
        (>= index 0)
        (let
          [resolved
            (source_overlay.compiler-source-canonical-path
              (& (compiler-load-session-invocation-paths-ref state).cwd)
              (&
                (compiler-load-join-import-path
                  (& canonical)
                  (string.copy (& include-path)))))]
          (unless
            (source_overlay.compiler-source-path-under?
              (&
                (array-ref
                  (compiler-load-session-invocation-paths-ref state).fetched-sources.indexes.slots
                  index).root)
              (& resolved))
            (return
              (Err
                (box
                  (compiler-load-include-read-error
                    kind
                    site
                    site-index
                    importer-path
                    include-path
                    resolved)))))
          (return
            (compiler-load-include-from-resolved-with-pools-with-state
              state
              kind
              site
              site-index
              importer-path
              include-path
              resolved
              name
              pools
              index))))))
  (match (if (compiler-load-pkg-import? include-path)
    (compiler-load-resolve-pkg-import-from-disk-with-state
      state
      (& importer-path)
      (string.copy include-path))
    (compiler-load-resolve-ordinary-include-with-state
      state
      kind
      site
      site-index
      (& importer-path)
      (& include-path)
      stdlib-roots))
    [(Ok resolved)
      (compiler-load-include-from-resolved-with-pools-with-state
        state
        kind
        site
        site-index
        importer-path
        include-path
        resolved
        name
        pools
        -1)]
    [(ManifestError diag) (Err diag)]
    [(Err message)
      (Err
        (box
          (cdiag.compiler-diagnostic-load
            ImportResolution
            (compiler-load-include-site-diagnostic
              site
              site-index
              importer-path
              message))))]))

(define (compiler-load-decl-list-prepend-module
  [module-id : i64]
  [rest : ast.AstDeclList]) : ast.AstDeclList
  (let
    [rest-key : i64 (parser.compiler-parse-decl-list-storage-key (& rest))]
    [rest-offset : i64 rest.offset]
    [rest-len : i64 rest.len]
    [out : ast.AstDeclList
      (ast.ast-decl-list-prepend-builder
        (ast.ast-decl-module-id module-id)
        rest)]
    (unless
      (= rest-key (parser.compiler-parse-decl-list-storage-key (& out)))
      (parser.compiler-parse-decl-origin-register-alias-record!
        (& out)
        1
        rest-len
        rest-key
        rest-offset
        false))
    out))

;; Include expansion precedes the recursive tail load. Only its successful
;; result reaches this shared declaration/path/module publication boundary.
(define (compiler-load-prepend-include
  [kind : CompilerLoadIncludeKind]
  [expanded : ast.AstDecl]
  [source : (& ast.AstDeclList)]
  [source-index : i64]
  [importer-path : String]
  [owner-id : i64]
  [provenance-id : i64]
  [module-id : i64]
  [rest : ResultCompilerLoadWithPaths]) : ResultCompilerLoadWithPaths
  (match rest
    [(Ok decls paths modules seen)
      (Ok
        (match kind
          ;; Preserve the existing LZSS declaration-origin policy.
          [(LzssString) (ast.ast-decl-list-prepend-builder expanded decls)]
          [_
            (compiler-load-decl-list-prepend-from-source
              expanded
              source
              source-index
              decls)])
        (ast.ast-decl-path-list-prepend-builder-with-owner-and-provenance-id
          importer-path
          owner-id
          provenance-id
          paths)
        (ast.ast-decl-module-list-prepend-builder-id module-id modules)
        seen)]
    [(Err diagnostic) (Err diagnostic)]))

(define (compiler-load-decl-list-prepend-from-source
  [head : ast.AstDecl]
  [source : (& ast.AstDeclList)]
  [source-index : i64]
  [rest : ast.AstDeclList]) : ast.AstDeclList
  (let
    [rest-key : i64 (parser.compiler-parse-decl-list-storage-key (& rest))]
    [rest-offset : i64 rest.offset]
    [rest-len : i64 rest.len]
    [out : ast.AstDeclList (ast.ast-decl-list-prepend-builder head rest)]
    [same-storage : bool
      (= rest-key (parser.compiler-parse-decl-list-storage-key (& out)))]
    ;; Normal source aliases are cheap and may carry a semantic sidecar even
    ;; when their declaration kind has no declaration-span record. Recording
    ;; the alias unconditionally avoids scanning every prior semantic run for
    ;; each declaration flattened by the loader.
    (parser.compiler-parse-decl-origin-register-alias-record!
      (& out)
      0
      1
      (parser.compiler-parse-decl-list-storage-key source)
      (+ source.offset source-index)
      false)
    (unless
      same-storage
      (parser.compiler-parse-decl-origin-register-alias-record!
        (& out)
        1
        rest-len
        rest-key
        rest-offset
        false))
    out))

(define (compiler-load-decl-list-prepend-row-from-source
  [source : (& ast.AstDeclList)]
  [source-index : i64]
  [rest : ast.AstDeclList]) : ast.AstDeclList
  (let
    [rest-key : i64 (parser.compiler-parse-decl-list-storage-key (& rest))]
    [rest-offset : i64 rest.offset]
    [rest-len : i64 rest.len]
    [source-slot : i64 (+ source.offset source-index)]
    [out : ast.AstDeclList
      (if (and (> rest.offset 0) rest.prependable)
        (let
          [new-offset : i64 (- rest.offset 1)]
          (ast.ast-decl-list-copy-to
            (&mut rest.slots)
            (& source.slots)
            source-slot
            new-offset
            0
            1)
          (ast.AstDeclList rest.slots new-offset (+ rest.len 1) true))
        (let
          [new-len : i64 (+ rest-len 1)]
          [new-cap : i64
            (if (< rest-len 4)
              4
              (* new-len 2))]
          [new-offset : i64 (- new-cap new-len)]
          [slots : (__tl_dyn-array ast.AstDecl)
            (__tl_make-array ast.AstDecl new-cap)]
          (ast.ast-decl-list-copy-to
            (&mut slots)
            (& source.slots)
            source-slot
            new-offset
            0
            1)
          (ast.ast-decl-list-copy-to
            (&mut slots)
            (& rest.slots)
            rest.offset
            (+ new-offset 1)
            0
            rest-len)
          (ast.AstDeclList slots new-offset new-len true)))]
    [same-storage : bool
      (= rest-key (parser.compiler-parse-decl-list-storage-key (& out)))]
    (parser.compiler-parse-decl-origin-register-alias-record!
      (& out)
      0
      1
      (parser.compiler-parse-decl-list-storage-key source)
      source-slot
      false)
    (unless
      same-storage
      (parser.compiler-parse-decl-origin-register-alias-record!
        (& out)
        1
        rest-len
        rest-key
        rest-offset
        false))
    out))

(define (compiler-load-decl-list-append
  [left : (& ast.AstDeclList)]
  [right : (& ast.AstDeclList)]) : ast.AstDeclList
  (let
    [out : ast.AstDeclList
      (ast.ast-decl-list-with-capacity
        (+ (ast.ast-decl-list-len left) (ast.ast-decl-list-len right)))]
    (ast.ast-decl-list-append-from (&mut out) left 0)
    (ast.ast-decl-list-append-from (&mut out) right 0)
    (parser.compiler-parse-decl-origin-register-list-aliases! (& out) 0 left)
    (parser.compiler-parse-decl-origin-register-list-aliases!
      (& out)
      (ast.ast-decl-list-len left)
      right)
    out))

(define (compiler-load-decl-list-append-onto
  [left : (& ast.AstDeclList)]
  [right : ast.AstDeclList]) : ast.AstDeclList
  (let
    [left-len : i64 (ast.ast-decl-list-len left)]
    (if (and
      (<= left-len right.offset)
      right.prependable
      (not
        (unsafe
          (=
            (ptr->int (ptr-cast (__tl_array-data left.slots) : (Ptr u8)))
            (ptr->int (ptr-cast (__tl_array-data right.slots) : (Ptr u8)))))))
      (let
        [new-offset : i64 (- right.offset left-len)]
        (ast.ast-decl-list-copy-to
          (&mut right.slots)
          (& left.slots)
          left.offset
          new-offset
          0
          left-len)
        (set! right.offset new-offset)
        (+= right.len left-len)
        (parser.compiler-parse-decl-origin-register-list-aliases!
          (& right)
          0
          left)
        right)
      (compiler-load-decl-list-append left (& right)))))

(define (compiler-load-decl-path-list-append
  [left : (& ast.AstDeclPathList)]
  [right : (& ast.AstDeclPathList)]) : ast.AstDeclPathList
  (let
    [out : ast.AstDeclPathList
      (ast.ast-decl-path-list-with-capacity
        (+ (ast.ast-decl-path-list-len left) (ast.ast-decl-path-list-len right)))]
    (ast.ast-decl-path-list-append-from (&mut out) left 0)
    (ast.ast-decl-path-list-append-from (&mut out) right 0)
    out))

(define (compiler-load-decl-path-list-append-onto
  [left : (& ast.AstDeclPathList)]
  [right : ast.AstDeclPathList]) : ast.AstDeclPathList
  (let
    [left-len : i64 (ast.ast-decl-path-list-len left)]
    [left-capacity : i64 (array-length left.slots)]
    [right-capacity : i64 (array-length right.slots)]
    (if (and
      (<= left-len right.offset)
      right.prependable
      (not
        (unsafe
          (=
            (ptr->int (ptr-cast (__tl_array-data left.slots) : (Ptr u8)))
            (ptr->int (ptr-cast (__tl_array-data right.slots) : (Ptr u8)))))))
      (let
        [new-offset : i64 (- right.offset left-len)]
        (ast.ast-decl-path-list-copy-to
          (&mut right.slots)
          (& left.slots)
          left.offset
          new-offset
          0
          left-len)
        (ast.ast-decl-module-list-copy-to
          (&mut right.owner-ids)
          (& left.owner-ids)
          left.offset
          new-offset
          0
          left-len)
        (ast.ast-decl-module-list-copy-to
          (&mut right.owner-ids)
          (& left.owner-ids)
          (+ left-capacity left.offset)
          (+ right-capacity new-offset)
          0
          left-len)
        (set! right.offset new-offset)
        (+= right.len left-len)
        right)
      (compiler-load-decl-path-list-append left (& right)))))

(define (compiler-load-decl-module-list-append
  [left : (& ast.AstDeclModuleList)]
  [right : (& ast.AstDeclModuleList)]) : ast.AstDeclModuleList
  (let
    [out : ast.AstDeclModuleList
      (ast.ast-decl-module-list-with-capacity
        (+
          (ast.ast-decl-module-list-len left)
          (ast.ast-decl-module-list-len right)))]
    (ast.ast-decl-module-list-append-from (&mut out) left 0)
    (ast.ast-decl-module-list-append-from (&mut out) right 0)
    out))

(define (compiler-load-decl-module-list-append-onto
  [left : (& ast.AstDeclModuleList)]
  [right : ast.AstDeclModuleList]) : ast.AstDeclModuleList
  (let
    [left-len : i64 (ast.ast-decl-module-list-len left)]
    (if (and
      (<= left-len right.offset)
      right.prependable
      (not
        (unsafe
          (=
            (ptr->int (ptr-cast (__tl_array-data left.slots) : (Ptr u8)))
            (ptr->int (ptr-cast (__tl_array-data right.slots) : (Ptr u8)))))))
      (let
        [new-offset : i64 (- right.offset left-len)]
        (ast.ast-decl-module-list-copy-to
          (&mut right.slots)
          (& left.slots)
          left.offset
          new-offset
          0
          left-len)
        (set! right.offset new-offset)
        (+= right.len left-len)
        right)
      (compiler-load-decl-module-list-append left (& right)))))

(define compiler-load-core-macro-prelude-path : String
  "stdlib/core_macros.tl")
(define compiler-load-clone-prelude-path : String
  "stdlib/clone.tl")
(define compiler-load-runtime-prelude-path : String
  "stdlib/runtime.tl")

;; The stdlib modules every implicit prelude load reads: the runtime and core
;; macro roots, plus what core_macros imports (clone, comptime).
(define compiler-load-comptime-prelude-path : String
  "stdlib/comptime.tl")

(define (compiler-load-implicit-prelude-module-path? [path : (& path str)]) : bool
  (let
    [normalized : String (compiler-load-normalize-path path)]
    (or
      (string.eq normalized compiler-load-runtime-prelude-path)
      (string.eq normalized compiler-load-core-macro-prelude-path)
      (string.eq normalized compiler-load-clone-prelude-path)
      (string.eq normalized compiler-load-comptime-prelude-path))))

;; The prelude module `stdlib/<name>.tl` that the file PATH is an unchanged copy
;; of, or "" when it is none or a root of ROOTS supplies that module. Nothing but
;; a root gives such a file or its directory stdlib rights (#13333).
(define (compiler-load-unrooted-prelude-module
  [path : (& str)]
  [roots : (& svec.Vec)]) : String
  (let
    [state (& compiler-load-active-session-state)]
    [cwd (& (compiler-load-session-invocation-paths-ref state).cwd)]
    [full : String (compiler-load-canonical-path-at cwd path)]
    [start : i64 (string.string-length (& (compiler-load-dirname (& full))))]
    [module : String
      (str_cat.str-cat
        "stdlib/"
        (string.substring
          (& full)
          start
          (- (string.string-length (& full)) start)))]
    (if (and
      (compiler-load-implicit-prelude-module-path? (& module))
      (compiler-load-path-suffix? (& full) (& module))
      (match (compiler-load-resolve-stdlib-root
        (& (compiler-load-stdlib-suffix (& module)))
        roots)
        [(RootAbsent) true]
        [_ false])
      (compiler-load-stdlib-equiv? state (& module) path))
      module
      "")))

;; Note the stdlib ROOTS of a load, which starts with its prelude. One that is no
;; readable directory supplies nothing, and another stdlib would be in use
;; unnoticed (#12417, #12744).
(define (compiler-load-session-state-admit-stdlib-roots!
  [state : (& CompilerLoadSessionState)]
  [roots : (& svec.Vec)]) : ResultCompilerLoadAliasCheck
  (compiler-load-session-state-note-configured-stdlib-roots! state roots)
  (let
    [paths (& (compiler-load-session-invocation-paths-ref state))]
    [all (compiler-load-roots-with-fallback roots (& paths.stdlib-fallback))]
    (for [index (iterator.range 0 (svec.len (& all)))]
      (let
        [root (svec.get (& all) index "")]
        [kind
          (fs.try-file-kind
            (& (cli_option.compiler-stdlib-path (& root) (& paths.cwd))))]
        (unless
          (match kind
            [(OkFsFileKind found) (fs.file-kind-directory? found)]
            [(ErrFsFileKind _) false])
          (return
            (Err
              (box
                (cdiag.compiler-diagnostic-load
                  SourceRead
                  (cdiag.compiler-diagnostic-at-start
                    (string.copy (& root))
                    (string.concat3-borrowed
                      "compiler-load: stdlib root '"
                      (& root)
                      "' is not a readable directory"))))))))))
  (Ok))

;; The text of the bundled stdlib file PATH, for a load that parses it.
(define (compiler-load-bundled-text
  [state : (&mut CompilerLoadSessionState)]
  [path : (& str)]) : ResultCompilerLoadIncludeHistory
  (match (compiler-load-embedded-stdlib-source-for-path path)
    [(CompilerEmbeddedStdlibSomeSource text)
      (compiler-load-session-state-note-stdlib-origin! state path true)
      (Ok text)]
    [(CompilerEmbeddedStdlibNoSource)
      (Err (compiler-load-source-read-diagnostic path))]))

;; A prelude's text, the path it is loaded as and its identity, which names the
;; file it was read from.
(defstruct CompilerLoadPreludeText
  (path String)
  (text String)
  (identity CompilerLoadParseIdentity))

(defenum ResultCompilerLoadPreludeText
  (:must-use)
  (Ok CompilerLoadPreludeText)
  (Err (Box cdiag.CompilerDiagnostic)))

(define (compiler-load-prelude-text
  [state : (&mut CompilerLoadSessionState)]
  [path : (& str)]
  [stdlib-roots : (& svec.Vec)]) : ResultCompilerLoadPreludeText
  (let
    [module : String (compiler-load-canonical-module-id-from-path path)]
    (match (compiler-load-resolve-stdlib-module-path-with-state
      state
      (string.copy path)
      stdlib-roots)
      [(Ok file)
        (let
          [bundled? : bool (compiler-load-embedded-path? (& file))]
          [text
            (if bundled?
              (begin
                (compiler-load-session-state-note-embedded-stdlib-source! state)
                (try (compiler-load-bundled-text state (& file))))
              (match (compiler-load-session-state-try-read-source-text
                state
                (& file))
                [(OkIoString text) text]
                [(ErrIoString _)
                  (return (Err (compiler-load-source-read-diagnostic (& file))))]))]
          (Ok
            (CompilerLoadPreludeText
              (if bundled?
                (string.copy (& file))
                (string.copy path))
              text
              (compiler-load-parse-identity (& file) (& module) No))))]
      [(Err unreadable)
        (Err (compiler-load-source-read-diagnostic (& unreadable)))]
      [(ManifestError diag) (Err diag)])))

;; Prelude source selection is physical, but its loader path is deliberately
;; canonical. That keeps module identity, import restoration, diagnostics, and
;; deduplication independent of the absolute/relative spelling of a stdlib root.
(define (compiler-load-stdlib-prelude-file-with-roots-cfg
  [path : (& str)]
  [seen : sym_i64_env.SymI64Env]
  [stdlib-roots : (& svec.Vec)]
  [cfgs : sym_i64_env.SymI64Env]) : ResultCompilerLoadWithPaths
  (let
    [pools : ast.AstNodePoolContext (ast.ast-node-pool-context-capture-active)]
    [active : CompilerLoadSessionState compiler-load-active-session-state]
    [result : ResultCompilerLoadWithPaths
      (compiler-load-stdlib-prelude-file-with-roots-cfg-with-pools
        (&mut active)
        path
        seen
        stdlib-roots
        cfgs
        pools)]
    (unsafe
      (ast.ast-node-pool-context-install! pools))
    result))

(define (compiler-load-stdlib-prelude-file-with-roots-cfg-with-pools
  [load-state : (&mut CompilerLoadSessionState)]
  [path : (& str)]
  [seen : sym_i64_env.SymI64Env]
  [stdlib-roots : (& svec.Vec)]
  [cfgs : sym_i64_env.SymI64Env]
  [pools : ast.AstNodePoolContext]) : ResultCompilerLoadWithPaths
  (try
    (compiler-load-session-state-admit-stdlib-roots! load-state stdlib-roots))
  (compiler-load-session-state-note-configured-stdlib-roots!
    (& (compiler-load-serial-test-session-state))
    stdlib-roots)
  (when
    (compiler-load-session-state-tli-active? load-state)
    (let
      [mod-name : String (compiler-load-canonical-module-id-from-path path)]
      (when
        (compiler-load-session-state-tli-has-module? load-state (& mod-name))
        (return
          (compiler-load-session-state-tli-hydrate-module!
            load-state
            (& mod-name)
            seen
            stdlib-roots
            pools)))))
  (let
    [source (try (compiler-load-prelude-text load-state path stdlib-roots))]
    [program
      (compiler-load-parse-source-diagnostic-escaping-with-pools
        load-state
        (string.copy (& source.path))
        (& source.text)
        cfgs
        pools
        true)]
    (compiler-load-note-prelude-load-result
      path
      (match program
        [(Ok program)
          (compiler-load-program-with-paths-and-roots-expect-cfg-with-pools
            load-state
            (& source.path)
            program
            seen
            stdlib-roots
            No
            cfgs
            pools
            source.identity)]
        [(Err diag) (Err diag)]))))

;; `stdlib/core_macros.tl` infers as `stdlib.core_macros`. Add a root module
;; marker after loading it so the following entry resumes in the root module,
;; matching import restoration and keeping module-less `main` discoverable.
(define (compiler-load-append-root-module-marker
  [loaded : ResultCompilerLoadWithPaths]) : ResultCompilerLoadWithPaths
  (match loaded
    [(Ok decls paths modules seen)
      (Ok
        (compiler-load-decl-list-append
          (& decls)
          (&
            (ast.ast-decl-list-singleton
              (ast.ast-decl-module-id cbi.compiler-builtin-id-fix-empty))))
        (compiler-load-decl-path-list-append
          (& paths)
          (&
            (ast.ast-decl-path-list-prepend-builder-with-owner-and-provenance-id
              (string.copy (& compiler-load-core-macro-prelude-path))
              (ast.ast-decl-path-list-owner-id
                (& paths)
                0
                cbi.compiler-builtin-id-fix-empty)
              (ast.ast-decl-path-list-provenance-id
                (& paths)
                0
                cbi.compiler-builtin-id-fix-empty)
              (ast.ast-decl-path-list-new))))
        (compiler-load-decl-module-list-append
          (& modules)
          (&
            (ast.ast-decl-module-cons-id
              cbi.compiler-builtin-id-fix-empty
              (& (ast.ast-decl-module-list-new)))))
        seen)]
    [(Err diag) (Err diag)]))

(define (compiler-load-core-macro-prelude-with-roots-cfg
  [seen : sym_i64_env.SymI64Env]
  [stdlib-roots : (& svec.Vec)]
  [cfgs : sym_i64_env.SymI64Env]) : ResultCompilerLoadWithPaths
  (compiler-load-append-root-module-marker
    (compiler-load-stdlib-prelude-file-with-roots-cfg
      (& (string.copy (& compiler-load-core-macro-prelude-path)))
      seen
      stdlib-roots
      cfgs)))

(define (compiler-load-core-macro-prelude-with-roots-cfg-with-pools
  [load-state : (&mut CompilerLoadSessionState)]
  [seen : sym_i64_env.SymI64Env]
  [stdlib-roots : (& svec.Vec)]
  [cfgs : sym_i64_env.SymI64Env]
  [pools : ast.AstNodePoolContext]) : ResultCompilerLoadWithPaths
  (compiler-load-append-root-module-marker
    (compiler-load-stdlib-prelude-file-with-roots-cfg-with-pools
      load-state
      (& (string.copy (& compiler-load-core-macro-prelude-path)))
      seen
      stdlib-roots
      cfgs
      pools)))

;; The executable prefix is one ordered runtime/macro load. Driver and
;; in-memory source jobs must use the same paths, cfgs and module columns.
(define (compiler-load-executable-prelude
  [load-state : (&mut CompilerLoadSessionState)]
  [stdlib-roots : (& svec.Vec)]
  [cfgs : sym_i64_env.SymI64Env]
  [pools : ast.AstNodePoolContext]) : ResultCompilerLoadWithPaths
  (match (compiler-load-stdlib-prelude-file-with-roots-cfg-with-pools
    load-state
    (& compiler-load-runtime-prelude-path)
    (sym_i64_env.sym-i64-empty)
    stdlib-roots
    cfgs
    pools)
    [(Ok runtime-decls runtime-paths runtime-modules runtime-seen)
      (match (compiler-load-core-macro-prelude-with-roots-cfg-with-pools
        load-state
        runtime-seen
        stdlib-roots
        cfgs
        pools)
        [(Ok macro-decls macro-paths macro-modules macro-seen)
          (Ok
            (compiler-load-decl-list-append (& runtime-decls) (& macro-decls))
            (compiler-load-decl-path-list-append
              (& runtime-paths)
              (& macro-paths))
            (compiler-load-decl-module-list-append
              (& runtime-modules)
              (& macro-modules))
            macro-seen)]
        [(Err diag) (Err diag)])]
    [(Err diag) (Err diag)]))

(define (compiler-load-parse-context-name-id [name : (& name str)]) : i64
  (ci.intern-source-slice name 0 (ci.intern-private-string-length name)))

(define (compiler-load-source-path-id [path : (& path str)]) : i64
  (ci.intern-source-slice path 0 (ci.intern-private-string-length path)))

(define (compiler-load-reachable-path-add!
  [out : (&mut ast.AstDeclPathList)]
  [added : (&mut load_path_map.Map)]
  [path : (& str)]) : unit
  (let
    [normalized : String (compiler-load-normalize-path path)]
    (unless
      (load_path_map.contains-borrowed? added (& normalized))
      (load_path_map.insert-ref! added (string.copy (& normalized)) 1)
      (ast.ast-decl-path-list-push-with-owner-and-provenance-id
        out
        normalized
        -1
        -1))))

;; Some reachable modules have no declarations under the production cfg.
;; Their module holders still identify the source for preflight.
(define (compiler-load-package-reachable-paths
  [entry : (& str)]
  [paths : (& ast.AstDeclPathList)]
  [seen : sym_i64_env.SymI64Env]) : ast.AstDeclPathList
  (let
    [out : ast.AstDeclPathList (ast.ast-decl-path-list-new)]
    [added : load_path_map.Map (load_path_map.with-capacity 64)]
    [last-path : String ""]
    [cursor : sym_i64_env.SymI64Env seen]
    [done : bool false]
    (for [index (iterator.range 0 (ast.ast-decl-path-list-len paths))]
      (let
        [path : String (ast.ast-decl-path-list-get paths index "")]
        (unless
          (string.eq path last-path)
          (compiler-load-reachable-path-add!
            (&mut out)
            (&mut added)
            (& (cdiag.compiler-diagnostic-shown-path (& path))))
          (set! last-path path))))
    (compiler-load-reachable-path-add! (&mut out) (&mut added) entry)
    (while (not done)
      (match (sym_i64_env.sym-i64-view cursor)
        [(SymI64ViewNil) (set! done true)]
        [(SymI64ViewBind _ holder rest)
          ;; Value 1 is a dedup marker, or a module of a surface, whose `seen`
          ;; is stored without holders. Larger values are source-path ids.
          (when
            (> holder 1)
            (let
              [holder-path : String (ci.intern-str holder)]
              (unless
                (compiler-load-synthetic-provenance-path? (& holder-path))
                (compiler-load-reachable-path-add!
                  (&mut out)
                  (&mut added)
                  (& holder-path)))))
          (set! cursor rest)]))
    out))

(define (compiler-load-duplicate-module-diagnostic [path : String])
  (:cold) : (Box cdiag.CompilerDiagnostic)
  (box
    (cdiag.compiler-diagnostic-load
      DuplicateModule
      (cdiag.compiler-diagnostic-at-start
        path
        "compiler-load: duplicate module declaration"))))

;; Body identities share one source-file namespace, including bodies under
;; different parents. A later flat marker cannot reopen an earlier body.
;; The set is scratch-owned and never escapes module-identity validation.
(define (compiler-load-module-bodies-duplicate?
  [decls : (& decls ast.AstDeclList)]
  [bodies : (&mut bodies load_i64_i64_map.Map)]) : bool
  (for [index (iterator.range 0 (ast.ast-decl-list-len decls))]
    (match (ast.ast-decl-list-ref-borrowed decls index)
      [(Module name)
        (when (load_i64_i64_map.contains? bodies name) (return true))]
      [(ModuleBody name body)
        (when (load_i64_i64_map.contains? bodies name) (return true))
        (load_i64_i64_map.insert-ref! bodies name 1)
        (when
          (compiler-load-module-bodies-duplicate? (& (deref body)) bodies)
          (return true))]
      [_ unit]))
  false)

(define (compiler-load-decls-module-id-loop
  [path : String]
  [decls : (& ast.AstDeclList)]
  [fallback : String]
  [fallback-id : i64]
  [found : CompilerLoadMaybeModuleId]) : ResultCompilerLoadModuleId
  (let
    [count : i64 (ast.ast-decl-list-len decls)]
    [out : CompilerLoadMaybeModuleId found]
    (for [index (iterator.range 0 count)]
      (match (ast.ast-decl-list-ref-borrowed decls index)
        [(Module name)
          (match out
            [(CompilerLoadNoModuleId)
              (set! out (CompilerLoadSomeModuleId (ci.intern-str name) name))]
            [(CompilerLoadSomeModuleId _ _)
              (return (Err (compiler-load-duplicate-module-diagnostic path)))])]
        [_ unit]))
    (match out
      [(CompilerLoadNoModuleId) (Ok fallback fallback-id)]
      [(CompilerLoadSomeModuleId name name-id) (Ok name name-id)])))

(define (compiler-load-decls-module-id
  [path : String]
  [decls : (& ast.AstDeclList)]
  [fallback-id : i64]) : ResultCompilerLoadModuleId
  (let
    [fallback : String
      (if (= fallback-id 0)
        (compiler-load-canonical-module-id-from-path (string.copy path))
        (string.copy (ci.intern-str fallback-id)))]
    (compiler-load-decls-module-id-with-fallback
      path
      decls
      fallback
      fallback-id)))

(define (compiler-load-decls-module-id-with-fallback
  [path : String]
  [decls : (& ast.AstDeclList)]
  [fallback : String]
  [fallback-id : i64]) : ResultCompilerLoadModuleId
  (let
    [has-body : bool false]
    (for [index (iterator.range 0 (ast.ast-decl-list-len decls))]
      (match (ast.ast-decl-list-ref-borrowed decls index)
        [(ModuleBody _ _)
          (set! has-body true)
          (break)]
        [_ unit]))
    (if (and
      has-body
      (with-scratch
        (let
          [bodies : load_i64_i64_map.Map (load_i64_i64_map.new)]
          (compiler-load-module-bodies-duplicate? decls (&mut bodies)))))
      (Err (compiler-load-duplicate-module-diagnostic path))
      (compiler-load-decls-module-id-loop
        path
        decls
        fallback
        fallback-id
        CompilerLoadNoModuleId))))

(define (compiler-load-check-expected-module
  [path : (& str)]
  [expected : ast.AstMaybeModuleName]
  [actual : String]
  [actual-id : i64]) : ResultCompilerLoadModuleId
  (match expected
    [(No) (Ok actual actual-id)]
    [(Some want)
      (let
        [checked-actual-id : i64
          (if (>= actual-id 0)
            actual-id
            (compiler-load-parse-context-name-id (string.copy actual)))]
        (if (= want checked-actual-id)
          (Ok actual checked-actual-id)
          (Err
            (box
              (cdiag.compiler-diagnostic-load
                ModuleIdentity
                (cdiag.compiler-diagnostic-at-start
                  (string.copy path)
                  (str_cat.str-cat
                    "compiler-load: import expected module "
                    (ci.intern-str want)
                    " but loaded "
                    actual)))))))]))

(define (compiler-load-no-expected-module? [expected : ast.AstMaybeModuleName]) : bool
  (match expected
    [(No) true]
    [(Some _) false]))

(define (compiler-load-module-fallback-id-for-parse
  [fallback : (& str)]
  [expected : ast.AstMaybeModuleName]) : i64
  (let
    [fallback-id : i64 (compiler-load-parse-context-name-id fallback)]
    (match expected
      [(Some module-id)
        (if (= module-id fallback-id)
          module-id
          fallback-id)]
      [(No) fallback-id])))

(define (compiler-load-parse-identity
  [path : (& str)]
  [module-fallback : (& str)]
  [expected : ast.AstMaybeModuleName]) : CompilerLoadParseIdentity
  (CompilerLoadParseIdentity
    (compiler-load-source-path-id path)
    (compiler-load-module-fallback-id-for-parse module-fallback expected)
    cbi.compiler-builtin-id-fix-empty))

(define (compiler-load-seen-path-key-id
  [source-path-id : i64]
  [context-module-id : i64]) : i64
  (ci.intern-composite-pair-id source-path-id context-module-id))

(define (compiler-load-tl-path? [path : (& path str)]) : bool
  (let
    [n : i64 (string.string-length path)]
    (and (>= n 3) (string.eq (string.substring path (- n 3) 3) ".tl"))))

(define (compiler-load-strip-tl-extension [path : String]) : String
  (if (compiler-load-tl-path? (& path))
    (string.substring path 0 (- (string.string-length path) 3))
    path))

(define (compiler-load-module-id-from-path-text [path : (& path str)]) : String
  (let
    [normalized : String
      (compiler-load-strip-tl-extension
        (compiler-load-normalize-path
          (& (cdiag.compiler-diagnostic-shown-path path))))]
    [n : i64 (string.string-length normalized)]
    [out : String ""]
    (for [i (iterator.range 0 n)]
      (let
        [c : char (string.string-ref normalized i)]
        (if (compiler-load-path-separator? c)
          (set! out (str_cat.str-cat out "." ""))
          (set! out (str_cat.str-cat out (string.substring normalized i 1) "")))))
    out))

(define (compiler-load-canonical-module-id-from-path [path : (& path str)]) : String
  (compiler-load-module-id-from-path-text path))

(define (compiler-load-root-relative-path
  [root : (& root str)]
  [path : (& path str)]) : String
  (let
    [normalized-path : String (compiler-load-normalize-path path)]
    [prefix : String (compiler-load-root-prefix root)]
    [prefix-len : i64 (string.string-length prefix)]
    [path-len : i64 (string.string-length normalized-path)]
    (if (and
      (> prefix-len 0)
      (compiler-load-string-prefix-at? normalized-path prefix 0))
      (string.substring normalized-path prefix-len (- path-len prefix-len))
      normalized-path)))

;; Dotted imports carry their canonical module identity directly. Macro imports
;; are expanded before resolution and retain the resolved-path fallback here.
(define (compiler-load-canonical-module-id-from-import-rooted
  [kind : (& ast.AstImportKind)]
  [import-path : String]
  [resolved-path : (& str)]
  [_ : (& str)]) : String
  (match kind
    [(or (Module) (ModuleAll) (ModuleItem _)) import-path]
    [_ (compiler-load-canonical-module-id-from-path resolved-path)]))

(define (compiler-load-canonical-module-id-from-import
  [kind : (& ast.AstImportKind)]
  [import-path : String]
  [resolved-path : (& str)]) : String
  (compiler-load-canonical-module-id-from-import-rooted
    kind
    import-path
    resolved-path
    ""))

;; Linkage ownership for a moduleless entry follows its path relative to the
;; entry root.
(define (compiler-load-decl-owner-id-from-root
  [root : (& str)]
  [path : (& str)]) : i64
  (let
    [normalized-path : String (compiler-load-normalize-path path)]
    [prefix : String (compiler-load-root-prefix root)]
    [prefix-len : i64 (string.string-length prefix)]
    [path-len : i64 (string.string-length normalized-path)]
    [relative : String
      (if (and
        (> prefix-len 0)
        (compiler-load-string-prefix-at? normalized-path prefix 0))
        (string.substring normalized-path prefix-len (- path-len prefix-len))
        normalized-path)]
    (ci.intern-generated-canonical-name
      (compiler-load-module-id-from-path-text relative))))

(define (compiler-load-canonical-source-module-from-import
  [kind : (& ast.AstImportKind)]
  [import-path : String]
  [resolved-path : (& str)]
  [_ : ast.AstMaybeModuleName]
  [_ : (& str)]) : String
  (let
    [fallback : String
      (compiler-load-canonical-module-id-from-import
        kind
        import-path
        resolved-path)]
    fallback))

(define (compiler-load-decls-source-module [decls : (& ast.AstDeclList)]) : ast.AstMaybeModuleName
  (for [index (iterator.range 0 decls.len)]
    (match (ast.ast-decl-list-ref-borrowed decls index)
      [(Module name) (return (ast.AstMaybeModuleName.Some name))]
      [_ unit]))
  ast.AstMaybeModuleName.No)

(define (compiler-load-decls-source-module-id [decls : (& ast.AstDeclList)]) : i64
  (match (compiler-load-decls-source-module decls)
    [(Some name) name]
    [(No) cbi.compiler-builtin-id-fix-empty]))

;; A contextual source module can differ from the path-based module identity.
;; Preserve the supplied intern id alongside its spelling, including when a
;; moduleless file gets a synthetic marker.
(define (compiler-load-decls-source-module-or
  [decls : (& ast.AstDeclList)]
  [source : String]
  [source-id : i64]
  [fallback : (& CompilerLoadModuleFallback)]) : (Tuple String i64 bool)
  (match (compiler-load-decls-source-module decls)
    [(Some name) (return (tuple (ci.intern-str name) name true))]
    [(No) unit])
  (cond
    [(> (string.string-length source) 0) (tuple source source-id false)]
    [(and fallback.stdlib-source? (> (string.string-length fallback.module) 0))
      (tuple (string.copy (& fallback.module)) fallback.module-id false)]
    [else (tuple "" cbi.compiler-builtin-id-fix-empty false)]))

;; Tag-only predicate: an index cursor reads the tag word through a borrow
;; instead of copying a 104 B row and a 144 B step result per declaration.
(define (compiler-load-decl-list-has-module? [decls : (& ast.AstDeclList)]) : bool
  (match (compiler-load-decls-source-module decls)
    [(Some _) true]
    [(No) false]))

(define (compiler-load-decl-list-has-module-id?
  [decls : (& ast.AstDeclList)]
  [want : i64]) : bool
  (let
    [count : i64 (ast.ast-decl-list-len decls)]
    (for [index (iterator.range 0 count)]
      (let
        [decl : ast.AstDecl
          (ast.ast-decl-list-get decls index (ast.ast-decl-fallback))]
        (match decl
          [(Module name) (when (= name want) (return true))]
          [(ModuleBody name body-box)
            (when
              (or
                (= name want)
                (compiler-load-decl-list-has-module-id?
                  (& (deref body-box))
                  want))
              (return true))]
          [_ unit])))
    false))

(define (compiler-load-decl-list-has-module-id-from?
  [decls : (& ast.AstDeclList)]
  [start : i64]
  [want : i64]) : bool
  (let
    [count : i64 (ast.ast-decl-list-len decls)]
    (for [index (iterator.range start count)]
      (match (ast.ast-decl-list-ref-borrowed decls index)
        [(Module name) (when (= name want) (return true))]
        [(ModuleBody name body-box)
          (when
            (or
              (= name want)
              (compiler-load-decl-list-has-module-id? body-box want))
            (return true))]
        [_ unit]))
    false))

(define (compiler-load-contextual-moduleless-decls
  [decls : ast.AstDeclList]
  [source-module : (& str)]
  [source-module-id : i64]) : ast.AstDeclList
  (if (and
    (> (string.string-length source-module) 0)
    (not
      (and
        (> decls.len 0)
        (match (ast.ast-decl-list-ref-borrowed (& decls) 0)
          [(Module _) true]
          [_ false]))))
    (compiler-load-decl-list-prepend-module source-module-id decls)
    decls))

;; The owner id of the `Module` markers a file writes for its own root: OWNER
;; for a file with a header, or a stdlib file, which its path names.
(define (compiler-load-file-marker-owner-id
  [explicit? : bool]
  [fallback : (& CompilerLoadModuleFallback)]
  [owner : i64]) : i64
  (if (or
    explicit?
    (and
      fallback.stdlib-source?
      (> (string.string-length (& fallback.module)) 0)))
    owner
    ast.ast-decl-owner-nameless-root))

;; The contextual marker of a loaded file (`-contextual-moduleless-decls`,
;; written only when SOURCE-MODULE has a name) is the first row.
(define (compiler-load-own-first-marker
  [owner : i64]
  [source-module : (& str)]
  [loaded : ResultCompilerLoadWithPaths]) : ResultCompilerLoadWithPaths
  (match loaded
    [(Ok decls paths modules seen)
      (when
        (and
          (= owner ast.ast-decl-owner-nameless-root)
          (> (string.string-length source-module) 0))
        (ast.ast-decl-path-list-set-owner-id! (&mut paths) 0 owner))
      (Ok decls paths modules seen)]
    [(Err diag) (Err diag)]))

(define (compiler-load-seen-prov
  [s : (& sym_i64_env.SymI64Env)]
  [m : i64]
  [f : i64]) : i64
  (let
    [h (sym_i64_env.sym-i64-lookup-id-or s m f)]
    (if (> h 1)
      h
      f)))

(define (compiler-load-seen-module-with-paths
  [path : (& str)]
  [path-id : i64]
  [_ : (& str)]
  [module-name-id : i64]
  [decls : (& ast.AstDeclList)]
  [seen : sym_i64_env.SymI64Env]) : ResultCompilerLoadWithPaths
  (if (compiler-load-decl-list-has-module? decls)
    (Ok
      (ast.ast-decl-list-singleton (ast.ast-decl-module-id module-name-id))
      (ast.ast-decl-path-list-prepend-builder-with-owner-and-provenance-id
        (string.copy path)
        path-id
        (compiler-load-seen-prov (& seen) module-name-id path-id)
        (ast.ast-decl-path-list-new))
      (ast.ast-decl-module-cons-id
        module-name-id
        (& (ast.ast-decl-module-list-new)))
      seen)
    (Ok
      (ast.ast-decl-list-new)
      (ast.ast-decl-path-list-new)
      (ast.ast-decl-module-list-new)
      seen)))

(define (compiler-load-after-import-expected-module
  [state : (& CompilerLoadSessionState)]
  [source-path-id : i64]
  [kind : (& ast.AstImportKind)]
  [expected : ast.AstMaybeModuleName]
  [_ : ast.AstMaybeImportAlias]
  [imported-decls : (& ast.AstDeclList)]) : ast.AstMaybeModuleName
  (match kind
    [(or (Module) (ModuleAll) (ModuleItem _))
      (match (compiler-load-session-state-surface-summary-find-source
        state
        source-path-id)
        [(CompilerLoadSomeSurfaceSummary summary)
          (Some summary.declaration-module-id)]
        [(CompilerLoadNoSurfaceSummary)
          (if (compiler-load-decl-list-has-module? imported-decls)
            (Some (compiler-load-decls-source-module-id imported-decls))
            expected)])]
    [_ expected]))

;; A file may declare another module than the path that imports it spells. The
;; importer's surface then names the DECLARED one, as the import's own row does.
(define (compiler-load-surface-import-declared!
  [state : (& state CompilerLoadSessionState)]
  [importer-path-id : i64]
  [importer-module-id : i64]
  [alias : ast.AstMaybeImportAlias]
  [spelled : ast.AstMaybeModuleName]
  [declared : ast.AstMaybeModuleName]) : unit
  (match declared
    [(Some name)
      (unless
        (match spelled
          [(Some spelled-name) (= spelled-name name)]
          [_ false])
        (match (compiler-load-session-state-surface-summary-find-source
          state
          importer-path-id)
          [(CompilerLoadSomeSurfaceSummary summary)
            (for [index (iterator.range 0 summary.imports.len)]
              (when
                (and
                  (=
                    (array-ref summary.imports.slots index).module
                    importer-module-id)
                  (match (& (array-ref summary.imports.slots index).alias)
                    [(CompilerLoadSurfaceSomeString text)
                      (match alias
                        [(Some id)
                          (= id (compiler-load-parse-context-name-id text))]
                        [_ false])]
                    [_ false]))
                (in-arena
                  (unsafe
                    (arena.from-raw-handle
                      (compiler-load-session-state-surface-summary-owner-arena-ensure!
                        state)))
                  (set!
                    (array-ref summary.imports.slots index).module-name
                    (CompilerLoadSurfaceSomeString (ci.intern-str name))))))]
          [_ unit]))]
    [_ unit]))

(define (compiler-load-dotted-import-alias-key
  [module-id : i64]
  [alias-id : i64]) : i64
  (ci.intern-composite-pair-id module-id alias-id))

(define (compiler-load-import-alias-collision-result
  [path : String]
  [span : ast.AstSourceSpan]
  [alias : i64]
  [first-module : i64]
  [second-module : i64]) : ResultCompilerLoadAliasCheck
  (Err
    (box
      (cdiag.compiler-diagnostic-load
        AmbiguousImport
        (cdiag.compiler-diagnostic-from-ast-span
          path
          span
          (str_cat.str-cat
            "compiler-load: ambiguous import alias '"
            (str_cat.str-cat
              (ci.intern-str alias)
              (str_cat.str-cat
                "' between '"
                (str_cat.str-cat
                  (ci.intern-str first-module)
                  (str_cat.str-cat
                    "' and '"
                    (str_cat.str-cat
                      (ci.intern-str second-module)
                      "'; use distinct aliases or qualified access")))))))))))

;; Parsed sources and fully expanded programs share this namespace rule. The
;; expected module is the loader's canonical identity; paths are diagnostic
;; provenance, never alias identities. Temporary bindings live for this scan.
(define (compiler-load-check-dotted-import-aliases-with-paths
  [fallback-path : String]
  [decls : (& ast.AstDeclList)]
  [paths : (& ast.AstDeclPathList)]) : ResultCompilerLoadAliasCheck
  (let
    [seen : load_i64_i64_map.Map (load_i64_i64_map.with-capacity 64)]
    [current-module : i64 (compiler-load-decls-source-module-id decls)]
    [count : i64 (ast.ast-decl-list-len decls)]
    (for [index (iterator.range 0 count)]
      (let
        [decl (ast.ast-decl-list-ref-borrowed decls index)]
        (match decl
          [(Module name) (set! current-module name)]
          [(Import _ (Spec (Module) import-name expected (Some alias) span))
            ;; An empty generated-module marker means unqualified import,
            ;; not a user-visible dotted alias. Its names have their own
            ;; collision policy; distinct unqualified modules are valid.
            (unless
              (= alias cbi.compiler-builtin-id-fix-empty)
              (let
                [key : i64
                  (compiler-load-dotted-import-alias-key current-module alias)]
                [source-module : i64
                  (match expected
                    [(Some name) name]
                    [(No)
                      (ci.intern-slice
                        import-name
                        0
                        (string.string-length import-name))])]
                (match (load_i64_i64_map.get (& seen) key)
                  [(LookupFound prior)
                    ;; Re-importing one module under the same alias is
                    ;; idempotent, including replayed generated imports.
                    (unless
                      (= prior source-module)
                      (return
                        (compiler-load-import-alias-collision-result
                          (ast.ast-decl-path-list-get paths index fallback-path)
                          (deref span)
                          alias
                          prior
                          source-module)))]
                  [(LookupMissing)
                    (load_i64_i64_map.insert-ref! (&mut seen) key source-module)])))]
          [_ unit])))
    (Ok)))

(define (compiler-load-check-dotted-import-aliases
  [path : String]
  [decls : (& ast.AstDeclList)]) : ResultCompilerLoadAliasCheck
  (compiler-load-check-dotted-import-aliases-with-paths
    path
    decls
    (& (ast.ast-decl-path-list-new))))

;; `local-index` is the declaration index when the binding is the importing
;; module's own declaration, and -1 for an import.
(define (compiler-load-unqualified-import-note
  [state : (&mut state CompilerLoadUnqualifiedImportState)]
  [importer-module : i64]
  [local-name : i64]
  [source-module : i64]
  [source-item : i64]
  [local-index : i64]) : CompilerLoadUnqualifiedImportStep
  (let
    [key : i64 (ci.intern-composite-pair-id importer-module local-name)]
    [source-id : i64 (ci.intern-composite-pair-id source-module source-item)]
    (match (load_i64_i64_map.get (& state.source-ids) key)
      [(LookupFound prior-source-id)
        (if (= prior-source-id source-id)
          (Ok)
          (Collision
            (CompilerLoadUnqualifiedImportCollision
              (ci.intern-str local-name)
              (ci.intern-str
                (match (load_i64_i64_map.get (& state.source-modules) key)
                  [(LookupFound prior-module) prior-module]
                  [(LookupMissing) cbi.compiler-builtin-id-fix-empty]))
              (ci.intern-str source-module)
              (match (load_i64_i64_map.get (& state.local-decls) key)
                [(LookupFound prior-index) prior-index]
                [(LookupMissing) -1]))))]
      [(LookupMissing)
        (load_i64_i64_map.insert-ref! (&mut state.source-ids) key source-id)
        (load_i64_i64_map.insert-ref!
          (&mut state.source-modules)
          key
          source-module)
        (when
          (>= local-index 0)
          (load_i64_i64_map.insert-ref!
            (&mut state.local-decls)
            key
            local-index))
        (Ok)])))

;; A name that a row binds, and its namespaces: 1 types, 2 values and 4 macros,
;; which are values too.
(defstruct CompilerLoadBoundName
  (name i64)
  (spaces i64))

(import (vector.vector CompilerLoadBoundName core) as load_names)

(define (compiler-load-push-declared-names!
  [names : (&mut load_names.Vec)]
  [decl : (& ast.AstDecl)]) : unit
  (match (ast.ast-decl-unwrapped-ref decl)
    [(or (Def _ name _ _) (DefFn _ name _ _ _ _) (DefDispatch _ name _)
         (Extern _ name _ _ _))
      (load_names.push-ref! names (CompilerLoadBoundName name 2))]
    [(DefMacro _ name _ _ _)
      (load_names.push-ref! names (CompilerLoadBoundName name 6))]
    [(or (DefStruct _ name _ _ _) (DefStructLifetimes _ name _ _ _ _))
      (load_names.push-ref! names (CompilerLoadBoundName name 3))]
    [(or (DefEnum _ name _ variants) (DefEnumLifetimes _ name _ _ variants))
      (load_names.push-ref! names (CompilerLoadBoundName name 1))
      (for [index (iterator.range 0 (ast.ast-variant-def-list-len variants))]
        (match (ast.ast-variant-def-list-get
          variants
          index
          (ast.ast-variant-def-fallback))
          [(Def variant _ _)
            (load_names.push-ref! names (CompilerLoadBoundName variant 2))]))]
    [_ unit]))

(define (compiler-load-module-names
  [decls : (& decls ast.AstDeclList)]
  [source : i64]) : load_names.Vec
  (let
    [names : load_names.Vec (load_names.new)]
    [module : i64 cbi.compiler-builtin-id-fix-empty]
    (for [index (iterator.range 0 (ast.ast-decl-list-len decls))]
      (let
        [decl (ast.ast-decl-list-ref-borrowed decls index)]
        (match decl
          [(Module next) (set! module next)]
          [_
            (when
              (= module source)
              (compiler-load-push-declared-names! (&mut names) decl))])))
    names))

(define (compiler-load-unqualified-import-note-names
  [state : (&mut state CompilerLoadUnqualifiedImportState)]
  [importer-module : i64]
  [source-module : i64]
  [names : (& load_names.Vec)]
  [local-index : i64]) : CompilerLoadUnqualifiedImportStep
  (for [bound names]
    (match (compiler-load-unqualified-import-note
      state
      importer-module
      bound.name
      source-module
      bound.name
      local-index)
      [(Ok) unit]
      [(Collision collision) (return (Collision collision))]))
  (Ok))

;; Note the declarations of every module that imports unqualified names, so an
;; import that binds one of the module's own names is a collision whichever
;; comes first. A module's own declarations of a name share one source, so
;; noting them never collides. Both walks read declaration tags in place. Only
;; modules with unqualified imports need unwrapping. A program
;; without such imports skips the second walk.
(define (compiler-load-unqualified-import-note-locals
  [state : (&mut state CompilerLoadUnqualifiedImportState)]
  [decls : (& decls ast.AstDeclList)]) : unit
  (let
    [importers : load_i64_i64_map.Map (load_i64_i64_map.with-capacity 16)]
    [any-importer : bool false]
    [in-importer : bool false]
    [cur-module : i64 cbi.compiler-builtin-id-fix-empty]
    [count : i64 (ast.ast-decl-list-len decls)]
    (for [index (iterator.range 0 count)]
      (match (ast.ast-decl-list-ref-borrowed decls index)
        [(Module name) (set! cur-module name)]
        [(or (Import _ (Spec (ModuleAll) _ (Some _) _ _))
             (Import _ (Spec (ModuleItem _) _ (Some _) (Some _) _)))
          (load_i64_i64_map.insert-ref! (&mut importers) cur-module 1)
          (set! any-importer true)]
        [_ unit]))
    (when
      any-importer
      (set! cur-module cbi.compiler-builtin-id-fix-empty)
      (set!
        in-importer
        (match (load_i64_i64_map.get (& importers) cur-module)
          [(LookupFound _) true]
          [(LookupMissing) false]))
      (for [index (iterator.range 0 count)]
        (match (ast.ast-decl-list-ref-borrowed decls index)
          [(Module name)
            (set! cur-module name)
            (set!
              in-importer
              (match (load_i64_i64_map.get (& importers) cur-module)
                [(LookupFound _) true]
                [(LookupMissing) false]))]
          [_
            (when
              in-importer
              (let
                [names : load_names.Vec (load_names.new)]
                (compiler-load-push-declared-names!
                  (&mut names)
                  (ast.ast-decl-list-ref-borrowed decls index))
                (match (compiler-load-unqualified-import-note-names
                  state
                  cur-module
                  cur-module
                  (& names)
                  index)
                  [(or (Ok) (Collision _)) unit])))])))))

(define (compiler-load-unqualified-import-collision-message
  [collision : (& CompilerLoadUnqualifiedImportCollision)])
  (:cold) : String
  (str_cat.str-cat
    "compiler-load: ambiguous unqualified import '"
    (str_cat.str-cat
      collision.name
      (str_cat.str-cat
        "' between modules '"
        (str_cat.str-cat
          collision.first-module
          (str_cat.str-cat
            "' and '"
            (str_cat.str-cat
              collision.second-module
              "'; use explicit selected aliases or qualified access")))))))

;; Declarations before the first module marker belong to an entry file
;; without a `module` form, whose identity is empty.
(define (compiler-load-module-place [module : (& str)]) : String
  (if (= (string.string-length module) 0)
    "the entry module"
    (str_cat.str-cat "module '" module "'")))

(define (compiler-load-unqualified-import-local-collision-message
  [collision : (& CompilerLoadUnqualifiedImportCollision)]) : String
  (str_cat.str-cat
    "compiler-load: unqualified import '"
    (& collision.name)
    "' from module '"
    (& collision.second-module)
    "' collides with the declaration of '"
    (& collision.name)
    "' in "
    (compiler-load-module-place (& collision.first-module))))

;; The import is the primary span. An import that collides with the importing
;; module's own declaration also labels that declaration when the parser
;; recorded its span.
(define (compiler-load-unqualified-import-collision-result
  [pool : (& pool ast.AstExprNodePoolState)]
  [collision : CompilerLoadUnqualifiedImportCollision]
  [path : String]
  [import-span : ast.AstSourceSpan]
  [decls : (& decls ast.AstDeclList)]
  [paths : (& paths ast.AstDeclPathList)]) : ResultCompilerLoadAliasCheck
  (if (< collision.local-index 0)
    (let
      [message : String
        (compiler-load-unqualified-import-collision-message (& collision))]
      (Err
        (box
          (cdiag.compiler-diagnostic-load
            AmbiguousImport
            (cdiag.compiler-diagnostic-from-ast-span path import-span message)))))
    (compiler-load-labelled-collision
      pool
      decls
      paths
      path
      import-span
      (compiler-load-unqualified-import-local-collision-message (& collision))
      "alias the import with `as`, rename the declaration, or import the module and use qualified access"
      collision.local-index
      (str_cat.str-cat "'" collision.name "' is declared here"))))

;; An import collision at SPAN of PATH that also labels declaration OTHER,
;; unless that is the same place or the parser did not record it.
(define (compiler-load-labelled-collision
  [pool : (& pool ast.AstExprNodePoolState)]
  [decls : (& decls ast.AstDeclList)]
  [paths : (& paths ast.AstDeclPathList)]
  [path : String]
  [span : ast.AstSourceSpan]
  [message : String]
  [help : String]
  [other : i64]
  [label : String]) : ResultCompilerLoadAliasCheck
  (let
    [other-path : String
      (ast.ast-decl-path-list-get paths other (string.copy (& path)))]
    [diag : cdiag.CompilerDiagnostic
      (cdiag.compiler-diagnostic-with-help
        (&
          (cdiag.compiler-diagnostic-load
            AmbiguousImport
            (cdiag.compiler-diagnostic-from-ast-span
              (string.copy (& path))
              span
              message)))
        help)]
    (match (parser.compiler-parse-decl-span pool decls other)
      [(Some found)
        (unless
          (and (string.eq path other-path) (ast.ast-source-span-eq? span found))
          (set!
            diag
            (cdiag.compiler-diagnostic-with-secondary
              (& diag)
              (cdiag.CompilerDiagnosticSpan
                other-path
                (ast.ast-source-span-start-line found)
                (ast.ast-source-span-start-col found)
                (ast.ast-source-span-end-line found)
                (ast.ast-source-span-end-col found))
              (CompilerDiagnosticSomeString label))))]
      [(None) unit])
    (Err (box diag))))

(defenum CompilerLoadSelectedImportPolicy
  (ImportCollisionsOnly)
  (PendingSelectedImports)
  (CompleteSelectedImports))

(define (compiler-load-check-unqualified-imports
  [fallback-path : String]
  [decls : (& ast.AstDeclList)]
  [paths : (& paths ast.AstDeclPathList)]
  [selected-policy : CompilerLoadSelectedImportPolicy]) : ResultCompilerLoadAliasCheck
  (compiler-load-check-unqualified-imports-in-pool
    (& (ast.ast-node-pool-state-capture))
    fallback-path
    decls
    paths
    selected-policy))

(define (compiler-load-check-unqualified-imports-in-pool
  [pool : (& pool ast.AstExprNodePoolState)]
  [fallback-path : String]
  [decls : (& ast.AstDeclList)]
  [paths : (& paths ast.AstDeclPathList)]
  [selected-policy : CompilerLoadSelectedImportPolicy]) : ResultCompilerLoadAliasCheck
  (let
    [state : CompilerLoadUnqualifiedImportState
      (CompilerLoadUnqualifiedImportState
        (load_i64_i64_map.with-capacity 64)
        (load_i64_i64_map.with-capacity 64)
        (load_i64_i64_map.with-capacity 64))]
    [cur-module : i64 cbi.compiler-builtin-id-fix-empty]
    [count : i64 (ast.ast-decl-list-len decls)]
    (compiler-load-unqualified-import-note-locals (&mut state) decls)
    (for [index (iterator.range 0 count)]
      (let
        [decl (ast.ast-decl-list-ref-borrowed decls index)]
        (match decl
          [(Module next-module) (set! cur-module next-module)]
          [(Import _ (Spec (ModuleAll) _ (Some source-module) _ span))
            (match (compiler-load-unqualified-import-note-names
              (&mut state)
              cur-module
              source-module
              (& (compiler-load-module-names decls source-module))
              -1)
              [(Ok) unit]
              [(Collision collision)
                (return
                  (compiler-load-unqualified-import-collision-result
                    pool
                    collision
                    (ast.ast-decl-path-list-get paths index fallback-path)
                    (deref span)
                    decls
                    paths))])]
          [(Import
            _
            (Spec
              (ModuleItem source-item)
              _
              (Some source-module)
              (Some alias)
              span))
            (when
              (match selected-policy
                [(ImportCollisionsOnly) false]
                [(PendingSelectedImports)
                  (not
                    (compiler-load-selected-item-present-or-pending?
                      (& (ast.AstImportKind.ModuleItem source-item))
                      (Some source-module)
                      decls))]
                [(CompleteSelectedImports)
                  (not
                    (compiler-load-selected-item-present?
                      (& (ast.AstImportKind.ModuleItem source-item))
                      (Some source-module)
                      decls))])
              (return
                (Err
                  (box
                    (cdiag.compiler-diagnostic-load
                      SelectedItem
                      (cdiag.compiler-diagnostic-from-ast-span
                        (ast.ast-decl-path-list-get paths index fallback-path)
                        (deref span)
                        (compiler-load-missing-selected-item-message
                          (ci.intern-str source-module)
                          (& (ast.AstImportKind.ModuleItem source-item)))))))))
            (match (compiler-load-unqualified-import-note
              (&mut state)
              cur-module
              alias
              source-module
              source-item
              -1)
              [(Ok) unit]
              [(Collision collision)
                (return
                  (compiler-load-unqualified-import-collision-result
                    pool
                    collision
                    (ast.ast-decl-path-list-get paths index fallback-path)
                    (deref span)
                    decls
                    paths))])]
          [_ unit])))
    (Ok)))

;; Loading checks namespace collisions while declarations may still contain
;; generators. Only the completed expansion can require every selected item to
;; be present in the final declaration view, including previously loaded modules.
(define (compiler-load-check-unqualified-import-collisions
  [fallback-path : String]
  [decls : (& ast.AstDeclList)]
  [paths : (& paths ast.AstDeclPathList)]) : ResultCompilerLoadAliasCheck
  (compiler-load-check-unqualified-imports
    fallback-path
    decls
    paths
    ImportCollisionsOnly))

;; Marks an import that a declaration macro's output added: the row that
;; replaces a generated import has no generated metadata.
(define compiler-load-output-import-marker : i64
  1)

;; Whether a declaration macro's output added DECL to its module. The body a
;; module macro generates has another key: it is that module's own source.
(define (compiler-load-output-decl? [decl : (& ast.AstDecl)]) : bool
  (match (ast.ast-decl-generated-meta-ref decl)
    [(Some _ _ _ key) (string.is-string-prefix-at key "decls:" 0)]
    [(No)
      (and
        (ast.ast-decl-unwrapped-import? decl)
        (= (ast.ast-decl-markers decl) compiler-load-output-import-marker))]))

;; The module that DECL imports flat, as `(import (macro args))` does, or -1.
(define (compiler-load-flat-import-target [decl : (& ast.AstDecl)]) : i64
  (match decl
    [(Import _ (Spec (Module) _ (Some target) (Some alias) _))
      (if (= alias cbi.compiler-builtin-id-fix-empty)
        target
        -1)]
    [_ -1]))

;; The names that DECL, a row of macro output, binds in its module.
(define (compiler-load-output-names
  [decls : (& decls ast.AstDeclList)]
  [decl : (& ast.AstDecl)]) : load_names.Vec
  (let
    [names : load_names.Vec (load_names.new)]
    [flat : i64 (compiler-load-flat-import-target decl)]
    (match (ast.ast-decl-unwrapped-ref decl)
      [(Import _ (Spec (ModuleItem item) _ (Some source) (Some alias) _))
        (let
          [items : load_names.Vec (compiler-load-module-names decls source)]
          (for [bound (& items)]
            (when
              (= bound.name item)
              (load_names.push-ref!
                (&mut names)
                (CompilerLoadBoundName alias bound.spaces)))))]
      [(Import _ (Spec (ModuleAll) _ (Some source) _ _))
        (set! names (compiler-load-module-names decls source))]
      [(Import _ _)
        (when (>= flat 0) (set! names (compiler-load-module-names decls flat)))]
      [_ (compiler-load-push-declared-names! (&mut names) decl)])
    names))

;; Check macro output against row FLAT, a flat import in MODULE, or against the
;; prelude's macros when FLAT is -1. Flat imports may overlap (SPEC 3.7).
(define (compiler-load-check-output-against
  [decls : (& decls ast.AstDeclList)]
  [paths : (& paths ast.AstDeclPathList)]
  [module : i64]
  [flat : i64]) : ResultCompilerLoadAliasCheck
  (let
    [prelude? : bool (< flat 0)]
    [source : i64
      (if prelude?
        cbi.compiler-builtin-id-core-macros-module
        (compiler-load-flat-import-target
          (ast.ast-decl-list-ref-borrowed decls flat)))]
    [spaces : i64
      (if prelude?
        4
        3)]
    [taken : load_names.Vec (compiler-load-module-names decls source)]
    [owner : i64 cbi.compiler-builtin-id-fix-empty]
    (for [row (iterator.range 0 (ast.ast-decl-list-len decls))]
      (let
        [decl (ast.ast-decl-list-ref-borrowed decls row)]
        (match decl
          [(Module next) (set! owner next)]
          [_ unit])
        (when
          (and
            (compiler-load-output-decl? decl)
            (or
              prelude?
              (and
                (= owner module)
                (< (compiler-load-flat-import-target decl) 0))))
          (let
            [names : load_names.Vec (compiler-load-output-names decls decl)]
            (for [bound (& names)]
              (for [other (& taken)]
                (when
                  (and
                    (= bound.name other.name)
                    (!= (bit-and spaces (bit-and bound.spaces other.spaces)) 0))
                  (return
                    (compiler-load-output-collision
                      decls
                      paths
                      (ci.intern-str bound.name)
                      (compiler-load-module-place (& (ci.intern-str owner)))
                      (ci.intern-str source)
                      flat
                      row)))))))))
    (Ok)))

(define (compiler-load-output-collision
  [decls : (& decls ast.AstDeclList)]
  [paths : (& paths ast.AstDeclPathList)]
  [name : String]
  [place : String]
  [source : String]
  [flat : i64]
  [row : i64]) : ResultCompilerLoadAliasCheck
  (let
    [pool : ast.AstExprNodePoolState (ast.ast-node-pool-state-capture)]
    [prelude? : bool (< flat 0)]
    [primary : i64
      (if prelude?
        row
        flat)]
    (compiler-load-labelled-collision
      (& pool)
      decls
      paths
      (ast.ast-decl-path-list-get paths primary "")
      (match (parser.compiler-parse-decl-span (& pool) decls primary)
        [(Some span) span]
        [(None) (ast.ast-source-span 1 1 1 1)])
      (str_cat.str-cat
        "compiler-load: a macro's output binds '"
        (& name)
        "' in "
        place
        ", where "
        (if prelude?
          "it is a prelude macro"
          (str_cat.str-cat
            "the unqualified import of '"
            source
            "' already binds it")))
      (if prelude?
        "use another name; only the source itself may replace a prelude macro"
        "use another name, or import the generated module as `(import (macro args) as alias)`")
      row
      (str_cat.str-cat "a macro's output binds '" name "' here"))))

;; A name means what its module binds when a macro reads it, so a macro's
;; output may not rebind one that already has a meaning there: a name a flat
;; generated import `(import (macro args))` binds, or a prelude macro (#12652).
;; Declarations in the source are known from the start and shadow both.
(define (compiler-load-check-output-bindings
  [decls : (& decls ast.AstDeclList)]
  [paths : (& paths ast.AstDeclPathList)]) : ResultCompilerLoadAliasCheck
  (let
    [count : i64 (ast.ast-decl-list-len decls)]
    [module : i64 cbi.compiler-builtin-id-fix-empty]
    [first : i64 0]
    (while (and
      (< first count)
      (not
        (compiler-load-output-decl?
          (ast.ast-decl-list-ref-borrowed decls first))))
      (+= first 1))
    (when (= first count) (return (Ok)))
    (try (compiler-load-check-output-against decls paths module -1))
    (for [row (iterator.range 0 count)]
      (match (ast.ast-decl-list-ref-borrowed decls row)
        [(Module next) (set! module next)]
        [(Import _ (Spec (Module) _ (Some _) (Some alias) _))
          (when
            (= alias cbi.compiler-builtin-id-fix-empty)
            (try (compiler-load-check-output-against decls paths module row)))]
        [_ unit]))
    (Ok)))

(define (compiler-load-check-expanded-unqualified-imports
  [fallback-path : String]
  [decls : (& ast.AstDeclList)]
  [paths : (& ast.AstDeclPathList)]) : ResultCompilerLoadAliasCheck
  (try
    (compiler-load-check-unqualified-imports
      fallback-path
      decls
      paths
      CompleteSelectedImports))
  (compiler-load-check-output-bindings decls paths))

(define (compiler-load-session-state-surface-summary-owner-arena
  [state : (& state CompilerLoadSessionState)]) : i64
  (array-ref (compiler-load-session-data state).surface-summary-owner-arena 0))

(define (compiler-load-session-state-surface-summary-owner-arena-ensure!
  [state : (& state CompilerLoadSessionState)]) : i64
  (let
    [owner : i64
      (compiler-load-session-state-surface-summary-owner-arena (& state))]
    (if (> owner 0)
      owner
      (let
        [fresh : i64 (compiler-load-cache-arena-make)]
        (owned_view.compiler-owned-cell-set!
          (compiler-load-session-data state).surface-summary-owner-arena
          0
          fresh)
        fresh))))

;; Moves whenever a surface-summary list loses or reorders entries: a reset or
;; a source removal. An append keeps every earlier summary at its physical
;; index, so it changes only the count. Readers that index summaries by
;; position (the typechecker's macro surface index) rebuild when this moves.
;; It is process-wide and only ever grows, so a reader that also keys on its
;; session and count never mistakes one list for another.
(define compiler-load-surface-summaries-epoch : i64
  0)

(define (compiler-load-surface-summaries-epoch-bump!) : unit
  (+= compiler-load-surface-summaries-epoch 1))

(define (compiler-load-surface-summaries-epoch-value) : i64
  compiler-load-surface-summaries-epoch)

;; The owner arena of the active load session, which identifies it.
(define (compiler-load-active-session-owner-arena) : i64
  (compiler-load-session-data compiler-load-active-session-state).owner-arena)

(define (compiler-load-session-state-surface-summaries-reset!
  [state : (& state CompilerLoadSessionState)]) : unit
  (compiler-load-clear! state)
  (set! (array-ref (compiler-load-session-data state).entry-sources 0) 0)
  (set! (array-ref (compiler-load-session-data state).file-modules 0) 0))

(define (compiler-load-clear! [state : (& state CompilerLoadSessionState)]) : unit
  (compiler-load-surface-summaries-epoch-bump!)
  (let
    [payload-owner : i64
      (compiler-load-session-state-surface-summary-owner-arena (& state))]
    ;; Unpublish every summary before retiring the payload arena. Rebuild the
    ;; empty descriptor in the stable session owner so the state never keeps
    ;; a handle into the destroyed generation between batch entries.
    (in-arena
      (unsafe
        (arena.from-raw-handle (compiler-load-session-data state).owner-arena))
      (owned_view.compiler-owned-cell-set!
        (compiler-load-session-data state).surface-summaries
        0
        (compiler-load-surface-summary-list-empty))
      (owned_view.compiler-owned-cell-set!
        (compiler-load-session-data state).lazy-import-skip-record-count
        0
        0)
      (owned_view.compiler-owned-cell-set!
        (compiler-load-session-data state).deferred-imports
        0
        (compiler-load-deferred-import-list-empty))
      (owned_view.compiler-owned-cell-set!
        (compiler-load-session-data state).reflection-observable
        0
        false))
    (owned_view.compiler-owned-cell-set!
      (compiler-load-session-data state).surface-summary-owner-arena
      0
      0)
    (when
      (> payload-owner 0)
      (if (= (arena.tl_arena_current) payload-owner)
        (unsafe
          (arena.tl_arena_set (compiler-load-session-data state).owner-arena))
        unit)
      (compiler-load-cache-arena-destroy! payload-owner))))

(define (compiler-load-surface-summaries-reset!) : unit
  (compiler-load-session-state-surface-summaries-reset!
    (& compiler-load-active-session-state)))

(define (compiler-load-session-state-surface-summary-load-enter!
  [state : (& CompilerLoadSessionState)]) : unit
  (let
    [depth : i64
      (array-ref
        (compiler-load-session-data state).surface-summary-load-depth
        0)]
    (if (= depth 0)
      (compiler-load-clear! state)
      unit)
    (owned_view.compiler-owned-cell-set!
      (compiler-load-session-data state).surface-summary-load-depth
      0
      (+ depth 1))))

(define (compiler-load-surface-summary-load-enter!) : unit
  (compiler-load-session-state-surface-summary-load-enter!
    (& compiler-load-active-session-state)))

(define (compiler-load-session-state-surface-summary-load-exit!
  [state : (& CompilerLoadSessionState)]) : unit
  (let
    [next : i64
      (-
        (array-ref
          (compiler-load-session-data state).surface-summary-load-depth
          0)
        1)]
    (owned_view.compiler-owned-cell-set!
      (compiler-load-session-data state).surface-summary-load-depth
      0
      next)))

(define (compiler-load-surface-summary-load-exit!) : unit
  (compiler-load-session-state-surface-summary-load-exit!
    (& compiler-load-active-session-state)))

;; Partial loads (#7906). A walker that recovers from an independent failure
;; reports it here and keeps returning `Ok`; the depth-0 program frame turns a
;; non-empty buffer into `Err` with its last diagnostic. A module that loaded
;; incompletely may keep its path-dedup bit and surface summary: the bits live
;; in the `seen` env dropped with that `Err`, and summaries reset at the next
;; depth-0 load.
(define (compiler-load-session-state-partial-count
  [state : (& CompilerLoadSessionState)]) : i64
  (cdiag.compiler-diagnostic-list-count
    (&
      (owned_view.compiler-owned-element-view
        (compiler-load-session-data state).partial-diagnostics
        0))))

(define (compiler-load-session-state-partial-report!
  [state : (& CompilerLoadSessionState)]
  [diag : cdiag.CompilerDiagnostic])
  (:cold) : unit
  (let
    [diagnostics : cdiag.CompilerDiagnosticList
      (owned_view.compiler-owned-element-view
        (compiler-load-session-data state).partial-diagnostics
        0)]
    (cdiag.compiler-diagnostic-list-push! (&mut diagnostics) diag)
    (owned_view.compiler-owned-cell-set!
      (compiler-load-session-data state).partial-diagnostics
      0
      diagnostics)))

;; A module reached twice (a diamond, or a re-parse of a module whose earlier
;; load was incomplete) reports each failure once.
(define (compiler-load-partial-diagnostic-same?
  [left : (& cdiag.CompilerDiagnostic)]
  [right : (& cdiag.CompilerDiagnostic)])
  (:cold) : bool
  (and
    (cdiag.compiler-diagnostic-span-eq? (& left.primary) (& right.primary))
    (cdiag.compiler-diagnostic-maybe-string-eq? (& left.code) (& right.code))
    (string.eq left.message right.message)))

(define (compiler-load-partial-diagnostics-dedup
  [diagnostics : (& cdiag.CompilerDiagnosticList)])
  (:cold) : cdiag.CompilerDiagnosticList
  (let
    [out : cdiag.CompilerDiagnosticList (cdiag.compiler-diagnostic-list-empty)]
    (for [index (iterator.range 0 diagnostics.len)]
      (let
        [diag : cdiag.CompilerDiagnostic
          (cdiag.compiler-diagnostic-list-get diagnostics index)]
        (when
          (not
            (any? [kept (iterator.range 0 out.len)]
              (compiler-load-partial-diagnostic-same?
                (& (cdiag.compiler-diagnostic-list-get (& out) kept))
                (& diag))))
          (cdiag.compiler-diagnostic-list-push! (&mut out) diag))))
    out))

;; Both lists are rebuilt in the stable session owner: a load's arena may be
;; retired before the next load reports, and the state must never keep a
;; handle into a destroyed generation.
(define (compiler-load-session-state-partial-store!
  [state : (& CompilerLoadSessionState)]
  [kept : (& cdiag.CompilerDiagnosticList)])
  (:cold) : unit
  (in-arena
    (unsafe
      (arena.from-raw-handle (compiler-load-session-data state).owner-arena))
    (let
      [copy : cdiag.CompilerDiagnosticList
        (cdiag.compiler-diagnostic-list-empty)]
      (for [index (iterator.range 0 kept.len)]
        (cdiag.compiler-diagnostic-list-push!
          (&mut copy)
          (cdiag.compiler-diagnostic-copy-ref
            (& (cdiag.compiler-diagnostic-list-get kept index)))))
      (owned_view.compiler-owned-cell-set!
        (compiler-load-session-data state).partial-diagnostics
        0
        (cdiag.compiler-diagnostic-list-empty))
      (owned_view.compiler-owned-cell-set!
        (compiler-load-session-data state).load-diagnostics
        0
        copy))))

;; Ends a depth-0 program load that reported failures. The load fails with the
;; last deduplicated diagnostic, or with its fatal error appended after them;
;; the whole list is kept until a consumer takes it.
(define (compiler-load-session-state-partial-finish
  [state : (& CompilerLoadSessionState)]
  [loaded : ResultCompilerLoadWithPaths])
  (:cold) : ResultCompilerLoadWithPaths
  (let
    [diagnostics : cdiag.CompilerDiagnosticList
      (compiler-load-partial-diagnostics-dedup
        (&
          (owned_view.compiler-owned-element-view
            (compiler-load-session-data state).partial-diagnostics
            0)))]
    [result : ResultCompilerLoadWithPaths
      (match loaded
        [(Ok _ _ _ _)
          (Err
            (box
              (cdiag.compiler-diagnostic-list-get
                (& diagnostics)
                (- diagnostics.len 1))))]
        [(Err diag)
          (unless
            (compiler-load-partial-diagnostic-same?
              (&
                (cdiag.compiler-diagnostic-list-get
                  (& diagnostics)
                  (- diagnostics.len 1)))
              (__tl-box-place diag))
            (cdiag.compiler-diagnostic-list-push!
              (&mut diagnostics)
              (cdiag.compiler-diagnostic-copy-ref (__tl-box-place diag))))
          (Err diag)])]
    (compiler-load-session-state-partial-store! state (& diagnostics))
    result))

;; The depth-0 program frame's result: a load that reported failures fails.
;; The programs the load parsed are dropped with its frame.
(define (compiler-load-session-state-partial-load-exit
  [state : (& CompilerLoadSessionState)]
  [loaded : ResultCompilerLoadWithPaths]) : ResultCompilerLoadWithPaths
  (compiler-load-session-state-parsed-programs-clear! state)
  (if (> (compiler-load-session-state-partial-count state) 0)
    (compiler-load-session-state-partial-finish state loaded)
    loaded))

;; Takes the failures of the session's last partial load when `diag` -- the
;; diagnostic a load just failed with -- is the last of them, in traversal
;; order without duplicates; otherwise `diag` alone, since that list belongs
;; to an earlier load nobody took it from. Either way the kept list is gone.
(define (compiler-load-session-take-load-diagnostics
  [state : (& CompilerLoadSessionState)]
  [diag : (& cdiag.CompilerDiagnostic)])
  (:cold) : cdiag.CompilerDiagnosticList
  (let
    [kept : cdiag.CompilerDiagnosticList
      (owned_view.compiler-owned-element-view
        (compiler-load-session-data state).load-diagnostics
        0)]
    [taken : cdiag.CompilerDiagnosticList
      (if (and
        (> kept.len 0)
        (compiler-load-partial-diagnostic-same?
          (& (cdiag.compiler-diagnostic-list-get (& kept) (- kept.len 1)))
          diag))
        kept
        (cdiag.compiler-diagnostic-list-single
          (cdiag.clone-compiler-diagnostic diag)))]
    (owned_view.compiler-owned-cell-set!
      (compiler-load-session-data state).load-diagnostics
      0
      (cdiag.compiler-diagnostic-list-empty))
    taken))

;; Reports an unresolved or unreadable import at the import form; the
;; importer's walk then continues.
(define (compiler-load-session-state-partial-report-import!
  [state : (& CompilerLoadSessionState)]
  [importer-path : (& str)]
  [span : ast.AstSourceSpan]
  [kind : cdiag.CompilerLoadKind]
  [message : String])
  (:cold) : unit
  (compiler-load-session-state-partial-report!
    state
    (cdiag.compiler-diagnostic-load
      kind
      (cdiag.compiler-diagnostic-from-ast-span
        (string.copy importer-path)
        span
        message))))

;; A failure reported below an import carries that import form as an
;; "imported here" span, as a failure returned through it does.
(define (compiler-load-session-state-partial-imported-here
  [loaded : ResultCompilerLoadWithPaths]
  [state : (& CompilerLoadSessionState)]
  [mark : i64]
  [importer-path : (& str)]
  [span : (& ast.AstSourceSpan)]) : ResultCompilerLoadWithPaths
  (when
    (> (compiler-load-session-state-partial-count state) mark)
    (compiler-load-session-state-partial-label-import!
      state
      mark
      importer-path
      (ast.clone-ast-source-span span)))
  loaded)

(define (compiler-load-session-state-partial-label-import!
  [state : (& CompilerLoadSessionState)]
  [mark : i64]
  [importer-path : (& str)]
  [span : ast.AstSourceSpan])
  (:cold) : unit
  (let
    [diagnostics : cdiag.CompilerDiagnosticList
      (owned_view.compiler-owned-element-view
        (compiler-load-session-data state).partial-diagnostics
        0)]
    [origin : cdiag.CompilerDiagnosticSpan
      (cdiag.compiler-diagnostic-primary-span
        (&
          (cdiag.compiler-diagnostic-from-ast-span
            (string.copy importer-path)
            span
            "")))]
    [label : cdiag.CompilerDiagnosticMaybeString
      (cdiag.CompilerDiagnosticSomeString "imported here")]
    [labeled : cdiag.CompilerDiagnosticList
      (cdiag.compiler-diagnostic-list-empty)]
    (for [index (iterator.range 0 diagnostics.len)]
      (let
        [diag : cdiag.CompilerDiagnostic
          (cdiag.compiler-diagnostic-list-get (& diagnostics) index)]
        (cdiag.compiler-diagnostic-list-push!
          (&mut labeled)
          (if (< index mark)
            diag
            (cdiag.compiler-diagnostic-with-secondary-if-new
              diag
              (& origin)
              (& label))))))
    (owned_view.compiler-owned-cell-set!
      (compiler-load-session-data state).partial-diagnostics
      0
      labeled)))

;; An import whose load failed because its source exists neither on disk nor
;; in the embedded stdlib is reported at the import form, and true is
;; returned so the importer's walk continues. `skip` keeps the failure fatal.
(define (compiler-load-session-state-partial-report-missing-import?
  [state : (& CompilerLoadSessionState)]
  [skip : bool]
  [importer-path : (& str)]
  [span : ast.AstSourceSpan]
  [resolved : (& str)])
  (:cold) : bool
  (if (or
    skip
    (compiler-load-module-source-on-disk-with-state? state resolved)
    (match (compiler-load-embedded-stdlib-source-for-path
      (& (string.copy resolved)))
      [(CompilerEmbeddedStdlibSomeSource _) true]
      [(CompilerEmbeddedStdlibNoSource) false]))
    false
    (begin
      (compiler-load-session-state-partial-report-import!
        state
        importer-path
        span
        SourceRead
        (compiler-load-cannot-read-message resolved))
      true)))

;; A file whose fast parse failed is parsed again with the recovery parser,
;; within the ordinary error budget. Malformed top-level forms are reported and
;; dropped and the module is kept as incomplete. The recovered program is never
;; cached. When the recovery parse finds nothing to report, the original
;; failure stands.
(define (compiler-load-session-state-recover-source-program
  [state : (& CompilerLoadSessionState)]
  [path : (& str)]
  [source : (& str)]
  [failure : (Box cdiag.CompilerDiagnostic)]
  [cfgs : sym_i64_env.SymI64Env]
  [pools : ast.AstNodePoolContext]
  [stdlib-text? : bool])
  (:cold) : parser.ResultAstProgramDiagnostic
  (let
    [recovered : parser.ResultAstProgramRecovery
      (parser.parse-ast-source-recovery-diagnostic-with-cfg-and-pools
        (string.copy path)
        source
        (if stdlib-text?
          cfgs
          (compiler-load-source-parse-cfgs state path cfgs))
        pools
        (compiler-load-session-invocation-paths-ref state).max-errors)]
    [program-diagnostics : (Tuple ast.AstProgram cdiag.CompilerDiagnosticList)
      (match recovered
        [(Parsed program diagnostics) (tuple program (deref diagnostics))]
        [(Fatal diagnostics)
          (tuple (ast.ast-program (ast.ast-decl-list-new)) (deref diagnostics))])]
    [diagnostics : cdiag.CompilerDiagnosticList
      (tuple-ref program-diagnostics 1)]
    (if (= diagnostics.len 0)
      (Err failure)
      (begin
        (for [index (iterator.range 0 diagnostics.len)]
          (compiler-load-session-state-partial-report!
            state
            (cdiag.compiler-diagnostic-list-get (& diagnostics) index)))
        (Ok (tuple-ref program-diagnostics 0))))))

(define (compiler-load-session-state-recover-file-program
  [state : (& CompilerLoadSessionState)]
  [path : (& str)]
  [failure : (Box cdiag.CompilerDiagnostic)]
  [cfgs : sym_i64_env.SymI64Env]
  [pools : ast.AstNodePoolContext])
  (:cold) : parser.ResultAstProgramDiagnostic
  (match (compiler-load-session-state-try-read-source-text state path)
    [(OkIoString source)
      (compiler-load-session-state-recover-source-program
        state
        path
        (& source)
        failure
        cfgs
        pools
        false)]
    [(ErrIoString _) (Err failure)]))

(define (compiler-load-session-state-surface-summaries
  [state : (& state CompilerLoadSessionState)]) : CompilerLoadSurfaceSummaryList
  (owned_view.compiler-owned-element-view
    (compiler-load-session-data state).surface-summaries
    0))

(define (compiler-load-surface-summaries) : CompilerLoadSurfaceSummaryList
  (compiler-load-session-state-surface-summaries
    (& compiler-load-active-session-state)))

(define (compiler-load-session-state-lazy-import-skip-count
  [state : (& state CompilerLoadSessionState)]) : i64
  (array-ref (compiler-load-session-data state).lazy-import-skip-record-count 0))

(define (compiler-load-session-state-lazy-import-record-skip!
  [state : (& CompilerLoadSessionState)]) : unit
  (owned_view.compiler-owned-cell-set!
    (compiler-load-session-data state).lazy-import-skip-record-count
    0
    (+ (compiler-load-session-state-lazy-import-skip-count state) 1)))

(define (compiler-load-session-state-reflection-observable?
  [state : (& CompilerLoadSessionState)]) : bool
  (array-ref (compiler-load-session-data state).reflection-observable 0))

(define (compiler-load-session-state-note-reflection-observable!
  [state : (& CompilerLoadSessionState)]) : unit
  (owned_view.compiler-owned-cell-set!
    (compiler-load-session-data state).reflection-observable
    0
    true))

(define (compiler-load-session-state-deferred-import-record!
  [state : (& CompilerLoadSessionState)]
  [package? : bool]
  [resolved : (& str)]
  [resolved-id : i64]
  [import-path : (& str)]
  [expected-module : ast.AstMaybeModuleName]
  [import-root : (& str)]
  [cfgs : sym_i64_env.SymI64Env]
  [importer-source-module : (& str)]
  [importer-source-module-id : i64]
  [manifest-dir : (& str)]
  [source-root : (& str)]
  [fallback : (& str)]
  [source-fallback : (& str)]
  [source-fallback-id-hint : i64]) : unit
  (let
    [owner : i64
      (compiler-load-session-state-surface-summary-owner-arena-ensure! state)]
    (in-arena
      (unsafe
        (arena.from-raw-handle owner))
      (let
        [cell : CompilerLoadDeferredImportList
          (owned_view.compiler-owned-element-view
            (compiler-load-session-data state).deferred-imports
            0)]
        [old-len : i64 cell.len]
        [slots : (__tl_dyn-array CompilerLoadDeferredImport)
          (if (< old-len (array-length cell.slots))
            cell.slots
            (let
              [capacity : i64
                (if (< (array-length cell.slots) 4)
                  4
                  (* (array-length cell.slots) 2))]
              [bigger : (__tl_dyn-array CompilerLoadDeferredImport)
                (__tl_make-array CompilerLoadDeferredImport capacity)]
              (for [index (iterator.range 0 old-len)]
                (set!
                  (array-ref bigger index)
                  (clone-compiler-load-deferred-import
                    (& (array-ref cell.slots index)))))
              bigger))]
        (set!
          (array-ref slots old-len)
          (CompilerLoadDeferredImport
            package?
            (string.copy resolved)
            resolved-id
            (string.copy import-path)
            expected-module
            (string.copy import-root)
            cfgs
            (string.copy importer-source-module)
            importer-source-module-id
            (string.copy manifest-dir)
            (string.copy source-root)
            (string.copy fallback)
            (string.copy source-fallback)
            source-fallback-id-hint))
        (owned_view.compiler-owned-cell-set!
          (compiler-load-session-data state).deferred-imports
          0
          (CompilerLoadDeferredImportList slots (+ old-len 1)))))))

(define (compiler-load-reflection-trigger-name? [name-id : i64]) : bool
  (let
    [leaf-id : i64 (ci.intern-dotted-final-id name-id)]
    (if (< leaf-id 0)
      false
      (let
        [text : String (ci.intern-str leaf-id)]
        (or
          (string.eq (& text) "module-value?")
          (string.eq (& text) "module-value-type")
          (string.eq (& text) "module-value-expr")
          (string.eq (& text) "module-export-macro?")
          (string.eq (& text) "module-hook")
          (string.eq (& text) "import")
          (string.eq (& text) "defmacro"))))))

(defmacro (compiler-load-reflection-child-hook
  [state : Expr]
  [bases : Expr]
  [node-id : Expr]) : Expr
  `(compiler-load-expr-note-reflections ,state ,bases ,node-id))

(defmacro (compiler-load-reflection-child-unit
  [_state : Expr]
  [_bases : Expr]
  [_ignored : Expr]) : Expr
  `unit)

(define (compiler-load-expr-note-reflections
  [state : (& CompilerLoadSessionState)]
  [bases : i64]
  [node-id : i64]) : unit
  (unless
    (compiler-load-session-state-reflection-observable? state)
    (let
      [node : ast.AstExpr
        (ast.ast-expr-segment-bases-get-unspanned bases node-id)]
      (match (& node)
        [(Call func-id _)
          (let
            [func : ast.AstExpr
              (ast.ast-expr-segment-bases-get-unspanned bases func-id)]
            (match (& func)
              [(Var name-id)
                (when
                  (compiler-load-reflection-trigger-name? name-id)
                  (compiler-load-session-state-note-reflection-observable!
                    state))]
              [_ unit]))]
        [_ unit])
      (unless
        (compiler-load-session-state-reflection-observable? state)
        (ast.ast-expr-for-each-child
          node
          compiler-load-reflection-child-hook
          compiler-load-reflection-child-unit
          compiler-load-reflection-child-unit
          compiler-load-reflection-child-unit
          state
          bases)))))

(define (compiler-load-decl-list-note-reflections!
  [state : (& CompilerLoadSessionState)]
  [bases : i64]
  [decls : (& ast.AstDeclList)]) : unit
  (for [index (iterator.range 0 (ast.ast-decl-list-len decls))]
    (unless
      (compiler-load-session-state-reflection-observable? state)
      (match (ast.ast-decl-unwrapped-ref
        (ast.ast-decl-list-ref-borrowed decls index))
        [(ModuleBody _ body-box)
          (compiler-load-decl-list-note-reflections!
            state
            bases
            (& (deref body-box)))]
        [(or (Def _ _ _ body) (DefFn _ _ _ _ body _) (DefMacro _ _ _ _ body)
             (Test _ body _ _))
          (compiler-load-expr-note-reflections state bases body)]
        [(Import _ (Spec (Macro info) _ _ _ _))
          (compiler-load-expr-note-reflections state bases info.call)]
        [(Import _ (Spec (MacroDecls info) _ _ _ _))
          (compiler-load-expr-note-reflections state bases info.call)]
        [_ unit]))))

(define (compiler-load-session-state-note-program-reflection!
  [state : (& CompilerLoadSessionState)]
  [path : (& str)]
  [bases : i64]
  [program : (& program ast.AstProgram)]) : unit
  (when
    (and
      (not (compiler-load-session-state-reflection-observable? state))
      (not (compiler-load-prelude-importer? path)))
    (match program
      [(Program decls-box)
        (compiler-load-decl-list-note-reflections!
          state
          bases
          (& (deref decls-box)))])))

(define (compiler-load-tli-facts-macro-count
  [state : (& CompilerLoadSessionState)]) : i64
  (let
    [addr : i64
      (array-ref (compiler-load-session-data state).tli-catalog-ptr 0)]
    (if (= addr 0)
      0
      (unsafe
        (ptr-read
          (int->ptr (cast addr : u64) : (Ptr CompilerLoadTliCatalogBox))).facts.macros.len))))

(define (compiler-load-session-state-note-tli-macros!
  [state : (& CompilerLoadSessionState)]
  [before : i64]) : unit
  (let
    [addr : i64
      (array-ref (compiler-load-session-data state).tli-catalog-ptr 0)]
    (when
      (!= addr 0)
      (unsafe
        (let
          [holder : CompilerLoadTliCatalogBox
            (ptr-read
              (int->ptr (cast addr : u64) : (Ptr CompilerLoadTliCatalogBox)))]
          (for [index (iterator.range before holder.facts.macros.len)]
            (let
              [entry (& (array-ref holder.facts.macros.slots index))]
              [source
                (&
                  (array-ref holder.facts.macro-sources.slots entry.source-slot))]
              [text : String (ci.intern-str source.module-id)]
              (unless
                (or
                  (string.eq (& text) "stdlib.core_macros")
                  (string.eq (& text) "stdlib.runtime"))
                (compiler-load-session-state-note-reflection-observable! state)
                (return unit)))))))))

(define (compiler-load-surface-summary-source-active?
  [summaries : (& CompilerLoadSurfaceSummaryList)]
  [source-path-id : i64]) : bool
  (for [index
    (iterator.range 0 (compiler-load-surface-summary-list-count summaries))]
    (when
      (=
        (__tl-project-field
          (compiler-load-surface-summary-list-at summaries index)
          source-path-id)
        source-path-id)
      (return true)))
  false)

(define (compiler-load-surface-summary-list-record
  [summaries : CompilerLoadSurfaceSummaryList]
  [summary : CompilerLoadSurfaceSummary]) : CompilerLoadSurfaceSummaryList
  (let
    [len : i64 (compiler-load-surface-summary-list-count summaries)]
    [slots : (__tl_dyn-array CompilerLoadSurfaceSummary) summaries.slots]
    (if (< len (array-length slots))
      unit
      (let
        [capacity : i64
          (if (= (array-length slots) 0)
            1
            (* (array-length slots) 2))]
        [bigger : (__tl_dyn-array CompilerLoadSurfaceSummary)
          (__tl_make-array CompilerLoadSurfaceSummary capacity)]
        (for [index (iterator.range 0 len)]
          (set!
            (array-ref bigger index)
            (owned_view.compiler-owned-element-view slots index)))
        (set! slots bigger)))
    (set! (array-ref slots len) summary)
    (CompilerLoadSurfaceSummaryList slots (+ len 1))))

(define (compiler-load-session-state-record-surface-summary!
  [state : (& state CompilerLoadSessionState)]
  [summary : (& CompilerLoadSurfaceSummary)]) : unit
  (if (compiler-load-surface-summary-source-active?
    (& (compiler-load-session-state-surface-summaries state))
    summary.source-path-id)
    unit
    ;; Generated imports can build summaries while macro scratch is current.
    ;; The lazy-import handoff reads them once after scratch release to distill
    ;; definition-site aliases, so own both the summary payload and the dense
    ;; list growth in the load session's resettable surface-summary arena.
    (let
      [payload-owner : i64
        (compiler-load-session-state-surface-summary-owner-arena-ensure! state)]
      (in-arena
        (unsafe
          (arena.from-raw-handle payload-owner))
        (let
          [owned : CompilerLoadSurfaceSummary
            (clone-compiler-load-surface-summary summary)]
          (owned_view.compiler-owned-cell-set!
            (compiler-load-session-data state).surface-summaries
            0
            (compiler-load-surface-summary-list-record
              (compiler-load-session-state-surface-summaries state)
              owned))))
      (compiler-load-note-file! state summary.source-path-id summary.module-id))))

(define (compiler-load-record-surface-summary!
  [summary : (& CompilerLoadSurfaceSummary)]) : unit
  (compiler-load-session-state-record-surface-summary!
    (& compiler-load-active-session-state)
    summary))

(define (compiler-load-surface-summary-find-source-in
  [summaries : (& CompilerLoadSurfaceSummaryList)]
  [source-path-id : i64]) : CompilerLoadMaybeSurfaceSummary
  (for [index
    (iterator.range 0 (compiler-load-surface-summary-list-count summaries))]
    (let
      [summary : CompilerLoadSurfaceSummary
        (compiler-load-surface-summary-list-at summaries index)]
      (when
        (= summary.source-path-id source-path-id)
        (return (CompilerLoadSomeSurfaceSummary summary)))))
  (CompilerLoadNoSurfaceSummary))

(define (compiler-load-session-state-surface-summary-find-source
  [state : (& state CompilerLoadSessionState)]
  [source-path-id : i64]) : CompilerLoadMaybeSurfaceSummary
  (compiler-load-surface-summary-find-source-in
    (& (compiler-load-session-state-surface-summaries state))
    source-path-id))

(define (compiler-load-surface-summary-find-module-in
  [summaries : (& CompilerLoadSurfaceSummaryList)]
  [module-id : i64]) : CompilerLoadMaybeSurfaceSummary
  (for [index
    (iterator.range 0 (compiler-load-surface-summary-list-count summaries))]
    (let
      [summary : CompilerLoadSurfaceSummary
        (compiler-load-surface-summary-list-at summaries index)]
      (when
        (= summary.module-id module-id)
        (return (CompilerLoadSomeSurfaceSummary summary)))))
  (CompilerLoadNoSurfaceSummary))

(define (compiler-load-session-state-surface-summary-find-module
  [state : (& state CompilerLoadSessionState)]
  [module-id : i64]) : CompilerLoadMaybeSurfaceSummary
  (compiler-load-surface-summary-find-module-in
    (& (compiler-load-session-state-surface-summaries state))
    module-id))

(define (compiler-load-surface-summary-find-module [module-id : i64]) : CompilerLoadMaybeSurfaceSummary
  (compiler-load-session-state-surface-summary-find-module
    (& compiler-load-active-session-state)
    module-id))

(define (compiler-load-session-state-surface-summary-seen-expected-module?
  [state : (& state CompilerLoadSessionState)]
  [source-path-id : i64]
  [expected-module : ast.AstMaybeModuleName]
  [seen : sym_i64_env.SymI64Env]) : bool
  ;; Each view of a stdlib module is loaded so that it is identified.
  (when
    (and
      (compiler-load-multi-view? state)
      (compiler-load-provider-path? (& (ci.intern-str source-path-id))))
    (return false))
  (match (compiler-load-session-state-surface-summary-find-source
    state
    source-path-id)
    [(CompilerLoadNoSurfaceSummary) false]
    [(CompilerLoadSomeSurfaceSummary summary)
      (and
        (match expected-module
          [(Some _)
            ;; A qualified alias requires a concrete declaration module.
            (not
              (=
                summary.declaration-module-id
                cbi.compiler-builtin-id-fix-empty))]
          [(No) summary.qualified-load])
        (sym_i64_env.sym-i64-contains-id seen summary.module-id)
        ;; Another file's module: load this one, which reports the clash.
        (match (compiler-load-check-module-holder
          state
          summary.module-id
          source-path-id
          seen
          false)
          [(Ok) true]
          [(Err _) false]))]))

(define (compiler-load-seen-expected-module-with-paths
  [state : (& CompilerLoadSessionState)]
  [path : String]
  [source-path-id : i64]
  [expected-module : ast.AstMaybeModuleName]
  [adopt-declared-module : bool]
  [seen : sym_i64_env.SymI64Env]) : ResultCompilerLoadWithPaths
  (match (compiler-load-session-state-surface-summary-find-source
    state
    source-path-id)
    [(CompilerLoadNoSurfaceSummary)
      (Ok
        (ast.ast-decl-list-new)
        (ast.ast-decl-path-list-new)
        (ast.ast-decl-module-list-new)
        seen)]
    [(CompilerLoadSomeSurfaceSummary summary)
      (let
        [module-id : i64 summary.module-id]
        (match expected-module
          [(Some expected-id)
            (when
              (and
                (not adopt-declared-module)
                summary.explicit-module
                (not (= module-id expected-id)))
              (return
                (Err
                  (box
                    (cdiag.compiler-diagnostic-load
                      ModuleIdentity
                      (cdiag.compiler-diagnostic-at-start
                        (string.copy path)
                        (str_cat.str-cat
                          "compiler-load: import expected module "
                          (ci.intern-str expected-id)
                          " but loaded "
                          (ci.intern-syntax-name-text-or
                            module-id
                            "<structural-module>"))))))))]
          [(No) unit])
        (if (match expected-module
          [(Some expected-id)
            (or adopt-declared-module (= module-id expected-id))]
          [(No) false])
          (Ok
            (ast.ast-decl-list-singleton (ast.ast-decl-module-id module-id))
            (ast.ast-decl-path-list-prepend-builder-with-owner-and-provenance-id
              path
              source-path-id
              (compiler-load-seen-prov (& seen) module-id source-path-id)
              (ast.ast-decl-path-list-new))
            (ast.ast-decl-module-cons-id
              module-id
              (& (ast.ast-decl-module-list-new)))
            seen)
          (Ok
            (ast.ast-decl-list-new)
            (ast.ast-decl-path-list-new)
            (ast.ast-decl-module-list-new)
            seen)))]))

(define (compiler-load-generated-import-source-path
  [display-path : String]
  [provenance-id : i64]) : String
  ;; Package emission projects paths for symbol ownership, but generated
  ;; imports still resolve relative to the file that invoked the macro.
  ;; Other synthetic provenance tags (`<tli-stdlib>:...`, `<generated>`,
  ;; `tli:...`) name no file; fall back to `display-path`.
  (when
    (ci.intern-renderable-id? provenance-id)
    (let
      [path : String (ci.intern-str provenance-id)]
      (when
        (or
          (compiler-load-embedded-path? (& path))
          (compiler-load-module-source-on-disk? (& path)))
        (return path))))
  display-path)

(define (compiler-load-resolved-path-id-for-generated-import-with-state
  [state : (& CompilerLoadSessionState)]
  [resolved : String]
  [expected-module : ast.AstMaybeModuleName]) : i64
  (let
    [source-path-id : i64 (compiler-load-source-path-id resolved)]
    (match (compiler-load-session-state-surface-summary-find-source
      state
      source-path-id)
      [(CompilerLoadSomeSurfaceSummary _) (return source-path-id)]
      [(CompilerLoadNoSurfaceSummary) unit]))
  (match expected-module
    [(No) (ci.intern-generated-canonical-name resolved)]
    [(Some module-id)
      (match (compiler-load-session-state-surface-summary-find-module
        state
        module-id)
        [(CompilerLoadNoSurfaceSummary)
          (ci.intern-generated-canonical-name resolved)]
        [(CompilerLoadSomeSurfaceSummary summary)
          ;; Package resolution and summary construction both retain normalized
          ;; spellings. Compare those directly: source-token IDs and generated
          ;; canonical IDs intentionally occupy different identity domains.
          (if (string.eq summary.source-path resolved)
            summary.source-path-id
            (ci.intern-generated-canonical-name resolved))])]))

;; Serial/test compatibility adapter.
(define (compiler-load-surface-summary-remove-source-in
  [summaries : CompilerLoadSurfaceSummaryList]
  [source-path-id : i64]) : CompilerLoadSurfaceSummaryList
  (let
    [len : i64 (compiler-load-surface-summary-list-count summaries)]
    [kept : i64 0]
    (for [physical-index (iterator.range 0 len)]
      (if (not
        (=
          (__tl-project-field
            (array-ref summaries.slots physical-index)
            source-path-id)
          source-path-id))
        (+= kept 1)
        unit))
    (if (= kept len)
      summaries
      (let
        [slots : (__tl_dyn-array CompilerLoadSurfaceSummary)
          (__tl_make-array CompilerLoadSurfaceSummary kept)]
        [write-index : i64 0]
        (for [read-index (iterator.range 0 len)]
          (when
            (not
              (=
                (array-ref summaries.slots read-index).source-path-id
                source-path-id))
            (set!
              (array-ref slots write-index)
              (clone-compiler-load-surface-summary
                (& (array-ref summaries.slots read-index))))
            (+= write-index 1)))
        (CompilerLoadSurfaceSummaryList slots kept)))))

(define (compiler-load-session-state-surface-summary-remove-source!
  [state : (& CompilerLoadSessionState)]
  [source-path-id : i64]) : unit
  (compiler-load-surface-summaries-epoch-bump!)
  (let
    [payload-owner : i64
      (compiler-load-session-state-surface-summary-owner-arena-ensure! state)]
    (in-arena
      (unsafe
        (arena.from-raw-handle payload-owner))
      (owned_view.compiler-owned-cell-set!
        (compiler-load-session-data state).surface-summaries
        0
        (compiler-load-surface-summary-remove-source-in
          (compiler-load-session-state-surface-summaries state)
          source-path-id)))))

(define (compiler-load-surface-summary-load-with-pools
  [load-state : (&mut CompilerLoadSessionState)]
  [path : (& str)]
  [parse-identity : CompilerLoadParseIdentity]
  [stdlib-roots : (& svec.Vec)]
  [expected-module : ast.AstMaybeModuleName]
  [import-root : (& str)]
  [cfgs : sym_i64_env.SymI64Env]
  [pools : ast.AstNodePoolContext]) : unit
  (let
    [parse-cfgs : sym_i64_env.SymI64Env cfgs]
    [source-path-id : i64 parse-identity.source-path-id]
    [fallback-id : i64 parse-identity.module-fallback-id]
    [serve : bool
      (compiler-load-session-state-parsed-programs-serve? load-state true)]
    [consumer : CompilerLoadParsedProgramConsumer
      (compiler-load-parsed-program-reader)]
    (match (if (compiler-load-module-source-on-disk-with-state? load-state path)
      (compiler-load-session-state-parse-shared
        load-state
        serve
        true
        CompilerLoadProgramFile
        path
        source-path-id
        (& "")
        parse-cfgs
        pools
        (& consumer)
        stdlib-roots)
      (match (compiler-load-embedded-stdlib-source-for-path
        (& (string.copy path)))
        [(CompilerEmbeddedStdlibSomeSource source)
          (compiler-load-session-state-parse-shared
            load-state
            serve
            true
            CompilerLoadProgramEmbedded
            path
            source-path-id
            (& source)
            parse-cfgs
            pools
            (& consumer)
            stdlib-roots)]
        [(CompilerEmbeddedStdlibNoSource)
          (parser.ResultAstProgramDiagnostic.Err
            (compiler-load-source-read-diagnostic (& path)))]))
      [(Ok program)
        (compiler-load-session-state-note-program-reflection!
          load-state
          path
          (ast.ast-node-pool-context-expr-segment-bases (& pools))
          (& program))
        (match (compiler-load-surface-summary-build
          (& (string.copy path))
          source-path-id
          import-root
          (& program)
          fallback-id
          (not (compiler-load-no-expected-module? expected-module)))
          [(Ok summary)
            (compiler-load-session-state-record-surface-summary!
              load-state
              (& summary))]
          [(Err _) unit])]
      [(Err _) unit])))

(define (compiler-load-surface-summary-parse-identity
  [load-state : (& CompilerLoadSessionState)]
  [path : (& str)]
  [source-path-id : i64]
  [stdlib-roots : (& svec.Vec)]
  [expected-module : ast.AstMaybeModuleName]) : CompilerLoadParseIdentity
  (let
    [fallback : String (compiler-load-canonical-module-id-from-path path)]
    [fallback-id : i64
      (compiler-load-module-fallback-id-for-parse (& fallback) expected-module)]
    [module-fallback : CompilerLoadModuleFallback
      (compiler-load-module-fallback-from-roots-at
        load-state
        path
        stdlib-roots
        fallback
        fallback-id)]
    (CompilerLoadParseIdentity
      source-path-id
      module-fallback.module-id
      cbi.compiler-builtin-id-fix-empty)))

(define (compiler-load-surface-summary-ensure-with-pools
  [load-state : (&mut CompilerLoadSessionState)]
  [path : (& str)]
  [source-path-id : i64]
  [stdlib-roots : (& svec.Vec)]
  [expected-module : ast.AstMaybeModuleName]
  [import-root : (& str)]
  [cfgs : sym_i64_env.SymI64Env]
  [pools : ast.AstNodePoolContext]) : unit
  (let
    [parse-identity : CompilerLoadParseIdentity
      (compiler-load-surface-summary-parse-identity
        load-state
        path
        source-path-id
        stdlib-roots
        expected-module)]
    (match (compiler-load-session-state-surface-summary-find-source
      load-state
      parse-identity.source-path-id)
      [(CompilerLoadSomeSurfaceSummary _) unit]
      [(CompilerLoadNoSurfaceSummary)
        (compiler-load-surface-summary-load-with-pools
          load-state
          path
          parse-identity
          stdlib-roots
          expected-module
          import-root
          cfgs
          pools)])))

(define (compiler-load-surface-summary-refresh-with-state-and-pools
  [load-state : (&mut CompilerLoadSessionState)]
  [path : (& str)]
  [source-path-id : i64]
  [stdlib-roots : (& svec.Vec)]
  [expected-module : ast.AstMaybeModuleName]
  [import-root : (& str)]
  [cfgs : sym_i64_env.SymI64Env]
  [pools : ast.AstNodePoolContext]) : unit
  (let
    [parse-identity : CompilerLoadParseIdentity
      (compiler-load-surface-summary-parse-identity
        load-state
        path
        source-path-id
        stdlib-roots
        expected-module)]
    (compiler-load-session-state-surface-summary-remove-source!
      load-state
      parse-identity.source-path-id)
    (compiler-load-surface-summary-load-with-pools
      load-state
      path
      parse-identity
      stdlib-roots
      expected-module
      import-root
      cfgs
      pools)))

(define (compiler-load-surface-summary-refresh-with-pools
  [path : (& str)]
  [source-path-id : i64]
  [stdlib-roots : (& svec.Vec)]
  [expected-module : ast.AstMaybeModuleName]
  [import-root : (& str)]
  [cfgs : sym_i64_env.SymI64Env]
  [pools : ast.AstNodePoolContext]) : unit
  ;; Typecheck/package compatibility path; driver-owned loading calls the
  ;; state-taking traversal functions above.
  (compiler-load-surface-summary-refresh-with-state-and-pools
    (&mut compiler-load-active-session-state)
    path
    source-path-id
    stdlib-roots
    expected-module
    import-root
    cfgs
    pools))

(define (compiler-load-surface-summary-decl-requires-eager?
  [decl : (& CompilerLoadSurfaceDecl)]) : bool
  (or
    (match decl.kind
      [(CompilerLoadSurfaceExtern) true]
      [_ false])
    decl.has-cleanup
    decl.has-export
    decl.has-generated-meta))

(define (compiler-load-surface-summary-decls-require-eager?
  [decls : (& decls CompilerLoadSurfaceDeclList)]) : bool
  (for [index (iterator.range 0 (compiler-load-surface-decl-list-count decls))]
    (when
      (compiler-load-surface-summary-decl-requires-eager?
        (& (compiler-load-surface-decl-list-at decls index)))
      (return true)))
  false)

(define (compiler-load-lazy-alias-demand-none) : CompilerLoadLazyAliasDemand
  (CompilerLoadLazyAliasDemand false false false (sym_i64_env.sym-i64-empty)))

(define (compiler-load-lazy-alias-demand-qualified [member : i64]) : CompilerLoadLazyAliasDemand
  (CompilerLoadLazyAliasDemand
    true
    false
    false
    (sym_i64_env.sym-i64-bind-id (sym_i64_env.sym-i64-empty) member 1)))

(define (compiler-load-lazy-alias-demand-direct) : CompilerLoadLazyAliasDemand
  (CompilerLoadLazyAliasDemand false true false (sym_i64_env.sym-i64-empty)))

(define (compiler-load-lazy-alias-demand-unknown) : CompilerLoadLazyAliasDemand
  (CompilerLoadLazyAliasDemand false false true (sym_i64_env.sym-i64-empty)))

(define (compiler-load-structural-member-set-add-id
  [members : sym_i64_env.SymI64Env]
  [member-id : i64]) : sym_i64_env.SymI64Env
  (if (sym_i64_env.sym-i64-contains-id members member-id)
    members
    (sym_i64_env.sym-i64-bind-id members member-id 1)))

(define (compiler-load-structural-member-set-union-from
  [members : sym_i64_env.SymI64Env]
  [additions : sym_i64_env.SymI64Env]) : sym_i64_env.SymI64Env
  (match (sym_i64_env.sym-i64-view additions)
    [(SymI64ViewNil) members]
    [(SymI64ViewBind member-id _ rest)
      (compiler-load-structural-member-set-add-id
        (compiler-load-structural-member-set-union-from members rest)
        member-id)]))

(define (compiler-load-structural-member-set-union
  [left : sym_i64_env.SymI64Env]
  [right : sym_i64_env.SymI64Env]) : sym_i64_env.SymI64Env
  (match (sym_i64_env.sym-i64-view left)
    [(SymI64ViewNil) right]
    [_
      (match (sym_i64_env.sym-i64-view right)
        [(SymI64ViewNil) left]
        [_ (compiler-load-structural-member-set-union-from left right)])]))

(define (compiler-load-lazy-alias-demand-merge
  [left : CompilerLoadLazyAliasDemand]
  [right : CompilerLoadLazyAliasDemand]) : CompilerLoadLazyAliasDemand
  (CompilerLoadLazyAliasDemand
    (or left.qualified right.qualified)
    (or left.direct right.direct)
    (or left.unknown right.unknown)
    (compiler-load-structural-member-set-union left.members right.members)))

(define (compiler-load-lazy-dotted-tail-after-prefix-id-with-intern-state
  [interns : (& interns ci.InternCompatState)]
  [name : i64]
  [prefix : i64]) : i64
  (if (ci.intern-compat-state-dotted? interns prefix)
    (if (and
      (ci.intern-compat-state-dotted? interns name)
      (=
        (ci.intern-compat-state-leading-dot-id interns name)
        (ci.intern-compat-state-leading-dot-id interns prefix)))
      (compiler-load-lazy-dotted-tail-after-prefix-id-with-intern-state
        interns
        (ci.intern-compat-state-dotted-tail-id interns name)
        (ci.intern-compat-state-dotted-tail-id interns prefix))
      -1)
    (if (and
      (ci.intern-compat-state-dotted? interns name)
      (= (ci.intern-compat-state-leading-dot-id interns name) prefix))
      (ci.intern-compat-state-dotted-tail-id interns name)
      -1)))

(define (compiler-load-session-intern-renderable-id-active?
  [interns : (& interns ci.InternCompatState)]
  [id : i64]) : bool
  (and
    (ci.intern-renderable-id? id)
    (or
      (< id (ci.intern-compat-state-pool-len interns))
      (ci.intern-compat-state-generated-id-active? interns id))))

(define (compiler-load-session-state-lazy-tail-after-prefix-id
  [state : (& CompilerLoadSessionState)]
  [name : i64]
  [alias : i64]) : i64
  (let
    [interns : ci.InternCompatState (compiler-load-session-state-interns state)]
    (unless
      (and
        (compiler-load-session-intern-renderable-id-active? (& interns) name)
        (compiler-load-session-intern-renderable-id-active? (& interns) alias))
      (return -1))
    (if (ci.intern-compat-state-qualified? (& interns) name)
      (if (=
        (ci.intern-compat-state-qualified-module-id (& interns) name)
        alias)
        (ci.intern-compat-state-qualified-base-id (& interns) name)
        -1)
      (compiler-load-lazy-dotted-tail-after-prefix-id-with-intern-state
        (& interns)
        name
        alias))))

(define (compiler-load-lazy-qualified-observer-flag
  [observer : (& observer CompilerLoadLazyQualifiedObserverState)]
  [index : i64]) : bool
  (array-ref observer.flags index))

(define (compiler-load-lazy-qualified-observer-flag-set!
  [observer : (&mut observer CompilerLoadLazyQualifiedObserverState)]
  [index : i64]
  [value : bool]) : unit
  (set! (array-ref observer.flags index) value))

(define (compiler-load-lazy-qualified-observer-root-id
  [observer : (& observer CompilerLoadLazyQualifiedObserverState)]
  [index : i64]) : i64
  (array-ref observer.root-ids index))

(define (compiler-load-lazy-qualified-observer-root-id-set!
  [observer : (&mut observer CompilerLoadLazyQualifiedObserverState)]
  [index : i64]
  [value : i64]) : unit
  (set! (array-ref observer.root-ids index) value))

(define (compiler-load-lazy-qualified-observer-members
  [observer : (& observer CompilerLoadLazyQualifiedObserverState)]
  [index : i64]) : sym_i64_env.SymI64Env
  (array-ref observer.member-sets index))

(define (compiler-load-lazy-qualified-observer-members-set!
  [observer : (&mut observer CompilerLoadLazyQualifiedObserverState)]
  [index : i64]
  [value : sym_i64_env.SymI64Env]) : unit
  (set! (array-ref observer.member-sets index) value))

(define (compiler-load-session-state-lazy-qualified-observer-active?
  [state : (& state CompilerLoadSessionState)]) : bool
  (array-ref (compiler-load-session-data state).lazy-qualified-observer.flags 0))

(define (compiler-load-session-state-lazy-qualified-observer-exhaustive?
  [state : (& state CompilerLoadSessionState)]) : bool
  (array-ref (compiler-load-session-data state).lazy-qualified-observer.flags 1))

;; Serial/test compatibility adapters. Production demand walks receive their
;; owning session explicitly and must not observe the active selector.
;; Catalog observers only need lexical bindings that shadow either observed
;; root. Avoid allocating a lexical environment spine for every unrelated
;; parameter, binding, and pattern during those full scans while preserving
;; exact treatment of a local alias-name binding.
(define (compiler-load-session-state-lazy-demand-bind-local-exhaustive
  [state : (& state CompilerLoadSessionState)]
  [locals : sym_i64_env.SymI64Env]
  [name : i64]) : sym_i64_env.SymI64Env
  (let
    [observer (& (compiler-load-session-data state).lazy-qualified-observer)]
    (if (or
      (= name (compiler-load-lazy-qualified-observer-root-id observer 0))
      (= name (compiler-load-lazy-qualified-observer-root-id observer 1)))
      (sym_i64_env.sym-i64-bind-id locals name 1)
      locals)))

(define (compiler-load-session-state-lazy-qualified-observer-reset!
  [state : (&mut state CompilerLoadSessionState)]) : unit
  (let
    [observer (&mut (compiler-load-session-data state).lazy-qualified-observer)]
    (compiler-load-lazy-qualified-observer-flag-set! observer 0 false)
    (compiler-load-lazy-qualified-observer-flag-set! observer 1 false)
    (compiler-load-lazy-qualified-observer-root-id-set! observer 0 0)
    (compiler-load-lazy-qualified-observer-members-set!
      observer
      0
      (sym_i64_env.sym-i64-empty))
    (compiler-load-lazy-qualified-observer-root-id-set! observer 1 0)
    (compiler-load-lazy-qualified-observer-members-set!
      observer
      1
      (sym_i64_env.sym-i64-empty))
    (compiler-load-lazy-qualified-observer-flag-set! observer 2 false)
    (compiler-load-lazy-qualified-observer-flag-set! observer 3 false)
    (set!
      (array-ref observer.stack 0)
      (compiler-load-lazy-qualified-observer-stack-empty))))

(define (compiler-load-lazy-qualified-observer-members-with-note
  [state : (& CompilerLoadSessionState)]
  [name : i64]
  [root-id : i64]
  [members : sym_i64_env.SymI64Env]) : sym_i64_env.SymI64Env
  (let
    [member-id : i64
      (compiler-load-session-state-lazy-qualified-member-id state name root-id)]
    (if (< member-id 0)
      members
      (compiler-load-structural-member-set-add-id members member-id))))

(define (compiler-load-session-state-lazy-qualified-observer-note!
  [state : (& state CompilerLoadSessionState)]
  [name : i64]) : unit
  (let
    ;; The new member set is computed from shared reads before the observer
    ;; cell is stored.
    [members : sym_i64_env.SymI64Env
      (compiler-load-lazy-qualified-observer-members-with-note
        state
        name
        (compiler-load-lazy-qualified-observer-root-id
          (& (compiler-load-session-data state).lazy-qualified-observer)
          0)
        (compiler-load-lazy-qualified-observer-members
          (& (compiler-load-session-data state).lazy-qualified-observer)
          0))]
    (owned_view.compiler-owned-cell-set!
      (compiler-load-session-data state).lazy-qualified-observer.member-sets
      0
      members)))

(define (compiler-load-session-state-lazy-qualified-observer-note-secondary!
  [state : (& state CompilerLoadSessionState)]
  [name : i64]
  [locals : sym_i64_env.SymI64Env]) : unit
  (let
    [secondary-root-id : i64
      (compiler-load-lazy-qualified-observer-root-id
        (& (compiler-load-session-data state).lazy-qualified-observer)
        1)]
    (if (compiler-load-session-state-lazy-name-qualified-by-id?
      state
      name
      secondary-root-id)
      (let
        [members : sym_i64_env.SymI64Env
          (compiler-load-lazy-qualified-observer-members-with-note
            state
            name
            secondary-root-id
            (compiler-load-lazy-qualified-observer-members
              (& (compiler-load-session-data state).lazy-qualified-observer)
              1))]
        (owned_view.compiler-owned-cell-set!
          (compiler-load-session-data state).lazy-qualified-observer.flags
          2
          true)
        (owned_view.compiler-owned-cell-set!
          (compiler-load-session-data state).lazy-qualified-observer.member-sets
          1
          members))
      (if (and
        (not (sym_i64_env.sym-i64-contains-id locals name))
        (= name secondary-root-id))
        (owned_view.compiler-owned-cell-set!
          (compiler-load-session-data state).lazy-qualified-observer.flags
          3
          true)
        unit))))

(define (compiler-load-session-state-lazy-name-qualified-by-id?
  [state : (& CompilerLoadSessionState)]
  [name : i64]
  [alias : i64]) : bool
  (>=
    (compiler-load-session-state-lazy-tail-after-prefix-id state name alias)
    0))

(define (compiler-load-session-state-lazy-qualified-member-id
  [state : (& CompilerLoadSessionState)]
  [name : i64]
  [alias : i64]) : i64
  (let
    [base : i64
      (compiler-load-session-state-lazy-tail-after-prefix-id state name alias)]
    [interns : ci.InternCompatState (compiler-load-session-state-interns state)]
    (if (and
      (ci.intern-renderable-id? base)
      (ci.intern-compat-state-dotted? (& interns) base))
      (ci.intern-compat-state-leading-dot-id (& interns) base)
      base)))

(define (compiler-load-lazy-surface-variant-direct-name?
  [variants : (& ast.AstVariantDefList)]
  [name : i64]) : bool
  (compiler-load-lazy-surface-variant-direct-name-at? variants name))

(define (compiler-load-lazy-surface-variant-direct-name-at?
  [variants : (& variants ast.AstVariantDefList)]
  [name : i64]) : bool
  (for [index (iterator.range 0 (ast.ast-variant-def-list-len variants))]
    (match (ast.ast-variant-def-list-get
      variants
      index
      (ast.ast-variant-def-fallback))
      [(Def variant-name _ _)
        (when (= variant-name name) (return true))
        unit]))
  false)

(define (compiler-load-lazy-surface-decl-direct-name?
  [decl : (& CompilerLoadSurfaceDecl)]
  [name : i64]) : bool
  (or
    (= decl.name name)
    (match (& decl.signature)
      [(CompilerLoadSurfaceEnumSignature _ _ _ variants)
        (compiler-load-lazy-surface-variant-direct-name? (& variants) name)]
      [_ false])))

(define (compiler-load-lazy-surface-decls-direct-name?
  [decls : (& decls CompilerLoadSurfaceDeclList)]
  [name : i64]) : bool
  (for [index (iterator.range 0 (compiler-load-surface-decl-list-count decls))]
    (when
      (compiler-load-lazy-surface-decl-direct-name?
        (& (compiler-load-surface-decl-list-at decls index))
        name)
      (return true)))
  false)

(define (compiler-load-session-state-lazy-name-canonical-qualified?
  [state : (& CompilerLoadSessionState)]
  [name : i64]
  [alias : i64]
  [canonical : i64]) : bool
  (and
    (not (= canonical cbi.compiler-builtin-id-fix-empty))
    (not (= canonical alias))
    (compiler-load-session-state-lazy-name-qualified-by-id?
      state
      name
      canonical)))

(define (compiler-load-session-state-lazy-name-root-id
  [state : (& CompilerLoadSessionState)]
  [name : i64]) : i64
  (let
    [interns : ci.InternCompatState (compiler-load-session-state-interns state)]
    [head : i64
      (if (ci.intern-compat-state-qualified? (& interns) name)
        (ci.intern-compat-state-qualified-module-id (& interns) name)
        name)]
    (if (ci.intern-compat-state-dotted? (& interns) head)
      (ci.intern-compat-state-leading-dot-id (& interns) head)
      head)))

;; `value-context` marks expression and place names. There a dotted name whose
;; leading segment is a local binding is a projection (SPEC 4.4.3), not a
;; canonical module path; type and pattern names are never projections. Any
;; other canonical match is a use. A module-scope binding that shadows the root
;; still loads the otherwise-unused import: SPEC 4.4 loads every import, and
;; 4.4.3 lets an existing fully qualified value win over such a global.
(define (compiler-load-session-state-lazy-name-demand
  [state : (& CompilerLoadSessionState)]
  [name : i64]
  [alias : i64]
  [canonical : i64]
  [summary : (& summary CompilerLoadSurfaceSummary)]
  [locals : sym_i64_env.SymI64Env]
  [value-context : bool]) : CompilerLoadLazyAliasDemand
  (if (compiler-load-session-state-lazy-qualified-observer-active? state)
    (compiler-load-session-state-lazy-qualified-observer-note-secondary!
      state
      name
      locals)
    unit)
  (cond
    [(compiler-load-session-state-lazy-name-qualified-by-id? state name alias)
      (let
        [member-id : i64
          (compiler-load-session-state-lazy-qualified-member-id
            state
            name
            alias)]
        (if (< member-id 0)
          (compiler-load-lazy-alias-demand-unknown)
          (begin
            (if (compiler-load-session-state-lazy-qualified-observer-active?
              state)
              (compiler-load-session-state-lazy-qualified-observer-note!
                state
                name)
              unit)
            (compiler-load-lazy-alias-demand-qualified member-id))))]
    ;; SPEC 4.4.3 also accepts the imported module's full canonical path, so
    ;; a name under that identity is a use like the alias.
    [(and
        (compiler-load-session-state-lazy-name-canonical-qualified?
          state
          name
          alias
          canonical)
        (not
          (and
            value-context
            (sym_i64_env.sym-i64-contains-id
              locals
              (compiler-load-session-state-lazy-name-root-id state name)))))
      (let
        [member-id : i64
          (compiler-load-session-state-lazy-qualified-member-id
            state
            name
            canonical)]
        (if (< member-id 0)
          (compiler-load-lazy-alias-demand-unknown)
          (compiler-load-lazy-alias-demand-qualified member-id)))]
    [(sym_i64_env.sym-i64-contains-id locals name)
      (compiler-load-lazy-alias-demand-none)]
    [(or
        (= name alias)
        (compiler-load-lazy-surface-decls-direct-name? summary.decls name))
      (compiler-load-lazy-alias-demand-direct)]
    [else (compiler-load-lazy-alias-demand-none)]))

(define (compiler-load-surface-decl-decl-emitting?
  [decl : (& CompilerLoadSurfaceDecl)]) : bool
  (and
    (match decl.kind
      [(CompilerLoadSurfaceMacro) true]
      [_ false])
    (match (& decl.macro-result)
      [(or (CompilerLoadSurfaceMacroModule) (CompilerLoadSurfaceMacroDecls))
        true]
      [_ false])))

(define (compiler-load-surface-decls-decl-emitting-only?
  [decls : (& CompilerLoadSurfaceDeclList)]) : bool
  (let
    [len : i64 (compiler-load-surface-decl-list-count decls)]
    (when (= len 0) (return false))
    (for [index (iterator.range 0 len)]
      (when
        (not
          (compiler-load-surface-decl-decl-emitting?
            (& (compiler-load-surface-decl-list-at decls index))))
        (return false)))
    true))

(define (compiler-load-surface-lazy-policy
  [decls : (& CompilerLoadSurfaceDeclList)]
  [has-tests : bool]
  [has-export-metadata : bool]
  [has-generated-decls : bool]
  [has-decl-emitting-macro : bool]) : CompilerLoadLazyImportPolicy
  (if (or
    has-tests
    has-export-metadata
    has-generated-decls
    (compiler-load-surface-summary-decls-require-eager? decls))
    (CompilerLoadLazyImportEager)
    (if has-decl-emitting-macro
      (if (compiler-load-surface-decls-decl-emitting-only? decls)
        (CompilerLoadLazyImportQualified)
        (CompilerLoadLazyImportEager))
      (CompilerLoadLazyImportDirect))))

(define (compiler-load-lazy-alias-demand-requires-load?
  [policy : CompilerLoadLazyImportPolicy]
  [demand : CompilerLoadLazyAliasDemand]) : bool
  (match policy
    [(CompilerLoadLazyImportEager) true]
    [(CompilerLoadLazyImportQualified) (or demand.qualified demand.unknown)]
    [(CompilerLoadLazyImportDirect)
      (or demand.qualified demand.direct demand.unknown)]))

(define (compiler-load-session-state-lazy-type-id-demand
  [state : (& CompilerLoadSessionState)]
  [type-id : i64]
  [alias : i64]
  [canonical : i64]
  [summary : (& summary CompilerLoadSurfaceSummary)]
  [locals : sym_i64_env.SymI64Env]) : CompilerLoadLazyAliasDemand
  (compiler-load-session-state-lazy-type-demand
    state
    (ast.ty-node-get type-id)
    alias
    canonical
    summary
    locals))

(define (compiler-load-session-state-lazy-type-list-demand
  [state : (& CompilerLoadSessionState)]
  [types : (& ast.AstTypeList)]
  [alias : i64]
  [canonical : i64]
  [summary : (& summary CompilerLoadSurfaceSummary)]
  [locals : sym_i64_env.SymI64Env]) : CompilerLoadLazyAliasDemand
  (ast.ast-type-id-list-fold
    types
    compiler-load-lazy-alias-demand-merge
    (compiler-load-lazy-alias-demand-none)
    compiler-load-lazy-type-id-demand-hook
    state
    alias
    canonical
    summary
    locals))

(define (compiler-load-session-state-lazy-type-demand
  [state : (& CompilerLoadSessionState)]
  [ty : ast.AstType]
  [alias : i64]
  [canonical : i64]
  [summary : (& summary CompilerLoadSurfaceSummary)]
  [locals : sym_i64_env.SymI64Env]) : CompilerLoadLazyAliasDemand
  (match (& ty)
    [(or (Enum name) (EnumArgs name _) (Struct name) (StructArgs name _)
         (Var name) (VarArgs name _))
      (compiler-load-session-state-lazy-name-demand
        state
        name
        alias
        canonical
        summary
        locals
        false)]
    [_
      (ast.ast-type-fold-children
        ty
        (ast.ast-node-pool-reader-type-segment-bases)
        compiler-load-lazy-alias-demand-merge
        (compiler-load-lazy-alias-demand-none)
        compiler-load-lazy-type-id-demand-hook
        state
        alias
        canonical
        summary
        locals)]))

(define (compiler-load-session-state-lazy-maybe-type-demand
  [state : (& CompilerLoadSessionState)]
  [maybe-ty : (& ast.AstMaybeType)]
  [alias : i64]
  [canonical : i64]
  [summary : (& summary CompilerLoadSurfaceSummary)]
  [locals : sym_i64_env.SymI64Env]) : CompilerLoadLazyAliasDemand
  (match (deref maybe-ty)
    [(No) (compiler-load-lazy-alias-demand-none)]
    [(Some ty)
      (compiler-load-session-state-lazy-type-demand
        state
        ty
        alias
        canonical
        summary
        locals)]))

(define (compiler-load-session-state-lazy-param-list-demand-at?
  [state : (& CompilerLoadSessionState)]
  [params : (& params ast.AstParamList)]
  [alias : i64]
  [canonical : i64]
  [summary : (& summary CompilerLoadSurfaceSummary)]
  [locals : sym_i64_env.SymI64Env]
  [index : i64]) : CompilerLoadLazyAliasDemand
  (if (>= index (ast.ast-param-list-len params))
    (compiler-load-lazy-alias-demand-none)
    (match (ast.ast-param-list-get params index (ast.ast-param-fallback))
      [(Param _ ty _)
        (compiler-load-lazy-alias-demand-merge
          (compiler-load-session-state-lazy-type-demand
            state
            ty
            alias
            canonical
            summary
            locals)
          (compiler-load-session-state-lazy-param-list-demand-at?
            state
            params
            alias
            canonical
            summary
            locals
            (+ index 1)))])))

(define (compiler-load-session-state-lazy-param-list-demand
  [state : (& CompilerLoadSessionState)]
  [params : (& params ast.AstParamList)]
  [alias : i64]
  [canonical : i64]
  [summary : (& summary CompilerLoadSurfaceSummary)]
  [locals : sym_i64_env.SymI64Env]) : CompilerLoadLazyAliasDemand
  (compiler-load-session-state-lazy-param-list-demand-at?
    state
    (& params)
    alias
    canonical
    summary
    locals
    0))

(define (compiler-load-session-state-lazy-param-list-locals-at
  [state : (& state CompilerLoadSessionState)]
  [params : (& params ast.AstParamList)]
  [locals : sym_i64_env.SymI64Env]
  [index : i64]) : sym_i64_env.SymI64Env
  (if (>= index (ast.ast-param-list-len params))
    locals
    (match (ast.ast-param-list-get params index (ast.ast-param-fallback))
      [(Param name _ _)
        (compiler-load-session-state-lazy-param-list-locals-at
          state
          params
          (if (compiler-load-session-state-lazy-qualified-observer-exhaustive?
            state)
            (compiler-load-session-state-lazy-demand-bind-local-exhaustive
              state
              locals
              name)
            (sym_i64_env.sym-i64-bind-id locals name 1))
          (+ index 1))])))

(define (compiler-load-session-state-lazy-param-list-locals
  [state : (& CompilerLoadSessionState)]
  [params : (& ast.AstParamList)]
  [locals : sym_i64_env.SymI64Env]) : sym_i64_env.SymI64Env
  (compiler-load-session-state-lazy-param-list-locals-at state params locals 0))

;; Module-macro catalog selection shares this structural walker with lazy
;; imports. Keep declaration signatures and generated metadata visible here so
;; an unrelated struct/macro elsewhere in the importer does not become an
;; artificial `unknown` demand for every alias.
(define (compiler-load-session-state-lazy-macro-param-list-demand-at?
  [state : (& CompilerLoadSessionState)]
  [params : (& params ast.AstMacroParamList)]
  [alias : i64]
  [canonical : i64]
  [summary : (& summary CompilerLoadSurfaceSummary)]
  [locals : sym_i64_env.SymI64Env]
  [index : i64]) : CompilerLoadLazyAliasDemand
  (if (>= index (ast.ast-macro-param-list-len params))
    (compiler-load-lazy-alias-demand-none)
    (match (ast.ast-macro-param-list-get
      params
      index
      (ast.ast-macro-param-fallback))
      [(Param _ ty _ _)
        (compiler-load-lazy-alias-demand-merge
          (compiler-load-session-state-lazy-type-demand
            state
            ty
            alias
            canonical
            summary
            locals)
          (compiler-load-session-state-lazy-macro-param-list-demand-at?
            state
            params
            alias
            canonical
            summary
            locals
            (+ index 1)))])))

(define (compiler-load-session-state-lazy-macro-param-list-demand
  [state : (& CompilerLoadSessionState)]
  [params : (& params ast.AstMacroParamList)]
  [alias : i64]
  [canonical : i64]
  [summary : (& summary CompilerLoadSurfaceSummary)]
  [locals : sym_i64_env.SymI64Env]) : CompilerLoadLazyAliasDemand
  (compiler-load-session-state-lazy-macro-param-list-demand-at?
    state
    (& params)
    alias
    canonical
    summary
    locals
    0))

(define (compiler-load-session-state-lazy-macro-param-list-locals-at
  [state : (& state CompilerLoadSessionState)]
  [params : (& params ast.AstMacroParamList)]
  [locals : sym_i64_env.SymI64Env]
  [index : i64]) : sym_i64_env.SymI64Env
  (if (>= index (ast.ast-macro-param-list-len params))
    locals
    (match (ast.ast-macro-param-list-get
      params
      index
      (ast.ast-macro-param-fallback))
      [(Param name _ _ _)
        (compiler-load-session-state-lazy-macro-param-list-locals-at
          state
          params
          (if (compiler-load-session-state-lazy-qualified-observer-exhaustive?
            state)
            (compiler-load-session-state-lazy-demand-bind-local-exhaustive
              state
              locals
              name)
            (sym_i64_env.sym-i64-bind-id locals name 1))
          (+ index 1))])))

(define (compiler-load-session-state-lazy-macro-param-list-locals
  [state : (& CompilerLoadSessionState)]
  [params : (& ast.AstMacroParamList)]
  [locals : sym_i64_env.SymI64Env]) : sym_i64_env.SymI64Env
  (compiler-load-session-state-lazy-macro-param-list-locals-at
    state
    params
    locals
    0))

(define (compiler-load-session-state-lazy-field-list-demand-at?
  [state : (& CompilerLoadSessionState)]
  [fields : (& fields ast.AstFieldDefList)]
  [alias : i64]
  [canonical : i64]
  [summary : (& summary CompilerLoadSurfaceSummary)]
  [locals : sym_i64_env.SymI64Env]
  [index : i64]) : CompilerLoadLazyAliasDemand
  (if (>= index (ast.ast-field-def-list-len fields))
    (compiler-load-lazy-alias-demand-none)
    (match (ast.ast-field-def-list-get
      fields
      index
      (ast.ast-field-def-fallback))
      [(Def _ ty _ _)
        (compiler-load-lazy-alias-demand-merge
          (compiler-load-session-state-lazy-type-demand
            state
            ty
            alias
            canonical
            summary
            locals)
          (compiler-load-session-state-lazy-field-list-demand-at?
            state
            fields
            alias
            canonical
            summary
            locals
            (+ index 1)))])))

(define (compiler-load-session-state-lazy-field-list-demand
  [state : (& CompilerLoadSessionState)]
  [fields : (& ast.AstFieldDefList)]
  [alias : i64]
  [canonical : i64]
  [summary : (& summary CompilerLoadSurfaceSummary)]
  [locals : sym_i64_env.SymI64Env]) : CompilerLoadLazyAliasDemand
  (compiler-load-session-state-lazy-field-list-demand-at?
    state
    fields
    alias
    canonical
    summary
    locals
    0))

(define (compiler-load-session-state-lazy-variant-list-demand-at?
  [state : (& CompilerLoadSessionState)]
  [variants : (& variants ast.AstVariantDefList)]
  [alias : i64]
  [canonical : i64]
  [summary : (& summary CompilerLoadSurfaceSummary)]
  [locals : sym_i64_env.SymI64Env]
  [index : i64]) : CompilerLoadLazyAliasDemand
  (if (>= index (ast.ast-variant-def-list-len variants))
    (compiler-load-lazy-alias-demand-none)
    (match (ast.ast-variant-def-list-get
      variants
      index
      (ast.ast-variant-def-fallback))
      [(Def _ types _)
        (compiler-load-lazy-alias-demand-merge
          (compiler-load-session-state-lazy-type-list-demand
            state
            (& types)
            alias
            canonical
            summary
            locals)
          (compiler-load-session-state-lazy-variant-list-demand-at?
            state
            variants
            alias
            canonical
            summary
            locals
            (+ index 1)))])))

(define (compiler-load-session-state-lazy-variant-list-demand
  [state : (& CompilerLoadSessionState)]
  [variants : (& ast.AstVariantDefList)]
  [alias : i64]
  [canonical : i64]
  [summary : (& summary CompilerLoadSurfaceSummary)]
  [locals : sym_i64_env.SymI64Env]) : CompilerLoadLazyAliasDemand
  (compiler-load-session-state-lazy-variant-list-demand-at?
    state
    variants
    alias
    canonical
    summary
    locals
    0))

(define (compiler-load-session-state-lazy-pattern-demand
  [state : (& CompilerLoadSessionState)]
  [pattern : ast.AstPattern]
  [alias : i64]
  [canonical : i64]
  [summary : (& summary CompilerLoadSurfaceSummary)]
  [locals : sym_i64_env.SymI64Env]) : CompilerLoadLazyAliasDemand
  (match pattern
    [(Var _ maybe-ty)
      (compiler-load-session-state-lazy-maybe-type-demand
        state
        (& maybe-ty)
        alias
        canonical
        summary
        locals)]
    [(or (Tuple patterns) (Array patterns) (Slice patterns _) (Or patterns)
         (Fields patterns) (Field _ patterns))
      (compiler-load-session-state-lazy-pattern-list-demand
        state
        (& (deref patterns))
        alias
        canonical
        summary
        locals)]
    [(Variant name patterns)
      (compiler-load-lazy-alias-demand-merge
        (compiler-load-session-state-lazy-name-demand
          state
          name
          alias
          canonical
          summary
          locals
          false)
        (compiler-load-session-state-lazy-pattern-list-demand
          state
          (& (deref patterns))
          alias
          canonical
          summary
          locals))]
    [(or (Wildcard) (Binding _) (Literal _))
      (compiler-load-lazy-alias-demand-none)]))

(define (compiler-load-session-state-lazy-pattern-list-demand-at?
  [state : (& CompilerLoadSessionState)]
  [patterns : (& patterns ast.AstPatternList)]
  [alias : i64]
  [canonical : i64]
  [summary : (& summary CompilerLoadSurfaceSummary)]
  [locals : sym_i64_env.SymI64Env]
  [index : i64]) : CompilerLoadLazyAliasDemand
  (if (>= index patterns.len)
    (compiler-load-lazy-alias-demand-none)
    (compiler-load-lazy-alias-demand-merge
      (compiler-load-session-state-lazy-pattern-demand
        state
        (ast.ast-pattern-list-get patterns index (ast.ast-pattern-fallback))
        alias
        canonical
        summary
        locals)
      (compiler-load-session-state-lazy-pattern-list-demand-at?
        state
        patterns
        alias
        canonical
        summary
        locals
        (+ index 1)))))

(define (compiler-load-session-state-lazy-pattern-list-demand
  [state : (& CompilerLoadSessionState)]
  [patterns : (& ast.AstPatternList)]
  [alias : i64]
  [canonical : i64]
  [summary : (& summary CompilerLoadSurfaceSummary)]
  [locals : sym_i64_env.SymI64Env]) : CompilerLoadLazyAliasDemand
  (compiler-load-session-state-lazy-pattern-list-demand-at?
    state
    patterns
    alias
    canonical
    summary
    locals
    0))

(define (compiler-load-session-state-lazy-pattern-locals
  [state : (& state CompilerLoadSessionState)]
  [pattern : (& ast.AstPattern)]
  [locals : sym_i64_env.SymI64Env]) : sym_i64_env.SymI64Env
  (match pattern
    [(or (Var name _) (Binding name))
      (if (compiler-load-session-state-lazy-qualified-observer-exhaustive?
        state)
        (compiler-load-session-state-lazy-demand-bind-local-exhaustive
          state
          locals
          name)
        (sym_i64_env.sym-i64-bind-id locals name 1))]
    [(or (Tuple patterns) (Array patterns) (Slice patterns _) (Or patterns)
         (Fields patterns) (Field _ patterns) (Variant _ patterns))
      (compiler-load-session-state-lazy-pattern-list-locals
        state
        (& (deref patterns))
        locals)]
    [(or (Wildcard) (Literal _)) locals]))

(define (compiler-load-session-state-lazy-pattern-list-locals-at
  [state : (& state CompilerLoadSessionState)]
  [patterns : (& patterns ast.AstPatternList)]
  [locals : sym_i64_env.SymI64Env]
  [index : i64]) : sym_i64_env.SymI64Env
  (if (>= index patterns.len)
    locals
    (compiler-load-session-state-lazy-pattern-list-locals-at
      state
      patterns
      (compiler-load-session-state-lazy-pattern-locals
        state
        (& (ast.ast-pattern-list-get patterns index (ast.ast-pattern-fallback)))
        locals)
      (+ index 1))))

(define (compiler-load-session-state-lazy-pattern-list-locals
  [state : (& state CompilerLoadSessionState)]
  [patterns : (& ast.AstPatternList)]
  [locals : sym_i64_env.SymI64Env]) : sym_i64_env.SymI64Env
  (compiler-load-session-state-lazy-pattern-list-locals-at
    state
    patterns
    locals
    0))

(define (compiler-load-session-state-lazy-expr-list-demand
  [state : (& CompilerLoadSessionState)]
  [exprs : (& ast.AstExprList)]
  [alias : i64]
  [canonical : i64]
  [summary : (& summary CompilerLoadSurfaceSummary)]
  [locals : sym_i64_env.SymI64Env]) : CompilerLoadLazyAliasDemand
  (ast.ast-expr-list-fold
    exprs
    compiler-load-lazy-alias-demand-merge
    (compiler-load-lazy-alias-demand-none)
    compiler-load-lazy-expr-demand-hook
    state
    alias
    canonical
    summary
    locals))

(define (compiler-load-session-state-lazy-let-bindings-demand-at?
  [state : (& CompilerLoadSessionState)]
  [bindings : (& bindings ast.AstLetBindingList)]
  [alias : i64]
  [canonical : i64]
  [summary : (& summary CompilerLoadSurfaceSummary)]
  [locals : sym_i64_env.SymI64Env]
  [index : i64]) : CompilerLoadLazyAliasDemand
  (if (>= index (ast.ast-let-binding-list-len bindings))
    (compiler-load-lazy-alias-demand-none)
    (match (ast.ast-let-binding-list-get
      bindings
      index
      (ast.ast-let-binding-fallback))
      [(Binding name maybe-ty init)
        (compiler-load-lazy-alias-demand-merge
          (compiler-load-session-state-lazy-maybe-type-demand
            state
            (& maybe-ty)
            alias
            canonical
            summary
            locals)
          (compiler-load-lazy-alias-demand-merge
            (compiler-load-session-state-lazy-expr-demand
              state
              init
              alias
              canonical
              summary
              locals)
            (compiler-load-session-state-lazy-let-bindings-demand-at?
              state
              bindings
              alias
              canonical
              summary
              (if (compiler-load-session-state-lazy-qualified-observer-exhaustive?
                state)
                (compiler-load-session-state-lazy-demand-bind-local-exhaustive
                  state
                  locals
                  name)
                (sym_i64_env.sym-i64-bind-id locals name 1))
              (+ index 1))))])))

(define (compiler-load-session-state-lazy-let-bindings-locals-at
  [state : (& state CompilerLoadSessionState)]
  [bindings : (& bindings ast.AstLetBindingList)]
  [locals : sym_i64_env.SymI64Env]
  [index : i64]) : sym_i64_env.SymI64Env
  (if (>= index (ast.ast-let-binding-list-len bindings))
    locals
    (match (ast.ast-let-binding-list-get
      bindings
      index
      (ast.ast-let-binding-fallback))
      [(Binding name _ _)
        (compiler-load-session-state-lazy-let-bindings-locals-at
          state
          bindings
          (if (compiler-load-session-state-lazy-qualified-observer-exhaustive?
            state)
            (compiler-load-session-state-lazy-demand-bind-local-exhaustive
              state
              locals
              name)
            (sym_i64_env.sym-i64-bind-id locals name 1))
          (+ index 1))])))

(define (compiler-load-session-state-lazy-match-arms-demand-at?
  [state : (& CompilerLoadSessionState)]
  [arms : (& arms ast.AstMatchArmList)]
  [alias : i64]
  [canonical : i64]
  [summary : (& summary CompilerLoadSurfaceSummary)]
  [locals : sym_i64_env.SymI64Env]
  [index : i64]) : CompilerLoadLazyAliasDemand
  (if (>= index (ast.ast-match-arm-list-len arms))
    (compiler-load-lazy-alias-demand-none)
    (match (ast.ast-match-arm-list-get arms index (ast.ast-match-arm-fallback))
      [(Arm pattern body)
        (compiler-load-lazy-alias-demand-merge
          (compiler-load-session-state-lazy-pattern-demand
            state
            (ast.clone-ast-pattern (& pattern))
            alias
            canonical
            summary
            locals)
          (compiler-load-lazy-alias-demand-merge
            (compiler-load-session-state-lazy-expr-demand
              state
              body
              alias
              canonical
              summary
              (compiler-load-session-state-lazy-pattern-locals
                state
                (& pattern)
                locals))
            (compiler-load-session-state-lazy-match-arms-demand-at?
              state
              arms
              alias
              canonical
              summary
              locals
              (+ index 1))))])))

(define (compiler-load-session-state-lazy-match-arms-demand
  [state : (& CompilerLoadSessionState)]
  [arms : (& ast.AstMatchArmList)]
  [alias : i64]
  [canonical : i64]
  [summary : (& summary CompilerLoadSurfaceSummary)]
  [locals : sym_i64_env.SymI64Env]) : CompilerLoadLazyAliasDemand
  (compiler-load-session-state-lazy-match-arms-demand-at?
    state
    arms
    alias
    canonical
    summary
    locals
    0))

;; AstExpr child schema hooks take the walk's contexts first and the child last.
(defmacro (compiler-load-lazy-expr-demand-hook
  [state : Expr]
  [alias : Expr]
  [canonical : Expr]
  [summary : Expr]
  [locals : Expr]
  [node-id : Expr]) : Expr
  `(compiler-load-session-state-lazy-expr-demand
    ,state
    ,node-id
    ,alias
    ,canonical
    ,summary
    ,locals))

(defmacro (compiler-load-lazy-type-id-demand-hook
  [state : Expr]
  [alias : Expr]
  [canonical : Expr]
  [summary : Expr]
  [locals : Expr]
  [type-id : Expr]) : Expr
  `(compiler-load-session-state-lazy-type-id-demand
    ,state
    ,type-id
    ,alias
    ,canonical
    ,summary
    ,locals))

(defmacro (compiler-load-lazy-type-demand-hook
  [state : Expr]
  [alias : Expr]
  [canonical : Expr]
  [summary : Expr]
  [locals : Expr]
  [ty : Expr]) : Expr
  `(compiler-load-session-state-lazy-type-demand
    ,state
    ,ty
    ,alias
    ,canonical
    ,summary
    ,locals))

(defmacro (compiler-load-lazy-pattern-demand-hook
  [state : Expr]
  [alias : Expr]
  [canonical : Expr]
  [summary : Expr]
  [locals : Expr]
  [pattern : Expr]) : Expr
  `(compiler-load-session-state-lazy-pattern-demand
    ,state
    ,pattern
    ,alias
    ,canonical
    ,summary
    ,locals))

(define (compiler-load-session-state-lazy-expr-demand
  [state : (& CompilerLoadSessionState)]
  [node-id : i64]
  [alias : i64]
  [canonical : i64]
  [summary : (& summary CompilerLoadSurfaceSummary)]
  [locals : sym_i64_env.SymI64Env]) : CompilerLoadLazyAliasDemand
  ;; Names, binders and quoted syntax are resolved here; the other ordinary
  ;; forms merge their children's demand through the AstExpr child schema.
  (match (ast.ast-node-get node-id)
    [(Var name)
      (compiler-load-session-state-lazy-name-demand
        state
        name
        alias
        canonical
        summary
        locals
        true)]
    [(Let let-box)
      (match (__tl-box-place let-box)
        [(Let bindings body)
          (compiler-load-lazy-alias-demand-merge
            (compiler-load-session-state-lazy-let-bindings-demand-at?
              state
              (& bindings)
              alias
              canonical
              summary
              locals
              0)
            (compiler-load-session-state-lazy-expr-demand
              state
              body
              alias
              canonical
              summary
              (compiler-load-session-state-lazy-let-bindings-locals-at
                state
                (& bindings)
                locals
                0)))])]
    [(Lambda lambda-box)
      (match (__tl-box-place lambda-box)
        [(Lambda params ret body)
          (compiler-load-lazy-alias-demand-merge
            (compiler-load-session-state-lazy-param-list-demand
              state
              params
              alias
              canonical
              summary
              locals)
            (compiler-load-lazy-alias-demand-merge
              (compiler-load-session-state-lazy-maybe-type-demand
                state
                (& ret)
                alias
                canonical
                summary
                locals)
              (compiler-load-session-state-lazy-expr-demand
                state
                body
                alias
                canonical
                summary
                (compiler-load-session-state-lazy-param-list-locals
                  state
                  (& params)
                  locals))))])]
    [(Set target value)
      (compiler-load-lazy-alias-demand-merge
        (compiler-load-session-state-lazy-name-demand
          state
          target
          alias
          canonical
          summary
          locals
          true)
        (compiler-load-session-state-lazy-expr-demand
          state
          value
          alias
          canonical
          summary
          locals))]
    [(Match match-box)
      (match (__tl-box-place match-box)
        [(Match scrutinee arms)
          (compiler-load-lazy-alias-demand-merge
            (compiler-load-session-state-lazy-expr-demand
              state
              scrutinee
              alias
              canonical
              summary
              locals)
            (compiler-load-session-state-lazy-match-arms-demand
              state
              (& arms)
              alias
              canonical
              summary
              locals))])]
    [(Foreach foreach-box)
      (match (__tl-box-place foreach-box)
        [(Foreach index ty start end body)
          (compiler-load-lazy-alias-demand-merge
            (compiler-load-session-state-lazy-type-demand
              state
              ty
              alias
              canonical
              summary
              locals)
            (compiler-load-lazy-alias-demand-merge
              (compiler-load-session-state-lazy-expr-demand
                state
                start
                alias
                canonical
                summary
                locals)
              (compiler-load-lazy-alias-demand-merge
                (compiler-load-session-state-lazy-expr-demand
                  state
                  end
                  alias
                  canonical
                  summary
                  locals)
                (compiler-load-session-state-lazy-expr-demand
                  state
                  body
                  alias
                  canonical
                  summary
                  (if (compiler-load-session-state-lazy-qualified-observer-exhaustive?
                    state)
                    (compiler-load-session-state-lazy-demand-bind-local-exhaustive
                      state
                      locals
                      index)
                    (sym_i64_env.sym-i64-bind-id locals index 1))))))]
        [(Foreach2
            outer
            outer-ty
            outer-start
            outer-end
            inner
            inner-ty
            inner-start
            inner-end
            body)
          (let
            [outer-locals : sym_i64_env.SymI64Env
              (if (compiler-load-session-state-lazy-qualified-observer-exhaustive?
                state)
                (compiler-load-session-state-lazy-demand-bind-local-exhaustive
                  state
                  locals
                  outer)
                (sym_i64_env.sym-i64-bind-id locals outer 1))]
            [body-locals : sym_i64_env.SymI64Env
              (if (compiler-load-session-state-lazy-qualified-observer-exhaustive?
                state)
                (compiler-load-session-state-lazy-demand-bind-local-exhaustive
                  state
                  outer-locals
                  inner)
                (sym_i64_env.sym-i64-bind-id outer-locals inner 1))]
            (compiler-load-lazy-alias-demand-merge
              (compiler-load-session-state-lazy-type-demand
                state
                outer-ty
                alias
                canonical
                summary
                locals)
              (compiler-load-lazy-alias-demand-merge
                (compiler-load-session-state-lazy-type-demand
                  state
                  inner-ty
                  alias
                  canonical
                  summary
                  locals)
                (compiler-load-lazy-alias-demand-merge
                  (compiler-load-session-state-lazy-expr-demand
                    state
                    outer-start
                    alias
                    canonical
                    summary
                    locals)
                  (compiler-load-lazy-alias-demand-merge
                    (compiler-load-session-state-lazy-expr-demand
                      state
                      outer-end
                      alias
                      canonical
                      summary
                      locals)
                    (compiler-load-lazy-alias-demand-merge
                      (compiler-load-session-state-lazy-expr-demand
                        state
                        inner-start
                        alias
                        canonical
                        summary
                        locals)
                      (compiler-load-lazy-alias-demand-merge
                        (compiler-load-session-state-lazy-expr-demand
                          state
                          inner-end
                          alias
                          canonical
                          summary
                          locals)
                        (compiler-load-session-state-lazy-expr-demand
                          state
                          body
                          alias
                          canonical
                          summary
                          body-locals))))))))])]
    [(ForeachActive lane body)
      (compiler-load-session-state-lazy-expr-demand
        state
        body
        alias
        canonical
        summary
        (if (compiler-load-session-state-lazy-qualified-observer-exhaustive?
          state)
          (compiler-load-session-state-lazy-demand-bind-local-exhaustive
            state
            locals
            lane)
          (sym_i64_env.sym-i64-bind-id locals lane 1)))]
    [(SpmdReduce reduce-box)
      (match (__tl-box-place reduce-box)
        [(Reduce _ index ty start end init value)
          (compiler-load-lazy-alias-demand-merge
            (compiler-load-session-state-lazy-type-demand
              state
              ty
              alias
              canonical
              summary
              locals)
            (compiler-load-lazy-alias-demand-merge
              (compiler-load-session-state-lazy-expr-demand
                state
                start
                alias
                canonical
                summary
                locals)
              (compiler-load-lazy-alias-demand-merge
                (compiler-load-session-state-lazy-expr-demand
                  state
                  end
                  alias
                  canonical
                  summary
                  locals)
                (compiler-load-lazy-alias-demand-merge
                  (compiler-load-session-state-lazy-expr-demand
                    state
                    init
                    alias
                    canonical
                    summary
                    locals)
                  (compiler-load-session-state-lazy-expr-demand
                    state
                    value
                    alias
                    canonical
                    summary
                    (if (compiler-load-session-state-lazy-qualified-observer-exhaustive?
                      state)
                      (compiler-load-session-state-lazy-demand-bind-local-exhaustive
                        state
                        locals
                        index)
                      (sym_i64_env.sym-i64-bind-id locals index 1)))))))])]
    [(SpmdScan scan-box)
      (match (__tl-box-place scan-box)
        [(Scan _ index ty start end prefix prefix-ty init value body)
          (let
            ;; The prefix binding's declared type is a type position too.
            [prefix-type : ast.AstMaybeType (ast.AstMaybeType.Some prefix-ty)]
            [value-locals : sym_i64_env.SymI64Env
              (if (compiler-load-session-state-lazy-qualified-observer-exhaustive?
                state)
                (compiler-load-session-state-lazy-demand-bind-local-exhaustive
                  state
                  locals
                  index)
                (sym_i64_env.sym-i64-bind-id locals index 1))]
            [body-locals : sym_i64_env.SymI64Env
              (if (compiler-load-session-state-lazy-qualified-observer-exhaustive?
                state)
                (compiler-load-session-state-lazy-demand-bind-local-exhaustive
                  state
                  value-locals
                  prefix)
                (sym_i64_env.sym-i64-bind-id value-locals prefix 1))]
            (compiler-load-lazy-alias-demand-merge
              (compiler-load-lazy-alias-demand-merge
                (compiler-load-session-state-lazy-type-demand
                  state
                  ty
                  alias
                  canonical
                  summary
                  locals)
                (compiler-load-session-state-lazy-maybe-type-demand
                  state
                  (& prefix-type)
                  alias
                  canonical
                  summary
                  locals))
              (compiler-load-lazy-alias-demand-merge
                (compiler-load-session-state-lazy-expr-demand
                  state
                  start
                  alias
                  canonical
                  summary
                  locals)
                (compiler-load-lazy-alias-demand-merge
                  (compiler-load-session-state-lazy-expr-demand
                    state
                    end
                    alias
                    canonical
                    summary
                    locals)
                  (compiler-load-lazy-alias-demand-merge
                    (compiler-load-session-state-lazy-expr-demand
                      state
                      init
                      alias
                      canonical
                      summary
                      locals)
                    (compiler-load-lazy-alias-demand-merge
                      (compiler-load-session-state-lazy-expr-demand
                        state
                        value
                        alias
                        canonical
                        summary
                        value-locals)
                      (compiler-load-session-state-lazy-expr-demand
                        state
                        body
                        alias
                        canonical
                        summary
                        body-locals)))))))])]
    [(SpmdCompact compact-box)
      (match (__tl-box-place compact-box)
        [(Compact index index-ty start end slot slot-ty init keep body)
          (let
            [keep-locals : sym_i64_env.SymI64Env
              (if (compiler-load-session-state-lazy-qualified-observer-exhaustive?
                state)
                (compiler-load-session-state-lazy-demand-bind-local-exhaustive
                  state
                  locals
                  index)
                (sym_i64_env.sym-i64-bind-id locals index 1))]
            [body-locals : sym_i64_env.SymI64Env
              (if (compiler-load-session-state-lazy-qualified-observer-exhaustive?
                state)
                (compiler-load-session-state-lazy-demand-bind-local-exhaustive
                  state
                  keep-locals
                  slot)
                (sym_i64_env.sym-i64-bind-id keep-locals slot 1))]
            (compiler-load-lazy-alias-demand-merge
              (compiler-load-session-state-lazy-type-demand
                state
                index-ty
                alias
                canonical
                summary
                locals)
              (compiler-load-lazy-alias-demand-merge
                (compiler-load-session-state-lazy-type-demand
                  state
                  slot-ty
                  alias
                  canonical
                  summary
                  locals)
                (compiler-load-lazy-alias-demand-merge
                  (compiler-load-session-state-lazy-expr-demand
                    state
                    start
                    alias
                    canonical
                    summary
                    locals)
                  (compiler-load-lazy-alias-demand-merge
                    (compiler-load-session-state-lazy-expr-demand
                      state
                      end
                      alias
                      canonical
                      summary
                      locals)
                    (compiler-load-lazy-alias-demand-merge
                      (compiler-load-session-state-lazy-expr-demand
                        state
                        init
                        alias
                        canonical
                        summary
                        locals)
                      (compiler-load-lazy-alias-demand-merge
                        (compiler-load-session-state-lazy-expr-demand
                          state
                          keep
                          alias
                          canonical
                          summary
                          keep-locals)
                        (compiler-load-session-state-lazy-expr-demand
                          state
                          body
                          alias
                          canonical
                          summary
                          body-locals))))))))])]
    [(or (Comptime inner) (Quote inner) (Quasiquote inner) (Unquote inner)
         (UnquoteSplicing inner))
      (if (compiler-load-session-state-lazy-qualified-observer-exhaustive?
        state)
        (compiler-load-session-state-lazy-expr-demand
          state
          inner
          alias
          canonical
          summary
          locals)
        (compiler-load-lazy-alias-demand-unknown))]
    ;; Macro-generated and uncommon AST shapes are an explicit eager fence.
    [(or (MacroExpansion _ _ _) (ArrayTake _ _ _) (WithRegion _ _)
         (WithResource _) (BracketClause _) (PtrAddrOf _) (PtrRead _)
         (PtrWrite _ _) (PtrOffset _ _) (PtrCast _ _) (PtrToInt _)
         (IntToPtr _ _) (StringData _) (StringFromBytes _ _) (ArrayData _)
         (CpuIdEax _ _) (CpuIdEbx _ _) (CpuIdEcx _ _) (CpuIdEdx _ _) (Xgetbv _)
         (Syscall _) (ForOwnedState _) (ForOwnedStep _))
      (compiler-load-lazy-alias-demand-unknown)]
    [_
      (ast.ast-expr-fold-children
        (ast.ast-node-get node-id)
        compiler-load-lazy-alias-demand-merge
        (compiler-load-lazy-alias-demand-none)
        compiler-load-lazy-expr-demand-hook
        compiler-load-lazy-type-id-demand-hook
        compiler-load-lazy-type-demand-hook
        compiler-load-lazy-pattern-demand-hook
        state
        alias
        canonical
        summary
        locals)]))

(define (compiler-load-session-state-lazy-module-macro-demand
  [state : (& CompilerLoadSessionState)]
  [call-id : i64]
  [alias : i64]
  [canonical : i64]
  [summary : (& summary CompilerLoadSurfaceSummary)]
  [locals : sym_i64_env.SymI64Env]) : CompilerLoadLazyAliasDemand
  ;; A module macro can introduce declarations that are not visible in the
  ;; static surface. If its direct macro name belongs to this import (through
  ;; either its local alias or canonical module ID), retain the source module
  ;; instead of assuming a later typechecker fast path can materialize it.
  ;; This keeps arbitrary generated-module macros correct.
  (let
    [spanned : i64 (ast.ast-expr-span-wrapper-inner call-id)]
    (if (>= spanned 0)
      (compiler-load-session-state-lazy-module-macro-demand
        state
        spanned
        alias
        canonical
        summary
        locals)
      (match (ast.ast-node-get call-id)
        [(Call func args)
          (let
            [function-demand : CompilerLoadLazyAliasDemand
              (compiler-load-session-state-lazy-module-macro-demand
                state
                func
                alias
                canonical
                summary
                locals)]
            [macro-demand : CompilerLoadLazyAliasDemand
              (if function-demand.direct
                (compiler-load-lazy-alias-demand-unknown)
                function-demand)]
            (compiler-load-lazy-alias-demand-merge
              macro-demand
              (compiler-load-session-state-lazy-expr-list-demand
                state
                (& args)
                alias
                canonical
                summary
                locals)))]
        [(Var name)
          (let
            [name-demand : CompilerLoadLazyAliasDemand
              (compiler-load-session-state-lazy-name-demand
                state
                name
                alias
                canonical
                summary
                locals
                true)]
            (if (or
              name-demand.direct
              (compiler-load-session-state-lazy-name-qualified-by-id?
                state
                name
                summary.module-id))
              (compiler-load-lazy-alias-demand-unknown)
              name-demand))]
        [_ (compiler-load-lazy-alias-demand-unknown)]))))

(define (compiler-load-lazy-module-macro-qualified-by?
  [state : (& CompilerLoadSessionState)]
  [call-id : i64]
  [module-id : i64]) : bool
  ;; A moduleless source file has a path-derived summary ID, but a caller can
  ;; still invoke its macro through the canonical dotted import ID. Keep that
  ;; import loaded when the macro target uses that spelling.
  (let
    [spanned : i64 (ast.ast-expr-span-wrapper-inner call-id)]
    (if (>= spanned 0)
      (compiler-load-lazy-module-macro-qualified-by? state spanned module-id)
      (match (ast.ast-node-get call-id)
        [(Call func _)
          (compiler-load-lazy-module-macro-qualified-by? state func module-id)]
        [(Var name)
          (compiler-load-session-state-lazy-name-qualified-by-id?
            state
            name
            module-id)]
        [_ false]))))

(define (compiler-load-lazy-decl-module-macro-qualified-by?
  [state : (& CompilerLoadSessionState)]
  [decl : (& ast.AstDecl)]
  [module-id : i64]) : bool
  (match decl
    [(ModuleBody _ body)
      (compiler-load-lazy-decl-list-module-macro-qualified-by?
        state
        (& (deref body))
        module-id)]
    [(Import decl-meta (Spec (Macro info) _ _ _ _))
      (compiler-load-lazy-module-macro-qualified-by? state info.call module-id)]
    [(Unsafe inner)
      (compiler-load-lazy-decl-module-macro-qualified-by?
        state
        (& (deref inner))
        module-id)]
    [_ false]))

(define (compiler-load-lazy-decl-list-module-macro-qualified-by?
  [state : (& CompilerLoadSessionState)]
  [decls : (& ast.AstDeclList)]
  [module-id : i64]) : bool
  (let
    [count : i64 (ast.ast-decl-list-len decls)]
    (for [index (iterator.range 0 count)]
      (when
        (compiler-load-lazy-decl-module-macro-qualified-by?
          state
          (ast.ast-decl-list-ref-borrowed decls index)
          module-id)
        (return true)))
    false))

(define (compiler-load-session-state-lazy-generated-meta-demand
  [state : (& CompilerLoadSessionState)]
  [meta : (& ast.AstGeneratedDeclMeta)]
  [alias : i64]
  [canonical : i64]
  [summary : (& summary CompilerLoadSurfaceSummary)]
  [locals : sym_i64_env.SymI64Env]) : CompilerLoadLazyAliasDemand
  (match meta
    [(No) (compiler-load-lazy-alias-demand-none)]
    [(Some _ _ args _)
      (compiler-load-session-state-lazy-expr-list-demand
        state
        (& args)
        alias
        canonical
        summary
        locals)]))

;; Each defdispatch variant names a function as a value reference does.
(define (compiler-load-session-state-lazy-dispatch-variants-demand
  [state : (& CompilerLoadSessionState)]
  [variants : (& variants ast.AstDispatchVariantList)]
  [alias : i64]
  [canonical : i64]
  [summary : (& summary CompilerLoadSurfaceSummary)]
  [locals : sym_i64_env.SymI64Env]) : CompilerLoadLazyAliasDemand
  (let
    [demand : CompilerLoadLazyAliasDemand
      (compiler-load-lazy-alias-demand-none)]
    (for [index (iterator.range 0 variants.len)]
      (match (ast.ast-dispatch-variant-list-get
        variants
        index
        (ast.ast-dispatch-variant-fallback))
        [(Variant _ name)
          (set!
            demand
            (compiler-load-lazy-alias-demand-merge
              demand
              (compiler-load-session-state-lazy-name-demand
                state
                name
                alias
                canonical
                summary
                locals
                true)))]))
    demand))

(define (compiler-load-session-state-lazy-decl-demand-inner
  [state : (& CompilerLoadSessionState)]
  [decl : (& ast.AstDecl)]
  [alias : i64]
  [canonical : i64]
  [summary : (& summary CompilerLoadSurfaceSummary)]
  [locals : sym_i64_env.SymI64Env]) : CompilerLoadLazyAliasDemand
  (match decl
    [(or (Module _) (IncludeStr _ _) (IncludeStrComptime _ _)
         (IncludeStrLzss _ _) (IncludeBin _ _))
      (compiler-load-lazy-alias-demand-none)]
    [(DefDispatch _ _ variants)
      (compiler-load-session-state-lazy-dispatch-variants-demand
        state
        variants
        alias
        canonical
        summary
        locals)]
    [(ModuleBody _ body)
      (compiler-load-session-state-lazy-decl-list-demand
        state
        body
        alias
        canonical
        summary
        locals)]
    [(Def decl-meta _ maybe-ty body)
      (compiler-load-lazy-alias-demand-merge
        (compiler-load-session-state-lazy-maybe-type-demand
          state
          (& maybe-ty)
          alias
          canonical
          summary
          locals)
        (compiler-load-session-state-lazy-expr-demand
          state
          body
          alias
          canonical
          summary
          locals))]
    [(DefFn decl-meta _ params ret body _)
      (compiler-load-lazy-alias-demand-merge
        (compiler-load-session-state-lazy-param-list-demand
          state
          params
          alias
          canonical
          summary
          locals)
        (compiler-load-lazy-alias-demand-merge
          (compiler-load-session-state-lazy-type-demand
            state
            ret
            alias
            canonical
            summary
            locals)
          (compiler-load-session-state-lazy-expr-demand
            state
            body
            alias
            canonical
            summary
            (compiler-load-session-state-lazy-param-list-locals
              state
              params
              locals))))]
    [(DefMacro decl-meta _ params ret body)
      (if (compiler-load-session-state-lazy-qualified-observer-exhaustive?
        state)
        (compiler-load-lazy-alias-demand-merge
          (compiler-load-session-state-lazy-macro-param-list-demand
            state
            params
            alias
            canonical
            summary
            locals)
          (compiler-load-lazy-alias-demand-merge
            (compiler-load-session-state-lazy-type-demand
              state
              ret
              alias
              canonical
              summary
              locals)
            (compiler-load-session-state-lazy-expr-demand
              state
              body
              alias
              canonical
              summary
              (compiler-load-session-state-lazy-macro-param-list-locals
                state
                params
                locals))))
        (compiler-load-lazy-alias-demand-unknown))]
    ;; These name other modules through their types; only a cleanup owner's
    ;; hooks and a typed varargs tail are not walked, so those stay eager.
    ;; Outside a cleanup owner the checker rejects hooks unresolved (#9682).
    [(Extern decl-meta _ _ metadata ty)
      (match metadata
        [(Metadata (CVarargsTyped _) _ _ _ _)
          (compiler-load-lazy-alias-demand-unknown)]
        [_
          (compiler-load-session-state-lazy-type-demand
            state
            ty
            alias
            canonical
            summary
            locals)])]
    [(or (DefEnum _ _ cleanup variants)
         (DefEnumLifetimes _ _ _ cleanup variants))
      (if (ast.ast-enum-cleanup? cleanup)
        (compiler-load-lazy-alias-demand-unknown)
        (compiler-load-session-state-lazy-variant-list-demand
          state
          variants
          alias
          canonical
          summary
          locals))]
    [(or (DefStruct _ _ _ cleanup fields)
         (DefStructLifetimes _ _ _ _ cleanup fields))
      (if (ast.ast-struct-cleanup? cleanup)
        (compiler-load-lazy-alias-demand-unknown)
        (compiler-load-session-state-lazy-field-list-demand
          state
          fields
          alias
          canonical
          summary
          locals))]
    [(Import decl-meta (Spec (Macro info) _ _ _ _))
      (compiler-load-session-state-lazy-module-macro-demand
        state
        info.call
        alias
        canonical
        summary
        locals)]
    [(Import decl-meta (Spec (MacroDecls _) _ _ _ _))
      (compiler-load-lazy-alias-demand-unknown)]
    [(Import decl-meta _) (compiler-load-lazy-alias-demand-none)]
    [(Test _ body _ _)
      (compiler-load-session-state-lazy-expr-demand
        state
        body
        alias
        canonical
        summary
        locals)]
    [(Unsafe inner)
      ;; ast-decl-comptime-only? and ast-decl-generated-meta-ref recurse through
      ;; Unsafe, so the outer dispatcher has already accounted for metadata.
      (compiler-load-session-state-lazy-decl-demand-inner
        state
        inner
        alias
        canonical
        summary
        locals)]))

(define (compiler-load-session-state-lazy-decl-demand
  [state : (& CompilerLoadSessionState)]
  [decl : (& ast.AstDecl)]
  [alias : i64]
  [canonical : i64]
  [summary : (& summary CompilerLoadSurfaceSummary)]
  [locals : sym_i64_env.SymI64Env]) : CompilerLoadLazyAliasDemand
  (if (ast.ast-decl-comptime-only? decl)
    (if (compiler-load-session-state-lazy-qualified-observer-exhaustive? state)
      (compiler-load-lazy-alias-demand-merge
        (compiler-load-session-state-lazy-generated-meta-demand
          state
          (ast.ast-decl-generated-meta-ref decl)
          alias
          canonical
          summary
          locals)
        (compiler-load-session-state-lazy-decl-demand-inner
          state
          decl
          alias
          canonical
          summary
          locals))
      (compiler-load-lazy-alias-demand-unknown))
    (compiler-load-session-state-lazy-decl-demand-inner
      state
      decl
      alias
      canonical
      summary
      locals)))

(define (compiler-load-session-state-lazy-decl-list-demand
  [state : (& CompilerLoadSessionState)]
  [decls : (& ast.AstDeclList)]
  [alias : i64]
  [canonical : i64]
  [summary : (& summary CompilerLoadSurfaceSummary)]
  [locals : sym_i64_env.SymI64Env]) : CompilerLoadLazyAliasDemand
  (let
    [count : i64 (ast.ast-decl-list-len decls)]
    [out : CompilerLoadLazyAliasDemand (compiler-load-lazy-alias-demand-none)]
    (for [index (iterator.range 0 count)]
      (let
        [head : CompilerLoadLazyAliasDemand
          (compiler-load-session-state-lazy-decl-demand
            state
            (ast.ast-decl-list-ref-borrowed decls index)
            alias
            canonical
            summary
            locals)]
        (set! out (compiler-load-lazy-alias-demand-merge out head))
        ;; Every policy loads on a qualified use too; only an observer reads on.
        (when
          (or
            head.unknown
            (and
              head.qualified
              (not
                (compiler-load-session-state-lazy-qualified-observer-active?
                  state))))
          (return out))))
    out))

(define (compiler-load-lazy-empty-surface-summary) : CompilerLoadSurfaceSummary
  ;; The first structural pass only decides whether a qualified or unresolved
  ;; use already forces loading. It deliberately has no visible names, so a
  ;; possible direct-name use still asks the real summary cache for policy.
  (CompilerLoadSurfaceSummary
    cbi.compiler-builtin-id-fix-empty
    cbi.compiler-builtin-id-fix-empty
    false
    false
    cbi.compiler-builtin-id-fix-empty
    ""
    ""
    (compiler-load-surface-import-list-empty)
    (compiler-load-surface-decl-list-empty)
    false
    false
    false
    false
    (CompilerLoadLazyImportDirect)))

(define (compiler-load-leading-plain-import? [decl : (& ast.AstDecl)]) : bool
  (match decl
    [(Module _) true]
    [(Import _ (Spec kind _ _ _ _))
      (not (compiler-load-macro-import-kind? kind))]
    [_ false]))

;; What lazy-import demand scans for every import of a file. Imports are
;; collected before a module's other forms (SPEC 4.4.4), so a use or macro
;; anywhere in the file can need an import, wherever the import is written.
;; Leading plain imports cannot demand an alias, so each file drops them once.
;; Copy the remaining declaration rows into an owned list so the scan outlives
;; callers that move the source list into the loader; the rows are shallow,
;; and their parser origins alias the source slots.
(define (compiler-load-decl-slice-copy
  [source : (& ast.AstDeclList)]
  [start : i64]
  [count : i64]) : ast.AstDeclList
  (let
    [out : ast.AstDeclList (ast.ast-decl-list-with-capacity count)]
    (for [index (iterator.range 0 count)]
      (ast.ast-decl-list-push-from
        (&mut out)
        (& source.slots)
        (+ source.offset start index)))
    (when
      (> count 0)
      (parser.compiler-parse-decl-origin-register-alias-record!
        (& out)
        0
        count
        (parser.compiler-parse-decl-list-storage-key source)
        (+ source.offset start)
        false))
    out))

(define (compiler-load-importer-scan-decls [decls : (& ast.AstDeclList)]) : ast.AstDeclList
  (let
    [skip : i64 (compiler-load-importer-scan-skip decls)]
    (compiler-load-decl-slice-copy decls skip (- decls.len skip))))

(define (compiler-load-importer-scan-skip [decls : (& ast.AstDeclList)]) : i64
  (for [index (iterator.range 0 decls.len)]
    (unless
      (compiler-load-leading-plain-import?
        (ast.ast-decl-list-ref-borrowed decls index))
      (return index)))
  decls.len)

(define (compiler-load-session-state-lazy-import-preload-demand
  [state : (& CompilerLoadSessionState)]
  [candidate : bool]
  [alias : ast.AstMaybeImportAlias]
  [rest : (& ast.AstDeclList)]
  [pools : ast.AstNodePoolContext]) : CompilerLoadLazyAliasDemand
  ;; Most real module imports are immediately used through `alias.member`.
  ;; Such use (and any unresolved generated use) must load anyway, so avoid a
  ;; speculative second parse that only creates a summary we cannot use.
  ;; Direct names remain summary-driven because their ownership and policy are
  ;; part of the imported module surface.
  (let
    [saved : ast.AstPoolSelection (ast.ast-pool-selection-save)]
    [_install-pools : unit
      (unsafe
        (ast.ast-node-pool-context-install! pools))]
    [result : CompilerLoadLazyAliasDemand
      (if candidate
        (match alias
          [(Some alias-name)
            (if (compiler-load-session-state-lazy-qualified-observer-active?
              state)
              (let
                [bound-6 (compiler-load-lazy-empty-surface-summary)]
                (compiler-load-session-state-lazy-decl-list-demand
                  state
                  rest
                  alias-name
                  cbi.compiler-builtin-id-fix-empty
                  bound-6
                  (sym_i64_env.sym-i64-empty)))
              (with-scratch
                (let
                  [bound-6 (compiler-load-lazy-empty-surface-summary)]
                  [d : CompilerLoadLazyAliasDemand
                    (compiler-load-session-state-lazy-decl-list-demand
                      state
                      rest
                      alias-name
                      cbi.compiler-builtin-id-fix-empty
                      bound-6
                      (sym_i64_env.sym-i64-empty))]
                  (CompilerLoadLazyAliasDemand
                    d.qualified
                    d.direct
                    d.unknown
                    (sym_i64_env.sym-i64-empty)))))]
          [(No) (compiler-load-lazy-alias-demand-none)])
        (compiler-load-lazy-alias-demand-none))]
    (unsafe
      (ast.ast-pool-selection-restore! saved))
    result))

;; Serial/test compatibility adapter. Stateful loader traversal must use
;; compiler-load-session-state-lazy-import-preload-demand directly.
(define (compiler-load-lazy-import-preload-demand
  [candidate : bool]
  [alias : ast.AstMaybeImportAlias]
  [rest : (& ast.AstDeclList)]
  [pools : ast.AstNodePoolContext]) : CompilerLoadLazyAliasDemand
  (compiler-load-session-state-lazy-import-preload-demand
    (& compiler-load-active-session-state)
    candidate
    alias
    rest
    pools))

(define (compiler-load-session-state-lazy-import-preload-candidate?
  [load-state : (& CompilerLoadSessionState)]
  [importer-path : (& str)]
  [kind : (& ast.AstImportKind)]
  [alias : ast.AstMaybeImportAlias]) : bool
  (and
    (compiler-load-session-state-lazy-imports-enabled? load-state)
    (not (compiler-load-prelude-importer? importer-path))
    (match kind
      [(Module) true]
      [_ false])
    (match alias
      [(Some _) true]
      [(No) false])))

;; Serial/test compatibility adapter. Stateful loader traversal must use the
;; session-explicit candidate above.
(define (compiler-load-lazy-import-preload-candidate?
  [importer-path : (& str)]
  [kind : (& ast.AstImportKind)]
  [alias : ast.AstMaybeImportAlias]) : bool
  (compiler-load-session-state-lazy-import-preload-candidate?
    (& compiler-load-active-session-state)
    importer-path
    kind
    alias))

(define (compiler-load-lazy-preload-settled-path
  [load-state : (&mut CompilerLoadSessionState)]
  [tli-hit : bool]
  [import-path : (& str)]
  [resolved : (& str)]
  [stdlib-roots : (& svec.Vec)]) : ResultPkgResolve
  (if (and tli-hit (compiler-load-string-prefix-at? import-path "stdlib." 0))
    (compiler-load-resolve-stdlib-module-path-with-state
      load-state
      (cdiag.compiler-diagnostic-shown-path resolved)
      stdlib-roots)
    (Ok (string.copy resolved))))

(define (compiler-load-lazy-import-preload-summary-with-state-and-pools
  [load-state : (&mut CompilerLoadSessionState)]
  [resolved : (& str)]
  [resolved-id : i64]
  [stdlib-roots : (& svec.Vec)]
  [expected-module : ast.AstMaybeModuleName]
  [import-root : (& str)]
  [cfgs : sym_i64_env.SymI64Env]
  [pools : ast.AstNodePoolContext]) : unit
  (compiler-load-surface-summary-ensure-with-pools
    load-state
    resolved
    resolved-id
    stdlib-roots
    expected-module
    import-root
    cfgs
    pools))

(define (compiler-load-lazy-import-preload-summary-with-pools
  [resolved : (& str)]
  [resolved-id : i64]
  [stdlib-roots : (& svec.Vec)]
  [expected-module : ast.AstMaybeModuleName]
  [import-root : (& str)]
  [cfgs : sym_i64_env.SymI64Env]
  [pools : ast.AstNodePoolContext]) : unit
  (compiler-load-lazy-import-preload-summary-with-state-and-pools
    (&mut compiler-load-active-session-state)
    resolved
    resolved-id
    stdlib-roots
    expected-module
    import-root
    cfgs
    pools))

;; A moduleless import target reachable only next to its importer (neither
;; stdlib-prefixed nor under a configured root) is the dotted successor of a
;; legacy string-path import: its declarations belong to the importing
;; compilation and must be typechecked even while nothing references them.
;; Module-declared, stdlib, or root-resident targets are library units that
;; lazy loading may skip while they stay unused.
(define (compiler-load-canonical-path-under-roots?
  [cwd : (& str)]
  [path : (& str)]
  [roots : (& svec.Vec)]
  [count : i64]) : bool
  (let
    [full : String (compiler-load-canonical-path-at cwd path)]
    (for [index (iterator.range 0 count)]
      (let
        [raw : String (svec.get roots index "")]
        (when
          (> (string.string-length (& raw)) 0)
          (let
            [root : String (compiler-load-canonical-path-at cwd (& raw))]
            (when
              (compiler-load-cache-path-under-root? (& full) (& root))
              (return true)))))))
  false)

(define (compiler-load-lazy-import-include-semantics?
  [summary : (& summary CompilerLoadSurfaceSummary)]
  [_resolved : (& str)]
  [cwd : (& str)]
  [stdlib-roots : (& svec.Vec)]) : bool
  (and
    (not summary.explicit-module)
    (not (compiler-load-stdlib-import? summary.source-path))
    (not (compiler-load-embedded-path? summary.source-path))
    (not
      (compiler-load-canonical-path-under-roots?
        cwd
        summary.source-path
        stdlib-roots
        (svec.len stdlib-roots)))))

(define (compiler-load-lazy-import-skip-with-state?
  [load-state : (& CompilerLoadSessionState)]
  [importer-path : (& str)]
  [kind : (& ast.AstImportKind)]
  [resolved : (& str)]
  [resolved-id : i64]
  [expected-module : ast.AstMaybeModuleName]
  [alias : ast.AstMaybeImportAlias]
  [rest : (& ast.AstDeclList)]
  [pools : ast.AstNodePoolContext]
  [preload-demand : CompilerLoadLazyAliasDemand]
  [stdlib-roots : (& svec.Vec)]) : bool
  (let
    [saved : ast.AstPoolSelection (ast.ast-pool-selection-save)]
    [_install-pools : unit
      (unsafe
        (ast.ast-node-pool-context-install! pools))]
    [result : bool
      (if (or
        (not (compiler-load-session-state-lazy-imports-enabled? load-state))
        (compiler-load-session-state-reflection-observable? load-state)
        (compiler-load-prelude-importer? importer-path))
        false
        (match (compiler-load-session-state-surface-summary-find-source
          load-state
          resolved-id)
          [(CompilerLoadNoSurfaceSummary) false]
          [(CompilerLoadSomeSurfaceSummary summary)
            (if (compiler-load-lazy-import-include-semantics?
              summary
              (& (string.copy resolved))
              (& (compiler-load-session-invocation-paths-ref load-state).cwd)
              stdlib-roots)
              false
              (let
                [policy : CompilerLoadLazyImportPolicy summary.lazy-policy]
                (match kind
                  [(Module)
                    (let
                      [import-module-id : i64
                        (match expected-module
                          [(Some module-id) module-id]
                          [(No) summary.module-id])]
                      ;; The full canonical path a use may spell (SPEC 4.4.3): a
                      ;; declared module keeps its declaration identity, while a
                      ;; moduleless source takes the identity this import gives
                      ;; it. Its speculative summary ID is only path-derived.
                      [canonical-id : i64
                        (if summary.explicit-module
                          summary.declaration-module-id
                          import-module-id)]
                      (if (compiler-load-lazy-decl-list-module-macro-qualified-by?
                        load-state
                        rest
                        import-module-id)
                        false
                        (match alias
                          [(Some alias-name)
                            (match policy
                              [(CompilerLoadLazyImportEager) false]
                              [(CompilerLoadLazyImportQualified)
                                (not
                                  (if (compiler-load-session-state-lazy-qualified-observer-active?
                                    load-state)
                                    (compiler-load-lazy-alias-demand-requires-load?
                                      policy
                                      (compiler-load-session-state-lazy-decl-list-demand
                                        load-state
                                        rest
                                        alias-name
                                        canonical-id
                                        summary
                                        (sym_i64_env.sym-i64-empty)))
                                    (with-scratch
                                      (compiler-load-lazy-alias-demand-requires-load?
                                        policy
                                        (compiler-load-session-state-lazy-decl-list-demand
                                          load-state
                                          rest
                                          alias-name
                                          canonical-id
                                          summary
                                          (sym_i64_env.sym-i64-empty))))))]
                              [(CompilerLoadLazyImportDirect)
                                (if preload-demand.direct
                                  false
                                  (not
                                    (if (compiler-load-session-state-lazy-qualified-observer-active?
                                      load-state)
                                      (compiler-load-lazy-alias-demand-requires-load?
                                        policy
                                        (compiler-load-session-state-lazy-decl-list-demand
                                          load-state
                                          rest
                                          alias-name
                                          canonical-id
                                          summary
                                          (sym_i64_env.sym-i64-empty)))
                                      (with-scratch
                                        (compiler-load-lazy-alias-demand-requires-load?
                                          policy
                                          (compiler-load-session-state-lazy-decl-list-demand
                                            load-state
                                            rest
                                            alias-name
                                            canonical-id
                                            summary
                                            (sym_i64_env.sym-i64-empty)))))))])]
                          [(No) false])))]
                  [_ false])))]))]
    (unsafe
      (ast.ast-pool-selection-restore! saved))
    result))

(define (compiler-load-lazy-import-skip?
  [importer-path : (& str)]
  [kind : (& ast.AstImportKind)]
  [resolved : (& str)]
  [resolved-id : i64]
  [expected-module : ast.AstMaybeModuleName]
  [alias : ast.AstMaybeImportAlias]
  [rest : (& ast.AstDeclList)]
  [pools : ast.AstNodePoolContext]
  [preload-demand : CompilerLoadLazyAliasDemand]
  [stdlib-roots : (& svec.Vec)]) : bool
  (compiler-load-lazy-import-skip-with-state?
    (& compiler-load-active-session-state)
    importer-path
    kind
    resolved
    resolved-id
    expected-module
    alias
    rest
    pools
    preload-demand
    stdlib-roots))

(define (compiler-load-surface-zero-span) : ast.AstSourceSpan
  (ast.ast-source-span 0 0 0 0))

(define (compiler-load-surface-module-maybe
  [module-name : ast.AstMaybeModuleName]) : CompilerLoadSurfaceMaybeString
  (match module-name
    [(No) (CompilerLoadSurfaceNoString)]
    [(Some name) (CompilerLoadSurfaceSomeString (ci.intern-str name))]))

(define (compiler-load-surface-alias-maybe [alias : ast.AstMaybeImportAlias]) : CompilerLoadSurfaceMaybeString
  (match alias
    [(No) (CompilerLoadSurfaceNoString)]
    [(Some name) (CompilerLoadSurfaceSomeString (ci.intern-str name))]))

(define (compiler-load-surface-import-kind [kind : (& ast.AstImportKind)]) : CompilerLoadSurfaceImportKind
  (match kind
    [(or (Module) (ModuleAll) (ModuleItem _)) (CompilerLoadSurfaceImportModule)]
    [(Macro _) (CompilerLoadSurfaceImportMacro)]
    [(MacroDecls _) (CompilerLoadSurfaceImportMacroDecls)]))

(define (compiler-load-surface-import-decl-emitting?
  [kind : (& ast.AstImportKind)]) : bool
  (match kind
    [(MacroDecls _) true]
    [_ false]))

(define (compiler-load-surface-import-default-alias
  [kind : (& ast.AstImportKind)]
  [import-path : (& str)]) : CompilerLoadSurfaceMaybeString
  (match kind
    [(Module)
      (CompilerLoadSurfaceSomeString
        (parser.parse-ast-dotted-import-default-alias import-path))]
    [_ (CompilerLoadSurfaceNoString)]))

(define (compiler-load-surface-macro-result-kind [ret : (& ast.AstType)]) : CompilerLoadSurfaceMacroResultKind
  (match ret
    [(Expr) (CompilerLoadSurfaceMacroExpr)]
    [(Var name)
      (cond
        [(or
            (= name cbi.compiler-builtin-id-fix-Expr)
            (= name cbi.compiler-builtin-id-fix-expr))
          (CompilerLoadSurfaceMacroExpr)]
        [(or
            (= name cbi.compiler-builtin-id-fix-Module)
            (= name cbi.compiler-builtin-id-fix-module))
          (CompilerLoadSurfaceMacroModule)]
        [(or
            (= name cbi.compiler-builtin-id-fix-Decls)
            (= name cbi.compiler-builtin-id-fix-decls))
          (CompilerLoadSurfaceMacroDecls)]
        [else (CompilerLoadSurfaceMacroOther)])]
    [_ (CompilerLoadSurfaceMacroOther)]))

(define (compiler-load-surface-macro-result-decl-emitting?
  [ret : (& ast.AstType)]) : bool
  (match (compiler-load-surface-macro-result-kind ret)
    [(or (CompilerLoadSurfaceMacroModule) (CompilerLoadSurfaceMacroDecls)) true]
    [_ false]))

(define (compiler-load-surface-fn-export? [export : ast.AstFnExport]) : bool
  (match export
    [(No) false]
    [(or (Export _) (CExport _)) true]))

(define (compiler-load-surface-generated-meta?
  [meta : (& ast.AstGeneratedDeclMeta)]) : bool
  (match meta
    [(No) false]
    [(Some _ _ _ _) true]))

(define (compiler-load-surface-field-list-cleanup?
  [fields : (& fields ast.AstFieldDefList)]) : bool
  (compiler-load-surface-field-list-cleanup-at? (& fields)))

(define (compiler-load-surface-field-list-cleanup-at?
  [fields : (& fields ast.AstFieldDefList)]) : bool
  (for [index (iterator.range 0 (ast.ast-field-def-list-len fields))]
    (match (ast.ast-field-def-list-get
      fields
      index
      (ast.ast-field-def-fallback))
      [(Def _ _ cleanup _)
        (when (ast.ast-field-cleanup? cleanup) (return true))
        unit]))
  false)

(define (compiler-load-surface-variant-payload-cleanup?
  [cleanups : (& ast.AstVariantPayloadCleanupList)]) : bool
  (compiler-load-surface-variant-payload-cleanup-at? cleanups))

(define (compiler-load-surface-variant-payload-cleanup-at?
  [cleanups : (& cleanups ast.AstVariantPayloadCleanupList)]) : bool
  (for [index
    (iterator.range 0 (ast.ast-variant-payload-cleanup-list-len cleanups))]
    (when
      (ast.ast-variant-payload-cleanup?
        (ast.ast-variant-payload-cleanup-list-get
          cleanups
          index
          (ast.ast-variant-payload-cleanup-fallback)))
      (return true))
    unit)
  false)

(define (compiler-load-surface-variant-list-cleanup?
  [variants : (& variants ast.AstVariantDefList)]) : bool
  (compiler-load-surface-variant-list-cleanup-at? (& variants)))

(define (compiler-load-surface-variant-list-cleanup-at?
  [variants : (& variants ast.AstVariantDefList)]) : bool
  (for [index (iterator.range 0 (ast.ast-variant-def-list-len variants))]
    (match (ast.ast-variant-def-list-get
      variants
      index
      (ast.ast-variant-def-fallback))
      [(Def _ _ cleanups)
        (when
          (compiler-load-surface-variant-payload-cleanup? (& cleanups))
          (return true))
        unit]))
  false)

(define (compiler-load-surface-counts-add
  [left : CompilerLoadSurfaceCounts]
  [right : CompilerLoadSurfaceCounts]) : CompilerLoadSurfaceCounts
  (CompilerLoadSurfaceCounts
    (+ left.imports right.imports)
    (+ left.decls right.decls)))

(define (compiler-load-surface-count-decl [decl : (& ast.AstDecl)]) : CompilerLoadSurfaceCounts
  (match decl
    [(Import _ _) (CompilerLoadSurfaceCounts 1 0)]
    [(Unsafe inner-box)
      (compiler-load-surface-count-decl (& (deref inner-box)))]
    [(ModuleBody _ body-box)
      (compiler-load-surface-count-decls (& (deref body-box)))]
    [(Module _) (CompilerLoadSurfaceCounts 0 0)]
    [_ (CompilerLoadSurfaceCounts 0 1)]))

(define (compiler-load-surface-count-decls [decls : (& ast.AstDeclList)]) : CompilerLoadSurfaceCounts
  (let
    [count : i64 (ast.ast-decl-list-len decls)]
    [out : CompilerLoadSurfaceCounts (CompilerLoadSurfaceCounts 0 0)]
    (for [index (iterator.range 0 count)]
      (set!
        out
        (compiler-load-surface-counts-add
          out
          (compiler-load-surface-count-decl
            (ast.ast-decl-list-ref-borrowed decls index)))))
    out))

(define (compiler-load-surface-build-empty [counts : CompilerLoadSurfaceCounts]) : CompilerLoadSurfaceBuild
  (CompilerLoadSurfaceBuild
    (__tl_make-array CompilerLoadSurfaceImport counts.imports)
    0
    (__tl_make-array CompilerLoadSurfaceDecl counts.decls)
    0
    false
    false
    false
    false))

(define (compiler-load-surface-build-add-import
  [build : CompilerLoadSurfaceBuild]
  [import-edge : CompilerLoadSurfaceImport]
  [decl-emitting : bool]) : CompilerLoadSurfaceBuild
  (let
    [index : i64 build.import-len]
    (set! (array-ref build.import-slots index) import-edge)
    (set! build.import-len (+ index 1))
    (set!
      build.has-decl-emitting-macro
      (or build.has-decl-emitting-macro decl-emitting))
    build))

(define (compiler-load-surface-build-add-decl
  [build : CompilerLoadSurfaceBuild]
  [decl : CompilerLoadSurfaceDecl]
  [has-test : bool]
  [has-export : bool]
  [has-generated : bool]
  [decl-emitting : bool]) : CompilerLoadSurfaceBuild
  (let
    [index : i64 build.decl-len]
    (set! (array-ref build.decl-slots index) decl)
    (CompilerLoadSurfaceBuild
      build.import-slots
      build.import-len
      build.decl-slots
      (+ index 1)
      (or build.has-tests has-test)
      (or build.has-export-metadata has-export)
      (or build.has-generated-decls has-generated)
      (or build.has-decl-emitting-macro decl-emitting))))

(define (compiler-load-surface-build-decl-inner
  [source-path : String]
  [module-id : i64]
  [decl : ast.AstDecl]
  [generated : bool]
  [was-unsafe : bool]
  [build : CompilerLoadSurfaceBuild]) : CompilerLoadSurfaceBuild
  (match decl
    [(Import decl-meta (Spec kind import-path module-name alias span))
      (compiler-load-surface-build-add-import
        build
        (CompilerLoadSurfaceImport
          (compiler-load-surface-import-kind kind)
          module-id
          source-path
          (string.copy import-path)
          (compiler-load-surface-module-maybe module-name)
          (compiler-load-surface-alias-maybe alias)
          (compiler-load-surface-import-default-alias kind (& import-path))
          (__tl-box-place span))
        (compiler-load-surface-import-decl-emitting? kind))]
    [(Def decl-meta name maybe-ty _)
      (compiler-load-surface-build-add-decl
        build
        (CompilerLoadSurfaceDecl
          (CompilerLoadSurfaceValue)
          name
          module-id
          (CompilerLoadSurfaceValueSignature maybe-ty)
          (CompilerLoadSurfaceMacroOther)
          false
          false
          generated
          was-unsafe
          (compiler-load-surface-zero-span))
        false
        false
        generated
        false)]
    [(DefFn decl-meta name params ret _ metadata)
      (let
        [has-export : bool
          (compiler-load-surface-fn-export?
            (ast.ast-fn-metadata-export (& metadata)))]
        (compiler-load-surface-build-add-decl
          build
          (CompilerLoadSurfaceDecl
            (CompilerLoadSurfaceFunction)
            name
            module-id
            (CompilerLoadSurfaceFunctionSignature params ret)
            (CompilerLoadSurfaceMacroOther)
            false
            has-export
            generated
            was-unsafe
            (compiler-load-surface-zero-span))
          false
          has-export
          generated
          false))]
    [(Extern decl-meta name kind meta ty)
      (compiler-load-surface-build-add-decl
        build
        (CompilerLoadSurfaceDecl
          (CompilerLoadSurfaceExtern)
          name
          module-id
          (CompilerLoadSurfaceExternSignature kind (deref meta) ty)
          (CompilerLoadSurfaceMacroOther)
          false
          false
          generated
          was-unsafe
          (compiler-load-surface-zero-span))
        false
        false
        generated
        false)]
    [(DefStruct decl-meta name repr cleanup fields)
      (let
        [has-cleanup : bool
          (or
            (ast.ast-struct-cleanup? cleanup)
            (compiler-load-surface-field-list-cleanup? fields))]
        (compiler-load-surface-build-add-decl
          build
          (CompilerLoadSurfaceDecl
            (CompilerLoadSurfaceStruct)
            name
            module-id
            (CompilerLoadSurfaceStructSignature
              (ast.ast-lifetime-list-new)
              repr
              cleanup
              (ast.ast-decl-meta-aggregate-markers (& decl-meta))
              fields)
            (CompilerLoadSurfaceMacroOther)
            has-cleanup
            false
            generated
            was-unsafe
            (compiler-load-surface-zero-span))
          false
          false
          generated
          false))]
    [(DefStructLifetimes decl-meta name lifetimes repr cleanup fields)
      (let
        [has-cleanup : bool
          (or
            (ast.ast-struct-cleanup? cleanup)
            (compiler-load-surface-field-list-cleanup? fields))]
        (compiler-load-surface-build-add-decl
          build
          (CompilerLoadSurfaceDecl
            (CompilerLoadSurfaceStruct)
            name
            module-id
            (CompilerLoadSurfaceStructSignature
              lifetimes
              repr
              cleanup
              (ast.ast-decl-meta-aggregate-markers (& decl-meta))
              fields)
            (CompilerLoadSurfaceMacroOther)
            has-cleanup
            false
            generated
            was-unsafe
            (compiler-load-surface-zero-span))
          false
          false
          generated
          false))]
    [(DefEnum decl-meta name cleanup variants)
      (let
        [has-cleanup : bool
          (or
            (ast.ast-enum-cleanup? cleanup)
            (compiler-load-surface-variant-list-cleanup? variants))]
        (compiler-load-surface-build-add-decl
          build
          (CompilerLoadSurfaceDecl
            (CompilerLoadSurfaceEnum)
            name
            module-id
            (CompilerLoadSurfaceEnumSignature
              (ast.ast-lifetime-list-new)
              cleanup
              (ast.ast-decl-meta-aggregate-markers (& decl-meta))
              variants)
            (CompilerLoadSurfaceMacroOther)
            has-cleanup
            false
            generated
            was-unsafe
            (compiler-load-surface-zero-span))
          false
          false
          generated
          false))]
    [(DefEnumLifetimes decl-meta name lifetimes cleanup variants)
      (let
        [has-cleanup : bool
          (or
            (ast.ast-enum-cleanup? cleanup)
            (compiler-load-surface-variant-list-cleanup? variants))]
        (compiler-load-surface-build-add-decl
          build
          (CompilerLoadSurfaceDecl
            (CompilerLoadSurfaceEnum)
            name
            module-id
            (CompilerLoadSurfaceEnumSignature
              lifetimes
              cleanup
              (ast.ast-decl-meta-aggregate-markers (& decl-meta))
              variants)
            (CompilerLoadSurfaceMacroOther)
            has-cleanup
            false
            generated
            was-unsafe
            (compiler-load-surface-zero-span))
          false
          false
          generated
          false))]
    [(DefMacro decl-meta name params ret body-box)
      (let
        [result-kind : CompilerLoadSurfaceMacroResultKind
          (compiler-load-surface-macro-result-kind (& ret))]
        [decl-emitting : bool
          (compiler-load-surface-macro-result-decl-emitting? (& ret))]
        (compiler-load-surface-build-add-decl
          build
          (CompilerLoadSurfaceDecl
            (CompilerLoadSurfaceMacro)
            name
            module-id
            (CompilerLoadSurfaceMacroSignature params ret body-box)
            result-kind
            false
            false
            generated
            was-unsafe
            (compiler-load-surface-zero-span))
          false
          false
          generated
          decl-emitting))]
    [(DefDispatch decl-meta name variants)
      (compiler-load-surface-build-add-decl
        build
        (CompilerLoadSurfaceDecl
          (CompilerLoadSurfaceDispatch)
          name
          module-id
          (CompilerLoadSurfaceDispatchSignature variants)
          (CompilerLoadSurfaceMacroOther)
          false
          false
          generated
          was-unsafe
          (compiler-load-surface-zero-span))
        false
        false
        generated
        false)]
    [(Test name _ _ span)
      (compiler-load-surface-build-add-decl
        build
        (CompilerLoadSurfaceDecl
          (CompilerLoadSurfaceTest)
          name
          module-id
          (CompilerLoadSurfaceNoSignature)
          (CompilerLoadSurfaceMacroOther)
          false
          false
          generated
          was-unsafe
          span)
        true
        false
        generated
        false)]
    [(IncludeStr name _)
      (compiler-load-surface-build-add-decl
        build
        (CompilerLoadSurfaceDecl
          (CompilerLoadSurfaceIncludeStr)
          name
          module-id
          (CompilerLoadSurfaceNoSignature)
          (CompilerLoadSurfaceMacroOther)
          false
          false
          generated
          was-unsafe
          (compiler-load-surface-zero-span))
        false
        false
        generated
        false)]
    [(IncludeStrComptime name _)
      (compiler-load-surface-build-add-decl
        build
        (CompilerLoadSurfaceDecl
          (CompilerLoadSurfaceIncludeStrComptime)
          name
          module-id
          (CompilerLoadSurfaceNoSignature)
          (CompilerLoadSurfaceMacroExpr)
          false
          false
          generated
          was-unsafe
          (compiler-load-surface-zero-span))
        false
        false
        generated
        false)]
    [(or (IncludeStrLzss name _) (IncludeBin name _))
      (compiler-load-surface-build-add-decl
        build
        (CompilerLoadSurfaceDecl
          (CompilerLoadSurfaceIncludeBin)
          name
          module-id
          (CompilerLoadSurfaceNoSignature)
          (CompilerLoadSurfaceMacroOther)
          false
          false
          generated
          was-unsafe
          (compiler-load-surface-zero-span))
        false
        false
        generated
        false)]
    [(Unsafe inner-box)
      (compiler-load-surface-build-decl
        source-path
        module-id
        (& (deref inner-box))
        generated
        true
        build)]
    [(ModuleBody nested-module body-box)
      (compiler-load-surface-build-decls-into
        source-path
        nested-module
        (& (deref body-box))
        build)]
    [(Module _) build]
    [_ build]))

(define (compiler-load-surface-build-decl
  [source-path : String]
  [module-id : i64]
  [decl : (& ast.AstDecl)]
  [generated : bool]
  [was-unsafe : bool]
  [build : CompilerLoadSurfaceBuild]) : CompilerLoadSurfaceBuild
  (compiler-load-surface-build-decl-inner
    source-path
    module-id
    (ast.clone-ast-decl decl)
    (or
      generated
      (compiler-load-surface-generated-meta?
        (ast.ast-decl-generated-meta-ref decl)))
    was-unsafe
    build))

(define (compiler-load-surface-build-decls-into
  [source-path : String]
  [module-id : i64]
  [decls : (& ast.AstDeclList)]
  [build : CompilerLoadSurfaceBuild]) : CompilerLoadSurfaceBuild
  (let
    [count : i64 (ast.ast-decl-list-len decls)]
    [out : CompilerLoadSurfaceBuild build]
    [current-module : i64 module-id]
    (for [index (iterator.range 0 count)]
      (let
        [decl (ast.ast-decl-list-ref-borrowed decls index)]
        (match decl
          [(Module next-module) (set! current-module next-module)]
          [(ModuleBody nested-module body-box)
            (set!
              out
              (compiler-load-surface-build-decls-into
                (string.copy source-path)
                nested-module
                body-box
                out))]
          [_
            (set!
              out
              (compiler-load-surface-build-decl
                (string.copy source-path)
                current-module
                decl
                false
                false
                out))])))
    out))

(define (compiler-load-surface-build-decls
  [source-path : String]
  [module-id : i64]
  [decls : (& ast.AstDeclList)]) : CompilerLoadSurfaceBuild
  (compiler-load-surface-build-decls-into
    source-path
    module-id
    decls
    (compiler-load-surface-build-empty
      (compiler-load-surface-count-decls decls))))

(define (compiler-load-surface-summary-from-decls
  [path : (& str)]
  [source-path-id : i64]
  [root-id : (& str)]
  [module-id : i64]
  [declaration-module-id : i64]
  [explicit-module : bool]
  [qualified-load : bool]
  [decls : (& ast.AstDeclList)]) : CompilerLoadSurfaceSummary
  (let
    [source-path : String (compiler-load-normalize-path path)]
    [build : CompilerLoadSurfaceBuild
      (compiler-load-surface-build-decls
        (string.copy source-path)
        module-id
        decls)]
    [decls : CompilerLoadSurfaceDeclList
      (CompilerLoadSurfaceDeclList build.decl-slots build.decl-len)]
    [policy
      (compiler-load-surface-lazy-policy
        (& decls)
        build.has-tests
        build.has-export-metadata
        build.has-generated-decls
        build.has-decl-emitting-macro)]
    (CompilerLoadSurfaceSummary
      module-id
      declaration-module-id
      explicit-module
      qualified-load
      source-path-id
      source-path
      (compiler-load-normalize-path root-id)
      (CompilerLoadSurfaceImportList build.import-slots build.import-len)
      decls
      build.has-tests
      build.has-export-metadata
      build.has-generated-decls
      build.has-decl-emitting-macro
      policy)))

(define (compiler-load-surface-summary-build
  [path : (& str)]
  [source-path-id : i64]
  [root-id : (& str)]
  [program : (& ast.AstProgram)]
  [fallback-id : i64]
  [qualified-load : bool]) : ResultCompilerLoadSurfaceSummary
  (match program
    [(Program decls)
      (match (compiler-load-decls-module-id
        (string.copy path)
        decls
        fallback-id)
        [(Ok _ module-id)
          (let
            [_
              (try
                (compiler-load-check-dotted-import-aliases
                  (string.copy path)
                  decls))]
            (Ok
              (compiler-load-surface-summary-from-decls
                path
                source-path-id
                root-id
                module-id
                module-id
                (compiler-load-decl-list-has-module? decls)
                qualified-load
                decls)))]
        [(Err diag) (Err diag)])]))

(define (compiler-load-decl-defines-selected-item?
  [decl : (& ast.AstDecl)]
  [item : i64]) : bool
  (match (ast.ast-decl-unwrapped-ref decl)
    [(or (Def _ name _ _) (DefFn _ name _ _ _ _) (DefMacro _ name _ _ _)
         (DefDispatch _ name _) (Extern _ name _ _ _) (DefStruct _ name _ _ _)
         (DefStructLifetimes _ name _ _ _ _))
      (= name item)]
    [(or (DefEnum _ name _ variants) (DefEnumLifetimes _ name _ _ variants))
      (or
        (= name item)
        (compiler-load-lazy-surface-variant-direct-name? variants item))]
    [_ false]))

(define (compiler-load-module-defines-selected-item?
  [decls : (& decls ast.AstDeclList)]
  [target-module : i64]
  [item : i64]) : bool
  (let
    [count : i64 (ast.ast-decl-list-len decls)]
    [cur-module : i64 cbi.compiler-builtin-id-fix-empty]
    (for [index (iterator.range 0 count)]
      (let
        [decl : (& decls ast.AstDecl)
          (& (array-ref decls.slots (+ decls.offset index)))]
        (match decl
          [(Module next-module) (set! cur-module next-module)]
          [_
            (when
              (and
                (= cur-module target-module)
                (compiler-load-decl-defines-selected-item? decl item))
              (return true))])))
    false))

(define (compiler-load-selected-item-present?
  [kind : (& ast.AstImportKind)]
  [expected-module : ast.AstMaybeModuleName]
  [decls : (& ast.AstDeclList)]) : bool
  (match kind
    [(ModuleItem item)
      (match expected-module
        [(Some target-module)
          (compiler-load-module-defines-selected-item? decls target-module item)]
        [(No) false])]
    [_ true]))

;; A module-scope generator parses as an import whose kind carries the macro
;; call. Until the fixed-point expansion has run it, the module's parsed
;; declarations are not its final export set.
(define (compiler-load-decl-pending-generator? [decl : (& ast.AstDecl)]) : bool
  (match (ast.ast-decl-unwrapped-ref decl)
    [(Import _ (Spec kind _ _ _ _))
      (match kind
        [(or (Macro _) (MacroDecls _)) true]
        [_ false])]
    [_ false]))

(define (compiler-load-module-has-pending-generator?
  [decls : (& decls ast.AstDeclList)]
  [target-module : i64]) : bool
  (let
    [count : i64 (ast.ast-decl-list-len decls)]
    [cur-module : i64 cbi.compiler-builtin-id-fix-empty]
    (for [index (iterator.range 0 count)]
      (let
        [decl : (& decls ast.AstDecl)
          (& (array-ref decls.slots (+ decls.offset index)))]
        (match decl
          [(Module next-module) (set! cur-module next-module)]
          [_
            (when
              (and
                (= cur-module target-module)
                (compiler-load-decl-pending-generator? decl))
              (return true))])))
    false))

;; Load-time policy for both the source and the package walker. A selected item
;; missing from a module that still has a pending generator is not an error
;; yet: `compiler-load-check-expanded-unqualified-imports` requires every
;; selected item against the completed expansion, which always runs for a
;; program that contains a generator. A module without generators has its final
;; declarations now, so its missing items keep failing here.
(define (compiler-load-selected-item-present-or-pending?
  [kind : (& ast.AstImportKind)]
  [expected-module : ast.AstMaybeModuleName]
  [decls : (& ast.AstDeclList)]) : bool
  (if (compiler-load-selected-item-present? kind expected-module decls)
    true
    (match kind
      [(ModuleItem _)
        (match expected-module
          [(Some target-module)
            (compiler-load-module-has-pending-generator? decls target-module)]
          [(No) false])]
      [_ false])))

(define (compiler-load-expected-module-seen?
  [seen : sym_i64_env.SymI64Env]
  [expected-module : ast.AstMaybeModuleName]) : bool
  (match expected-module
    [(Some module-id) (sym_i64_env.sym-i64-contains-id seen module-id)]
    [(No) false]))

;; True when SEEN already holds EXPECTED-MODULE for the same source as
;; RESOLVED-ID, matching `compiler-load-check-module-holder`. Conflicting
;; holders return false so an unused alias still scans for lazy skip.
(define (compiler-load-expected-module-same-source-seen?
  [state : (& CompilerLoadSessionState)]
  [seen : sym_i64_env.SymI64Env]
  [expected-module : ast.AstMaybeModuleName]
  [resolved-id : i64]
  [tli-hit : bool]) : bool
  (match expected-module
    [(Some module-id)
      (let
        [holder : i64 (sym_i64_env.sym-i64-lookup-id-or (& seen) module-id -1)]
        (if (< holder 0)
          false
          (let
            [stdlib? : bool (compiler-load-stdlib-module-id? module-id)]
            (cond
              [(and (not stdlib?) (or (< holder 2) (= holder resolved-id)))
                true]
              [(and stdlib? tli-hit)
                (or
                  (= holder 1)
                  (compiler-load-synthetic-provenance-path?
                    (& (ci.intern-str holder)))
                  (let
                    [path : String
                      (compiler-load-dotted-module-path-uncached
                        (& (ci.intern-str module-id)))]
                    (compiler-load-source-from-stdlib? state holder (& path))))]
              [stdlib?
                (let
                  [path : String
                    (compiler-load-dotted-module-path-uncached
                      (& (ci.intern-str module-id)))]
                  [embedded : i64
                    (compiler-load-source-path-id
                      (&
                        (compiler-load-embedded-stdlib-provenance-path (& path))))]
                  [effective-holder : i64
                    (if (= holder 1)
                      embedded
                      holder)]
                  (or
                    (compiler-load-same-source-path-id?
                      effective-holder
                      resolved-id)
                    (and
                      (compiler-load-source-from-stdlib?
                        state
                        effective-holder
                        (& path))
                      (compiler-load-source-from-stdlib?
                        state
                        resolved-id
                        (& path)))))]
              [else (compiler-load-same-source-path-id? holder resolved-id)]))))]
    [(No) false]))

(define (compiler-load-missing-selected-item-message
  [module-name : String]
  [kind : (& ast.AstImportKind)])
  (:cold) : String
  (match kind
    [(ModuleItem item)
      (str_cat.str-cat
        "compiler-load: module '"
        (str_cat.str-cat
          module-name
          (str_cat.str-cat
            "' has no selected item '"
            (str_cat.str-cat (ci.intern-str item) "'"))))]
    [_ "compiler-load: missing selected import item"]))

(define (compiler-load-alias-decl-list
  [kind : ast.AstImportKind]
  [import-path : String]
  [expected-module : ast.AstMaybeModuleName]
  [alias : ast.AstMaybeImportAlias]
  [span : ast.AstSourceSpan]
  [source : (& ast.AstDeclList)]
  [source-index : i64]
  [rest : ast.AstDeclList]) : ast.AstDeclList
  (match alias
    [(Some _)
      (compiler-load-decl-list-prepend-from-source
        (Import
          (ast.AstDeclMeta.Runtime
            (if (compiler-load-output-decl?
              (ast.ast-decl-list-ref-borrowed source source-index))
              compiler-load-output-import-marker
              0))
          (Spec kind import-path expected-module alias (box span)))
        source
        source-index
        rest)]
    [(No) rest]))

(define (compiler-load-alias-path-list
  [importer-path : String]
  [importer-path-id : i64]
  [importer-decl-owner-id : i64]
  [alias : ast.AstMaybeImportAlias]
  [rest : ast.AstDeclPathList]) : ast.AstDeclPathList
  (match alias
    [(Some _)
      (ast.ast-decl-path-list-prepend-builder-with-owner-and-provenance-id
        importer-path
        importer-decl-owner-id
        importer-path-id
        rest)]
    [(No) rest]))

(define (compiler-load-alias-module-list
  [importer-module-id : i64]
  [alias : ast.AstMaybeImportAlias]
  [rest : ast.AstDeclModuleList]) : ast.AstDeclModuleList
  (match alias
    [(Some _)
      (ast.ast-decl-module-list-prepend-builder-id importer-module-id rest)]
    [(No) rest]))

;; Imported module declarations switch the flattened declaration context; restore
;; the importer's source module before the alias marker and remaining decls.
(define (compiler-load-decls-after-import
  [kind : ast.AstImportKind]
  [import-path : String]
  [expected-module : ast.AstMaybeModuleName]
  [alias : ast.AstMaybeImportAlias]
  [span : ast.AstSourceSpan]
  [_importer-source-module : (& str)]
  [importer-source-module-id : i64]
  [source : (& ast.AstDeclList)]
  [source-index : i64]
  [imported-decls : (& ast.AstDeclList)]
  [rest : ast.AstDeclList]) : ast.AstDeclList
  (let
    [after-alias : ast.AstDeclList
      (compiler-load-alias-decl-list
        kind
        import-path
        expected-module
        alias
        span
        source
        source-index
        rest)]
    (if (compiler-load-decl-list-has-module? imported-decls)
      (compiler-load-decl-list-prepend-module
        importer-source-module-id
        after-alias)
      after-alias)))

(define (compiler-load-paths-after-import
  [importer-path : String]
  [importer-path-id : i64]
  [importer-decl-owner-id : i64]
  [marker-owner-id : i64]
  [alias : ast.AstMaybeImportAlias]
  [imported-decls : (& ast.AstDeclList)]
  [rest : ast.AstDeclPathList]) : ast.AstDeclPathList
  (let
    [after-alias : ast.AstDeclPathList
      (compiler-load-alias-path-list
        (string.copy importer-path)
        importer-path-id
        importer-decl-owner-id
        alias
        rest)]
    (if (compiler-load-decl-list-has-module? imported-decls)
      (ast.ast-decl-path-list-prepend-builder-with-owner-and-provenance-id
        importer-path
        marker-owner-id
        importer-path-id
        after-alias)
      after-alias)))

(define (compiler-load-modules-after-import
  [importer-module-id : i64]
  [alias : ast.AstMaybeImportAlias]
  [imported-decls : (& imported-decls ast.AstDeclList)]
  [rest : ast.AstDeclModuleList]) : ast.AstDeclModuleList
  (let
    [after-alias : ast.AstDeclModuleList
      (compiler-load-alias-module-list importer-module-id alias rest)]
    (if (compiler-load-decl-list-has-module? imported-decls)
      (ast.ast-decl-module-list-prepend-builder-id
        importer-module-id
        after-alias)
      after-alias)))

;; A declaration is "ordinary" exactly when it reaches the `[_ ...]` arm of
;; `compiler-load-decls-with-module-and-roots-cfg-root-with-pools-at-special-head`
;; below: it is not a module body, an import, or one of the four include forms.
;; Ordinary declarations are nearly all of a module's top level and contribute
;; one row to each of the three output lists without touching `seen`, so
;; `compiler-load-decls-with-module-and-roots-cfg-root-with-pools` folds a whole
;; run of them in a loop. Keep the six constructors here and that match's arms in
;; sync; the arm order below mirrors the arm order there so they cannot drift.
(define (compiler-load-decl-ordinary? [decl : (& ast.AstDecl)]) : bool
  (match decl
    [(or (ModuleBody _ _) (Import _ _) (IncludeStr _ _) (IncludeStrComptime _ _)
         (IncludeStrLzss _ _) (IncludeBin _ _))
      false]
    [_ true]))

;; Length of the maximal run of ordinary declarations starting at `start` in
;; `decls`, i.e. the number of leading declarations the walk can fold without
;; recursing. Zero means the head at `start` is special (or the list is empty)
;; and the declaration walk takes its per-kind match.
(define (compiler-load-decl-ordinary-run-length-from
  [decls : (& ast.AstDeclList)]
  [start : i64]) : i64
  (let
    [count : i64 (ast.ast-decl-list-len decls)]
    (for [index (iterator.range start count)]
      (unless
        (compiler-load-decl-ordinary?
          (ast.ast-decl-list-ref-borrowed decls index))
        (return (- index start))))
    (- count start)))

;; The path a diagnostic at an importer carries: a bundled file's own, which no
;; file on disk shares.
(define (compiler-load-importer-origin [path : (& str)] [path-id : i64]) : String
  (let
    [file : String (ci.intern-str path-id)]
    (if (compiler-load-embedded-path? (& file))
      file
      (string.copy path))))

(define (compiler-load-imported-here
  [diag : (Box cdiag.CompilerDiagnostic)]
  [importer-path : (& str)]
  [span : (& ast.AstSourceSpan)])
  (:cold) : (Box cdiag.CompilerDiagnostic)
  (box
    (cdiag.compiler-diagnostic-with-secondary-if-new
      (__tl-box-place diag)
      (&
        (cdiag.compiler-diagnostic-primary-span
          (&
            (cdiag.compiler-diagnostic-from-ast-span
              (string.copy importer-path)
              (ast.clone-ast-source-span span)
              ""))))
      (& (cdiag.CompilerDiagnosticSomeString "imported here")))))

;; The declaration walk for a list whose head is NOT an ordinary declaration.
;; Every arm recurses through
;; `compiler-load-decls-with-module-and-roots-cfg-root-with-pools`, which folds
;; the ordinary run that follows before handing the next special declaration
;; back here, so this function is entered once per module body / import / include
;; rather than once per declaration. Its `[_ ...]` arm is therefore unreachable
;; from that entry point; it is kept as the exhaustive fallback for `AstDecl` and
;; as the fail-safe if `compiler-load-decl-ordinary?` ever drifts from the arms
;; above it.
(define (compiler-load-decls-with-module-and-roots-cfg-root-with-pools-at-special-head
  [load-state : (&mut load-state CompilerLoadSessionState)]
  [traversal : (CompilerLoadTraversalContext scan)]
  [decls : (& ast.AstDeclList)]
  [index : i64]
  [importer-path : String]
  [importer-module : String]
  [importer-module-id : i64]
  [importer-source-module : (& str)]
  [importer-source-module-id : i64]
  [seen : sym_i64_env.SymI64Env]
  [stdlib-roots : (& svec.Vec)]
  [import-root : String]
  [cfgs : sym_i64_env.SymI64Env]
  [pools : ast.AstNodePoolContext]) : ResultCompilerLoadWithPaths
  (let
    [count : i64 (ast.ast-decl-list-len decls)]
    (if (>= index count)
      (Ok
        (ast.ast-decl-list-new)
        (ast.ast-decl-path-list-new)
        (ast.ast-decl-module-list-new)
        seen)
      (let
        [decl (ast.ast-decl-list-ref-borrowed decls index)]
        [importer-path-id : i64 traversal.importer-path-id]
        [importer-origin : String
          (compiler-load-importer-origin (& importer-path) importer-path-id)]
        [importer-decl-owner-id : i64 traversal.importer-decl-owner-id]
        (match decl
          [(ModuleBody target-module-id body-box)
            (let
              [target-module : String (ci.intern-str target-module-id)]
              ;; Copy the list without cloning nested bodies or losing origins.
              [body : ast.AstDeclList
                (compiler-load-decl-list-append
                  body-box
                  (& (ast.ast-decl-list-new)))]
              (if (or
                (compiler-load-decl-list-has-module-id?
                  (& body)
                  target-module-id)
                (compiler-load-decl-list-has-module-id-from?
                  decls
                  (+ index 1)
                  target-module-id))
                (Err
                  (compiler-load-duplicate-module-diagnostic
                    (string.copy importer-path)))
                (match (compiler-load-decls-with-module-and-roots-cfg-root-with-pools-from
                  load-state
                  (CompilerLoadTraversalContext
                    importer-path-id
                    target-module-id
                    target-module-id
                    traversal.importer-scan-decls)
                  (& body)
                  0
                  (string.copy importer-path)
                  (string.copy target-module)
                  target-module-id
                  (& target-module)
                  target-module-id
                  seen
                  stdlib-roots
                  (string.copy import-root)
                  cfgs
                  pools)
                  [(Ok body-decls body-paths body-modules body-seen)
                    (match (compiler-load-decls-with-module-and-roots-cfg-root-with-pools-from
                      load-state
                      traversal
                      decls
                      (+ index 1)
                      (string.copy importer-path)
                      importer-module
                      importer-module-id
                      importer-source-module
                      importer-source-module-id
                      body-seen
                      stdlib-roots
                      import-root
                      cfgs
                      pools)
                      [(Ok rest-decls rest-paths rest-modules rest-seen)
                        (Ok
                          (compiler-load-decl-list-prepend-module
                            target-module-id
                            (compiler-load-decl-list-append-onto
                              (& body-decls)
                              (compiler-load-decl-list-prepend-module
                                importer-source-module-id
                                rest-decls)))
                          (ast.ast-decl-path-list-prepend-builder-with-owner-and-provenance-id
                            (string.copy importer-path)
                            target-module-id
                            importer-path-id
                            (compiler-load-decl-path-list-append-onto
                              (& body-paths)
                              (ast.ast-decl-path-list-prepend-builder-with-owner-and-provenance-id
                                importer-path
                                traversal.marker-owner-id
                                importer-path-id
                                rest-paths)))
                          (ast.ast-decl-module-list-prepend-builder-id
                            target-module-id
                            (compiler-load-decl-module-list-append-onto
                              (& body-modules)
                              (ast.ast-decl-module-list-prepend-builder-id
                                importer-source-module-id
                                rest-modules)))
                          rest-seen)]
                      [(Err diag) (Err diag)])]
                  [(Err diag) (Err diag)])))]
          [(Import decl-meta (Spec kind import-path expected-module alias span))
            (compiler-load-module-view-read!
              (& compiler-load-active-session-state)
              (not
                (or
                  (compiler-load-macro-import-kind? kind)
                  (compiler-load-string-prefix-at? import-path "stdlib." 0)))
              "")
            (if (compiler-load-macro-import-kind? kind)
              (match (compiler-load-decls-with-module-and-roots-cfg-root-with-pools-from
                load-state
                traversal
                decls
                (+ index 1)
                (string.copy importer-path)
                importer-module
                importer-module-id
                importer-source-module
                importer-source-module-id
                seen
                stdlib-roots
                import-root
                cfgs
                pools)
                [(Ok rest-decls rest-paths rest-modules rest-seen)
                  (Ok
                    (compiler-load-decl-list-prepend-from-source
                      (ast.clone-ast-decl decl)
                      decls
                      index
                      rest-decls)
                    (ast.ast-decl-path-list-prepend-builder-with-owner-and-provenance-id
                      (string.copy importer-path)
                      importer-decl-owner-id
                      importer-path-id
                      rest-paths)
                    (ast.ast-decl-module-list-prepend-builder-id
                      importer-source-module-id
                      rest-modules)
                    rest-seen)]
                [(Err diag) (Err diag)])
              (match (compiler-load-resolved-import-beside-importer-with-state
                (compiler-load-resolve-import-spec-with-tli-and-roots-classified-with-state
                  load-state
                  (array-ref
                    (compiler-load-session-data load-state).tli-catalog-ptr
                    0)
                  (& (ci.intern-str importer-path-id))
                  (& import-root)
                  (ast.clone-ast-import-kind kind)
                  (string.copy import-path)
                  expected-module
                  alias
                  stdlib-roots)
                load-state
                (& importer-path)
                (& import-root)
                stdlib-roots)
                [(Ok import)
                  (let
                    [seen : sym_i64_env.SymI64Env
                      (compiler-load-import-nameless-entry!
                        load-state
                        seen
                        (&mut import))]
                    [resolved : String import.resolved]
                    [kind : ast.AstImportKind import.kind]
                    [import-path : String import.module-name]
                    [expected-module : ast.AstMaybeModuleName
                      import.expected-module]
                    [alias : ast.AstMaybeImportAlias import.alias]
                    [resolved-id : i64 (compiler-load-source-path-id resolved)]
                    ;; A package load reads each stdlib module in its own view.
                    [import-cfgs : sym_i64_env.SymI64Env
                      (if (compiler-load-multi-view? load-state)
                        (compiler-load-provider-cfgs (& resolved) cfgs)
                        cfgs)]
                    [tli-hit : bool
                      (compiler-load-session-state-tli-has-module?
                        load-state
                        (& import-path))]
                    [preload-candidate : bool
                      (and
                        (not
                          (compiler-load-expected-module-same-source-seen?
                            load-state
                            seen
                            expected-module
                            resolved-id
                            tli-hit))
                        (compiler-load-session-state-lazy-import-preload-candidate?
                          load-state
                          (& (string.copy importer-path))
                          kind
                          alias))]
                    [preload-demand : CompilerLoadLazyAliasDemand
                      (compiler-load-session-state-lazy-import-preload-demand
                        load-state
                        preload-candidate
                        alias
                        traversal.importer-scan-decls
                        pools)]
                    [preload-summary-needed : bool
                      (and
                        preload-candidate
                        (not
                          (or preload-demand.qualified preload-demand.unknown)))]
                    [preload-resolved : String
                      (if preload-summary-needed
                        (match (compiler-load-lazy-preload-settled-path
                          load-state
                          tli-hit
                          (& import-path)
                          (& resolved)
                          stdlib-roots)
                          [(Ok settled) settled]
                          [(ManifestError diag) (return (Err diag))]
                          [(Err _) (string.copy resolved)])
                        "")]
                    [preload-resolved-id : i64
                      (if preload-summary-needed
                        (compiler-load-source-path-id (& preload-resolved))
                        resolved-id)]
                    [_preload-summary : unit
                      (if preload-summary-needed
                        (compiler-load-lazy-import-preload-summary-with-state-and-pools
                          load-state
                          (& (string.copy preload-resolved))
                          preload-resolved-id
                          stdlib-roots
                          expected-module
                          (& (string.copy import-root))
                          import-cfgs
                          pools)
                        unit)]
                    [preload-skip : bool
                      (if preload-summary-needed
                        (compiler-load-lazy-import-skip-with-state?
                          load-state
                          (& (string.copy importer-path))
                          kind
                          (& (string.copy preload-resolved))
                          preload-resolved-id
                          expected-module
                          alias
                          traversal.importer-scan-decls
                          pools
                          preload-demand
                          stdlib-roots)
                        false)]
                    [partial-mark : i64
                      (compiler-load-session-state-partial-count load-state)]
                    (match (compiler-load-session-state-partial-imported-here
                      (if preload-skip
                        (ResultCompilerLoadWithPaths.Ok
                          (ast.ast-decl-list-new)
                          (ast.ast-decl-path-list-new)
                          (ast.ast-decl-module-list-new)
                          seen)
                        (if tli-hit
                          (compiler-load-session-state-tli-hydrate-module!
                            load-state
                            (& import-path)
                            seen
                            stdlib-roots
                            pools)
                          (compiler-load-file-with-paths-and-roots-expect-cfg-root-import-with-state-and-pools
                            load-state
                            (& (string.copy resolved))
                            resolved-id
                            seen
                            stdlib-roots
                            kind
                            (string.copy import-path)
                            expected-module
                            (& (string.copy import-root))
                            import-cfgs
                            pools
                            importer-source-module
                            importer-source-module-id)))
                      load-state
                      partial-mark
                      (& importer-origin)
                      span)
                      [(Ok
                          imported-decls
                          imported-paths
                          imported-modules
                          import-seen)
                        (let
                          [lazy-skip : bool preload-skip]
                          [after-import-seen : sym_i64_env.SymI64Env
                            (if lazy-skip
                              seen
                              import-seen)]
                          [validated-module : ast.AstMaybeModuleName
                            (if tli-hit
                              expected-module
                              (compiler-load-after-import-expected-module
                                load-state
                                resolved-id
                                kind
                                expected-module
                                alias
                                (& imported-decls)))]
                          (when
                            (not
                              (or
                                (compiler-load-expected-module-seen?
                                  seen
                                  validated-module)
                                (compiler-load-selected-item-present-or-pending?
                                  kind
                                  validated-module
                                  (& imported-decls))
                                ;; A failed import may have dropped it.
                                (>
                                  (compiler-load-session-state-partial-count
                                    load-state)
                                  0)))
                            (return
                              (Err
                                (box
                                  (cdiag.compiler-diagnostic-load
                                    SelectedItem
                                    (cdiag.compiler-diagnostic-from-ast-span
                                      importer-path
                                      (ast.clone-ast-source-span span)
                                      (compiler-load-missing-selected-item-message
                                        import-path
                                        kind)))))))
                          (match (compiler-load-decls-with-module-and-roots-cfg-root-with-pools-from
                            load-state
                            traversal
                            decls
                            (+ index 1)
                            (string.copy (& importer-path))
                            importer-module
                            importer-module-id
                            importer-source-module
                            importer-source-module-id
                            after-import-seen
                            stdlib-roots
                            (string.copy import-root)
                            cfgs
                            pools)
                            [(Ok rest-decls rest-paths rest-modules rest-seen)
                              (let
                                [after-import-expected : ast.AstMaybeModuleName
                                  validated-module]
                                [_ : unit
                                  (compiler-load-surface-import-declared!
                                    load-state
                                    importer-path-id
                                    importer-module-id
                                    alias
                                    expected-module
                                    validated-module)]
                                (if lazy-skip
                                  (begin
                                    (compiler-load-session-state-lazy-import-record-skip!
                                      load-state)
                                    (compiler-load-session-state-deferred-import-record!
                                      load-state
                                      false
                                      (& resolved)
                                      resolved-id
                                      (& import-path)
                                      expected-module
                                      (& import-root)
                                      import-cfgs
                                      (& importer-source-module)
                                      importer-source-module-id
                                      (& "")
                                      (& "")
                                      (& "")
                                      (& "")
                                      -1)
                                    (Ok
                                      (compiler-load-decls-after-import
                                        kind
                                        resolved
                                        after-import-expected
                                        alias
                                        (ast.clone-ast-source-span span)
                                        importer-source-module
                                        importer-source-module-id
                                        decls
                                        index
                                        (& (ast.ast-decl-list-new))
                                        rest-decls)
                                      (compiler-load-paths-after-import
                                        importer-path
                                        importer-path-id
                                        importer-decl-owner-id
                                        traversal.marker-owner-id
                                        alias
                                        (& (ast.ast-decl-list-new))
                                        rest-paths)
                                      (let
                                        [bound-7 (ast.ast-decl-list-new)]
                                        (compiler-load-modules-after-import
                                          importer-source-module-id
                                          alias
                                          bound-7
                                          rest-modules))
                                      rest-seen))
                                  (let
                                    [after-decls : ast.AstDeclList
                                      (compiler-load-decls-after-import
                                        kind
                                        resolved
                                        after-import-expected
                                        alias
                                        (ast.clone-ast-source-span span)
                                        importer-source-module
                                        importer-source-module-id
                                        decls
                                        index
                                        (& imported-decls)
                                        rest-decls)]
                                    [after-paths : ast.AstDeclPathList
                                      (compiler-load-paths-after-import
                                        importer-path
                                        importer-path-id
                                        importer-decl-owner-id
                                        traversal.marker-owner-id
                                        alias
                                        (& imported-decls)
                                        rest-paths)]
                                    [after-modules : ast.AstDeclModuleList
                                      (compiler-load-modules-after-import
                                        importer-source-module-id
                                        alias
                                        imported-decls
                                        rest-modules)]
                                    (Ok
                                      (compiler-load-decl-list-append-onto
                                        (& imported-decls)
                                        after-decls)
                                      (compiler-load-decl-path-list-append-onto
                                        (& imported-paths)
                                        after-paths)
                                      (compiler-load-decl-module-list-append-onto
                                        (& imported-modules)
                                        after-modules)
                                      rest-seen))))]
                            [(Err diag) (Err diag)]))]
                      [(Err diag)
                        (if (compiler-load-session-state-partial-report-missing-import?
                          load-state
                          tli-hit
                          (& importer-origin)
                          (ast.clone-ast-source-span span)
                          (& resolved))
                          (compiler-load-decls-with-module-and-roots-cfg-root-with-pools-from
                            load-state
                            traversal
                            decls
                            (+ index 1)
                            (string.copy importer-path)
                            importer-module
                            importer-module-id
                            importer-source-module
                            importer-source-module-id
                            seen
                            stdlib-roots
                            import-root
                            cfgs
                            pools)
                          (Err
                            (compiler-load-imported-here
                              diag
                              (& importer-origin)
                              span)))]))]
                [(ManifestError diag)
                  (Err
                    (compiler-load-imported-here diag (& importer-origin) span))]
                [(Err message)
                  (compiler-load-session-state-partial-report-import!
                    load-state
                    (& importer-path)
                    (ast.clone-ast-source-span span)
                    ImportResolution
                    message)
                  (compiler-load-decls-with-module-and-roots-cfg-root-with-pools-from
                    load-state
                    traversal
                    decls
                    (+ index 1)
                    (string.copy importer-path)
                    importer-module
                    importer-module-id
                    importer-source-module
                    importer-source-module-id
                    seen
                    stdlib-roots
                    import-root
                    cfgs
                    pools)]))]
          [(or (IncludeStr name include-path)
               (IncludeStrComptime name include-path)
               (IncludeStrLzss name include-path)
               (IncludeBin name include-path))
            (let
              [kind : CompilerLoadIncludeKind (compiler-load-include-kind decl)]
              [expanded
                (try
                  (compiler-load-expand-include-with-pools-with-state
                    load-state
                    kind
                    decls
                    index
                    (string.copy importer-origin)
                    (string.copy include-path)
                    name
                    stdlib-roots
                    pools))]
              (compiler-load-prepend-include
                kind
                expanded
                decls
                index
                (string.copy importer-path)
                importer-decl-owner-id
                importer-path-id
                importer-source-module-id
                (compiler-load-decls-with-module-and-roots-cfg-root-with-pools-from
                  load-state
                  traversal
                  decls
                  (+ index 1)
                  (string.copy importer-path)
                  importer-module
                  importer-module-id
                  (& (string.copy importer-source-module))
                  importer-source-module-id
                  seen
                  stdlib-roots
                  (string.copy import-root)
                  cfgs
                  pools)))]
          [_
            (match (compiler-load-decls-with-module-and-roots-cfg-root-with-pools-from
              load-state
              traversal
              decls
              (+ index 1)
              (string.copy importer-path)
              importer-module
              importer-module-id
              (& (string.copy importer-source-module))
              importer-source-module-id
              seen
              stdlib-roots
              (string.copy import-root)
              cfgs
              pools)
              [(Ok rest-decls rest-paths rest-modules rest-seen)
                (Ok
                  (compiler-load-decl-list-prepend-from-source
                    (ast.clone-ast-decl decl)
                    decls
                    index
                    rest-decls)
                  (ast.ast-decl-path-list-prepend-builder-with-owner-and-provenance-id
                    (string.copy importer-path)
                    importer-decl-owner-id
                    importer-path-id
                    rest-paths)
                  (ast.ast-decl-module-list-prepend-builder-id
                    importer-source-module-id
                    rest-modules)
                  rest-seen)]
              [(Err diag) (Err diag)])])))))

;; Entry point of the loader's declaration walk.
;;
;; Recursing once per declaration would make the walk's depth equal to the
;; module's top-level declaration count. The walked frame carries the per-arm
;; clones and the return temporaries of nine recursive call sites, so a module
;; with a few thousand top-level forms could exhaust the Windows stack reserve.
;; The list length is a module property, not a bound the loader controls, so the
;; walk iterates over the maximal run of ordinary declarations; only module
;; bodies, imports and includes still cost a frame.
;;
;; Advance the owned slice to the first special declaration. As the prefix
;; folds back onto the result, each prepend borrows the current source slot
;; only until its origin is recorded. Saving shallow cursor copies across
;; updates can attribute every declaration to the next slot.
(define (compiler-load-decls-with-module-and-roots-cfg-root-with-pools
  [load-state : (&mut load-state CompilerLoadSessionState)]
  [traversal : (CompilerLoadTraversalContext scan)]
  [decls : ast.AstDeclList]
  [importer-path : String]
  [importer-module : String]
  [importer-module-id : i64]
  [importer-source-module : (& str)]
  [importer-source-module-id : i64]
  [seen : sym_i64_env.SymI64Env]
  [stdlib-roots : (& svec.Vec)]
  [import-root : String]
  [cfgs : sym_i64_env.SymI64Env]
  [pools : ast.AstNodePoolContext]) : ResultCompilerLoadWithPaths
  (compiler-load-decls-with-module-and-roots-cfg-root-with-pools-from
    load-state
    traversal
    (& decls)
    0
    importer-path
    importer-module
    importer-module-id
    importer-source-module
    importer-source-module-id
    seen
    stdlib-roots
    import-root
    cfgs
    pools))

(define (compiler-load-decls-with-module-and-roots-cfg-root-with-pools-from
  [load-state : (&mut load-state CompilerLoadSessionState)]
  [traversal : (CompilerLoadTraversalContext scan)]
  [decls : (& ast.AstDeclList)]
  [index : i64]
  [importer-path : String]
  [importer-module : String]
  [importer-module-id : i64]
  [importer-source-module : (& str)]
  [importer-source-module-id : i64]
  [seen : sym_i64_env.SymI64Env]
  [stdlib-roots : (& svec.Vec)]
  [import-root : String]
  [cfgs : sym_i64_env.SymI64Env]
  [pools : ast.AstNodePoolContext]) : ResultCompilerLoadWithPaths
  (let
    [run-length : i64 (compiler-load-decl-ordinary-run-length-from decls index)]
    (if (<= run-length 0)
      (compiler-load-decls-with-module-and-roots-cfg-root-with-pools-at-special-head
        load-state
        traversal
        decls
        index
        importer-path
        importer-module
        importer-module-id
        importer-source-module
        importer-source-module-id
        seen
        stdlib-roots
        import-root
        cfgs
        pools)
      (let
        [importer-path-id : i64 traversal.importer-path-id]
        [importer-decl-owner-id : i64 traversal.importer-decl-owner-id]
        (match (compiler-load-decls-with-module-and-roots-cfg-root-with-pools-at-special-head
          load-state
          traversal
          decls
          (+ index run-length)
          (string.copy (& importer-path))
          importer-module
          importer-module-id
          importer-source-module
          importer-source-module-id
          seen
          stdlib-roots
          import-root
          cfgs
          pools)
          [(Ok rest-decls rest-paths rest-modules rest-seen)
            (let
              [out-decls : ast.AstDeclList rest-decls]
              [out-paths : ast.AstDeclPathList rest-paths]
              [out-modules : ast.AstDeclModuleList rest-modules]
              [cursor : i64 (+ index run-length)]
              (while (> cursor index)
                (-= cursor 1)
                (set!
                  out-decls
                  (compiler-load-decl-list-prepend-row-from-source
                    decls
                    cursor
                    out-decls))
                (set!
                  out-paths
                  (ast.ast-decl-path-list-prepend-builder-with-owner-and-provenance-id
                    (string.copy (& importer-path))
                    importer-decl-owner-id
                    importer-path-id
                    out-paths))
                (set!
                  out-modules
                  (ast.ast-decl-module-list-prepend-builder-id
                    importer-source-module-id
                    out-modules)))
              (Ok out-decls out-paths out-modules rest-seen))]
          [(Err diag) (Err diag)])))))

(define (compiler-load-program-with-paths-and-roots-expect-cfg
  [path : (& path str)]
  [program : ast.AstProgram]
  [seen : sym_i64_env.SymI64Env]
  [stdlib-roots : (& svec.Vec)]
  [expected-module : ast.AstMaybeModuleName]
  [cfgs : sym_i64_env.SymI64Env]
  [parse-identity : CompilerLoadParseIdentity]) : ResultCompilerLoadWithPaths
  (compiler-load-program-with-paths-and-roots-expect-cfg-root
    (& (string.copy path))
    program
    seen
    stdlib-roots
    expected-module
    (compiler-load-dirname path)
    cfgs
    parse-identity))

(define (compiler-load-program-with-paths-and-roots-expect-cfg-with-pools
  [load-state : (&mut CompilerLoadSessionState)]
  [path : (& str)]
  [program : ast.AstProgram]
  [seen : sym_i64_env.SymI64Env]
  [stdlib-roots : (& svec.Vec)]
  [expected-module : ast.AstMaybeModuleName]
  [cfgs : sym_i64_env.SymI64Env]
  [pools : ast.AstNodePoolContext]
  [parse-identity : CompilerLoadParseIdentity]) : ResultCompilerLoadWithPaths
  (compiler-load-program-with-paths-and-roots-expect-cfg-root-with-pools
    load-state
    (& (string.copy path))
    program
    seen
    stdlib-roots
    expected-module
    (compiler-load-dirname path)
    cfgs
    pools
    parse-identity))

(define (compiler-load-program-with-paths-and-roots-expect-cfg-root-with-pools
  [load-state : (&mut CompilerLoadSessionState)]
  [path : (& str)]
  [program : ast.AstProgram]
  [seen : sym_i64_env.SymI64Env]
  [stdlib-roots : (& svec.Vec)]
  [expected-module : ast.AstMaybeModuleName]
  [import-root : String]
  [cfgs : sym_i64_env.SymI64Env]
  [pools : ast.AstNodePoolContext]
  [parse-identity : CompilerLoadParseIdentity]) : ResultCompilerLoadWithPaths
  (compiler-load-program-with-paths-and-roots-expect-cfg-root-fallback-with-pools
    load-state
    (& (string.copy path))
    program
    seen
    stdlib-roots
    expected-module
    false
    import-root
    cfgs
    pools
    (compiler-load-canonical-module-id-from-path path)
    parse-identity
    ""
    cbi.compiler-builtin-id-fix-empty))

(define (compiler-load-drain-deferred-imports-at
  [load-state : (&mut CompilerLoadSessionState)]
  [items : (& items CompilerLoadDeferredImportList)]
  [index : i64]
  [decls : ast.AstDeclList]
  [paths : ast.AstDeclPathList]
  [modules : ast.AstDeclModuleList]
  [seen : sym_i64_env.SymI64Env]
  [stdlib-roots : (& svec.Vec)]
  [deps : (& CompilerPkgDeps)]
  [pools : ast.AstNodePoolContext]) : ResultCompilerLoadWithPaths
  (if (>= index items.len)
    (Ok decls paths modules seen)
    (let
      [item (& (array-ref items.slots index))]
      [resolved : String (string.copy (& item.resolved))]
      [expected-module : ast.AstMaybeModuleName
        (match item.expected-module
          [(Some expected-id) (ast.AstMaybeModuleName.Some expected-id)]
          [(No) (ast.AstMaybeModuleName.No)])]
      [cfgs : sym_i64_env.SymI64Env
        (sym_i64_env.SymI64Env
          item.cfgs.store-address
          item.cfgs.head
          item.cfgs.key-bloom)]
      [tli-hit : bool
        (and
          (or
            (not item.package?)
            (compiler-load-string-prefix-at? (& item.import-path) "stdlib." 0))
          (compiler-load-session-state-tli-has-module?
            load-state
            (& item.import-path)))]
      [result : ResultCompilerLoadWithPaths
        (cond
          [tli-hit
            (compiler-load-session-state-tli-hydrate-module!
              load-state
              (& item.import-path)
              seen
              stdlib-roots
              pools)]
          [item.package?
            (let
              [manifest-dir : String (string.copy (& item.manifest-dir))]
              [source-root : String (string.copy (& item.source-root))]
              [fallback : String (string.copy (& item.fallback))]
              [source-fallback : String (string.copy (& item.source-fallback))]
              (compiler-load-package-file-with-paths-and-roots-expect-cache-current-fallback
                resolved
                item.resolved-id
                seen
                stdlib-roots
                expected-module
                true
                (& manifest-dir)
                (& source-root)
                deps
                cfgs
                true
                fallback
                source-fallback
                item.source-fallback-id-hint))]
          [else
            (let
              [import-path : String (string.copy (& item.import-path))]
              [import-root : String (string.copy (& item.import-root))]
              [importer-source-module : String
                (string.copy (& item.importer-source-module))]
              [kind : ast.AstImportKind (ast.AstImportKind.Module)]
              (compiler-load-file-with-paths-and-roots-expect-cfg-root-import-with-state-and-pools
                load-state
                (& resolved)
                item.resolved-id
                seen
                stdlib-roots
                kind
                import-path
                expected-module
                (& import-root)
                cfgs
                pools
                (& importer-source-module)
                item.importer-source-module-id))])]
      (match result
        [(Err diag) (Err diag)]
        [(Ok loaded-decls loaded-paths loaded-modules loaded-seen)
          (compiler-load-drain-deferred-imports-at
            load-state
            items
            (+ index 1)
            (compiler-load-decl-list-append (& decls) (& loaded-decls))
            (compiler-load-decl-path-list-append (& paths) (& loaded-paths))
            (compiler-load-decl-module-list-append
              (& modules)
              (& loaded-modules))
            loaded-seen
            stdlib-roots
            deps
            pools)]))))

(define (compiler-load-drain-deferred-imports
  [load-state : (&mut CompilerLoadSessionState)]
  [loaded : ResultCompilerLoadWithPaths]
  [stdlib-roots : (& svec.Vec)]
  [deps : (& CompilerPkgDeps)]
  [pools : ast.AstNodePoolContext]) : ResultCompilerLoadWithPaths
  (let
    [items : CompilerLoadDeferredImportList
      (owned_view.compiler-owned-element-view
        (compiler-load-session-data load-state).deferred-imports
        0)]
    [result : ResultCompilerLoadWithPaths
      (if (or
        (not (compiler-load-session-state-reflection-observable? load-state))
        (= items.len 0))
        loaded
        (match loaded
          [(Err diag) (Err diag)]
          [(Ok decls paths modules seen)
            (compiler-load-drain-deferred-imports-at
              load-state
              (& items)
              0
              decls
              paths
              modules
              seen
              stdlib-roots
              deps
              pools)]))]
    (in-arena
      (unsafe
        (arena.from-raw-handle
          (compiler-load-session-data load-state).owner-arena))
      (owned_view.compiler-owned-cell-set!
        (compiler-load-session-data load-state).deferred-imports
        0
        (compiler-load-deferred-import-list-empty))
      (when
        (and
          (compiler-load-session-state-reflection-observable? load-state)
          (match (& result)
            [(Ok _ _ _ _) true]
            [(Err _) false]))
        (owned_view.compiler-owned-cell-set!
          (compiler-load-session-data load-state).lazy-import-skip-record-count
          0
          0)))
    result))

(define (compiler-load-drain-deferred-imports-for-state
  [load-state : (&mut CompilerLoadSessionState)]
  [seen : sym_i64_env.SymI64Env]
  [stdlib-roots : (& svec.Vec)]
  [pools : ast.AstNodePoolContext]) : ResultCompilerLoadWithPaths
  (let
    [deps : CompilerPkgDeps (compiler-pkg-deps-empty)]
    (compiler-load-drain-deferred-imports
      load-state
      (Ok
        (ast.ast-decl-list-new)
        (ast.ast-decl-path-list-new)
        (ast.ast-decl-module-list-new)
        seen)
      stdlib-roots
      (& deps)
      pools)))

(define (compiler-load-program-with-paths-and-roots-expect-cfg-root-fallback-with-pools
  [load-state : (&mut CompilerLoadSessionState)]
  [path : (& str)]
  [program : ast.AstProgram]
  [seen : sym_i64_env.SymI64Env]
  [stdlib-roots : (& svec.Vec)]
  [expected-module : ast.AstMaybeModuleName]
  [adopt-declared-module : bool]
  [import-root : String]
  [cfgs : sym_i64_env.SymI64Env]
  [pools : ast.AstNodePoolContext]
  [module-id-fallback : String]
  [parse-identity : CompilerLoadParseIdentity]
  [source-module-fallback : String]
  [source-module-fallback-id : i64]) : ResultCompilerLoadWithPaths
  (let
    [entry-depth : i64
      (array-ref
        (compiler-load-session-data load-state).surface-summary-load-depth
        0)]
    [_ : unit
      (when
        (= entry-depth 0)
        (try
          (compiler-load-check-entry-stdlib-source
            load-state
            (& (compiler-load-normalize-path path))
            stdlib-roots)))]
    [_ : unit
      (compiler-load-session-state-surface-summary-load-enter! load-state)]
    [_reflection : unit
      (compiler-load-session-state-note-program-reflection!
        load-state
        path
        (ast.ast-node-pool-context-expr-segment-bases (& pools))
        (& program))]
    [source-path-id : i64 parse-identity.source-path-id]
    [entry-name : i64 -1]
    [module-fallback : CompilerLoadModuleFallback
      (compiler-load-module-fallback-from-roots-at
        load-state
        path
        stdlib-roots
        module-id-fallback
        parse-identity.module-fallback-id)]
    [source-path : String (cdiag.compiler-diagnostic-shown-path path)]
    [loaded : ResultCompilerLoadWithPaths
      (match program
        [(Program decls-box)
          (let
            [decls : ast.AstDeclList (deref decls-box)]
            [source
              (compiler-load-decls-source-module-or
                (& decls)
                source-module-fallback
                source-module-fallback-id
                (& module-fallback))]
            [explicit-module : bool (tuple-ref source 2)]
            [source-module-id : i64 (tuple-ref source 1)]
            [source-module : String (tuple-ref source 0)]
            [source-empty? : bool
              (= source-module-id cbi.compiler-builtin-id-fix-empty)]
            [lib-module : String
              (if (and
                (not explicit-module)
                (not module-fallback.stdlib-source?)
                (not (compiler-load-stdlib-module-id? source-module-id))
                (not
                  (compiler-load-stdlib-module-id? module-fallback.module-id)))
                (compiler-load-lib-package-module-name
                  load-state
                  (& source-path))
                "")]
            [lib-module-id : i64
              (if (> (string.string-length (& lib-module)) 0)
                (compiler-load-parse-context-name-id (& lib-module))
                -1)]
            [source-module-id : i64
              (if (and (>= lib-module-id 0) (not source-empty?))
                lib-module-id
                source-module-id)]
            [source-module : String
              (if (and (>= lib-module-id 0) (not source-empty?))
                (string.copy (& lib-module))
                source-module)]
            [module-fallback : CompilerLoadModuleFallback
              (if (>= lib-module-id 0)
                (CompilerLoadModuleFallback lib-module lib-module-id false)
                module-fallback)]
            [marker-owner-id : i64
              (compiler-load-file-marker-owner-id
                explicit-module
                (& module-fallback)
                parse-identity.decl-owner-id)]
            [identity
              (compiler-load-decls-module-id-with-fallback
                (string.copy source-path)
                (& decls)
                module-fallback.module
                module-fallback.module-id)]
            [load-decls : ast.AstDeclList
              (compiler-load-contextual-moduleless-decls
                decls
                (& source-module)
                source-module-id)]
            [scan-decls : ast.AstDeclList
              (compiler-load-importer-scan-decls (& load-decls))]
            (compiler-load-entry-projection! load-state (& load-decls))
            (match identity
              [(Ok module-id module-name-id)
                (when
                  (compiler-load-no-expected-module? expected-module)
                  (when
                    (and
                      (not explicit-module)
                      (not (compiler-load-stdlib-module-id? module-name-id)))
                    (when
                      (= source-module-id cbi.compiler-builtin-id-fix-empty)
                      (set!
                        entry-name
                        (compiler-load-source-name-id
                          load-state
                          (& source-path)
                          (& import-root)))
                      (set! module-name-id entry-name)
                      (set! module-id (ci.intern-str entry-name)))
                    (when (< entry-name 0) (set! entry-name module-name-id)))
                  ;; The entry holds its name. A load with an empty SEEN is a prelude.
                  (when
                    (or (>= entry-name 0) (>= seen.head 0))
                    (set!
                      seen
                      (sym_i64_env.sym-i64-bind-id
                        seen
                        (compiler-load-entry-key-id module-name-id)
                        source-path-id))))
                (match (match (compiler-load-check-expected-module
                  (& (string.copy source-path))
                  (if adopt-declared-module
                    No
                    expected-module)
                  (string.copy module-id)
                  module-name-id)
                  [(Ok _ _)
                    (compiler-load-check-module-holder
                      load-state
                      module-name-id
                      source-path-id
                      seen
                      false)]
                  [(Err diag) (ResultCompilerLoadAliasCheck.Err diag)])
                  [(Ok)
                    (let
                      [seen? : bool
                        (compiler-load-seen-file? (& seen) module-name-id)]
                      [view : i64
                        (compiler-load-module-view-open!
                          path
                          source-path-id
                          module-name-id
                          cfgs
                          stdlib-roots
                          (& import-root))]
                      [skip : ResultCompilerLoadWithPaths
                        (compiler-load-seen-module-with-paths
                          (& (string.copy source-path))
                          source-path-id
                          (& (string.copy module-id))
                          module-name-id
                          (& load-decls)
                          seen)]
                      (compiler-load-module-view-close!
                        view
                        (if (and seen? (< view 0))
                          (Ok
                            (ast.ast-decl-list-new)
                            (ast.ast-decl-path-list-new)
                            (ast.ast-decl-module-list-new)
                            seen)
                          (match (compiler-load-check-dotted-import-aliases
                            (string.copy source-path)
                            (& load-decls))
                            [(Ok)
                              (compiler-load-session-state-surface-summary-remove-source!
                                load-state
                                source-path-id)
                              (compiler-load-session-state-record-surface-summary!
                                load-state
                                (&
                                  (compiler-load-surface-summary-from-decls
                                    (& (string.copy source-path))
                                    source-path-id
                                    (& (string.copy import-root))
                                    module-name-id
                                    source-module-id
                                    explicit-module
                                    (not
                                      (compiler-load-no-expected-module?
                                        expected-module))
                                    (& load-decls))))
                              (compiler-load-own-first-marker
                                marker-owner-id
                                (& source-module)
                                (compiler-load-decls-with-module-and-roots-cfg-root-with-pools
                                  load-state
                                  (CompilerLoadTraversalContext
                                    source-path-id
                                    parse-identity.decl-owner-id
                                    marker-owner-id
                                    (& scan-decls))
                                  load-decls
                                  (string.copy source-path)
                                  (string.copy module-id)
                                  module-name-id
                                  (& (string.copy source-module))
                                  source-module-id
                                  ;; An import gives an entry its name.
                                  (sym_i64_env.sym-i64-bind-id
                                    seen
                                    (if (>= entry-name 0)
                                      (compiler-load-entry-key-id
                                        cbi.compiler-builtin-id-fix-empty)
                                      module-name-id)
                                    (if (>= entry-name 0)
                                      (- -2 entry-name)
                                      source-path-id))
                                  stdlib-roots
                                  import-root
                                  cfgs
                                  pools))]
                            [(Err diag) (Err diag)]))
                        skip
                        seen?))]
                  [(Err diag) (Err diag)])]
              [(Err diag) (Err diag)]))])]
    [final-loaded : ResultCompilerLoadWithPaths
      (compiler-load-imported-entry
        pools
        source-path-id
        entry-name
        (if (or (= entry-depth 0) (>= entry-name 0))
          (let
            [deps : CompilerPkgDeps (compiler-pkg-deps-empty)]
            (compiler-load-drain-deferred-imports
              load-state
              loaded
              stdlib-roots
              (& deps)
              pools))
          loaded)
        load-state)]
    (compiler-load-session-state-surface-summary-load-exit! load-state)
    (if (= entry-depth 0)
      (match (compiler-load-session-state-partial-load-exit
        load-state
        final-loaded)
        [(Ok decls paths modules loaded-seen)
          (let
            [_
              (try
                (compiler-load-check-unqualified-imports-in-pool
                  (& (ast.ast-expr-pool-cell-read pools.expr-pool))
                  source-path
                  (& decls)
                  paths
                  ImportCollisionsOnly))]
            (Ok decls paths modules loaded-seen))]
        [(Err diag) (Err diag)])
      final-loaded)))

(define (compiler-load-program-with-paths-and-roots-expect-cfg-root
  [path : (& str)]
  [program : ast.AstProgram]
  [seen : sym_i64_env.SymI64Env]
  [stdlib-roots : (& svec.Vec)]
  [expected-module : ast.AstMaybeModuleName]
  [import-root : String]
  [cfgs : sym_i64_env.SymI64Env]
  [parse-identity : CompilerLoadParseIdentity]) : ResultCompilerLoadWithPaths
  (let
    [pools : ast.AstNodePoolContext (ast.ast-node-pool-context-capture-active)]
    [active : CompilerLoadSessionState compiler-load-active-session-state]
    [result : ResultCompilerLoadWithPaths
      (compiler-load-program-with-paths-and-roots-expect-cfg-root-with-pools
        (&mut active)
        (& (string.copy path))
        program
        seen
        stdlib-roots
        expected-module
        import-root
        cfgs
        pools
        parse-identity)]
    (unsafe
      (ast.ast-node-pool-context-install! pools))
    result))

(define (compiler-load-source-with-paths
  [path : (& str)]
  [source : (& str)]
  [seen : sym_i64_env.SymI64Env]) : ResultCompilerLoadWithPaths
  (compiler-load-source-with-paths-and-roots path source seen (& (svec.new))))

(define (compiler-load-source-with-paths-and-roots
  [path : (& str)]
  [source : (& str)]
  [seen : sym_i64_env.SymI64Env]
  [stdlib-roots : (& svec.Vec)]) : ResultCompilerLoadWithPaths
  (compiler-load-source-with-paths-and-roots-expect
    (& (string.copy path))
    source
    seen
    stdlib-roots
    No))

(define (compiler-load-source-with-paths-and-roots-cfg
  [path : (& str)]
  [source : (& str)]
  [seen : sym_i64_env.SymI64Env]
  [stdlib-roots : (& svec.Vec)]
  [cfgs : sym_i64_env.SymI64Env]) : ResultCompilerLoadWithPaths
  (compiler-load-source-with-paths-and-roots-expect-cfg
    path
    source
    seen
    stdlib-roots
    No
    cfgs
    false))

(define (compiler-load-source-with-paths-and-roots-expect
  [path : (& str)]
  [source : (& str)]
  [seen : sym_i64_env.SymI64Env]
  [stdlib-roots : (& svec.Vec)]
  [expected-module : ast.AstMaybeModuleName]) : ResultCompilerLoadWithPaths
  (compiler-load-source-with-paths-and-roots-expect-cfg
    path
    source
    seen
    stdlib-roots
    expected-module
    (parser.compiler-cfg-empty)
    false))

;; Diagnostic parsing places persistent AST payloads in the selected node pool.
(define (compiler-load-parse-source-diagnostic-escaping
  [path : String]
  [source : (& str)]
  [cfgs : sym_i64_env.SymI64Env]
  [stdlib-text? : bool]) : parser.ResultAstProgramDiagnostic
  (let
    [pools : ast.AstNodePoolContext (ast.ast-node-pool-context-capture-active)]
    [parsed : parser.ResultAstProgramDiagnostic
      (compiler-load-parse-source-diagnostic-escaping-with-pools
        (& compiler-load-active-session-state)
        path
        source
        cfgs
        pools
        stdlib-text?)]
    (unsafe
      (ast.ast-node-pool-context-install! pools))
    parsed))

;; A parse in a multi-view load logs the cfgs it reads and the arms it keeps
;; (#12266), quote-like forms included. STDLIB-TEXT?: SOURCE is from the image or
;; a named root. A logical `stdlib/` PATH does not tell, a user file can lie there.
(define (compiler-load-parse-source-diagnostic-escaping-with-pools
  [state : (& CompilerLoadSessionState)]
  [path : String]
  [source : (& str)]
  [cfgs : sym_i64_env.SymI64Env]
  [pools : ast.AstNodePoolContext]
  [stdlib-text? : bool]) : parser.ResultAstProgramDiagnostic
  (unless
    stdlib-text?
    (set! cfgs (compiler-load-source-parse-cfgs state (& path) cfgs)))
  (unless
    (compiler-load-multi-view? state)
    (return
      (parser.parse-ast-source-diagnostic-with-cfg-and-pools
        path
        source
        cfgs
        pools)))
  (let
    [log : (__tl_dyn-array sym_i64_env.SymI64Env)
      (__tl_make-array sym_i64_env.SymI64Env 2)]
    [path-id : i64 (compiler-load-source-path-id (& path))]
    (for [slot (iterator.range 0 2)]
      (set! (array-ref log slot) (sym_i64_env.sym-i64-empty)))
    (parser.compiler-parse-cfg-consults! cfgs (& log) true)
    (let
      [parsed : parser.ResultAstProgramDiagnostic
        (parser.parse-ast-source-diagnostic-with-cfg-and-pools
          path
          source
          cfgs
          pools)]
      (parser.compiler-parse-cfg-consults! cfgs (& log) false)
      (in-arena
        (compiler-load-session-data state).owner-arena-handle
        (let
          [views : CompilerLoadModuleViews (compiler-load-module-views state)]
          (__tl_array-push!
            views.parses
            (CompilerLoadParseLog
              path-id
              (compiler-load-cfg-key-copy (& (array-ref log 0)))
              (sym_i64_env.sym-i64-lookup-id-or (& (array-ref log 1)) -1 -1)))
          (compiler-load-module-views-set! state views)))
      parsed)))

(define (compiler-load-parse-file-diagnostic-escaping
  [path : String]
  [cfgs : sym_i64_env.SymI64Env]) : parser.ResultAstProgramDiagnostic
  (let
    [pools : ast.AstNodePoolContext (ast.ast-node-pool-context-capture-active)]
    [result : parser.ResultAstProgramDiagnostic
      (compiler-load-parse-file-diagnostic-detached-with-pools
        (& compiler-load-active-session-state)
        path
        cfgs
        pools)]
    ;; Serial package loading reads the compatibility pools after this boundary.
    ;; Publish the appended nodes before traversing imports.
    (unsafe
      (ast.ast-node-pool-context-install! pools))
    result))

(define (compiler-load-parse-file-diagnostic-escaping-with-pools
  [load-state : (& CompilerLoadSessionState)]
  [path : String]
  [cfgs : sym_i64_env.SymI64Env]
  [pools : ast.AstNodePoolContext]) : parser.ResultAstProgramDiagnostic
  (match (compiler-load-session-state-try-read-source-text load-state (& path))
    [(OkIoString source)
      (compiler-load-parse-source-diagnostic-escaping-with-pools
        load-state
        path
        (& source)
        cfgs
        pools
        false)]
    [(ErrIoString _) (Err (compiler-load-source-read-diagnostic (& path)))]))

;; The pool owns the AST as it is built. Release the source and parser
;; temporaries on either exit, rolling back all appended rows on failure.
(define (compiler-load-parse-file-diagnostic-detached-with-pools
  [load-state : (& CompilerLoadSessionState)]
  [path : String]
  [cfgs : sym_i64_env.SymI64Env]
  [pools : ast.AstNodePoolContext]) : parser.ResultAstProgramDiagnostic
  (let
    [caller-arena : i64 (arena.tl_arena_current)]
    [scratch-root : i64 (arena.tl_arena_make)]
    [_use-scratch : unit
      (unsafe
        (arena.tl_arena_set scratch-root))]
    [origin-storage : i64
      (parser.compiler-parse-origin-storage
        (parser.compiler-parse-control-from-cfg cfgs))]
    [origin-mark : parser.CompilerParseOriginCheckpoint
      (parser.compiler-parse-origin-checkpoint origin-storage)]
    [records-start : i64 (reader.sp-node-pool-len)]
    [parsed : parser.ResultAstProgramDiagnostic
      (compiler-load-parse-file-diagnostic-escaping-with-pools
        load-state
        path
        cfgs
        pools)]
    (match parsed
      [(Ok program)
        (unsafe
          (arena.tl_arena_set caller-arena))
        (let
          [out : parser.ResultAstProgramDiagnostic (Ok program)]
          (unsafe
            (arena.tl_arena_destroy scratch-root))
          out)]
      [(Err diag)
        (let
          [_restore-caller : unit
            (unsafe
              (arena.tl_arena_set caller-arena))]
          [stable-diag : (Box cdiag.CompilerDiagnostic)
            (box (cdiag.compiler-diagnostic-copy (deref diag)))]
          [out : parser.ResultAstProgramDiagnostic (Err stable-diag)]
          (parser.compiler-parse-origin-rollback! origin-storage origin-mark)
          (reader.sp-node-pool-truncate! records-start)
          (unsafe
            (arena.tl_arena_destroy scratch-root))
          out)])))

(define (compiler-load-cache-program-result
  [key : CompilerLoadProgramCacheKey]
  [result : parser.ResultAstProgramDiagnostic]) : parser.ResultAstProgramDiagnostic
  (let
    [program (try result)]
    (if (compiler-load-program-cache-store key (& program))
      (compiler-load-session-note-persistent!)
      unit)
    (Ok program)))

(define (compiler-load-cache-program-result-with-pools
  [load-state : (&mut CompilerLoadSessionState)]
  [key : CompilerLoadProgramCacheKey]
  [result : parser.ResultAstProgramDiagnostic]
  [pools : ast.AstNodePoolContext]) : parser.ResultAstProgramDiagnostic
  (let
    [program (try result)]
    (if (compiler-load-session-state-program-cache-store
      load-state
      key
      (& program))
      (compiler-load-session-state-note-persistent-with-pools! load-state pools)
      unit)
    (Ok program)))

;; Carry target-arena-owned cache inputs across `in-arena`'s restoration. Cache
;; table growth and persistent-floor bookkeeping deliberately remain in the
;; caller's arena, matching the former raw switch/restore protocol exactly.
(defstruct CompilerLoadPersistentProgramResult
  (key CompilerLoadProgramCacheKey)
  (result parser.ResultAstProgramDiagnostic))

(define (compiler-load-parse-file-diagnostic-cache-miss
  [key : CompilerLoadProgramCacheKey]
  [path : String]
  [cfgs : sym_i64_env.SymI64Env]) : parser.ResultAstProgramDiagnostic
  (if (compiler-load-program-cache-can-store key)
    (let
      [persistent : CompilerLoadPersistentProgramResult
        (in-arena
          (unsafe
            (arena.from-raw-handle ast.node-pool-base-arena))
          (CompilerLoadPersistentProgramResult
            (compiler-load-program-cache-key-copy key)
            (compiler-load-parse-file-diagnostic-escaping path cfgs)))]
      (match persistent
        [(CompilerLoadPersistentProgramResult persistent-key parsed)
          (compiler-load-cache-program-result persistent-key parsed)]))
    (compiler-load-parse-file-diagnostic-escaping path cfgs)))

(define (compiler-load-parse-file-diagnostic-cache-miss-with-pools
  [load-state : (&mut CompilerLoadSessionState)]
  [key : CompilerLoadProgramCacheKey]
  [path : String]
  [cfgs : sym_i64_env.SymI64Env]
  [pools : ast.AstNodePoolContext]) : parser.ResultAstProgramDiagnostic
  (if (compiler-load-session-state-program-cache-can-store load-state key)
    (let
      [persistent : CompilerLoadPersistentProgramResult
        (in-arena
          (unsafe
            (arena.from-raw-handle (ast.ast-node-pool-context-base-arena pools)))
          (CompilerLoadPersistentProgramResult
            (compiler-load-program-cache-key-copy key)
            (compiler-load-parse-file-diagnostic-escaping-with-pools
              load-state
              path
              cfgs
              pools)))]
      (match persistent
        [(CompilerLoadPersistentProgramResult persistent-key parsed)
          (compiler-load-cache-program-result-with-pools
            load-state
            persistent-key
            parsed
            pools)]))
    (compiler-load-parse-file-diagnostic-escaping-with-pools
      load-state
      path
      cfgs
      pools)))

(define (compiler-load-ast-program-result-ok?
  [result : (& result parser.ResultAstProgramDiagnostic)]) : bool
  (match result
    [(Ok _) true]
    [(Err _) false]))

(define (compiler-load-parse-file-diagnostic-cache-miss-local
  [key : CompilerLoadProgramCacheKey]
  [path : String]
  [cfgs : sym_i64_env.SymI64Env]) : parser.ResultAstProgramDiagnostic
  (if (compiler-load-program-cache-can-store key)
    (let
      [start-nodes : i64 (ast.ast-node-pool-len)]
      [cold : parser.ResultAstProgramDiagnostic
        (compiler-load-parse-file-diagnostic-escaping (string.copy path) cfgs)]
      [node-delta : i64 (- (ast.ast-node-pool-len) start-nodes)]
      (if (and
        (compiler-load-ast-program-result-ok? cold)
        (<= node-delta compiler-load-local-program-cache-node-limit))
        (compiler-load-parse-file-diagnostic-cache-miss key path cfgs)
        cold))
    (compiler-load-parse-file-diagnostic-escaping path cfgs)))

(define (compiler-load-parse-file-diagnostic-cache-miss-local-with-pools
  [load-state : (&mut CompilerLoadSessionState)]
  [key : CompilerLoadProgramCacheKey]
  [path : String]
  [cfgs : sym_i64_env.SymI64Env]
  [pools : ast.AstNodePoolContext]) : parser.ResultAstProgramDiagnostic
  (if (compiler-load-session-state-program-cache-can-store load-state key)
    (let
      [start-nodes : i64 (ast.ast-node-pool-context-expr-len pools)]
      [cold : parser.ResultAstProgramDiagnostic
        (compiler-load-parse-file-diagnostic-escaping-with-pools
          load-state
          (string.copy path)
          cfgs
          pools)]
      [node-delta : i64
        (- (ast.ast-node-pool-context-expr-len pools) start-nodes)]
      (if (and
        (compiler-load-ast-program-result-ok? cold)
        (<= node-delta compiler-load-local-program-cache-node-limit))
        (compiler-load-parse-file-diagnostic-cache-miss-with-pools
          load-state
          key
          path
          cfgs
          pools)
        cold))
    (compiler-load-parse-file-diagnostic-escaping-with-pools
      load-state
      path
      cfgs
      pools)))

(define (compiler-load-parse-file-diagnostic-admit-only
  [key : CompilerLoadProgramCacheKey]
  [path : String]
  [cfgs : sym_i64_env.SymI64Env]) : parser.ResultAstProgramDiagnostic
  (let
    [parsed : parser.ResultAstProgramDiagnostic
      (compiler-load-parse-file-diagnostic-escaping path cfgs)]
    (match (& parsed)
      [(Ok _)
        (compiler-load-program-admission-record-persistent key)
        unit]
      [(Err _) unit])
    parsed))

(define (compiler-load-parse-file-diagnostic-admit-only-with-pools
  [load-state : (&mut CompilerLoadSessionState)]
  [key : CompilerLoadProgramCacheKey]
  [path : String]
  [cfgs : sym_i64_env.SymI64Env]
  [pools : ast.AstNodePoolContext]) : parser.ResultAstProgramDiagnostic
  (let
    [parsed : parser.ResultAstProgramDiagnostic
      (compiler-load-parse-file-diagnostic-escaping-with-pools
        load-state
        path
        cfgs
        pools)]
    (match (& parsed)
      [(Ok _)
        (compiler-load-session-state-program-admission-record-persistent
          load-state
          key)
        unit]
      [(Err _) unit])
    parsed))

(define (compiler-load-parse-file-diagnostic-session-id
  [path : String]
  [source-path-id : i64]
  [stdlib-roots : (& svec.Vec)]
  [cfgs : sym_i64_env.SymI64Env]) : parser.ResultAstProgramDiagnostic
  ;; A source provider must see every read, so its checks bypass the cache.
  (if (and
    (compiler-load-session-cache-enabled?)
    (compiler-load-session-program-cache-enabled?)
    (not (compiler-load-session-source-provider-active?)))
    (let
      [key : CompilerLoadProgramCacheKey
        (compiler-load-program-cache-key-id
          CompilerLoadProgramFile
          source-path-id
          cfgs)]
      (match (compiler-load-program-cache-lookup key)
        [(CompilerLoadProgramCacheHit program)
          (compiler-load-program-cache-note-hit!)
          (Ok program)]
        [(CompilerLoadProgramCacheMiss)
          (let
            [immediate : bool
              (if (compiler-load-session-state-program-cache-verify-disk?
                (& compiler-load-active-session-state))
                (compiler-load-session-file-cache-immediate-stdlib?
                  (& (string.copy path))
                  stdlib-roots
                  (&
                    (compiler-load-session-invocation-paths-ref
                      compiler-load-active-session-state).stdlib-fallback))
                (compiler-load-session-file-cache-immediate?
                  (& (string.copy path))
                  stdlib-roots
                  (&
                    (compiler-load-session-invocation-paths-ref
                      compiler-load-active-session-state).stdlib-fallback)))]
            (compiler-load-program-cache-note-miss!)
            (if (or immediate (compiler-load-program-admission-contains? key))
              (if immediate
                (compiler-load-parse-file-diagnostic-cache-miss key path cfgs)
                (compiler-load-parse-file-diagnostic-cache-miss-local
                  key
                  path
                  cfgs))
              (compiler-load-parse-file-diagnostic-admit-only key path cfgs)))]))
    (compiler-load-parse-file-diagnostic-escaping path cfgs)))

(define (compiler-load-parse-file-diagnostic-session-id-with-pools
  [load-state : (&mut CompilerLoadSessionState)]
  [path : String]
  [source-path-id : i64]
  [stdlib-roots : (& svec.Vec)]
  [cfgs : sym_i64_env.SymI64Env]
  [pools : ast.AstNodePoolContext]) : parser.ResultAstProgramDiagnostic
  ;; A source provider must see every read, so its checks bypass the cache.
  (if (and
    (compiler-load-session-state-cache-enabled? load-state)
    (compiler-load-session-state-program-cache-enabled? load-state)
    (not (compiler-load-session-state-source-provider-active? load-state)))
    (let
      [key : CompilerLoadProgramCacheKey
        (compiler-load-session-state-program-cache-key-id
          load-state
          CompilerLoadProgramFile
          source-path-id
          cfgs)]
      (match (compiler-load-session-state-program-cache-lookup-with-pools
        load-state
        key
        pools)
        [(CompilerLoadProgramCacheHit program)
          (compiler-load-session-state-program-cache-note-hit! load-state)
          (Ok program)]
        [(CompilerLoadProgramCacheMiss)
          (let
            [immediate : bool
              (if (compiler-load-session-state-program-cache-verify-disk?
                load-state)
                (compiler-load-session-file-cache-immediate-stdlib?
                  (& (string.copy path))
                  stdlib-roots
                  (&
                    (compiler-load-session-invocation-paths-ref load-state).stdlib-fallback))
                (compiler-load-session-file-cache-immediate?
                  (& (string.copy path))
                  stdlib-roots
                  (&
                    (compiler-load-session-invocation-paths-ref load-state).stdlib-fallback)))]
            (compiler-load-session-state-program-cache-note-miss! load-state)
            (if (or
              immediate
              (compiler-load-session-state-program-admission-contains?
                load-state
                key))
              (if immediate
                (compiler-load-parse-file-diagnostic-cache-miss-with-pools
                  load-state
                  key
                  (string.copy path)
                  cfgs
                  pools)
                (compiler-load-parse-file-diagnostic-cache-miss-local-with-pools
                  load-state
                  key
                  (string.copy path)
                  cfgs
                  pools))
              (compiler-load-parse-file-diagnostic-admit-only-with-pools
                load-state
                key
                (string.copy path)
                cfgs
                pools)))]))
    (compiler-load-parse-file-diagnostic-detached-with-pools
      load-state
      path
      cfgs
      pools)))

(define (compiler-load-parse-embedded-source-diagnostic-cache-miss
  [key : CompilerLoadProgramCacheKey]
  [path : String]
  [source : (& str)]
  [cfgs : sym_i64_env.SymI64Env]) : parser.ResultAstProgramDiagnostic
  (if (compiler-load-program-cache-can-store key)
    (let
      [persistent : CompilerLoadPersistentProgramResult
        (in-arena
          (unsafe
            (arena.from-raw-handle ast.node-pool-base-arena))
          (CompilerLoadPersistentProgramResult
            (compiler-load-program-cache-key-copy key)
            (compiler-load-parse-source-diagnostic-escaping
              path
              source
              cfgs
              true)))]
      (match persistent
        [(CompilerLoadPersistentProgramResult persistent-key parsed)
          (compiler-load-cache-program-result persistent-key parsed)]))
    (compiler-load-parse-source-diagnostic-escaping path source cfgs true)))

(define (compiler-load-parse-embedded-source-diagnostic-cache-miss-with-pools
  [load-state : (&mut CompilerLoadSessionState)]
  [key : CompilerLoadProgramCacheKey]
  [path : String]
  [source : (& str)]
  [cfgs : sym_i64_env.SymI64Env]
  [pools : ast.AstNodePoolContext]) : parser.ResultAstProgramDiagnostic
  (if (compiler-load-session-state-program-cache-can-store load-state key)
    (let
      [persistent : CompilerLoadPersistentProgramResult
        (in-arena
          (unsafe
            (arena.from-raw-handle (ast.ast-node-pool-context-base-arena pools)))
          (CompilerLoadPersistentProgramResult
            (compiler-load-program-cache-key-copy key)
            (compiler-load-parse-source-diagnostic-escaping-with-pools
              load-state
              path
              source
              cfgs
              pools
              true)))]
      (match persistent
        [(CompilerLoadPersistentProgramResult persistent-key parsed)
          (compiler-load-cache-program-result-with-pools
            load-state
            persistent-key
            parsed
            pools)]))
    (compiler-load-parse-source-diagnostic-escaping-with-pools
      load-state
      path
      source
      cfgs
      pools
      true)))

(define (compiler-load-parse-embedded-source-diagnostic-session-id
  [path : String]
  [source-path-id : i64]
  [source : (& str)]
  [cfgs : sym_i64_env.SymI64Env]) : parser.ResultAstProgramDiagnostic
  (compiler-load-session-note-embedded-stdlib-source!)
  (compiler-load-session-state-note-embedded-source!
    (& compiler-load-active-session-state)
    (& path)
    source)
  (if (and
    (compiler-load-session-cache-enabled?)
    (compiler-load-session-program-cache-enabled?)
    (not (compiler-load-session-source-provider-active?)))
    (let
      [key : CompilerLoadProgramCacheKey
        (compiler-load-program-cache-key-id
          CompilerLoadProgramEmbedded
          source-path-id
          cfgs)]
      (match (compiler-load-program-cache-lookup key)
        [(CompilerLoadProgramCacheHit program)
          (compiler-load-program-cache-note-hit!)
          (Ok program)]
        [(CompilerLoadProgramCacheMiss)
          (compiler-load-program-cache-note-miss!)
          (compiler-load-parse-embedded-source-diagnostic-cache-miss
            key
            (string.copy path)
            source
            cfgs)]))
    (compiler-load-parse-source-diagnostic-escaping path source cfgs true)))

(define (compiler-load-parse-embedded-source-diagnostic-session-id-with-pools
  [load-state : (&mut CompilerLoadSessionState)]
  [path : String]
  [source-path-id : i64]
  [source : (& str)]
  [cfgs : sym_i64_env.SymI64Env]
  [pools : ast.AstNodePoolContext]) : parser.ResultAstProgramDiagnostic
  (compiler-load-session-state-note-embedded-stdlib-source! load-state)
  (compiler-load-session-state-note-embedded-source! load-state (& path) source)
  (if (and
    (compiler-load-session-state-cache-enabled? load-state)
    (compiler-load-session-state-program-cache-enabled? load-state)
    (not (compiler-load-session-state-source-provider-active? load-state)))
    (let
      [key : CompilerLoadProgramCacheKey
        (compiler-load-session-state-program-cache-key-id
          load-state
          CompilerLoadProgramEmbedded
          source-path-id
          cfgs)]
      (match (compiler-load-session-state-program-cache-lookup-with-pools
        load-state
        key
        pools)
        [(CompilerLoadProgramCacheHit program)
          (compiler-load-session-state-program-cache-note-hit! load-state)
          (Ok program)]
        [(CompilerLoadProgramCacheMiss)
          (compiler-load-session-state-program-cache-note-miss! load-state)
          (compiler-load-parse-embedded-source-diagnostic-cache-miss-with-pools
            load-state
            key
            path
            source
            cfgs
            pools)]))
    (compiler-load-parse-source-diagnostic-escaping-with-pools
      load-state
      path
      source
      cfgs
      pools
      true)))

(define (compiler-load-source-with-paths-and-roots-expect-cfg
  [path : (& str)]
  [source : (& str)]
  [seen : sym_i64_env.SymI64Env]
  [stdlib-roots : (& svec.Vec)]
  [expected-module : ast.AstMaybeModuleName]
  [cfgs : sym_i64_env.SymI64Env]
  [stdlib-text? : bool]) : ResultCompilerLoadWithPaths
  (let
    [fallback : String (compiler-load-canonical-module-id-from-path path)]
    [parse-identity : CompilerLoadParseIdentity
      (compiler-load-parse-identity
        (& (string.copy path))
        (& fallback)
        expected-module)]
    [program
      (try
        (compiler-load-parse-source-diagnostic-escaping
          (string.copy path)
          source
          cfgs
          stdlib-text?))]
    (compiler-load-program-with-paths-and-roots-expect-cfg
      path
      program
      seen
      stdlib-roots
      expected-module
      cfgs
      parse-identity)))

(define (compiler-load-source-with-paths-and-roots-expect-cfg-with-pools
  [load-state : (&mut CompilerLoadSessionState)]
  [path : (& str)]
  [source : (& str)]
  [seen : sym_i64_env.SymI64Env]
  [stdlib-roots : (& svec.Vec)]
  [expected-module : ast.AstMaybeModuleName]
  [cfgs : sym_i64_env.SymI64Env]
  [pools : ast.AstNodePoolContext]
  [stdlib-text? : bool]) : ResultCompilerLoadWithPaths
  (let
    [fallback : String (compiler-load-canonical-module-id-from-path path)]
    [parse-identity : CompilerLoadParseIdentity
      (compiler-load-parse-identity
        (& (string.copy path))
        (& fallback)
        expected-module)]
    [program
      (try
        (compiler-load-parse-source-diagnostic-escaping-with-pools
          load-state
          (string.copy path)
          source
          cfgs
          pools
          stdlib-text?))]
    (compiler-load-program-with-paths-and-roots-expect-cfg-with-pools
      load-state
      path
      program
      seen
      stdlib-roots
      expected-module
      cfgs
      pools
      parse-identity)))

(define (compiler-load-source
  [path : (& str)]
  [source : (& str)]
  [seen : sym_i64_env.SymI64Env]) : ResultCompilerLoad
  (match (compiler-load-source-with-paths path source seen)
    [(Ok decls _ _ loaded) (Ok decls loaded)]
    [(Err diag) (Err diag)]))

(define (compiler-load-file-with-paths-and-roots
  [path : (& str)]
  [seen : sym_i64_env.SymI64Env]
  [stdlib-roots : (& svec.Vec)]) : ResultCompilerLoadWithPaths
  (compiler-load-file-with-paths-and-roots-expect path seen stdlib-roots No))

(define (compiler-load-file-with-paths-and-roots-cfg
  [path : (& str)]
  [seen : sym_i64_env.SymI64Env]
  [stdlib-roots : (& svec.Vec)]
  [cfgs : sym_i64_env.SymI64Env]) : ResultCompilerLoadWithPaths
  (compiler-load-with-embedded-core-macro-prelude
    (compiler-load-file-with-paths-and-roots-expect-cfg
      path
      seen
      stdlib-roots
      No
      cfgs)
    stdlib-roots
    cfgs))

;; This API loads no prelude, but every embedded stdlib module calls the core
;; macros bare (`and` in `stdlib/format.tl`), and an explicit import of the
;; embedded `stdlib.core_macros` (its inline tests blanked) can be skipped as
;; an unused lazy import. So a load that resolved an embedded stdlib module and
;; holds no core macros gets the core-macro prelude ahead of its declarations,
;; as the CLI loads it (#11171).
(define (compiler-load-with-embedded-core-macro-prelude
  [loaded : ResultCompilerLoadWithPaths]
  [stdlib-roots : (& svec.Vec)]
  [cfgs : sym_i64_env.SymI64Env]) : ResultCompilerLoadWithPaths
  (match loaded
    [(Ok decls paths modules seen)
      (if (or
        (sym_i64_env.sym-i64-contains-id
          seen
          cbi.compiler-builtin-id-core-macros-module)
        (<
          (__tl-project-field
            (array-ref
              (compiler-load-session-data compiler-load-active-session-state).embedded-stdlib-provenance.embedded-source-paths
              0)
            head)
          0))
        (Ok decls paths modules seen)
        (match (compiler-load-core-macro-prelude-with-roots-cfg
          seen
          stdlib-roots
          cfgs)
          [(Ok macro-decls macro-paths macro-modules macro-seen)
            (Ok
              (compiler-load-decl-list-append (& macro-decls) (& decls))
              (compiler-load-decl-path-list-append (& macro-paths) (& paths))
              (compiler-load-decl-module-list-append
                (& macro-modules)
                (& modules))
              macro-seen)]
          [(Err diag) (Err diag)]))]
    [(Err diag) (Err diag)]))

(define (compiler-load-file-with-paths-and-roots-cfg-with-pools
  [load-state : (&mut CompilerLoadSessionState)]
  [path : (& path str)]
  [seen : sym_i64_env.SymI64Env]
  [stdlib-roots : (& svec.Vec)]
  [cfgs : sym_i64_env.SymI64Env]
  [pools : ast.AstNodePoolContext]) : ResultCompilerLoadWithPaths
  (compiler-load-file-with-paths-and-roots-expect-cfg-with-pools
    load-state
    path
    seen
    stdlib-roots
    No
    cfgs
    pools))

(define (compiler-load-file-with-paths-and-roots-expect
  [path : (& str)]
  [seen : sym_i64_env.SymI64Env]
  [stdlib-roots : (& svec.Vec)]
  [expected-module : ast.AstMaybeModuleName]) : ResultCompilerLoadWithPaths
  (compiler-load-file-with-paths-and-roots-expect-cfg
    path
    seen
    stdlib-roots
    expected-module
    (parser.compiler-cfg-empty)))

(define (compiler-load-bind-path-dedup
  [loaded : ResultCompilerLoadWithPaths]
  [path-dedup : bool]
  [path-key-id : i64]) : ResultCompilerLoadWithPaths
  (match loaded
    [(Ok decls paths modules loaded-seen)
      (Ok
        decls
        paths
        modules
        (if path-dedup
          (sym_i64_env.sym-i64-bind-id loaded-seen path-key-id 1)
          loaded-seen))]
    [(Err diag) (Err diag)]))

(define (compiler-load-file-with-paths-and-roots-expect-cfg
  [path : (& str)]
  [seen : sym_i64_env.SymI64Env]
  [stdlib-roots : (& svec.Vec)]
  [expected-module : ast.AstMaybeModuleName]
  [cfgs : sym_i64_env.SymI64Env]) : ResultCompilerLoadWithPaths
  (compiler-load-file-with-paths-and-roots-expect-cfg-root
    (& (string.copy path))
    seen
    stdlib-roots
    expected-module
    (compiler-load-dirname path)
    cfgs))

(define (compiler-load-file-with-paths-and-roots-expect-cfg-with-pools
  [load-state : (&mut CompilerLoadSessionState)]
  [path : (& path str)]
  [seen : sym_i64_env.SymI64Env]
  [stdlib-roots : (& svec.Vec)]
  [expected-module : ast.AstMaybeModuleName]
  [cfgs : sym_i64_env.SymI64Env]
  [pools : ast.AstNodePoolContext]) : ResultCompilerLoadWithPaths
  (compiler-load-file-with-paths-and-roots-expect-cfg-root-with-pools
    load-state
    (& (string.copy path))
    seen
    stdlib-roots
    expected-module
    (& (compiler-load-dirname path))
    cfgs
    pools))

(define (compiler-load-file-with-paths-and-roots-expect-cfg-root
  [path : (& str)]
  [seen : sym_i64_env.SymI64Env]
  [stdlib-roots : (& svec.Vec)]
  [expected-module : ast.AstMaybeModuleName]
  [import-root : String]
  [cfgs : sym_i64_env.SymI64Env]) : ResultCompilerLoadWithPaths
  (compiler-load-file-with-paths-and-roots-expect-cfg-root-cache-current
    (string.copy path)
    seen
    stdlib-roots
    expected-module
    import-root
    cfgs
    true))

(define (compiler-load-file-with-paths-and-roots-expect-cfg-root-with-pools
  [load-state : (&mut CompilerLoadSessionState)]
  [path : (& str)]
  [seen : sym_i64_env.SymI64Env]
  [stdlib-roots : (& svec.Vec)]
  [expected-module : ast.AstMaybeModuleName]
  [import-root : (& str)]
  [cfgs : sym_i64_env.SymI64Env]
  [pools : ast.AstNodePoolContext]) : ResultCompilerLoadWithPaths
  (compiler-load-file-with-paths-and-roots-expect-cfg-root-cache-current-with-pools
    load-state
    path
    seen
    stdlib-roots
    expected-module
    import-root
    cfgs
    true
    pools))

;; The classified import identity supplies the fallback and dedup policy.
;; Source imports adopt a declared module, while explicit expect APIs require
;; their caller's identity.
(define (compiler-load-file-with-paths-and-roots-expect-cfg-root-import-with-state-and-pools
  [load-state : (&mut CompilerLoadSessionState)]
  [path : (& str)]
  [source-path-id : i64]
  [seen : sym_i64_env.SymI64Env]
  [stdlib-roots : (& svec.Vec)]
  [kind : (& ast.AstImportKind)]
  [import-path : String]
  [expected-module : ast.AstMaybeModuleName]
  [import-root : (& str)]
  [cfgs : sym_i64_env.SymI64Env]
  [pools : ast.AstNodePoolContext]
  [context-module : (& str)]
  [context-module-id : i64]) : ResultCompilerLoadWithPaths
  (let
    [fallback : String
      (compiler-load-canonical-module-id-from-import-rooted
        kind
        (string.copy import-path)
        (& (string.copy path))
        (& (string.copy import-root)))]
    [source-module : String
      (compiler-load-canonical-source-module-from-import
        kind
        import-path
        (& (string.copy path))
        expected-module
        (& (string.copy context-module)))]
    (compiler-load-file-with-paths-and-roots-expect-cfg-root-cache-current-fallback-with-pools
      load-state
      (string.copy path)
      source-path-id
      seen
      stdlib-roots
      expected-module
      true
      (& (string.copy import-root))
      cfgs
      true
      pools
      context-module-id
      fallback
      (string.copy source-module)
      (if (string.eq source-module context-module)
        context-module-id
        -1)
      (compiler-load-decl-owner-id-from-root import-root path))))

(define (compiler-load-file-with-paths-and-roots-expect-cfg-root-cache-current
  [path : String]
  [seen : sym_i64_env.SymI64Env]
  [stdlib-roots : (& svec.Vec)]
  [expected-module : ast.AstMaybeModuleName]
  [import-root : String]
  [cfgs : sym_i64_env.SymI64Env]
  [cache-current : bool]) : ResultCompilerLoadWithPaths
  (let
    [source-path-id : i64 (compiler-load-source-path-id path)]
    [path-key-id : i64
      (compiler-load-seen-path-key-id
        source-path-id
        cbi.compiler-builtin-id-fix-empty)]
    [path-dedup : bool (compiler-load-no-expected-module? expected-module)]
    (if (compiler-load-session-state-surface-summary-seen-expected-module?
      (& compiler-load-active-session-state)
      source-path-id
      expected-module
      seen)
      (compiler-load-seen-expected-module-with-paths
        (& compiler-load-active-session-state)
        path
        source-path-id
        expected-module
        false
        seen)
      (if (and path-dedup (sym_i64_env.sym-i64-contains-id seen path-key-id))
        (Ok
          (ast.ast-decl-list-new)
          (ast.ast-decl-path-list-new)
          (ast.ast-decl-module-list-new)
          seen)
        (let
          [fallback : String
            (compiler-load-canonical-module-id-from-path (string.copy path))]
          [parse-identity : CompilerLoadParseIdentity
            (CompilerLoadParseIdentity
              source-path-id
              (compiler-load-module-fallback-id-for-parse
                (& fallback)
                expected-module)
              cbi.compiler-builtin-id-fix-empty)]
          [parse-cfgs : sym_i64_env.SymI64Env cfgs]
          [program
            (try
              (if (compiler-load-module-source-on-disk? (& path))
                (if cache-current
                  (compiler-load-parse-file-diagnostic-session-id
                    (string.copy path)
                    source-path-id
                    stdlib-roots
                    parse-cfgs)
                  (compiler-load-parse-file-diagnostic-escaping
                    (string.copy path)
                    parse-cfgs))
                (match (compiler-load-embedded-stdlib-source-for-path (& path))
                  [(CompilerEmbeddedStdlibSomeSource source)
                    (compiler-load-note-embedded-module! (& path))
                    (if cache-current
                      (compiler-load-parse-embedded-source-diagnostic-session-id
                        (string.copy path)
                        source-path-id
                        (& source)
                        parse-cfgs)
                      (compiler-load-parse-source-diagnostic-escaping
                        (string.copy path)
                        (& source)
                        parse-cfgs
                        true))]
                  [(CompilerEmbeddedStdlibNoSource)
                    (parser.ResultAstProgramDiagnostic.Err
                      (compiler-load-source-read-diagnostic (& path)))])))]
          (compiler-load-bind-path-dedup
            (compiler-load-program-with-paths-and-roots-expect-cfg-root
              (& path)
              program
              seen
              stdlib-roots
              expected-module
              import-root
              parse-cfgs
              parse-identity)
            path-dedup
            path-key-id))))))

(define (compiler-load-file-with-paths-and-roots-expect-cfg-root-cache-current-with-pools
  [load-state : (&mut CompilerLoadSessionState)]
  [path : (& str)]
  [seen : sym_i64_env.SymI64Env]
  [stdlib-roots : (& svec.Vec)]
  [expected-module : ast.AstMaybeModuleName]
  [import-root : (& str)]
  [cfgs : sym_i64_env.SymI64Env]
  [cache-current : bool]
  [pools : ast.AstNodePoolContext]) : ResultCompilerLoadWithPaths
  (let
    [fallback : String (compiler-load-canonical-module-id-from-path path)]
    (compiler-load-file-with-paths-and-roots-expect-cfg-root-cache-current-fallback-with-pools
      load-state
      (string.copy path)
      (compiler-load-source-path-id path)
      seen
      stdlib-roots
      expected-module
      false
      import-root
      cfgs
      cache-current
      pools
      cbi.compiler-builtin-id-fix-empty
      fallback
      ""
      cbi.compiler-builtin-id-fix-empty
      cbi.compiler-builtin-id-fix-empty)))

(define (compiler-load-file-with-paths-and-roots-expect-cfg-root-cache-current-fallback-with-pools
  [load-state : (&mut CompilerLoadSessionState)]
  [path : String]
  [source-path-id : i64]
  [seen : sym_i64_env.SymI64Env]
  [stdlib-roots : (& svec.Vec)]
  [expected-module : ast.AstMaybeModuleName]
  [adopt-declared-module : bool]
  [import-root : (& str)]
  [cfgs : sym_i64_env.SymI64Env]
  [cache-current : bool]
  [pools : ast.AstNodePoolContext]
  [context-module-id : i64]
  [module-id-fallback : String]
  [source-module-fallback : String]
  [source-module-fallback-id-hint : i64]
  [decl-owner-id : i64]) : ResultCompilerLoadWithPaths
  (let
    [path-dedup : bool (compiler-load-no-expected-module? expected-module)]
    [path-key-id : i64
      (compiler-load-seen-path-key-id source-path-id context-module-id)]
    (if (compiler-load-session-state-surface-summary-seen-expected-module?
      load-state
      source-path-id
      expected-module
      seen)
      (compiler-load-seen-expected-module-with-paths
        load-state
        path
        source-path-id
        expected-module
        adopt-declared-module
        seen)
      (let
        [_reload : unit
          (let
            [entries (& (compiler-load-session-data load-state).entry-sources)]
            [count : i64 (array-ref entries 0)]
            (for [index (iterator.range 0 count)]
              (let
                [signed-id : i64 (array-ref entries (+ 1 (* 2 index)))]
                [entry-path-id : i64
                  (if (< signed-id 0)
                    (- 0 signed-id)
                    signed-id)]
                (when
                  (compiler-load-same-source-path-id?
                    entry-path-id
                    source-path-id)
                  (let
                    [module-id : i64 (array-ref entries (+ 2 (* 2 index)))]
                    [path : String (ci.intern-str entry-path-id)]
                    (return
                      (if (< signed-id 0)
                        (Err
                          (box
                            (cdiag.compiler-diagnostic-load
                              ModuleIdentity
                              (cdiag.compiler-diagnostic-at-start
                                (ci.intern-str entry-path-id)
                                (str_cat.str-cat
                                  "compiler-load: an import reaches the nameless entry file "
                                  (ci.intern-str entry-path-id)
                                  "; add `(module "
                                  (ci.intern-str
                                    (compiler-load-source-name-id
                                      load-state
                                      (& path)
                                      (& (compiler-load-dirname (& path)))))
                                  ")` to that file")))))
                        (compiler-load-seen-module-with-paths
                          (& path)
                          source-path-id
                          ""
                          module-id
                          (&
                            (ast.ast-decl-list-singleton
                              (ast.ast-decl-module-id module-id)))
                          seen))))))))]
        (if (and path-dedup (sym_i64_env.sym-i64-contains-id seen path-key-id))
          (Ok
            (ast.ast-decl-list-new)
            (ast.ast-decl-path-list-new)
            (ast.ast-decl-module-list-new)
            seen)
          (let
            [parse-identity : CompilerLoadParseIdentity
              (CompilerLoadParseIdentity
                source-path-id
                (compiler-load-module-fallback-id-for-parse
                  (& (string.copy module-id-fallback))
                  expected-module)
                decl-owner-id)]
            [module-id-fallback-id : i64 parse-identity.module-fallback-id]
            [source-module-fallback-id : i64
              (cond
                [(>= source-module-fallback-id-hint 0)
                  source-module-fallback-id-hint]
                [(= (string.string-length source-module-fallback) 0)
                  cbi.compiler-builtin-id-fix-empty]
                [(string.eq source-module-fallback module-id-fallback)
                  module-id-fallback-id]
                [else
                  (compiler-load-parse-context-name-id source-module-fallback)])]
            [parse-cfgs : sym_i64_env.SymI64Env cfgs]
            [serve : bool
              (compiler-load-session-state-parsed-programs-serve?
                load-state
                cache-current)]
            [consumer : CompilerLoadParsedProgramConsumer
              (CompilerLoadParsedProgramConsumer
                true
                (string.copy path)
                seen
                (string.copy module-id-fallback)
                parse-identity.module-fallback-id)]
            [disk? : bool
              (compiler-load-module-source-on-disk-with-state?
                load-state
                (& path))]
            [source : String
              (if disk?
                ""
                (try (compiler-load-bundled-text load-state (& path))))]
            [program
              (try
                (match (compiler-load-session-state-parse-shared
                  load-state
                  serve
                  cache-current
                  (if disk?
                    CompilerLoadProgramFile
                    CompilerLoadProgramEmbedded)
                  (& path)
                  source-path-id
                  (& source)
                  parse-cfgs
                  pools
                  (& consumer)
                  stdlib-roots)
                  [(Ok program) (parser.ResultAstProgramDiagnostic.Ok program)]
                  [(Err failure)
                    (if disk?
                      (compiler-load-session-state-recover-file-program
                        load-state
                        (& path)
                        failure
                        parse-cfgs
                        pools)
                      (compiler-load-session-state-recover-source-program
                        load-state
                        (& path)
                        (& source)
                        failure
                        parse-cfgs
                        pools
                        true))]))]
            (compiler-load-bind-path-dedup
              (compiler-load-program-with-paths-and-roots-expect-cfg-root-fallback-with-pools
                load-state
                (& path)
                program
                seen
                stdlib-roots
                expected-module
                adopt-declared-module
                (string.copy import-root)
                parse-cfgs
                pools
                (string.copy module-id-fallback)
                parse-identity
                (string.copy source-module-fallback)
                source-module-fallback-id)
              path-dedup
              path-key-id)))))))

(define (compiler-load-source-fallback-with-pools
  [state : (&mut CompilerLoadSessionState)]
  [path : (& str)]
  [seen : sym_i64_env.SymI64Env]
  [stdlib-roots : (& svec.Vec)]
  [expected-module : ast.AstMaybeModuleName]
  [cfgs : sym_i64_env.SymI64Env]
  [module-id-fallback : String]
  [source-module-fallback : (& str)]
  [pools : ast.AstNodePoolContext]) : ResultCompilerLoadWithPaths
  (compiler-load-file-with-paths-and-roots-expect-cfg-root-cache-current-fallback-with-pools
    state
    (string.copy path)
    (compiler-load-source-path-id path)
    seen
    stdlib-roots
    expected-module
    false
    (& (compiler-load-dirname path))
    cfgs
    true
    pools
    cbi.compiler-builtin-id-fix-empty
    module-id-fallback
    (string.copy source-module-fallback)
    (if (= (string.string-length source-module-fallback) 0)
      cbi.compiler-builtin-id-fix-empty
      -1)
    cbi.compiler-builtin-id-fix-empty))

(define (compiler-load-file-with-paths-and-roots-expect-cfg-fallback
  [path : (& str)]
  [seen : sym_i64_env.SymI64Env]
  [stdlib-roots : (& svec.Vec)]
  [expected-module : ast.AstMaybeModuleName]
  [cfgs : sym_i64_env.SymI64Env]
  [module-id-fallback : String]
  [source-module-fallback : (& str)]) : ResultCompilerLoadWithPaths
  (let
    [pools : ast.AstNodePoolContext (ast.ast-node-pool-context-capture-active)]
    [result : ResultCompilerLoadWithPaths
      (compiler-load-source-fallback-with-pools
        (&mut (compiler-load-serial-test-session-state))
        path
        seen
        stdlib-roots
        expected-module
        cfgs
        module-id-fallback
        source-module-fallback
        pools)]
    (unsafe
      (ast.ast-node-pool-context-install! pools))
    result))

;; Read the source stdlib modules that the modules hydrated since the last call
;; import (#12766), each under the roots and cfgs its bundle was built with,
;; which the end-of-load scan checks against every other view.
(define (compiler-load-tli-complete-source-stdlib!
  [state : (&mut CompilerLoadSessionState)]
  [stdlib-roots : (& svec.Vec)]
  [pools : ast.AstNodePoolContext]
  [decls : ast.AstDeclList]
  [paths : ast.AstDeclPathList]
  [modules : ast.AstDeclModuleList]
  [seen : sym_i64_env.SymI64Env]) : ResultCompilerLoadWithPaths
  (let
    [p : (MutPtr CompilerLoadTliCatalogBox) (compiler-load-tli-catalog state)]
    [catalog : CompilerLoadTliCatalogBox
      (unsafe
        (ptr-read p))]
    [pending : (__tl_dyn-array tli_hydrate.TliSourceStdlibImport)
      catalog.multi.pending-source-stdlib]
    [bundles
      (unsafe
        (ptr-read p)).multi.bundles]
    [out-decls : ast.AstDeclList (ast.ast-decl-list-new)]
    [out-paths : ast.AstDeclPathList (ast.ast-decl-path-list-new)]
    [out-modules : ast.AstDeclModuleList (ast.ast-decl-module-list-new)]
    [out-seen : sym_i64_env.SymI64Env seen]
    (set!
      catalog.multi.pending-source-stdlib
      (__tl_make-array tli_hydrate.TliSourceStdlibImport 0))
    (unsafe
      (ptr-write! p catalog))
    (for [import (& pending)]
      (let
        [module-name (& import.module-name)]
        [bundle (& (array-ref bundles.slots import.bundle))]
        [roots : svec.Vec
          (if (string.eq (& bundle.package-root) "")
            (svec.clone-vec stdlib-roots)
            (svec.clone-vec (& bundle.stdlib-roots)))]
        [cfgs : sym_i64_env.SymI64Env (sym_i64_env.sym-i64-empty)]
        (for [name (& bundle.cfg-names)]
          (set!
            cfgs
            (cfg_core.compiler-cfg-enable-id
              cfgs
              (ci.intern (string.copy name)))))
        (match (compiler-load-resolve-stdlib-module-path-with-state
          state
          (compiler-load-dotted-module-path-uncached module-name)
          (& roots))
          [(ManifestError diag) (return (Err diag))]
          [(Err msg)
            (return
              (Err
                (box
                  (cdiag.compiler-diagnostic-at-start
                    (string.copy module-name)
                    (str_cat.str-cat
                      (string.copy (& compiler-load-tli-hydration-error-prefix))
                      msg)))))]
          [(Ok resolved)
            (let
              [previous : ast.AstPoolSelection (ast.ast-pool-selection-save)]
              [loaded : ResultCompilerLoadWithPaths
                (compiler-load-source-fallback-with-pools
                  state
                  (& resolved)
                  out-seen
                  (& roots)
                  (Some (ci.intern (string.copy module-name)))
                  (compiler-load-provider-cfgs (& resolved) cfgs)
                  (string.copy module-name)
                  module-name
                  pools)]
              (unsafe
                (ast.ast-pool-selection-restore! previous))
              (match loaded
                [(Err diag)
                  (return
                    (Err
                      (compiler-load-tli-hydration-diagnostic (& (deref diag)))))]
                [(Ok src-decls src-paths src-modules src-seen)
                  (set!
                    out-decls
                    (compiler-load-decl-list-append (& out-decls) (& src-decls)))
                  (set!
                    out-paths
                    (compiler-load-decl-path-list-append
                      (& out-paths)
                      (& src-paths)))
                  (set!
                    out-modules
                    (compiler-load-decl-module-list-append
                      (& out-modules)
                      (& src-modules)))
                  (set! out-seen src-seen)]))])))
    (if (= (ast.ast-decl-list-len (& out-decls)) 0)
      (Ok decls paths modules out-seen)
      (Ok
        (compiler-load-decl-list-append (& out-decls) (& decls))
        (compiler-load-decl-path-list-append (& out-paths) (& paths))
        (compiler-load-decl-module-list-append (& out-modules) (& modules))
        out-seen))))

(define (compiler-load-stdlib-equiv?
  [st : (& CompilerLoadSessionState)]
  [mp : (& str)]
  [p : (& str)]) : bool
  (let
    [s (compiler-load-stdlib-suffix mp)]
    (= (compiler-load-session-state-stdlib-equivalence-outcome st (& s) p) 1)))

(define (compiler-load-entry-file-with-paths-and-roots-cfg
  [path : (& str)]
  [seen : sym_i64_env.SymI64Env]
  [stdlib-roots : (& svec.Vec)]
  [cfgs : sym_i64_env.SymI64Env]) : ResultCompilerLoadWithPaths
  (compiler-load-file-with-paths-and-roots-expect-cfg-root-cache-current
    (string.copy path)
    seen
    stdlib-roots
    No
    (compiler-load-dirname path)
    cfgs
    false))

(define (compiler-load-entry-file-with-paths-and-roots-cfg-with-pools
  [load-state : (&mut CompilerLoadSessionState)]
  [path : (& path str)]
  [seen : sym_i64_env.SymI64Env]
  [stdlib-roots : (& svec.Vec)]
  [cfgs : sym_i64_env.SymI64Env]
  [pools : ast.AstNodePoolContext]) : ResultCompilerLoadWithPaths
  (compiler-load-file-with-paths-and-roots-expect-cfg-root-cache-current-with-pools
    load-state
    (& (string.copy path))
    seen
    stdlib-roots
    No
    (& (compiler-load-dirname path))
    cfgs
    false
    pools))

(define (compiler-load-package-entry-main-normalized?
  [entry-path : (& str)]
  [decl-path : String]
  [source-name : String]) : bool
  (and (string.eq decl-path entry-path) (string.eq source-name "main")))

(define (compiler-load-root-prefix [root : (& root str)]) : String
  (compiler-load-join-root-path root ""))

(define (compiler-load-path-under-root?
  [path : (& path str)]
  [root : (& root str)]) : bool
  (let
    [prefix : String (compiler-load-root-prefix root)]
    [prefix-len : i64 (string.string-length prefix)]
    (and (> prefix-len 0) (compiler-load-string-prefix-at? path prefix 0))))

(define (compiler-load-owned-path-from-root
  [owner : String]
  [root : (& str)]
  [path : String]) : String
  (let
    [prefix : String (compiler-load-root-prefix root)]
    [prefix-len : i64 (string.string-length prefix)]
    [path-len : i64 (string.string-length path)]
    (cond
      [(= prefix-len 0)
        (if (compiler-load-absolute-path? path)
          path
          (str_cat.str-cat owner "/" (compiler-load-normalize-path path)))]
      [(compiler-load-path-under-root? path root)
        (str_cat.str-cat
          owner
          "/"
          (compiler-load-normalize-path
            (string.substring path prefix-len (- path-len prefix-len))))]
      [(and
          (or
            (compiler-load-string-prefix-at? root "./" 0)
            (compiler-load-string-prefix-at? root ".\\" 0))
          (not (string.contains root "..")))
        path]
      [else
        (let
          [norm-path : String (compiler-load-normalize-path (& path))]
          [norm-root : String (compiler-load-normalize-path root)]
          [norm-prefix : String (compiler-load-root-prefix (& norm-root))]
          [norm-prefix-len : i64 (string.string-length norm-prefix)]
          [norm-path-len : i64 (string.string-length norm-path)]
          (if (and
            (> norm-prefix-len 0)
            (compiler-load-path-under-root? (& norm-path) (& norm-root)))
            (str_cat.str-cat
              owner
              "/"
              (compiler-load-normalize-path
                (string.substring
                  norm-path
                  norm-prefix-len
                  (- norm-path-len norm-prefix-len))))
            path))])))

;: What PATH spells below ROOT, or "" when it lies elsewhere. Both compare as
;: cwd-joined normalized paths, so every spelling of one file gives the same.
(define (compiler-load-path-below-root-at
  [cwd : (& str)]
  [path : (& str)]
  [root : (& str)]) : String
  (let
    [absolute : String (compiler-load-canonical-path-at cwd path)]
    [prefix : String
      (compiler-load-root-prefix (& (compiler-load-canonical-path-at cwd root)))]
    [length : i64 (string.string-length (& prefix))]
    (if (and
      (> length 0)
      (compiler-load-string-prefix-at? (& absolute) (& prefix) 0))
      (string.substring
        (& absolute)
        length
        (- (string.string-length (& absolute)) length))
      "")))

;: The `stdlib/` path of PATH when the stdlib resolver, with ROOTS, reads that
;: module from PATH, else PATH. The root decides, whatever its directory is
;: called (#12559): one that holds the prelude is a whole stdlib, some of whose
;: modules are not bundled, and another supplies only the bundled modules in it,
;: so `src` leaves its own to the package. A path already spelled `stdlib/...` is
;: a logical stdlib path (an embedded source or a canonical stdlib spelling) and
;: is never joined onto CWD.
(define (compiler-load-stdlib-owned-path-at
  [state : (& CompilerLoadSessionState)]
  [cwd : (& str)]
  [path : String]
  [roots : (& svec.Vec)]) : String
  (when
    (compiler-load-embedded-path? (& path))
    (return (cdiag.compiler-diagnostic-shown-path (& path))))
  (when
    (compiler-load-stdlib-import? (& path))
    (return (compiler-load-normalize-path (& path))))
  (for [index (iterator.range 0 (svec.len roots))]
    (let
      [root : String
        (compiler-load-canonical-path-at cwd (& (svec.get roots index "")))]
      [suffix : String (compiler-load-path-below-root-at cwd (& path) (& root))]
      (when
        (and
          (> (string.string-length (& suffix)) 0)
          (or
            (compiler-load-embedded-stdlib-contains? (string.copy (& suffix)))
            (io.file-exists?
              (compiler-load-join-root-path (& root) "core_macros.tl")))
          (match (compiler-load-resolve-stdlib-root-raw-with-state
            state
            (& suffix)
            roots)
            [(RootFound found)
              (string.eq
                (compiler-load-canonical-path-at cwd (& found))
                (compiler-load-canonical-path-at cwd (& path)))]
            [_ false]))
        (return (str_cat.str-cat "stdlib/" suffix)))))
  path)

(define (compiler-load-stdlib-owned-path-from-roots-at
  [state : (& CompilerLoadSessionState)]
  [path : String]
  [stdlib-roots : (& svec.Vec)]) : String
  (compiler-load-stdlib-owned-path-at
    state
    (& (compiler-load-session-invocation-paths-ref state).cwd)
    path
    (&
      (compiler-load-roots-with-fallback
        stdlib-roots
        (& (compiler-load-session-invocation-paths-ref state).stdlib-fallback)))))

(define (compiler-load-stdlib-owned-path-from-roots
  [path : String]
  [stdlib-roots : (& svec.Vec)]) : String
  (compiler-load-stdlib-owned-path-from-roots-at
    (& compiler-load-active-session-state)
    path
    stdlib-roots))

;: The dotted module of a stdlib source PATH under a configured stdlib root,
;: whatever its spelling, or "" for any other path.
(define (compiler-load-stdlib-source-module-id-from-roots-at
  [state : (& CompilerLoadSessionState)]
  [path : (& str)]
  [stdlib-roots : (& svec.Vec)]) : String
  (let
    [owned : String
      (compiler-load-stdlib-owned-path-from-roots-at
        state
        (compiler-load-normalize-path path)
        stdlib-roots)]
    (if (compiler-load-stdlib-source-module-import? (& owned))
      (compiler-load-canonical-module-id-from-path (& owned))
      "")))

(define (compiler-load-module-fallback-from-roots-at
  [state : (& CompilerLoadSessionState)]
  [path : (& str)]
  [stdlib-roots : (& svec.Vec)]
  [fallback : String]
  [fallback-id : i64]) : CompilerLoadModuleFallback
  (let
    [stdlib-module : String
      (compiler-load-stdlib-source-module-id-from-roots-at
        state
        path
        stdlib-roots)]
    (cond
      [(= (string.string-length (& stdlib-module)) 0)
        (CompilerLoadModuleFallback fallback fallback-id false)]
      [(string.eq (& stdlib-module) (& fallback))
        (CompilerLoadModuleFallback fallback fallback-id true)]
      [else
        (let
          [module-id : i64
            (compiler-load-parse-context-name-id (& stdlib-module))]
          (CompilerLoadModuleFallback stdlib-module module-id true))])))

;; A source module's dotted identity corresponds to a path relative to
;; its import root. Generated modules can share that path as provenance.
(define (compiler-load-path-suffix? [path : (& str)] [suffix : (& str)]) : bool
  (let
    [plen : i64 (string.string-length path)]
    [slen : i64 (string.string-length suffix)]
    [start : i64 (- plen slen)]
    (when
      (or
        (< start 0)
        (and
          (> start 0)
          (not
            (compiler-load-path-separator? (string.string-ref path (- start 1))))))
      (return false))
    (for [i (iterator.range 0 slen)]
      (let
        [pc : char (string.string-ref path (+ start i))]
        [sc : char (string.string-ref suffix i)]
        (unless
          (or
            (= pc sc)
            (and
              (compiler-load-path-separator? pc)
              (compiler-load-path-separator? sc)))
          (return false))))
    true))

(define (compiler-load-module-path-suffix?
  [path : (& str)]
  [module-id : i64]
  [module : (& str)]) : bool
  (compiler-load-path-suffix?
    path
    (& (compiler-load-dotted-module-path-id module-id module))))

(define (compiler-load-replay-module-id-from-path [path : (& str)]) : String
  (let
    [roots : svec.Vec (compiler-load-session-stdlib-roots-snapshot)]
    [stdlib-path : String
      (compiler-load-stdlib-owned-path-from-roots
        (compiler-load-canonical-stdlib-path (string.copy path))
        (& roots))]
    (when
      (compiler-load-stdlib-import? (& stdlib-path))
      (return (compiler-load-canonical-module-id-from-path (& stdlib-path))))
    (let
      [absolute : String (compiler-load-canonical-path path)]
      [relative : String
        (compiler-load-root-relative-path
          (&
            (compiler-load-session-invocation-paths-ref
              compiler-load-active-session-state).cwd)
          (& absolute))]
      [best : String relative]
      (for [index (iterator.range 0 (svec.len (& roots)))]
        (let
          [relative : String
            (compiler-load-root-relative-path
              (& (svec.get (& roots) index ""))
              (& absolute))]
          (when
            (and
              (not (compiler-load-absolute-path? (& relative)))
              (<
                (string.string-length (& relative))
                (string.string-length (& best))))
            (set! best relative))))
      (compiler-load-canonical-module-id-from-path
        (&
          (if (compiler-load-absolute-path? (& best))
            (fs.basename path)
            best))))))

(define (compiler-load-package-owned-path
  [package-owner : String]
  [package-root : (& str)]
  [stdlib-roots : (& svec.Vec)]
  [path : String]
  [module : (& str)]) : String
  (let
    [stdlib-path : String
      (compiler-load-stdlib-owned-path-from-roots
        (if (= (string.string-length module) 0)
          (string.copy path)
          (compiler-load-canonical-stdlib-path
            (compiler-load-stdlib-decl-path (string.copy path) module)))
        stdlib-roots)]
    (if (and
      (compiler-load-stdlib-import? stdlib-path)
      (or
        (= (string.string-length module) 0)
        (compiler-load-stdlib-import? path)
        (string.eq
          (& (compiler-load-canonical-module-id-from-path (& stdlib-path)))
          module)
        (not
          (compiler-load-path-under-root?
            (& (compiler-load-canonical-path path))
            (& (compiler-load-canonical-path package-root))))))
      stdlib-path
      (if (= (string.string-length package-owner) 0)
        path
        (compiler-load-owned-path-from-root package-owner package-root path)))))

(define (compiler-load-package-owned-path-cached!
  [cache : (&mut cache load_i64_i64_map.Map)]
  [package-owner : String]
  [package-root : (& str)]
  [stdlib-roots : (& svec.Vec)]
  [path : String]
  [path-id : i64]
  [module : (& str)]
  [force-source? : bool]) : i64
  (match (load_i64_i64_map.get cache path-id)
    [(LookupFound owned-id) owned-id]
    [(LookupMissing)
      (let
        [source-producer-path : CompilerLoadMaybePath
          (if force-source?
            (compiler-load-package-source-producer-path (& path))
            (CompilerLoadNoPath))]
        [owned : String
          (match source-producer-path
            [(CompilerLoadSomePath owned) owned]
            [(CompilerLoadNoPath)
              (compiler-load-package-owned-path
                package-owner
                package-root
                stdlib-roots
                path
                module)])]
        [owned-id : i64 (ci.intern-generated-canonical-name owned)]
        (load_i64_i64_map.insert-ref! cache path-id owned-id)
        owned-id)]))

(define (compiler-load-package-tli-path
  [profile : pkg_profile.PackageProfile]
  [manifest-dir : String]
  [package-name : String]) : String
  (compiler-load-join-root-path
    (compiler-load-join-root-path
      (compiler-load-join-root-path manifest-dir "target")
      (pkg_profile.package-profile-name profile))
    (str_cat.str-cat package-name ".tli")))

(define (compiler-load-package-owned-decl-entry-main-normalized?
  [normalized-entry-path : (& str)]
  [decl-path : (& str)]
  [decl : (& ast.AstDecl)]) : bool
  (match decl
    [(DefFn decl-meta name _ _ _ _)
      (compiler-load-package-entry-main-normalized?
        normalized-entry-path
        (compiler-load-normalize-path decl-path)
        (ci.intern-str name))]
    [(Unsafe inner-box)
      (compiler-load-package-owned-decl-entry-main-normalized?
        normalized-entry-path
        decl-path
        inner-box)]
    [_ false]))

;; Only an executable's entry `main` is unowned: lowering gives a `main` without
;; a path the symbol `main`. In a library it is a declaration like any other.
(define (compiler-load-package-owned-paths-for-decls
  [package-owner : (& str)]
  [package-root : (& str)]
  [stdlib-roots : (& svec.Vec)]
  [entry-path : (& str)]
  [emit-entry : bool]
  [decls : (& ast.AstDeclList)]
  [paths : (& ast.AstDeclPathList)]) : ast.AstDeclPathList
  (let
    [count : i64 (ast.ast-decl-list-len decls)]
    [out : ast.AstDeclPathList (ast.ast-decl-path-list-with-capacity count)]
    [normalized-entry-path : String (compiler-load-normalize-path entry-path)]
    [owned-cache : load_i64_i64_map.Map
      (load_i64_i64_map.with-capacity (+ (* count 2) 16))]
    [force-source? : bool (compiler-load-dependency-tlci-force-source?)]
    [module-id : i64 cbi.compiler-builtin-id-fix-empty]
    (for [index (iterator.range 0 count)]
      (match (ast.ast-decl-list-ref-borrowed decls index)
        [(Module next) (set! module-id next)]
        [_ unit])
      (let
        [decl-path : String
          (ast.ast-decl-path-list-get paths index (string.copy entry-path))]
        ;; A reloaded provider's paths name no owner: key them by their path.
        [owner-id : i64
          (ast.ast-decl-path-list-owner-id
            paths
            index
            cbi.compiler-builtin-id-fix-empty)]
        [root-marker? (ast.ast-decl-path-list-nameless-root-at? paths index)]
        [decl-path-id : i64
          (if (or root-marker? (= owner-id cbi.compiler-builtin-id-fix-empty))
            (compiler-load-source-path-id (& decl-path))
            owner-id)]
        [decl-provenance-id : i64
          (ast.ast-decl-path-list-provenance-id
            paths
            index
            cbi.compiler-builtin-id-fix-empty)]
        [owned-path-id : i64
          (if (and
            emit-entry
            (compiler-load-package-owned-decl-entry-main-normalized?
              (& normalized-entry-path)
              (& decl-path)
              (ast.ast-decl-list-ref-borrowed decls index)))
            cbi.compiler-builtin-id-fix-empty
            (compiler-load-package-owned-path-cached!
              (&mut owned-cache)
              (string.copy package-owner)
              package-root
              stdlib-roots
              decl-path
              (ci.intern-composite-pair-id decl-path-id module-id)
              (& (ci.intern-str module-id))
              force-source?))]
        (ast.ast-decl-path-list-push-with-owner-and-provenance-id
          (&mut out)
          (ci.intern-str owned-path-id)
          (if root-marker?
            owner-id
            owned-path-id)
          decl-provenance-id)))
    out))

(define (compiler-load-package-entry-manifest-missing [source-path : String])
  (:cold) : (Box cdiag.CompilerDiagnostic)
  (box
    (cdiag.compiler-diagnostic-package-at-start
      ManifestRead
      (string.copy (& source-path))
      (str_cat.str-cat
        "compiler-load: dependency package manifest not found for "
        source-path))))

(define (compiler-load-package-entry-for-source [source-path : String]) : ResultCompilerLoadPackageEntry
  (match (compiler-load-discover-manifest-with-state
    (& compiler-load-active-session-state)
    (& (string.copy source-path)))
    [(CompilerLoadNoPath)
      (Err (compiler-load-package-entry-manifest-missing source-path))]
    [(CompilerLoadSomePath manifest-path)
      (match (compiler-load-read-manifest (& manifest-path))
        [(Err diag) (Err diag)]
        [(Ok manifest)
          (let
            [manifest-dir : String (compiler-load-dirname manifest-path)]
            (Ok
              (CompilerLoadPackageEntry
                (compiler-load-normalize-path
                  (compiler-load-join-root-path manifest-dir manifest.entry))
                manifest-dir
                manifest.name
                manifest.version
                manifest.settings)))])]))

;; A source dependency may be nested inside the consumer's root. Use its own
;; manifest even when its disk path also falls under the consumer's directory.
(define (compiler-load-package-source-producer-path [path : (& str)]) : CompilerLoadMaybePath
  (if (and
    (not (compiler-load-stdlib-provider-path? path))
    (match (fs.try-file-kind path)
      [(OkFsFileKind kind) (fs.file-kind-regular? kind)]
      [_ false]))
    (let
      [source : String (compiler-load-canonical-path path)]
      (match (compiler-load-package-entry-for-source (string.copy (& source)))
        [(Ok entry)
          (CompilerLoadSomePath
            (compiler-load-owned-path-from-root
              entry.owner
              (& entry.manifest-dir)
              source))]
        [(Err _) (CompilerLoadNoPath)]))
    (CompilerLoadNoPath)))

(define (compiler-load-same-source-path-id? [a : i64] [b : i64]) : bool
  (or
    (= a b)
    (and
      (> a 1)
      (> b 1)
      (ci.intern-renderable-id? a)
      (ci.intern-renderable-id? b)
      (let
        [pa : String (ci.intern-str a)]
        [pb : String (ci.intern-str b)]
        (and
          (not (compiler-load-synthetic-provenance-path? (& pa)))
          (not (compiler-load-synthetic-provenance-path? (& pb)))
          (or
            (string.eq
              (compiler-load-canonical-path (& pa))
              (compiler-load-canonical-path (& pb)))
            (= (link.same-disk-file (& pa) (& pb)) 1)))))))

;; Qualified `<pkg>.<relative-path>` identity for a nameless file inside a
;; library package (`kind = lib` / `staticlib`), so distinct libraries never
;; collide on private module names (#12419). Returns "" for bin packages,
;; standalone files, stdlib files, synthetic paths, and unreadable manifests.
(define (compiler-load-lib-package-module-name
  [state : (& CompilerLoadSessionState)]
  [path : (& str)]) : String
  (when
    (or
      (compiler-load-stdlib-provider-path? path)
      (compiler-load-synthetic-provenance-path? path))
    (return ""))
  (let
    [canonical : String (compiler-load-canonical-path path)]
    (match (compiler-load-discover-manifest-with-state state (& canonical))
      [(CompilerLoadSomePath manifest-path)
        (if (fs.path-absolute? (& manifest-path))
          (match (compiler-load-read-manifest-with-state
            state
            (& manifest-path))
            [(Ok manifest)
              (match manifest.kind
                [(CompilerPkgKindLib)
                  (let
                    [pkg-dir : String
                      (compiler-load-canonical-path
                        (& (compiler-load-dirname (& manifest-path))))]
                    [rel : String
                      (compiler-load-canonical-module-id-from-path
                        (compiler-load-root-relative-path
                          (& pkg-dir)
                          (& canonical)))]
                    (if (and
                      (> (string.string-length (& manifest.name)) 0)
                      (> (string.string-length (& rel)) 0))
                      (str_cat.str-cat manifest.name "." rel)
                      ""))]
                [(CompilerPkgKindBin) ""])]
            [(Err _) ""])
          "")]
      [(CompilerLoadNoPath) ""])))

;; Identity of PATH below its package directory, or below ROOT (SPEC 4.4.1).
(define (compiler-load-source-name-id
  [state : (& state CompilerLoadSessionState)]
  [path : (& str)]
  [root : (& str)]) : i64
  (let
    [lib-name : String (compiler-load-lib-package-module-name state path)]
    (when
      (> (string.string-length (& lib-name)) 0)
      (return (compiler-load-parse-context-name-id (& lib-name)))))
  (let
    [top : String
      (match (compiler-load-source-package-dir state path)
        [(CompilerLoadSomePath dir) dir]
        [_ (compiler-load-canonical-path root)])]
    (compiler-load-parse-context-name-id
      (&
        (compiler-load-canonical-module-id-from-path
          (compiler-load-root-relative-path
            (& top)
            (& (compiler-load-canonical-path path))))))))

;; An import of an entry file without a `(module ...)` line finds it loaded and
;; names its module (#12907), whatever the import spells, except as a stdlib one.
;; SEEN holds `-2 - name` (<= -2 so `holder > 1` walks skip it) under empty key.
(define (compiler-load-import-nameless-entry!
  [state : (& CompilerLoadSessionState)]
  [seen : sym_i64_env.SymI64Env]
  [import : (&mut CompilerLoadResolvedImport)]) : sym_i64_env.SymI64Env
  (let
    [raw : i64
      (sym_i64_env.sym-i64-lookup-id-or
        (& seen)
        (compiler-load-entry-key-id cbi.compiler-builtin-id-fix-empty)
        -1)]
    [name : i64
      (if (< raw -1)
        (- -2 raw)
        -1)]
    [entry : i64
      (if (or
        (< name 0)
        (compiler-load-string-prefix-at? (& import.module-name) "stdlib." 0))
        -1
        (sym_i64_env.sym-i64-lookup-id-or
          (& seen)
          (compiler-load-entry-key-id name)
          -1))]
    [summaries : CompilerLoadSurfaceSummaryList
      (compiler-load-session-state-surface-summaries state)]
    (when
      (or
        (< entry 0)
        (not
          (compiler-load-same-source-path-id?
            entry
            (compiler-load-source-path-id (& import.resolved)))))
      (return seen))
    (set! import.resolved (ci.intern-str entry))
    (set! import.module-name (ci.intern-str name))
    (for [index (iterator.range 0 summaries.len)]
      (when
        (= (array-ref summaries.slots index).source-path-id entry)
        (set! (array-ref summaries.slots index).declaration-module-id name)))
    (sym_i64_env.sym-i64-bind-id seen name entry)))

;; Finish a nameless entry: drop its active key and move its rows into NAME if
;; an import took it, or record NAME in SEEN.
(define (compiler-load-imported-entry
  [pools : ast.AstNodePoolContext]
  [entry : i64]
  [name : i64]
  [loaded : ResultCompilerLoadWithPaths]
  [state : (& CompilerLoadSessionState)]) : ResultCompilerLoadWithPaths
  (match loaded
    [(Ok decls paths modules seen)
      (when (< name 0) (return (Ok decls paths modules seen)))
      (let
        [prefix : String
          (str_cat.str-cat
            (compiler-load-strip-tl-extension
              (fs.basename (& (ci.intern-str entry))))
            ".")]
        (for [index (iterator.range 0 decls.len)]
          (match (ast.ast-decl-list-unwrapped-ref-at (& decls) index)
            [(DefMacro _ _ _ _ body)
              (when
                (compiler-load-body-imports? pools body (& prefix))
                (set!
                  seen
                  (compiler-load-import-nameless-entry!
                    state
                    seen
                    (&mut
                      (CompilerLoadResolvedImport
                        (ci.intern-str entry)
                        (ast.AstImportKind.Module)
                        ""
                        (No)
                        (No)))))
                (break))]
            [_ unit])))
      (let
        [signed : i64
          (if (= (sym_i64_env.sym-i64-lookup-id-or (& seen) name -1) entry)
            entry
            (- 0 entry))]
        [s (&mut (compiler-load-session-data state))]
        (in-arena
          s.owner-arena-handle
          (compiler-load-pair-push! (&mut s.entry-sources) signed name)
          (compiler-load-pair-push!
            (&mut s.file-modules)
            (compiler-load-entry-key-id name)
            entry)))
      (let
        [seen : sym_i64_env.SymI64Env
          (sym_i64_env.sym-i64-bind-id
            seen
            (compiler-load-entry-key-id cbi.compiler-builtin-id-fix-empty)
            -1)]
        (if (and
          (> decls.len 0)
          (= (sym_i64_env.sym-i64-lookup-id-or (& seen) name -1) entry))
          (let
            [decls (compiler-load-decl-list-prepend-module name decls)]
            [modules (ast.ast-decl-module-list-prepend-builder-id name modules)]
            [module-id : i64 name]
            (for [index (iterator.range 0 decls.len)]
              (match (ast.ast-decl-list-ref-borrowed (& decls) index)
                [(Module id) (set! module-id id)]
                [_ unit])
              (when
                (= module-id cbi.compiler-builtin-id-fix-empty)
                (set! module-id name)
                (set!
                  (array-ref decls.slots (+ decls.offset index))
                  (ast.ast-decl-module-id name)))
              (when
                (= module-id name)
                (set! (array-ref modules.slots (+ modules.offset index)) name)))
            (Ok
              decls
              (ast.ast-decl-path-list-prepend-builder-with-owner-and-provenance-id
                (ci.intern-str entry)
                ast.ast-decl-owner-nameless-root
                entry
                paths)
              modules
              seen))
          (Ok decls paths modules (sym_i64_env.sym-i64-bind-id seen name entry))))]
    [(Err diag)
      (set! (array-ref (compiler-load-session-data state).entry-sources 0) 0)
      (set! (array-ref (compiler-load-session-data state).file-modules 0) 0)
      (Err diag)]))

(define (compiler-load-entry-key-id [name-id : i64]) : i64
  (ci.intern-composite-pair-id name-id name-id))

(define (compiler-load-var-id [pools : ast.AstNodePoolContext] [id : i64]) : i64
  (match (ast.ast-node-pool-context-expr-get-unspanned pools id)
    [(StructGet base _) (compiler-load-var-id pools base)]
    [(Var name) name]
    [_ -1]))

(define (compiler-load-body-imports?
  [pools : ast.AstNodePoolContext]
  [body : i64]
  [prefix : (& str)]) : bool
  (let
    [stack : ast.AstExprList (ast.ast-expr-list-new)]
    (ast.ast-expr-list-push (&mut stack) body)
    (while (> stack.len 0)
      (let
        [expr : ast.AstExpr
          (ast.ast-node-pool-context-expr-get
            pools
            (ast.ast-expr-list-get (& stack) (- stack.len 1) -1))]
        (set! stack.len (- stack.len 1))
        (match (& expr)
          [(Call callee args)
            (when
              (=
                (compiler-load-var-id pools callee)
                cbi.compiler-builtin-id-fix-import)
              (let
                [path-id : i64
                  (compiler-load-var-id
                    pools
                    (ast.ast-expr-list-get (& args) 0 -1))]
                (when
                  (and
                    (ci.intern-renderable-id? path-id)
                    (compiler-load-string-prefix-at?
                      (& (str_cat.str-cat (ci.intern-str path-id) "."))
                      prefix
                      0))
                  (return true))))]
          [_ unit])
        (ast.ast-expr-ref-child-ids-into! (& expr) (&mut stack))))
    false))

;; Whether a root supplied SOURCE-ID as the module at MODULE-PATH, not just a
;; root above it.
(define (compiler-load-source-settled?
  [state : (& CompilerLoadSessionState)]
  [source-id : i64]
  [module-path : (& str)]) : bool
  (let
    [suffix : String (compiler-load-stdlib-suffix module-path)]
    [claimant : i64
      (compiler-load-session-state-stdlib-claimant state module-path)]
    (or
      (compiler-load-same-source-path-id? claimant source-id)
      (=
        (compiler-load-session-state-stdlib-suffix-id
          state
          (& (ci.intern-str source-id)))
        (ci.intern (string.copy (& suffix)))))))

;; Whether the stdlib supplied SOURCE-ID as the module at MODULE-PATH: the
;; compiler, the resolver or, if no root has the module, an unchanged copy.
(define (compiler-load-source-from-stdlib?
  [state : (& CompilerLoadSessionState)]
  [source-id : i64]
  [module-path : (& str)]) : bool
  (let
    [path : String (ci.intern-str source-id)]
    (or
      (compiler-load-synthetic-provenance-path? (& path))
      (compiler-load-source-settled? state source-id module-path)
      (and
        (< (compiler-load-session-state-stdlib-claimant state module-path) 0)
        (compiler-load-stdlib-equiv? state module-path (& path))))))

(define (compiler-load-stdlib-file-ok? [sid : i64] [mod : (& str)]) : bool
  (unless (and (> sid 1) (ci.intern-renderable-id? sid)) (return false))
  (let
    [p (ci.intern-str sid)]
    [mp (compiler-load-dotted-module-path-uncached mod)]
    [suf (compiler-load-stdlib-suffix (& mp))]
    [np (compiler-load-normalize-path (& p))]
    [r (compiler-load-session-stdlib-roots-snapshot)]
    [st (& compiler-load-active-session-state)]
    (and
      (not (compiler-load-synthetic-provenance-path? (& p)))
      (compiler-load-stdlib-import? (& mp))
      (compiler-load-path-suffix? (& np) (& mp))
      (match (compiler-load-resolve-stdlib-root (& suf) (& r))
        [(RootFound f) (= (link.same-disk-file (& p) (& f)) 1)]
        [_ (compiler-load-stdlib-equiv? st (& mp) (& p))]))))

(define (compiler-load-source-label [source-id : i64] [module-id : i64])
  (:cold) : String
  (cond
    [(<= source-id 1) "a prebuilt interface"]
    [(compiler-load-string-prefix-at? (& (ci.intern-str source-id)) "<" 0)
      (str_cat.str-cat "the compiler's own " (ci.intern-str module-id))]
    [else (ci.intern-str source-id)]))

(define (compiler-load-seen-file? [seen : (& sym_i64_env.SymI64Env)] [id : i64]) : bool
  (>=
    (sym_i64_env.sym-i64-lookup-id-or seen id -1)
    (if (compiler-load-stdlib-module-id? id)
      1
      2)))

(define (compiler-load-pair-push!
  [p : (&mut (__tl_dyn-array i64))]
  [a : i64]
  [b : i64]) : unit
  (let
    [n : i64 (array-ref p 0)]
    [i : i64 (+ 1 (* 2 n))]
    (while (< (array-length p) (+ i 2))
      (__tl_array-push! p 0))
    (set! (array-ref p i) a)
    (set! (array-ref p (+ i 1)) b)
    (set! (array-ref p 0) (+ 1 n))))

(define (compiler-load-note-file!
  [state : (& CompilerLoadSessionState)]
  [k : i64]
  [v : i64]) : unit
  (let
    [s (&mut (compiler-load-session-data state))]
    (in-arena
      s.owner-arena-handle
      (compiler-load-pair-push! (&mut s.file-modules) k v))))

(define (compiler-load-file-module
  [state : (& CompilerLoadSessionState)]
  [k : i64]) : i64
  (let
    [p (& (compiler-load-session-data state).file-modules)]
    [i : i64 (array-ref p 0)]
    (while (> i 0)
      (-= i 1)
      (when
        (= (array-ref p (+ 1 (* 2 i))) k)
        (return (array-ref p (+ 2 (* 2 i))))))
    -1))

;; One module identity, one file: a second file's declarations would be lost and
;; its importers would use the first one's. Reject the file SOURCE-PATH-ID if
;; another one holds its module. Holder 1 names a prebuilt interface.
(define (compiler-load-check-module-holder
  [state : (& CompilerLoadSessionState)]
  [module-id : i64]
  [source-path-id : i64]
  [seen : sym_i64_env.SymI64Env]
  [package-externs : bool]) : ResultCompilerLoadAliasCheck
  (let
    [stdlib? : bool (compiler-load-stdlib-module-id? module-id)]
    [entry-key : i64 (compiler-load-entry-key-id module-id)]
    [entry : i64
      (sym_i64_env.sym-i64-lookup-id-or
        (& seen)
        entry-key
        (compiler-load-file-module state entry-key))]
    [holder : i64 (sym_i64_env.sym-i64-lookup-id-or (& seen) module-id -1)]
    [path : String ""]
    (when (and (< holder 2) (not stdlib?) (>= entry 2)) (set! holder entry))
    (when
      (or
        (= module-id cbi.compiler-builtin-id-fix-empty)
        (<
          holder
          (if (or package-externs stdlib?)
            0
            2))
        (= holder source-path-id))
      (return (Ok)))
    (when
      stdlib?
      (set!
        path
        (compiler-load-dotted-module-path-uncached
          (& (ci.intern-str module-id))))
      ;; A cached prelude surface records the compiler's own modules as 1.
      (when
        (= holder 1)
        (set!
          holder
          (compiler-load-source-path-id
            (& (compiler-load-embedded-stdlib-provenance-path (& path)))))))
    (if (or
      (compiler-load-same-source-path-id? holder source-path-id)
      ;; The provider registry decides between two stdlib sources.
      (and
        stdlib?
        (compiler-load-source-from-stdlib? state holder (& path))
        (compiler-load-source-from-stdlib? state source-path-id (& path))))
      (Ok)
      (Err
        (box
          (cdiag.compiler-diagnostic-load
            AmbiguousImport
            (cdiag.compiler-diagnostic-at-start
              (ci.intern-str
                (if (compiler-load-synthetic-provenance-path?
                  (& (ci.intern-str source-path-id)))
                  holder
                  source-path-id))
              (str_cat.str-cat
                "compiler-load: import gives module '"
                (ci.intern-str module-id)
                "' two sources, "
                (compiler-load-source-label holder module-id)
                " and "
                (compiler-load-source-label source-path-id module-id)
                "; rename one module, or give the file its own `(module ...)` line"
                (if stdlib?
                  ", or name the directory of an edited stdlib file with --stdlib-root"
                  "")))))))))

;; Check every module hydrated in the transitive closure of an import against
;; the holders before it: the first module another source holds.
(define (compiler-load-check-imported-closure
  [state : (& CompilerLoadSessionState)]
  [decls : (& ast.AstDeclList)]
  [paths : (& ast.AstDeclPathList)]
  [seen : sym_i64_env.SymI64Env]
  [package-externs : bool]) : ResultCompilerLoadAliasCheck
  (for [i (iterator.range 0 (ast.ast-decl-list-len decls))]
    (match (ast.ast-decl-list-ref-borrowed decls i)
      [(Module module-id)
        (try
          (compiler-load-check-module-holder
            state
            module-id
            (ast.ast-decl-path-list-provenance-id
              paths
              i
              cbi.compiler-builtin-id-fix-empty)
            seen
            package-externs))]
      [_ unit]))
  (Ok))

(define (compiler-load-package-dependency-source-options
  [state : (& CompilerLoadSessionState)]
  [settings : (& CompilerPkgSettings)]
  [fallback-roots : (& svec.Vec)]
  [fallback-cfgs : sym_i64_env.SymI64Env]) : CompilerLoadPackageSourceOptions
  (match (&
    (array-ref (compiler-load-session-data state).package-graph-inputs 0))
    [(Absent)
      (CompilerLoadPackageSourceOptions
        fallback-cfgs
        (svec.clone-vec fallback-roots))]
    [(Present target base roots disable-debug)
      (CompilerLoadPackageSourceOptions
        (compiler-pkg-dependency-cfgs
          settings
          (target_cfg.clone-compiler-target-cfg target)
          (compiler-load-session-package-profile state)
          (cfg_core.compiler-cfg-snapshot-to-env base)
          disable-debug)
        (svec.clone-vec roots))]))

(define (compiler-load-package-force-source-import
  [resolved : String]
  [resolved-id : i64]
  [seen : sym_i64_env.SymI64Env]
  [stdlib-roots : (& svec.Vec)]
  [expected-module : ast.AstMaybeModuleName]
  [cfgs : sym_i64_env.SymI64Env]
  [module-id-fallback : String]
  [source-module-fallback : (& str)]) : ResultCompilerLoadPackageDepImport
  (match (compiler-load-discover-manifest-with-state
    (& compiler-load-active-session-state)
    (& (string.copy resolved)))
    [(CompilerLoadNoPath)
      (Err (compiler-load-package-entry-manifest-missing resolved))]
    [(CompilerLoadSomePath manifest-path)
      (match (compiler-load-read-manifest (& manifest-path))
        [(Err diag) (Err diag)]
        [(Ok manifest)
          (when
            (compiler-pkg-settings-stdlib-root? (& manifest.settings))
            (return
              (Err
                (compiler-pkg-dependency-stdlib-root-diagnostic
                  (& manifest-path)
                  (& manifest)))))
          (let
            [dep-dir : String (compiler-load-dirname manifest-path)]
            [effective : CompilerLoadPackageSourceOptions
              (compiler-load-package-dependency-source-options
                (& compiler-load-active-session-state)
                (& manifest.settings)
                stdlib-roots
                cfgs)]
            (match (compiler-load-package-file-with-paths-and-roots-expect-cache-current-fallback
              resolved
              resolved-id
              seen
              (& effective.stdlib-roots)
              expected-module
              true
              (& dep-dir)
              (&
                (compiler-load-dirname
                  (&
                    (compiler-load-join-root-path
                      dep-dir
                      (string.copy (& manifest.entry))))))
              (& (compiler-pkg-deps-normal (& manifest.deps)))
              effective.cfgs
              true
              module-id-fallback
              (string.copy source-module-fallback)
              -1)
              [(Ok decls paths modules next-seen)
                (ResultCompilerLoadPackageDepImport.Ok
                  decls
                  paths
                  modules
                  next-seen
                  -1)]
              [(Err diag) (Err diag)]))])]))

(define (compiler-load-package-dependency-import!
  [resolved : String]
  [resolved-id : i64]
  [seen : sym_i64_env.SymI64Env]
  [stdlib-roots : (& svec.Vec)]
  [expected-module : ast.AstMaybeModuleName]
  [cfgs : sym_i64_env.SymI64Env]
  [module-id-fallback : String]
  [source-module-fallback : (& str)]
  [pools : ast.AstNodePoolContext]) : ResultCompilerLoadPackageDepImport
  (let
    [force-source : bool
      (compiler-load-session-state-dependency-tlci-force-source?
        (& compiler-load-active-session-state))]
    (if force-source
      (compiler-load-package-force-source-import
        resolved
        resolved-id
        seen
        stdlib-roots
        expected-module
        cfgs
        module-id-fallback
        source-module-fallback)
      (match (compiler-load-package-entry-for-source (string.copy resolved))
        [(Err diag) (Err diag)]
        [(Ok entry)
          (let
            [canonical-root : String
              (compiler-load-canonical-path (& entry.manifest-dir))]
            [owned-path : String
              (compiler-load-package-owned-path
                (string.copy entry.owner)
                (& canonical-root)
                stdlib-roots
                (compiler-load-canonical-path (& resolved))
                (& module-id-fallback))]
            (match (compiler-load-session-state-tli-hydrate-package-file!
              (& compiler-load-active-session-state)
              (& canonical-root)
              (& owned-path)
              (& module-id-fallback)
              seen
              pools)
              [(Missing)
                (let
                  [exists? : bool
                    (match (fs.try-file-kind (& resolved))
                      [(OkFsFileKind kind) (fs.file-kind-regular? kind)]
                      [_ false])]
                  (if (not exists?)
                    (Err
                      (box
                        (cdiag.compiler-diagnostic-load
                          ImportResolution
                          (cdiag.compiler-diagnostic-at-start
                            (string.copy (& resolved))
                            (str_cat.str-cat
                              "compiler-load: cannot read import "
                              resolved)))))
                    (Err
                      (box
                        (cdiag.compiler-diagnostic-package-at-start
                          CacheAdmission
                          resolved
                          (str_cat.str-cat
                            "compiler-load: missing prebuilt dependency interface (.tli) for '"
                            owned-path
                            "' in package '"
                            entry.owner
                            "'"))))))]
              [(Err diag) (Err diag)]
              [(Ok
                  imported-decls
                  imported-paths
                  imported-modules
                  import-seen
                  primary-mod-id)
                (match (compiler-load-tli-complete-source-stdlib!
                  (&mut (compiler-load-serial-test-session-state))
                  stdlib-roots
                  pools
                  imported-decls
                  imported-paths
                  imported-modules
                  import-seen)
                  [(Err diag) (Err diag)]
                  [(Ok out-decls out-paths out-modules out-seen)
                    (match (compiler-load-session-state-surface-summary-find-source
                      (& compiler-load-active-session-state)
                      resolved-id)
                      [(CompilerLoadSomeSurfaceSummary _) unit]
                      [(CompilerLoadNoSurfaceSummary)
                        (compiler-load-record-surface-summary!
                          (&
                            (compiler-load-surface-summary-from-decls
                              (& resolved)
                              resolved-id
                              (& entry.manifest-dir)
                              primary-mod-id
                              primary-mod-id
                              true
                              (not
                                (compiler-load-no-expected-module?
                                  expected-module))
                              (& out-decls))))])
                    (ResultCompilerLoadPackageDepImport.Ok
                      out-decls
                      out-paths
                      out-modules
                      out-seen
                      primary-mod-id)])]))]))))

(define (compiler-load-package-expand-include-at
  [kind : CompilerLoadIncludeKind]
  [site : (& ast.AstDeclList)]
  [site-index : i64]
  [importer-path : String]
  [include-path : String]
  [name : i64]
  [stdlib-roots : (& svec.Vec)]
  [manifest-dir : String]
  [deps : (& CompilerPkgDeps)]) : ResultCompilerLoadInclude
  (unless
    (compiler-load-pkg-import? (& include-path))
    (let
      [pools : ast.AstNodePoolContext
        (ast.ast-node-pool-context-capture-active)]
      [result
        (compiler-load-expand-include-with-pools-with-state
          (&mut compiler-load-active-session-state)
          kind
          site
          site-index
          importer-path
          include-path
          name
          stdlib-roots
          pools)]
      (unsafe
        (ast.ast-node-pool-context-install! pools))
      (return result)))
  (match (compiler-load-resolve-pkg-import
    (string.copy include-path)
    manifest-dir
    deps)
    [(Ok resolved)
      (compiler-load-include-from-resolved
        kind
        site
        site-index
        importer-path
        include-path
        resolved
        name)]
    [(ManifestError diag) (Err diag)]
    [(Err message)
      (Err
        (box
          (cdiag.compiler-diagnostic-load
            ImportResolution
            (compiler-load-include-site-diagnostic
              site
              site-index
              importer-path
              message))))]))

(define (compiler-load-package-expand-include
  [kind : CompilerLoadIncludeKind]
  [site : (& ast.AstDeclList)]
  [importer-path : String]
  [include-path : String]
  [name : i64]
  [stdlib-roots : (& svec.Vec)]
  [manifest-dir : String]
  [deps : (& CompilerPkgDeps)]) : ResultCompilerLoadInclude
  (compiler-load-package-expand-include-at
    kind
    site
    0
    importer-path
    include-path
    name
    stdlib-roots
    manifest-dir
    deps))

(define (compiler-load-package-decls-with-module-and-roots
  [decls : (& ast.AstDeclList)]
  [importer-scan-decls : (& ast.AstDeclList)]
  [importer-path : String]
  [importer-path-id : i64]
  [marker-owner-id : i64]
  [importer-module : (& str)]
  [importer-module-id : i64]
  [importer-source-module : (& str)]
  [importer-source-module-id : i64]
  [seen : sym_i64_env.SymI64Env]
  [stdlib-roots : (& svec.Vec)]
  [manifest-dir : String]
  [source-root : (& str)]
  [deps : (& CompilerPkgDeps)]
  [cfgs : sym_i64_env.SymI64Env]) : ResultCompilerLoadWithPaths
  (compiler-load-package-decls-with-module-and-roots-from
    decls
    0
    importer-scan-decls
    importer-path
    importer-path-id
    marker-owner-id
    importer-module
    importer-module-id
    importer-source-module
    importer-source-module-id
    seen
    stdlib-roots
    manifest-dir
    source-root
    deps
    cfgs))

(define (compiler-load-package-decls-with-module-and-roots-from
  [decls : (& ast.AstDeclList)]
  [index : i64]
  [importer-scan-decls : (& ast.AstDeclList)]
  [importer-path : String]
  [importer-path-id : i64]
  [marker-owner-id : i64]
  [importer-module : (& str)]
  [importer-module-id : i64]
  [importer-source-module : (& str)]
  [importer-source-module-id : i64]
  [seen : sym_i64_env.SymI64Env]
  [stdlib-roots : (& svec.Vec)]
  [manifest-dir : String]
  [source-root : (& str)]
  [deps : (& CompilerPkgDeps)]
  [cfgs : sym_i64_env.SymI64Env]) : ResultCompilerLoadWithPaths
  (let
    [count : i64 (ast.ast-decl-list-len decls)]
    (if (>= index count)
      (Ok
        (ast.ast-decl-list-new)
        (ast.ast-decl-path-list-new)
        (ast.ast-decl-module-list-new)
        seen)
      (let
        [decl (ast.ast-decl-list-ref-borrowed decls index)]
        [importer-file : String (ci.intern-str importer-path-id)]
        [importer-origin : String
          (compiler-load-importer-origin (& importer-path) importer-path-id)]
        (match decl
          [(ModuleBody target-module-id body-box)
            (let
              [target-module : String (ci.intern-str target-module-id)]
              (match (compiler-load-package-decls-with-module-and-roots-from
                body-box
                0
                importer-scan-decls
                (string.copy importer-path)
                importer-path-id
                target-module-id
                (& target-module)
                target-module-id
                (& (string.copy target-module))
                target-module-id
                seen
                stdlib-roots
                (string.copy manifest-dir)
                source-root
                deps
                cfgs)
                [(Ok body-decls body-paths body-modules body-seen)
                  (match (compiler-load-package-decls-with-module-and-roots-from
                    decls
                    (+ index 1)
                    importer-scan-decls
                    (string.copy importer-path)
                    importer-path-id
                    marker-owner-id
                    importer-module
                    importer-module-id
                    importer-source-module
                    importer-source-module-id
                    body-seen
                    stdlib-roots
                    manifest-dir
                    source-root
                    deps
                    cfgs)
                    [(Ok rest-decls rest-paths rest-modules rest-seen)
                      (Ok
                        (compiler-load-decl-list-prepend-module
                          target-module-id
                          (compiler-load-decl-list-append-onto
                            (& body-decls)
                            (compiler-load-decl-list-prepend-module
                              importer-source-module-id
                              rest-decls)))
                        (ast.ast-decl-path-list-prepend-builder-with-owner-and-provenance-id
                          (string.copy importer-path)
                          target-module-id
                          importer-path-id
                          (compiler-load-decl-path-list-append-onto
                            (& body-paths)
                            (ast.ast-decl-path-list-prepend-builder-with-owner-and-provenance-id
                              importer-path
                              marker-owner-id
                              importer-path-id
                              rest-paths)))
                        (ast.ast-decl-module-list-prepend-builder-id
                          target-module-id
                          (compiler-load-decl-module-list-append-onto
                            (& body-modules)
                            (ast.ast-decl-module-list-prepend-builder-id
                              importer-module-id
                              rest-modules)))
                        rest-seen)]
                    [(Err diag) (Err diag)])]
                [(Err diag) (Err diag)]))]
          [(Import decl-meta (Spec kind import-path expected-module alias span))
            (compiler-load-module-view-read!
              (& compiler-load-active-session-state)
              (not
                (or
                  (compiler-load-macro-import-kind? kind)
                  (compiler-load-string-prefix-at? import-path "stdlib." 0)))
              "")
            (if (compiler-load-macro-import-kind? kind)
              (match (compiler-load-package-decls-with-module-and-roots-from
                decls
                (+ index 1)
                importer-scan-decls
                (string.copy importer-path)
                importer-path-id
                marker-owner-id
                importer-module
                importer-module-id
                (& (string.copy importer-source-module))
                importer-source-module-id
                seen
                stdlib-roots
                (string.copy manifest-dir)
                source-root
                deps
                cfgs)
                [(Ok rest-decls rest-paths rest-modules rest-seen)
                  (Ok
                    (compiler-load-decl-list-prepend-from-source
                      (ast.clone-ast-decl decl)
                      decls
                      index
                      rest-decls)
                    (ast.ast-decl-path-list-prepend-builder-with-owner-id
                      (string.copy importer-path)
                      importer-path-id
                      rest-paths)
                    (ast.ast-decl-module-list-prepend-builder-id
                      importer-module-id
                      rest-modules)
                    rest-seen)]
                [(Err diag) (Err diag)])
              (match (compiler-load-resolved-import-beside-importer
                (compiler-load-resolve-import-spec-classified-with-state
                  (&mut compiler-load-active-session-state)
                  (&
                    (CompilerLoadImportResolver
                      (& importer-file)
                      stdlib-roots
                      (Package (& manifest-dir) deps)
                      (array-ref
                        (compiler-load-session-data
                          compiler-load-active-session-state).tli-catalog-ptr
                        0)))
                  (ast.clone-ast-import-kind kind)
                  (string.copy import-path)
                  expected-module
                  alias)
                (& importer-path)
                source-root
                stdlib-roots)
                [(Ok import)
                  (let
                    [seen : sym_i64_env.SymI64Env
                      (compiler-load-import-nameless-entry!
                        (& compiler-load-active-session-state)
                        seen
                        (&mut import))]
                    [resolved : String import.resolved]
                    [kind : ast.AstImportKind import.kind]
                    [import-path : String import.module-name]
                    [expected-module : ast.AstMaybeModuleName
                      import.expected-module]
                    [alias : ast.AstMaybeImportAlias import.alias]
                    [resolved-id : i64 (compiler-load-source-path-id resolved)]
                    [package-externs : bool
                      (compiler-load-package-import-externs?
                        kind
                        (& (string.copy import-path))
                        expected-module
                        deps)]
                    [source-expected-module : ast.AstMaybeModuleName
                      (compiler-load-package-source-expected-module
                        kind
                        expected-module
                        package-externs)]
                    [fallback : String
                      (compiler-load-canonical-module-id-from-import
                        kind
                        (string.copy import-path)
                        (& (string.copy resolved)))]
                    [source-fallback : String
                      (compiler-load-canonical-source-module-from-import
                        kind
                        (string.copy import-path)
                        (& (string.copy resolved))
                        expected-module
                        (& (string.copy importer-source-module)))]
                    [tli-hit : bool
                      (and
                        (not package-externs)
                        (compiler-load-string-prefix-at?
                          (& import-path)
                          "stdlib."
                          0)
                        (compiler-load-tli-has-module? (& import-path)))]
                    [preload-candidate : bool
                      (and
                        (not package-externs)
                        (not
                          (compiler-load-expected-module-same-source-seen?
                            (& compiler-load-active-session-state)
                            seen
                            expected-module
                            resolved-id
                            tli-hit))
                        (compiler-load-lazy-import-preload-candidate?
                          (& (string.copy importer-path))
                          kind
                          alias))]
                    [preload-pools : ast.AstNodePoolContext
                      (ast.ast-node-pool-context-capture-active)]
                    [provider-cfgs : sym_i64_env.SymI64Env
                      (compiler-load-provider-cfgs (& resolved) cfgs)]
                    [preload-demand : CompilerLoadLazyAliasDemand
                      (compiler-load-lazy-import-preload-demand
                        preload-candidate
                        alias
                        importer-scan-decls
                        preload-pools)]
                    [preload-summary-needed : bool
                      (and
                        preload-candidate
                        (not
                          (or preload-demand.qualified preload-demand.unknown)))]
                    [preload-resolved : String
                      (if preload-summary-needed
                        (match (compiler-load-lazy-preload-settled-path
                          (&mut compiler-load-active-session-state)
                          tli-hit
                          (& import-path)
                          (& resolved)
                          stdlib-roots)
                          [(Ok settled) settled]
                          [(ManifestError diag) (return (Err diag))]
                          [(Err _) (string.copy resolved)])
                        "")]
                    [preload-resolved-id : i64
                      (if preload-summary-needed
                        (compiler-load-source-path-id (& preload-resolved))
                        resolved-id)]
                    [_preload-summary : unit
                      (if preload-summary-needed
                        (compiler-load-lazy-import-preload-summary-with-pools
                          (& (string.copy preload-resolved))
                          preload-resolved-id
                          stdlib-roots
                          expected-module
                          (& (string.copy manifest-dir))
                          (compiler-load-provider-cfgs
                            (& preload-resolved)
                            cfgs)
                          preload-pools)
                        unit)]
                    [preload-skip : bool
                      (if preload-summary-needed
                        (compiler-load-lazy-import-skip?
                          (& (string.copy importer-path))
                          kind
                          (& (string.copy preload-resolved))
                          preload-resolved-id
                          expected-module
                          alias
                          importer-scan-decls
                          preload-pools
                          preload-demand
                          stdlib-roots)
                        false)]
                    [dep-tli-mod-id : i64 -1]
                    [partial-mark : i64
                      (compiler-load-session-state-partial-count
                        (& compiler-load-active-session-state))]
                    (match (compiler-load-session-state-partial-imported-here
                      (cond
                        [preload-skip
                          (ResultCompilerLoadWithPaths.Ok
                            (ast.ast-decl-list-new)
                            (ast.ast-decl-path-list-new)
                            (ast.ast-decl-module-list-new)
                            seen)]
                        [tli-hit
                          (compiler-load-session-state-tli-hydrate-module!
                            (&mut (compiler-load-serial-test-session-state))
                            (& import-path)
                            seen
                            stdlib-roots
                            preload-pools)]
                        [package-externs
                          (match (compiler-load-package-dependency-import!
                            (string.copy resolved)
                            resolved-id
                            seen
                            stdlib-roots
                            source-expected-module
                            cfgs
                            (string.copy fallback)
                            (& (string.copy fallback))
                            preload-pools)
                            [(Ok d p m s mod-id)
                              (set! dep-tli-mod-id mod-id)
                              (ResultCompilerLoadWithPaths.Ok d p m s)]
                            [(Err diag) (ResultCompilerLoadWithPaths.Err diag)])]
                        [else
                          (compiler-load-package-file-with-paths-and-roots-expect-cache-current-fallback
                            (string.copy resolved)
                            resolved-id
                            seen
                            stdlib-roots
                            expected-module
                            true
                            (& (string.copy manifest-dir))
                            source-root
                            deps
                            provider-cfgs
                            true
                            (string.copy fallback)
                            (string.copy source-fallback)
                            (if (string.eq
                              source-fallback
                              importer-source-module)
                              importer-source-module-id
                              -1))])
                      (& compiler-load-active-session-state)
                      partial-mark
                      (& importer-origin)
                      span)
                      [(Ok
                          imported-decls
                          imported-paths
                          imported-modules
                          import-seen)
                        (let
                          [lazy-skip : bool preload-skip]
                          [after-import-seen : sym_i64_env.SymI64Env
                            (if lazy-skip
                              seen
                              import-seen)]
                          [validated-module : ast.AstMaybeModuleName
                            (cond
                              [(>= dep-tli-mod-id 0) (Some dep-tli-mod-id)]
                              [tli-hit expected-module]
                              [else
                                (compiler-load-after-import-expected-module
                                  (& compiler-load-active-session-state)
                                  resolved-id
                                  kind
                                  expected-module
                                  alias
                                  (& imported-decls))])]
                          (when
                            package-externs
                            (match (compiler-load-check-imported-closure
                              (& compiler-load-active-session-state)
                              (& imported-decls)
                              (& imported-paths)
                              seen
                              true)
                              [(Err diag)
                                (return
                                  (Err
                                    (compiler-load-imported-here
                                      diag
                                      (& importer-origin)
                                      span)))]
                              [_ unit]))
                          (when
                            (not
                              (or
                                (compiler-load-expected-module-seen?
                                  seen
                                  validated-module)
                                (compiler-load-selected-item-present-or-pending?
                                  kind
                                  validated-module
                                  (& imported-decls))
                                ;; A failed import may have dropped it.
                                (>
                                  (compiler-load-session-state-partial-count
                                    (& compiler-load-active-session-state))
                                  0)))
                            (return
                              (Err
                                (box
                                  (cdiag.compiler-diagnostic-load
                                    SelectedItem
                                    (cdiag.compiler-diagnostic-from-ast-span
                                      importer-path
                                      (ast.clone-ast-source-span span)
                                      (compiler-load-missing-selected-item-message
                                        import-path
                                        kind)))))))
                          (match (compiler-load-package-decls-with-module-and-roots-from
                            decls
                            (+ index 1)
                            importer-scan-decls
                            (string.copy (& importer-path))
                            importer-path-id
                            marker-owner-id
                            importer-module
                            importer-module-id
                            importer-source-module
                            importer-source-module-id
                            after-import-seen
                            stdlib-roots
                            (string.copy manifest-dir)
                            source-root
                            deps
                            cfgs)
                            [(Ok rest-decls rest-paths rest-modules rest-seen)
                              (let
                                [after-import-expected : ast.AstMaybeModuleName
                                  validated-module]
                                [_ : unit
                                  (compiler-load-surface-import-declared!
                                    (& compiler-load-active-session-state)
                                    importer-path-id
                                    importer-module-id
                                    alias
                                    expected-module
                                    validated-module)]
                                (if lazy-skip
                                  (begin
                                    (compiler-load-session-state-lazy-import-record-skip!
                                      (& compiler-load-active-session-state))
                                    (compiler-load-session-state-deferred-import-record!
                                      (& compiler-load-active-session-state)
                                      true
                                      (& resolved)
                                      resolved-id
                                      (& import-path)
                                      expected-module
                                      (& "")
                                      provider-cfgs
                                      (& importer-source-module)
                                      importer-source-module-id
                                      (& manifest-dir)
                                      (& source-root)
                                      (& fallback)
                                      (& source-fallback)
                                      (if (string.eq
                                        (& source-fallback)
                                        (& importer-source-module))
                                        importer-source-module-id
                                        -1))
                                    (Ok
                                      (compiler-load-decls-after-import
                                        kind
                                        resolved
                                        after-import-expected
                                        alias
                                        (ast.clone-ast-source-span span)
                                        importer-source-module
                                        importer-source-module-id
                                        decls
                                        index
                                        (& (ast.ast-decl-list-new))
                                        rest-decls)
                                      (compiler-load-paths-after-import
                                        importer-path
                                        importer-path-id
                                        importer-path-id
                                        marker-owner-id
                                        alias
                                        (& (ast.ast-decl-list-new))
                                        rest-paths)
                                      (let
                                        [bound-8 (ast.ast-decl-list-new)]
                                        (compiler-load-modules-after-import
                                          importer-module-id
                                          alias
                                          bound-8
                                          rest-modules))
                                      rest-seen))
                                  (let
                                    [after-decls : ast.AstDeclList
                                      (compiler-load-decls-after-import
                                        kind
                                        resolved
                                        after-import-expected
                                        alias
                                        (ast.clone-ast-source-span span)
                                        importer-source-module
                                        importer-source-module-id
                                        decls
                                        index
                                        (& imported-decls)
                                        rest-decls)]
                                    [after-paths : ast.AstDeclPathList
                                      (compiler-load-paths-after-import
                                        importer-path
                                        importer-path-id
                                        importer-path-id
                                        marker-owner-id
                                        alias
                                        (& imported-decls)
                                        rest-paths)]
                                    [after-modules : ast.AstDeclModuleList
                                      (compiler-load-modules-after-import
                                        importer-module-id
                                        alias
                                        imported-decls
                                        rest-modules)]
                                    (Ok
                                      (compiler-load-decl-list-append-onto
                                        (& imported-decls)
                                        after-decls)
                                      (compiler-load-decl-path-list-append-onto
                                        (& imported-paths)
                                        after-paths)
                                      (compiler-load-decl-module-list-append-onto
                                        (& imported-modules)
                                        after-modules)
                                      rest-seen))))]
                            [(Err diag) (Err diag)]))]
                      [(Err diag)
                        (if (compiler-load-session-state-partial-report-missing-import?
                          (& compiler-load-active-session-state)
                          (or tli-hit package-externs)
                          (& importer-origin)
                          (ast.clone-ast-source-span span)
                          (& resolved))
                          (compiler-load-package-decls-with-module-and-roots-from
                            decls
                            (+ index 1)
                            importer-scan-decls
                            (string.copy importer-path)
                            importer-path-id
                            marker-owner-id
                            importer-module
                            importer-module-id
                            (& (string.copy importer-source-module))
                            importer-source-module-id
                            seen
                            stdlib-roots
                            (string.copy manifest-dir)
                            source-root
                            deps
                            cfgs)
                          (Err
                            (compiler-load-imported-here
                              diag
                              (& importer-origin)
                              span)))]))]
                [(ManifestError diag)
                  (Err
                    (compiler-load-imported-here diag (& importer-origin) span))]
                [(Err message)
                  (compiler-load-session-state-partial-report-import!
                    (& compiler-load-active-session-state)
                    (& importer-path)
                    (ast.clone-ast-source-span span)
                    ImportResolution
                    message)
                  (compiler-load-package-decls-with-module-and-roots-from
                    decls
                    (+ index 1)
                    importer-scan-decls
                    (string.copy importer-path)
                    importer-path-id
                    marker-owner-id
                    importer-module
                    importer-module-id
                    (& (string.copy importer-source-module))
                    importer-source-module-id
                    seen
                    stdlib-roots
                    (string.copy manifest-dir)
                    source-root
                    deps
                    cfgs)]))]
          [(or (IncludeStr name include-path)
               (IncludeStrComptime name include-path)
               (IncludeStrLzss name include-path)
               (IncludeBin name include-path))
            (let
              [kind : CompilerLoadIncludeKind (compiler-load-include-kind decl)]
              [expanded
                (try
                  (compiler-load-package-expand-include-at
                    kind
                    decls
                    index
                    (string.copy importer-origin)
                    (string.copy include-path)
                    name
                    stdlib-roots
                    (string.copy manifest-dir)
                    deps))]
              (compiler-load-prepend-include
                kind
                expanded
                decls
                index
                (string.copy importer-path)
                importer-path-id
                importer-path-id
                importer-module-id
                (compiler-load-package-decls-with-module-and-roots-from
                  decls
                  (+ index 1)
                  importer-scan-decls
                  (string.copy importer-path)
                  importer-path-id
                  marker-owner-id
                  importer-module
                  importer-module-id
                  (& (string.copy importer-source-module))
                  importer-source-module-id
                  seen
                  stdlib-roots
                  (string.copy manifest-dir)
                  source-root
                  deps
                  cfgs)))]
          [_
            (match (compiler-load-package-decls-with-module-and-roots-from
              decls
              (+ index 1)
              importer-scan-decls
              (string.copy importer-path)
              importer-path-id
              marker-owner-id
              importer-module
              importer-module-id
              (& (string.copy importer-source-module))
              importer-source-module-id
              seen
              stdlib-roots
              (string.copy manifest-dir)
              source-root
              deps
              cfgs)
              [(Ok rest-decls rest-paths rest-modules rest-seen)
                (Ok
                  (compiler-load-decl-list-prepend-from-source
                    (ast.clone-ast-decl decl)
                    decls
                    index
                    rest-decls)
                  (ast.ast-decl-path-list-prepend-builder-with-owner-id
                    (string.copy importer-path)
                    importer-path-id
                    rest-paths)
                  (ast.ast-decl-module-list-prepend-builder-id
                    importer-module-id
                    rest-modules)
                  rest-seen)]
              [(Err diag) (Err diag)])])))))

;; The package walker's shared parse: into the active pools, reaching the
;; session state as the walker does, borrowed only to look up and record.
(define (compiler-load-package-parse-shared
  [serve : bool]
  [cache-current : bool]
  [kind : CompilerLoadProgramSourceKind]
  [path : (& str)]
  [path-id : i64]
  [source : (& str)]
  [cfgs : sym_i64_env.SymI64Env]
  [consumer : (& CompilerLoadParsedProgramConsumer)]
  [stdlib-roots : (& svec.Vec)]) : parser.ResultAstProgramDiagnostic
  (let
    [embedded : bool
      (match (& kind)
        [(CompilerLoadProgramEmbedded) true]
        [(CompilerLoadProgramFile) false])]
    [key : CompilerLoadProgramCacheKey
      (CompilerLoadProgramCacheKey kind path-id cfgs)]
    (match (compiler-load-session-state-parsed-program-lookup
      (& compiler-load-active-session-state)
      serve
      (& key)
      (ast.ast-node-pool-context-capture-active)
      consumer
      stdlib-roots)
      [(CompilerLoadParsedProgramReuse program)
        (parser.ResultAstProgramDiagnostic.Ok program)]
      [(CompilerLoadParsedProgramParse)
        (let
          [parsed : parser.ResultAstProgramDiagnostic
            (cond
              [(and embedded cache-current)
                (compiler-load-parse-embedded-source-diagnostic-session-id
                  (string.copy path)
                  path-id
                  source
                  cfgs)]
              [embedded
                (compiler-load-parse-source-diagnostic-escaping
                  (string.copy path)
                  source
                  cfgs
                  true)]
              [cache-current
                (compiler-load-parse-file-diagnostic-session-id
                  (string.copy path)
                  path-id
                  stdlib-roots
                  cfgs)]
              [else
                (compiler-load-parse-file-diagnostic-escaping
                  (string.copy path)
                  cfgs)])]
          (compiler-load-session-state-parsed-program-note!
            (& compiler-load-active-session-state)
            serve
            key
            (ast.ast-node-pool-context-capture-active)
            (& parsed)
            consumer
            stdlib-roots)
          parsed)])))

(define (compiler-load-package-program-with-paths-and-roots-expect-fallback
  [path : (& str)]
  [program : ast.AstProgram]
  [seen : sym_i64_env.SymI64Env]
  [stdlib-roots : (& svec.Vec)]
  [expected-module : ast.AstMaybeModuleName]
  [adopt-declared-module : bool]
  [manifest-dir : (& str)]
  [source-root : (& str)]
  [deps : (& CompilerPkgDeps)]
  [cfgs : sym_i64_env.SymI64Env]
  [module-id-fallback : String]
  [parse-identity : CompilerLoadParseIdentity]
  [source-module-fallback : String]
  [source-module-fallback-id : i64]) : ResultCompilerLoadWithPaths
  (let
    [entry-depth : i64
      (array-ref
        (compiler-load-session-data compiler-load-active-session-state).surface-summary-load-depth
        0)]
    [_ : unit
      (begin
        (compiler-load-surface-summary-load-enter!)
        (when
          (= entry-depth 0)
          (compiler-load-note-file! (& compiler-load-active-session-state) -1 1)))]
    [_reflection : unit
      (compiler-load-session-state-note-program-reflection!
        (& compiler-load-active-session-state)
        path
        (ast.ast-node-pool-active-expr-segment-bases)
        (& program))]
    [source-path-id : i64 parse-identity.source-path-id]
    [entry-name : i64 -1]
    [module-fallback : CompilerLoadModuleFallback
      (compiler-load-module-fallback-from-roots-at
        (& compiler-load-active-session-state)
        path
        stdlib-roots
        module-id-fallback
        parse-identity.module-fallback-id)]
    [source-path : String (cdiag.compiler-diagnostic-shown-path path)]
    [loaded : ResultCompilerLoadWithPaths
      (match program
        [(Program decls-box)
          (let
            [decls : ast.AstDeclList (deref decls-box)]
            [source
              (compiler-load-decls-source-module-or
                (& decls)
                source-module-fallback
                source-module-fallback-id
                (& module-fallback))]
            [explicit-module : bool (tuple-ref source 2)]
            [source-module-id : i64 (tuple-ref source 1)]
            [source-module : String (tuple-ref source 0)]
            [source-empty? : bool
              (= source-module-id cbi.compiler-builtin-id-fix-empty)]
            [lib-module : String
              (if (and
                (not explicit-module)
                (not module-fallback.stdlib-source?)
                (not (compiler-load-stdlib-module-id? source-module-id))
                (not
                  (compiler-load-stdlib-module-id? module-fallback.module-id)))
                (compiler-load-lib-package-module-name
                  (& compiler-load-active-session-state)
                  (& source-path))
                "")]
            [lib-module-id : i64
              (if (> (string.string-length (& lib-module)) 0)
                (compiler-load-parse-context-name-id (& lib-module))
                -1)]
            [source-module-id : i64
              (if (and (>= lib-module-id 0) (not source-empty?))
                lib-module-id
                source-module-id)]
            [source-module : String
              (if (and (>= lib-module-id 0) (not source-empty?))
                (string.copy (& lib-module))
                source-module)]
            [module-fallback : CompilerLoadModuleFallback
              (if (>= lib-module-id 0)
                (CompilerLoadModuleFallback lib-module lib-module-id false)
                module-fallback)]
            [marker-owner-id : i64
              (compiler-load-file-marker-owner-id
                explicit-module
                (& module-fallback)
                source-path-id)]
            [identity
              (compiler-load-decls-module-id-with-fallback
                (string.copy source-path)
                (& decls)
                module-fallback.module
                module-fallback.module-id)]
            [load-decls : ast.AstDeclList
              (compiler-load-contextual-moduleless-decls
                decls
                (& source-module)
                source-module-id)]
            (match identity
              [(Ok module-id module-name-id)
                (when
                  (and
                    (= entry-depth 0)
                    (compiler-load-no-expected-module? expected-module))
                  (when
                    (and
                      (= source-module-id cbi.compiler-builtin-id-fix-empty)
                      (not (compiler-load-stdlib-module-id? module-name-id)))
                    (set!
                      entry-name
                      (compiler-load-source-name-id
                        (& compiler-load-active-session-state)
                        (& source-path)
                        manifest-dir))
                    (set! module-name-id entry-name)
                    (set! module-id (ci.intern-str entry-name)))
                  (when
                    (or (>= entry-name 0) (>= seen.head 0))
                    (set!
                      seen
                      (sym_i64_env.sym-i64-bind-id
                        seen
                        (compiler-load-entry-key-id module-name-id)
                        source-path-id))))
                (match (match (compiler-load-check-expected-module
                  (& (string.copy source-path))
                  (if adopt-declared-module
                    No
                    expected-module)
                  (string.copy module-id)
                  module-name-id)
                  [(Ok _ _)
                    (compiler-load-check-module-holder
                      (& compiler-load-active-session-state)
                      module-name-id
                      source-path-id
                      seen
                      false)]
                  [(Err diag) (ResultCompilerLoadAliasCheck.Err diag)])
                  [(Ok)
                    (let
                      [seen? : bool
                        (compiler-load-seen-file? (& seen) module-name-id)]
                      [view : i64
                        (compiler-load-module-view-open!
                          path
                          source-path-id
                          module-name-id
                          cfgs
                          stdlib-roots
                          manifest-dir)]
                      [skip : ResultCompilerLoadWithPaths
                        (compiler-load-seen-module-with-paths
                          (& (string.copy source-path))
                          source-path-id
                          (& (string.copy module-id))
                          module-name-id
                          (& load-decls)
                          seen)]
                      (compiler-load-module-view-close!
                        view
                        (if (and seen? (< view 0))
                          (Ok
                            (ast.ast-decl-list-new)
                            (ast.ast-decl-path-list-new)
                            (ast.ast-decl-module-list-new)
                            seen)
                          (match (compiler-load-check-dotted-import-aliases
                            (string.copy source-path)
                            (& load-decls))
                            [(Ok)
                              (compiler-load-session-state-surface-summary-remove-source!
                                (& compiler-load-active-session-state)
                                source-path-id)
                              (compiler-load-record-surface-summary!
                                (&
                                  (compiler-load-surface-summary-from-decls
                                    (& (string.copy source-path))
                                    source-path-id
                                    (& (string.copy manifest-dir))
                                    module-name-id
                                    source-module-id
                                    explicit-module
                                    (not
                                      (compiler-load-no-expected-module?
                                        expected-module))
                                    (& load-decls))))
                              (compiler-load-own-first-marker
                                marker-owner-id
                                (& source-module)
                                (compiler-load-package-decls-with-module-and-roots
                                  (& load-decls)
                                  (&
                                    (compiler-load-importer-scan-decls
                                      (& load-decls)))
                                  (string.copy source-path)
                                  source-path-id
                                  marker-owner-id
                                  (& (string.copy module-id))
                                  module-name-id
                                  (& (string.copy source-module))
                                  source-module-id
                                  (sym_i64_env.sym-i64-bind-id
                                    seen
                                    (if (>= entry-name 0)
                                      (compiler-load-entry-key-id
                                        cbi.compiler-builtin-id-fix-empty)
                                      module-name-id)
                                    (if (>= entry-name 0)
                                      (- -2 entry-name)
                                      source-path-id))
                                  stdlib-roots
                                  (string.copy manifest-dir)
                                  source-root
                                  deps
                                  cfgs))]
                            [(Err diag) (Err diag)]))
                        skip
                        seen?))]
                  [(Err diag) (Err diag)])]
              [(Err diag) (Err diag)]))])]
    [final-loaded : ResultCompilerLoadWithPaths
      (compiler-load-imported-entry
        (ast.ast-node-pool-context-capture-active)
        source-path-id
        entry-name
        (if (= entry-depth 0)
          (compiler-load-drain-deferred-imports
            (&mut (compiler-load-serial-test-session-state))
            loaded
            stdlib-roots
            deps
            (ast.ast-node-pool-context-capture-active))
          loaded)
        (& compiler-load-active-session-state))]
    (compiler-load-surface-summary-load-exit!)
    (if (= entry-depth 0)
      (match (compiler-load-session-state-partial-load-exit
        (& compiler-load-active-session-state)
        final-loaded)
        [(Ok decls paths modules loaded-seen)
          (let
            [_
              (try
                (compiler-load-check-unqualified-import-collisions
                  source-path
                  (& decls)
                  paths))]
            (Ok decls paths modules loaded-seen))]
        [(Err diag) (Err diag)])
      final-loaded)))

(define (compiler-load-package-program-with-paths-and-roots-expect
  [path : (& path str)]
  [program : ast.AstProgram]
  [seen : sym_i64_env.SymI64Env]
  [stdlib-roots : (& svec.Vec)]
  [expected-module : ast.AstMaybeModuleName]
  [manifest-dir : (& str)]
  [deps : (& CompilerPkgDeps)]
  [cfgs : sym_i64_env.SymI64Env]
  [parse-identity : CompilerLoadParseIdentity]) : ResultCompilerLoadWithPaths
  (compiler-load-package-program-with-paths-and-roots-expect-fallback
    (& (string.copy path))
    program
    seen
    stdlib-roots
    expected-module
    false
    manifest-dir
    (& (compiler-load-dirname path))
    deps
    cfgs
    (compiler-load-canonical-module-id-from-path path)
    parse-identity
    ""
    cbi.compiler-builtin-id-fix-empty))

(define (compiler-load-package-file-with-paths-and-roots-expect-cache-current-fallback
  [path : String]
  [source-path-id : i64]
  [seen : sym_i64_env.SymI64Env]
  [stdlib-roots : (& svec.Vec)]
  [expected-module : ast.AstMaybeModuleName]
  [adopt-declared-module : bool]
  [manifest-dir : (& str)]
  [source-root : (& str)]
  [deps : (& CompilerPkgDeps)]
  [cfgs : sym_i64_env.SymI64Env]
  [cache-current : bool]
  [module-id-fallback : String]
  [source-module-fallback : String]
  [source-module-fallback-id-hint : i64]) : ResultCompilerLoadWithPaths
  (let
    [parse-cfgs : sym_i64_env.SymI64Env cfgs]
    [parse-identity : CompilerLoadParseIdentity
      (CompilerLoadParseIdentity
        source-path-id
        (compiler-load-module-fallback-id-for-parse
          (& (string.copy module-id-fallback))
          expected-module)
        cbi.compiler-builtin-id-fix-empty)]
    [module-id-fallback-id : i64 parse-identity.module-fallback-id]
    [source-module-fallback-id : i64
      (cond
        [(>= source-module-fallback-id-hint 0) source-module-fallback-id-hint]
        [(= (string.string-length source-module-fallback) 0)
          cbi.compiler-builtin-id-fix-empty]
        [(string.eq source-module-fallback module-id-fallback)
          module-id-fallback-id]
        [else (compiler-load-parse-context-name-id source-module-fallback)])]
    [serve : bool
      (compiler-load-session-state-parsed-programs-serve?
        (& compiler-load-active-session-state)
        cache-current)]
    [consumer : CompilerLoadParsedProgramConsumer
      (CompilerLoadParsedProgramConsumer
        true
        (string.copy path)
        seen
        (string.copy module-id-fallback)
        parse-identity.module-fallback-id)]
    [disk? : bool (compiler-load-module-source-on-disk? (& path))]
    [bundled : String
      (if disk?
        ""
        (try
          (compiler-load-bundled-text
            (&mut compiler-load-active-session-state)
            (& path))))]
    [program
      (try
        (match (compiler-load-package-parse-shared
          serve
          cache-current
          (if disk?
            CompilerLoadProgramFile
            CompilerLoadProgramEmbedded)
          (& path)
          source-path-id
          (& bundled)
          parse-cfgs
          (& consumer)
          stdlib-roots)
          [(Ok program) (parser.ResultAstProgramDiagnostic.Ok program)]
          [(Err failure)
            (match (if disk?
              (compiler-load-session-try-read-source-text (& path))
              (io.ResultIoString.OkIoString bundled))
              [(OkIoString source)
                ;; Publish the recovered nodes as the escaping parse does.
                (let
                  [pools : ast.AstNodePoolContext
                    (ast.ast-node-pool-context-capture-active)]
                  [recovered : parser.ResultAstProgramDiagnostic
                    (compiler-load-session-state-recover-source-program
                      (& compiler-load-active-session-state)
                      (& path)
                      (& source)
                      failure
                      parse-cfgs
                      pools
                      (not disk?))]
                  (unsafe
                    (ast.ast-node-pool-context-install! pools))
                  recovered)]
              [(ErrIoString _) (parser.ResultAstProgramDiagnostic.Err failure)])]))]
    (compiler-load-package-program-with-paths-and-roots-expect-fallback
      (& path)
      program
      seen
      stdlib-roots
      expected-module
      adopt-declared-module
      (& (string.copy manifest-dir))
      source-root
      deps
      parse-cfgs
      (string.copy module-id-fallback)
      parse-identity
      (string.copy source-module-fallback)
      source-module-fallback-id)))

(define (compiler-load-package-file-with-paths-and-roots-expect-cache-current
  [path : (& str)]
  [seen : sym_i64_env.SymI64Env]
  [stdlib-roots : (& svec.Vec)]
  [expected-module : ast.AstMaybeModuleName]
  [manifest-dir : (& str)]
  [deps : (& CompilerPkgDeps)]
  [cfgs : sym_i64_env.SymI64Env]
  [cache-current : bool]) : ResultCompilerLoadWithPaths
  (compiler-load-package-file-with-paths-and-roots-expect-cache-current-fallback
    (string.copy path)
    (compiler-load-source-path-id path)
    seen
    stdlib-roots
    expected-module
    false
    manifest-dir
    (& (compiler-load-dirname path))
    deps
    cfgs
    cache-current
    (compiler-load-canonical-module-id-from-path path)
    ""
    cbi.compiler-builtin-id-fix-empty))

(define (compiler-load-package-file-with-paths-and-roots-expect
  [path : (& str)]
  [seen : sym_i64_env.SymI64Env]
  [stdlib-roots : (& svec.Vec)]
  [expected-module : ast.AstMaybeModuleName]
  [manifest-dir : (& str)]
  [deps : (& CompilerPkgDeps)]
  [cfgs : sym_i64_env.SymI64Env]) : ResultCompilerLoadWithPaths
  (compiler-load-package-file-with-paths-and-roots-expect-cache-current
    path
    seen
    stdlib-roots
    expected-module
    manifest-dir
    deps
    cfgs
    true))

(define (compiler-load-package-file-with-paths-and-roots-cfg
  [path : (& str)]
  [seen : sym_i64_env.SymI64Env]
  [stdlib-roots : (& svec.Vec)]
  [manifest-dir : (& str)]
  [deps : (& CompilerPkgDeps)]
  [cfgs : sym_i64_env.SymI64Env]) : ResultCompilerLoadWithPaths
  (compiler-load-package-file-with-paths-and-roots-expect
    path
    seen
    stdlib-roots
    No
    manifest-dir
    deps
    cfgs))

(define (compiler-load-package-entry-file-with-paths-and-roots-cfg
  [path : (& str)]
  [seen : sym_i64_env.SymI64Env]
  [stdlib-roots : (& svec.Vec)]
  [manifest-dir : (& str)]
  [deps : (& CompilerPkgDeps)]
  [cfgs : sym_i64_env.SymI64Env]) : ResultCompilerLoadWithPaths
  (compiler-load-package-file-with-paths-and-roots-expect-cache-current
    path
    seen
    stdlib-roots
    No
    manifest-dir
    deps
    cfgs
    false))

(define (compiler-load-package-source-with-roots-cfg
  [path : (& str)]
  [source : (& str)]
  [parse-identity : CompilerLoadParseIdentity]
  [seen : sym_i64_env.SymI64Env]
  [stdlib-roots : (& svec.Vec)]
  [manifest-dir : (& str)]
  [deps : (& CompilerPkgDeps)]
  [cfgs : sym_i64_env.SymI64Env]
  [stdlib-text? : bool]) : ResultCompilerLoadWithPaths
  (let
    [program
      (try
        (compiler-load-parse-source-diagnostic-escaping
          (string.copy path)
          source
          cfgs
          stdlib-text?))]
    (compiler-load-package-program-with-paths-and-roots-expect
      path
      program
      seen
      stdlib-roots
      No
      manifest-dir
      deps
      cfgs
      parse-identity)))

(define (compiler-load-package-stdlib-prelude-file-with-roots-cfg
  [path : (& str)]
  [seen : sym_i64_env.SymI64Env]
  [stdlib-roots : (& svec.Vec)]
  [manifest-dir : (& str)]
  [deps : (& CompilerPkgDeps)]
  [cfgs : sym_i64_env.SymI64Env]) : ResultCompilerLoadWithPaths
  (try
    (compiler-load-session-state-admit-stdlib-roots!
      (& (compiler-load-serial-test-session-state))
      stdlib-roots))
  ;; A prebuilt stdlib module hydrates the same way for packages and single
  ;; files; loading its source as well would declare it twice.
  (when
    (and
      (compiler-load-tli-active?)
      (compiler-load-tli-has-module?
        (& (compiler-load-canonical-module-id-from-path path))))
    (return
      (compiler-load-stdlib-prelude-file-with-roots-cfg
        path
        seen
        stdlib-roots
        cfgs)))
  (let
    [source
      (try
        (compiler-load-prelude-text
          (&mut compiler-load-active-session-state)
          path
          stdlib-roots))]
    (compiler-load-note-prelude-load-result
      path
      (compiler-load-package-source-with-roots-cfg
        (& source.path)
        (& source.text)
        source.identity
        seen
        stdlib-roots
        manifest-dir
        deps
        cfgs
        true))))

(define (compiler-load-package-core-macro-prelude-with-roots-cfg
  [seen : sym_i64_env.SymI64Env]
  [stdlib-roots : (& svec.Vec)]
  [manifest-dir : (& str)]
  [deps : (& CompilerPkgDeps)]
  [cfgs : sym_i64_env.SymI64Env]) : ResultCompilerLoadWithPaths
  (compiler-load-append-root-module-marker
    (compiler-load-package-stdlib-prelude-file-with-roots-cfg
      (& (string.copy (& compiler-load-core-macro-prelude-path)))
      seen
      stdlib-roots
      manifest-dir
      deps
      cfgs)))

;; Open a fresh view registry for the package load at MANIFEST-DIR, ROOTS, CFGS.
(define (compiler-load-module-views-begin!
  [manifest-dir : (& str)]
  [roots : (& svec.Vec)]
  [cfgs : (& sym_i64_env.SymI64Env)]) : unit
  (in-arena
    (compiler-load-session-data compiler-load-active-session-state).owner-arena-handle
    (let
      [dir : String (compiler-load-canonical-path manifest-dir)]
      [tested : (__tl_dyn-array String) (__tl_make-array String 1)]
      (set!
        (array-ref tested 0)
        (compiler-load-join-root-path (& dir) "stdlib"))
      (for [index (iterator.range 0 (svec.len roots))]
        (let
          [root : String
            (compiler-load-canonical-path (& (svec.get roots index "")))]
          (when
            (source_overlay.compiler-source-path-under? (& dir) (& root))
            (__tl_array-push! tested root))))
      (compiler-load-module-views-set!
        (& compiler-load-active-session-state)
        (compiler-load-module-views-new
          (compiler-load-module-views (& compiler-load-active-session-state)).parses
          (compiler-load-cfg-key-copy cfgs)
          tested)))))

(define (compiler-load-package-entry-with-runtime-cfg
  [input-path : (& str)]
  [source : CompilerLoadMaybeString]
  [stdlib-roots : (& svec.Vec)]
  [manifest-dir : (& str)]
  [deps : (& CompilerPkgDeps)]
  [emit-entry : bool]
  [cfgs : sym_i64_env.SymI64Env]
  [root : sym_i64_env.SymI64Env]) : ResultCompilerLoadWithPaths
  ;; Its stdlib providers read the graph ROOT's cfgs (#11970).
  (compiler-load-module-views-begin! manifest-dir stdlib-roots (& root))
  (let
    [runtime-cfgs : sym_i64_env.SymI64Env
      (compiler-load-provider-cfgs (& compiler-load-runtime-prelude-path) cfgs)]
    [prelude-cfgs : sym_i64_env.SymI64Env
      (compiler-load-provider-cfgs
        (& compiler-load-core-macro-prelude-path)
        cfgs)]
    (compiler-load-check-provider-conflicts
      input-path
      (if emit-entry
        (match (compiler-load-package-stdlib-prelude-file-with-roots-cfg
          (& (string.copy (& compiler-load-runtime-prelude-path)))
          (sym_i64_env.sym-i64-empty)
          stdlib-roots
          (& (string.copy manifest-dir))
          deps
          runtime-cfgs)
          [(Ok runtime-decls runtime-paths runtime-modules runtime-seen)
            (match (compiler-load-package-core-macro-prelude-with-roots-cfg
              runtime-seen
              stdlib-roots
              (& (string.copy manifest-dir))
              deps
              prelude-cfgs)
              [(Ok macro-decls macro-paths macro-modules prelude-seen)
                (match (match source
                  [(CompilerLoadNoString)
                    (compiler-load-package-entry-file-with-paths-and-roots-cfg
                      input-path
                      prelude-seen
                      stdlib-roots
                      manifest-dir
                      deps
                      cfgs)]
                  [(CompilerLoadSomeString text)
                    (compiler-load-package-source-with-roots-cfg
                      input-path
                      (& text)
                      (compiler-load-parse-identity
                        input-path
                        (&
                          (compiler-load-canonical-module-id-from-path
                            input-path))
                        No)
                      prelude-seen
                      stdlib-roots
                      manifest-dir
                      deps
                      cfgs
                      false)])
                  [(Ok entry-decls entry-paths entry-modules seen)
                    (Ok
                      (compiler-load-decl-list-append
                        (&
                          (compiler-load-decl-list-append
                            (& runtime-decls)
                            (& macro-decls)))
                        (& entry-decls))
                      (compiler-load-decl-path-list-append
                        (&
                          (compiler-load-decl-path-list-append
                            (& runtime-paths)
                            (& macro-paths)))
                        (& entry-paths))
                      (compiler-load-decl-module-list-append
                        (&
                          (compiler-load-decl-module-list-append
                            (& runtime-modules)
                            (& macro-modules)))
                        (& entry-modules))
                      seen)]
                  [(Err diag) (Err diag)])]
              [(Err diag) (Err diag)])]
          [(Err diag) (Err diag)])
        (match (compiler-load-package-core-macro-prelude-with-roots-cfg
          (sym_i64_env.sym-i64-empty)
          stdlib-roots
          (& (string.copy manifest-dir))
          deps
          prelude-cfgs)
          [(Ok prelude-decls prelude-paths prelude-modules prelude-seen)
            (match (compiler-load-package-entry-file-with-paths-and-roots-cfg
              input-path
              prelude-seen
              stdlib-roots
              manifest-dir
              deps
              cfgs)
              [(Ok entry-decls entry-paths entry-modules seen)
                (Ok
                  (compiler-load-decl-list-append
                    (& prelude-decls)
                    (& entry-decls))
                  (compiler-load-decl-path-list-append
                    (& prelude-paths)
                    (& entry-paths))
                  (compiler-load-decl-module-list-append
                    (& prelude-modules)
                    (& entry-modules))
                  seen)]
              [(Err diag) (Err diag)])]
          [(Err diag) (Err diag)])))))

(define (compiler-load-package-file-with-runtime-cfg
  [input-path : (& str)]
  [stdlib-roots : (& svec.Vec)]
  [manifest-dir : (& str)]
  [deps : (& CompilerPkgDeps)]
  [emit-entry : bool]
  [cfgs : sym_i64_env.SymI64Env]) : ResultCompilerLoadWithPaths
  (compiler-load-package-entry-with-runtime-cfg
    input-path
    CompilerLoadNoString
    stdlib-roots
    manifest-dir
    deps
    emit-entry
    cfgs
    cfgs))

(define (compiler-load-test-mkdir-direct [path : (& str)]) : bool
  (match (fs.try-mkdir-if-missing path)
    [(OkIoUnit) true]
    [(ErrIoUnit _) false]))

(define (compiler-load-test-mkdir [path : (& str)]) : bool
  (if (compiler-load-string-prefix-at? path "target/" 0)
    (and
      (compiler-load-test-mkdir-direct "target")
      (compiler-load-test-mkdir-direct path))
    (compiler-load-test-mkdir-direct path)))

;: --- typelisp.pkg manifest parser --------------------------------------------
;: Parse a `typelisp.pkg` manifest, an S-expression of the form
;:   (package (name "...") (version "...") (kind "bin") (entry "...")
;:            (dependencies (alias "path") ...))
;: into a structured value. Reuses the selfhost reader (`lex` + `result`)
;: instead of a
;: bespoke manifest tokenizer.
;: A parsed dependency: an import alias, its package-root path, and its
;: activation by dependency context and target.
(defstruct CompilerPkgDep
  (alias String)
  (path String)
  (subdir String)
  (remote bool)
  (activation package_dep_core.PackageDepActivation))

(clone_gen.gen-clone CompilerPkgDep)

;: Alias->path dependency list from a parsed manifest, in manifest order.
(defstruct CompilerPkgDepList
  (slots (__tl_dyn-array CompilerPkgDep))
  (len i64))

;: Package dependencies preserve manifest order for deterministic builds while
;: indexing aliases for duplicate detection and `pkg:<alias>/...` resolution.
(defstruct CompilerPkgDeps
  (ordered CompilerPkgDepList))

;: Package artifact kind: binary executable or static library.
(defenum CompilerPkgKind
  (CompilerPkgKindBin)
  (CompilerPkgKindLib))

(clone_gen.gen-clone CompilerPkgKind)

;: A parsed `typelisp.pkg` manifest.
;: One link scope's native inputs: ordered libraries, search paths, and raw
;: linker arguments. Order within each list is preserved from the manifest.
(defstruct CompilerPkgLinkSet
  (libraries fs.FsStringVector)
  (search-paths fs.FsStringVector)
  (args fs.FsStringVector))

;: Windows application manifest policy declared in `(link (windows-manifest ...))`.
;: `Unset` means the key was omitted (which behaves identically to `Default`).
(defenum CompilerPkgWindowsManifestMode
  (Unset)
  (None)
  (Default)
  (File)
  (Structured))

(clone_gen.gen-clone CompilerPkgWindowsManifestMode)

(defenum CompilerPkgWindowsExecutionLevel
  (AsInvoker)
  (HighestAvailable)
  (RequireAdministrator))

(clone_gen.gen-clone CompilerPkgWindowsExecutionLevel)

(defstruct CompilerPkgWindowsManifest
  (mode CompilerPkgWindowsManifestMode)
  (path String)
  (execution-level CompilerPkgWindowsExecutionLevel)
  (active-code-page-utf8 bool))

(define (clone-compiler-pkg-windows-manifest
  [manifest : (& CompilerPkgWindowsManifest)]) : CompilerPkgWindowsManifest
  (CompilerPkgWindowsManifest
    (clone-compiler-pkg-windows-manifest-mode (& manifest.mode))
    (string.copy (& manifest.path))
    (clone-compiler-pkg-windows-execution-level (& manifest.execution-level))
    manifest.active-code-page-utf8))

(defenum ResultCompilerPkgWindowsManifest
  (:must-use)
  (Ok CompilerPkgWindowsManifest)
  (Err String))

;: Parsed `(link ...)` manifest section. `all` applies to every target; `linux`
;: and `windows` add per-target inputs. Empty lists mean the field was omitted.
;: `windows-resources` and `windows-manifest` are Windows-only.
(defstruct CompilerPkgLink
  (all CompilerPkgLinkSet)
  (linux CompilerPkgLinkSet)
  (windows CompilerPkgLinkSet)
  (windows-resources fs.FsStringVector)
  (windows-manifest CompilerPkgWindowsManifest))

(defenum ResultCompilerPkgLink
  (:must-use)
  (Ok CompilerPkgLink)
  (Err String))

;: Internal: a parsed list of `link` field string values, or a diagnostic.
(defenum ResultPkgStrVec
  (:must-use)
  (Ok fs.FsStringVector)
  (Err String))

(defstruct CompilerPkgOverrides
  (lint lint_decls.Vec)
  (cfgs svec.Vec)
  (stdlib-roots svec.Vec)
  (opt-level i64)
  (debug bool)
  (has-debug bool)
  (backend-mode cli_option.CliBackendMode)
  (has-backend-mode bool))

(defstruct CompilerPkgSettings
  (target target_cfg.CompilerTargetCfg)
  (has-target bool)
  (project CompilerPkgOverrides)
  (dev CompilerPkgOverrides)
  (release CompilerPkgOverrides)
  (linux CompilerPkgOverrides)
  (windows CompilerPkgOverrides))

(defstruct ResolvedCompilerValues
  (target target_cfg.CompilerTargetCfg)
  (backend-mode cli_option.CliBackendMode)
  (opt-level i64)
  (stdlib-roots svec.Vec)
  (cfgs svec.Vec)
  (debug bool)
  (profile pkg_profile.PackageProfile))

(defenum ResolvedCompilerOrigin
  (Builtin)
  (OptimizationDefault)
  (ManifestProject)
  (ManifestProfile)
  (ManifestTarget)
  (GraphTarget)
  (Environment)
  (Invocation))

(clone_gen.gen-clone ResolvedCompilerOrigin)

(import (vector.vector ResolvedCompilerOrigin core) as config_origins)

(defstruct ResolvedCompilerOrigins
  (manifest-directory String)
  (target ResolvedCompilerOrigin)
  (backend-mode ResolvedCompilerOrigin)
  (opt-level ResolvedCompilerOrigin)
  (stdlib-roots config_origins.Vec)
  (cfgs config_origins.Vec)
  (debug ResolvedCompilerOrigin)
  (profile ResolvedCompilerOrigin))

(defstruct ResolvedCompilerConfig
  (values ResolvedCompilerValues)
  (stdlib-bindings svec.Vec)
  (origins ResolvedCompilerOrigins))

(define (compiler-resolved-target-cfg-conflict
  [values : (& ResolvedCompilerValues)]) : target_cfg.CompilerTargetCfgConflict
  (target_cfg.compiler-target-cfg-conflict
    (target_cfg.clone-compiler-target-cfg (& values.target))
    (& values.cfgs)))

(define (compiler-package-target-cfg-diagnostic
  [path : (& str)]
  [alias : String]
  [target : target_cfg.CompilerTargetCfg]
  [required-target : target_cfg.CompilerTargetCfg])
  (:cold) : cdiag.CompilerDiagnostic
  (cdiag.compiler-diagnostic-package-at-start
    ManifestValidation
    (string.copy path)
    (target_cfg.compiler-target-cfg-conflict-message
      alias
      target
      required-target)))

(define (resolved-compiler-origin-reason [origin : (& ResolvedCompilerOrigin)]) : String
  (match origin
    [(Builtin) "compiler default"]
    [(OptimizationDefault)
      "backend inferred from the effective optimization level"]
    [(ManifestProject) "package-wide manifest setting"]
    [(ManifestProfile) "selected manifest profile"]
    [(ManifestTarget) "selected manifest target section"]
    [(GraphTarget) "root package selected the dependency graph target"]
    [(Environment) "TYPELISP_STDLIB_ROOT fallback"]
    [(Invocation) "explicit invocation option"]))

(defenum ResultResolvedCompilerOrigin
  (:must-use)
  (Ok ResolvedCompilerOrigin)
  (Err String))

(define (resolved-compiler-origin-from-reason [reason : (& str)]) : ResultResolvedCompilerOrigin
  (let
    [tags : (Array ResolvedCompilerOrigin 8)
      (array
        Builtin
        OptimizationDefault
        ManifestProject
        ManifestProfile
        ManifestTarget
        GraphTarget
        Environment
        Invocation)]
    (for [i (iterator.range 0 (array-length tags))]
      (let
        [tag : ResolvedCompilerOrigin (array-ref tags i)]
        (when
          (string.eq reason (resolved-compiler-origin-reason tag))
          (return (Ok tag)))))
    (Err "build: invalid compiler origin in worker configuration")))

;; Effective cfgs are a set. Stdlib roots are searched in order.
(define (resolved-compiler-values-equal?
  [left : (& ResolvedCompilerValues)]
  [right : (& ResolvedCompilerValues)]) : bool
  (and
    (string.eq
      (cli_option.cli-option-target-name
        (target_cfg.clone-compiler-target-cfg (& left.target)))
      (cli_option.cli-option-target-name
        (target_cfg.clone-compiler-target-cfg (& right.target))))
    (string.eq
      (cli_option.cli-option-backend-mode-name
        (cli_option.clone-cli-backend-mode (& left.backend-mode)))
      (cli_option.cli-option-backend-mode-name
        (cli_option.clone-cli-backend-mode (& right.backend-mode))))
    (= left.opt-level right.opt-level)
    (svec.eq-vec (& left.stdlib-roots) (& right.stdlib-roots))
    (= (svec.len (& left.cfgs)) (svec.len (& right.cfgs)))
    (all? [index (iterator.range 0 (svec.len (& left.cfgs)))]
      (svec.contains? (& right.cfgs) (& (svec.get (& left.cfgs) index ""))))
    (= left.debug right.debug)
    (=
      (pkg_profile.package-profile-release? (& left.profile))
      (pkg_profile.package-profile-release? (& right.profile)))))

(defenum ResultCompilerPkgField
  (:must-use)
  (Ok)
  (Err (Box cdiag.CompilerDiagnostic)))

(defenum ResultCompilerPkgOverrides
  (:must-use)
  (Ok CompilerPkgOverrides)
  (Err (Box cdiag.CompilerDiagnostic)))

(defenum ResultCompilerPkgTarget
  (:must-use)
  (Ok target_cfg.CompilerTargetCfg)
  (Err (Box cdiag.CompilerDiagnostic)))

(defenum ResultCompilerPkgStringList
  (:must-use)
  (Ok svec.Vec)
  (Err (Box cdiag.CompilerDiagnostic)))

(define (compiler-pkg-unread-lock) : package_edit.ResultPackageLockSnapshot
  (Err "package lock input was not admitted"))

(defstruct CompilerPkgManifest
  (name String)
  (version String)
  (kind CompilerPkgKind)
  (entry String)
  (deps CompilerPkgDeps)
  (link CompilerPkgLink)
  (settings CompilerPkgSettings)
  (source-digest String)
  (source-text String)
  (entry-boundary String)
  (lock-input package_edit.ResultPackageLockSnapshot))

(defenum CompilerCapturedManifest
  (Admitted CompilerPkgManifest)
  (Rejected String (Box cdiag.CompilerDiagnostic) String bool))

(defstruct CompilerPackageManifestInput
  (path String)
  (value CompilerCapturedManifest))

(define (clone-compiler-pkg-overrides [source : (& CompilerPkgOverrides)]) : CompilerPkgOverrides
  (CompilerPkgOverrides
    (lint_schema.clone-declarations (& source.lint))
    (svec.clone-vec (& source.cfgs))
    (svec.clone-vec (& source.stdlib-roots))
    source.opt-level
    source.debug
    source.has-debug
    (cli_option.clone-cli-backend-mode (& source.backend-mode))
    source.has-backend-mode))

(define (clone-compiler-pkg-manifest [source : (& CompilerPkgManifest)]) : CompilerPkgManifest
  (CompilerPkgManifest
    (string.copy (& source.name))
    (string.copy (& source.version))
    (clone-compiler-pkg-kind (& source.kind))
    (string.copy (& source.entry))
    (clone-compiler-pkg-deps (& source.deps))
    (clone-compiler-pkg-link (& source.link))
    (CompilerPkgSettings
      (target_cfg.clone-compiler-target-cfg (& source.settings.target))
      source.settings.has-target
      (clone-compiler-pkg-overrides (& source.settings.project))
      (clone-compiler-pkg-overrides (& source.settings.dev))
      (clone-compiler-pkg-overrides (& source.settings.release))
      (clone-compiler-pkg-overrides (& source.settings.linux))
      (clone-compiler-pkg-overrides (& source.settings.windows)))
    (string.copy (& source.source-digest))
    (string.copy (& source.source-text))
    (string.copy (& source.entry-boundary))
    (package_edit.package-edit-clone-lock (& source.lock-input))))

(define (clone-compiler-package-manifest-input
  [input : (& CompilerPackageManifestInput)]) : CompilerPackageManifestInput
  (CompilerPackageManifestInput
    (string.copy (& input.path))
    (match (& input.value)
      [(Admitted manifest) (Admitted (clone-compiler-pkg-manifest manifest))]
      [(Rejected alias diag rendered present)
        (Rejected
          (string.copy alias)
          (box (cdiag.clone-compiler-diagnostic (& (deref diag))))
          (string.copy rendered)
          present)])))

(define (compiler-package-manifest-input
  [path : (& str)]
  [manifest : (& CompilerPkgManifest)]) : CompilerPackageManifestInput
  (CompilerPackageManifestInput
    (compiler-load-canonical-path path)
    (Admitted (clone-compiler-pkg-manifest manifest))))

(import (vector.vector CompilerPackageManifestInput core) as manifest_inputs)

(defstruct CompilerPackageManifestInputs
  (items manifest_inputs.Vec))

(define (compiler-package-manifest-inputs-empty) : CompilerPackageManifestInputs
  (CompilerPackageManifestInputs (manifest_inputs.new)))

(define (compiler-package-manifest-inputs-add!
  [inputs : (&mut CompilerPackageManifestInputs)]
  [input : CompilerPackageManifestInput]) : unit
  (manifest_inputs.push-ref! (&mut inputs.items) input))

(define (compiler-package-manifest-inputs-add-dep!
  [inputs : (&mut CompilerPackageManifestInputs)]
  [dep : CompilerPkgDep]) : unit
  (let
    [i (- (manifest_inputs.len (& inputs.items)) 1)]
    [it
      (clone-compiler-package-manifest-input
        (& (array-ref inputs.items.slots i)))]
    (match it.value
      [(Admitted m)
        (set!
          m.deps
          (compiler-pkg-deps-from-list
            (compiler-pkg-dep-list-push (& m.deps.ordered) dep)))
        (manifest_inputs.set-ref!
          (&mut inputs.items)
          i
          (CompilerPackageManifestInput it.path (Admitted m)))]
      [_ unit])))

(define (compiler-package-manifest-input-array
  [inputs : (& CompilerPackageManifestInputs)]
  [path : (& str)]
  [manifest : (& CompilerPkgManifest)]) : (__tl_dyn-array
    CompilerPackageManifestInput)
  (let
    [count : i64 (manifest_inputs.len (& inputs.items))]
    [out : (__tl_dyn-array CompilerPackageManifestInput)
      (__tl_make-array CompilerPackageManifestInput (+ count 1))]
    (set! (array-ref out 0) (compiler-package-manifest-input path manifest))
    (for [index (iterator.range 0 count)]
      (set!
        (array-ref out (+ index 1))
        (clone-compiler-package-manifest-input
          (& (array-ref inputs.items.slots index)))))
    out))

(define (compiler-package-acquire-local-manifests
  [path : (& str)]
  [manifest : (& CompilerPkgManifest)]) : (__tl_dyn-array
    CompilerPackageManifestInput)
  (let
    [inputs (compiler-package-manifest-inputs-empty)]
    [seen (load_path_map.with-capacity 16)]
    [cur : i64 -1]
    (load_path_map.insert-ref!
      (&mut seen)
      (compiler-load-canonical-path path)
      1)
    (while (< cur (manifest_inputs.len (& inputs.items)))
      (let
        [cdir
          (if (< cur 0)
            (compiler-load-dirname path)
            (compiler-load-dirname (& (array-ref inputs.items.slots cur).path)))]
        [deps
          (if (< cur 0)
            (clone-compiler-pkg-dep-list (& manifest.deps.ordered))
            (match (& (array-ref inputs.items.slots cur).value)
              [(Admitted m) (clone-compiler-pkg-dep-list (& m.deps.ordered))]
              [_ (compiler-pkg-dep-list-empty)]))]
        (for [i (iterator.range 0 (compiler-pkg-dep-list-count (& deps)))]
          (let
            [dep (compiler-pkg-dep-list-at (& deps) i)]
            (unless
              (or (and (>= cur 0) dep.activation.test-only) dep.remote)
              (let
                [dp
                  (compiler-load-normalize-path
                    (compiler-load-join-root-path
                      (compiler-load-join-root-path (& cdir) dep.path)
                      "typelisp.pkg"))]
                [cp (compiler-load-canonical-path (& dp))]
                (unless
                  (load_path_map.contains-borrowed? (& seen) (& cp))
                  (load_path_map.insert-ref! (&mut seen) cp 1)
                  (compiler-package-manifest-inputs-add!
                    (&mut inputs)
                    (compiler-load-capture-manifest-input (& dp) (& dep.alias)))))))))
      (+= cur 1))
    (compiler-package-manifest-input-array (& inputs) path manifest)))

;: Parse result: the manifest or a legacy string diagnostic.
(defenum ResultCompilerPkgManifest
  (:must-use)
  (Ok CompilerPkgManifest)
  (Err String))

;: Source-facing parse result: the manifest or a path/span-bearing diagnostic.
(defenum ResultCompilerPkgManifestDiagnostic
  (:must-use)
  (Ok CompilerPkgManifest)
  (Err (Box cdiag.CompilerDiagnostic)))

;: Internal: a single extracted string field value, or a diagnostic.
(defenum ResultPkgString
  (:must-use)
  (Ok String)
  (Err String))

;: Internal: a parsed package kind, or a diagnostic.
(defenum ResultCompilerPkgKind
  (:must-use)
  (Ok CompilerPkgKind)
  (Err String))

;: Internal: parsed dependencies, or a diagnostic.
(defenum ResultCompilerPkgDeps
  (:must-use)
  (Ok CompilerPkgDeps)
  (Err (Box cdiag.CompilerDiagnostic)))

;: Count the dependencies in a parsed list.
(define (compiler-pkg-dep-list-count [deps : (& deps CompilerPkgDepList)]) : i64
  deps.len)

(define (compiler-pkg-dep-list-at
  [deps : (& deps CompilerPkgDepList)]
  [index : i64]) : CompilerPkgDep
  (clone-compiler-pkg-dep (& (array-ref deps.slots index))))

(define (compiler-pkg-dep-list-empty) : CompilerPkgDepList
  (CompilerPkgDepList (__tl_make-array CompilerPkgDep 0) 0))

(define (compiler-pkg-dep-list-copy-into
  [dst : (&mut dst (__tl_dyn-array CompilerPkgDep))]
  [src : (& src CompilerPkgDepList)]
  [dst-offset : i64]) : unit
  (let
    [n : i64 src.len]
    (for [index (iterator.range 0 n)]
      (set!
        (array-ref dst (+ dst-offset index))
        (clone-compiler-pkg-dep (& (array-ref src.slots index)))))))

(define (clone-compiler-pkg-dep-list [source : (& CompilerPkgDepList)]) : CompilerPkgDepList
  (let
    [count : i64 source.len]
    [slots : (__tl_dyn-array CompilerPkgDep)
      (__tl_make-array CompilerPkgDep count)]
    (compiler-pkg-dep-list-copy-into (&mut slots) source 0)
    (CompilerPkgDepList slots count)))

(define (clone-compiler-pkg-deps [source : (& CompilerPkgDeps)]) : CompilerPkgDeps
  (CompilerPkgDeps (clone-compiler-pkg-dep-list (& source.ordered))))

;: Append `dep`. Every push right-sizes a fresh array, so callers that keep
;: extending the same list from several branches never share a buffer.
(define (compiler-pkg-dep-list-push
  [deps : (& CompilerPkgDepList)]
  [dep : CompilerPkgDep]) : CompilerPkgDepList
  (let
    [n : i64 (compiler-pkg-dep-list-count deps)]
    [slots : (__tl_dyn-array CompilerPkgDep)
      (__tl_make-array CompilerPkgDep (+ n 1))]
    (compiler-pkg-dep-list-copy-into (&mut slots) deps 0)
    (set! (array-ref slots n) dep)
    (CompilerPkgDepList slots (+ n 1))))

;: Prepend `dep`, right-sizing a fresh array like `compiler-pkg-dep-list-push`.
(define (compiler-pkg-dep-list-cons
  [dep : CompilerPkgDep]
  [deps : (& CompilerPkgDepList)]) : CompilerPkgDepList
  (let
    [n : i64 (compiler-pkg-dep-list-count deps)]
    [slots : (__tl_dyn-array CompilerPkgDep)
      (__tl_make-array CompilerPkgDep (+ n 1))]
    (set! (array-ref slots 0) dep)
    (compiler-pkg-dep-list-copy-into (&mut slots) deps 1)
    (CompilerPkgDepList slots (+ n 1))))

(define (compiler-pkg-deps-empty) : CompilerPkgDeps
  (CompilerPkgDeps (compiler-pkg-dep-list-empty)))

(define (compiler-pkg-deps-list [deps : CompilerPkgDeps]) : CompilerPkgDepList
  deps.ordered)

(define (compiler-pkg-deps-count [deps : (& deps CompilerPkgDeps)]) : i64
  deps.ordered.len)

;: The normal declarations of an acquired package. Its test-only
;: declarations belong to its own validation and never reach a consumer.
(define (compiler-pkg-deps-normal [deps : (& CompilerPkgDeps)]) : CompilerPkgDeps
  (let
    [out : CompilerPkgDepList (compiler-pkg-dep-list-empty)]
    (for [index
      (iterator.range 0 (compiler-pkg-dep-list-count (& deps.ordered)))]
      (let
        [dep : CompilerPkgDep (compiler-pkg-dep-list-at (& deps.ordered) index)]
        (unless
          dep.activation.test-only
          (set! out (compiler-pkg-dep-list-push (& out) dep)))))
    (CompilerPkgDeps out)))

;: Whether a manifest sets a stdlib root, for any target.
(define (compiler-pkg-settings-stdlib-root?
  [settings : (& CompilerPkgSettings)]) : bool
  (>
    (+
      (svec.len (& settings.project.stdlib-roots))
      (+
        (svec.len (& settings.linux.stdlib-roots))
        (svec.len (& settings.windows.stdlib-roots))))
    0))

;: Only the root package chooses the stdlib of a graph: the diagnostic for a
;: dependency manifest that sets a stdlib root.
(define (compiler-pkg-dependency-stdlib-root-diagnostic
  [manifest-path : (& str)]
  [manifest : (& CompilerPkgManifest)])
  (:cold) : (Box cdiag.CompilerDiagnostic)
  (box
    (cdiag.compiler-diagnostic-package-at-start
      DependencyPolicy
      (string.copy manifest-path)
      (str_cat.str-cat
        "dependency `"
        (string.copy (& manifest.name))
        "` at "
        (string.copy manifest-path)
        " sets `stdlib-root`; only the root package chooses the stdlib. Remove it, and set `stdlib-root` in the application's manifest or use `--stdlib-root`"))))

(define (compiler-pkg-deps-alias-seen?
  [deps : (& CompilerPkgDeps)]
  [target-alias : (& str)]) : bool
  (any? [index (iterator.range 0 deps.ordered.len)]
    (string.eq (array-ref deps.ordered.slots index).alias target-alias)))

(define (compiler-pkg-deps-cons
  [alias : String]
  [path : String]
  [tail : (& CompilerPkgDeps)]) : CompilerPkgDeps
  (let
    [remote : bool (compiler-load-git-dependency-path? (& path))]
    (CompilerPkgDeps
      (compiler-pkg-dep-list-cons
        (CompilerPkgDep
          alias
          path
          ""
          remote
          (package_dep_core.package-dep-activation-default))
        (& tail.ordered)))))

(define (compiler-pkg-deps-from-list [deps : CompilerPkgDepList]) : CompilerPkgDeps
  (CompilerPkgDeps deps))

(define (compiler-load-package-name-char? [c : char]) : bool
  (let
    [code : i64 (cast c : i64)]
    (or
      (and (>= code 48) (<= code 57))
      (and (>= code 65) (<= code 90))
      (and (>= code 97) (<= code 122))
      (= code 45)
      (= code 95))))

(define (compiler-load-package-token-valid? [value : (& str)]) : bool
  (let
    [n : i64 (string.string-length value)]
    [i : i64 0]
    [ok : bool (> n 0)]
    (while ok
      (if (< i n)
        (if (compiler-load-package-name-char? (string.string-ref value i))
          (+= i 1)
          (set! ok false))
        (set! ok false)))
    (= i n)))

(define (compiler-load-github-component-char? [c : char]) : bool
  (or (compiler-load-package-name-char? c) (= c '.')))

(define (compiler-load-github-component-valid? [value : (& str)]) : bool
  (let
    [n : i64 (string.string-length value)]
    [i : i64 0]
    [ok : bool (> n 0)]
    (while ok
      (if (< i n)
        (if (compiler-load-github-component-char? (string.string-ref value i))
          (+= i 1)
          (set! ok false))
        (set! ok false)))
    (= i n)))

(define (compiler-load-git-dependency-path? [path : (& str)]) : bool
  (git_remote.git-remote-location? path))

(define (compiler-load-github-pin-kind-valid? [kind : String]) : bool
  (or (string.eq kind "rev") (string.eq kind "tag") (string.eq kind "branch")))

(define (compiler-load-github-address-body [address : String]) : String
  (if (compiler-load-string-prefix-at? address "github.com/" 0)
    (string.substring address 11 (- (string.string-length address) 11))
    address))

(define (compiler-load-github-address-error [alias : String])
  (:cold) : ResultPkgString
  (Err
    (str_cat.str-cat
      "manifest dependency `"
      alias
      "` github address must be `owner/repo` or `github.com/owner/repo`")))

(define (compiler-load-normalize-github-address
  [alias : String]
  [address : String]
  [pin-kind : String]
  [pin-value : String]) : ResultPkgString
  (let
    [body : String (compiler-load-github-address-body address)]
    [body-len : i64 (string.string-length body)]
    [slash : i64 (compiler-load-slash-index-from body body-len)]
    (if (or (< slash 1) (>= slash (- body-len 1)))
      (compiler-load-github-address-error alias)
      (let
        [owner : String (string.substring body 0 slash)]
        [repo : String
          (string.substring body (+ slash 1) (- body-len (+ slash 1)))]
        (cond
          [(>=
              (compiler-load-slash-index-from repo (string.string-length repo))
              0)
            (compiler-load-github-address-error alias)]
          [(not (compiler-load-github-component-valid? (& (string.copy owner))))
            (compiler-load-github-address-error alias)]
          [(not (compiler-load-github-component-valid? (& (string.copy repo))))
            (compiler-load-github-address-error alias)]
          [else
            (Ok
              (str_cat.str-cat
                "https://github.com/"
                owner
                "/"
                repo
                ".git#"
                pin-kind
                "="
                pin-value))])))))

(define (compiler-load-normal-relative-entry? [path : (& str)]) : bool
  (compiler-load-safe-relative? path))

(define (compiler-load-symbol-text [name-id : ci.InternSyntaxId]) : String
  (reader.symbol-text-for-syntax-id name-id))

;; Manifest values outlive the reader's persistent intern arena because package
;; builds reset compiler state between inline-test phases. Materialize stored
;; values in the caller's arena without creating another intern entry.
(define (compiler-load-manifest-owned-intern-text [text-id : ci.InternId]) : String
  (let
    [text : String (ci.intern-id-str text-id)]
    (string.copy (& text))))

(define (compiler-load-manifest-owned-syntax-text [text-id : ci.InternSyntaxId]) : String
  (let
    [text : String (ci.intern-syntax-id-text text-id)]
    (string.copy (& text))))

;: Extract a single `"value"` from a field tail `("value")`.
(define (compiler-load-manifest-string-value
  [ftail : (& program (Slice reader.SpannedSexpr))]
  [fname : String]) : ResultPkgString
  (match ftail
    [(slice (Str val-id _))
      (Ok (compiler-load-manifest-owned-intern-text val-id))]
    [(slice (Str _ _) & _)
      (Err
        (str_cat.str-cat
          "manifest field `"
          fname
          "` takes a single string value"))]
    [_
      (Err
        (str_cat.str-cat "manifest field `" fname "` must have a string value"))]))

(defstruct CompilerLoadManifestDepValue
  (path String)
  (subdir String)
  (remote bool))

(defenum ResultPkgDepValue
  (:must-use)
  (Ok CompilerLoadManifestDepValue)
  (Err String))

(define (compiler-load-manifest-git-subdir
  [alias : (& str)]
  [form : reader.SpannedSexpr]) : ResultPkgString
  (match (reader.sexpr-view form)
    [(List (slice (Sym kind _) & tail))
      (unless
        (string.eq (compiler-load-symbol-text kind) "subdir")
        (return
          (Err
            (str_cat.str-cat
              "manifest dependency `"
              (string.copy alias)
              "` optional git option must be `(subdir \"path\")`"))))
      (match tail
        [(slice (Str val-id _))
          (let
            [subdir : String (compiler-load-manifest-owned-intern-text val-id)]
            (if (git_remote.valid-subdir? (& subdir))
              (Ok subdir)
              (Err
                (str_cat.str-cat
                  "manifest dependency `"
                  (string.copy alias)
                  "` subdir must be a clean relative POSIX path (no leading `/`, `.`, `..`, `\\`, `:`, `.git`, or control characters)"))))]
        [_
          (Err
            (str_cat.str-cat
              "manifest dependency `"
              (string.copy alias)
              "` subdir must be a single string value"))])]
    [_
      (Err
        (str_cat.str-cat
          "manifest dependency `"
          (string.copy alias)
          "` optional git option must be `(subdir \"path\")`"))]))

(define (compiler-load-manifest-github-pin
  [alias : String]
  [address : String]
  [pin-form : reader.SpannedSexpr]) : ResultPkgString
  (match (reader.sexpr-view pin-form)
    [(List (slice (Sym pin-kind _) & pin-tail))
      (if (compiler-load-github-pin-kind-valid?
        (compiler-load-symbol-text pin-kind))
        (match pin-tail
          [(slice (Str pin-value-id _))
            (let
              [pin-value : String (ci.intern-id-str pin-value-id)]
              (if (and
                (string.eq pin-value "")
                (not (string.eq (compiler-load-symbol-text pin-kind) "rev")))
                (Err
                  (str_cat.str-cat
                    "manifest dependency `"
                    alias
                    "` github pin must not be empty"))
                (compiler-load-normalize-github-address
                  alias
                  address
                  (compiler-load-symbol-text pin-kind)
                  pin-value)))]
          [_
            (Err
              (str_cat.str-cat
                "manifest dependency `"
                alias
                "` github pin must be a single string value"))])
        (Err
          (str_cat.str-cat
            "manifest dependency `"
            alias
            "` github pin must be rev, tag, or branch")))]
    [_
      (Err
        (str_cat.str-cat
          "manifest dependency `"
          alias
          "` github source requires exactly one rev, tag, or branch pin"))]))

(define (compiler-load-manifest-github-value
  [alias : String]
  [source-tail : (& program (Slice reader.SpannedSexpr))]) : ResultPkgDepValue
  (match source-tail
    [(slice (Str address-id _) & after-address)
      (let
        [address : String (ci.intern-id-str address-id)]
        (match after-address
          [(slice pin-form)
            (let
              [normalized
                (try (compiler-load-manifest-github-pin alias address pin-form))]
              (Ok (CompilerLoadManifestDepValue normalized "" true)))]
          [(slice pin-form subdir-form)
            (let
              [normalized
                (try
                  (compiler-load-manifest-github-pin
                    (string.copy (& alias))
                    address
                    pin-form))]
              [subdir
                (try (compiler-load-manifest-git-subdir (& alias) subdir-form))]
              (Ok (CompilerLoadManifestDepValue normalized subdir true)))]
          [_
            (Err
              (str_cat.str-cat
                "manifest dependency `"
                alias
                "` github source requires exactly one rev, tag, or branch pin"))]))]
    [_
      (Err
        (str_cat.str-cat
          "manifest dependency `"
          alias
          "` github source must be `(github \"owner/repo\" (rev|tag|branch \"pin\") [(subdir \"path\")])`"))]))

(define (compiler-load-manifest-git-pin
  [alias : String]
  [remote-url : String]
  [pin-form : reader.SpannedSexpr]) : ResultPkgString
  (match (reader.sexpr-view pin-form)
    [(List (slice (Sym pin-kind _) & pin-tail))
      (let
        [kind : String (compiler-load-symbol-text pin-kind)]
        (if (compiler-load-github-pin-kind-valid? (string.copy (& kind)))
          (match pin-tail
            [(slice (Str pin-value-id _))
              (let
                [pin-value : String
                  (compiler-load-manifest-owned-intern-text pin-value-id)]
                (if (and
                  (string.eq (& pin-value) "")
                  (not (string.eq (& kind) "rev")))
                  (Err
                    (str_cat.str-cat
                      "manifest dependency `"
                      alias
                      "` git pin must not be empty"))
                  (match (git_remote.normalize-git-remote (& remote-url))
                    [(Err message)
                      (Err
                        (str_cat.str-cat
                          "manifest dependency `"
                          alias
                          "` "
                          message))]
                    [(Ok normalized)
                      (Ok (str_cat.str-cat normalized "#" kind "=" pin-value))])))]
            [_
              (Err
                (str_cat.str-cat
                  "manifest dependency `"
                  alias
                  "` git pin must be a single string value"))])
          (Err
            (str_cat.str-cat
              "manifest dependency `"
              alias
              "` git pin must be rev, tag, or branch"))))]
    [_
      (Err
        (str_cat.str-cat
          "manifest dependency `"
          alias
          "` git source requires exactly one rev, tag, or branch pin"))]))

(define (compiler-load-manifest-git-value
  [alias : String]
  [source-tail : (& program (Slice reader.SpannedSexpr))]) : ResultPkgDepValue
  (match source-tail
    [(slice (Str url-id _) & after-url)
      (let
        [remote-url : String (compiler-load-manifest-owned-intern-text url-id)]
        (match after-url
          [(slice pin-form)
            (let
              [normalized
                (try (compiler-load-manifest-git-pin alias remote-url pin-form))]
              (Ok (CompilerLoadManifestDepValue normalized "" true)))]
          [(slice pin-form subdir-form)
            (let
              [normalized
                (try
                  (compiler-load-manifest-git-pin
                    (string.copy (& alias))
                    remote-url
                    pin-form))]
              [subdir
                (try (compiler-load-manifest-git-subdir (& alias) subdir-form))]
              (Ok (CompilerLoadManifestDepValue normalized subdir true)))]
          [_
            (Err
              (str_cat.str-cat
                "manifest dependency `"
                alias
                "` git source requires exactly one rev, tag, or branch pin and at most one `(subdir \"path\")`"))]))]
    [_
      (Err
        (str_cat.str-cat
          "manifest dependency `"
          alias
          "` git source must be `(git \"url\" (rev|tag|branch \"pin\") [(subdir \"path\")])`"))]))

(define (compiler-load-manifest-dependency-value
  [etail : (& program (Slice reader.SpannedSexpr))]
  [alias : String]) : ResultPkgDepValue
  (match etail
    [(slice (Str path-id _))
      (let
        [path : String (compiler-load-manifest-owned-intern-text path-id)]
        [remote : bool
          (compiler-load-string-prefix-at?
            (& path)
            (& git_remote.package-dep-github-prefix)
            0)]
        (Ok (CompilerLoadManifestDepValue path "" remote)))]
    [(slice vhead)
      (match (reader.sexpr-view vhead)
        [(List (slice (Sym source-kind _) & source-tail))
          (let
            [kind : String (compiler-load-symbol-text source-kind)]
            (cond
              [(string.eq (& kind) "github")
                (compiler-load-manifest-github-value alias source-tail)]
              [(string.eq (& kind) "git")
                (compiler-load-manifest-git-value alias source-tail)]
              [else
                (Err
                  (str_cat.str-cat
                    "manifest dependency `"
                    alias
                    "` must be a path string, git source, or github source"))]))]
        [(List (slice _ & _))
          (Err
            (str_cat.str-cat
              "manifest dependency `"
              alias
              "` must be a path string, git source, or github source"))]
        [_
          (Err
            (str_cat.str-cat
              "manifest dependency `"
              alias
              "` must be a path string, git source, or github source"))])]
    [(slice _ & _)
      (Err
        (str_cat.str-cat
          "manifest dependency `"
          alias
          "` takes a single path string, git source, or github source"))]
    [_
      (Err
        (str_cat.str-cat
          "manifest dependency `"
          alias
          "` must be a path string, git source, or github source"))]))

(define (compiler-load-manifest-kind-token [val : String]) : ResultCompilerPkgKind
  (if (string.eq val "bin")
    (Ok (CompilerPkgKindBin))
    (if (or (string.eq val "staticlib") (string.eq val "lib"))
      (Ok (CompilerPkgKindLib))
      (Err "manifest field `kind` must be `bin`, `staticlib`, or `lib`"))))

(define (compiler-load-manifest-kind-value
  [ftail : (& program (Slice reader.SpannedSexpr))]) : ResultCompilerPkgKind
  (match ftail
    [(slice (Str val-id _))
      (compiler-load-manifest-kind-token (ci.intern-id-str val-id))]
    [(slice (Sym val _))
      (compiler-load-manifest-kind-token (compiler-load-symbol-text val))]
    [(slice _) (Err "manifest field `kind` must have a string or symbol value")]
    [(slice _ & _) (Err "manifest field `kind` takes a single value")]
    [_ (Err "manifest field `kind` must have a string or symbol value")]))

(define (compiler-load-manifest-parse-deps
  [path : (& str)]
  [entries : (& program (Slice reader.SpannedSexpr))]) : ResultCompilerPkgDeps
  (let
    [out : CompilerPkgDeps (compiler-pkg-deps-empty)]
    (for [index (iterator.range 0 (length entries))]
      (let
        [entry : reader.SpannedSexpr (array-ref entries index)]
        (match (reader.spanned-sexpr-view entry)
          [(List (slice (Sym alias _) & values) _)
            (let
              [name : String (compiler-load-manifest-owned-syntax-text alias)]
              [source-count : i64
                (if (> (length values) 0)
                  1
                  0)]
              [dep-value : CompilerLoadManifestDepValue
                (match (compiler-load-manifest-dependency-value
                  (slice-view values 0 source-count)
                  (string.copy (& name)))
                  [(Ok value) value]
                  [(Err message)
                    (return
                      (Err
                        (compiler-load-manifest-setting-error
                          path
                          entry
                          message)))])]
              [dep-path : String dep-value.path]
              [dep-subdir : String dep-value.subdir]
              [dep-remote : bool dep-value.remote]
              [activation : package_dep_core.PackageDepActivation
                (match (package_dep_core.package-dep-parse-activation
                  (& name)
                  (slice-view
                    values
                    source-count
                    (- (length values) source-count)))
                  [(Ok value) value]
                  [(Err message)
                    (return
                      (Err
                        (compiler-load-manifest-setting-error
                          path
                          entry
                          message)))])]
              [message : String
                (cond
                  [(string.eq name "") "dependency alias must not be empty"]
                  [(not (compiler-load-package-token-valid? (& name)))
                    "dependency alias may only contain ASCII letters, digits, '-' and '_'"]
                  [(string.eq dep-path "")
                    (str_cat.str-cat
                      "manifest dependency `"
                      (string.copy (& name))
                      "` path must not be empty")]
                  [(compiler-pkg-deps-alias-seen? (& out) name)
                    (str_cat.str-cat
                      "duplicate dependency alias `"
                      (string.copy (& name))
                      "`")]
                  [else ""])]
              (unless
                (string.eq message "")
                (return
                  (Err
                    (compiler-load-manifest-setting-error path entry message))))
              (set!
                out.ordered
                (compiler-pkg-dep-list-push
                  (& out.ordered)
                  (CompilerPkgDep
                    name
                    dep-path
                    dep-subdir
                    dep-remote
                    activation))))]
          [(List (slice _ & _) _)
            (return
              (Err
                (compiler-load-manifest-setting-error
                  path
                  entry
                  "dependency entries must start with an alias name")))]
          [_
            (return
              (Err
                (compiler-load-manifest-setting-error
                  path
                  entry
                  "dependency entries must be lists like `(alias \"path\")`")))])))
    (Ok out)))

;: An empty link scope (no libraries, search paths, or args).
(define (compiler-pkg-link-set-empty) : CompilerPkgLinkSet
  (CompilerPkgLinkSet
    (fs.string-vector-new)
    (fs.string-vector-new)
    (fs.string-vector-new)))

(define (compiler-pkg-windows-manifest-unset) : CompilerPkgWindowsManifest
  (CompilerPkgWindowsManifest (Unset) "" (AsInvoker) true))

(define (compiler-pkg-windows-manifest-none) : CompilerPkgWindowsManifest
  (CompilerPkgWindowsManifest (None) "" (AsInvoker) true))

(define (compiler-pkg-windows-manifest-default) : CompilerPkgWindowsManifest
  (CompilerPkgWindowsManifest (Default) "" (AsInvoker) true))

(define (compiler-pkg-windows-manifest-file [path : String]) : CompilerPkgWindowsManifest
  (CompilerPkgWindowsManifest (File) path (AsInvoker) true))

(define (compiler-pkg-windows-manifest-structured
  [level : CompilerPkgWindowsExecutionLevel]
  [active-code-page-utf8 : bool]) : CompilerPkgWindowsManifest
  (CompilerPkgWindowsManifest (Structured) "" level active-code-page-utf8))

(define (compiler-pkg-windows-manifest-set?
  [manifest : (& CompilerPkgWindowsManifest)]) : bool
  (match (& manifest.mode)
    [(Unset) false]
    [_ true]))

(define (compiler-pkg-windows-manifest-non-default?
  [manifest : (& CompilerPkgWindowsManifest)]) : bool
  (match (& manifest.mode)
    [(Unset) false]
    [(Default) false]
    [_ true]))

(define (compiler-pkg-windows-execution-level-name
  [level : (& CompilerPkgWindowsExecutionLevel)]) : String
  (match level
    [(AsInvoker) "as-invoker"]
    [(HighestAvailable) "highest-available"]
    [(RequireAdministrator) "require-administrator"]))

;: Parse a structured execution-level token, or -1 if invalid.
(define (compiler-pkg-windows-execution-level-code [name : (& str)]) : i64
  (cond
    [(string.eq name "as-invoker") 0]
    [(string.eq name "highest-available") 1]
    [(string.eq name "require-administrator") 2]
    [else -1]))

(define (compiler-pkg-windows-execution-level-from-code [code : i64]) : CompilerPkgWindowsExecutionLevel
  (cond
    [(= code 1) (HighestAvailable)]
    [(= code 2) (RequireAdministrator)]
    [else (AsInvoker)]))

;: An empty `(link ...)` section (every scope empty).
(define (compiler-pkg-link-empty) : CompilerPkgLink
  (CompilerPkgLink
    (compiler-pkg-link-set-empty)
    (compiler-pkg-link-set-empty)
    (compiler-pkg-link-set-empty)
    (fs.string-vector-new)
    (compiler-pkg-windows-manifest-unset)))

;: Map a `link` sub-field name to its scope index, or -1 when unknown.
;: scope: 0 all-target, 1 linux, 2 windows.
(define (compiler-load-link-field-scope [fname : String]) : i64
  (cond
    [(string.eq fname "libraries") 0]
    [(string.eq fname "search-paths") 0]
    [(string.eq fname "args") 0]
    [(string.eq fname "linux-libraries") 1]
    [(string.eq fname "linux-search-paths") 1]
    [(string.eq fname "linux-args") 1]
    [(string.eq fname "windows-libraries") 2]
    [(string.eq fname "windows-search-paths") 2]
    [(string.eq fname "windows-args") 2]
    [else -1]))

;: Map a `link` sub-field name to its category index, or -1 when unknown.
;: category: 0 libraries, 1 search-paths, 2 args.
(define (compiler-load-link-field-category [fname : String]) : i64
  (cond
    [(string.eq fname "libraries") 0]
    [(string.eq fname "search-paths") 1]
    [(string.eq fname "args") 2]
    [(string.eq fname "linux-libraries") 0]
    [(string.eq fname "linux-search-paths") 1]
    [(string.eq fname "linux-args") 2]
    [(string.eq fname "windows-libraries") 0]
    [(string.eq fname "windows-search-paths") 1]
    [(string.eq fname "windows-args") 2]
    [else -1]))

;: The link scope's set for a scope index.
(define (compiler-pkg-link-scope-set [link : CompilerPkgLink] [scope : i64]) : CompilerPkgLinkSet
  (if (= scope 0)
    link.all
    (if (= scope 1)
      link.linux
      link.windows)))

;: Return `link` with the given scope's set replaced.
(define (compiler-pkg-link-replace-scope
  [link : CompilerPkgLink]
  [scope : i64]
  [set : CompilerPkgLinkSet]) : CompilerPkgLink
  (if (= scope 0)
    (begin
      (set! link.all set)
      link)
    (if (= scope 1)
      (begin
        (set! link.linux set)
        link)
      (begin
        (set! link.windows set)
        link))))

;: The category's value list within a link scope set.
(define (compiler-pkg-link-set-category [set : CompilerPkgLinkSet] [cat : i64]) : fs.FsStringVector
  (if (= cat 0)
    set.libraries
    (if (= cat 1)
      set.search-paths
      set.args)))

;: Return `set` with the given category's value list replaced.
(define (compiler-pkg-link-set-replace-category
  [set : CompilerPkgLinkSet]
  [cat : i64]
  [vec : fs.FsStringVector]) : CompilerPkgLinkSet
  (if (= cat 0)
    (begin
      (set! set.libraries vec)
      set)
    (if (= cat 1)
      (begin
        (set! set.search-paths vec)
        set)
      (begin
        (set! set.args vec)
        set))))

(define (clone-compiler-pkg-link-vec [vec : (& fs.FsStringVector)]) : fs.FsStringVector
  (let
    [out : fs.FsStringVector (fs.string-vector-new)]
    [count : i64 (fs.string-vector-len vec)]
    (for [index (iterator.range 0 count)]
      (fs.string-vector-push!
        (&mut out)
        (string.copy (& (fs.string-vector-get vec index "")))))
    out))

(define (clone-compiler-pkg-link-set [set : (& CompilerPkgLinkSet)]) : CompilerPkgLinkSet
  (CompilerPkgLinkSet
    (clone-compiler-pkg-link-vec (& set.libraries))
    (clone-compiler-pkg-link-vec (& set.search-paths))
    (clone-compiler-pkg-link-vec (& set.args))))

(define (clone-compiler-pkg-link [link : (& CompilerPkgLink)]) : CompilerPkgLink
  (CompilerPkgLink
    (clone-compiler-pkg-link-set (& link.all))
    (clone-compiler-pkg-link-set (& link.linux))
    (clone-compiler-pkg-link-set (& link.windows))
    (clone-compiler-pkg-link-vec (& link.windows-resources))
    (clone-compiler-pkg-windows-manifest (& link.windows-manifest))))

;: The value list for a (scope, category) pair.
(define (compiler-pkg-link-get-vec
  [link : (& CompilerPkgLink)]
  [scope : i64]
  [cat : i64]) : fs.FsStringVector
  (compiler-pkg-link-set-category
    (compiler-pkg-link-scope-set (clone-compiler-pkg-link link) scope)
    cat))

;: Return `link` with the (scope, category) value list replaced.
(define (compiler-pkg-link-set-vec
  [link : (& CompilerPkgLink)]
  [scope : i64]
  [cat : i64]
  [vec : (& fs.FsStringVector)]) : CompilerPkgLink
  (compiler-pkg-link-replace-scope
    (clone-compiler-pkg-link link)
    scope
    (compiler-pkg-link-set-replace-category
      (compiler-pkg-link-scope-set (clone-compiler-pkg-link link) scope)
      cat
      (clone-compiler-pkg-link-vec vec))))

;: Parse the one-or-more non-empty string values of one `link` sub-field.
(define (compiler-load-manifest-link-values
  [values : (& program (Slice reader.SpannedSexpr))]
  [fname : String]
  [acc : fs.FsStringVector]) : ResultPkgStrVec
  (match values
    [(slice)
      (if (= (fs.string-vector-len (& acc)) 0)
        (Err
          (str_cat.str-cat
            "`link` field `"
            fname
            "` requires at least one value"))
        (Ok acc))]
    [(slice (Str val-id _) & vrest)
      (let
        [val : String (ci.intern-id-str val-id)]
        (if (string.eq val "")
          (Err
            (str_cat.str-cat
              "`link` field `"
              fname
              "` values must not be empty"))
          (let
            [out : fs.FsStringVector acc]
            (fs.string-vector-push!
              (&mut out)
              (compiler-load-manifest-owned-intern-text val-id))
            (compiler-load-manifest-link-values vrest fname out))))]
    [(slice _ & _)
      (Err (str_cat.str-cat "`link` field `" fname "` values must be strings"))]))

;: Store one parsed sub-field into the accumulating link section, rejecting
;: unknown field names and a field that was already provided.
(define (compiler-load-manifest-link-store
  [acc : (& CompilerPkgLink)]
  [fname : String]
  [values : (& fs.FsStringVector)]) : ResultCompilerPkgLink
  (let
    [scope : i64 (compiler-load-link-field-scope (string.copy fname))]
    [cat : i64 (compiler-load-link-field-category (string.copy fname))]
    (if (or (< scope 0) (< cat 0))
      (Err (str_cat.str-cat "unknown `link` field `" fname "`"))
      (let
        [existing : fs.FsStringVector (compiler-pkg-link-get-vec acc scope cat)]
        (if (> (fs.string-vector-len (& existing)) 0)
          (Err (str_cat.str-cat "duplicate `link` field `" fname "`"))
          (Ok (compiler-pkg-link-set-vec acc scope cat values)))))))

(defenum ResultCompilerPkgSpannedLink
  (:must-use)
  (Ok CompilerPkgLink)
  (Err (Box cdiag.CompilerDiagnostic)))

;: Parse and validate `(windows-resources "app.res" ...)`: one or more
;: non-empty, unique, safe relative `.res` paths.
(define (compiler-load-manifest-windows-resources
  [values : (& program (Slice reader.SpannedSexpr))]
  [existing : (& fs.FsStringVector)]) : ResultPkgStrVec
  (when
    (> (fs.string-vector-len existing) 0)
    (return (Err "duplicate `link` field `windows-resources`")))
  (let
    [parsed : fs.FsStringVector
      (try
        (compiler-load-manifest-link-values
          values
          "windows-resources"
          (fs.string-vector-new)))]
    [count : i64 (fs.string-vector-len (& parsed))]
    (for [i (iterator.range 0 count)]
      (let
        [item : String (fs.string-vector-get (& parsed) i "")]
        (unless
          (compiler-load-safe-relative? (& item))
          (return
            (Err
              (str_cat.str-cat
                "`link` field `windows-resources` value `"
                item
                "` must be a normal relative path below the manifest directory"))))
        (let
          [norm : String (compiler-load-normalize-path (& item))]
          (for [j (iterator.range 0 i)]
            (when
              (string.eq
                (& norm)
                (&
                  (compiler-load-normalize-path
                    (& (fs.string-vector-get (& parsed) j "")))))
              (return
                (Err
                  (str_cat.str-cat
                    "duplicate path `"
                    item
                    "` in `link` field `windows-resources`"))))))))
    (Ok parsed)))

;: Parse `(windows-manifest (structured ...))`: requires at least one field,
;: allows `(execution-level ...)` and `(active-code-page utf-8)` in any order,
;: defaults omitted `execution-level` to `as-invoker`, and rejects unknown or
;: duplicate fields and invalid values.
(define (compiler-load-manifest-windows-manifest-structured
  [fields : (& program (Slice reader.SpannedSexpr))]) : ResultCompilerPkgWindowsManifest
  (when
    (= (length fields) 0)
    (return
      (Err
        "`link` field `windows-manifest` `(structured ...)` requires at least one field")))
  (let
    [has-level : bool false]
    [has-code-page : bool false]
    [level : CompilerPkgWindowsExecutionLevel (AsInvoker)]
    [utf8? : bool false]
    (for [i (iterator.range 0 (length fields))]
      (let
        [field : reader.SpannedSexpr (array-ref fields i)]
        (match (reader.spanned-sexpr-view field)
          [(List (slice (Sym fid _) & fvals) _)
            (let
              [fname : String (compiler-load-symbol-text fid)]
              (cond
                [(string.eq (& fname) "execution-level")
                  (when
                    has-level
                    (return
                      (Err
                        "duplicate field `execution-level` in `windows-manifest` `(structured ...)`")))
                  (match fvals
                    [(slice (Sym vid _))
                      (let
                        [vname : String (compiler-load-symbol-text vid)]
                        [code : i64
                          (compiler-pkg-windows-execution-level-code (& vname))]
                        (when
                          (< code 0)
                          (return
                            (Err
                              (str_cat.str-cat
                                "invalid `execution-level` value `"
                                vname
                                "`; expected `as-invoker`, `highest-available`, or `require-administrator`"))))
                        (set!
                          level
                          (compiler-pkg-windows-execution-level-from-code code))
                        (set! has-level true))]
                    [_
                      (return
                        (Err
                          "`execution-level` in `windows-manifest` `(structured ...)` expects one symbol: `as-invoker`, `highest-available`, or `require-administrator`"))])]
                [(string.eq (& fname) "active-code-page")
                  (when
                    has-code-page
                    (return
                      (Err
                        "duplicate field `active-code-page` in `windows-manifest` `(structured ...)`")))
                  (match fvals
                    [(slice (Sym vid _))
                      (let
                        [vname : String (compiler-load-symbol-text vid)]
                        (unless
                          (string.eq (& vname) "utf-8")
                          (return
                            (Err
                              (str_cat.str-cat
                                "invalid `active-code-page` value `"
                                vname
                                "`; expected `utf-8`"))))
                        (set! utf8? true)
                        (set! has-code-page true))]
                    [_
                      (return
                        (Err
                          "`active-code-page` in `windows-manifest` `(structured ...)` expects the symbol `utf-8`"))])]
                [else
                  (return
                    (Err
                      (str_cat.str-cat
                        "unknown field `"
                        fname
                        "` in `windows-manifest` `(structured ...)`; expected `execution-level` or `active-code-page`")))]))]
          [_
            (return
              (Err
                "`windows-manifest` `(structured ...)` entries must be lists like `(execution-level as-invoker)`"))])))
    (Ok (compiler-pkg-windows-manifest-structured level utf8?))))

;: Parse `(windows-manifest none | default | (file "...") | (structured ...))`.
(define (compiler-load-manifest-windows-manifest
  [values : (& program (Slice reader.SpannedSexpr))]
  [existing : (& CompilerPkgWindowsManifest)]) : ResultCompilerPkgWindowsManifest
  (when
    (compiler-pkg-windows-manifest-set? existing)
    (return (Err "duplicate `link` field `windows-manifest`")))
  (match values
    [(slice single)
      (match (reader.spanned-sexpr-view single)
        [(Sym id _)
          (let
            [mode : String (compiler-load-symbol-text id)]
            (cond
              [(string.eq (& mode) "none")
                (Ok (compiler-pkg-windows-manifest-none))]
              [(string.eq (& mode) "default")
                (Ok (compiler-pkg-windows-manifest-default))]
              [else
                (Err
                  (str_cat.str-cat
                    "invalid `windows-manifest` value `"
                    mode
                    "`; expected `none`, `default`, `(file \"...\")`, or `(structured ...)`"))]))]
        [(List (slice (Sym id _) & args) _)
          (let
            [head : String (compiler-load-symbol-text id)]
            (cond
              [(string.eq (& head) "file")
                (match args
                  [(slice (Str path-id _))
                    (let
                      [rel : String
                        (compiler-load-manifest-owned-intern-text path-id)]
                      (cond
                        [(string.eq (& rel) "")
                          (Err
                            "`link` field `windows-manifest` `(file ...)` path must not be empty")]
                        [(not (compiler-load-safe-relative? (& rel)))
                          (Err
                            (str_cat.str-cat
                              "`link` field `windows-manifest` `(file ...)` path `"
                              rel
                              "` must be a normal relative path below the manifest directory"))]
                        [else (Ok (compiler-pkg-windows-manifest-file rel))]))]
                  [_
                    (Err
                      "`link` field `windows-manifest` `(file ...)` expects a single string path")])]
              [(string.eq (& head) "structured")
                (compiler-load-manifest-windows-manifest-structured args)]
              [else
                (Err
                  (str_cat.str-cat
                    "invalid `windows-manifest` form `"
                    head
                    "`; expected `none`, `default`, `(file \"...\")`, or `(structured ...)`"))]))]
        [_
          (Err
            "`link` field `windows-manifest` expects `none`, `default`, `(file \"...\")`, or `(structured ...)`")])]
    [_
      (Err
        "`link` field `windows-manifest` expects exactly one value: `none`, `default`, `(file \"...\")`, or `(structured ...)`")]))

;: Parse entries inside a `(link ...)` form, or a nested `(windows ...)` or
;: `(linux ...)` scope inside `(link ...)`. `scope` is 0 for top-level `link`,
;: 1 for nested `linux`, and 2 for nested `windows`.
(define (compiler-load-manifest-parse-link-entries
  [path : (& str)]
  [entries : (& program (Slice reader.SpannedSexpr))]
  [scope : i64]
  [acc : CompilerPkgLink]) : ResultCompilerPkgSpannedLink
  (let
    [out : CompilerPkgLink acc]
    (for [index (iterator.range 0 (length entries))]
      (let
        [entry : reader.SpannedSexpr (array-ref entries index)]
        (match (reader.spanned-sexpr-view entry)
          [(List (slice (Sym id _) & values) _)
            (let
              [key : String (compiler-load-symbol-text id)]
              (cond
                [(and
                  (= scope 0)
                  (or (string.eq (& key) "linux") (string.eq (& key) "windows")))
                  (when
                    (= (length values) 0)
                    (return
                      (Err
                        (compiler-load-manifest-setting-error
                          path
                          entry
                          (str_cat.str-cat
                            "`link` field `"
                            key
                            "` requires at least one entry")))))
                  (set!
                    out
                    (try
                      (compiler-load-manifest-parse-link-entries
                        path
                        values
                        (if (string.eq (& key) "linux")
                          1
                          2)
                        out)))]
                [(or
                  (string.eq (& key) "windows-resources")
                  (string.eq (& key) "windows-manifest"))
                  (when
                    (= scope 1)
                    (return
                      (Err
                        (compiler-load-manifest-setting-error
                          path
                          entry
                          (str_cat.str-cat
                            "`link` field `"
                            key
                            "` is only valid for Windows and cannot appear inside `(linux ...)`")))))
                  (if (string.eq (& key) "windows-resources")
                    (match (compiler-load-manifest-windows-resources
                      values
                      (& out.windows-resources))
                      [(Ok vec) (set! out.windows-resources vec)]
                      [(Err message)
                        (return
                          (Err
                            (compiler-load-manifest-setting-error
                              path
                              entry
                              message)))])
                    (match (compiler-load-manifest-windows-manifest
                      values
                      (& out.windows-manifest))
                      [(Ok mf) (set! out.windows-manifest mf)]
                      [(Err message)
                        (return
                          (Err
                            (compiler-load-manifest-setting-error
                              path
                              entry
                              message)))]))]
                [(!= scope 0)
                  (return
                    (Err
                      (compiler-load-manifest-setting-expected
                        path
                        entry
                        (str_cat.str-cat
                          "unknown `link` field `"
                          key
                          "` inside `"
                          (if (= scope 1)
                            "(linux ...)"
                            "(windows ...)")
                          "`")
                        (if (= scope 2)
                          "expected `windows-resources` or `windows-manifest`"
                          "Windows resource and manifest keys are only valid for Windows"))))]
                [else
                  (let
                    [parsed : fs.FsStringVector
                      (match (compiler-load-manifest-link-values
                        values
                        (string.copy (& key))
                        (fs.string-vector-new))
                        [(Ok list) list]
                        [(Err message)
                          (return
                            (Err
                              (compiler-load-manifest-setting-error
                                path
                                entry
                                message)))])]
                    (match (compiler-load-manifest-link-store
                      (& out)
                      (string.copy (& key))
                      (& parsed))
                      [(Ok next) (set! out next)]
                      [(Err message)
                        (return
                          (Err
                            (compiler-load-manifest-setting-expected
                              path
                              entry
                              message
                              (compiler-load-manifest-key-help
                                (& key)
                                "libraries search-paths args linux-libraries linux-search-paths linux-args windows-libraries windows-search-paths windows-args windows-resources windows-manifest"))))]))]))]
          [(List (slice _ & _) _)
            (return
              (Err
                (compiler-load-manifest-setting-error
                  path
                  entry
                  "`link` entries must start with a field name")))]
          [_
            (return
              (Err
                (compiler-load-manifest-setting-error
                  path
                  entry
                  "`link` entries must be lists like `(libraries \"...\")`")))])))
    (Ok out)))

(define (compiler-load-manifest-parse-link
  [path : (& str)]
  [entries : (& program (Slice reader.SpannedSexpr))]) : ResultCompilerPkgSpannedLink
  (compiler-load-manifest-parse-link-entries
    path
    entries
    0
    (compiler-pkg-link-empty)))

(define (compiler-load-manifest-default-entry [kind : CompilerPkgKind]) : String
  (match kind
    [(CompilerPkgKindBin) "src/main.tl"]
    [(CompilerPkgKindLib) "src/lib.tl"]))

(define (compiler-pkg-overrides-empty) : CompilerPkgOverrides
  (CompilerPkgOverrides
    (lint_decls.new)
    (svec.new)
    (svec.new)
    -1
    false
    false
    Sse2
    false))

(define (compiler-pkg-settings-empty) : CompilerPkgSettings
  (CompilerPkgSettings
    (target_cfg.compiler-target-cfg-host)
    false
    (compiler-pkg-overrides-empty)
    (compiler-pkg-overrides-empty)
    (compiler-pkg-overrides-empty)
    (compiler-pkg-overrides-empty)
    (compiler-pkg-overrides-empty)))

(define (compiler-pkg-graph-target
  [settings : (& CompilerPkgSettings)]
  [options : (& cli_option.CliCompileOptions)]) : target_cfg.CompilerTargetCfg
  (if (and settings.has-target (not options.has-target))
    (target_cfg.clone-compiler-target-cfg (& settings.target))
    (target_cfg.clone-compiler-target-cfg (& options.target))))

(defstruct ResolvedCompilerList
  (values svec.Vec)
  (origins config_origins.Vec))

(define (compiler-pkg-add-setting-list!
  [out : (&mut ResolvedCompilerList)]
  [seen : (&mut load_path_map.Map)]
  [values : (& svec.Vec)]
  [directory : (& str)]
  [paths : bool]
  [origin : ResolvedCompilerOrigin]) : unit
  (for [index (iterator.range 0 (svec.len values))]
    (let
      [value : String (svec.get values index "")]
      [item : String
        (if paths
          (cli_option.compiler-stdlib-root (& value) directory)
          value)]
      (unless
        (load_path_map.contains-borrowed? seen (& item))
        (load_path_map.insert-ref! seen (string.copy (& item)) 1)
        (svec.push-ref! (&mut out.values) item)
        (config_origins.push-ref! (&mut out.origins) origin)))))

(define (compiler-pkg-merge-setting-lists
  [cli : (& svec.Vec)]
  [specific : (& svec.Vec)]
  [project : (& svec.Vec)]
  [directory : (& str)]
  [invocation : (& cli_option.CompilerInvocationPaths)]
  [paths : bool]) : ResolvedCompilerList
  (let
    [seen : load_path_map.Map (load_path_map.with-capacity 8)]
    [out : ResolvedCompilerList
      (ResolvedCompilerList (svec.new) (config_origins.new))]
    (compiler-pkg-add-setting-list!
      (&mut out)
      (&mut seen)
      cli
      (& invocation.cwd)
      paths
      Invocation)
    (compiler-pkg-add-setting-list!
      (&mut out)
      (&mut seen)
      specific
      directory
      paths
      ManifestTarget)
    (compiler-pkg-add-setting-list!
      (&mut out)
      (&mut seen)
      project
      directory
      paths
      ManifestProject)
    (when
      (and paths (> (string.string-length (& invocation.stdlib-fallback)) 0))
      (let
        [fallback : svec.Vec (svec.new)]
        (svec.push-ref!
          (&mut fallback)
          (string.copy (& invocation.stdlib-fallback)))
        (compiler-pkg-add-setting-list!
          (&mut out)
          (&mut seen)
          (& fallback)
          (& invocation.cwd)
          true
          Environment)))
    out))

(define (compiler-pkg-enable-cfg-list
  [base : sym_i64_env.SymI64Env]
  [names : (& svec.Vec)]) : sym_i64_env.SymI64Env
  (let
    [out : sym_i64_env.SymI64Env base]
    (for [index (iterator.range 0 (svec.len names))]
      (set!
        out
        (cfg_core.compiler-cfg-enable out (& (svec.get names index "")))))
    out))

(define (compiler-pkg-enable-manifest-cfgs
  [settings : (& CompilerPkgSettings)]
  [target : target_cfg.CompilerTargetCfg]
  [base : sym_i64_env.SymI64Env]) : sym_i64_env.SymI64Env
  (let
    [project : sym_i64_env.SymI64Env
      (compiler-pkg-enable-cfg-list base (& settings.project.cfgs))]
    (match target
      [(Linux) (compiler-pkg-enable-cfg-list project (& settings.linux.cfgs))]
      [(Windows)
        (compiler-pkg-enable-cfg-list project (& settings.windows.cfgs))])))

(define (compiler-pkg-graph-cfgs
  [target : target_cfg.CompilerTargetCfg]
  [names : (& svec.Vec)]
  [debug : bool]) : sym_i64_env.SymI64Env
  (let
    [cfgs : sym_i64_env.SymI64Env
      (target_cfg.compiler-target-cfgs
        target
        (target_cfg.compiler-target-user-cfgs names))]
    [public : sym_i64_env.SymI64Env
      (cfg_core.compiler-cfg-remove-id
        cfgs
        (ci.intern-borrowed-explicit-arena "compiler-backtrace"))]
    (if debug
      (cfg_core.compiler-cfg-enable public "compiler-backtrace")
      public)))

(define (compiler-pkg-dependency-cfgs
  [settings : (& CompilerPkgSettings)]
  [target : target_cfg.CompilerTargetCfg]
  [profile : pkg_profile.PackageProfile]
  [base : sym_i64_env.SymI64Env]
  [disable-debug : bool]) : sym_i64_env.SymI64Env
  (let
    [cfgs : sym_i64_env.SymI64Env
      (compiler-pkg-enable-manifest-cfgs settings target base)]
    [debug : bool
      (match profile
        [(Dev) settings.dev.debug]
        [(Release) settings.release.debug])]
    (cond
      [disable-debug
        (cfg_core.compiler-cfg-remove-id
          cfgs
          (ci.intern-borrowed-explicit-arena "compiler-backtrace"))]
      [debug (cfg_core.compiler-cfg-enable cfgs "compiler-backtrace")]
      [else cfgs])))

(define (compiler-pkg-merge-stdlib-roots
  [settings : (& CompilerPkgSettings)]
  [directory : (& str)]
  [target : target_cfg.CompilerTargetCfg]
  [cli : (& svec.Vec)]
  [invocation : (& cli_option.CompilerInvocationPaths)]) : svec.Vec
  (let
    [manifest-dir : String
      (cli_option.compiler-invocation-path directory (& invocation.cwd))]
    [merged : ResolvedCompilerList
      (match target
        [(Linux)
          (compiler-pkg-merge-setting-lists
            cli
            (& settings.linux.stdlib-roots)
            (& settings.project.stdlib-roots)
            (& manifest-dir)
            invocation
            true)]
        [(Windows)
          (compiler-pkg-merge-setting-lists
            cli
            (& settings.windows.stdlib-roots)
            (& settings.project.stdlib-roots)
            (& manifest-dir)
            invocation
            true)])]
    merged.values))

(define (compiler-stdlib-drive-id [path : (& str)]) : i64
  (if (fs.path-drive-qualified? path)
    (let
      [drive : i64 (cast (string.string-ref path 0) : i64)]
      (if (and (>= drive 97) (<= drive 122))
        (- drive 32)
        drive))
    0))

(define (compiler-stdlib-volume-ordinal!
  [volumes : (&mut svec.Vec)]
  [drive : i64]) : i64
  (let
    [key : String (string.int->string drive)]
    [count : i64 (svec.len volumes)]
    (for [i (iterator.range 0 count)]
      (when (string.eq (svec.get volumes i "") key) (return i)))
    (svec.push-ref! volumes key)
    count))

(define (compiler-logical-stdlib-root
  [base : (& str)]
  [binding : (& str)]
  [volumes : (&mut svec.Vec)]) : String
  ;; Compare complete path components. A parent-relative spelling distinguishes
  ;; external sibling roots without putting the checkout prefix in the value.
  (let
    [path : String (compiler-load-root-prefix (& (fs.path-normalize binding)))]
    [drive : i64 (compiler-stdlib-drive-id (& path))]
    [i : i64
      (if (and (> drive 0) (= drive (compiler-stdlib-drive-id base)))
        2
        0)]
    [common : i64 0]
    (while (and
      (< i (string.string-length base))
      (< i (string.string-length (& path)))
      (= (string.string-ref base i) (string.string-ref (& path) i)))
      (when (= (string.string-ref base i) '/') (set! common (+ i 1)))
      (+= i 1))
    (if (= common 0)
      ;; Drive letters bind external volumes on this host. Preserve their
      ;; distinct roles and the path within each volume in the ordered value.
      ;; Normalized manifest-relative paths never start with "./".
      (let
        [ordinal : i64 (compiler-stdlib-volume-ordinal! volumes drive)]
        [start : i64
          (if (> drive 0)
            3
            1)]
        [end : i64 (- (string.string-length (& path)) 1)]
        (str_cat.str-cat
          "./volume-"
          (string.int->string ordinal)
          "/"
          (if (> end start)
            (string.substring (& path) start (- end start))
            "")))
      (let
        [prefix : String ""]
        (for [j (iterator.range common (string.string-length base))]
          (when
            (= (string.string-ref base j) '/')
            (set! prefix (str_cat.str-cat prefix "../"))))
        (fs.path-normalize
          (&
            (str_cat.str-cat
              prefix
              (string.substring
                (& path)
                common
                (- (string.string-length (& path)) common)))))))))

(define (compiler-logical-stdlib-roots
  [directory : (& str)]
  [bindings : (& svec.Vec)]) : svec.Vec
  (let
    [out : svec.Vec (svec.new)]
    [volumes : svec.Vec (svec.new)]
    (when (= (svec.len bindings) 0) (return out))
    (let
      [base : String
        (compiler-load-root-prefix (& (fs.path-normalize directory)))]
      (for [i (iterator.range 0 (svec.len bindings))]
        (svec.push-ref!
          (&mut out)
          (compiler-logical-stdlib-root
            (& base)
            (& (svec.get bindings i ""))
            (&mut volumes)))))
    out))

(define (compiler-pkg-resolve-config-profile
  [settings : (& CompilerPkgSettings)]
  [directory : (& str)]
  [target : target_cfg.CompilerTargetCfg]
  [target-origin : ResolvedCompilerOrigin]
  [options : (& cli_option.CliCompileOptions)]
  [profile : (& CompilerPkgOverrides)]) : ResolvedCompilerConfig
  (let
    [opt-level : i64
      (cond
        [options.has-opt-level options.opt-level]
        [(>= profile.opt-level 0) profile.opt-level]
        [else (pkg_profile.package-profile-opt-level (& options.profile))])]
    [backend-mode : cli_option.CliBackendMode
      (cond
        [options.has-backend-mode
          (cli_option.clone-cli-backend-mode (& options.backend-mode))]
        [profile.has-backend-mode
          (cli_option.clone-cli-backend-mode (& profile.backend-mode))]
        [else
          (cli_option.cli-compile-options-backend-mode Sse2 false opt-level)])]
    [manifest-dir : String
      (cli_option.compiler-invocation-path directory (& options.paths.cwd))]
    [roots : ResolvedCompilerList
      (match target
        [(Linux)
          (compiler-pkg-merge-setting-lists
            (& options.stdlib-roots)
            (& settings.linux.stdlib-roots)
            (& settings.project.stdlib-roots)
            (& manifest-dir)
            (& options.paths)
            true)]
        [(Windows)
          (compiler-pkg-merge-setting-lists
            (& options.stdlib-roots)
            (& settings.windows.stdlib-roots)
            (& settings.project.stdlib-roots)
            (& manifest-dir)
            (& options.paths)
            true)])]
    [cfgs : ResolvedCompilerList
      (match target
        [(Linux)
          (compiler-pkg-merge-setting-lists
            (& options.cfgs)
            (& settings.linux.cfgs)
            (& settings.project.cfgs)
            (& manifest-dir)
            (& options.paths)
            false)]
        [(Windows)
          (compiler-pkg-merge-setting-lists
            (& options.cfgs)
            (& settings.windows.cfgs)
            (& settings.project.cfgs)
            (& manifest-dir)
            (& options.paths)
            false)])]
    (ResolvedCompilerConfig
      (ResolvedCompilerValues
        target
        backend-mode
        opt-level
        (compiler-logical-stdlib-roots (& manifest-dir) (& roots.values))
        cfgs.values
        (if options.has-debug
          options.debug
          profile.debug)
        (pkg_profile.clone-package-profile (& options.profile)))
      roots.values
      (ResolvedCompilerOrigins
        manifest-dir
        target-origin
        (cond
          [options.has-backend-mode Invocation]
          [profile.has-backend-mode ManifestProfile]
          [else OptimizationDefault])
        (cond
          [options.has-opt-level Invocation]
          [(>= profile.opt-level 0) ManifestProfile]
          [else Builtin])
        roots.origins
        cfgs.origins
        (cond
          [options.has-debug Invocation]
          [profile.has-debug ManifestProfile]
          [else Builtin])
        (if options.has-profile
          Invocation
          Builtin)))))

(define (compiler-pkg-resolve-config
  [settings : (& CompilerPkgSettings)]
  [directory : (& str)]
  [target : target_cfg.CompilerTargetCfg]
  [target-origin : ResolvedCompilerOrigin]
  [options : (& cli_option.CliCompileOptions)]) : ResolvedCompilerConfig
  (match options.profile
    [(Dev)
      (compiler-pkg-resolve-config-profile
        settings
        directory
        target
        target-origin
        options
        (& settings.dev))]
    [(Release)
      (compiler-pkg-resolve-config-profile
        settings
        directory
        target
        target-origin
        options
        (& settings.release))]))

(define (compiler-pkg-resolve-root-config
  [settings : (& CompilerPkgSettings)]
  [directory : (& str)]
  [options : (& cli_option.CliCompileOptions)]) : ResolvedCompilerConfig
  (compiler-pkg-resolve-config
    settings
    directory
    (compiler-pkg-graph-target settings options)
    (cond
      [options.has-target Invocation]
      [settings.has-target ManifestProject]
      [else Builtin])
    options))

(define (compiler-pkg-resolve-dependency-config
  [settings : (& CompilerPkgSettings)]
  [directory : (& str)]
  [options : (& cli_option.CliCompileOptions)]) : ResolvedCompilerConfig
  (compiler-pkg-resolve-config
    settings
    directory
    (target_cfg.clone-compiler-target-cfg (& options.target))
    (if options.has-target
      Invocation
      GraphTarget)
    options))

;; An explicit source uses its command's default optimization level and
;; its invocation-relative search paths. The value schema is shared with
;; package mode, including the origin of every active root and cfg.
(define (compiler-resolve-source-config
  [options : (& cli_option.CliCompileOptions)]) : ResolvedCompilerConfig
  (let
    [seen-roots : load_path_map.Map (load_path_map.with-capacity 8)]
    [seen-cfgs : load_path_map.Map (load_path_map.with-capacity 8)]
    [roots : ResolvedCompilerList
      (ResolvedCompilerList (svec.new) (config_origins.new))]
    [cfgs : ResolvedCompilerList
      (ResolvedCompilerList (svec.new) (config_origins.new))]
    (compiler-pkg-add-setting-list!
      (&mut roots)
      (&mut seen-roots)
      (& options.stdlib-roots)
      (& options.paths.cwd)
      true
      Invocation)
    (compiler-pkg-add-setting-list!
      (&mut cfgs)
      (&mut seen-cfgs)
      (& options.cfgs)
      ""
      false
      Invocation)
    (let
      [fallback : String (string.copy (& options.paths.stdlib-fallback))]
      (when
        (and
          (> (string.string-length (& fallback)) 0)
          (not (svec.contains? (& roots.values) (& fallback))))
        (svec.push-ref! (&mut roots.values) fallback)
        (config_origins.push-ref! (&mut roots.origins) Environment)))
    (ResolvedCompilerConfig
      (ResolvedCompilerValues
        (target_cfg.clone-compiler-target-cfg (& options.target))
        (cli_option.cli-compile-options-backend-mode
          (cli_option.clone-cli-backend-mode (& options.backend-mode))
          options.has-backend-mode
          options.opt-level)
        options.opt-level
        (compiler-logical-stdlib-roots (& options.paths.cwd) (& roots.values))
        cfgs.values
        options.debug
        (pkg_profile.clone-package-profile (& options.profile)))
      roots.values
      (ResolvedCompilerOrigins
        ""
        (if options.has-target
          Invocation
          Builtin)
        (if options.has-backend-mode
          Invocation
          OptimizationDefault)
        (if options.has-opt-level
          Invocation
          Builtin)
        roots.origins
        cfgs.origins
        (if options.has-debug
          Invocation
          Builtin)
        (if options.has-profile
          Invocation
          Builtin)))))

(define (compiler-load-manifest-diagnostic-from-span
  [kind : cdiag.CompilerPackageKind]
  [path : String]
  [span : token.SourceSpan]
  [message : String])
  (:cold) : cdiag.CompilerDiagnostic
  (cdiag.compiler-diagnostic-package
    kind
    (cdiag.compiler-diagnostic-from-span path span message)))

(define (compiler-load-manifest-setting-error
  [path : (& str)]
  [field : reader.SpannedSexpr]
  [message : String]) : (Box cdiag.CompilerDiagnostic)
  (box
    (compiler-load-manifest-diagnostic-from-span
      ManifestValidation
      (string.copy path)
      (reader.spanned-sexpr-span field)
      message)))

(define (compiler-load-manifest-setting-expected
  [path : (& str)]
  [field : reader.SpannedSexpr]
  [message : String]
  [help : String]) : (Box cdiag.CompilerDiagnostic)
  (let
    [diag : cdiag.CompilerDiagnostic
      (compiler-load-manifest-diagnostic-from-span
        ManifestValidation
        (string.copy path)
        (reader.spanned-sexpr-span field)
        message)]
    (box (cdiag.compiler-diagnostic-with-help (& diag) help))))

(define (compiler-load-manifest-setting-duplicate
  [path : (& str)]
  [field : reader.SpannedSexpr]
  [key : String]) : (Box cdiag.CompilerDiagnostic)
  (compiler-load-manifest-setting-error
    path
    field
    (str_cat.str-cat "duplicate manifest field `" key "`")))

;; A single insertion, deletion, substitution, or adjacent transposition.
(define (compiler-load-manifest-near-key? [left : (& str)] [right : (& str)]) : bool
  (let
    [n : i64 (string.string-length left)]
    [m : i64 (string.string-length right)]
    (when (> n m) (return (compiler-load-manifest-near-key? right left)))
    (when (> (- m n) 1) (return false))
    (let
      [first : i64 0]
      (while (and
        (< first n)
        (= (string.string-ref left first) (string.string-ref right first)))
        (+= first 1))
      (cond
        [(= first n) (= (- m n) 1)]
        [(= m (+ n 1))
          (string.is-string-prefix-at
            right
            (& (string.substring left first (- n first)))
            (+ first 1))]
        [(string.is-string-prefix-at
            right
            (& (string.substring left (+ first 1) (- n (+ first 1))))
            (+ first 1))
          true]
        [else
          (and
            (< (+ first 1) n)
            (=
              (string.string-ref left first)
              (string.string-ref right (+ first 1)))
            (=
              (string.string-ref left (+ first 1))
              (string.string-ref right first))
            (string.is-string-prefix-at
              right
              (& (string.substring left (+ first 2) (- n (+ first 2))))
              (+ first 2)))]))))

(define (compiler-load-manifest-key-help [key : (& str)] [allowed : (& str)]) : String
  (let
    [index : i64 0]
    [count : i64 (string.string-length allowed)]
    (while (< index count)
      (let
        [space : i64 (string.index-of-byte allowed index (cast ' ' : u8))]
        [end : i64
          (if (< space 0)
            count
            space)]
        [candidate : String (string.substring allowed index (- end index))]
        (when
          (compiler-load-manifest-near-key? key (& candidate))
          (return (str_cat.str-cat "did you mean `" candidate "`?")))
        (set! index (+ end 1))))
    (str_cat.str-cat "expected one of: " (string.copy allowed))))

(define (compiler-load-manifest-unknown-field
  [path : (& str)]
  [field : reader.SpannedSexpr]
  [key : String]
  [allowed : String]) : (Box cdiag.CompilerDiagnostic)
  (let
    [help : String (compiler-load-manifest-key-help (& key) (& allowed))]
    (compiler-load-manifest-setting-expected
      path
      field
      (str_cat.str-cat "unknown manifest field `" key "`")
      help)))

(define (compiler-load-manifest-target-value
  [value : reader.SpannedSexpr]
  [path : (& str)]) : ResultCompilerPkgTarget
  (match (reader.spanned-sexpr-view value)
    [(Sym id _)
      (let
        [name : String (compiler-load-symbol-text id)]
        (cond
          [(string.eq name "linux-x86_64") (Ok Linux)]
          [(string.eq name "windows-x86_64") (Ok Windows)]
          [else
            (Err
              (compiler-load-manifest-setting-expected
                path
                value
                (str_cat.str-cat
                  "unknown manifest target `"
                  (string.copy (& name))
                  "`")
                (compiler-load-manifest-key-help
                  (& name)
                  "linux-x86_64 windows-x86_64")))]))]
    [_
      (Err
        (compiler-load-manifest-setting-error
          path
          value
          "manifest target must be a symbol"))]))

(define (compiler-load-manifest-setting-list
  [path : (& str)]
  [field : reader.SpannedSexpr]
  [values : (& program (Slice reader.SpannedSexpr))]
  [key : (& str)]) : ResultCompilerPkgStringList
  (let
    [is-cfg : bool (string.eq key "cfg")]
    [out : svec.Vec (svec.new)]
    (when
      (= (length values) 0)
      (return
        (Err
          (compiler-load-manifest-setting-error
            path
            field
            (str_cat.str-cat
              "manifest field `"
              (string.copy key)
              "` requires a value")))))
    (for [index (iterator.range 0 (length values))]
      (let
        [value : reader.SpannedSexpr (array-ref values index)]
        (match (reader.spanned-sexpr-view value)
          [(Str id _)
            (let
              [text : String (compiler-load-manifest-owned-intern-text id)]
              (when
                (string.eq text "")
                (return
                  (Err
                    (compiler-load-manifest-setting-error
                      path
                      value
                      (str_cat.str-cat
                        "manifest field `"
                        (string.copy key)
                        "` values must not be empty")))))
              (when
                (and
                  is-cfg
                  (or
                    (string.eq text "compiler-backtrace")
                    (target_cfg.compiler-target-derived-cfg? (& text))))
                (return
                  (Err
                    (compiler-load-manifest-setting-expected
                      path
                      value
                      (str_cat.str-cat
                        "manifest cfg `"
                        text
                        "` conflicts with target selection")
                      "select a target with the target field or --target"))))
              (svec.push-ref! (&mut out) text))]
          [_
            (return
              (Err
                (compiler-load-manifest-setting-error
                  path
                  value
                  (str_cat.str-cat
                    "manifest field `"
                    (string.copy key)
                    "` values must be strings"))))])))
    (Ok out)))

(define (compiler-load-manifest-project-option!
  [path : (& str)]
  [field : reader.SpannedSexpr]
  [values : (& program (Slice reader.SpannedSexpr))]
  [key : (& str)]
  [out : (&mut CompilerPkgOverrides)]) : ResultCompilerPkgField
  (let
    [is-cfg : bool (string.eq key "cfg")]
    (when
      (>
        (if is-cfg
          (svec.len (& out.cfgs))
          (svec.len (& out.stdlib-roots)))
        0)
      (return
        (Err
          (compiler-load-manifest-setting-duplicate
            path
            field
            (string.copy key)))))
    (let
      [items (try (compiler-load-manifest-setting-list path field values key))]
      (if is-cfg
        (set! out.cfgs items)
        (set! out.stdlib-roots items)))
    (Ok)))

(define (compiler-load-manifest-opt-level [value : reader.SpannedSexpr]) : i64
  (match (reader.spanned-sexpr-view value)
    [(Int level _ _)
      (if (and (>= level 0) (<= level 2))
        level
        -1)]
    [(Sym id _)
      (if (string.eq (compiler-load-symbol-text id) "s")
        3
        -1)]
    [_ -1]))

(define (compiler-load-manifest-profile-option!
  [path : (& str)]
  [field : reader.SpannedSexpr]
  [values : (& program (Slice reader.SpannedSexpr))]
  [key : (& str)]
  [out : (&mut CompilerPkgOverrides)]) : ResultCompilerPkgField
  (let
    [present : bool
      (cond
        [(string.eq key "opt-level") (>= out.opt-level 0)]
        [(string.eq key "debug") out.has-debug]
        [else out.has-backend-mode])]
    (when
      present
      (return
        (Err
          (compiler-load-manifest-setting-duplicate
            path
            field
            (string.copy key)))))
    (match values
      [(slice value)
        (cond
          [(string.eq key "opt-level")
            (let
              [level : i64 (compiler-load-manifest-opt-level value)]
              (when
                (< level 0)
                (return
                  (Err
                    (compiler-load-manifest-setting-error
                      path
                      value
                      "manifest opt-level must be 0, 1, 2, or s"))))
              (set! out.opt-level level))]
          [(string.eq key "debug")
            (match (reader.spanned-sexpr-view value)
              [(Sym id _)
                (let
                  [name : String (compiler-load-symbol-text id)]
                  (unless
                    (or (string.eq name "true") (string.eq name "false"))
                    (return
                      (Err
                        (compiler-load-manifest-setting-error
                          path
                          value
                          "manifest debug must be true or false"))))
                  (set! out.debug (string.eq name "true"))
                  (set! out.has-debug true))]
              [_
                (return
                  (Err
                    (compiler-load-manifest-setting-error
                      path
                      value
                      "manifest debug must be true or false")))])]
          [else
            (let
              [mode : String
                (match (reader.spanned-sexpr-view value)
                  [(Sym id _) (compiler-load-symbol-text id)]
                  [_ ""])]
              (match (cli_option.cli-option-backend-mode mode)
                [(Ok backend)
                  (set! out.backend-mode backend)
                  (set! out.has-backend-mode true)]
                [(Err _)
                  (return
                    (Err
                      (compiler-load-manifest-setting-error
                        path
                        value
                        "manifest backend-mode must be scalar, sse2, avx2, or avx512")))]))])
        (Ok)]
      [_
        (Err
          (compiler-load-manifest-setting-error
            path
            field
            (str_cat.str-cat
              "manifest field `"
              (string.copy key)
              "` takes a single value")))])))

(define (compiler-load-manifest-lint!
  [path : (& str)]
  [fields : (& (Slice reader.SpannedSexpr))]
  [out : (&mut CompilerPkgOverrides)]) : ResultCompilerPkgField
  (for [i (iterator.range 0 (length fields))]
    (let
      [field : reader.SpannedSexpr (array-ref fields i)]
      [decl : lint_schema.LintDeclaration
        (match (reader.spanned-sexpr-view field)
          [(List (slice (Sym key _) (Sym subject _) value) _)
            (let
              [kind : String (compiler-load-symbol-text key)]
              [name : String (compiler-load-manifest-owned-syntax-text subject)]
              (cond
                [(string.eq kind "baseline")
                  (let
                    [mode : lint_schema.BaselineMode
                      (cond
                        [(string.eq name "check") Check]
                        [(string.eq name "ratchet") Ratchet]
                        [(string.eq name "generate") Generate]
                        [else
                          (return
                            (Err
                              (compiler-load-manifest-setting-error
                                path
                                field
                                "expected baseline check, ratchet or generate with a path")))])]
                    (match (reader.spanned-sexpr-view value)
                      [(Str id _)
                        (let
                          [logical : String
                            (compiler-load-manifest-owned-intern-text id)]
                          (when
                            (string.eq logical "")
                            (return
                              (Err
                                (compiler-load-manifest-setting-error
                                  path
                                  value
                                  "empty lint baseline path"))))
                          (Baseline mode logical))]
                      [_
                        (return
                          (Err
                            (compiler-load-manifest-setting-error
                              path
                              value
                              "lint baseline path must be a string")))]))]
                [(or (string.eq kind "rule") (string.eq kind "group"))
                  (let
                    [text : String
                      (match (reader.spanned-sexpr-view value)
                        [(Sym id _) (compiler-load-symbol-text id)]
                        [_ ""])]
                    [level : lint_core.LintLevel
                      (cond
                        [(string.eq text "allow") Allow]
                        [(string.eq text "warn") Warn]
                        [(string.eq text "deny") Deny]
                        [(string.eq text "forbid") Forbid]
                        [else
                          (return
                            (Err
                              (compiler-load-manifest-setting-error
                                path
                                value
                                "lint level must be allow, warn, deny or forbid")))])]
                    (if (string.eq kind "rule")
                      (Rule name level)
                      (Group name level)))]
                [else
                  (return
                    (Err
                      (compiler-load-manifest-setting-error
                        path
                        field
                        "unknown lint declaration")))]))]
          [(List (slice (Sym key _) (Sym mode _)) _)
            (if (and
              (string.eq (compiler-load-symbol-text key) "baseline")
              (string.eq (compiler-load-symbol-text mode) "disabled"))
              (Baseline Disabled "")
              (return
                (Err
                  (compiler-load-manifest-setting-error
                    path
                    field
                    "lint declaration requires a value"))))]
          [_
            (return
              (Err
                (compiler-load-manifest-setting-error
                  path
                  field
                  "invalid lint declaration")))])]
      (lint_decls.push-ref!
        (&mut out.lint)
        (lint_schema.SpannedLintDeclaration
          decl
          (string.copy path)
          (reader.spanned-sexpr-span field)))))
  (Ok))

(define (compiler-load-manifest-scoped-overrides
  [path : (& str)]
  [fields : (& program (Slice reader.SpannedSexpr))]
  [profile : bool]) : ResultCompilerPkgOverrides
  (let
    [out : CompilerPkgOverrides (compiler-pkg-overrides-empty)]
    (for [index (iterator.range 0 (length fields))]
      (let
        [field : reader.SpannedSexpr (array-ref fields index)]
        (match (reader.spanned-sexpr-view field)
          [(List (slice (Sym id _) & values) _)
            (let
              [key : String (compiler-load-symbol-text id)]
              (cond
                [(string.eq key "lint")
                  (try (compiler-load-manifest-lint! path values (&mut out)))]
                [(and
                    profile
                    (or
                      (string.eq key "opt-level")
                      (string.eq key "debug")
                      (string.eq key "backend-mode")))
                  (try
                    (compiler-load-manifest-profile-option!
                      path
                      field
                      values
                      (& key)
                      (&mut out)))]
                [(and
                    (not profile)
                    (or (string.eq key "cfg") (string.eq key "stdlib-root")))
                  (try
                    (compiler-load-manifest-project-option!
                      path
                      field
                      values
                      (& key)
                      (&mut out)))]
                [else
                  (return
                    (Err
                      (compiler-load-manifest-unknown-field
                        path
                        field
                        key
                        (if profile
                          "opt-level debug backend-mode lint"
                          "cfg stdlib-root lint"))))]))]
          [_
            (return
              (Err
                (compiler-load-manifest-setting-error
                  path
                  field
                  "manifest section fields must be named lists")))])))
    (Ok out)))

(defenum ResultCompilerPkgSettings
  (:must-use)
  (Ok CompilerPkgSettings)
  (Err (Box cdiag.CompilerDiagnostic)))

(define (compiler-load-manifest-section
  [path : (& str)]
  [field : reader.SpannedSexpr]
  [values : (& program (Slice reader.SpannedSexpr))]
  [profile : bool]
  [seen : (&mut (Array bool 4))]
  [settings : CompilerPkgSettings]) : ResultCompilerPkgSettings
  (match values
    [(slice selector & fields)
      (let
        [scope : i64
          (if profile
            (match (reader.spanned-sexpr-view selector)
              [(Sym id _)
                (let
                  [name : String (compiler-load-symbol-text id)]
                  (cond
                    [(string.eq name "dev") 0]
                    [(string.eq name "release") 1]
                    [else -1]))]
              [_ -1])
            (match (try (compiler-load-manifest-target-value selector path))
              [(Linux) 2]
              [(Windows) 3]))]
        (when
          (< scope 0)
          (return
            (Err
              (compiler-load-manifest-setting-expected
                path
                selector
                "invalid manifest profile"
                "use dev or release"))))
        (when
          (array-ref seen scope)
          (return
            (Err
              (compiler-load-manifest-setting-error
                path
                field
                (if profile
                  "duplicate manifest profile section"
                  "duplicate manifest target-settings section")))))
        (let
          [overrides
            (try (compiler-load-manifest-scoped-overrides path fields profile))]
          [out : CompilerPkgSettings settings]
          (set! (array-ref seen scope) true)
          (cond
            [(= scope 0) (set! out.dev overrides)]
            [(= scope 1) (set! out.release overrides)]
            [(= scope 2) (set! out.linux overrides)]
            [else (set! out.windows overrides)])
          (Ok out)))]
    [_
      (Err
        (compiler-load-manifest-setting-error
          path
          field
          "manifest section requires a selector"))]))

(define (compiler-load-manifest-with-kind
  [manifest : CompilerPkgManifest]
  [kind : CompilerPkgKind]) : CompilerPkgManifest
  (let
    [out : CompilerPkgManifest manifest]
    (set! out.kind kind)
    (set! out.entry (compiler-load-manifest-default-entry kind))
    out))

(define (compiler-load-manifest-basic-field
  [path : (& str)]
  [field : reader.SpannedSexpr]
  [values : (& program (Slice reader.SpannedSexpr))]
  [key : (& str)]
  [manifest : CompilerPkgManifest]) : ResultCompilerPkgManifestDiagnostic
  (let
    [out : CompilerPkgManifest manifest]
    (cond
      [(string.eq key "dependencies")
        (set! out.deps (try (compiler-load-manifest-parse-deps path values)))]
      [(string.eq key "link")
        (set! out.link (try (compiler-load-manifest-parse-link path values)))]
      [(string.eq key "kind")
        (match (compiler-load-manifest-kind-value values)
          [(Ok kind) (set! out.kind kind)]
          [(Err message)
            (return
              (Err (compiler-load-manifest-setting-error path field message)))])]
      [else
        (let
          [value : String
            (match (compiler-load-manifest-string-value
              values
              (string.copy key))
              [(Ok text) text]
              [(Err message)
                (return
                  (Err
                    (compiler-load-manifest-setting-error path field message)))])]
          (when
            (string.eq value "")
            (return
              (Err
                (compiler-load-manifest-setting-error
                  path
                  field
                  (str_cat.str-cat
                    "manifest field `"
                    (string.copy key)
                    "` must not be empty")))))
          (cond
            [(string.eq key "name")
              (unless
                (compiler-load-package-token-valid? (& value))
                (return
                  (Err
                    (compiler-load-manifest-setting-error
                      path
                      field
                      "manifest field `name` may only contain ASCII letters, digits, '-' and '_'"))))
              (set! out.name value)]
            [(string.eq key "version") (set! out.version value)]
            [else
              (unless
                (compiler-load-normal-relative-entry? (& value))
                (return
                  (Err
                    (compiler-load-manifest-setting-error
                      path
                      field
                      "manifest field `entry` must be a normal relative path below the manifest directory"))))
              (set! out.entry value)]))])
    (Ok out)))

(define (compiler-load-manifest-fields
  [path : (& str)]
  [form : reader.SpannedSexpr]
  [fields : (& program (Slice reader.SpannedSexpr))]) : ResultCompilerPkgManifestDiagnostic
  (let
    [out : CompilerPkgManifest
      (CompilerPkgManifest
        ""
        ""
        (CompilerPkgKindBin)
        ""
        (compiler-pkg-deps-empty)
        (compiler-pkg-link-empty)
        (compiler-pkg-settings-empty)
        ""
        ""
        ""
        (compiler-pkg-unread-lock))]
    [seen : (Array bool 6) (make-array bool 6)]
    [scopes : (Array bool 4) (make-array bool 4)]
    (for [index (iterator.range 0 (length fields))]
      (let
        [field : reader.SpannedSexpr (array-ref fields index)]
        (match (reader.spanned-sexpr-view field)
          [(List (slice (Sym id _) & values) _)
            (let
              [key : String (compiler-load-symbol-text id)]
              (cond
                [(or
                    (string.eq key "profile")
                    (string.eq key "target-settings"))
                  (set!
                    out.settings
                    (try
                      (compiler-load-manifest-section
                        path
                        field
                        values
                        (string.eq key "profile")
                        (&mut scopes)
                        out.settings)))]
                [(string.eq key "lint")
                  (try
                    (compiler-load-manifest-lint!
                      path
                      values
                      (&mut out.settings.project)))]
                [(string.eq key "target")
                  (when
                    out.settings.has-target
                    (return
                      (Err
                        (compiler-load-manifest-setting-duplicate
                          path
                          field
                          key))))
                  (match values
                    [(slice value)
                      (set!
                        out.settings.target
                        (try (compiler-load-manifest-target-value value path)))
                      (set! out.settings.has-target true)]
                    [_
                      (return
                        (Err
                          (compiler-load-manifest-setting-error
                            path
                            field
                            "manifest field `target` takes a single value")))])]
                [(or (string.eq key "cfg") (string.eq key "stdlib-root"))
                  (try
                    (compiler-load-manifest-project-option!
                      path
                      field
                      values
                      (& key)
                      (&mut out.settings.project)))]
                [else
                  (let
                    [slot : i64
                      (cond
                        [(string.eq key "name") 0]
                        [(string.eq key "version") 1]
                        [(string.eq key "kind") 2]
                        [(string.eq key "entry") 3]
                        [(string.eq key "dependencies") 4]
                        [(string.eq key "link") 5]
                        [else -1])]
                    (when
                      (< slot 0)
                      (return
                        (Err
                          (compiler-load-manifest-unknown-field
                            path
                            field
                            key
                            "name version kind entry dependencies link target cfg stdlib-root profile target-settings lint"))))
                    (when
                      (array-ref seen slot)
                      (return
                        (Err
                          (compiler-load-manifest-setting-duplicate
                            path
                            field
                            key))))
                    (set!
                      out
                      (try
                        (compiler-load-manifest-basic-field
                          path
                          field
                          values
                          (& key)
                          out)))
                    (set! (array-ref seen slot) true))]))]
          [(List (slice _ & _) _)
            (return
              (Err
                (compiler-load-manifest-setting-error
                  path
                  field
                  "package fields must start with a field name")))]
          [_
            (return
              (Err
                (compiler-load-manifest-setting-error
                  path
                  field
                  "package fields must be lists like `(name \"...\")`")))])))
    (cond
      [(not (array-ref seen 0))
        (Err
          (compiler-load-manifest-setting-error
            path
            form
            "manifest missing required field `name`"))]
      [(not (array-ref seen 1))
        (Err
          (compiler-load-manifest-setting-error
            path
            form
            "manifest missing required field `version`"))]
      [else
        (unless
          (array-ref seen 3)
          (set! out.entry (compiler-load-manifest-default-entry out.kind)))
        (Ok out)])))

(define (compiler-load-manifest-form-error
  [path : String]
  [form : reader.SpannedSexpr]
  [message : String])
  (:cold) : (Box cdiag.CompilerDiagnostic)
  (box
    (compiler-load-manifest-diagnostic-from-span
      ManifestSyntax
      path
      (reader.spanned-sexpr-span form)
      message)))

(define (compiler-load-manifest-from-form
  [path : (& str)]
  [form : reader.SpannedSexpr]) : ResultCompilerPkgManifestDiagnostic
  (match (reader.spanned-sexpr-view form)
    [(List (slice (Sym id _) & fields) _)
      (let
        [name : String (compiler-load-symbol-text id)]
        (if (string.eq name "package")
          (compiler-load-manifest-fields path form fields)
          (Err
            (compiler-load-manifest-form-error
              (string.copy path)
              form
              (str_cat.str-cat "expected `package` form, got `" name "`")))))]
    [(List (slice _ & _) _)
      (Err
        (compiler-load-manifest-form-error
          (string.copy path)
          form
          "manifest must start with `package`"))]
    [_
      (Err
        (compiler-load-manifest-form-error
          (string.copy path)
          form
          "manifest must be a `(package ...)` form"))]))

(defenum CompilerLoadMaybeManifestField
  (NoField)
  (Field reader.SpannedSexpr))

(define (compiler-load-manifest-find-field-in
  [fields : (& program (Slice reader.SpannedSexpr))]
  [target : (& str)]) : CompilerLoadMaybeManifestField
  (for [index (iterator.range 0 (length fields))]
    (let
      [field : reader.SpannedSexpr (array-ref fields index)]
      (match (reader.spanned-sexpr-view field)
        [(List (slice (Sym name _) & _) _)
          (when
            (string.eq (compiler-load-symbol-text name) target)
            (return (Field field)))]
        [_ unit])))
  (NoField))

(define (compiler-load-manifest-find-field
  [form : reader.SpannedSexpr]
  [target : (& str)]) : CompilerLoadMaybeManifestField
  (match (reader.spanned-sexpr-view form)
    [(List (slice (Sym name _) & fields) _)
      (if (string.eq (compiler-load-symbol-text name) "package")
        (compiler-load-manifest-find-field-in fields target)
        (NoField))]
    [_ (NoField)]))

(define (compiler-load-manifest-form-has-field?
  [form : reader.SpannedSexpr]
  [target : (& target str)]) : bool
  (match (compiler-load-manifest-find-field form target)
    [(Field _) true]
    [(NoField) false]))

(define (compiler-load-manifest-needs-kind-inference?
  [form : reader.SpannedSexpr]) : bool
  (and
    (not (compiler-load-manifest-form-has-field? form "kind"))
    (not (compiler-load-manifest-form-has-field? form "entry"))))

(define (compiler-load-manifest-convention-path
  [manifest-path : (& manifest-path str)]
  [relative : String]) : String
  (compiler-load-join-root-path (compiler-load-dirname manifest-path) relative))

(define (compiler-load-manifest-infer-kind-from-files [manifest-path : (& str)]) : ResultCompilerPkgKind
  (let
    [has-main : bool
      (io.file-exists?
        (compiler-load-manifest-convention-path manifest-path "src/main.tl"))]
    [has-lib : bool
      (io.file-exists?
        (compiler-load-manifest-convention-path manifest-path "src/lib.tl"))]
    (cond
      [(and has-main (not has-lib)) (Ok (CompilerPkgKindBin))]
      [(and has-lib (not has-main)) (Ok (CompilerPkgKindLib))]
      [(and has-main has-lib)
        (Err
          "manifest omits `kind` and `entry`, but both `src/main.tl` and `src/lib.tl` exist; add explicit `kind` or `entry`")]
      [else
        (Err
          "manifest omits `kind` and `entry`, but neither `src/main.tl` nor `src/lib.tl` exists; add `kind` and `entry` or create a conventional entry file")])))

;: Preserve the legacy `manifest: ...` syntax-error message while attaching the
;: reader span to the source-facing diagnostic result.
(define (compiler-load-manifest-source-error-diagnostic
  [path : String]
  [err : (& token.SourceError)])
  (:cold) : cdiag.CompilerDiagnostic
  (compiler-load-manifest-diagnostic-from-span
    ManifestSyntax
    path
    (token.SourceSpan
      err.span.start-line
      err.span.start-col
      err.span.end-line
      err.span.end-col)
    (str_cat.str-cat "manifest: " (string.copy (& err.message)))))

(define (compiler-load-manifest-validation-diagnostic
  [path : String]
  [form : reader.SpannedSexpr]
  [message : String])
  (:cold) : cdiag.CompilerDiagnostic
  (compiler-load-manifest-diagnostic-from-span
    ManifestValidation
    path
    (reader.spanned-sexpr-span form)
    message))

(define (compiler-load-manifest-rev-error
  [path : String]
  [alias : ci.InternSyntaxId]
  [span : token.SourceSpan])
  (:cold) : ResultCompilerPkgManifestDiagnostic
  (Err
    (box
      (compiler-load-manifest-diagnostic-from-span
        DependencyPolicy
        path
        span
        (str_cat.str-cat
          "manifest dependency `"
          (compiler-load-symbol-text alias)
          "` rev must be a full lowercase hexadecimal object ID (40 or 64 digits); use tag/branch or the full object ID")))))

;; This runs only after structural parsing and the library-dependency rule.
;; Keep the pin's source span instead of reporting the whole manifest.
(define (compiler-load-manifest-validate-rev-entries
  [path : String]
  [entries : (& program (Slice reader.SpannedSexpr))]
  [manifest : CompilerPkgManifest]) : ResultCompilerPkgManifestDiagnostic
  (match entries
    [(slice entry & rest)
      (match (reader.spanned-sexpr-view entry)
        [(List (slice (Sym alias _) source & _) _)
          (match (reader.spanned-sexpr-view source)
            [(Str value span)
              (let
                [text : String (ci.intern-id-str value)]
                (when
                  (compiler-load-string-prefix-at?
                    (& text)
                    (& git_remote.package-dep-github-prefix)
                    0)
                  (let
                    [hash : i64
                      (string.index-of-byte (& text) 0 (cast '#' : u8))]
                    (when
                      (and
                        (>= hash 0)
                        (compiler-load-string-prefix-at? (& text) "#rev=" hash)
                        (not
                          (package_cache_core.package-cache-canonical-commit?
                            (&
                              (string.substring
                                (& text)
                                (+ hash 5)
                                (- (string.string-length (& text)) (+ hash 5)))))))
                      (return
                        (compiler-load-manifest-rev-error path alias span))))))]
            [(List (slice (Sym head _) (Str _ _) pin & _) _)
              (let
                [head-name : String (compiler-load-symbol-text head)]
                (when
                  (or
                    (string.eq (& head-name) "github")
                    (string.eq (& head-name) "git"))
                  (match (reader.spanned-sexpr-view pin)
                    [(List (slice (Sym kind _) (Str value _)) span)
                      (when
                        (and
                          (string.eq (compiler-load-symbol-text kind) "rev")
                          (not
                            (package_cache_core.package-cache-canonical-commit?
                              (& (ci.intern-id-str value)))))
                        (return
                          (compiler-load-manifest-rev-error path alias span)))]
                    [_ unit])))]
            [_ unit])]
        [_ unit])
      (compiler-load-manifest-validate-rev-entries path rest manifest)]
    [_ (Ok manifest)]))

(define (compiler-load-manifest-validate-rev-fields
  [path : String]
  [fields : reader.SpannedSexpr]
  [manifest : CompilerPkgManifest]) : ResultCompilerPkgManifestDiagnostic
  (match (reader.spanned-sexpr-view fields)
    [(List (slice field & _) _)
      (match (reader.spanned-sexpr-view field)
        [(List (slice (Sym name _) & entries) _)
          (when
            (string.eq (compiler-load-symbol-text name) "dependencies")
            (return
              (compiler-load-manifest-validate-rev-entries
                path
                entries
                manifest)))]
        [_ unit])
      (compiler-load-manifest-validate-rev-fields
        path
        (reader.spanned-sexpr-drop fields 1)
        manifest)]
    [_ (Ok manifest)]))

(define (compiler-load-parse-manifest-form
  [path : String]
  [form : reader.SpannedSexpr]
  [infer-kind : bool]) : ResultCompilerPkgManifestDiagnostic
  (let
    [manifest (try (compiler-load-manifest-from-form (& path) form))]
    (if (and infer-kind (compiler-load-manifest-needs-kind-inference? form))
      (match (compiler-load-manifest-infer-kind-from-files (& path))
        [(Ok kind)
          (compiler-load-manifest-validate-rev-fields
            path
            (reader.spanned-sexpr-drop form 1)
            (compiler-load-manifest-with-kind manifest kind))]
        [(Err message)
          (Err
            (box
              (compiler-load-manifest-validation-diagnostic path form message)))])
      (compiler-load-manifest-validate-rev-fields
        path
        (reader.spanned-sexpr-drop form 1)
        manifest))))

(define (compiler-load-parse-manifest-source
  [path : String]
  [source : (& str)]
  [infer-kind : bool]) : ResultCompilerPkgManifestDiagnostic
  (let
    [mark : i64 (reader.sp-node-pool-len)]
    [result : ResultCompilerPkgManifestDiagnostic
      (match (lexer.spanned-result source)
        [(Err err)
          (Err
            (box
              (compiler-load-manifest-source-error-diagnostic
                (string.copy (& path))
                (& err))))]
        [(Ok toks)
          (match (reader.spanned-result (& toks))
            [(Err err)
              (Err
                (box
                  (compiler-load-manifest-source-error-diagnostic
                    (string.copy (& path))
                    (& err))))]
            [(Ok form)
              (compiler-load-parse-manifest-form
                (string.copy (& path))
                form
                infer-kind)])])]
    (reader.sp-node-pool-truncate! mark)
    (match result
      [(Ok manifest)
        (match (manifest_sha256.digest (byte_buf.str-as-bytes source))
          [(Sha256FinalizeOk digest)
            (set! manifest.source-digest (manifest_sha256.to-hex (& digest)))
            (set! manifest.source-text (string.copy source))
            (Ok manifest)]
          [(Sha256FinalizeErr _)
            (Err
              (box
                (cdiag.compiler-diagnostic-package-at-start
                  ManifestRead
                  path
                  "cannot hash package manifest")))])]
      [(Err diag) (Err diag)])))

(define (compiler-load-parse-manifest-diagnostic
  [path : String]
  [source : (& str)]) : ResultCompilerPkgManifestDiagnostic
  (compiler-load-parse-manifest-source path source false))

(define (compiler-load-validate-package-edit [path : String] [text : String])
  (:cold) : package_edit.ResultPackageLockString
  (match (compiler-load-parse-manifest-diagnostic-infer-kind path (& text))
    [(Ok _) (Ok "")]
    [(Err diag)
      (Err (cdiag.compiler-diagnostic-render-source (deref diag) text))]))

(define (compiler-load-parse-manifest-diagnostic-infer-kind
  [path : String]
  [source : (& str)]) : ResultCompilerPkgManifestDiagnostic
  (compiler-load-parse-manifest-source path source true))

(define (compiler-load-manifest-input-matches?
  [input : (& CompilerPackageManifestInput)]
  [path : (& str)]) : bool
  (string.eq (& input.path) path))

(define (compiler-load-manifest-input-present?
  [input : (& CompilerPackageManifestInput)]) : bool
  (match (& input.value)
    [(Admitted _) true]
    [(Rejected _ _ _ present) present]))

(define (compiler-load-manifest-input-index-with-state
  [state : (& state CompilerLoadSessionState)]
  [path : (& str)]) : i64
  (let
    [count : i64 (array-length (compiler-load-session-data state).manifests)]
    (when
      (> count 0)
      (let
        [canonical : String
          (compiler-load-canonical-path-at
            (& (compiler-load-session-invocation-paths-ref state).cwd)
            path)]
        (for [index (iterator.range 0 count)]
          (when
            (compiler-load-manifest-input-matches?
              (& (array-ref (compiler-load-session-data state).manifests index))
              (& canonical))
            (return index)))))
    -1))

;; Directory markers on the admitted entry's ancestor chain determine package
;; ownership. Bind their presence during acquisition, including the absence of
;; a closer marker. Unrelated source directories retain normal discovery.
(define (compiler-load-normalized-dirname [path : (& str)]) : String
  (fs.path-normalize (& (compiler-load-dirname path))))

(define (compiler-load-manifest-entry-directory
  [root : (& str)]
  [entry : (& str)]) : String
  (compiler-load-normalized-dirname (& (fs.path-join root entry))))

(define (compiler-load-acquire-entry-boundary-with-state
  [state : (& state CompilerLoadSessionState)]
  [path : (& str)]
  [entry : (& str)]) : String
  (if (not (fs.path-safe-relative? entry))
    ""
    (let
      [root : String
        (compiler-load-normalized-dirname
          (&
            (compiler-load-canonical-path-at
              (& (compiler-load-session-invocation-paths-ref state).cwd)
              path)))]
      [dir : String (compiler-load-manifest-entry-directory (& root) entry)]
      (while (and
        (not (string.eq (& dir) (& root)))
        (compiler-load-path-under-root? (& dir) (& root)))
        (when
          (io.file-exists? (fs.path-join (& dir) "typelisp.pkg"))
          (return dir))
        (set! dir (compiler-load-normalized-dirname (& dir))))
      root)))

(define (compiler-load-entry-boundary-presence
  [input : (& CompilerPackageManifestInput)]
  [dir : (& str)]) : i64
  (match (& input.value)
    [(Rejected _ _ _ _) -1]
    [(Admitted manifest)
      (cond
        [(string.eq (& manifest.entry-boundary) "") -1]
        [(string.eq dir (& manifest.entry-boundary)) 1]
        [(compiler-load-path-under-root? dir (& manifest.entry-boundary))
          (let
            [entry-dir : String
              (compiler-load-manifest-entry-directory
                (& (compiler-load-normalized-dirname (& input.path)))
                (& manifest.entry))]
            (if (or
              (string.eq (& entry-dir) dir)
              (compiler-load-path-under-root? (& entry-dir) dir))
              0
              -1))]
        [else -1])]))

(define (compiler-load-manifest-present-with-state
  [state : (& state CompilerLoadSessionState)]
  [path : (& str)]) : bool
  (when
    (match (compiler-load-fetched-source
      (& (compiler-load-session-invocation-paths-ref state))
      path)
      [(Untracked) true]
      [_ false])
    (return false))
  (let
    [count : i64 (array-length (compiler-load-session-data state).manifests)]
    (when
      (> count 0)
      (let
        [frozen : i64
          (compiler-load-manifest-input-index-with-state state path)]
        (when
          (>= frozen 0)
          (return
            (compiler-load-manifest-input-present?
              (&
                (array-ref (compiler-load-session-data state).manifests frozen)))))
        (let
          [dir : String
            (compiler-load-normalized-dirname
              (&
                (compiler-load-canonical-path-at
                  (& (compiler-load-session-invocation-paths-ref state).cwd)
                  path)))]
          (for [i (iterator.range 0 count)]
            (let
              [present : i64
                (compiler-load-entry-boundary-presence
                  (& (array-ref (compiler-load-session-data state).manifests i))
                  (& dir))]
              (when (>= present 0) (return (= present 1))))))))
    (not (compiler-load-source-absent-with-state? state path))))

(define (compiler-load-manifest-present? [path : (& str)]) : bool
  (compiler-load-manifest-present-with-state
    (& compiler-load-active-session-state)
    path))

(define (compiler-load-manifest-read-text-with-state
  [state : (& state CompilerLoadSessionState)]
  [overlay : bool]
  [path : (& str)]) : io.ResultIoString
  (if overlay
    (compiler-load-session-state-try-read-source-text state path)
    (compiler-load-try-read-file-text-with-state state path)))

(define (compiler-load-manifest-read-locked
  [state : (& state CompilerLoadSessionState)]
  [path : (& str)]
  [overlay : bool]
  [lock-input : (&mut package_edit.ResultPackageLockSnapshot)]
  [lock : fs.FsFileLock]) : io.ResultIoString
  (package_edit.package-edit-manifest-locked-read
    path
    lock
    (compiler-load-manifest-read-text-with-state state overlay path)
    lock-input))

(define (compiler-load-manifest-coordinated-read
  [state : (& state CompilerLoadSessionState)]
  [path : (& str)]
  [overlay : bool]
  [lock-input : (&mut package_edit.ResultPackageLockSnapshot)]) : io.ResultIoString
  (match (package_edit.package-edit-manifest-start path)
    [(package_edit.PackageEditManifestStart.Done result) result]
    [(package_edit.PackageEditManifestStart.FirstRead)
      (match (package_edit.package-edit-manifest-after-first-read
        path
        (compiler-load-manifest-read-text-with-state state overlay path)
        lock-input)
        [(package_edit.PackageEditManifestNext.Done result) result]
        [(package_edit.PackageEditManifestNext.LockedRead lock)
          (compiler-load-manifest-read-locked
            state
            path
            overlay
            lock-input
            lock)])]
    [(package_edit.PackageEditManifestStart.LockedRead lock)
      (compiler-load-manifest-read-locked state path overlay lock-input lock)]))

(define (compiler-load-manifest-source-with-state
  [state : (& state CompilerLoadSessionState)]
  [path : (& str)]
  [coordinate : bool]
  [lock-input : (&mut package_edit.ResultPackageLockSnapshot)]) : io.ResultIoString
  (let
    [provider : CompilerLoadSourceProvider
      (compiler-load-session-state-source-provider state)]
    [overlay : bool
      (and
        provider.active
        (>=
          (source_overlay.compiler-source-overlay-find
            (& provider.overlay)
            (& (compiler-load-source-provider-canonical-path (& provider) path)))
          0))]
    [result : io.ResultIoString
      (if (and
        coordinate
        (match (compiler-load-fetched-source
          (& (compiler-load-session-invocation-paths-ref state))
          path)
          [(OutsideCheckout) true]
          [_ false]))
        (compiler-load-manifest-coordinated-read state path overlay lock-input)
        (compiler-load-manifest-read-text-with-state state overlay path))]
    ;; The optimistic read can be discarded. Record only the admitted disk bytes.
    (if overlay
      result
      (compiler-load-note-input-text-with-state state path result))))

(define (compiler-load-parse-acquired-manifest-with-state
  [state : (& state CompilerLoadSessionState)]
  [path : (& str)]
  [source : (& str)]) : ResultCompilerPkgManifestDiagnostic
  (let
    [manifest
      (try
        (compiler-load-parse-manifest-diagnostic-infer-kind
          (string.copy path)
          source))]
    (set!
      manifest.entry-boundary
      (compiler-load-acquire-entry-boundary-with-state
        state
        path
        (& manifest.entry)))
    (Ok manifest)))

(define (compiler-load-parse-acquired-manifest
  [path : (& str)]
  [source : (& str)]) : ResultCompilerPkgManifestDiagnostic
  (compiler-load-parse-acquired-manifest-with-state
    (& compiler-load-active-session-state)
    path
    source))

(define (compiler-load-capture-manifest-input-with-state
  [state : (& state CompilerLoadSessionState)]
  [path : (& str)]
  [alias : (& str)]) : CompilerPackageManifestInput
  (compiler-load-admit-manifest-input-with-state state path alias true))

(define (compiler-load-capture-manifest-input
  [path : (& str)]
  [alias : (& str)]) : CompilerPackageManifestInput
  (compiler-load-capture-manifest-input-with-state
    (& compiler-load-active-session-state)
    path
    alias))

(define (compiler-load-admit-manifest-input-with-state
  [state : (& state CompilerLoadSessionState)]
  [path : (& str)]
  [alias : (& str)]
  [coordinate : bool]) : CompilerPackageManifestInput
  (let
    [lock-input : package_edit.ResultPackageLockSnapshot
      (compiler-pkg-unread-lock)]
    [frozen : i64 (compiler-load-manifest-input-index-with-state state path)]
    (when
      (>= frozen 0)
      (return
        (clone-compiler-package-manifest-input
          (& (array-ref (compiler-load-session-data state).manifests frozen)))))
    (CompilerPackageManifestInput
      (compiler-load-canonical-path-at
        (& (compiler-load-session-invocation-paths-ref state).cwd)
        path)
      (match (compiler-load-manifest-source-with-state
        state
        path
        coordinate
        (&mut lock-input))
        [(OkIoString source)
          (match (compiler-load-parse-acquired-manifest-with-state
            state
            path
            (& source))
            [(Ok manifest)
              (set! manifest.lock-input lock-input)
              (Admitted manifest)]
            [(Err diag)
              (let
                [rendered : String
                  (cdiag.compiler-diagnostic-render-source
                    (cdiag.clone-compiler-diagnostic (& (deref diag)))
                    source)]
                (Rejected (string.copy alias) diag rendered true))])]
        [(ErrIoString error)
          (let
            [diag : cdiag.CompilerDiagnostic
              (cdiag.compiler-diagnostic-package-at-start
                ManifestRead
                (string.copy path)
                (str_cat.str-cat
                  "cannot read package manifest '"
                  (string.copy path)
                  "': "
                  (io.error-message error)))]
            [rendered : String
              (cdiag.compiler-diagnostic-render-tool-source (& diag))]
            (Rejected
              (string.copy alias)
              (box diag)
              rendered
              (not (compiler-load-source-absent-with-state? state path))))]))))

(define (compiler-load-admit-manifest-input
  [path : (& str)]
  [alias : (& str)]
  [coordinate : bool]) : CompilerPackageManifestInput
  (compiler-load-admit-manifest-input-with-state
    (& compiler-load-active-session-state)
    path
    alias
    coordinate))

;; Reading a captured failure returns the diagnostic acquired for this request.
(define (compiler-load-read-manifest-with-state
  [state : (& state CompilerLoadSessionState)]
  [path : (& str)]) : ResultCompilerPkgManifestDiagnostic
  (let
    [input : CompilerPackageManifestInput
      (compiler-load-capture-manifest-input-with-state state path "")]
    (match input.value
      [(Admitted manifest) (Ok manifest)]
      [(Rejected _ diag _ _) (Err diag)])))

(define (compiler-load-read-manifest [path : (& str)]) : ResultCompilerPkgManifestDiagnostic
  (compiler-load-read-manifest-with-state
    (& compiler-load-active-session-state)
    path))

(define (compiler-load-render-captured-manifest-diagnostic
  [input : (& CompilerPackageManifestInput)]
  [diag : cdiag.CompilerDiagnostic]) : String
  (match (& input.value)
    [(Rejected _ _ rendered _) (string.copy rendered)]
    [(Admitted manifest)
      (cdiag.compiler-diagnostic-render-source
        diag
        (string.copy (& manifest.source-text)))]))

(define (compiler-load-render-manifest-diagnostic
  [diag : cdiag.CompilerDiagnostic]) : String
  (when
    (cdiag.compiler-diagnostic-source-read-failure? (& diag))
    (return (cdiag.compiler-diagnostic-render-tool-source (& diag))))
  (let
    [path : String (cdiag.compiler-diagnostic-path (& diag))]
    [frozen : i64
      (compiler-load-manifest-input-index-with-state
        (& compiler-load-active-session-state)
        (& path))]
    (when
      (>= frozen 0)
      (return
        (compiler-load-render-captured-manifest-diagnostic
          (&
            (array-ref
              (compiler-load-session-data compiler-load-active-session-state).manifests
              frozen))
          diag)))
    (match (compiler-load-manifest-source-with-state
      (& compiler-load-active-session-state)
      (& path)
      false
      (&mut (compiler-pkg-unread-lock)))
      [(OkIoString source)
        (cdiag.compiler-diagnostic-render-source diag source)]
      [(ErrIoString _) (cdiag.compiler-diagnostic-render-tool-source (& diag))])))

;; Package errors can point to binary artifacts or a checkout directory.
;; Only manifest errors use the manifest snapshot for source snippets.
(define (compiler-load-render-package-diagnostic
  [diag : cdiag.CompilerDiagnostic])
  (:cold) : String
  (let
    [code : String (cdiag.compiler-diagnostic-code-or-empty (& diag))]
    (if (or
      (string.eq (& code) "E0401")
      (string.eq (& code) "E0402")
      (string.eq (& code) "E0403")
      (string.eq (& code) "E0404"))
      (compiler-load-render-manifest-diagnostic diag)
      (cdiag.compiler-diagnostic-render-tool-source (& diag)))))

(define (compiler-load-missing-package-manifest-diagnostic [message : String])
  (:cold) : cdiag.CompilerDiagnostic
  (cdiag.compiler-diagnostic-package-at-start ManifestRead "." message))

;: --- pkg:<alias>/... import resolution ---------------------------------------
;: Resolve a `pkg:<alias>/<rest>` import against a parsed manifest's dependency
;: list, relative to the manifest directory: `<manifest-dir>/<dep-path>/<rest>`,
;: normalized. Rejects a missing alias, an empty/`/`-less spec, and a `rest`
;: that escapes the dependency root via `..`, preserving those diagnostics when
;: the import resolver runs inside the selfhost driver.
;: True when an import path is a package import (`pkg:<alias>/...`).
(define (compiler-load-pkg-import? [path : (& path str)]) : bool
  (compiler-load-string-prefix-at? path "pkg:" 0))

;: Index of the first '/' in `s` at or after `i`, or -1 if none.
(define (compiler-load-slash-index-from [s : (& s str)] [n : i64]) : i64
  (for [i (iterator.range 0 n)]
    (when (= (string.string-ref s i) '/') (return i)))
  -1)

;: True when a path is not a safe relative suffix below its package root.
(define (compiler-load-path-escapes? [path : (& str)]) : bool
  (not (compiler-load-safe-relative? path)))

;: Look up a dependency's root path by import alias.
(define (compiler-load-pkg-dep-lookup
  [deps : (& deps CompilerPkgDeps)]
  [target-alias : (& str)]) : CompilerLoadMaybePath
  (for [index (iterator.range 0 deps.ordered.len)]
    (let
      [dep : (& deps CompilerPkgDep) (& (array-ref deps.ordered.slots index))]
      (when
        (string.eq dep.alias target-alias)
        (return (CompilerLoadSomePath (string.copy (& dep.path)))))))
  (CompilerLoadNoPath))

;: Resolve `pkg:<alias>/<rest>` against `deps`, relative to `manifest-dir`.
(define (compiler-load-resolve-pkg-import
  [import-path : String]
  [manifest-dir : String]
  [deps : (& CompilerPkgDeps)]) : ResultPkgResolve
  (let
    [body : String
      (string.substring import-path 4 (- (string.string-length import-path) 4))]
    [slash : i64
      (compiler-load-slash-index-from body (string.string-length body))]
    (if (< slash 0)
      (Err
        (str_cat.str-cat
          "compiler-load: pkg import missing '/' after alias: "
          import-path))
      (let
        [alias : String (string.substring body 0 slash)]
        [rest : String
          (string.substring
            body
            (+ slash 1)
            (- (string.string-length body) (+ slash 1)))]
        (if (= (string.string-length alias) 0)
          (Err
            (str_cat.str-cat
              "compiler-load: pkg import has empty alias: "
              import-path))
          (match (compiler-load-pkg-dep-lookup deps alias)
            [(CompilerLoadNoPath)
              (Err
                (str_cat.str-cat
                  "compiler-load: unknown package alias '"
                  alias
                  "': "
                  import-path))]
            [(CompilerLoadSomePath dep-path)
              (if (compiler-load-git-dependency-path?
                (& (string.copy dep-path)))
                (Err
                  (str_cat.str-cat
                    "compiler-load: GitHub dependency '"
                    alias
                    "' requires fetch support: "
                    import-path))
                (let
                  [norm-rest : String (compiler-load-normalize-path rest)]
                  (if (compiler-load-path-escapes? (& (string.copy norm-rest)))
                    (Err
                      (str_cat.str-cat
                        "compiler-load: pkg import escapes package root: "
                        import-path))
                    (Ok
                      (compiler-load-normalize-path
                        (compiler-load-join-root-path
                          (compiler-load-dependency-root manifest-dir dep-path)
                          norm-rest))))))]))))))

;: Parent directory of a directory path, or no-path at the top. `dirname`
;: returns a path *including* its trailing separator, so a trailing separator
;: is stripped first to make the walk-up progress (e.g. `src/` -> ``, the cwd).
(define (compiler-load-parent-dir [dir : String]) : CompilerLoadMaybePath
  (let
    [n : i64 (string.string-length dir)]
    (if (= n 0)
      (CompilerLoadNoPath)
      (let
        [trimmed : String
          (if (compiler-load-path-separator? (string.string-ref dir (- n 1)))
            (string.substring dir 0 (- n 1))
            (string.copy (& dir)))]
        [parent : String (compiler-load-dirname trimmed)]
        (if (or
          (string.eq parent dir)
          (=
            (fs.path-unc-anchor-end (& trimmed))
            (string.string-length (& trimmed)))
          (and (string.eq parent "") (fs.path-absolute? (& dir))))
          (CompilerLoadNoPath)
          (CompilerLoadSomePath parent))))))

;: Walk up from `dir` looking for `typelisp.pkg`. A relative climb keeps
;: relative paths as it continues from the current directory toward the root.
(define (compiler-load-discover-manifest-up-to-with-state
  [state : (& state CompilerLoadSessionState)]
  [dir : String]
  [boundary : (& str)]
  [fuel : i64]) : CompilerLoadMaybePath
  (if (<= fuel 0)
    (CompilerLoadNoPath)
    (let
      [candidate : String (str_cat.str-cat (string.copy dir) "typelisp.pkg")]
      (cond
        [(compiler-load-manifest-present-with-state state (& candidate))
          (CompilerLoadSomePath candidate)]
        [(and
            (> (string.string-length boundary) 0)
            (string.eq (compiler-load-normalize-path (& dir)) boundary))
          (CompilerLoadNoPath)]
        [(or (string.eq dir "") (fs.path-normalized-escapes? (& dir)))
          (match (compiler-load-parent-dir
            (compiler-load-dirname
              (&
                (compiler-load-canonical-path-at
                  (& (compiler-load-session-invocation-paths-ref state).cwd)
                  (& candidate)))))
            [(CompilerLoadNoPath) (CompilerLoadNoPath)]
            [(CompilerLoadSomePath _)
              (compiler-load-discover-manifest-up-to-with-state
                state
                (str_cat.str-cat dir "../")
                boundary
                (- fuel 1))])]
        [else
          (match (compiler-load-parent-dir dir)
            [(CompilerLoadNoPath) (CompilerLoadNoPath)]
            [(CompilerLoadSomePath parent)
              (compiler-load-discover-manifest-up-to-with-state
                state
                parent
                boundary
                (- fuel 1))])]))))

(define (compiler-load-discover-manifest-up-to
  [dir : String]
  [boundary : (& str)]
  [fuel : i64]) : CompilerLoadMaybePath
  (compiler-load-discover-manifest-up-to-with-state
    (& compiler-load-active-session-state)
    dir
    boundary
    fuel))

(define (compiler-load-select-manifest-path
  [manifest-path : String]
  [has-manifest : bool]) : CompilerLoadMaybePath
  (if has-manifest
    (CompilerLoadSomePath manifest-path)
    (compiler-load-discover-manifest-up-to-with-state
      (& compiler-load-active-session-state)
      ""
      ""
      256)))

;: Discover the nearest `typelisp.pkg` at or above the importer's directory.
(define (compiler-load-discover-manifest-with-state
  [state : (& state CompilerLoadSessionState)]
  [start-path : (& str)]) : CompilerLoadMaybePath
  (let
    [dir : String (compiler-load-dirname start-path)]
    (if (fs.path-normalized-escapes? (& (compiler-load-normalize-path (& dir))))
      (compiler-load-discover-manifest-up-to-with-state
        state
        (compiler-load-dirname
          (&
            (compiler-load-canonical-path-at
              (& (compiler-load-session-invocation-paths-ref state).cwd)
              start-path)))
        ""
        256)
      (compiler-load-discover-manifest-up-to-with-state state dir "" 256))))

;: The provider of a source no physical path names: a synthetic `<...>` path,
;: a `tli:` catalog name, or none. It is the provider of no other source, not
;: even itself (#8733); the (:opaque) check keys such a source by its own
;: source instead (`tc-opaque-provider-key`, #9293).
(define (compiler-load-provider-unknown) : i64
  -1)

;: The provider of every stdlib source: the embedded copy, a `--stdlib-root`,
;: or a hydrated stdlib `.tli`.
(define (compiler-load-provider-stdlib) : i64
  -2)

;: The provider shared by sources with no `typelisp.pkg` at or above them.
(define (compiler-load-provider-no-package) : i64
  -3)

;: STATE's stdlib roots with canonical ROOT added once, in STATE's provenance
;: arena. A ROOT already present allocates nothing in the provenance arena.
(define (compiler-load-note-stdlib-root!
  [state : (& state CompilerLoadSessionState)]
  [root : (& str)]) : unit
  (let
    [canonical : String
      (cli_option.compiler-stdlib-path
        root
        (& (compiler-load-session-invocation-paths-ref state).cwd))]
    [count : i64
      (array-length
        (&
          (array-ref
            (compiler-load-session-data state).embedded-stdlib-provenance.roots
            0)))]
    (when (string.eq canonical "") (return unit))
    (unless
      (any? [index (iterator.range 0 count)]
        (string.eq
          (&
            (array-ref
              (array-ref
                (compiler-load-session-data state).embedded-stdlib-provenance.roots
                0)
              index))
          (& canonical)))
      (in-arena
        (unsafe
          (arena.from-raw-handle
            (compiler-load-session-state-embedded-provenance-arena state)))
        (let
          [grown : (__tl_dyn-array String) (__tl_make-array String (+ count 1))]
          (for [index (iterator.range 0 count)]
            (set!
              (array-ref grown index)
              (string.copy
                (&
                  (array-ref
                    (array-ref
                      (compiler-load-session-data state).embedded-stdlib-provenance.roots
                      0)
                    index)))))
          (set! (array-ref grown count) (string.copy (& canonical)))
          (owned_view.compiler-owned-cell-set!
            (compiler-load-session-data state).embedded-stdlib-provenance.roots
            0
            grown))))))

;: Note ROOT, when not empty, as a stdlib provider root of STATE, in its
;: provenance arena.
(define (compiler-load-session-state-note-stdlib-root!
  [state : (& state CompilerLoadSessionState)]
  [root : (& str)]) : unit
  (when
    (> (string.string-length root) 0)
    (compiler-load-note-stdlib-root! state root)))

;: Note each configured stdlib root, ROOTS (`--stdlib-root`) and
;: `TYPELISP_STDLIB_ROOT`, as a stdlib provider root of STATE (#8733), whether
;: or not a stdlib module is read from it: a prebuilt stdlib serves those
;: modules without reading the root. Roots are canonicalized once when noted.
(define (compiler-load-session-state-note-configured-stdlib-roots!
  [state : (& state CompilerLoadSessionState)]
  [roots : (& svec.Vec)]) : unit
  (for [index (iterator.range 0 (svec.len roots))]
    (compiler-load-session-state-note-stdlib-root!
      state
      (& (svec.get roots index ""))))
  (compiler-load-session-state-note-stdlib-root!
    state
    (& (compiler-load-session-invocation-paths-ref state).stdlib-fallback)))

;: Snapshot the verified stdlib provider roots currently noted on the active
;: session as owned strings, so an intra-file intern reset can restore them
;: without retaining pre-reset intern IDs.
(define (compiler-load-session-stdlib-roots-snapshot) : svec.Vec
  (let
    [cell
      (&
        (compiler-load-session-data compiler-load-active-session-state).embedded-stdlib-provenance.roots)]
    [count : i64 (array-length (& (array-ref cell 0)))]
    [out : svec.Vec (svec.with-capacity count)]
    (for [index (iterator.range 0 count)]
      (svec.push-ref!
        (&mut out)
        (string.copy (& (array-ref (array-ref cell 0) index)))))
    out))

;: Re-note verified stdlib provider roots on the active session after an
;: intra-file intern reset.
(define (compiler-load-session-restore-stdlib-roots!
  [roots : (& roots svec.Vec)]) : unit
  (for [index (iterator.range 0 (svec.len roots))]
    (compiler-load-session-state-note-stdlib-root!
      (& compiler-load-active-session-state)
      (& (svec.get roots index "")))))

;: Whether an explicitly configured stdlib root of STATE's session (`--stdlib-root`
;: or `TYPELISP_STDLIB_ROOT`) owns canonical SOURCE (#8733, #11186). Unconfigured
;: `stdlib/` directories are never promoted into `roots`, even if a single file
;: inside them matches the embedded stdlib.
(define (compiler-load-under-stdlib-root?
  [state : (& CompilerLoadSessionState)]
  [source : (& str)]) : bool
  (let
    [count : i64
      (array-length
        (&
          (array-ref
            (compiler-load-session-data state).embedded-stdlib-provenance.roots
            0)))]
    (any? [index (iterator.range 0 count)]
      (compiler-load-stdlib-root-owns?
        state
        (&
          (array-ref
            (array-ref
              (compiler-load-session-data state).embedded-stdlib-provenance.roots
              0)
            index))
        source))))

(define (compiler-load-embedded-stdlib-provenance-path [path : (& str)]) : String
  (str_cat.str-cat
    "<embedded-stdlib>:"
    (compiler-load-normalize-path
      (& (cdiag.compiler-diagnostic-shown-path path)))))

;: Origin code (`compiler-load-stdlib-origin-trusted` or
;: `compiler-load-stdlib-origin-embedded`, else 0) for an authenticated
;: `<embedded-stdlib>:stdlib/<suffix>` provenance path (#8733, #11186). The
;: prefix separates embedded stdlib declarations from disk files at the same
;: logical spelling. On Linux, reject any existing disk file with that literal
;: name to prevent spoofing; Windows forbids `<`, `>`, `:` in filenames.
(define (compiler-load-embedded-stdlib-provenance-origin [path : (& str)]) : i64
  (if (and
    (compiler-load-string-prefix-at? path "<embedded-stdlib>:" 0)
    (cfg windows true (not (io.file-exists? (string.copy path)))))
    (let
      [inner : String
        (string.substring path 18 (- (string.string-length path) 18))]
      (if (and
        (compiler-load-stdlib-import? (& inner))
        (string.eq (& inner) (& (compiler-load-normalize-path (& inner)))))
        (let
          [module-ids : sym_i64_env.SymI64Env
            (array-ref
              (compiler-load-session-data compiler-load-active-session-state).embedded-stdlib-provenance.module-ids
              0)]
          (match (ci.intern-lookup
            (compiler-load-canonical-module-id-from-path (& inner)))
            [(InternLookupFound id)
              (sym_i64_env.sym-i64-lookup-id-or (& module-ids) id 0)]
            [(InternLookupMissing) 0]))
        0))
    0))

(define (compiler-load-embedded-stdlib-provenance-path? [path : (& str)]) : bool
  (> (compiler-load-embedded-stdlib-provenance-origin path) 0))

;: Stamp every `stdlib/...` declaration in PATHS hydrated from the embedded
;: prelude surface with its `<embedded-stdlib>:stdlib/...` provenance ID and
;: note its trusted embedded origin on STATE (#11186).
(define (compiler-load-session-state-stamp-embedded-prelude-paths!
  [state : (&mut state CompilerLoadSessionState)]
  [paths : ast.AstDeclPathList]) : ast.AstDeclPathList
  (let
    [count : i64 (ast.ast-decl-path-list-len (& paths))]
    [out : ast.AstDeclPathList (ast.ast-decl-path-list-with-capacity count)]
    [last-prov-id : i64 -1]
    [last-stamped-id : i64 -1]
    (for [index (iterator.range 0 count)]
      (let
        [prov-id : i64
          (ast.ast-decl-path-list-provenance-id
            (& paths)
            index
            cbi.compiler-builtin-id-fix-empty)]
        [stamped-id : i64
          (if (= prov-id last-prov-id)
            last-stamped-id
            (let
              [next-id : i64
                (if (and (>= prov-id 0) (ci.intern-renderable-id? prov-id))
                  (let
                    [prov-path : String (ci.intern-str prov-id)]
                    (cond
                      [(compiler-load-string-prefix-at?
                          (& prov-path)
                          "<embedded-stdlib>:"
                          0)
                        (let
                          [inner : String
                            (cdiag.compiler-diagnostic-shown-path (& prov-path))]
                          (compiler-load-session-state-note-embedded-module!
                            state
                            (& inner))
                          prov-id)]
                      [(compiler-load-stdlib-import? (& prov-path))
                        (let
                          [normalized : String
                            (compiler-load-normalize-path (& prov-path))]
                          (compiler-load-session-state-note-embedded-module!
                            state
                            (& normalized))
                          (compiler-load-source-path-id
                            (&
                              (compiler-load-embedded-stdlib-provenance-path
                                (& normalized)))))]
                      [else prov-id]))
                  prov-id)]
              (set! last-prov-id prov-id)
              (set! last-stamped-id next-id)
              next-id))]
        (ast.ast-decl-path-list-push-with-owner-and-provenance-id
          (&mut out)
          (ast.ast-decl-path-list-get (& paths) index "")
          (ast.ast-decl-path-list-owner-id
            (& paths)
            index
            cbi.compiler-builtin-id-fix-empty)
          stamped-id)))
    out))

;: Record every `<embedded-stdlib>:...` provenance ID present in PATHS after
;: reusing a cached prelude (#8733, #11186).
(define (compiler-load-session-state-note-embedded-stdlib-paths!
  [state : (&mut state CompilerLoadSessionState)]
  [paths : (& ast.AstDeclPathList)]) : unit
  (let
    [count : i64 (ast.ast-decl-path-list-len paths)]
    [last-prov-id : i64 -1]
    (for [index (iterator.range 0 count)]
      (let
        [prov-id : i64 (ast.ast-decl-path-list-provenance-id paths index -1)]
        (when
          (and (>= prov-id 0) (!= prov-id last-prov-id))
          (set! last-prov-id prov-id)
          (let
            [prov-path : String (ci.intern-str prov-id)]
            (when
              (compiler-load-string-prefix-at?
                (& prov-path)
                "<embedded-stdlib>:"
                0)
              (let
                [inner : String
                  (cdiag.compiler-diagnostic-shown-path (& prov-path))]
                [embedded-paths : sym_i64_env.SymI64Env
                  (array-ref
                    (compiler-load-session-data state).embedded-stdlib-provenance.embedded-source-paths
                    0)]
                [already-noted? : bool
                  (match (ci.intern-lookup (string.copy (& inner)))
                    [(InternLookupFound id)
                      (sym_i64_env.sym-i64-contains-id (& embedded-paths) id)]
                    [(InternLookupMissing) false])]
                (unless
                  already-noted?
                  (compiler-load-session-state-note-stdlib-origin!
                    state
                    (& inner)
                    true))))))))))

;: Whether PATH names a module the embedded stdlib serves (#8733): either an
;: authenticated `<embedded-stdlib>:stdlib/<suffix>` provenance path, or a
;: canonical `stdlib/<suffix>` display path (never `./stdlib/...`) for an
;: embedded suffix loaded from the image (or an identical disk copy) this
;: session. Provider checks use `compiler-load-embedded-stdlib-provenance-path?`
;: so user disk files at `stdlib/...` cannot spoof embedded stdlib provenance.
(define (compiler-load-embedded-stdlib-path-origin [path : (& str)]) : i64
  (let
    [provenance-origin : i64
      (compiler-load-embedded-stdlib-provenance-origin path)]
    (if (> provenance-origin 0)
      provenance-origin
      (let
        [normalized : String (compiler-load-normalize-path path)]
        [module-ids : sym_i64_env.SymI64Env
          (array-ref
            (compiler-load-session-data compiler-load-active-session-state).embedded-stdlib-provenance.module-ids
            0)]
        (if (and
          (string.eq path (& normalized))
          (compiler-load-stdlib-import? (& normalized))
          (compiler-load-embedded-stdlib-contains?
            (compiler-load-stdlib-suffix (& normalized))))
          (match (ci.intern-lookup
            (compiler-load-canonical-module-id-from-path (& normalized)))
            [(InternLookupFound id)
              (sym_i64_env.sym-i64-lookup-id-or (& module-ids) id 0)]
            [(InternLookupMissing) 0])
          0)))))

(define (compiler-load-embedded-stdlib-provider-path? [path : (& str)]) : bool
  (> (compiler-load-embedded-stdlib-path-origin path) 0))

(defenum CompilerLoadCanonicalSource
  (CanonicalDisk String)
  (CanonicalEmbedded String)
  (CanonicalUnavailable io.IoError))

;; Read canonical text for a path from the current resolved declaration graph.
;; The equivalent-disk proof admits macros but cannot supply source prose.
;; Prelude paths are logical and may designate a separately resolved root file.
(define (compiler-load-canonical-source [path : (& str)])
  (:cold) : CompilerLoadCanonicalSource
  (let
    [state : CompilerLoadSessionState (compiler-load-serial-test-session-state)]
    [tagged-stdlib? : bool
      (or
        (compiler-load-embedded-path? path)
        (compiler-load-string-prefix-at? path "<tli-stdlib>:stdlib/" 0))]
    [disk-exists? : bool
      (cfg
        windows
        false
        (and tagged-stdlib? (io.file-exists? (string.copy path))))]
    (when
      (and tagged-stdlib? (not disk-exists?))
      (let
        [shown : String (cdiag.compiler-diagnostic-shown-path path)]
        (return
          (match (ces.compiler-embedded-stdlib-lookup-view
            (compiler-load-stdlib-suffix (& shown))
            true)
            [(CompilerEmbeddedStdlibSomeSource text) (CanonicalEmbedded text)]
            [(CompilerEmbeddedStdlibNoSource)
              (CanonicalUnavailable (IoNotFound (string.copy path)))]))))
    (let
      [normalized : String (compiler-load-normalize-path path)]
      (match (compiler-load-session-state-try-read-source-text
        (& state)
        (& (compiler-load-prelude-source-path (& normalized) false)))
        [(OkIoString text) (CanonicalDisk text)]
        [(ErrIoString error) (CanonicalUnavailable error)]))))

;: Record a `<tli-stdlib>:...` provenance ID hydrated from a prebuilt stdlib
;: `.tli` in STATE's provenance arena (#8733).
(define (compiler-load-session-state-note-tli-stdlib-provenance-id!
  [state : (& state CompilerLoadSessionState)]
  [provenance-id : i64]) : unit
  (when
    (>= provenance-id 0)
    (let
      [ids : sym_i64_env.SymI64Env
        (owned_view.compiler-owned-element-view
          (compiler-load-session-data state).embedded-stdlib-provenance.tli-stdlib-provenance-ids
          0)]
      (unless
        (sym_i64_env.sym-i64-contains-id ids provenance-id)
        (in-arena
          (unsafe
            (arena.from-raw-handle
              (compiler-load-session-state-embedded-provenance-arena state)))
          (owned_view.compiler-owned-cell-set!
            (compiler-load-session-data state).embedded-stdlib-provenance.tli-stdlib-provenance-ids
            0
            (sym_i64_env.sym-i64-bind-id ids provenance-id 1)))))))

;: Record every `<tli-stdlib>:...` provenance ID present in PATHS after
;: hydrating a `.tli` closure (#8733).
(define (compiler-load-session-state-note-tli-stdlib-paths!
  [state : (& state CompilerLoadSessionState)]
  [decls : (& ast.AstDeclList)]
  [paths : (& ast.AstDeclPathList)]) : unit
  (let
    [last-prov-id : i64 -1]
    (for [index (iterator.range 0 (ast.ast-decl-path-list-len paths))]
      (let
        [prov-id : i64 (ast.ast-decl-path-list-provenance-id paths index -1)]
        (when
          (and (>= prov-id 0) (!= prov-id last-prov-id))
          (set! last-prov-id prov-id)
          (if (compiler-load-string-prefix-at?
            (& (ci.intern-str prov-id))
            "<tli-stdlib>:"
            0)
            (compiler-load-session-state-note-tli-stdlib-provenance-id!
              state
              prov-id)
            (when
              (and
                (> prov-id 1)
                (< (compiler-load-file-module state prov-id) 0))
              (match (ast.ast-decl-list-ref-borrowed decls index)
                [(Module id) (compiler-load-note-file! state prov-id id)]
                [_ unit]))))))))

;: Whether PATH is the provenance path of a stdlib module hydrated from a
;: prebuilt stdlib `.tli` in this session (#8733). The `<tli-stdlib>:` prefix
;: separates hydrated stdlib declarations from disk files. On Linux, reject
;: any existing disk file with that literal name to prevent spoofing. Windows
;: rejects the prefix's characters in filenames, so there is no disk collision
;: to check. The session registry authenticates the name on both hosts.
(define (compiler-load-tli-stdlib-provider-path? [path : (& str)]) : bool
  (and
    (compiler-load-string-prefix-at? path "<tli-stdlib>:" 0)
    (cfg windows true (not (io.file-exists? (string.copy path))))
    (let
      [ids : sym_i64_env.SymI64Env
        (array-ref
          (compiler-load-session-data compiler-load-active-session-state).embedded-stdlib-provenance.tli-stdlib-provenance-ids
          0)]
      (match (ci.intern-lookup (string.copy path))
        [(InternLookupFound id) (sym_i64_env.sym-i64-contains-id ids id)]
        [(InternLookupMissing) false]))))

(define (compiler-load-stdlib-provider-path? [path : (& str)]) : bool
  (or
    (compiler-load-tli-stdlib-provider-path? path)
    (compiler-load-embedded-stdlib-provenance-path? path)
    (and
      (not (compiler-load-synthetic-provenance-path? path))
      (compiler-load-under-stdlib-root?
        (& compiler-load-active-session-state)
        (&
          (cli_option.compiler-stdlib-path
            path
            (&
              (compiler-load-session-invocation-paths-ref
                compiler-load-active-session-state).cwd)))))))

;: The canonical directory of the nearest `typelisp.pkg` at or above the source
;: at PATH, whatever stdlib roots are named. The walk ends at the cwd's manifest
;: once it passes the filesystem root; that relative one isn't above PATH.
(define (compiler-load-source-package-dir
  [state : (& CompilerLoadSessionState)]
  [path : (& str)]) : CompilerLoadMaybePath
  (match (compiler-load-discover-manifest-with-state
    state
    (& (compiler-load-canonical-path path)))
    [(CompilerLoadSomePath manifest)
      (if (fs.path-absolute? (& manifest))
        (CompilerLoadSomePath
          (compiler-load-canonical-path
            (& (compiler-load-dirname (& manifest)))))
        (CompilerLoadNoPath))]
    [(CompilerLoadNoPath) (CompilerLoadNoPath)]))

;: The provider of the source at physical PATH (#8733): stdlib, else the
;: interned canonical directory of the nearest `typelisp.pkg` at or above it
;: (the root package or the dependency package that holds the file, as import
;: resolution reads it), else no package. The answer depends only on where the
;: file lies, never on the `(module ...)` it declares. A hydrated package
;: `.tli` names its declarations by their physical path under the canonical
;: package root, so it has the provider of the same package loaded from source.
(define (compiler-load-provider-id-for-path [path : (& str)]) : i64
  (cond
    [(compiler-load-stdlib-provider-path? path) (compiler-load-provider-stdlib)]
    [(compiler-load-synthetic-provenance-path? path)
      (compiler-load-provider-unknown)]
    [else
      (match (compiler-load-source-package-dir
        (& compiler-load-active-session-state)
        path)
        [(CompilerLoadSomePath dir)
          (ci.intern (source_overlay.compiler-source-path-fold (& dir)))]
        [(CompilerLoadNoPath) (compiler-load-provider-no-package)])]))

;: CFGS for parsing a file read from PATH: only stdlib source may write the
;: private steps (#12640).
(define (compiler-load-source-parse-cfgs
  [state : (& CompilerLoadSessionState)]
  [path : (& str)]
  [cfgs : sym_i64_env.SymI64Env]) : sym_i64_env.SymI64Env
  (if (compiler-load-synthetic-provenance-path? path)
    (parser.compiler-parse-user-source-cfgs cfgs)
    (let
      [p (& (compiler-load-session-invocation-paths-ref state))]
      [canon (cli_option.compiler-stdlib-path path (& p.cwd))]
      (cond
        [(compiler-load-under-stdlib-root? state (& canon)) cfgs]
        [(>= (compiler-load-fetched-source-index p (& canon)) 0)
          (parser.compiler-parse-fetched-source-cfgs cfgs)]
        [else (parser.compiler-parse-user-source-cfgs cfgs)]))))

;: Parse the root SOURCE of a check. The session has noted its stdlib roots.
(define (compiler-load-parse-root
  [path : (& str)]
  [source : (& str)]
  [cfgs : sym_i64_env.SymI64Env]
  [error-limit : i64])
  (:cold) : parser.ResultAstProgramRecovery
  (parser.parse-ast-source-recovery-diagnostic
    (string.copy path)
    source
    (compiler-load-source-parse-cfgs
      (& compiler-load-active-session-state)
      path
      cfgs)
    error-limit))

;: Resolve a `pkg:<alias>/...` import by discovering and parsing the nearest
;: `typelisp.pkg` relative to the importer, then resolving against its deps.
;: Missing manifests fall back to the raw import path. A manifest that
;: cannot be read or parsed reports its diagnostic at the declaring file.
(define (compiler-load-resolve-pkg-import-from-disk-with-state
  [state : (& state CompilerLoadSessionState)]
  [importer-path : (& str)]
  [import-path : String]) : ResultPkgResolve
  (match (compiler-load-discover-manifest-with-state state importer-path)
    [(CompilerLoadNoPath) (Ok import-path)]
    [(CompilerLoadSomePath manifest-path)
      (match (compiler-load-read-manifest-with-state state (& manifest-path))
        [(Err diag) (ManifestError diag)]
        [(Ok manifest)
          (compiler-load-resolve-pkg-import
            import-path
            (compiler-load-dirname manifest-path)
            (& manifest.deps))])]))