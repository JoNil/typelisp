;; compiler_ast_types_tests.tl - White-box tests for the AST node pools, list
;; helpers and span oracles.
(cfg test (import stdlib.str_cat_runtime as str_cat))
(import stdlib.iterator)
(import compiler_intern as ci)
(cfg test (import compiler_intern_tests as intern_tests))
(import compiler_builtin_ids as cbi)
(cfg test (import compiler_dirty_arena_test_support as dirty_support))
(cfg test (import stdlib.io))
(import stdlib.arena)
(import stdlib.string)
(import compiler_ast_types as ast)

;; Layout queries need the struct names unqualified. Lint does not count a use
;; inside `(type ...)`.
;; lint-allow: unused-import
(import compiler_ast_types.AstDecl)

;; lint-allow: unused-import
(import compiler_ast_types.AstExpr)

;; lint-allow: unused-import
(import compiler_ast_types.AstExprList)

;; lint-allow: unused-import
(import compiler_ast_types.AstLiteral)

;; lint-allow: unused-import
(import compiler_ast_types.AstExprBindingClause)

;; lint-allow: unused-import
(import compiler_ast_types.AstImportSpec)

;; lint-allow: unused-import
(import compiler_ast_types.AstImportedSpmdCallable)

;; lint-allow: unused-import
(import compiler_ast_types.AstImportedSpmdSpecialization)

;; lint-allow: unused-import
(import compiler_ast_types.AstStructRepr)
(cfg test (import stdlib.io))

;; Destructive intern fixtures own a separate table. A captured caller view
;; shares its arrays, so resetting that table and reinstalling its old scalar
;; cells would not restore it. Bodies must finish normally before restoration.
(defmacro (with-test-interns [body : unit ...]) : unit
  `(let
    [caller-interns : ci.InternCompatState
      (ci.intern-compat-state-capture-active)]
    [caller-builtins : cbi.CompilerBuiltinIdsState (cbi.state-capture)]
    [fixture-interns : ci.InternCompatState (ci.intern-compat-state-new)]
    (ci.intern-compat-state-install! fixture-interns)
    (cbi.compiler-builtin-initialize-for-parse!)
    ,@body
    (ci.intern-compat-state-capture-from-globals! (&mut fixture-interns))
    (ci.intern-compat-state-install! caller-interns)
    (cbi.state-install! caller-builtins)
    (ci.intern-compat-state-release-structural-generations!
      (&mut fixture-interns))
    (unsafe
      (arena.destroy
        (arena.from-raw-handle
          (ci.intern-compat-state-persistent-arena fixture-interns))))))

(define (ast-lit-string-text [string-id : i64]) : String
  (ci.intern-str string-id))

(define (ast-expr-node-pool-state-mark
  [pool : (& pool ast.AstExprNodePoolState)]) : i64
  (ast.ast-expr-node-pool-state-len pool))

(define (ast-expr-node-pool-state-reset-to-mark
  [pool : ast.AstExprNodePoolState]
  [mark : i64]) : ast.AstExprNodePoolState
  (ast.ast-expr-node-pool-state-reset-to pool mark))

;; Moved from compiler_ast_types.tl: test-only pool result types and adapter.
(defenum AstExprNodePoolPushResult
  (AstExprNodePoolPushOk ast.AstExprNodePoolState i64))

(defenum AstTypeNodePoolPushResult
  (AstTypeNodePoolPushOk ast.AstTypeNodePoolState i64))

(define (ast-node-pool-context-publish-newer! [pools : ast.AstNodePoolContext]) : unit
  (unless
    ast.ast-node-pool-compat-context-explicit?
    (ast.ast-node-pool-context-adopt-active-expr! pools)
    (unsafe
      (ast.ast-node-pool-context-install! pools))))

;; Moved from compiler_ast_types.tl: test-only AST helpers and pool probes.
(define (ast-expr-node-pool-state-create [capacity : i64]) : ast.AstExprNodePoolState
  (ast.ast-expr-node-pool-state-init capacity (arena.tl_arena_current)))

(define (ast-expr-node-pool-state-push-in-place!
  [pool : (&mut pool ast.AstExprNodePoolState)]
  [node : ast.AstExpr]) : i64
  (ast.ast-expr-node-pool-state-push-cell-ptr!
    (unsafe
      (int->ptr
        (ast.ast-place-address pool)
        : (MutPtr ast.AstExprNodePoolState)))
    (& node)
    0))

(define (ast-expr-node-pool-state-push
  [pool : ast.AstExprNodePoolState]
  [node : ast.AstExpr]) : AstExprNodePoolPushResult
  (let
    [next : ast.AstExprNodePoolState pool]
    [id : i64 (ast-expr-node-pool-state-push-in-place! (&mut next) node)]
    (AstExprNodePoolPushOk next id)))

(define (ast-expr-node-pool-state-get
  [pool : (& pool ast.AstExprNodePoolState)]
  [id : i64]) : ast.AstExpr
  (let
    [biased-base : i64
      (unsafe
        (ptr-read
          (ptr-offset
            (int->ptr pool.segment-bases : (Ptr i64))
            (shr id ast.ast-expr-node-pool-segment-shift))))]
    (unsafe
      (ptr-read
        (int->ptr
          (+ biased-base (* id (ast.ast-expr-node-bytes)))
          : (Ptr ast.AstExpr))))))

(define (ast-expr-node-pool-state-set!
  [pool : ast.AstExprNodePoolState]
  [id : i64]
  [node : ast.AstExpr]) : ast.AstExprNodePoolState
  (ast.ast-expr-node-pool-state-set-cell-ptr!
    (unsafe
      (int->ptr
        (ast.ast-place-address pool)
        : (MutPtr ast.AstExprNodePoolState)))
    id
    (& node))
  pool)

;; The span row `id` shows, read from the rows alone: a view's own span, the
;; child's for a macro marker, else what the row's word holds.
(define (ast-expr-node-pool-state-row-span
  [pool : (& pool ast.AstExprNodePoolState)]
  [id : i64]) : ast.AstMaybeSourceSpan
  (if (or (< id 0) (>= id (ast.ast-expr-node-pool-state-len pool)))
    (No)
    (match (ast-expr-node-pool-state-get pool id)
      [(Spanned _ span) (Some span)]
      [(MacroExpansion inner _ _)
        (ast-expr-node-pool-state-row-span pool inner)]
      [_
        (let
          [word : i64 (ast.ast-expr-span-word-get pool.span-word-bases id)]
          (if (= word 0)
            (No)
            (Some (ast.ast-source-span-unpack word))))])))

(define (ast-maybe-source-span-eq?
  [a : ast.AstMaybeSourceSpan]
  [b : ast.AstMaybeSourceSpan]) : bool
  (match a
    [(Some left)
      (match b
        [(Some right) (ast.ast-source-span-eq? left right)]
        [(No) false])]
    [(No)
      (match b
        [(Some _) false]
        [(No) true])]))

;; Every row shows the span a walk of the rows finds.
(define (ast-expr-node-pool-state-span-oracle-ok?
  [pool : (& pool ast.AstExprNodePoolState)]) : bool
  (for [id (iterator.range 0 (ast.ast-expr-node-pool-state-len pool))]
    (unless
      (ast-maybe-source-span-eq?
        (ast.ast-expr-node-pool-state-view-span pool id)
        (ast-expr-node-pool-state-row-span pool id))
      (return false)))
  true)

;; How many rows are `Spanned` views.
(define (ast-node-pool-context-expr-view-row-count
  [pools : (& pools ast.AstNodePoolContext)]) : i64
  (let
    [count : i64 0]
    (for [id (iterator.range 0 (ast.ast-node-pool-context-expr-len pools))]
      (match (ast.ast-node-pool-context-expr-get pools id)
        [(Spanned _ _) (+= count 1)]
        [_ unit]))
    count))

;; The packed span word of row `id`.
(define (ast-node-pool-context-expr-span-word
  [pools : (& pools ast.AstNodePoolContext)]
  [id : i64]) : i64
  (let
    [state : ast.AstExprNodePoolState
      (ast.ast-expr-pool-cell-read pools.expr-pool)]
    (ast.ast-expr-span-word-get state.span-word-bases id)))

(define (ast-node-pool-context-expr-span-oracle-ok?
  [pools : (& pools ast.AstNodePoolContext)]) : bool
  (let
    [state : ast.AstExprNodePoolState
      (unsafe
        (ptr-read (ast.ast-expr-pool-cell-ptr pools.expr-pool)))]
    (ast-expr-node-pool-state-span-oracle-ok? (& state))))

(define (ast-node-pool-context-type-dedup-clear!
  [pools : ast.AstNodePoolContext]) : unit
  (let
    [state : ast.AstTypeNodePoolState
      (unsafe
        (ptr-read (ast.ast-type-pool-cell-ptr pools.type-pool)))]
    (ast.ast-type-pool-dedup-clear! state.revision-cell)))

(define (ty-node-pool-capacity) : i64
  (*
    (ast.ast-type-pool-cursor-segment-count ast.ty-node-pool-revision-cell)
    ast.ast-type-node-pool-segment-size))

(define (ty-node-dedup-grow!) : unit
  (unsafe
    (ast.ast-type-pool-dedup-grow!
      (int->ptr ast.ty-node-pool-revision-cell : (MutPtr ast.AstTypePoolCursor)))))

(define (ty-node-push-raw [node : (& ast.AstType)]) : i64
  (unsafe
    (ast.ast-type-pool-append!
      (int->ptr ast.ty-node-pool-revision-cell : (MutPtr ast.AstTypePoolCursor))
      node)))

(defmacro (ast-type-id-same? [a : Expr] [b : Expr]) : Expr
  `(= ,a ,b))

(define (ty-node-shallow-value-eq?
  [a : (& a ast.AstType)]
  [b : (& b ast.AstType)]) : bool
  (ast.ast-type-children-eq?
    a
    b
    false
    ast.ty-node-pool-segment-bases
    ast-type-id-same?))

(define (ty-node-shallow-eq? [a-id : i64] [b : (& ast.AstType)]) : bool
  (let
    [a : ast.AstType (ast.ty-node-get a-id)]
    (ty-node-shallow-value-eq? (& a) b)))

(define (ast-decl-comptime-decl [inner : ast.AstDecl]) : ast.AstDecl
  (ast.ast-decl-with-meta
    (ast.AstDeclMeta.Rich
      (box
        (ast.AstDeclMetaValue.Comptime
          ast.AstGeneratedDeclMeta.No
          (ast.ast-decl-markers inner))))
    inner))

(define (ast-decl-list-cons-owned
  [head : ast.AstDecl]
  [rest : (& ast.AstDeclList)]) : ast.AstDeclList
  (let
    [out : ast.AstDeclList
      (ast.ast-decl-list-with-capacity (+ 1 (ast.ast-decl-list-len rest)))]
    (ast.ast-decl-list-push (&mut out) head)
    (ast.ast-decl-list-append-from (&mut out) rest 0)
    out))

(define (ast-decl-path-cons-with-owner-id
  [head : String]
  [owner-id : i64]
  [rest : ast.AstDeclPathList]) : ast.AstDeclPathList
  (ast.ast-decl-path-cons-with-owner-and-provenance-id
    head
    owner-id
    owner-id
    rest))

(define (ast-decl-test-id [name : i64] [body : i64] [span : ast.AstSourceSpan]) : ast.AstDecl
  (ast.AstDecl.Test
    name
    body
    (ast.AstTestMetadata (box ast.AstTestMetadataValue.None))
    span))

(define (ast-expr-cast [expr : i64] [ty : (& ast.AstType)]) : i64
  (ast.ast-node-push (ast.AstExpr.Cast expr (ast.ty-node-push ty))))

(define (ast-expr-set-id [name : i64] [value : i64]) : i64
  (ast.ast-node-push (ast.AstExpr.Set name value)))

(define (ast-expr-spanned [inner : i64] [span : ast.AstSourceSpan]) : i64
  (ast.ast-node-push (ast.AstExpr.Spanned inner span)))

(define (ast-expr-unary [op : ast.AstUnOp] [inner : i64]) : i64
  (ast.ast-node-push (ast.AstExpr.Unary op inner)))

(define (ast-field-def-id
  [name : ci.InternSyntaxId]
  [ty : ast.AstType]
  [cleanup : ast.AstFieldCleanup]) : ast.AstFieldDef
  (ast.AstFieldDef.Def name ty cleanup false))

(define (ast-field-def-cons
  [head : (& ast.AstFieldDef)]
  [rest : (& ast.AstFieldDefList)]) : ast.AstFieldDefList
  (let
    [out : ast.AstFieldDefList
      (ast.ast-field-def-list-with-capacity (+ 1 rest.len))]
    (ast.ast-field-def-list-push
      (&mut out)
      (match head
        [(ast.AstFieldDef.Def name ty cleanup opaque?)
          (ast.AstFieldDef.Def name ty cleanup opaque?)]))
    (ast.ast-field-def-list-append-from (&mut out) rest 0)
    out))

(define (ast-lit-float-text [lit : ast.AstLiteral]) : String
  (match lit
    [(ast.AstLiteral.Float text-id) (ast.ast-lit-text text-id)]
    [_ ""]))

(define (ast-lit-string-id [string-id : i64]) : ast.AstLiteral
  (ast.AstLiteral.String string-id))

(define (ast-extern-abi-eq?
  [a : (& ast.AstExternAbi)]
  [b : (& ast.AstExternAbi)]) : bool
  (match a
    [(ast.AstExternAbi.C)
      (match b
        [(ast.AstExternAbi.C) true]
        [_ false])]
    [(ast.AstExternAbi.CVarargsOpen)
      (match b
        [(ast.AstExternAbi.CVarargsOpen) true]
        [_ false])]
    [(ast.AstExternAbi.CVarargsTyped aty)
      (match b
        [(ast.AstExternAbi.CVarargsTyped bty) (ast.ast-type-eq? aty bty)]
        [_ false])]
    [(ast.AstExternAbi.TypeLisp)
      (match b
        [(ast.AstExternAbi.TypeLisp) true]
        [_ false])]))

(define (ast-extern-link-input-list-eq?
  [a : (& ast.AstExternLinkInputList)]
  [b : (& ast.AstExternLinkInputList)]) : bool
  (when (!= a.len b.len) (return false))
  (for [index (iterator.range 0 a.len)]
    (let
      [left (& (array-ref a.slots index))]
      [right (& (array-ref b.slots index))]
      (unless
        (and
          (=
            (ast.ast-extern-link-kind-tag (& left.kind))
            (ast.ast-extern-link-kind-tag (& right.kind)))
          (string.eq (& left.text) (& right.text))
          (ast.ast-source-span-eq? (deref (& left.span)) (deref (& right.span))))
        (return false))))
  true)

(define (ast-extern-metadata-link-inputs [metadata : ast.AstExternMetadata]) : ast.AstExternLinkInputList
  (match metadata
    [(ast.AstExternMetadata.Metadata _ _ link-inputs _ _) link-inputs]))

(define (ast-string-same-storage? [left : (& left str)] [right : (& right str)]) : bool
  (and
    (= (string.string-length left) (string.string-length right))
    (unsafe
      (= (ptr->int (string-data left)) (ptr->int (string-data right))))))

(define (ast-node-protected-journal-count) : i64
  ast.ast-node-protected-journal-len)

(define (ast-type-node-pool-state-create [capacity : i64]) : ast.AstTypeNodePoolState
  (ast.ast-type-node-pool-state-init capacity (arena.tl_arena_current)))

(define (ast-type-node-pool-state-push
  [pool : ast.AstTypeNodePoolState]
  [node : (& ast.AstType)]) : AstTypeNodePoolPushResult
  (let
    [id : i64 (ast.ast-type-pool-push! pool.revision-cell node)]
    (set!
      pool.revision
      (ast.ast-type-pool-cursor-live-revision pool.revision-cell))
    (AstTypeNodePoolPushOk pool id)))

;; The AST smoke fixtures inspect and configure the real canonical index.
(define (ast-type-node-pool-test-cursor
  [pool : (& pool ast.AstTypeNodePoolState)]) : (MutPtr ast.AstTypePoolCursor)
  (unsafe
    (int->ptr pool.revision-cell : (MutPtr ast.AstTypePoolCursor))))

(define (ast-type-node-pool-test-dedup-capacity
  [pool : (& pool ast.AstTypeNodePoolState)]) : i64
  (unsafe
    (deref (ast-type-node-pool-test-cursor pool)).dedup-capacity))

(define (ast-type-node-pool-test-dedup-count
  [pool : (& pool ast.AstTypeNodePoolState)]) : i64
  (unsafe
    (deref (ast-type-node-pool-test-cursor pool)).dedup-count))

(define (ast-type-node-pool-test-dedup-slot
  [pool : (& pool ast.AstTypeNodePoolState)]
  [index : i64]) : i64
  (unsafe
    (ptr-read
      (ptr-offset
        (deref (ast-type-node-pool-test-cursor pool)).dedup-slots
        index))))

(define (ast-type-node-pool-test-set-dedup-capacity!
  [pool : (& pool ast.AstTypeNodePoolState)]
  [capacity : i64]) : unit
  (unsafe
    (let
      [cursor : (MutPtr ast.AstTypePoolCursor)
        (ast-type-node-pool-test-cursor pool)]
      (in-arena
        (arena.from-raw-handle pool.base-arena)
        (set! (deref cursor).dedup-slots (ast.ty-node-dedup-slots-new capacity)))
      (set! (deref cursor).dedup-capacity capacity))))

(define (ast-type-node-pool-state-exhausted?
  [pool : (& pool ast.AstTypeNodePoolState)]) : bool
  pool.exhausted)

(define (ast-type-node-pool-state-mark
  [pool : (& pool ast.AstTypeNodePoolState)]) : i64
  (ast.ast-type-node-pool-state-len pool))

(define (ast-type-node-pool-state-reset-to-mark
  [pool : ast.AstTypeNodePoolState]
  [mark : i64]) : ast.AstTypeNodePoolState
  (ast.ast-type-node-pool-state-reset-to pool mark))

(define (ast-type-node-pool-state-set!
  [pool : ast.AstTypeNodePoolState]
  [id : i64]
  [node : ast.AstType]) : ast.AstTypeNodePoolState
  (let
    [count : i64 (ast.ast-type-node-pool-state-len pool)]
    [biased-base : i64
      (unsafe
        (ptr-read
          (ptr-offset (int->ptr pool.segment-bases : (Ptr i64)) (shr id 10))))]
    [dest : (MutPtr i64)
      (unsafe
        (int->ptr
          (+ biased-base (* id (ast.ast-type-node-bytes)))
          : (MutPtr i64)))]
    [source : (Ptr i64)
      (unsafe
        (ptr-cast (ptr-addr-of node) : (Ptr i64)))]
    (unsafe
      (ptr-write! dest (ptr-read source))
      (ptr-write! (ptr-offset dest 1) (ptr-read (ptr-offset source 1)))
      (ptr-write! (ptr-offset dest 2) (ptr-read (ptr-offset source 2))))
    ;; Overwriting an existing id can make hash entries stale. Clear the
    ;; shared table and let future pushes repopulate it from new candidates.
    (ast.ast-type-node-pool-state-reset-to pool count)))

;; The span the node under `id`'s wrappers owns.
(define (ast-node-pool-context-expr-node-span
  [pools : (& pools ast.AstNodePoolContext)]
  [id : i64]) : ast.AstMaybeSourceSpan
  (ast.ast-node-pool-context-expr-view-span
    pools
    (ast.ast-expr-segment-bases-peel-id
      (ast.ast-node-pool-context-expr-segment-bases pools)
      id
      true)))

(define (ast-ty-c-func
  [args : ast.AstTypeList]
  [ret : ast.AstType]
  [mode : ast.AstCFunctionMode]) : ast.AstType
  (CFunc
    (ast.ast-node-pool-reader-type-push (& (ast.ast-ty-func args (& ret))))
    mode))

(define (ast-expr-clause-list-tail [items : ast.AstExprClauseList]) : ast.AstExprClauseList
  (let
    [out : ast.AstExprClauseList
      (ast.ast-expr-clause-list-with-capacity (- items.len 1))]
    (for [index (iterator.range 1 items.len)]
      (ast.ast-expr-clause-list-push
        (&mut out)
        (ast.ast-expr-clause-list-get
          (& items)
          index
          (ast.ast-expr-clause-fallback))))
    out))

(define (ast-expr-binding-clause-list-tail
  [items : ast.AstExprBindingClauseList]) : ast.AstExprBindingClauseList
  (let
    [out : ast.AstExprBindingClauseList
      (ast.ast-expr-binding-clause-list-with-capacity (- items.len 1))]
    (for [index (iterator.range 1 items.len)]
      (ast.ast-expr-binding-clause-list-push
        (&mut out)
        (ast.ast-expr-binding-clause-list-get
          (& items)
          index
          (ast.ast-expr-binding-clause-fallback))))
    out))

;; The AstType-taking constructors intern the type themselves, so call sites
;; can pass a literal type directly.
;; The `-id` twins below are for walks that already hold an AstTypeId and
;; would otherwise round-trip it through `ty-node-get`/`ty-node-push`.
(define (ast-expr-ann [expr : i64] [ty : ast.AstType]) : i64
  (ast.ast-node-push (Ann expr (ast.ty-node-push (& ty)))))

(define (ast-expr-quasiquote [inner : i64]) : i64
  (ast.ast-node-push (Quasiquote inner)))

(define (ast-expr-break) : i64
  (ast.ast-node-push (Break)))

(define (ast-expr-continue) : i64
  (ast.ast-node-push (Continue)))

(define (ast-decl-list-empty? [v : (& v ast.AstDeclList)]) : bool
  (= (ast.ast-decl-list-len v) 0))

(define (ast-decl-module-list-get
  [v : (& v ast.AstDeclModuleList)]
  [index : i64]
  [fallback : String]) : String
  (if (and (>= index 0) (< index (ast.ast-decl-module-list-len v)))
    (ci.intern-str (array-ref v.slots (+ v.offset index)))
    fallback))

(define (ast-expr-tag [expr : ast.AstExpr]) : i64
  (match expr
    [(Spanned _ _) 1]
    [(Literal _) 2]
    [(Var _) 3]
    [(Binary _ _ _) 4]
    [(Unary _ _) 5]
    [(Call _ _) 6]
    [(If _ _ _) 7]
    [(Let _) 8]
    [(Lambda _) 9]
    [(Tuple _) 10]
    [(TupleRef _ _) 11]
    [(Array _) 12]
    [(DynArray _) 74]
    [(FixedMakeArray _ _) 81]
    [(MakeArray _ _) 13]
    [(MakeArrayUninit _ _) 86]
    [(ArrayRef _ _) 14]
    [(ArraySet _ _ _) 15]
    [(ArrayTake _ _ _) 75]
    [(ArrayPush _ _) 41]
    [(StringRef _ _) 16]
    [(While _ _) 17]
    [(ForOwnedState _) 77]
    [(ForOwnedStep _) 78]
    [(MacroExpansion _ _ _) 79]
    [(Replace _ _) 80]
    [(Begin _) 18]
    [(Unsafe _) 32]
    [(Set _ _) 19]
    [(Ann _ _) 20]
    [(Cast _ _) 21]
    [(Borrow _ _ _) 40]
    [(Match _) 22]
    [(Foreach _) 23]
    [(StructGet _ _) 24]
    [(or (StructSet _ _ _) (BracketClause _)) 63]
    [(WithRegion _ _) 25]
    [(or (WithEscape _ _) (Return _)) 48]
    [(WithScratch _) 67]
    [(or (InArena _ _) (BoxTake _)) 65]
    [(TypeLiteral _) 26]
    [(Comptime _) 27]
    [(SpmdReduce _) 28]
    [(SpmdScan _) 68]
    [(SpmdCompact _) 82]
    [(or (SpmdBroadcast _ _) (BinaryData _)) 64]
    [(SpmdShuffle _ _) 71]
    [(SpmdProgramIndex) 69]
    [(SpmdProgramCount) 70]
    [(Try _) 29]
    [(Break) 72]
    [(Continue) 73]
    [(PtrNull _) 30]
    [(PtrNullCheck _) 31]
    [(WithResource _) 33]
    [(PtrAddrOf _) 62]
    [(PtrRead _) 34]
    [(PtrWrite _ _) 35]
    [(PtrOffset _ _) 36]
    [(PtrCast _ _) 37]
    [(PtrToInt _) 38]
    [(IntToPtr _ _) 39]
    [(Box _) 42]
    [(BoxGet _) 43]
    [(BoxSet _ _) 66]
    [(Quote _) 44]
    [(Quasiquote _) 45]
    [(Unquote _) 46]
    [(UnquoteSplicing _) 47]
    [(StringData _) 49]
    [(StringFromBytes _ _) 50]
    [(ArrayData _) 51]
    [(ProgramArgc) 52]
    [(ProgramArgv) 53]
    [(ProgramEnvp) 54]
    [(CpuIdEax _ _) 55]
    [(CpuIdEbx _ _) 56]
    [(CpuIdEcx _ _) 57]
    [(CpuIdEdx _ _) 58]
    [(Xgetbv _) 59]
    [(Syscall _) 60]
    [(ForeachActive _ _) 83]
    [(LaneValue _) 84]
    [(CloneOut _ _) 85]))

(define (ast-decl-tag [decl : (& ast.AstDecl)]) : i64
  (match decl
    [(Def decl-meta _ _ _) 1]
    [(DefFn decl-meta _ _ _ _ _) 2]
    [(DefMacro decl-meta _ _ _ _) 10]
    [(Extern decl-meta _ _ _ _) 3]
    [(DefEnum decl-meta _ _ _) 4]
    [(DefStruct decl-meta _ _ _ _) 5]
    [(Import decl-meta _) 6]
    [(Test _ _ _ _) 7]
    [(Module _) 9]
    [(ModuleBody _ _) 18]
    [(IncludeStr _ _) 12]
    [(IncludeStrComptime _ _) 19]
    [(IncludeStrLzss _ _) 20]
    [(Unsafe _) 13]
    [(DefEnumLifetimes decl-meta _ _ _ _) 14]
    [(DefStructLifetimes decl-meta _ _ _ _ _) 15]
    [(DefDispatch decl-meta _ _) 16]
    [(IncludeBin _ _) 17]))

(define (compiler-ast-begin-expr? [expr : ast.AstExpr]) : bool
  (match expr
    [(Begin _) true]
    [_ false]))

(define (compiler-ast-nested-pattern-box-ok? [pattern : ast.AstPattern]) : bool
  (match pattern
    [(Variant name args-box)
      (let
        [args : ast.AstPatternList (deref args-box)]
        (and
          (= name cbi.compiler-builtin-id-fix-Some)
          (= args.len 1)
          (match (ast.ast-pattern-list-get
            (& args)
            0
            (ast.ast-pattern-fallback))
            [(Tuple items-box)
              (let
                [items : ast.AstPatternList (deref items-box)]
                (and
                  (= items.len 2)
                  (match (ast.ast-pattern-list-get
                    (& items)
                    0
                    (ast.ast-pattern-fallback))
                    [(Binding bind-name)
                      (= bind-name cbi.compiler-builtin-id-fix-item)]
                    [_ false])
                  (match (ast.ast-pattern-list-get
                    (& items)
                    1
                    (ast.ast-pattern-fallback))
                    [(Wildcard) true]
                    [_ false])))]
            [_ false])))]
    [_ false]))

(define (compiler-ast-single-arm-box-ok? [arms : ast.AstMatchArmList]) : bool
  (and
    (= (ast.ast-match-arm-list-len (& arms)) 1)
    (match (ast.ast-match-arm-list-get (& arms) 0 (ast.ast-match-arm-fallback))
      [(Arm pattern body-id)
        (let
          [body : ast.AstExpr (ast.ast-node-get body-id)]
          (and
            (compiler-ast-nested-pattern-box-ok? pattern)
            (compiler-ast-begin-expr? body)))])))

(define (compiler-ast-nested-expr-box-ok? [expr : ast.AstExpr]) : bool
  (match expr
    [(Let let-box)
      (match (__tl-box-place let-box)
        [(Let bindings body-box)
          (let
            [body : ast.AstExpr (ast.ast-node-get body-box)]
            (and
              (= (ast.ast-let-binding-list-len (& bindings)) 1)
              (match (ast.ast-let-binding-list-get
                (& bindings)
                0
                (ast.ast-let-binding-fallback))
                [(Binding name _ init-box)
                  (let
                    [init : ast.AstExpr (ast.ast-node-get init-box)]
                    (and
                      (= name cbi.compiler-builtin-id-fix-x)
                      (compiler-ast-begin-expr? init)))])
              (match body
                [(If cond-box then-box else-box)
                  (let
                    [cond : ast.AstExpr (ast.ast-node-get cond-box)]
                    [then-expr : ast.AstExpr (ast.ast-node-get then-box)]
                    [else-expr : ast.AstExpr (ast.ast-node-get else-box)]
                    (and
                      (match cond
                        [(Var name) (string.eq (ci.intern-str name) "cond")]
                        [_ false])
                      (match then-expr
                        [(Match match-box)
                          (match (__tl-box-place match-box)
                            [(Match scrut-box arms)
                              (let
                                [scrut : ast.AstExpr
                                  (ast.ast-node-get scrut-box)]
                                (and
                                  (match scrut
                                    [(Var name)
                                      (string.eq (ci.intern-str name) "input")]
                                    [_ false])
                                  (compiler-ast-single-arm-box-ok? arms)))])]
                        [_ false])
                      (compiler-ast-begin-expr? else-expr)))]
                [_ false])))])]
    [_ false]))

(define (compiler-ast-expr-pattern-box-smoke?) : bool
  (let
    [one : i64 (ast.ast-node-push (Literal (ast.ast-lit-int 1)))]
    [two : i64 (ast.ast-node-push (Literal (ast.ast-lit-int 2)))]
    [begin-expr : i64
      (ast.ast-node-push
        (Begin
          (ast.ast-expr-cons
            one
            (& (ast.ast-expr-cons two (& (ast.ast-expr-list-new)))))))]
    [bindings : ast.AstLetBindingList
      (ast.ast-let-binding-cons
        (&
          (ast.ast-let-binding-id cbi.compiler-builtin-id-fix-x (No) begin-expr))
        (& (ast.ast-let-binding-list-new)))]
    [tuple-pattern : ast.AstPattern
      (ast.ast-pat-tuple
        (ast.ast-pattern-cons
          (& (ast.ast-pat-binding-id cbi.compiler-builtin-id-fix-item))
          (&
            (ast.ast-pattern-cons (& (Wildcard)) (& (ast.ast-pattern-list-new))))))]
    [variant-pattern : ast.AstPattern
      (ast.ast-pat-variant-id
        cbi.compiler-builtin-id-fix-Some
        (ast.ast-pattern-cons (& tuple-pattern) (& (ast.ast-pattern-list-new))))]
    [arms : ast.AstMatchArmList
      (ast.ast-match-arm-cons
        (& (ast.ast-match-arm variant-pattern begin-expr))
        (& (ast.ast-match-arm-list-new)))]
    [match-expr : i64
      (ast.ast-expr-match
        (ast.ast-node-push (Var cbi.compiler-builtin-id-fix-input))
        arms)]
    [nested : i64
      (ast.ast-expr-let
        bindings
        (ast.ast-expr-if
          (ast.ast-node-push (Var cbi.compiler-builtin-id-fix-cond))
          match-expr
          begin-expr))]
    (compiler-ast-nested-expr-box-ok? (ast.ast-node-get nested))))

(define (compiler-ast-decl-def-lit-ok?
  [decl : (& ast.AstDecl)]
  [want-name-id : i64]
  [want-value : i64]) : bool
  (match decl
    [(Def decl-meta name _ value-box)
      (let
        [value : ast.AstExpr (ast.ast-node-get value-box)]
        (and
          (= name want-name-id)
          (match value
            [(Literal (Int actual _)) (= actual want-value)]
            [_ false])))]
    [_ false]))

(define (compiler-ast-nested-decl-box-ok?
  [decl : (& ast.AstDecl)]
  [generated-name-id : i64]) : bool
  (match decl
    [(Unsafe inner-box)
      (and
        (ast.ast-decl-comptime-only? inner-box)
        (compiler-ast-decl-def-lit-ok? inner-box generated-name-id 7))]
    [_ false]))

(define (compiler-ast-decl-program-box-smoke?) : bool
  (let
    [generated-name-id : i64 (ci.intern-generated-name "generated")]
    [runtime-name-id : i64 (ci.intern-generated-name "runtime")]
    [generated : ast.AstDecl
      (ast.ast-decl-def-id
        generated-name-id
        (Some (I64))
        (ast.ast-node-push (Literal (ast.ast-lit-int 7))))]
    [runtime : ast.AstDecl
      (ast.ast-decl-def-id
        runtime-name-id
        (Some (I64))
        (ast.ast-node-push (Literal (ast.ast-lit-int 9))))]
    [nested : ast.AstDecl
      (ast.ast-decl-unsafe (ast-decl-comptime-decl generated))]
    [program : ast.AstProgram
      (ast.ast-program
        (ast.ast-decl-list-prepend-builder
          nested
          (ast.ast-decl-list-singleton runtime)))]
    (match program
      [(Program decls-box)
        (let
          [decls : ast.AstDeclList (deref decls-box)]
          (and
            (= (ast.ast-decl-list-len (& decls)) 2)
            (compiler-ast-nested-decl-box-ok?
              (ast.ast-decl-list-ref-borrowed (& decls) 0)
              generated-name-id)
            (compiler-ast-decl-def-lit-ok?
              (ast.ast-decl-list-ref-borrowed (& decls) 1)
              runtime-name-id
              9)))])))

;; The ty-node pool grows on demand (see ast-type-pool-cursor-cover!) rather
;; than failing closed, so a push at capacity installs another segment and
;; assigns the next sequential id. Fill every installed slot with distinct
;; nodes (a truncate cannot extend the live length), then verify that growth.
(define (compiler-ast-type-pool-exhaustion-smoke?) : bool
  (let
    [capacity : i64 (ty-node-pool-capacity)]
    (ast.ty-node-pool-reset!)
    (while (< (ast.ty-node-pool-len) capacity)
      (begin
        (ast.ty-node-push (& (ast.AstType.Var (ast.ty-node-pool-len))))
        unit))
    (let
      [id : i64 (ast.ty-node-push (& (ast.AstType.I64)))]
      [len : i64 (ast.ty-node-pool-len)]
      [exhausted : bool (ast.ty-node-pool-exhausted?)]
      [grew : bool (> (ty-node-pool-capacity) capacity)]
      (ast.ty-node-pool-reset!)
      (and (not exhausted) (= id capacity) (= len (+ capacity 1)) grew))))

(define (compiler-ast-type-dedup-smoke?) : bool
  (ast.ty-node-pool-reset!)
  (let
    [first-i64 : i64 (ast.ty-node-push (& (I64)))]
    [first-len : i64 (ast.ty-node-pool-len)]
    [second-i64 : i64 (ast.ty-node-push (& (I64)))]
    [second-len : i64 (ast.ty-node-pool-len)]
    [first-array : i64 (ast.ty-node-push (& (ast.ast-ty-array (& (I64)) 4)))]
    [array-len : i64 (ast.ty-node-pool-len)]
    [second-array : i64 (ast.ty-node-push (& (ast.ast-ty-array (& (I64)) 4)))]
    [final-len : i64 (ast.ty-node-pool-len)]
    [first-bytes : i64 (ast.ty-node-push (& (Bytes)))]
    [bytes-len : i64 (ast.ty-node-pool-len)]
    [second-bytes : i64 (ast.ty-node-push (& (Bytes)))]
    [second-bytes-len : i64 (ast.ty-node-pool-len)]
    [str-ty : i64 (ast.ty-node-push (& (Str)))]
    [str-len : i64 (ast.ty-node-pool-len)]
    [first-slice : i64 (ast.ty-node-push (& (ast.ast-ty-slice (& (I64)))))]
    [slice-len : i64 (ast.ty-node-pool-len)]
    [second-slice : i64 (ast.ty-node-push (& (ast.ast-ty-slice (& (I64)))))]
    [second-slice-len : i64 (ast.ty-node-pool-len)]
    [first-dyn-array : i64
      (ast.ty-node-push (& (ast.ast-ty-dyn-array (& (I64)))))]
    [dyn-array-len : i64 (ast.ty-node-pool-len)]
    [nested-slice : i64
      (ast.ty-node-push (& (ast.ast-ty-slice (& (ast.ast-ty-slice (& (I64)))))))]
    [nested-slice-again : i64
      (ast.ty-node-push (& (ast.ast-ty-slice (& (ast.ast-ty-slice (& (I64)))))))]
    [ok : bool
      (and
        (= first-i64 second-i64)
        (= first-len 1)
        (= second-len 1)
        (= first-array second-array)
        (= array-len 2)
        (= final-len 2)
        (= first-bytes second-bytes)
        (= bytes-len 3)
        (= second-bytes-len 3)
        (not (= first-bytes str-ty))
        (= str-len 4)
        (= first-slice second-slice)
        (= slice-len 5)
        (= second-slice-len 5)
        (not (= first-slice first-dyn-array))
        (= dyn-array-len 6)
        (= nested-slice nested-slice-again)
        (= (ast.ast-type-tag (& (ast.ty-node-get first-slice))) 37)
        (not
          (=
            (ast.ty-node-hash-value (& (ast.ty-node-get first-slice)))
            (ast.ty-node-hash-value (& (ast.ty-node-get first-dyn-array))))))]
    (ast.ty-node-pool-reset!)
    ok))

(define (compiler-ast-c-export-metadata-smoke?) : bool
  (let
    [sym : ci.InternId (ci.intern-id-from-renderable (ci.intern "pub_c_fn"))]
    [raw : ast.AstFnMetadata (ast.ast-fn-metadata (ast.ast-fn-export-id sym))]
    [cexp : ast.AstFnMetadata
      (ast.ast-fn-metadata (ast.ast-fn-c-export-id sym))]
    [cloned : ast.AstFnMetadata (ast.ast-fn-metadata-clone (& cexp))]
    (and
      (match (ast.ast-fn-metadata-c-export (& raw))
        [(No) true]
        [_ false])
      (match (ast.ast-fn-metadata-c-export (& cloned))
        [(CExport got) (ci.intern-id-eq? got sym)]
        [_ false])
      (match (ast.ast-fn-metadata-export (& cloned))
        [(CExport got) (ci.intern-id-eq? got sym)]
        [_ false]))))

(define (compiler-ast-spmd-metadata-clone-smoke?) : bool
  (let
    [classes : ast.AstSpmdParamClassList (ast.ast-spmd-param-class-list-new)]
    [specializations : ast.AstSpmdSpecializationList
      (ast.ast-spmd-specialization-list-new)]
    (ast.ast-spmd-param-class-list-push (&mut classes) Varying)
    (ast.ast-spmd-param-class-list-push (&mut classes) Uniform)
    (ast.ast-spmd-specialization-list-push
      (&mut specializations)
      (ast.AstSpmdSpecialization 8 (box classes) Varying 0))
    (let
      [copied : ast.AstFnMetadata
        (ast.ast-fn-metadata-clone (& (SpmdCallable (box specializations))))]
      (match (ast.ast-fn-metadata-spmd-callable (& copied))
        [(Callable copied-items)
          (let
            [fallback : ast.AstSpmdSpecialization
              (ast.AstSpmdSpecialization
                2
                (box (ast.ast-spmd-param-class-list-new))
                Unit
                -1)]
            [item : ast.AstSpmdSpecialization
              (ast.ast-spmd-specialization-list-get (& copied-items) 0 fallback)]
            [copied-classes : ast.AstSpmdParamClassList
              (__tl-box-place item.args)]
            (and
              (= (ast.ast-spmd-specialization-list-len (& copied-items)) 1)
              (= item.lanes 8)
              (= item.index-param 0)
              (match item.result
                [(Varying) true]
                [_ false])
              (match (ast.ast-spmd-param-class-list-get
                (& copied-classes)
                0
                Uniform)
                [(Varying) true]
                [_ false])
              (match (ast.ast-spmd-param-class-list-get
                (& copied-classes)
                1
                Varying)
                [(Uniform) true]
                [_ false])))]
        [_ false]))))

(define (compiler-ast-imported-spmd-metadata-clone-smoke?) : bool
  (let
    [abi : ci.InternId (ci.intern-id-from-renderable 1)]
    [backend : ci.InternId (ci.intern-id-from-renderable 2)]
    [args : ci.InternId (ci.intern-id-from-renderable 3)]
    [result : ci.InternId (ci.intern-id-from-renderable 4)]
    [symbol : ci.InternId (ci.intern-id-from-renderable 5)]
    [signature : ci.InternId (ci.intern-id-from-renderable 6)]
    [name-id : ci.InternId (ci.intern-id-from-renderable 7)]
    [specializations : ast.AstImportedSpmdSpecializationList
      (ast.ast-imported-spmd-specialization-list-new)]
    [callables : ast.AstImportedSpmdCallableList
      (ast.ast-imported-spmd-callable-list-new)]
    (ast.ast-imported-spmd-specialization-list-push
      (&mut specializations)
      (ast.AstImportedSpmdSpecialization abi backend 8 args result 0 symbol))
    (ast.ast-imported-spmd-callable-list-push
      (&mut callables)
      (ast.AstImportedSpmdCallable signature specializations))
    (match (ast.ast-imported-spmd-metadata-clone
      (& (Package "fixture" "1.0.0" name-id (box callables))))
      [(Package owner version name copied-callables)
        (let
          [copied : ast.AstImportedSpmdCallableList (deref copied-callables)]
          [callable : ast.AstImportedSpmdCallable
            (ast.ast-imported-spmd-callable-list-get
              (& copied)
              0
              (ast.ast-imported-spmd-callable-fallback))]
          [copied-specializations : ast.AstImportedSpmdSpecializationList
            callable.specializations]
          [item : ast.AstImportedSpmdSpecialization
            (ast.ast-imported-spmd-specialization-list-get
              (& copied-specializations)
              0
              (ast.ast-imported-spmd-specialization-fallback))]
          (and
            (string.eq owner "fixture")
            (string.eq version "1.0.0")
            (ci.intern-id-eq? name name-id)
            (= (ast.ast-imported-spmd-callable-list-len (& copied)) 1)
            (ci.intern-id-eq? callable.signature signature)
            (=
              (ast.ast-imported-spmd-specialization-list-len
                (& copied-specializations))
              1)
            (= item.lanes 8)
            (ci.intern-id-eq? item.symbol symbol)))]
      [(No) false]
      [(Inline _ _ _) false])))

;; Pin `ast-expr-node-bytes` / `ast-type-node-bytes` to the compiler's REAL
;; inline array stride.
;;
;; `size-of` on an enum reports the handle width, so the two stride constants
;; are stated by hand and consumed by unchecked pointer arithmetic in every
;; pool load and store. If a constant ever disagrees with the layout the
;; compiler actually gives `(__tl_dyn-array AstExpr)` /
;; `(__tl_dyn-array AstType)`, every pool access computes a wrong address and
;; the failure is silent memory corruption, not a type error.
;;
;; The check plays the two representations against each other: `array-set!`
;; addresses a slot with the compiler's own stride, while the reader below
;; addresses it as `base + index * <the constant>`. They agree only when the
;; constant is right. Distinct payloads at both indices mean an off-by-one
;; stride cannot alias into a passing answer.
(define (ast-expr-node-stride-pinned?) : bool
  (let
    [slots : (__tl_dyn-array ast.AstExpr) (__tl_make-array ast.AstExpr 2)]
    [_w0 : unit (set! (array-ref slots 0) (ast.AstExpr.Var 0))]
    [_w1 : unit (set! (array-ref slots 1) (ast.AstExpr.Comptime 987654321))]
    [base : i64
      (cast
        (unsafe
          (ptr->int (ptr-cast (__tl_array-data slots) : (Ptr u8))))
        : i64)]
    (and
      (match (unsafe
        (ptr-read
          (int->ptr
            (+ base (* 0 (ast.ast-expr-node-bytes)))
            : (Ptr ast.AstExpr))))
        [(Var name) (= name 0)]
        [_ false])
      (match (unsafe
        (ptr-read
          (int->ptr
            (+ base (* 1 (ast.ast-expr-node-bytes)))
            : (Ptr ast.AstExpr))))
        [(Comptime inner) (= inner 987654321)]
        [_ false]))))

(define (ast-type-node-stride-pinned?) : bool
  (let
    [slots : (__tl_dyn-array ast.AstType) (__tl_make-array ast.AstType 2)]
    [_w0 : unit (set! (array-ref slots 0) (ast.AstType.I64))]
    [_w1 : unit (set! (array-ref slots 1) (ast.AstType.Array 123456789 42))]
    [base : i64
      (cast
        (unsafe
          (ptr->int (ptr-cast (__tl_array-data slots) : (Ptr u8))))
        : i64)]
    (and
      (match (unsafe
        (ptr-read
          (int->ptr
            (+ base (* 0 (ast.ast-type-node-bytes)))
            : (Ptr ast.AstType))))
        [(I64) true]
        [_ false])
      (match (unsafe
        (ptr-read
          (int->ptr
            (+ base (* 1 (ast.ast-type-node-bytes)))
            : (Ptr ast.AstType))))
        [(Array elem count) (and (= elem 123456789) (= count 42))]
        [_ false]))))

(define (ast-node-stride-pinned?) : bool
  (and (ast-expr-node-stride-pinned?) (ast-type-node-stride-pinned?)))

(define (compiler-ast-smoke) : i64
  (let
    [_builtin-init : unit (cbi.compiler-builtin-initialize-for-parse!)]
    [string-ty : ast.AstType (String)]
    [arg-tys : ast.AstTypeList
      (ast.ast-type-cons
        (& (I64))
        (& (ast.ast-type-cons (& string-ty) (& (ast.ast-type-list-new)))))]
    [ret-ty : ast.AstType
      (ast.ast-ty-ref
        (ci.intern-generated-name "r")
        (& (ast.ast-ty-ptr (& (ast.ast-ty-array (& (I64)) 4)))))]
    [fn-ty : ast.AstType (ast.ast-ty-func arg-tys (& ret-ty))]
    [nested-ty-ok? : bool
      (match (& fn-ty)
        [(Func _ ret)
          (match (ast.ty-node-get ret)
            [(Ref region ptr)
              (and
                (string.eq (ci.intern-str region) "r")
                (match (ast.ty-node-get ptr)
                  [(Ptr array)
                    (match (ast.ty-node-get array)
                      [(Array elem count)
                        (and
                          (= count 4)
                          (match (ast.ty-node-get elem)
                            [(I64) true]
                            [_ false]))]
                      [_ false])]
                  [_ false]))]
            [_ false])]
        [_ false])]
    [lit : ast.AstLiteral (ast.ast-lit-int 41)]
    [one : i64 (ast.ast-node-push (Literal (ast.ast-lit-int 1)))]
    [expr : i64
      (ast.ast-expr-binary (Add) (ast.ast-node-push (Literal lit)) one)]
    [nested-expr-pattern-ok? : bool (compiler-ast-expr-pattern-box-smoke?)]
    [decl-program-ok? : bool (compiler-ast-decl-program-box-smoke?)]
    [type-dedup-ok? : bool (compiler-ast-type-dedup-smoke?)]
    [pool-exhaustion-ok? : bool (compiler-ast-type-pool-exhaustion-smoke?)]
    [node-stride-ok? : bool (ast-node-stride-pinned?)]
    [spmd-metadata-clone-ok? : bool (compiler-ast-spmd-metadata-clone-smoke?)]
    [c-export-metadata-ok? : bool (compiler-ast-c-export-metadata-smoke?)]
    [imported-spmd-metadata-clone-ok? : bool
      (compiler-ast-imported-spmd-metadata-clone-smoke?)]
    [param : ast.AstParam
      (ast.ast-param-id cbi.compiler-builtin-id-fix-x (I64) false)]
    [params : ast.AstParamList
      (ast.ast-param-cons (& param) (& (ast.ast-param-list-new)))]
    [decl : ast.AstDecl
      (ast.ast-decl-def-fn-id
        cbi.compiler-builtin-id-fix-main
        params
        (I64)
        expr)]
    [program : ast.AstProgram
      (ast.ast-program (ast.ast-decl-list-singleton (ast.clone-ast-decl decl)))]
    (match program
      [(Program _)
        (if (and
          nested-ty-ok?
          nested-expr-pattern-ok?
          decl-program-ok?
          type-dedup-ok?
          pool-exhaustion-ok?
          node-stride-ok?
          spmd-metadata-clone-ok?
          c-export-metadata-ok?
          imported-spmd-metadata-clone-ok?)
          (+
            (ast.ast-type-tag (& fn-ty))
            (+ (ast-expr-tag (ast.ast-node-get expr)) (ast-decl-tag decl)))
          0)])))

(cfg
  test
  (test
    compiler-ast-name-layout
    (unless
      (and
        (= (intern_tests.intern-id-size) 4)
        (= (intern_tests.intern-syntax-id-size) 8)
        (= (comptime (size-of (type AstDecl))) 104)
        (= (comptime (size-of (type AstExpr))) 32)
        (= (comptime (size-of (type AstLiteral))) 24)
        (= (comptime (size-of (type AstExprList))) 16)
        (= (comptime (size-of (type AstStructRepr))) 8)
        (= (comptime (size-of (type AstImportSpec))) 80)
        (= (comptime (size-of (type AstExprBindingClause))) 88)
        (= (comptime (size-of (type AstImportedSpmdSpecialization))) 40)
        (= (comptime (size-of (type AstImportedSpmdCallable))) 32))
      (io.panic
        (str_cat.str-cat
          "compiler AST name layout changed: InternId="
          (string.int->string (intern_tests.intern-id-size))
          " InternSyntaxId="
          (string.int->string (intern_tests.intern-syntax-id-size))
          " AstDecl="
          (string.int->string (comptime (size-of (type AstDecl))))
          " AstExpr="
          (string.int->string (comptime (size-of (type AstExpr))))
          " AstStructRepr="
          (string.int->string (comptime (size-of (type AstStructRepr))))
          " AstImportSpec="
          (string.int->string (comptime (size-of (type AstImportSpec))))
          " binding-clause="
          (string.int->string (comptime (size-of (type AstExprBindingClause))))
          " specialization="
          (string.int->string
            (comptime (size-of (type AstImportedSpmdSpecialization))))
          " callable="
          (string.int->string
            (comptime (size-of (type AstImportedSpmdCallable)))))))))

(cfg
  test
  (test
    compiler-ast-aggregate-marker-wrappers
    (let
      [unmarked : ast.AstDecl
        (ast.ast-decl-def-struct-id
          (ci.intern-generated-name "Marked")
          (ast.ast-struct-repr-default)
          No
          (ast.ast-field-def-list-new))]
      [marked : ast.AstDecl
        (ast.ast-decl-with-aggregate-markers
          (ast.clone-ast-decl (& unmarked))
          1)]
      [comptime-decl : ast.AstDecl
        (ast-decl-comptime-decl (ast.clone-ast-decl (& marked)))]
      [generated-decl : ast.AstDecl
        (ast.ast-decl-comptime-decl-with-meta
          No
          (ast.clone-ast-decl (& marked)))]
      [unsafe-decl : ast.AstDecl
        (ast.ast-decl-unsafe (ast.clone-ast-decl (& comptime-decl)))]
      [cleared-comptime : ast.AstDecl
        (ast.ast-decl-with-aggregate-markers
          (ast.clone-ast-decl (& generated-decl))
          0)]
      [marked-call : ast.AstDecl (ast.clone-ast-decl (& marked))]
      [comptime-call : ast.AstDecl (ast.clone-ast-decl (& generated-decl))]
      [unsafe-call : ast.AstDecl (ast.clone-ast-decl (& unsafe-decl))]
      [cleared-call : ast.AstDecl (ast.clone-ast-decl (& marked))]
      [before : arena.ArenaMark (arena.mark)]
      [same-runtime : ast.AstDecl
        (ast.ast-decl-with-aggregate-markers unmarked 0)]
      [same-marked : ast.AstDecl
        (ast.ast-decl-with-aggregate-markers marked-call 1)]
      [same-comptime : ast.AstDecl
        (ast.ast-decl-with-aggregate-markers comptime-call 1)]
      [same-unsafe : ast.AstDecl
        (ast.ast-decl-with-aggregate-markers unsafe-call 1)]
      [cleared-runtime : ast.AstDecl
        (ast.ast-decl-with-aggregate-markers cleared-call 0)]
      [after : arena.ArenaMark (arena.mark)]
      (unless
        (and
          (arena.mark-eq? before after)
          (not (ast.ast-decl-must-use? same-runtime))
          (ast.ast-decl-must-use? same-marked)
          (ast.ast-decl-must-use? same-comptime)
          (ast.ast-decl-must-use? same-unsafe)
          (not (ast.ast-decl-must-use? cleared-runtime))
          (not (ast.ast-decl-must-use? cleared-comptime))
          (ast.ast-decl-comptime-only? cleared-comptime)
          (ast.ast-decl-must-use? marked)
          (ast.ast-decl-must-use? comptime-decl)
          (ast.ast-decl-must-use? generated-decl)
          (ast.ast-decl-must-use? unsafe-decl)
          (ast.ast-decl-comptime-only? unsafe-decl))
        (io.panic "aggregate marker wrapper semantics or allocation changed")))))

;; In-place writes below the protected floor are undone by the restore (#8757).
;; Two writes to one persistent node restore to its parsed form, a write above
;; the floor is not journaled and survives, and a floor of 0 drops the journal.
(define (compiler-ast-protected-restore-ok?) : bool
  (let
    [base : i64 (ast.ast-node-pool-len)]
    [kept : i64 (ast.ast-node-push (Var cbi.compiler-builtin-id-fix-input))]
    [_floor : unit (ast.ast-node-protected-floor-set! (ast.ast-node-pool-len))]
    [above : i64 (ast.ast-node-push (Var cbi.compiler-builtin-id-fix-cond))]
    (ast.ast-node-set! kept (Literal (ast.ast-lit-int 7)))
    (ast.ast-node-set! kept (Literal (ast.ast-lit-int 8)))
    (ast.ast-node-set! above (Literal (ast.ast-lit-int 9)))
    (let
      [journaled : i64 (ast-node-protected-journal-count)]
      [rewritten : bool
        (match (ast.ast-node-get kept)
          [(Literal _) true]
          [_ false])]
      (ast.ast-node-protected-restore!)
      (let
        [restored : bool
          (match (ast.ast-node-get kept)
            [(Var id) (= id cbi.compiler-builtin-id-fix-input)]
            [_ false])]
        [above-kept : bool
          (match (ast.ast-node-get above)
            [(Literal _) true]
            [_ false])]
        [emptied : bool (= (ast-node-protected-journal-count) 0)]
        (ast.ast-node-set! kept (Literal (ast.ast-lit-int 10)))
        (let
          [noted-again : bool (= (ast-node-protected-journal-count) 1)]
          (ast.ast-node-protected-floor-set! 0)
          (let
            [dropped : bool (= (ast-node-protected-journal-count) 0)]
            (ast.ast-node-pool-reset-to! base)
            (and
              (= journaled 2)
              rewritten
              restored
              above-kept
              emptied
              noted-again
              dropped)))))))

(cfg
  test
  (test
    compiler-ast-protected-node-restore
    (unless
      (compiler-ast-protected-restore-ok?)
      (io.panic "in-place writes below the protected floor were not undone"))))

;; A batch gives each file a pool of its own and frees it with the file (#13499).
;; The journal that grew while such a pool was installed must not lie in it.
(cfg
  test
  (define (ast-journal-outlives-pool-check!) : unit
    (let
      [saved : ast.AstPoolSelection (ast.ast-pool-selection-save)]
      [span : dirty_support.TestDirtyArenaSpan
        (dirty_support.test-dirty-arena-span 4194304 (cast 0xA5 : u8))]
      [pools : ast.AstNodePoolContext
        (ast.ast-node-pool-context-new-with-capacities-in-arena
          64
          16
          span.arena)]
      [_install : unit
        (unsafe
          (ast.ast-node-pool-context-install! pools))]
      [kept : i64 (ast.ast-node-push (Var cbi.compiler-builtin-id-fix-input))]
      [full : i64
        (/
          (array-length ast.ast-node-protected-journal)
          ast.ast-node-protected-journal-stride)]
      (ast.ast-node-protected-floor-set! (ast.ast-node-pool-len))
      ;; One write more than the journal holds makes it grow.
      (for [value (iterator.range 0 (+ full 1))]
        (ast.ast-node-set! kept (Literal (ast.ast-lit-int value))))
      (let
        [address : u64
          (unsafe
            (ptr->int (__tl_array-data ast.ast-node-protected-journal)))]
        [grown : bool
          (>
            (array-length ast.ast-node-protected-journal)
            (* full ast.ast-node-protected-journal-stride))]
        [in-pool : bool
          (dirty_support.test-dirty-arena-contains? (& span) address 8)]
        (ast.ast-node-protected-restore!)
        (let
          [restored : bool
            (match (ast.ast-node-get kept)
              [(Var id) (= id cbi.compiler-builtin-id-fix-input)]
              [_ false])]
          (ast.ast-node-protected-floor-set! 0)
          (unsafe
            (ast.ast-pool-selection-restore! saved))
          (dirty_support.test-dirty-arena-release (& span))
          (dirty_support.test-dirty-require grown "the journal grew")
          (dirty_support.test-dirty-require restored "the node was restored")
          (dirty_support.test-dirty-require
            (not in-pool)
            "the journal lies in the pool of the file that grew it"))))))

(cfg
  test
  (test
    compiler-ast-protected-journal-outlives-pool
    (ast-journal-outlives-pool-check!)))

(define (ast-children-test-walk-ids
  [expr-id : i64]
  [scratch : (&mut scratch ast.AstExprList)]
  [target : i64]
  [replacement : i64]) : i64
  (let
    [start : i64 scratch.len]
    [expr : ast.AstExpr (ast.ast-node-get expr-id)]
    (ast.ast-expr-ref-child-ids-into! (& expr) scratch)
    (let
      [end : i64 scratch.len]
      [changed? : bool false]
      [index : i64 start]
      (while (< index end)
        (let
          [orig : i64 (ast.ast-expr-list-get (& (deref scratch)) index -1)]
          [next : i64
            (if (= orig target)
              replacement
              orig)]
          (when
            (!= next orig)
            (ast.ast-expr-list-set! scratch index next)
            (set! changed? true)))
        (set! index (+ index 1)))
      (if changed?
        (let
          [rebuilt : ast.AstExpr
            (ast.ast-expr-with-child-ids-from
              (ast.ast-node-get expr-id)
              (& (deref scratch))
              start)]
          (ast.ast-expr-list-truncate! scratch start)
          (ast.ast-node-push rebuilt))
        (begin
          (ast.ast-expr-list-truncate! scratch start)
          expr-id)))))

(define (ast-children-test-walk-all
  [expr-id : i64]
  [scratch : (&mut scratch ast.AstExprChildList)]
  [target-expr : i64]
  [repl-expr : i64]
  [target-ty-id : i64]
  [repl-ty-id : i64]
  [rewrite-ty-pat? : bool]) : i64
  (let
    [start : i64 scratch.len]
    [expr : ast.AstExpr (ast.ast-node-get expr-id)]
    (ast.ast-expr-children-into! expr scratch)
    (let
      [end : i64 scratch.len]
      [changed? : bool false]
      [index : i64 start]
      (while (< index end)
        (match (ast.ast-expr-child-list-get
          (& (deref scratch))
          index
          (ast.ast-expr-child-fallback))
          [(ast.AstExprChild.Expr id)
            (when
              (= id target-expr)
              (ast.ast-expr-child-list-set!
                scratch
                index
                (ast.AstExprChild.Expr repl-expr))
              (set! changed? true))]
          [(ast.AstExprChild.TypeId id)
            (when
              (= id target-ty-id)
              (ast.ast-expr-child-list-set!
                scratch
                index
                (ast.AstExprChild.TypeId repl-ty-id))
              (set! changed? true))]
          [(ast.AstExprChild.Type ty)
            (when
              rewrite-ty-pat?
              (match ty
                [(ast.AstType.I64)
                  (ast.ast-expr-child-list-set!
                    scratch
                    index
                    (ast.AstExprChild.Type ast.AstType.Bool))
                  (set! changed? true)]
                [_ unit]))]
          [(ast.AstExprChild.Pattern pat)
            (when
              rewrite-ty-pat?
              (match pat
                [(ast.AstPattern.Wildcard)
                  (ast.ast-expr-child-list-set!
                    scratch
                    index
                    (ast.AstExprChild.Pattern (ast.AstPattern.Binding 99)))
                  (set! changed? true)]
                [_ unit]))])
        (set! index (+ index 1)))
      (if changed?
        (let
          [rebuilt : ast.AstExpr
            (ast.ast-expr-with-children-from!
              (ast.ast-node-get expr-id)
              scratch
              start)]
          (ast.ast-expr-child-list-truncate! scratch start)
          (ast.ast-node-push rebuilt))
        (begin
          (ast.ast-expr-child-list-truncate! scratch start)
          expr-id)))))

(define (compiler-ast-child-ids-into-and-from-ok?) : bool
  (let
    [base-pool : i64 (ast.ast-node-pool-len)]
    [e0 : i64 (ast.ast-node-push (ast.AstExpr.Literal (ast.ast-lit-int 1)))]
    [e1 : i64 (ast.ast-node-push (ast.AstExpr.Literal (ast.ast-lit-int 2)))]
    [e2 : i64 (ast.ast-node-push (ast.AstExpr.Literal (ast.ast-lit-int 3)))]
    [e3 : i64 (ast.ast-node-push (ast.AstExpr.Literal (ast.ast-lit-int 4)))]
    [bin-id : i64
      (ast.ast-node-push (ast.AstExpr.Binary ast.AstBinOp.Add e0 e1))]
    [args : ast.AstExprList (ast.ast-expr-list-with-capacity 3)]
    [_p0 : unit (ast.ast-expr-list-push (&mut args) e0)]
    [_p1 : unit (ast.ast-expr-list-push (&mut args) e1)]
    [_p2 : unit (ast.ast-expr-list-push (&mut args) e2)]
    [call-id : i64 (ast.ast-node-push (ast.AstExpr.Call e0 args))]
    [step-slots : ast.AstExprList (ast.ast-expr-list-with-capacity 4)]
    [_s0 : unit (ast.ast-expr-list-push (&mut step-slots) e0)]
    [_s1 : unit (ast.ast-expr-list-push (&mut step-slots) -1)]
    [_s2 : unit (ast.ast-expr-list-push (&mut step-slots) e1)]
    [_s3 : unit (ast.ast-expr-list-push (&mut step-slots) e2)]
    [step-id : i64 (ast.ast-node-push (ast.AstExpr.ForOwnedStep step-slots))]
    ;; Pre-populated scratch buffer with sentinel prefix to test non-zero `start`
    ;; and `ast-expr-list-truncate!` restoration with zero arena/pool growth.
    [scratch : ast.AstExprList (ast.ast-expr-list-with-capacity 16)]
    [_pre0 : unit (ast.ast-expr-list-push (&mut scratch) 777)]
    [_pre1 : unit (ast.ast-expr-list-push (&mut scratch) 888)]
    [pool-before : i64 (ast.ast-node-pool-len)]
    [mark-before : arena.ArenaMark (arena.mark)]
    [same-bin : i64 (ast-children-test-walk-ids bin-id (&mut scratch) -999 e3)]
    [same-call : i64
      (ast-children-test-walk-ids call-id (&mut scratch) -999 e3)]
    [same-step : i64
      (ast-children-test-walk-ids step-id (&mut scratch) -999 e3)]
    [mark-after : arena.ArenaMark (arena.mark)]
    [pool-after : i64 (ast.ast-node-pool-len)]
    [new-bin : i64 (ast-children-test-walk-ids bin-id (&mut scratch) e1 e3)]
    [new-call : i64 (ast-children-test-walk-ids call-id (&mut scratch) e1 e3)]
    [new-step : i64 (ast-children-test-walk-ids step-id (&mut scratch) e1 e3)]
    [ok : bool
      (and
        (= same-bin bin-id)
        (= same-call call-id)
        (= same-step step-id)
        (arena.mark-eq? mark-before mark-after)
        (= pool-before pool-after)
        (= scratch.len 2)
        (= (ast.ast-expr-list-get (& scratch) 0 0) 777)
        (= (ast.ast-expr-list-get (& scratch) 1 0) 888)
        (!= new-bin bin-id)
        (!= new-call call-id)
        (!= new-step step-id)
        (match (ast.ast-node-get new-bin)
          [(ast.AstExpr.Binary _ ra rb) (and (= ra e0) (= rb e3))]
          [_ false])
        (match (ast.ast-node-get new-call)
          [(ast.AstExpr.Call rf rargs)
            (and
              (= rf e0)
              (= (ast.ast-expr-list-len (& rargs)) 3)
              (= (ast.ast-expr-list-get (& rargs) 0 0) e0)
              (= (ast.ast-expr-list-get (& rargs) 1 0) e3)
              (= (ast.ast-expr-list-get (& rargs) 2 0) e2))]
          [_ false])
        (match (ast.ast-node-get new-step)
          [(ast.AstExpr.ForOwnedStep slots)
            (and
              (= (ast.ast-expr-list-get (& slots) 0 0) e0)
              (= (ast.ast-expr-list-get (& slots) 1 0) -1)
              (= (ast.ast-expr-list-get (& slots) 2 0) e3)
              (= (ast.ast-expr-list-get (& slots) 3 0) e2))]
          [_ false]))]
    (ast.ast-node-pool-reset-to! base-pool)
    ok))

(define (compiler-ast-children-into-and-with-children-ok?) : bool
  (let
    [base-pool : i64 (ast.ast-node-pool-len)]
    [base-ty : i64 (ast.ty-node-pool-len)]
    [e0 : i64 (ast.ast-node-push (ast.AstExpr.Literal (ast.ast-lit-int 10)))]
    [e1 : i64 (ast.ast-node-push (ast.AstExpr.Literal (ast.ast-lit-int 20)))]
    [e2 : i64 (ast.ast-node-push (ast.AstExpr.Literal (ast.ast-lit-int 30)))]
    [e3 : i64 (ast.ast-node-push (ast.AstExpr.Literal (ast.ast-lit-int 40)))]
    [t0 : i64 (ast.ty-node-push (& (ast.AstType.I64)))]
    [t1 : i64 (ast.ty-node-push (& (ast.AstType.Bool)))]
    [ann-id : i64 (ast.ast-node-push (ast.AstExpr.Ann e0 t0))]
    [mk-id : i64 (ast.ast-node-push (ast.AstExpr.FixedMakeArray t0 e0))]
    [let-bindings : ast.AstLetBindingList
      (ast.ast-let-binding-list-with-capacity 1)]
    [_lb : unit
      (ast.ast-let-binding-list-push
        (&mut let-bindings)
        (ast.AstLetBinding.Binding 1 (ast.AstMaybeType.Some ast.AstType.I64) e0))]
    [let-id : i64
      (ast.ast-node-push
        (ast.AstExpr.Let (box (ast.AstLet.Let let-bindings e1))))]
    [match-arms : ast.AstMatchArmList (ast.ast-match-arm-list-with-capacity 1)]
    [_ma : unit
      (ast.ast-match-arm-list-push
        (&mut match-arms)
        (ast.AstMatchArm.Arm ast.AstPattern.Wildcard e1))]
    [match-id : i64
      (ast.ast-node-push
        (ast.AstExpr.Match (box (ast.AstMatch.Match e0 match-arms))))]
    [fe-id : i64
      (ast.ast-node-push
        (ast.AstExpr.Foreach
          (box (ast.AstForeach.Foreach 7 ast.AstType.I64 e0 e1 e2))))]
    [fe2-id : i64
      (ast.ast-node-push
        (ast.AstExpr.Foreach
          (box
            (ast.AstForeach.Foreach2
              7
              ast.AstType.I64
              e0
              e1
              8
              ast.AstType.I64
              e1
              e2
              e0))))]
    [scratch : ast.AstExprChildList (ast.ast-expr-child-list-with-capacity 32)]
    [_pre : unit
      (ast.ast-expr-child-list-push (&mut scratch) (ast.AstExprChild.Expr 555))]
    [pool-before : i64 (ast.ast-node-pool-len)]
    [mark-before : arena.ArenaMark (arena.mark)]
    [same-ann : i64
      (ast-children-test-walk-all ann-id (&mut scratch) -999 e3 -999 t1 false)]
    [same-let : i64
      (ast-children-test-walk-all let-id (&mut scratch) -999 e3 -999 t1 false)]
    [same-match : i64
      (ast-children-test-walk-all match-id (&mut scratch) -999 e3 -999 t1 false)]
    [same-fe : i64
      (ast-children-test-walk-all fe-id (&mut scratch) -999 e3 -999 t1 false)]
    [same-fe2 : i64
      (ast-children-test-walk-all fe2-id (&mut scratch) -999 e3 -999 t1 false)]
    [mark-after : arena.ArenaMark (arena.mark)]
    [pool-after : i64 (ast.ast-node-pool-len)]
    ;; Changed rebuilds across TypeId, inline Type, Pattern, Foreach2, and
    ;; a direct `ast-expr-with-children-from!` call.
    [new-ann : i64
      (ast-children-test-walk-all ann-id (&mut scratch) e0 e3 t0 t1 false)]
    [new-mk : i64
      (ast-children-test-walk-all mk-id (&mut scratch) -999 e3 t0 t1 false)]
    [new-let : i64
      (ast-children-test-walk-all let-id (&mut scratch) e1 e3 -999 t1 true)]
    [new-match : i64
      (ast-children-test-walk-all match-id (&mut scratch) -999 e3 -999 t1 true)]
    [new-fe : i64
      (ast-children-test-walk-all fe-id (&mut scratch) e1 e3 -999 t1 true)]
    [new-fe2 : i64
      (ast-children-test-walk-all fe2-id (&mut scratch) e2 e3 -999 t1 true)]
    [direct-children : ast.AstExprChildList
      (ast.ast-expr-children (ast.ast-node-get ann-id))]
    [_set0 : unit
      (ast.ast-expr-child-list-set!
        (&mut direct-children)
        0
        (ast.AstExprChild.Expr e2))]
    [direct-rebuilt : ast.AstExpr
      (ast.ast-expr-with-children-from!
        (ast.ast-node-get ann-id)
        (&mut direct-children)
        0)]
    [ok : bool
      (and
        (= same-ann ann-id)
        (= same-let let-id)
        (= same-match match-id)
        (= same-fe fe-id)
        (= same-fe2 fe2-id)
        (arena.mark-eq? mark-before mark-after)
        (= pool-before pool-after)
        (= scratch.len 1)
        (match (ast.ast-expr-child-list-get
          (& scratch)
          0
          (ast.ast-expr-child-fallback))
          [(ast.AstExprChild.Expr id) (= id 555)]
          [_ false])
        (match (ast.ast-node-get new-ann)
          [(ast.AstExpr.Ann ra rt) (and (= ra e3) (= rt t1))]
          [_ false])
        (match (ast.ast-node-get new-mk)
          [(ast.AstExpr.FixedMakeArray rt ra) (and (= rt t1) (= ra e0))]
          [_ false])
        (match (ast.ast-node-get new-let)
          [(ast.AstExpr.Let payload)
            (match (& (__tl-box-place payload))
              [(ast.AstLet.Let bs body)
                (and
                  (= body e3)
                  (match (ast.ast-let-binding-list-get
                    bs
                    0
                    (ast.ast-let-binding-fallback))
                    [(ast.AstLetBinding.Binding
                        _
                        (ast.AstMaybeType.Some (ast.AstType.Bool))
                        init)
                      (= init e0)]
                    [_ false]))])]
          [_ false])
        (match (ast.ast-node-get new-match)
          [(ast.AstExpr.Match payload)
            (match (& (__tl-box-place payload))
              [(ast.AstMatch.Match scr arms)
                (and
                  (= scr e0)
                  (match (ast.ast-match-arm-list-get
                    arms
                    0
                    (ast.ast-match-arm-fallback))
                    [(ast.AstMatchArm.Arm (ast.AstPattern.Binding 99) body)
                      (= body e1)]
                    [_ false]))])]
          [_ false])
        (match (ast.ast-node-get new-fe)
          [(ast.AstExpr.Foreach payload)
            (match (& (__tl-box-place payload))
              [(ast.AstForeach.Foreach 7 (ast.AstType.Bool) a b d)
                (and (= a e0) (= b e3) (= d e2))]
              [_ false])]
          [_ false])
        (match (ast.ast-node-get new-fe2)
          [(ast.AstExpr.Foreach payload)
            (match (& (__tl-box-place payload))
              [(ast.AstForeach.Foreach2
                  7
                  (ast.AstType.Bool)
                  a0
                  b0
                  8
                  (ast.AstType.Bool)
                  a1
                  b1
                  d)
                (and (= a0 e0) (= b0 e1) (= a1 e1) (= b1 e3) (= d e0))]
              [_ false])]
          [_ false])
        (match direct-rebuilt
          [(ast.AstExpr.Ann ra rt) (and (= ra e2) (= rt t0))]
          [_ false]))]
    (ast.ast-node-pool-reset-to! base-pool)
    (ast.ty-node-pool-reset-to! base-ty)
    ok))

(cfg
  test
  (test
    compiler-ast-child-ids-into-and-from
    (unless
      (compiler-ast-child-ids-into-and-from-ok?)
      (io.panic
        "ast-expr-child-ids-into! / ast-expr-with-child-ids-from failed"))))

(cfg
  test
  (test
    compiler-ast-children-into-and-with-children
    (unless
      (compiler-ast-children-into-and-with-children-ok?)
      (io.panic
        "ast-expr-children-into! or ast-expr-with-children-from! failed"))))

(define (compiler-ast-peel-lifecycle-ok?) : bool
  (let
    [span1 : ast.AstSourceSpan (ast.AstSourceSpan 1 1 1 5)]
    [span2 : ast.AstSourceSpan (ast.AstSourceSpan 2 1 2 9)]
    [pools : ast.AstNodePoolContext
      (ast.ast-node-pool-context-new-with-capacities 64 16)]
    [bases : i64 (ast.ast-node-pool-context-expr-segment-bases (& pools))]
    [leaf-a : i64
      (ast.ast-node-pool-context-expr-push pools (Literal (ast.ast-lit-int 11)))]
    [leaf-b : i64
      (ast.ast-node-pool-context-expr-push pools (Literal (ast.ast-lit-int 22)))]
    [s1 : i64
      (ast.ast-node-pool-context-expr-push pools (Spanned leaf-a span1))]
    [m1 : i64
      (ast.ast-node-pool-context-expr-push pools (MacroExpansion s1 0 0))]
    [s2 : i64 (ast.ast-node-pool-context-expr-push pools (Spanned m1 span2))]
    [m2 : i64
      (ast.ast-node-pool-context-expr-push pools (MacroExpansion s2 1 1))]
    [step1-ok : bool
      (and
        (= (ast.ast-expr-segment-bases-peel-id bases m2 true) leaf-a)
        (= (ast.ast-expr-segment-bases-peel-id bases s2 false) m1)
        (match (ast.ast-node-pool-context-expr-get-unspanned (& pools) m2)
          [(Literal _) true]
          [_ false]))]
    [_
      : unit
      ;; Semantic non-wrapper rewrite preserves peel topology.
      (ast.ast-node-pool-context-expr-set!
        pools
        leaf-a
        (& (ast.AstExpr.Var cbi.compiler-builtin-id-fix-input)))]
    [step2-ok : bool
      (match (ast.ast-expr-segment-bases-get-unspanned bases m2)
        [(Var name) (= name cbi.compiler-builtin-id-fix-input)]
        [_ false])]
    [_
      : unit
      ;; Retarget inner wrapper to a different leaf; outer wrappers must see leaf-b.
      (ast.ast-node-pool-context-expr-set!
        pools
        s1
        (& (ast.AstExpr.Spanned leaf-b span1)))]
    [step3-ok : bool
      (= (ast.ast-expr-segment-bases-peel-id bases m2 true) leaf-b)]
    [_ : unit
      (begin
        ;; Turn a wrapper into a leaf, then turn leaf-b into a forward wrapper.
        (ast.ast-node-pool-context-expr-set!
          pools
          m1
          (& (ast.AstExpr.Literal (ast.ast-lit-int 33))))
        (let
          [later : i64
            (ast.ast-node-pool-context-expr-push
              pools
              (Literal (ast.ast-lit-int 44)))]
          (ast.ast-node-pool-context-expr-set!
            pools
            leaf-b
            (& (ast.AstExpr.Spanned later span2)))))]
    [step4-ok : bool (= (ast.ast-expr-segment-bases-peel-id bases m2 true) m1)]
    ;; Truncate back past the dirty rewrite and reuse ids with fresh chains.
    [_ : unit (ast.ast-node-pool-context-expr-truncate! pools leaf-b)]
    [reused-leaf : i64
      (ast.ast-node-pool-context-expr-push pools (Literal (ast.ast-lit-int 55)))]
    [reused-wrap : i64
      (ast.ast-node-pool-context-expr-push pools (Spanned reused-leaf span1))]
    [step5-ok : bool
      (and
        (= reused-leaf leaf-b)
        (=
          (ast.ast-expr-segment-bases-peel-id bases reused-wrap true)
          reused-leaf))]
    ;; Whole-pool reset (O(1)) and reuse.
    [_ : unit (ast.ast-node-pool-context-expr-truncate! pools 0)]
    [fresh-leaf : i64
      (ast.ast-node-pool-context-expr-push pools (Literal (ast.ast-lit-int 66)))]
    [fresh-wrap : i64
      (ast.ast-node-pool-context-expr-push
        pools
        (MacroExpansion fresh-leaf 2 0))]
    [step6-ok : bool
      (and
        (= fresh-leaf 0)
        (=
          (ast.ast-expr-segment-bases-peel-id bases fresh-wrap true)
          fresh-leaf))]
    ;; Active pool + protected restore path.
    [active-base : i64 (ast.ast-node-pool-len)]
    [a-leaf : i64 (ast.ast-node-push (Literal (ast.ast-lit-int 77)))]
    [a-wrap : i64 (ast.ast-node-push (Spanned a-leaf span1))]
    [_ : unit (ast.ast-node-protected-floor-set! (ast.ast-node-pool-len))]
    [_ : unit (ast.ast-node-set! a-wrap (Literal (ast.ast-lit-int 88)))]
    [active-before-restore : bool
      (=
        (ast.ast-expr-segment-bases-peel-id
          ast.ast-node-pool-segment-bases
          a-wrap
          true)
        a-wrap)]
    [_ : unit (ast.ast-node-protected-restore!)]
    [_ : unit (ast.ast-node-protected-floor-set! 0)]
    [active-after-restore : bool
      (=
        (ast.ast-expr-segment-bases-peel-id
          ast.ast-node-pool-segment-bases
          a-wrap
          true)
        a-leaf)]
    [_ : unit (ast.ast-node-pool-reset-to! active-base)]
    (and
      step1-ok
      step2-ok
      step3-ok
      step4-ok
      step5-ok
      step6-ok
      active-before-restore
      active-after-restore)))

;; The tests below extend the truncation at the end of the lifecycle above to
;; whole pools. One pool is dirtied and reused: its new segments, slot tables,
;; index and child lists come from a dirty arena, a first generation of nodes
;; crosses a segment boundary, and the cursors are truncated before a second
;; generation is pushed over the same slots. The reference pool gets the second
;; generation alone, on zero-filled segments.
(cfg
  test
  (defstruct AstDirtyPools
    (span dirty_support.TestDirtyArenaSpan)
    (pools ast.AstNodePoolContext)
    (expr-storage i64)
    (type-storage i64)))

(cfg
  test
  (define (ast-dirty-pools-new [pattern : u8]) : AstDirtyPools
    (let
      [span : dirty_support.TestDirtyArenaSpan
        (dirty_support.test-dirty-arena-span 4194304 pattern)]
      [pools : ast.AstNodePoolContext
        (ast.ast-node-pool-context-new-with-capacities 1 1)]
      [cell : (MutPtr ast.AstExprNodePoolState)
        (ast.ast-expr-pool-cell-ptr pools.expr-pool)]
      [cursor : (MutPtr ast.AstTypePoolCursor)
        (ast-type-node-pool-test-cursor
          (& (ast.ast-type-pool-cell-read pools.type-pool)))]
      [expr-storage : i64
        (unsafe
          (deref cell).storage-arena)]
      [type-storage : i64
        (unsafe
          (deref cursor).storage-arena)]
      ;; Later segments and lists then reuse the dirty span.
      (unsafe
        (set! (deref cell).storage-arena span.arena)
        (set! (deref cursor).storage-arena span.arena))
      (AstDirtyPools span pools expr-storage type-storage))))

(cfg
  test
  (define (ast-dirty-pools-release! [dirty : (& AstDirtyPools)]) : unit
    (dirty_support.test-dirty-arena-release (& dirty.span))
    (unsafe
      ;; lint-allow: raw-arena-op -- the pool's first segments, detached above.
      (arena.destroy (arena.from-raw-handle dirty.expr-storage))
      ;; lint-allow: raw-arena-op -- the pool's first segments, detached above.
      (arena.destroy (arena.from-raw-handle dirty.type-storage)))))

;; Pushes `steps` types, allocating their lists in `storage`; `seed` keeps the
;; generations apart.
(cfg
  test
  (define (ast-dirty-push-types!
    [storage : i64]
    [pools : ast.AstNodePoolContext]
    [steps : i64]
    [seed : i64]) : unit
    (in-arena
      (unsafe
        (arena.from-raw-handle storage))
      (ast-dirty-push-types-here! pools steps seed))))

(cfg
  test
  (define (ast-dirty-push-types-here!
    [pools : ast.AstNodePoolContext]
    [steps : i64]
    [seed : i64]) : unit
    (let
      [near : i64 (- (ast.ast-node-pool-context-type-len pools) 1)]
      [cell : u64 (ast.ast-type-pool-cell-cursor pools.type-pool)]
      (for [step (iterator.range 0 steps)]
        (let
          [items : (__tl_dyn-array i64) (__tl_make-array near 0 near)]
          [node : ast.AstType
            (match (% step 8)
              [1 (Region (+ seed step) near)]
              [2 (Ref (+ seed step) near)]
              [3 (Tuple (ast.ast-type-pool-list-intern! cell (& items) 3))]
              [4 (Func (ast.ast-type-pool-list-intern! cell (& items) 2) near)]
              [5 (Array near (+ seed step))]
              [6
                (match (% (/ (+ seed step) 8) 4)
                  [0 (I32)]
                  [1 (Bool)]
                  [2 (F64)]
                  [_ (String)])]
              [_ (Var (+ seed step))])]
          (set! near (ast.ast-node-pool-context-type-push pools node)))))))

;; Pushes expressions `from..to`. Kinds repeat every eight ids, shifted by
;; `seed`: leaves, a cast, a child list grown in `storage`, a chain of nested
;; wrappers and a wrapper around an older node, which may lie below a
;; truncation mark.
(cfg
  test
  (define (ast-dirty-push-exprs!
    [storage : i64]
    [pools : ast.AstNodePoolContext]
    [from : i64]
    [to : i64]
    [seed : i64]) : unit
    (in-arena
      (unsafe
        (arena.from-raw-handle storage))
      (ast-dirty-push-exprs-here! pools from to seed))))

(cfg
  test
  (define (ast-dirty-push-exprs-here!
    [pools : ast.AstNodePoolContext]
    [from : i64]
    [to : i64]
    [seed : i64]) : unit
    (let
      [type-len : i64 (ast.ast-node-pool-context-type-len pools)]
      (for [k (iterator.range from to)]
        (let
          [span : ast.AstSourceSpan (ast.ast-source-span (+ k seed) 1 k 9)]
          [node : ast.AstExpr
            (match (if (< k 9)
              0
              (% (+ k seed) 8))
              [1 (Var (+ seed (+ k 100)))]
              [2 (Spanned (- k 1) span)]
              [3 (MacroExpansion (- k 1) seed 0)]
              [4 (Spanned (- k 1) span)]
              [5 (Cast (- k 1) (% (* k 7) type-len))]
              [6
                (let
                  [children : ast.AstExprList (ast.ast-expr-list-new)]
                  (for [back (iterator.range 1 10)]
                    (ast.ast-expr-list-push (&mut children) (- k back)))
                  (Begin children))]
              [7 (Spanned (- k 7) span)]
              [_ (Literal (ast.ast-lit-int (+ k seed)))])]
          (dirty_support.test-dirty-require-i64-eq
            (ast.ast-node-pool-context-expr-push pools node)
            k
            "expression ids continue from the cursor"))))))

(cfg
  test
  (define (ast-dirty-list-eq?
    [a : (& a ast.AstExprList)]
    [b : (& b ast.AstExprList)]) : bool
    (and
      (= a.len b.len)
      (<= a.len (ast.ast-expr-list-capacity a))
      (all? [index (iterator.range 0 a.len)]
        (=
          (ast.ast-expr-list-get a index -1)
          (ast.ast-expr-list-get b index -2))))))

(cfg
  test
  (define (ast-dirty-expr-eq? [a : (& a ast.AstExpr)] [b : (& b ast.AstExpr)]) : bool
    (match a
      [(Var x)
        (match b
          [(Var y) (= x y)]
          [_ false])]
      [(Spanned x left)
        (match b
          [(Spanned y right) (and (= x y) (ast.ast-source-span-eq? left right))]
          [_ false])]
      [(MacroExpansion x p q)
        (match b
          [(MacroExpansion y r s) (and (= x y) (= p r) (= q s))]
          [_ false])]
      [(Cast x t)
        (match b
          [(Cast y u) (and (= x y) (= t u))]
          [_ false])]
      [(Begin xs)
        (match b
          [(Begin ys) (ast-dirty-list-eq? xs ys)]
          [_ false])]
      [(Literal (Int x _))
        (match b
          [(Literal (Int y _)) (= x y)]
          [_ false])]
      [_ false])))

;; Whether every row, source view and unwrap answer below the cursor is the
;; reference's and names only ids of the active pools.
(cfg
  test
  (define (ast-dirty-check-exprs!
    [actual : ast.AstNodePoolContext]
    [expected : ast.AstNodePoolContext]) : unit
    (let
      [len : i64 (ast.ast-node-pool-context-expr-len actual)]
      [type-len : i64 (ast.ast-node-pool-context-type-len actual)]
      [bases : i64 (ast.ast-node-pool-context-expr-segment-bases (& actual))]
      [expected-bases : i64
        (ast.ast-node-pool-context-expr-segment-bases (& expected))]
      [state : ast.AstExprNodePoolState
        (ast.ast-expr-pool-cell-read actual.expr-pool)]
      [expected-state : ast.AstExprNodePoolState
        (ast.ast-expr-pool-cell-read expected.expr-pool)]
      (dirty_support.test-dirty-require-i64-eq
        len
        (ast.ast-node-pool-context-expr-len expected)
        "both expression cursors agree")
      (for [id (iterator.range 0 len)]
        (let
          [node : ast.AstExpr
            (ast.ast-node-pool-context-expr-get (& actual) id)]
          [wanted : ast.AstExpr
            (ast.ast-node-pool-context-expr-get (& expected) id)]
          [children : ast.AstExprList (ast.ast-expr-ref-child-ids (& node))]
          (dirty_support.test-dirty-require
            (ast-dirty-expr-eq? (& node) (& wanted))
            "a reused expression row holds the node pushed last")
          (for [index (iterator.range 0 children.len)]
            (let
              [child : i64 (ast.ast-expr-list-get (& children) index -1)]
              (dirty_support.test-dirty-require
                (and (>= child 0) (< child len))
                "every child id lies in the active pool")))
          (match (& node)
            [(Cast _ ty)
              (dirty_support.test-dirty-require
                (and (>= ty 0) (< ty type-len))
                "every type id lies in the active pool")]
            [_ unit])
          (dirty_support.test-dirty-require
            (ast-maybe-source-span-eq?
              (ast.ast-expr-node-pool-state-view-span (& state) id)
              (ast.ast-expr-node-pool-state-view-span (& expected-state) id))
            "the view span is the reference's")
          (dirty_support.test-dirty-require-i64-eq
            (ast.ast-expr-segment-bases-peel-id bases id true)
            (ast.ast-expr-segment-bases-peel-id expected-bases id true)
            "the unwrapped id is the reference's")))
      (dirty_support.test-dirty-require
        (ast-expr-node-pool-state-span-oracle-ok? (& state))
        "every span word agrees with its reused row"))))

(cfg
  test
  (define (ast-dirty-type-list-eq?
    [a-bases : i64]
    [a : i64]
    [b-bases : i64]
    [b : i64]
    [limit : i64]) : bool
    (and
      (ast.ast-type-list-store-valid? a-bases a)
      (ast.ast-type-list-store-valid? b-bases b)
      (=
        (ast.ast-type-list-store-len a-bases a)
        (ast.ast-type-list-store-len b-bases b))
      (all? [index (iterator.range 0 (ast.ast-type-list-store-len a-bases a))]
        (let
          [item : i64 (ast.ast-type-list-store-get a-bases a index)]
          (and
            (>= item 0)
            (< item limit)
            (= item (ast.ast-type-list-store-get b-bases b index))))))))

;; Row `id` of both pools. List ids may differ: truncation keeps the lists of
;; the discarded generation. Every child id is below its parent's.
(cfg
  test
  (define (ast-dirty-type-eq? [a-bases : i64] [b-bases : i64] [id : i64]) : bool
    (let
      [a : ast.AstType (ast.ast-type-segment-bases-get a-bases id)]
      [b : ast.AstType (ast.ast-type-segment-bases-get b-bases id)]
      (match (& a)
        [(Tuple xs)
          (match (& b)
            [(Tuple ys) (ast-dirty-type-list-eq? a-bases xs b-bases ys id)]
            [_ false])]
        [(Func xs x)
          (match (& b)
            [(Func ys y)
              (and
                (= x y)
                (< x id)
                (ast-dirty-type-list-eq? a-bases xs b-bases ys id))]
            [_ false])]
        [(or (Region _ x) (Ref _ x) (Array x _))
          (and (>= x 0) (< x id) (ast.ty-node-shallow-ref-eq? (& a) (& b)))]
        [_ (ast.ty-node-shallow-ref-eq? (& a) (& b))]))))

(cfg
  test
  (define (ast-dirty-check-types!
    [actual : ast.AstNodePoolContext]
    [expected : ast.AstNodePoolContext]) : unit
    (let
      [len : i64 (ast.ast-node-pool-context-type-len actual)]
      [bases : i64 (ast.ast-node-pool-context-type-segment-bases actual)]
      [expected-bases : i64
        (ast.ast-node-pool-context-type-segment-bases expected)]
      (dirty_support.test-dirty-require-i64-eq
        len
        (ast.ast-node-pool-context-type-len expected)
        "both type cursors agree")
      (for [id (iterator.range 0 len)]
        (dirty_support.test-dirty-require
          (ast-dirty-type-eq? bases expected-bases id)
          "a reused type row holds the type pushed last")
        (dirty_support.test-dirty-require-i64-eq
          (cast (ast.ast-type-segment-bases-flags-get bases id) : i64)
          (cast (ast.ast-type-segment-bases-flags-get expected-bases id) : i64)
          "the flags are the reference's")))))

;; The newest child list grew twice in the dirty span: its unused capacity
;; still holds the pattern, and its length keeps reads inside the ids.
(cfg
  test
  (define (ast-dirty-check-list-storage!
    [span : (& span dirty_support.TestDirtyArenaSpan)]
    [pools : ast.AstNodePoolContext]) : unit
    (let
      [id : i64 (- (ast.ast-node-pool-context-expr-len pools) 1)]
      [found? : bool false]
      (while (and (not found?) (>= id 0))
        (match (ast.ast-node-pool-context-expr-get (& pools) id)
          [(Begin children)
            (let
              [capacity : i64 (ast.ast-expr-list-capacity (& children))]
              [tail : u64
                (+
                  (unsafe
                    (ptr->int (ast.ast-expr-list-data-ptr (& children))))
                  (cast (* children.len 8) : u64))]
              (dirty_support.test-dirty-require-i64-eq
                children.len
                9
                "the list holds nine ids")
              (dirty_support.test-dirty-require-i64-eq
                capacity
                16
                "the list grew from 4 to 16")
              (dirty_support.test-dirty-require
                (dirty_support.test-dirty-arena-range-matches?
                  span
                  tail
                  (* (- capacity children.len) 8))
                "unused list capacity holds the dirty pattern")
              (dirty_support.test-dirty-require-i64-eq
                (ast.ast-expr-list-get (& children) children.len -1)
                -1
                "a read past the length misses")
              (set! found? true))]
          [_ (-= id 1)]))
      (dirty_support.test-dirty-require
        found?
        "the generation has a child list"))))

;; Start of segment `segment` in the table at `bases`, whose biased entries
;; count `row-bytes` per id.
(cfg
  test
  (define (ast-dirty-segment-address
    [bases : i64]
    [segment : i64]
    [segment-bytes : i64]) : u64
    (cast
      (+
        (unsafe
          (ptr-read (ptr-offset (int->ptr bases : (Ptr i64)) segment)))
        (* segment segment-bytes))
      : u64)))

;; Nodes of a doomed generation rewritten in place, below the mark under the
;; protected floor and above it, before the truncation.
(cfg
  test
  (define (ast-dirty-rewrite! [pools : ast.AstNodePoolContext] [mark : i64]) : unit
    (let
      [len : i64 (ast.ast-node-pool-context-expr-len pools)]
      [span : ast.AstSourceSpan (ast.ast-source-span 90001 2 90001 3)]
      (ast.ast-node-protected-floor-set! mark)
      (for [back (iterator.range 1 9)]
        (when
          (>= (- mark back) 0)
          (ast.ast-node-pool-context-expr-set!
            pools
            (- mark back)
            (& (ast.AstExpr.Var (+ 70000 back))))))
      (for [ahead (iterator.range 16 200)]
        (ast.ast-node-pool-context-expr-set!
          pools
          (+ mark ahead)
          (&
            (if (= (% ahead 3) 0)
              (ast.AstExpr.Literal (ast.ast-lit-int ahead))
              (ast.AstExpr.Spanned (- (+ mark ahead) (% ahead 11)) span)))))
      (ast.ast-node-protected-restore!)
      (ast.ast-node-protected-floor-set! 0)
      (dirty_support.test-dirty-require-i64-eq
        (ast.ast-node-pool-context-expr-len pools)
        len
        "a rewrite never moves the cursor"))))

(cfg
  test
  (define (ast-dirty-pool-reuse-check!
    [pattern : u8]
    [expr-mark : i64]
    [type-steps : i64]
    [rewrite? : bool]) : unit
    (let
      [expr-size : i64 ast.ast-expr-node-pool-segment-size]
      [home : i64 (arena.tl_arena_make)]
      [expected : ast.AstNodePoolContext
        (ast.ast-node-pool-context-new-with-capacities-in-arena
          (* 2 expr-size)
          (* 2 ast.ast-type-node-pool-segment-size)
          home)]
      [dirty : AstDirtyPools (ast-dirty-pools-new pattern)]
      [actual : ast.AstNodePoolContext dirty.pools]
      [bases : i64 (ast.ast-node-pool-context-expr-segment-bases (& actual))]
      [type-bases : i64 (ast.ast-node-pool-context-type-segment-bases actual)]
      ;; The prefix both pools keep.
      [_prefix : unit
        (begin
          (ast-dirty-push-types! home expected type-steps 0)
          (ast-dirty-push-types! dirty.span.arena actual type-steps 0)
          (when
            (> expr-mark 0)
            (ast-dirty-push-exprs! home expected 0 expr-mark 0)
            (ast-dirty-push-exprs! dirty.span.arena actual 0 expr-mark 0)))]
      [type-mark : i64 (ast.ast-node-pool-context-type-len actual)]
      ;; The discarded generation crosses both segment boundaries.
      [_doomed : unit
        (begin
          (ast-dirty-push-types! dirty.span.arena actual 1200 100000)
          (ast-dirty-push-exprs!
            dirty.span.arena
            actual
            expr-mark
            (+ expr-size 600)
            3)
          (when rewrite? (ast-dirty-rewrite! actual expr-mark)))]
      [segment : u64 (ast-dirty-segment-address bases 1 (* expr-size 32))]
      [type-segment : u64
        (ast-dirty-segment-address
          type-bases
          1
          (* ast.ast-type-node-pool-segment-size 24))]
      (dirty_support.test-dirty-require
        (and
          (dirty_support.test-dirty-arena-contains?
            (& dirty.span)
            segment
            (* expr-size 32))
          (dirty_support.test-dirty-arena-contains?
            (& dirty.span)
            type-segment
            (* ast.ast-type-node-pool-segment-size 24)))
        "the second segments lie in the dirty span")
      ;; Rows past the cursor still hold the pattern: the segment was handed
      ;; out without initialization.
      (dirty_support.test-dirty-require
        (dirty_support.test-dirty-arena-range-matches?
          (& dirty.span)
          (+ segment (cast (* 600 32) : u64))
          (* (- expr-size 600) 32))
        "unwritten rows of the second segment hold the dirty pattern")
      (ast.ast-node-pool-context-reset-to! actual expr-mark type-mark)
      (ast-node-pool-context-type-dedup-clear! expected)
      ;; Nothing of the discarded generation is visible before the reuse.
      (dirty_support.test-dirty-require
        (match (ast.ast-expr-node-pool-state-view-span
          (& (ast.ast-expr-pool-cell-read actual.expr-pool))
          expr-mark)
          [(No) true]
          [_ false])
        "a truncated id has no source view")
      (ast-dirty-check-types! actual expected)
      (ast-dirty-check-exprs! actual expected)
      ;; The surviving generation, over the same slots.
      (ast-dirty-push-types! home expected 1180 200000)
      (ast-dirty-push-types! dirty.span.arena actual 1180 200000)
      (ast-dirty-push-exprs! home expected expr-mark (+ expr-size 300) 0)
      (ast-dirty-push-exprs!
        dirty.span.arena
        actual
        expr-mark
        (+ expr-size 300)
        0)
      (dirty_support.test-dirty-require
        (and
          (= (ast.ast-expr-pool-cursor-segments bases) 2)
          (= segment (ast-dirty-segment-address bases 1 (* expr-size 32)))
          (=
            (ast.ast-type-pool-cursor-segment-count
              (ast.ast-type-pool-cell-cursor actual.type-pool))
            2)
          (=
            type-segment
            (ast-dirty-segment-address
              type-bases
              1
              (* ast.ast-type-node-pool-segment-size 24))))
        "the surviving generation reuses both second segments")
      (ast-dirty-check-types! actual expected)
      (ast-dirty-check-exprs! actual expected)
      (ast-dirty-check-list-storage! (& dirty.span) actual)
      (ast-dirty-pools-release! (& dirty))
      (ast.ast-node-pool-context-destroy-storage! expected)
      (unsafe
        ;; lint-allow: raw-arena-op -- the test owns the reference pool's arena.
        (arena.destroy (arena.from-raw-handle home))))))

(cfg
  test
  (test
    compiler-ast-pool-dirty-truncate-and-reuse
    (for [pattern (iterator.range 0 2)]
      (let
        [byte : u8
          (if (= pattern 0)
            (cast 0xA5 : u8)
            (cast 0x01 : u8))]
        ;; Below the boundary, on it, just past it, and a whole-pool reset.
        (ast-dirty-pool-reuse-check! byte 16300 700 false)
        (ast-dirty-pool-reuse-check! byte 16300 700 true)
        (ast-dirty-pool-reuse-check! byte 16384 1100 true)
        (ast-dirty-pool-reuse-check! byte 16390 700 false)
        (ast-dirty-pool-reuse-check! byte 0 0 false)))))

;; Field alignments are copied into uninitialized storage and padded: the
;; padding and the exact copy never show the storage's old contents.
(cfg
  test
  (test
    compiler-ast-field-aligns-dirty-copy
    (for [pattern (iterator.range 0 2)]
      (let
        [span : dirty_support.TestDirtyArenaSpan
          (dirty_support.test-dirty-arena-span
            4096
            (if (= pattern 0)
              (cast 0xA5 : u8)
              (cast 0x01 : u8)))]
        [wide : ast.AstStructRepr
          (ast.ast-struct-repr-with-field-align
            (ast.ast-struct-repr-with-field-align
              (ast.ast-struct-repr-c-with 32 (ast.ast-no-field-aligns))
              1
              8)
            6
            16)]
        [copy : ast.AstStructRepr (ast.ast-struct-repr-copy (& wide))]
        (match (ast.ast-struct-repr-value-ref (& copy))
          [(C align fields)
            (begin
              (dirty_support.test-dirty-require-i64-eq
                align
                32
                "the struct alignment is copied")
              (dirty_support.test-dirty-require-i64-eq
                (ast.ast-field-aligns-len fields)
                7
                "the copy ends at the last declared field")
              (dirty_support.test-dirty-require
                (dirty_support.test-dirty-arena-contains?
                  (& span)
                  (unsafe
                    (ptr->int (__tl_array-data fields.slots)))
                  56)
                "the copy lies in the dirty span"))]
          [(Default _ _)
            (dirty_support.test-dirty-require
              false
              "an aligned struct keeps its layout")])
        (for [field (iterator.range 0 9)]
          (dirty_support.test-dirty-require-i64-eq
            (ast.ast-struct-repr-field-declared-align (& copy) field)
            (match field
              [1 8]
              [6 16]
              [_ 0])
            "only declared fields carry an alignment"))
        (dirty_support.test-dirty-arena-release (& span))))))

(define (compiler-ast-decl-unwrapped-ref-ok?) : bool
  (let
    [mod-decl : ast.AstDecl
      (ast.ast-decl-module-id cbi.compiler-builtin-id-fix-input)]
    [imp-decl : ast.AstDecl
      (ast.AstDecl.Import
        (ast.ast-decl-meta-runtime-with-aggregate-markers 0)
        (ast.AstImportSpec.Spec
          (ast.AstImportKind.Module)
          "foo"
          (ast.AstMaybeModuleName.Some cbi.compiler-builtin-id-fix-input)
          (ast.AstMaybeImportAlias.No)
          (box (ast.AstSourceSpan 1 1 1 2))))]
    [def-decl : ast.AstDecl
      (ast.ast-decl-def-id
        cbi.compiler-builtin-id-fix-input
        (ast.AstMaybeType.No)
        0)]
    [nested-mod : ast.AstDecl
      (ast.ast-decl-unsafe (ast.ast-decl-unsafe mod-decl))]
    [nested-imp : ast.AstDecl
      (ast.ast-decl-unsafe (ast.ast-decl-unsafe imp-decl))]
    [nested-def : ast.AstDecl (ast.ast-decl-unsafe def-decl)]
    [decls : ast.AstDeclList (ast.ast-decl-list-new)]
    (ast.ast-decl-list-push (&mut decls) nested-mod)
    (ast.ast-decl-list-push (&mut decls) nested-imp)
    (ast.ast-decl-list-push (&mut decls) nested-def)
    (and
      (match (ast.ast-decl-list-unwrapped-ref-at (& decls) 0)
        [(Module id) (= id cbi.compiler-builtin-id-fix-input)]
        [_ false])
      (match (ast.ast-decl-list-unwrapped-ref-at (& decls) 1)
        [(Import _ (Spec (Module) _ (Some id) (No) _))
          (= id cbi.compiler-builtin-id-fix-input)]
        [_ false])
      (match (ast.ast-decl-list-unwrapped-ref-at (& decls) 2)
        [(Def _ id _ _) (= id cbi.compiler-builtin-id-fix-input)]
        [_ false])
      (not (ast.ast-decl-list-unwrapped-import-at? (& decls) 0))
      (ast.ast-decl-list-unwrapped-import-at? (& decls) 1)
      (not (ast.ast-decl-list-unwrapped-import-at? (& decls) 2))
      (ast.ast-decl-list-unwrapped-module-or-import-at? (& decls) 0)
      (ast.ast-decl-list-unwrapped-module-or-import-at? (& decls) 1)
      (not (ast.ast-decl-list-unwrapped-module-or-import-at? (& decls) 2)))))

(cfg
  test
  (test
    compiler-ast-peel-lifecycle
    (unless
      (compiler-ast-peel-lifecycle-ok?)
      (io.panic "a peel missed a rewritten, reused or restored row"))))

(cfg
  test
  (test
    compiler-ast-decl-unwrapped-ref
    (unless
      (compiler-ast-decl-unwrapped-ref-ok?)
      (io.panic "borrowed AstDecl unwrap disagreed with expected decl kind"))))

(cfg
  test
  (test
    compiler-ast-expr-32b-and-literal-reset-survival
    (let
      [empty : ast.AstExprList (ast.ast-expr-list-new)]
      [list : ast.AstExprList (ast.ast-expr-list-with-capacity 0)]
      [int-empty : ast.AstLiteral (ast.ast-lit-int 7)]
      [int-hex : ast.AstLiteral (ast.ast-lit-int-from-text 42 "0x2a")]
      [flt : ast.AstLiteral (ast.ast-lit-float "3.25")]
      [floor : i64 (ci.intern-pool-len)]
      [_post-src : i64 (ci.intern "__c372_post_floor_src")]
      [_post-gen : i64
        (ci.intern-generated-canonical-name "__c372_post_floor_gen")]
      [_reset : unit (ci.intern-reset-to! floor)]
      (ast.ast-expr-list-push (&mut list) 10)
      (ast.ast-expr-list-push (&mut list) 20)
      (ast.ast-expr-list-push (&mut list) 30)
      (ast.ast-expr-list-push (&mut list) 40)
      (ast.ast-expr-list-push (&mut list) 50)
      (let
        [cloned : ast.AstExprList (ast.clone-ast-expr-list (& list))]
        [empty-clone : ast.AstExprList (ast.clone-ast-expr-list (& empty))]
        (ast.ast-expr-list-set! (&mut list) 2 99)
        (ast.ast-expr-list-truncate! (&mut list) 3)
        (unless
          (and
            (= (ast.ast-expr-node-bytes) 32)
            (= (ast.ast-expr-list-capacity (& empty)) 0)
            (= (ast.ast-expr-list-get (& empty) 0 -1) -1)
            (= (ast.ast-expr-list-capacity (& empty-clone)) 0)
            (= (ast.ast-expr-list-capacity (& list)) 8)
            (= list.len 3)
            (= (ast.ast-expr-list-get (& list) 2 -1) 99)
            (= (ast.ast-expr-list-get (& list) 3 -1) -1)
            (= cloned.len 5)
            (= (ast.ast-expr-list-capacity (& cloned)) 5)
            (= (ast.ast-expr-list-get (& cloned) 2 -1) 30)
            (= (ast.ast-expr-list-get (& cloned) 4 -1) 50)
            (match int-empty
              [(Int 7 -1) true]
              [_ false])
            (string.eq (ast.ast-lit-int-text int-empty) "7")
            (string.eq (ast.ast-lit-int-text int-hex) "0x2a")
            (string.eq (ast-lit-float-text flt) "3.25"))
          (io.panic
            "ast: 32B AstExprList or AstLiteral reset-survival invariant failed"))))))

(define (compiler-ast-type-pool-flags-and-scalar-cache-ok?) : bool
  (let
    [pools : ast.AstNodePoolContext
      (ast.ast-node-pool-context-new-with-capacities 1 64)]
    [bases : i64 (ast.ast-node-pool-context-type-segment-bases pools)]
    [f-var : u8 ast.ast-type-flag-has-var]
    [f-reg : u8 ast.ast-type-flag-has-region]
    [f-ref : u8 ast.ast-type-flag-has-ref-or-lifetime]
    [f-fn : u8 ast.ast-type-flag-has-func]
    [id-i64 : i64 (ast.ast-node-pool-context-type-push pools (I64))]
    [id-i64-2 : i64 (ast.ast-node-pool-context-type-push pools (I64))]
    [id-var : i64 (ast.ast-node-pool-context-type-push pools (Var 10))]
    [id-reg : i64 (ast.ast-node-pool-context-type-push pools (Region 1 id-i64))]
    [id-ref : i64 (ast.ast-node-pool-context-type-push pools (Ref 1 id-var))]
    [shared-list : i64
      (let
        [items : (__tl_dyn-array i64) (__tl_make-array i64 1)]
        (set! (array-ref items 0) id-var)
        (ast.ast-type-pool-list-intern!
          (ast.ast-type-pool-cell-cursor pools.type-pool)
          (& items)
          1))]
    [id-tuple : i64
      (ast.ast-node-pool-context-type-push pools (Tuple shared-list))]
    [id-sargs : i64
      (ast.ast-node-pool-context-type-push pools (StructArgs 99 shared-list))]
    [id-eargs : i64
      (ast.ast-node-pool-context-type-push pools (EnumArgs 99 shared-list))]
    [id-vargs : i64
      (ast.ast-node-pool-context-type-push pools (VarArgs 99 shared-list))]
    [id-fn : i64
      (ast.ast-node-pool-context-type-push pools (Func shared-list id-reg))]
    [id-cfunc : i64
      (ast.ast-node-pool-context-type-push
        pools
        (CFunc id-fn ast.AstCFunctionMode.NonNull))]
    [id-arr : i64 (ast.ast-node-pool-context-type-push pools (Array id-ref 4))]
    [id-mref : i64
      (ast.ast-node-pool-context-type-push pools (MutRef 2 id-i64))]
    [id-inv : i64
      (ast.ast-node-pool-context-type-push pools (Invalidate 2 id-i64))]
    [id-str : i64 (ast.ast-node-pool-context-type-push pools (Struct 7))]
    [id-en : i64 (ast.ast-node-pool-context-type-push pools (Enum 8))]
    [id-ptr : i64 (ast.ast-node-pool-context-type-push pools (Ptr id-var))]
    [id-mptr : i64 (ast.ast-node-pool-context-type-push pools (MutPtr id-reg))]
    [id-box : i64 (ast.ast-node-pool-context-type-push pools (Box id-ref))]
    [id-dyn : i64 (ast.ast-node-pool-context-type-push pools (DynArray id-fn))]
    [id-sl : i64 (ast.ast-node-pool-context-type-push pools (Slice id-i64))]
    [basic-ok? : bool
      (and
        (= id-i64 id-i64-2)
        (= (ast.ast-type-segment-bases-flags-get bases id-i64) (cast 0 : u8))
        (= (ast.ast-type-segment-bases-flags-get bases id-var) f-var)
        (= (ast.ast-type-segment-bases-flags-get bases id-reg) f-reg)
        (=
          (ast.ast-type-segment-bases-flags-get bases id-ref)
          (bit-or f-ref f-var))
        ;; Shared list ID: type-list Tuple sees HAS_VAR, lifetime-list StructArgs/EnumArgs see HAS_REF_OR_LIFETIME only.
        (= (ast.ast-type-segment-bases-flags-get bases id-tuple) f-var)
        (= (ast.ast-type-segment-bases-flags-get bases id-sargs) f-ref)
        (= (ast.ast-type-segment-bases-flags-get bases id-eargs) f-ref)
        (=
          (ast.ast-type-segment-bases-flags-get bases id-vargs)
          (bit-or f-var f-ref))
        (=
          (ast.ast-type-segment-bases-flags-get bases id-fn)
          (bit-or f-fn (bit-or f-var f-reg)))
        (=
          (ast.ast-type-segment-bases-flags-get bases id-cfunc)
          (bit-or f-fn (bit-or f-var f-reg)))
        (=
          (ast.ast-type-segment-bases-flags-get bases id-arr)
          (bit-or f-ref f-var))
        (= (ast.ast-type-segment-bases-flags-get bases id-mref) f-ref)
        (= (ast.ast-type-segment-bases-flags-get bases id-inv) f-ref)
        (= (ast.ast-type-segment-bases-flags-get bases id-str) (cast 0 : u8))
        (= (ast.ast-type-segment-bases-flags-get bases id-en) (cast 0 : u8))
        (= (ast.ast-type-segment-bases-flags-get bases id-ptr) f-var)
        (= (ast.ast-type-segment-bases-flags-get bases id-mptr) f-reg)
        (=
          (ast.ast-type-segment-bases-flags-get bases id-box)
          (bit-or f-ref f-var))
        (=
          (ast.ast-type-segment-bases-flags-get bases id-dyn)
          (bit-or f-fn (bit-or f-var f-reg)))
        (= (ast.ast-type-segment-bases-flags-get bases id-sl) (cast 0 : u8)))]
    ;; Push past segment boundary (> 1024) to exercise cover! and dedup-copy!.
    [_fill : unit
      (for [i (iterator.range 0 1100)]
        (ast.ast-node-pool-context-type-push pools (Var (+ 1000 i))))]
    [high-id : i64
      (ast.ast-node-pool-context-type-push pools (Region 5 id-var))]
    [high-ok? : bool
      (and
        (> high-id 1024)
        (=
          (ast.ast-type-segment-bases-flags-get bases high-id)
          (bit-or f-reg f-var)))]
    ;; dedup-copy! preserves flags across segment boundary and scalar cache.
    [cloned : ast.AstNodePoolContext
      (ast.ast-node-pool-context-clone-types-only pools)]
    [cloned-bases : i64 (ast.ast-node-pool-context-type-segment-bases cloned)]
    [clone-ok? : bool
      (and
        (=
          (ast.ast-type-segment-bases-flags-get cloned-bases id-fn)
          (bit-or f-fn (bit-or f-var f-reg)))
        (=
          (ast.ast-type-segment-bases-flags-get cloned-bases high-id)
          (bit-or f-reg f-var))
        (= (ast.ast-node-pool-context-type-push cloned (I64)) id-i64))]
    ;; truncate! clears scalar-ids and overwrites truncated flag slots.
    [mark : i64 (ast.ast-node-pool-context-type-len pools)]
    [tmp-var : i64 (ast.ast-node-pool-context-type-push pools (Var 99999))]
    [_trunc : unit
      (let
        [st : ast.AstTypeNodePoolState
          (ast.ast-type-pool-cell-read pools.type-pool)]
        (ast.ast-type-pool-cell-write!
          pools.type-pool
          (ast.ast-type-node-pool-state-reset-to st mark)))]
    [reused-slot : i64 (ast.ast-node-pool-context-type-push pools (I64))]
    [trunc-ok? : bool
      (and
        (= tmp-var mark)
        (= reused-slot mark)
        (=
          (ast.ast-type-segment-bases-flags-get bases reused-slot)
          (cast 0 : u8)))]
    ;; dedup-clear! clears scalar-ids; out-of-range/invalid refs return conservative 15.
    [_clr : unit (ast-node-pool-context-type-dedup-clear! pools)]
    [i64-after-clr : i64 (ast.ast-node-pool-context-type-push pools (I64))]
    [bad-cfunc : i64
      (ast.ast-node-pool-context-type-push
        pools
        (CFunc 9223372036854775807 ast.AstCFunctionMode.NonNull))]
    [bad-ok? : bool
      (and
        (!= i64-after-clr id-i64)
        (= (ast.ast-type-segment-bases-flags-get bases -1) (cast 15 : u8))
        (=
          (ast.ast-type-segment-bases-flags-get bases 9223372036854775807)
          (cast 15 : u8))
        (=
          (ast.ast-type-segment-bases-flags-get bases bad-cfunc)
          (cast 15 : u8))
        (= (ast.ast-type-list-flags bases 9223372036854775807) (cast 15 : u8)))]
    (and basic-ok? high-ok? clone-ok? trunc-ok? bad-ok?)))

(cfg
  test
  (test
    compiler-ast-type-pool-flags-and-scalar-cache
    (unless
      (compiler-ast-type-pool-flags-and-scalar-cache-ok?)
      (io.panic "ast type pool flags or scalar cache invariant failed"))))

;; A node with two parents gets a copy for the second (#12788). `sum` is
;; rewritten where it lies, and with a session's floor above it restored.
(define (compiler-ast-one-parent-per-node-ok?) : bool
  (let
    [pools : ast.AstNodePoolContext
      (ast.ast-node-pool-context-new-with-capacities 8 8)]
    [leaf : i64 (ast.ast-node-pool-context-expr-push pools (Var 7))]
    [shared : i64
      (ast.ast-node-pool-context-expr-push
        pools
        (Spanned leaf (ast.ast-source-span 3 4 3 9)))]
    [sum : i64
      (ast.ast-node-pool-context-expr-push pools (Binary (Add) shared shared))]
    [single : i64
      (ast.ast-node-pool-context-expr-push pools (Binary (Add) sum leaf))]
    [decls : ast.AstDeclList (ast.ast-decl-list-new)]
    [_decls : unit
      (for [_ (iterator.range 0 2)]
        (ast.ast-decl-list-push
          (&mut decls)
          (Test
            1
            single
            (ast.ast-test-metadata-new (ast.AstTestIgnoreReason.No) false 0 "")
            (ast.ast-source-span 1 1 1 1))))]
    [program : ast.AstProgram (ast.ast-program decls)]
    [shared? : bool (not (compiler-ast-ids-occur-once? pools (& program)))]
    [_floor : unit
      (ast.ast-node-protected-floor-set!
        (ast.ast-node-pool-context-expr-len pools))]
    [refused : i64 (ast.ast-program-unshare! pools (&mut program))]
    [once? : bool (compiler-ast-ids-occur-once? pools (& program))]
    (ast.ast-node-protected-restore!)
    (ast.ast-node-protected-floor-set! 0)
    (and
      shared?
      (< refused 0)
      once?
      (match (ast.ast-node-pool-context-expr-get pools sum)
        [(Binary _ left right) (and (= left shared) (= right shared))]
        [_ false]))))

;; The copy of a helper has one new row for each of its rows, in the order of
;; `sources`, and each shows the span of its source: an error in the copy is
;; reported at the helper.
(cfg
  test
  (test
    compiler-ast-tree-copy-noted-keeps-spans
    (let
      [pools : ast.AstNodePoolContext
        (ast.ast-node-pool-context-new-with-capacities 8 8)]
      [leaf : i64
        (ast.ast-expr-push-with-source-span
          pools
          (Var 7)
          (ast.ast-source-span 2 3 2 5))]
      [marker : i64
        (ast.ast-node-pool-context-expr-push pools (MacroExpansion leaf 0 9))]
      [bare : i64 (ast.ast-node-pool-context-expr-push pools (Var 8))]
      [root : i64
        (ast.ast-expr-push-with-source-span
          pools
          (Binary (Add) marker bare)
          (ast.ast-source-span 2 1 2 9))]
      [first : i64 (ast.ast-node-pool-context-expr-len pools)]
      [sources : ast.AstExprList (ast.ast-expr-list-new)]
      [copy : i64
        (ast.ast-expr-tree-copy-noted
          pools
          (ast.ast-node-pool-context-expr-segment-bases (& pools))
          root
          (&mut sources))]
      (unless
        (and
          (= sources.len 4)
          (= copy (+ first 3))
          (= (ast.ast-node-pool-context-expr-len pools) (+ first 4)))
        (io.panic "a tree copy has other than one row for each source row"))
      (for [at (iterator.range 0 4)]
        (unless
          (=
            (ast.ast-node-pool-context-expr-span-start (& pools) (+ first at))
            (ast.ast-node-pool-context-expr-span-start
              (& pools)
              (ast.ast-expr-list-get (& sources) at -1)))
          (io.panic "a copied row lost its span"))))))

;; A macro from source shares a node only with a declaration for compile time
;; that a macro made and that has a `quote`. Then it gets a copy, and otherwise
;; it is not walked.
(define (compiler-ast-macro-body-unshared? [quote? : bool]) : bool
  (let
    [pools : ast.AstNodePoolContext
      (ast.ast-node-pool-context-new-with-capacities 8 8)]
    [leaf : i64 (ast.ast-node-pool-context-expr-push pools (Var 7))]
    [source : i64
      (ast.ast-node-pool-context-expr-push pools (Binary (Add) leaf leaf))]
    [made : i64
      (ast.ast-node-pool-context-expr-push
        pools
        (if quote?
          (Quasiquote source)
          (Unsafe (ast.ast-expr-list-new))))]
    [decls : ast.AstDeclList (ast.ast-decl-list-new)]
    (ast.ast-decl-list-push
      (&mut decls)
      (DefMacro
        (ast.ast-decl-meta-runtime-with-aggregate-markers 0)
        1
        (ast.ast-macro-param-list-new)
        (ast.AstType.Unit)
        source))
    (ast.ast-decl-list-push
      (&mut decls)
      (DefMacro
        (Rich
          (box
            (ast.AstDeclMetaValue.Comptime
              (Some "g" "" (ast.ast-expr-list-new) "")
              0)))
        2
        (ast.ast-macro-param-list-new)
        (ast.AstType.Unit)
        made))
    (let
      [program : ast.AstProgram (ast.ast-program decls)]
      [refused : i64 (ast.ast-program-unshare! pools (&mut program))]
      (match (& program)
        [(Program list)
          (let
            [id : i64
              (ast.ast-decl-expr-id (ast.ast-decl-list-ref-borrowed list 0))]
            (and
              (< refused 0)
              (= (!= id source) quote?)
              (match (ast.ast-node-pool-context-expr-get pools id)
                [(Binary _ left right) (= (!= left right) quote?)]
                [_ false])))]))))

(cfg
  test
  (test
    compiler-ast-macro-body-unshared
    (unless
      (and
        (compiler-ast-macro-body-unshared? true)
        (compiler-ast-macro-body-unshared? false))
      (io.panic "a macro body shares a node with a generated one"))))

;; Whether no node under the two tests of `program` occurs twice, and every span
;; is the one the shared node had.
(define (compiler-ast-ids-occur-once?
  [pools : ast.AstNodePoolContext]
  [program : (& ast.AstProgram)]) : bool
  (let
    [ids : ast.AstExprList (ast.ast-expr-list-new)]
    [at : i64 0]
    [ok? : bool true]
    (match program
      [(Program decls)
        (for [index (iterator.range 0 (ast.ast-decl-list-len decls))]
          (match (ast.ast-decl-list-ref-borrowed decls index)
            [(Test _ body _ _) (ast.ast-expr-list-push (&mut ids) body)]
            [_ (set! ok? false)]))])
    (while (< at ids.len)
      (let
        [id : i64 (ast.ast-expr-list-get (& ids) at -1)]
        [node : ast.AstExpr (ast.ast-node-pool-context-expr-get pools id)]
        (for [before (iterator.range 0 at)]
          (when
            (= (ast.ast-expr-list-get (& ids) before -1) id)
            (set! ok? false)))
        (match (& node)
          [(Spanned _ span)
            (unless (= (ast.ast-source-span-start-col span) 4) (set! ok? false))]
          [_ unit])
        (ast.ast-expr-ref-child-ids-into! (& node) (&mut ids)))
      (+= at 1))
    (and ok? (= ids.len 14))))

(cfg
  test
  (test
    compiler-ast-one-parent-per-node
    (unless
      (compiler-ast-one-parent-per-node-ok?)
      (io.panic "an expression node of a checked program has two parents"))))