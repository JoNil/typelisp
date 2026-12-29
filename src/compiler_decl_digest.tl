;; compiler_decl_digest.tl - declaration content as one 64-bit digest (SPEC 3.7.1).
;; No catch-all match arms: a new form or field fails compilation until handled.
;; Omitted on purpose: source spans, MacroExpansion/generated provenance, int
;; literal radix spelling (not sign), loader SPMD records, and extern ABI/symbol
;; syntax flags.
(import stdlib.iterator)
(import stdlib.string)
(import stdlib.byte_buf_core as buf)
(import stdlib.byte_le as le)
(import compiler_abort as abort)
(import compiler_ast_types as ast)
(import compiler_builtin_ids as cbi)
(import compiler_intern as ci)
(import compiler_intern_state as cis)
(import compiler_ownership_normalize as normalize)
(import compiler_symbols as csym)
(import stdlib.vector)
(import (vector.vector i64) as ids)

(defenum Types
  (:lifetimes a)
  (Unknown)
  (Known (& a csym.CompilerSymbols) (& a ast.AstDeclList)))

(defstruct Names
  (:lifetimes a)
  (module i64)
  (entry i64)
  (types (Types a)))

(defstruct Out
  (:lifetimes a)
  (out buf.ByteBufBuilder)
  (pools ast.AstNodePoolContext)
  (session i64)
  (type-bases i64)
  (fresh ids.Vec)
  (type-params ids.Vec)
  (names (Names a))
  (waiting i64)
  (in-macro-import? bool))

(defmacro (put! [w : Expr] [items : Expr ...]) : Expr
  (let
    [out : Expr `unit]
    (for [i (iterator.range 0 (expr-list-length items))]
      (set!
        out
        (match (expr-list-nth items i)
          [(Expr.Call f args)
            `(begin
              ,out
              (,f ,w ,@args))]
          [_ (comptime-error "put!: a part must be a call")])))
    out))

(defmacro (tag [place : Expr]) : Expr
  `(unsafe
    (ptr-read (int->ptr (ast.ast-place-address ,place) : (Ptr i64)))))

(define (num! [w : (&mut (Out a))] [v : i64]) : unit
  (let
    [rest : u64
      (if (< v 0)
        (+ (* (cast (- -1 v) : u64) 2) 1)
        (* (cast v : u64) 2))]
    (while (>= rest 128)
      (buf.byte-buf-builder-push
        (&mut w.out)
        (cast (+ (bit-and rest 127) 128) : u8))
      (set! rest (shr rest 7)))
    (buf.byte-buf-builder-push (&mut w.out) (cast rest : u8))))

(define (flag! [w : (&mut (Out a))] [b : bool]) : unit
  (num!
    w
    (if b
      1
      0)))

(define (text! [w : (&mut (Out a))] [s : (& str)]) : unit
  (let
    [len : i64 (string.string-length s)]
    (num! w len)
    (buf.byte-buf-builder-reserve (&mut w.out) len)
    (unsafe
      (string.str-copy-bytes-into
        (string-data s)
        (ptr-cast (__tl_array-data w.out.slots) : (MutPtr u8))
        w.out.len
        len))
    (+= w.out.len len)))

(define (unknown-name)
  (:cold) : never
  (abort.compiler-abort "tl: compiler_decl_digest: unknown name kind\n"))

(define (owner! [w : (&mut (Out a))] [id : i64]) : unit
  (name!
    w
    (if (and (= id cbi.compiler-builtin-id-fix-empty) (>= w.names.entry 0))
      w.names.entry
      id)))

(define (has-type? [s : (& csym.CompilerSymbols)] [m : i64] [id : i64]) : bool
  (>= (csym.compiler-symbols-lookup-type-in-module-id-or s m id -1) 0))

(define (type-name! [w : (&mut (Out a))] [id : i64]) : unit
  (when
    (entry-type? w id)
    (num! w (ci.intern-structural-kind-pair))
    (owner! w cbi.compiler-builtin-id-fix-empty))
  (name! w id))

(define (entry-type? [w : (& (Out a))] [id : i64]) : bool
  (match w.names.types
    [(Unknown) false]
    [(Known symbols together)
      (and
        (ci.intern-renderable-id? id)
        (has-type? symbols cbi.compiler-builtin-id-fix-empty id)
        (not (has-type? symbols w.names.module id))
        (not
          (any? [i (iterator.range 0 w.type-params.len)]
            (= (array-ref w.type-params.slots i) id)))
        (not
          (any? [i (iterator.range 0 (ast.ast-decl-list-len together))]
            (match (ast.ast-decl-unwrapped-ref
              (ast.ast-decl-list-ref-borrowed together i))
              [(or (DefEnum _ own _ _) (DefEnumLifetimes _ own _ _ _)
                   (DefStruct _ own _ _ _) (DefStructLifetimes _ own _ _ _ _))
                (= own id)]
              [(Import _ (Spec kind path module alias _))
                (match kind
                  [(ModuleItem item)
                    (=
                      (match alias
                        [(Some a) a]
                        [(No) item])
                      id)]
                  [(ModuleAll)
                    (has-type?
                      symbols
                      (match module
                        [(Some m) m]
                        [(No) (ci.intern-borrowed path)])
                      id)]
                  [_ false])]
              [_ false]))))]))

(define (name! [w : (&mut (Out a))] [id : i64]) : unit
  (when (< id 0) (put! w (num! -1) (num! id)) (return unit))
  (match (cis.intern-structural-session-record-for-raw
    (cis.InternStructuralSessionHandle w.session)
    id)
    [(No)
      (unless (ci.intern-renderable-id? id) (unknown-name))
      (put! w (num! 0) (text! (& (ci.intern-str id))))]
    [(Some r)
      (when
        (and
          (= r.kind (ci.intern-structural-kind-macro-global))
          (= r.left-id (cis.intern-macro-global-role-code Context))
          (= r.middle-id w.waiting))
        (name! w r.right-id)
        (return unit))
      (num! w r.kind)
      (cond
        [(or
            (= r.kind (ci.intern-structural-kind-pair))
            (= r.kind (ci.intern-structural-kind-macro-definition)))
          (put! w (owner! r.left-id) (name! r.right-id))]
        [(= r.kind (ci.intern-structural-kind-triple))
          (put! w (name! r.left-id) (name! r.middle-id) (name! r.right-id))]
        [(= r.kind (ci.intern-structural-kind-template-source))
          (name! w r.right-id)]
        [(= r.kind (ci.intern-structural-kind-macro-global))
          (put! w (num! r.left-id) (owner! r.middle-id) (name! r.right-id))]
        [(= r.kind (ci.intern-structural-kind-macro-local))
          (put!
            w
            (ordinal! (- -1 r.left-id))
            (scope! r.middle-id)
            (name! r.right-id))]
        [(= r.kind (ci.intern-structural-kind-expression-name))
          (put!
            w
            (name!
              (if (= r.left-id 0)
                -1
                r.left-id))
            (name! r.middle-id)
            (name! r.right-id))]
        [(= r.kind (ci.intern-structural-kind-fresh-local))
          (put! w (ordinal! r.left-id) (name! r.right-id))]
        [else (unknown-name)])]))

(define (ordinal! [w : (&mut (Out a))] [key : i64]) : unit
  (let
    [at : i64 0]
    (while (and (< at w.fresh.len) (!= (array-ref w.fresh.slots at) key))
      (+= at 1))
    (when (= at w.fresh.len) (ids.push-ref! (&mut w.fresh) key))
    (num! w at)))

(define (scope! [w : (&mut (Out a))] [scope : i64]) : unit
  (match (cis.intern-structural-session-record-for-raw
    (cis.InternStructuralSessionHandle w.session)
    scope)
    [(No) (put! w (num! 0) (num! scope))]
    [(Some r) (put! w (num! 1) (num! r.left-id) (name! r.right-id))]))

(define (type-id! [w : (&mut (Out a))] [id : i64]) : unit
  (type! w (ast.ast-type-segment-bases-get w.type-bases id)))

(define (type! [w : (&mut (Out a))] [ty : ast.AstType]) : unit
  (num! w (ast.ast-type-tag (& ty)))
  (match (& ty)
    [(or (I64) (I32) (I16) (I8) (U64) (U32) (U16) (U8) (F64) (F32) (Bool) (Char)
         (String) (Str) (Bytes) (Unit) (Never) (Expr) (ExprList) (DynArray _)
         (Box _) (Ptr _) (MutPtr _) (Slice _))
      unit]
    [(or (Func items _) (Tuple items))
      (num! w (ast.ast-type-list-store-len w.type-bases items))]
    [(or (Array _ number) (ElemPtr number)) (num! w number)]
    [(or (Region id _) (Ref id _) (MutRef id _) (Invalidate id _)) (name! w id)]
    [(or (Enum id) (Struct id) (Var id)) (type-name! w id)]
    [(or (EnumArgs id lifetimes) (StructArgs id lifetimes)
         (VarArgs id lifetimes))
      (let
        [n : i64 (ast.ast-type-list-store-len w.type-bases lifetimes)]
        (put! w (type-name! id) (num! n))
        (for [i (iterator.range 0 n)]
          (name! w (ast.ast-type-list-store-get w.type-bases lifetimes i))))]
    [(CFunc _ mode) (num! w (ast.ast-c-function-mode-key mode))])
  (ast.ast-type-for-each-child ty w.type-bases type-id! w))

(define (maybe-type! [w : (&mut (Out a))] [ty : (& ast.AstMaybeType)]) : unit
  (match ty
    [(No) (num! w 0)]
    [(Some ty) (put! w (num! 1) (type! ty))]))

(define (literal! [w : (&mut (Out a))] [value : (& ast.AstLiteral)]) : unit
  (num! w (tag (deref value)))
  (match value
    [(Int payload spelling)
      (num! w (ast.ast-lit-int-value payload spelling))
      (flag!
        w
        (if (< spelling 0)
          (< payload 0)
          (= (string.string-ref (& (ci.intern-str spelling)) 0) '-')))]
    [(or (Float id) (String id)) (name! w id)]
    [(Bool b) (flag! w b)]
    [(Char c) (num! w (cast c : i64))]
    [(Unit) unit]))

(define (patterns! [w : (&mut (Out a))] [xs : (& ast.AstPatternList)]) : unit
  (num! w xs.len)
  (for [i (iterator.range 0 xs.len)]
    (pattern-ref! w (& (array-ref xs.slots i)))))

(define (pattern! [w : (&mut (Out a))] [value : ast.AstPattern]) : unit
  (pattern-ref! w (& value)))

(define (pattern-ref! [w : (&mut (Out a))] [value : (& ast.AstPattern)]) : unit
  (num! w (tag (deref value)))
  (match value
    [(Var id ty) (put! w (name! id) (maybe-type! ty))]
    [(Wildcard) unit]
    [(Binding id) (name! w id)]
    [(Literal value) (literal! w value)]
    [(or (Tuple items) (Array items) (Or items) (Fields items))
      (patterns! w items)]
    [(Slice items rest?) (put! w (flag! rest?) (patterns! items))]
    [(or (Variant id items) (Field id items))
      (put! w (name! id) (patterns! items))]))

(define (params! [w : (&mut (Out a))] [xs : (& ast.AstParamList)]) : unit
  (num! w xs.len)
  (for [i (iterator.range 0 xs.len)]
    (match (& (array-ref xs.slots i))
      [(Param id ty comptime?) (put! w (name! id) (type! ty) (flag! comptime?))])))

(define (own-parts! [w : (&mut (Out a))] [e : (& ast.AstExpr)]) : unit
  (match e
    [(or (Spanned _ _) (MacroExpansion _ _ _) (If _ _ _) (FixedMakeArray _ _)
         (MakeArray _ _) (MakeArrayUninit _ _) (ArrayRef _ _) (ArraySet _ _ _)
         (ArrayTake _ _ _) (ArrayPush _ _) (StringRef _ _) (Replace _ _)
         (Ann _ _) (Cast _ _) (SpmdBroadcast _ _) (SpmdShuffle _ _)
         (SpmdProgramIndex) (SpmdProgramCount) (Box _) (BoxGet _) (BoxTake _)
         (BoxSet _ _) (TypeLiteral _) (Comptime _) (Quote _) (Quasiquote _)
         (Unquote _) (UnquoteSplicing _) (Try _) (Return _) (Break) (Continue)
         (PtrNull _) (PtrNullCheck _) (PtrAddrOf _) (PtrRead _) (PtrWrite _ _)
         (PtrOffset _ _) (PtrCast _ _) (PtrToInt _) (IntToPtr _ _)
         (StringData _) (StringFromBytes _ _) (ArrayData _) (ProgramArgc)
         (ProgramArgv) (ProgramEnvp) (CpuIdEax _ _) (CpuIdEbx _ _)
         (CpuIdEcx _ _) (CpuIdEdx _ _) (Xgetbv _) (LaneValue _) (CloneOut _ _))
      unit]
    [(or (Call _ items) (Tuple items) (Array items) (DynArray items)
         (While _ items) (Begin items) (Unsafe items) (WithEscape _ items)
         (WithScratch items) (InArena _ items) (BracketClause items)
         (Syscall items))
      (num! w items.len)]
    [(or (ForOwnedState items) (ForOwnedStep items))
      (num! w items.len)
      (for [i (iterator.range 0 items.len)]
        (flag! w (>= (ast.ast-expr-list-get items i 0) 0)))]
    [(Literal value) (literal! w value)]
    [(Var id)
      (if w.in-macro-import?
        (type-name! w id)
        (name! w id))]
    [(or (Set id _) (StructGet _ id) (StructSet _ id _) (ForeachActive id _))
      (name! w id)]
    [(Binary op _ _) (num! w (tag op))]
    [(Unary op _) (num! w (tag op))]
    [(TupleRef _ index) (num! w index)]
    [(Borrow mutable? lifetime _) (put! w (flag! mutable?) (name! lifetime))]
    [(BinaryData data)
      (match (& (deref data))
        [(Stored bytes) (put! w (num! 0) (text! bytes))]
        [(LzssSource text window) (put! w (num! 1) (text! text) (text! window))])]
    [(WithRegion id items) (put! w (name! id) (num! items.len))]
    [(Let payload)
      (match payload
        [(Let bindings _)
          (num! w bindings.len)
          (for [i (iterator.range 0 bindings.len)]
            (match (& (array-ref bindings.slots i))
              [(Binding id ty _) (put! w (name! id) (maybe-type! ty))]))])]
    [(Lambda payload)
      (match payload
        [(Lambda ps ret _) (put! w (params! ps) (maybe-type! ret))])]
    [(Match payload)
      (match payload
        [(Match _ arms) (num! w arms.len)])]
    [(WithResource payload)
      (match payload
        [(WithResource bindings items)
          (num! w bindings.len)
          (for [i (iterator.range 0 bindings.len)]
            (match (& (array-ref bindings.slots i))
              [(Binding id _ _ move-aware?)
                (put! w (name! id) (flag! move-aware?))]))
          (num! w items.len)])]
    [(Foreach payload)
      (match payload
        [(Foreach id _ _ _ _) (put! w (num! 1) (name! id))]
        [(Foreach2 outer _ _ _ inner _ _ _ _)
          (put! w (num! 2) (name! outer) (name! inner))])]
    [(SpmdReduce payload)
      (match payload
        [(Reduce op id _ _ _ _ _) (put! w (num! (tag op)) (name! id))])]
    [(SpmdScan payload)
      (match payload
        [(Scan op id _ _ _ carry _ _ _ _)
          (put! w (num! (tag op)) (name! id) (name! carry))])]
    [(SpmdCompact payload)
      (match payload
        [(Compact id _ _ _ slot _ _ _ _) (put! w (name! id) (name! slot))])]))

(define (expr! [w : (&mut (Out a))] [id : i64]) : unit
  (let
    [e : ast.AstExpr
      (ast.ast-node-pool-context-expr-get-unspanned (& w.pools) id)]
    (put! w (num! (tag e)) (own-parts! (& e)))
    (ast.ast-expr-fold-children-via
      (& e)
      ast.ast-child-box-ref
      ast.ast-fold-seq
      unit
      expr!
      type-id!
      type!
      pattern!
      w)))

(define (lifetimes! [w : (&mut (Out a))] [xs : (& ast.AstLifetimeList)]) : unit
  (num! w xs.len)
  (for [i (iterator.range 0 xs.len)]
    (name! w (array-ref xs.slots i))))

(define (enum-tail!
  [w : (&mut (Out a))]
  [hook : (& ast.AstEnumCleanup)]
  [items : (& ast.AstVariantDefList)]) : unit
  (match hook
    [(No) (num! w 0)]
    [(Fn h) (put! w (num! 1) (name! (ci.intern-syntax-id-value h)))])
  (num! w items.len)
  (for [i (iterator.range 0 items.len)]
    (match (& (array-ref items.slots i))
      [(Def id payloads hooks)
        (put! w (name! id) (num! payloads.len))
        (for [k (iterator.range 0 payloads.len)]
          (type-id! w (array-ref payloads.slots k)))
        (num! w hooks.len)
        (for [k (iterator.range 0 hooks.len)]
          (match (& (array-ref hooks.slots k))
            [(No) (num! w 0)]
            [(Fn h) (put! w (num! 1) (name! (ci.intern-syntax-id-value h)))]
            [(Owned) (num! w 2)]))])))

(define (struct-tail!
  [w : (&mut (Out a))]
  [layout : (& ast.AstStructRepr)]
  [hook : (& ast.AstStructCleanup)]
  [items : (& ast.AstFieldDefList)]) : unit
  (match (ast.ast-struct-repr-value-ref layout)
    [(Default align aligns)
      (put! w (num! 0) (num! align) (num! (ast.ast-field-aligns-len aligns)))
      (for [i (iterator.range 0 (ast.ast-field-aligns-len aligns))]
        (num! w (ast.ast-field-aligns-ref aligns i)))]
    [(C align aligns)
      (put! w (num! 1) (num! align) (num! (ast.ast-field-aligns-len aligns)))
      (for [i (iterator.range 0 (ast.ast-field-aligns-len aligns))]
        (num! w (ast.ast-field-aligns-ref aligns i)))])
  (match hook
    [(No) (num! w 0)]
    [(Fn h) (put! w (num! 1) (name! (ci.intern-syntax-id-value h)))])
  (num! w items.len)
  (for [i (iterator.range 0 items.len)]
    (match (& (array-ref items.slots i))
      [(Def id ty fhook opaque?)
        (put! w (name! (ci.intern-syntax-id-value id)) (type! ty))
        (match fhook
          [(No) (num! w 0)]
          [(Fn h) (put! w (num! 1) (name! (ci.intern-syntax-id-value h)))]
          [(Owned) (num! w 2)])
        (flag! w opaque?)])))

(define (fn-metadata! [w : (&mut (Out a))] [value : (& ast.AstFnMetadata)]) : unit
  (match value
    [(No) (num! w 0)]
    [(Export symbol) (put! w (num! 1) (text! (& (ci.intern-id-str symbol))))]
    [(CExport symbol) (put! w (num! 2) (text! (& (ci.intern-id-str symbol))))]
    [(SpmdCallable items)
      (put! w (num! 3) (num! items.len))
      (for [i (iterator.range 0 items.len)]
        (match (& (array-ref items.slots i))
          [(ast.AstSpmdSpecialization lanes args result index-param)
            (put! w (num! lanes) (num! args.len))
            (for [k (iterator.range 0 args.len)]
              (num! w (tag (array-ref args.slots k))))
            (put! w (num! (tag result)) (num! index-param))]))]))

(define (extern-metadata!
  [w : (&mut (Out a))]
  [value : (& ast.AstExternMetadata)]) : unit
  (match value
    [(Metadata abi symbol inputs _ _)
      (match abi
        [(C) (num! w 0)]
        [(CVarargsOpen) (num! w 1)]
        [(TypeLisp) (num! w 2)]
        [(CVarargsTyped ty) (put! w (num! 3) (type! ty))])
      (put! w (text! (& (ci.intern-id-str symbol))) (num! inputs.len))
      (for [i (iterator.range 0 inputs.len)]
        (match (& (array-ref inputs.slots i))
          [(ast.AstExternLinkInput kind input _ _)
            (put! w (num! (tag kind)) (text! input))]))]))

(define (import-spec! [w : (&mut (Out a))] [value : (& ast.AstImportSpec)]) : unit
  (match value
    [(Spec kind path module alias _)
      (num! w (tag (deref kind)))
      (match kind
        [(or (Module) (ModuleAll)) unit]
        [(ModuleItem item) (name! w item)]
        [(or (Macro imp) (MacroDecls imp))
          (match imp
            [(ast.AstMacroImport call context)
              (match context
                [(No) (num! w 0)]
                [(Some id)
                  (put! w (num! 1) (owner! id))
                  (when (= id w.names.module) (set! w.waiting id))])
              (set! w.in-macro-import? true)
              (expr! w call)
              (set! w.in-macro-import? false)
              (set! w.waiting -1)])])
      (match module
        [(No) (put! w (num! 0) (text! path))]
        [(Some id) (put! w (num! 1) (name! id))])
      (match alias
        [(No) (num! w 0)]
        [(Some id) (put! w (num! 1) (name! id))])]))

(define (write-decl! [w : (&mut (Out a))] [d : (& ast.AstDecl)]) : unit
  (num! w (tag (deref d)))
  (match d
    [(Module id) (name! w id)]
    [(ModuleBody id body)
      (put! w (name! id) (num! (ast.ast-decl-list-len body)))
      (for [i (iterator.range 0 (ast.ast-decl-list-len body))]
        (write-decl! w (ast.ast-decl-list-ref-borrowed body i)))]
    [(Def meta id ty body)
      (put! w (marks! meta) (name! id) (maybe-type! ty) (expr! body))]
    [(DefFn meta id ps ret body metadata)
      (let
        [mark : i64 w.type-params.len]
        (for [i (iterator.range 0 ps.len)]
          (match (& (array-ref ps.slots i))
            [(Param p _ comptime?)
              (when comptime? (ids.push-ref! (&mut w.type-params) p))]))
        (put!
          w
          (marks! meta)
          (name! id)
          (params! ps)
          (type! ret)
          (expr! body)
          (fn-metadata! metadata))
        (set! w.type-params.len mark))]
    [(DefMacro meta id ps ret body)
      (put! w (marks! meta) (name! id) (num! ps.len))
      (for [i (iterator.range 0 ps.len)]
        (match (& (array-ref ps.slots i))
          [(Param pid ty variadic? kinds)
            (put! w (name! pid) (type! ty) (flag! variadic?) (num! kinds.len))
            (for [k (iterator.range 0 kinds.len)]
              (num! w (array-ref kinds.slots k)))]))
      (put! w (type! ret) (expr! body))]
    [(Extern meta id kind metadata ty)
      (put!
        w
        (marks! meta)
        (name! id)
        (num! (tag kind))
        (extern-metadata! metadata)
        (type! ty))]
    [(DefEnum meta id hook items)
      (put! w (marks! meta) (name! id) (enum-tail! hook items))]
    [(DefEnumLifetimes meta id ps hook items)
      (put! w (marks! meta) (name! id) (lifetimes! ps) (enum-tail! hook items))]
    [(DefStruct meta id layout hook items)
      (put! w (marks! meta) (name! id) (struct-tail! layout hook items))]
    [(DefStructLifetimes meta id ps layout hook items)
      (put!
        w
        (marks! meta)
        (name! id)
        (lifetimes! ps)
        (struct-tail! layout hook items))]
    [(Import meta spec) (put! w (marks! meta) (import-spec! spec))]
    [(or (IncludeStr id path) (IncludeStrComptime id path)
         (IncludeStrLzss id path) (IncludeBin id path))
      (put! w (name! id) (text! path))]
    [(DefDispatch meta id items)
      (put! w (marks! meta) (name! id) (num! items.len))
      (for [i (iterator.range 0 items.len)]
        (match (& (array-ref items.slots i))
          [(Variant isa target) (put! w (num! (tag isa)) (name! target))]))]
    [(Test id body metadata _)
      (put! w (name! id) (expr! body))
      (match metadata
        [(ast.AstTestMetadata row)
          (match row
            [(None) (num! w 0)]
            [(Metadata ignored slow? timeout should-fail)
              (num! w 1)
              (match ignored
                [(No) (num! w 0)]
                [(Some reason) (put! w (num! 1) (text! reason))])
              (put! w (flag! slow?) (num! timeout) (text! should-fail))])])]
    [(Unsafe inner) (write-decl! w inner)]))

(define (marks! [w : (&mut (Out a))] [meta : (& ast.AstDeclMeta)]) : unit
  (num!
    w
    (match meta
      [(Runtime markers) markers]
      [(Rich value)
        (match value
          [(or (Runtime markers) (Comptime _ markers)) markers])])))

(define (writer [names : (Names a)]) : (Out a)
  (let
    [pools : ast.AstNodePoolContext (ast.ast-node-pool-context-capture-active)]
    (Out
      (buf.byte-buf-builder-with-capacity 1024)
      pools
      (cis.intern-structural-session-handle-from-source-names
        (ci.intern-source-name-session-capture-active-handle)).address
      (ast.ast-node-pool-context-type-segment-bases (& pools))
      (ids.with-capacity 0)
      (ids.with-capacity 0)
      names
      -1
      false)))

(define (finish [w : (&mut (Out a))]) : i64
  (let
    [h : u64 (normalize.mix64 (cast w.out.len : u64))]
    (while (!= (bit-and w.out.len 7) 0)
      (buf.byte-buf-builder-push (&mut w.out) (cast 0 : u8)))
    (for [i (iterator.range 0 (/ w.out.len 8))]
      (set!
        h
        (normalize.mix64
          (+
            (* h (cast 0x9e3779b97f4a7c15 : u64))
            (cast (le.read-u64 (& w.out.slots) (* i 8)) : u64)))))
    (cast h : i64)))

(define (decl-digest [d : (& ast.AstDecl)] [names : (Names a)]) : i64
  (let
    [w (writer names)]
    (write-decl! (&mut w) d)
    (finish (&mut w))))

(define (decls-digest [xs : (& ast.AstDeclList)] [names : (Names a)]) : i64
  (let
    [w (writer names)]
    (num! (&mut w) (ast.ast-decl-list-len xs))
    (for [i (iterator.range 0 (ast.ast-decl-list-len xs))]
      (write-decl! (&mut w) (ast.ast-decl-list-ref-borrowed xs i)))
    (finish (&mut w))))