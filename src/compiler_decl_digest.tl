;; compiler_decl_digest.tl - the content of a declaration as one number.
;;
;; Two generated declarations are the same declaration when their digests are
;; equal (SPEC 3.7.1). A library's `.tli` stores the digests of the modules it
;; generated, so they must be the same in every process: a name enters as its
;; text and owner, never as an id.
;;
;; `write-decl!` writes a declaration as bytes and `finish` hashes them. Different
;; declarations never write the same bytes, for a reader could rebuild the
;; declaration: a number has its own end, a text and a list follow their length,
;; an optional part follows 0 or 1, a name its kind, and a node is its kind, then
;; what it holds besides its children, then these. Their number is fixed by the
;; kind, or among what the node holds.
;;
;; No `match` here has a catch-all arm and every pattern names each field, so
;; a new form or field does not compile until it is placed here. Left out on
;; purpose:
;; - source spans, and `MacroExpansion`'s and generated metadata's record of
;;   who expanded what: equal output of two macros is one declaration;
;; - an integer literal's spelling (`0x10` is `16`), but not its sign;
;; - an imported function's SPMD record, which the loader adds from a package
;;   and no macro can write;
;; - whether an extern named its ABI, and whether its symbol repeats its name:
;;   the ABI and the symbol themselves are in.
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

;; Which types a bare name can be: those of the program, and of the declarations
;; that go to the module together.
(defenum Types
  (:lifetimes a)
  (Unknown)
  (Known (& a csym.CompilerSymbols) (& a ast.AstDeclList)))

;; What the names of a declaration stand for where it is installed.
(defstruct Names
  (:lifetimes a)
  ;; The module that takes the declaration, or -1.
  (module i64)
  ;; The entry file's module name, qualified by its package: the one a program
  ;; that imports the package sees. -1 leaves the entry file's names as they are,
  ;; which is enough within one program.
  (entry i64)
  (types (Types a)))

(defstruct Out
  (:lifetimes a)
  (out buf.ByteBufBuilder)
  (pools ast.AstNodePoolContext)
  (session i64)
  (type-bases i64)
  ;; The ordinals of the fresh locals met so far, which the process counts, and
  ;; `-1 - id` of the macros whose locals were met. The writer numbers them by
  ;; first use.
  (fresh ids.Vec)
  (names (Names a))
  ;; In a macro call that waits: the module of the macro that wrote it, when the
  ;; output goes there too, else -1.
  (waiting i64))

;: The parts in order: `(num! 1)` is `(num! w 1)`, and `(each count hook xs)` is
;: COUNT, then `(hook w xs index)` for every index below it.
(defmacro (put! [w : Expr] [items : Expr ...]) : Expr
  (let
    [out : Expr `unit]
    (for [i (iterator.range 0 (expr-list-length items))]
      (set!
        out
        (match (expr-list-nth items i)
          [(Expr.Call (Expr.Var "each") args)
            `(begin
              ,out
              (num! ,w ,(expr-list-nth args 0))
              (for [k (iterator.range 0 ,(expr-list-nth args 0))]
                (,(expr-list-nth args 1) ,w ,(expr-list-nth args 2) k)))]
          [(Expr.Call f args)
            `(begin
              ,out
              (,f ,w ,@args))]
          [_ (comptime-error "put!: a part must be a call")])))
    out))

;: The variant tag of an enum place.
(defmacro (tag [place : Expr]) : Expr
  `(unsafe
    (ptr-read (int->ptr (ast.ast-place-address ,place) : (Ptr i64)))))

;: Seven bits a byte, the last one below 128; the lowest bit is the sign.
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
    ;; The reserve makes room for the whole text behind the bytes in use.
    (unsafe
      (string.str-copy-bytes-into
        (string-data s)
        (ptr-cast (__tl_array-data w.out.slots) : (MutPtr u8))
        w.out.len
        len))
    (+= w.out.len len)))

(define (unknown-name)
  (:cold) : never
  (abort.compiler-abort
    "tl: compiler_decl_digest: a declaration holds a name of an unknown kind\n"))

;: A module: the entry file's is empty in every program.
(define (owner! [w : (&mut (Out a))] [id : i64]) : unit
  (name!
    w
    (if (and (= id cbi.compiler-builtin-id-fix-empty) (>= w.names.entry 0))
      w.names.entry
      id)))

;: A name without a record says no owner. A bare type that the output's module
;: does not declare is the entry file's.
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
        (declares-type? symbols cbi.compiler-builtin-id-fix-empty id)
        (not (declares-type? symbols w.names.module id))
        (not
          (any? [i (iterator.range 0 (ast.ast-decl-list-len together))]
            (match (ast.ast-decl-unwrapped-ref
              (ast.ast-decl-list-ref-borrowed together i))
              [(or (DefEnum _ own _ _) (DefEnumLifetimes _ own _ _ _)
                   (DefStruct _ own _ _ _) (DefStructLifetimes _ own _ _ _ _))
                (= own id)]
              [_ false]))))]))

(define (declares-type?
  [symbols : (& csym.CompilerSymbols)]
  [module : i64]
  [id : i64]) : bool
  (>=
    (csym.compiler-symbols-lookup-type-in-module-id-or symbols module id -1)
    0))

;: A negative id is no name, or a tuple place's index as the parser keeps it.
(define (name! [w : (&mut (Out a))] [id : i64]) : unit
  (when (< id 0) (put! w (num! -1) (num! id)) (return unit))
  (match (cis.intern-structural-session-record-for-raw
    (cis.InternStructuralSessionHandle w.session)
    id)
    [(No)
      (unless (ci.intern-renderable-id? id) (unknown-name))
      (put! w (num! 0) (text! (& (ci.intern-str id))))]
    [(Some r)
      ;; Hygiene gives a name its owner once that is declared: where the bare
      ;; name is the same one, it is written bare.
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
          ;; A role code, a constant of `intern-macro-global-role-code`.
          (put! w (num! r.left-id) (owner! r.middle-id) (name! r.right-id))]
        [(= r.kind (ci.intern-structural-kind-macro-local))
          ;; The macro that wrote it: of two locals only whether it is the same.
          (put!
            w
            (ordinal! (- -1 r.left-id))
            (scope! r.middle-id)
            (name! r.right-id))]
        [(= r.kind (ci.intern-structural-kind-expression-name))
          ;; 0 is no origin.
          (name!
            w
            (if (= r.left-id 0)
              -1
              r.left-id))
          (put! w (name! r.middle-id) (name! r.right-id))]
        [(= r.kind (ci.intern-structural-kind-fresh-local))
          (put! w (ordinal! r.left-id) (name! r.right-id))]
        [else (unknown-name)])]))

;: What tells two locals of one spelling apart, by its first use.
(define (ordinal! [w : (&mut (Out a))] [key : i64]) : unit
  (let
    [at : i64 0]
    (while (and (< at w.fresh.len) (!= (array-ref w.fresh.slots at) key))
      (+= at 1))
    (when (= at w.fresh.len) (ids.push-ref! (&mut w.fresh) key))
    (num! w at)))

;: What tells a macro's locals of one spelling apart: the expansion depth, or a
;: pair of the depth and the name a computed binder came from.
(define (scope! [w : (&mut (Out a))] [scope : i64]) : unit
  (match (cis.intern-structural-session-record-for-raw
    (cis.InternStructuralSessionHandle w.session)
    scope)
    [(No) (put! w (num! 0) (num! scope))]
    [(Some r) (put! w (num! 1) (num! r.left-id) (name! r.right-id))]))

(define (link-name! [w : (&mut (Out a))] [id : ci.InternId]) : unit
  (text! w (& (ci.intern-id-str id))))

(define (stored-name! [w : (&mut (Out a))] [list : i64] [i : i64]) : unit
  (name! w (ast.ast-type-list-store-get w.type-bases list i)))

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
      (put!
        w
        (type-name! id)
        (each
          (ast.ast-type-list-store-len w.type-bases lifetimes)
          stored-name!
          lifetimes))]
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
      ;; -1 and 18446744073709551615 have the same bits.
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
  (put! w (each xs.len pattern-at! xs)))

(define (pattern-at!
  [w : (&mut (Out a))]
  [xs : (& ast.AstPatternList)]
  [i : i64]) : unit
  (pattern-ref! w (& (array-ref xs.slots i))))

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

(define (param! [w : (&mut (Out a))] [xs : (& ast.AstParamList)] [i : i64]) : unit
  (match (& (array-ref xs.slots i))
    [(Param id ty comptime?) (put! w (name! id) (type! ty) (flag! comptime?))]))

(define (binding!
  [w : (&mut (Out a))]
  [xs : (& ast.AstLetBindingList)]
  [i : i64]) : unit
  (match (& (array-ref xs.slots i))
    [(Binding id ty _) (put! w (name! id) (maybe-type! ty))]))

(define (resource!
  [w : (&mut (Out a))]
  [xs : (& ast.AstResourceBindingList)]
  [i : i64]) : unit
  (match (& (array-ref xs.slots i))
    [(Binding id _ _ move-aware?) (put! w (name! id) (flag! move-aware?))]))

;; The fold over the children passes an absent slot by.
(define (slot-present!
  [w : (&mut (Out a))]
  [xs : (& ast.AstExprList)]
  [i : i64]) : unit
  (flag! w (>= (ast.ast-expr-list-get xs i 0) 0)))

;; What a node holds besides its children, their number if its kind leaves it
;; open.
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
      (put! w (each items.len slot-present! items))]
    [(Literal value) (literal! w value)]
    ;; A type among the arguments of an import's macro is a `Var` too.
    [(Var id) (type-name! w id)]
    [(or (Set id _) (StructGet _ id) (StructSet _ id _) (ForeachActive id _))
      (name! w id)]
    [(Binary op _ _) (num! w (tag op))]
    [(Unary op _) (num! w (tag op))]
    [(TupleRef _ index) (num! w index)]
    [(Borrow mutable? lifetime _) (put! w (flag! mutable?) (name! lifetime))]
    [(BinaryData data)
      (match (& (deref data))
        [(Stored bytes) (put! w (num! 0) (text! bytes))]
        [(LzssSource text window)
          (put! w (num! 1) (text! text) (text! window))])]
    [(WithRegion id items) (put! w (name! id) (num! items.len))]
    [(Let payload)
      (match payload
        [(Let bindings _) (put! w (each bindings.len binding! bindings))])]
    [(Lambda payload)
      (match payload
        [(Lambda params ret _)
          (put! w (each params.len param! params) (maybe-type! ret))])]
    [(Match payload)
      (match payload
        [(Match _ arms) (num! w arms.len)])]
    [(WithResource payload)
      (match payload
        [(WithResource bindings items)
          (put! w (each bindings.len resource! bindings) (num! items.len))])]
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

;; An unspanned node is neither `Spanned` nor `MacroExpansion`.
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

(define (cleanup-name! [w : (&mut (Out a))] [id : ci.InternSyntaxId]) : unit
  (put! w (num! 1) (name! (ci.intern-syntax-id-value id))))

(define (struct-cleanup! [w : (&mut (Out a))] [hook : (& ast.AstStructCleanup)]) : unit
  (match hook
    [(No) (num! w 0)]
    [(Fn id) (cleanup-name! w id)]))

(define (enum-cleanup! [w : (&mut (Out a))] [hook : (& ast.AstEnumCleanup)]) : unit
  (match hook
    [(No) (num! w 0)]
    [(Fn id) (cleanup-name! w id)]))

(define (field! [w : (&mut (Out a))] [xs : (& ast.AstFieldDefList)] [i : i64]) : unit
  (match (& (array-ref xs.slots i))
    [(Def id ty hook opaque?)
      (put! w (name! (ci.intern-syntax-id-value id)) (type! ty))
      (match hook
        [(No) (num! w 0)]
        [(Fn id) (cleanup-name! w id)]
        [(Owned) (num! w 2)])
      (flag! w opaque?)]))

(define (payload! [w : (&mut (Out a))] [xs : (& ast.AstTypeList)] [i : i64]) : unit
  (type-id! w (array-ref xs.slots i)))

(define (payload-cleanup!
  [w : (&mut (Out a))]
  [xs : (& ast.AstVariantPayloadCleanupList)]
  [i : i64]) : unit
  (match (& (array-ref xs.slots i))
    [(No) (num! w 0)]
    [(Fn id) (cleanup-name! w id)]
    [(Owned) (num! w 2)]))

(define (variant!
  [w : (&mut (Out a))]
  [xs : (& ast.AstVariantDefList)]
  [i : i64]) : unit
  (match (& (array-ref xs.slots i))
    [(Def id payloads hooks)
      (put!
        w
        (name! id)
        (each payloads.len payload! payloads)
        (each hooks.len payload-cleanup! hooks))]))

(define (lifetime!
  [w : (&mut (Out a))]
  [xs : (& ast.AstLifetimeList)]
  [i : i64]) : unit
  (name! w (array-ref xs.slots i)))

(define (field-align!
  [w : (&mut (Out a))]
  [xs : (& ast.AstFieldAligns)]
  [i : i64]) : unit
  (num! w (ast.ast-field-aligns-ref xs i)))

(define (repr! [w : (&mut (Out a))] [value : (& ast.AstStructRepr)]) : unit
  (match (ast.ast-struct-repr-value-ref value)
    [(Default align aligns)
      (put!
        w
        (num! 0)
        (num! align)
        (each (ast.ast-field-aligns-len aligns) field-align! aligns))]
    [(C align aligns)
      (put!
        w
        (num! 1)
        (num! align)
        (each (ast.ast-field-aligns-len aligns) field-align! aligns))]))

(define (spmd-class!
  [w : (&mut (Out a))]
  [xs : (& ast.AstSpmdParamClassList)]
  [i : i64]) : unit
  (num! w (tag (array-ref xs.slots i))))

(define (specialization!
  [w : (&mut (Out a))]
  [xs : (& ast.AstSpmdSpecializationList)]
  [i : i64]) : unit
  (match (& (array-ref xs.slots i))
    [(ast.AstSpmdSpecialization lanes args result index-param)
      (put!
        w
        (num! lanes)
        (each args.len spmd-class! args)
        (num! (tag result))
        (num! index-param))]))

(define (fn-metadata! [w : (&mut (Out a))] [value : (& ast.AstFnMetadata)]) : unit
  (match value
    [(No) (num! w 0)]
    [(Export symbol) (put! w (num! 1) (link-name! symbol))]
    [(CExport symbol) (put! w (num! 2) (link-name! symbol))]
    [(SpmdCallable items)
      (put! w (num! 3) (each items.len specialization! items))]))

(define (link-input!
  [w : (&mut (Out a))]
  [xs : (& ast.AstExternLinkInputList)]
  [i : i64]) : unit
  (match (& (array-ref xs.slots i))
    [(ast.AstExternLinkInput kind input _ _)
      (put! w (num! (tag kind)) (text! input))]))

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
      (put! w (link-name! symbol) (each inputs.len link-input! inputs))]))

(define (macro-import! [w : (&mut (Out a))] [value : (& ast.AstMacroImport)]) : unit
  (match value
    [(ast.AstMacroImport call context)
      (match context
        [(No) (num! w 0)]
        [(Some id)
          (put! w (num! 1) (owner! id))
          (when (= id w.names.module) (set! w.waiting id))])
      (expr! w call)
      (set! w.waiting -1)]))

(define (import-spec! [w : (&mut (Out a))] [value : (& ast.AstImportSpec)]) : unit
  (match value
    [(Spec kind path module alias _)
      (num! w (tag (deref kind)))
      (match kind
        [(or (Module) (ModuleAll)) unit]
        [(ModuleItem item) (name! w item)]
        [(or (Macro call) (MacroDecls call)) (macro-import! w call)])
      ;; The module says what a path resolved to, on any machine.
      (match module
        [(No) (put! w (num! 0) (text! path))]
        [(Some id) (put! w (num! 1) (name! id))])
      (match alias
        [(No) (num! w 0)]
        [(Some id) (put! w (num! 1) (name! id))])]))

(define (test-metadata! [w : (&mut (Out a))] [value : (& ast.AstTestMetadata)]) : unit
  (match value
    [(ast.AstTestMetadata row)
      (match row
        [(None) (num! w 0)]
        [(Metadata ignored slow? timeout should-fail)
          (num! w 1)
          (match ignored
            [(No) (num! w 0)]
            [(Some reason) (put! w (num! 1) (text! reason))])
          (put! w (flag! slow?) (num! timeout) (text! should-fail))])]))

(define (type-kind!
  [w : (&mut (Out a))]
  [xs : (& ast.AstMacroTypeKindList)]
  [i : i64]) : unit
  (num! w (array-ref xs.slots i)))

(define (macro-param!
  [w : (&mut (Out a))]
  [xs : (& ast.AstMacroParamList)]
  [i : i64]) : unit
  (match (& (array-ref xs.slots i))
    [(Param id ty variadic? kinds)
      (put!
        w
        (name! id)
        (type! ty)
        (flag! variadic?)
        (each kinds.len type-kind! kinds))]))

(define (dispatch-variant!
  [w : (&mut (Out a))]
  [xs : (& ast.AstDispatchVariantList)]
  [i : i64]) : unit
  (match (& (array-ref xs.slots i))
    [(Variant isa target) (put! w (num! (tag isa)) (name! target))]))

(define (decl-at! [w : (&mut (Out a))] [xs : (& ast.AstDeclList)] [i : i64]) : unit
  (write-decl! w (ast.ast-decl-list-ref-borrowed xs i)))

(define (write-decl! [w : (&mut (Out a))] [d : (& ast.AstDecl)]) : unit
  (num! w (tag (deref d)))
  (match d
    [(Module id) (name! w id)]
    [(ModuleBody id body)
      (put! w (name! id) (each (ast.ast-decl-list-len body) decl-at! body))]
    [(Def meta id ty body)
      (put! w (marks! meta) (name! id) (maybe-type! ty) (expr! body))]
    [(DefFn meta id params ret body metadata)
      (put!
        w
        (marks! meta)
        (name! id)
        (each params.len param! params)
        (type! ret)
        (expr! body)
        (fn-metadata! metadata))]
    [(DefMacro meta id params ret body)
      (put!
        w
        (marks! meta)
        (name! id)
        (each params.len macro-param! params)
        (type! ret)
        (expr! body))]
    [(Extern meta id kind metadata ty)
      (put!
        w
        (marks! meta)
        (name! id)
        (num! (tag kind))
        (extern-metadata! metadata)
        (type! ty))]
    [(DefEnum meta id hook items)
      (put!
        w
        (marks! meta)
        (name! id)
        (enum-cleanup! hook)
        (each items.len variant! items))]
    [(DefEnumLifetimes meta id params hook items)
      (put!
        w
        (marks! meta)
        (name! id)
        (each params.len lifetime! params)
        (enum-cleanup! hook)
        (each items.len variant! items))]
    [(DefStruct meta id layout hook items)
      (put!
        w
        (marks! meta)
        (name! id)
        (repr! layout)
        (struct-cleanup! hook)
        (each items.len field! items))]
    [(DefStructLifetimes meta id params layout hook items)
      (put!
        w
        (marks! meta)
        (name! id)
        (each params.len lifetime! params)
        (repr! layout)
        (struct-cleanup! hook)
        (each items.len field! items))]
    [(Import meta spec) (put! w (marks! meta) (import-spec! spec))]
    [(or (IncludeStr id path) (IncludeStrComptime id path)
         (IncludeStrLzss id path) (IncludeBin id path))
      (put! w (name! id) (text! path))]
    [(DefDispatch meta id items)
      (put! w (marks! meta) (name! id) (each items.len dispatch-variant! items))]
    [(Test id body metadata _)
      (put! w (name! id) (expr! body) (test-metadata! metadata))]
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
      names
      -1)))

;: Eight bytes a step. `mix64` is a bijection and so is an odd factor: a step
;: is one in the word for each state and in the state for each word, and swapping
;: the two gives another sum. The length goes first, for the zeros at the end.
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

;: The digest of `d`, whose nodes and names belong to the installed pools and
;: intern session.
(define (decl-digest [d : (& ast.AstDecl)] [names : (Names a)]) : i64
  (let
    [w (writer names)]
    (write-decl! (&mut w) d)
    (finish (&mut w))))

;: The digest of `items` in order.
(define (decls-digest [xs : (& ast.AstDeclList)] [names : (Names a)]) : i64
  (let
    [w (writer names)]
    (put! (&mut w) (each (ast.ast-decl-list-len xs) decl-at! xs))
    (finish (&mut w))))