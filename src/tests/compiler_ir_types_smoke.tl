;; compiler_ir_types_smoke.tl - Runnable IR type/effect smoke.
(import stdlib.iterator)
(import stdlib.str_cat_runtime as str_cat)
(import stdlib.arena)
(import stdlib.string)
(import compiler_ir_types)
(import compiler_optimize as opt)
(import compiler_liveness as live)
(import compiler_owned_view as owned_view)

(define (compiler-ir-types-smoke-instr-seq-prepend
  [instr : compiler_ir_types.CompilerIrInstr]
  [rest : compiler_ir_types.CompilerIrInstrSeq]) : compiler_ir_types.CompilerIrInstrSeq
  (let
    [builder : compiler_ir_types.CompilerIrInstrBuilder
      (compiler_ir_types.compiler-ir-instr-builder-with-capacity (+ rest.len 1))]
    (compiler_ir_types.compiler-ir-instr-builder-push! (&mut builder) instr)
    (compiler_ir_types.compiler-ir-instr-builder-append-seq-range!
      (&mut builder)
      (&mut rest)
      0
      rest.len)
    (compiler_ir_types.compiler-ir-instr-builder-to-seq builder)))

(import compiler_ast_types as ast)
(import compiler_intern as ci)
(import compiler_intern_state as cis)
(import compiler_builtin_ids as cbi)

(define (compiler-ir-smoke-symbol-id [name : String]) : i64
  (ci.intern-generated-canonical-name name))

(define (compiler-ir-smoke-access-eq?
  [a : compiler_ir_types.CompilerIrMemAccess]
  [b : compiler_ir_types.CompilerIrMemAccess]) : bool
  (match a
    [(None)
      (match b
        [(None) true]
        [_ false])]
    [(Read)
      (match b
        [(Read) true]
        [_ false])]
    [(Write (Cell name))
      (match b
        [(Write (Cell other)) (= name other)]
        [_ false])]
    [(Write (Pointer))
      (match b
        [(Write (Pointer)) true]
        [_ false])]
    [(Call)
      (match b
        [(Call) true]
        [_ false])]
    [(Barrier)
      (match b
        [(Barrier) true]
        [_ false])]
    [(Exit)
      (match b
        [(Exit) true]
        [_ false])]))

(define (compiler-ir-smoke-runtime-access-is?
  [name : i64]
  [effect : compiler_ir_types.CompilerIrMemAccess]) : bool
  (compiler-ir-smoke-access-eq?
    (compiler_ir_types.compiler-ir-runtime-mem-access name)
    effect))

(define (compiler-ir-smoke-runtime-effect-ids-ok?) : bool
  (and
    (compiler-ir-smoke-runtime-access-is?
      cbi.compiler-builtin-id-tl-region-mark
      Read)
    (compiler-ir-smoke-runtime-access-is?
      cbi.compiler-builtin-id-tl-stdin-eof-label
      Read)
    (compiler-ir-smoke-runtime-access-is?
      cbi.compiler-builtin-id-tl-alloc
      (Write (Pointer)))
    (compiler-ir-smoke-runtime-access-is?
      cbi.compiler-builtin-id-tl-int-to-string
      (Write (Pointer)))
    (compiler-ir-smoke-runtime-access-is?
      cbi.compiler-builtin-id-tl-substring
      (Write (Pointer)))
    (compiler-ir-smoke-runtime-access-is?
      cbi.compiler-builtin-id-tl-string-concat
      (Write (Pointer)))
    (compiler-ir-smoke-runtime-access-is?
      cbi.compiler-builtin-id-tl-string-concat3
      (Write (Pointer)))
    (compiler-ir-smoke-runtime-access-is?
      cbi.compiler-builtin-id-tl-string-concat4
      (Write (Pointer)))
    (compiler-ir-smoke-runtime-access-is?
      cbi.compiler-builtin-id-tl-string-concat5
      (Write (Pointer)))
    (compiler-ir-smoke-runtime-access-is?
      cbi.compiler-builtin-id-tl-region-reset
      (Write (Pointer)))
    (compiler-ir-smoke-runtime-access-is?
      cbi.compiler-builtin-id-tl-array-zero
      (Write (Pointer)))
    (compiler-ir-smoke-runtime-access-is?
      cbi.compiler-builtin-id-tl-mem-fill8
      (Write (Pointer)))
    (compiler-ir-smoke-runtime-access-is?
      cbi.compiler-builtin-id-tl-flush-stdout-label
      (Write (Pointer)))
    (compiler-ir-smoke-runtime-access-is?
      cbi.compiler-builtin-id-tl-abort-label
      Exit)
    (compiler-ir-smoke-runtime-access-is?
      cbi.compiler-builtin-id-tl-oob-abort
      Exit)
    (compiler-ir-smoke-runtime-access-is?
      cbi.compiler-builtin-id-tl-div-abort
      Exit)
    (compiler-ir-smoke-runtime-access-is?
      cbi.compiler-builtin-id-tl-shift-abort
      Exit)))

(define (compiler-ir-smoke-runtime-effect-identity-ok?) : bool
  (let
    [generated-alloc : i64 (ci.intern-generated-canonical-name "tl_alloc")]
    [generated-abort : i64 (ci.intern-generated-canonical-name ".L_tl_abort")]
    [unknown-extern : i64 (ci.intern-source-slice "user_or_extern_call" 0 19)]
    (and
      (not (= generated-alloc cbi.compiler-builtin-id-tl-alloc))
      (string.eq
        (compiler_ir_types.compiler-ir-symbol-text generated-alloc)
        (compiler_ir_types.compiler-ir-symbol-text
          cbi.compiler-builtin-id-tl-alloc))
      (compiler_ir_types.compiler-ir-symbol-eq?
        cbi.compiler-builtin-id-tl-alloc
        cbi.compiler-builtin-id-tl-alloc)
      (not
        (compiler_ir_types.compiler-ir-symbol-eq?
          generated-alloc
          cbi.compiler-builtin-id-tl-alloc))
      (compiler-ir-smoke-runtime-access-is? generated-alloc Call)
      (compiler-ir-smoke-runtime-access-is? generated-abort Call)
      (compiler-ir-smoke-runtime-access-is? unknown-extern Call))))

(define (compiler-ir-smoke-runtime-effect-reset-ok?) : bool
  (let
    [old-alloc : i64 cbi.compiler-builtin-id-tl-alloc]
    [old-stdin : i64 cbi.compiler-builtin-id-tl-stdin-eof-label]
    (ci.intern-reset!)
    (cbi.compiler-builtin-reset!)
    (ci.intern-source-slice "reset-prefix" 0 12)
    (cbi.compiler-builtin-initialize-for-parse!)
    (and
      (not (= old-alloc cbi.compiler-builtin-id-tl-alloc))
      (not (= old-stdin cbi.compiler-builtin-id-tl-stdin-eof-label))
      (compiler-ir-smoke-runtime-effect-ids-ok?)
      (compiler-ir-smoke-runtime-effect-identity-ok?))))

(define (compiler-ir-smoke-runtime-effect-self-test-ok?) : bool
  (ci.intern-reset!)
  (cbi.compiler-builtin-reset!)
  (cbi.compiler-builtin-initialize-for-parse!)
  (and
    (compiler-ir-smoke-runtime-effect-ids-ok?)
    (compiler-ir-smoke-runtime-effect-identity-ok?)
    (compiler-ir-smoke-runtime-effect-reset-ok?)))

(define (compiler-ir-smoke-function-seq-first-name?
  [functions : (& compiler_ir_types.CompilerIrFunctionSeq)]
  [want : String]) : bool
  (if (= functions.len 0)
    false
    (match (compiler_ir_types.compiler-ir-function-seq-borrow functions 0)
      [(Function name _ _ _ _ _ _) (string.eq (ci.intern-str name) want)])))

(define (compiler-ir-smoke-function-seq-name-at?
  [functions : (& functions compiler_ir_types.CompilerIrFunctionSeq)]
  [index : i64]
  [want : String]) : bool
  (if (or (< index 0) (>= index functions.len))
    false
    (match (compiler_ir_types.compiler-ir-function-seq-borrow functions index)
      [(Function name _ _ _ _ _ _) (string.eq (ci.intern-str name) want)])))

(define (compiler-ir-smoke-block-list-label-at?
  [blocks : (& blocks compiler_ir_types.CompilerIrBlockList)]
  [index : i64]
  [want : i64]) : bool
  (match blocks
    [(Array seq)
      (and
        (>= index 0)
        (< index (compiler_ir_types.compiler-ir-block-seq-count seq))
        (match (compiler_ir_types.compiler-ir-block-seq-borrow seq index)
          [(Block label _) (= label want)]))]))

(define (compiler-ir-smoke-param-seq-entry-i64?
  [seq : (& compiler_ir_types.CompilerIrParamSeq)]
  [index : i64]
  [want-name : String]
  [want-var : i64]) : bool
  (if (or
    (< index 0)
    (>= index (compiler_ir_types.compiler-ir-param-seq-count seq)))
    false
    (match (compiler_ir_types.compiler-ir-param-seq-borrow seq index)
      [(Param name ty var)
        (and
          (string.eq name want-name)
          (= var want-var)
          (match ty
            [(I64) true]
            [_ false]))])))

(define (compiler-ir-smoke-param-seq-entry-bool?
  [seq : (& compiler_ir_types.CompilerIrParamSeq)]
  [index : i64]
  [want-name : String]
  [want-var : i64]) : bool
  (if (or
    (< index 0)
    (>= index (compiler_ir_types.compiler-ir-param-seq-count seq)))
    false
    (match (compiler_ir_types.compiler-ir-param-seq-borrow seq index)
      [(Param name ty var)
        (and
          (string.eq name want-name)
          (= var want-var)
          (match ty
            [(Bool) true]
            [_ false]))])))

(define (compiler-ir-smoke-dense-function-params-ok?) : bool
  (let
    [params : compiler_ir_types.CompilerIrParamSeq
      (compiler_ir_types.compiler-ir-param-seq-prepend
        (Param "value" (I64) 2)
        (compiler_ir_types.compiler-ir-param-seq-prepend
          (Param "flag" (Bool) 5)
          (compiler_ir_types.compiler-ir-param-seq-empty)))]
    [func : compiler_ir_types.CompilerIrFunction
      (Function
        (compiler-ir-smoke-symbol-id "with_params")
        params
        (Unit)
        6
        (compiler_ir_types.compiler-ir-block-list-empty)
        Ordinary
        false)]
    [cloned : compiler_ir_types.CompilerIrFunction
      (compiler_ir_types.compiler-ir-clone-function
        (ast.ast-node-pool-reader-context-current)
        (& func))]
    (and
      (match func
        [(Function _ stored _ _ _ _ _)
          (and
            (= (compiler_ir_types.compiler-ir-param-seq-count stored) 2)
            (compiler-ir-smoke-param-seq-entry-i64? stored 0 "value" 2)
            (compiler-ir-smoke-param-seq-entry-bool? stored 1 "flag" 5))])
      (match cloned
        [(Function _ stored _ _ _ _ _)
          (and
            (= (compiler_ir_types.compiler-ir-param-seq-count stored) 2)
            (compiler-ir-smoke-param-seq-entry-i64? stored 0 "value" 2)
            (compiler-ir-smoke-param-seq-entry-bool? stored 1 "flag" 5))]))))

(define (compiler-ir-smoke-function-seq-count-two?
  [functions : (& functions compiler_ir_types.CompilerIrFunctionSeq)]) : bool
  (= functions.len 2))

(define (compiler-ir-smoke-global-seq-count?
  [globals : (& compiler_ir_types.CompilerIrGlobalSeq)]
  [want : i64]) : bool
  (= (compiler_ir_types.compiler-ir-global-seq-count globals) want))

(define (compiler-ir-smoke-extern-seq-count?
  [externs : (& compiler_ir_types.CompilerIrExternSeq)]
  [want : i64]) : bool
  (= (compiler_ir_types.compiler-ir-extern-seq-count externs) want))

(define (compiler-ir-smoke-global-seq-name-at?
  [globals : (& compiler_ir_types.CompilerIrGlobalSeq)]
  [index : i64]
  [want : String]) : bool
  (if (or (< index 0) (>= index globals.len))
    false
    (match (compiler_ir_types.compiler-ir-global-seq-borrow globals index)
      [(Global name _ _ _) (string.eq (ci.intern-str name) want)])))

(define (compiler-ir-smoke-global-seq-two
  [first : compiler_ir_types.CompilerIrGlobal]
  [second : compiler_ir_types.CompilerIrGlobal]) : compiler_ir_types.CompilerIrGlobalSeq
  (let
    [builder : compiler_ir_types.CompilerIrGlobalBuilder
      (compiler_ir_types.compiler-ir-global-builder-with-capacity 2)]
    (compiler_ir_types.compiler-ir-global-builder-push! (&mut builder) first)
    (compiler_ir_types.compiler-ir-global-builder-push! (&mut builder) second)
    (compiler_ir_types.compiler-ir-global-builder-to-seq builder)))

(define (compiler-ir-smoke-extern-seq-name-at?
  [externs : (& compiler_ir_types.CompilerIrExternSeq)]
  [index : i64]
  [want : String]) : bool
  (if (or (< index 0) (>= index externs.len))
    false
    (match (compiler_ir_types.compiler-ir-extern-seq-borrow externs index)
      [(Extern _ _ name _ _ _ _ _ _ _ _ _) (string.eq name want)])))

(define (compiler-ir-smoke-global-extern-seq-roundtrip-ok?) : bool
  (let
    [first-global : compiler_ir_types.CompilerIrGlobal
      (Global
        (compiler-ir-smoke-symbol-id "first-global")
        (I64)
        (Const (I64 1))
        (compiler_ir_types.CompilerIrGlobalStorage.Word))]
    [second-global : compiler_ir_types.CompilerIrGlobal
      (Global
        (compiler-ir-smoke-symbol-id "second-global")
        (Bool)
        (Const (Bool true))
        (compiler_ir_types.CompilerIrGlobalStorage.Word))]
    [compact-globals : compiler_ir_types.CompilerIrGlobalSeq
      (compiler-ir-smoke-global-seq-two first-global second-global)]
    [cloned-globals : compiler_ir_types.CompilerIrGlobalSeq
      (compiler_ir_types.compiler-ir-clone-global-seq
        (ast.ast-node-pool-reader-context-current)
        (& compact-globals))]
    [first-extern : compiler_ir_types.CompilerIrExtern
      (compiler_ir_types.compiler-ir-extern-default-id
        (compiler-ir-smoke-symbol-id "first-extern")
        "first-extern"
        (I64))]
    [second-extern : compiler_ir_types.CompilerIrExtern
      (compiler_ir_types.compiler-ir-extern-default-id
        (compiler-ir-smoke-symbol-id "second-extern")
        "second-extern"
        (Bool))]
    [extern-builder : compiler_ir_types.CompilerIrExternBuilder
      (compiler_ir_types.compiler-ir-extern-builder-with-capacity 1)]
    [_externs : unit
      (begin
        (compiler_ir_types.compiler-ir-extern-builder-push!
          (&mut extern-builder)
          first-extern)
        (compiler_ir_types.compiler-ir-extern-builder-push!
          (&mut extern-builder)
          second-extern))]
    [compact-externs : compiler_ir_types.CompilerIrExternSeq
      (compiler_ir_types.compiler-ir-extern-builder-snapshot-seq
        (& extern-builder))]
    [cloned-externs : compiler_ir_types.CompilerIrExternSeq
      (compiler_ir_types.compiler-ir-clone-extern-seq
        (ast.ast-node-pool-reader-context-current)
        (& compact-externs))]
    [summary : compiler_ir_types.CompilerIrSummary
      (compiler_ir_types.compiler-ir-program-summary
        (&
          (Program
            (compiler_ir_types.compiler-ir-clone-global-seq
              (ast.ast-node-pool-reader-context-current)
              (& compact-globals))
            (compiler_ir_types.compiler-ir-function-seq-empty)
            (compiler_ir_types.compiler-ir-clone-extern-seq
              (ast.ast-node-pool-reader-context-current)
              (& compact-externs))
            (compiler_ir_types.CompilerIrReturnStorageAuthority.None))))]
    (and
      (compiler-ir-smoke-global-seq-count? compact-globals 2)
      (compiler-ir-smoke-global-seq-name-at? compact-globals 0 "first-global")
      (compiler-ir-smoke-global-seq-name-at? compact-globals 1 "second-global")
      (compiler-ir-smoke-global-seq-name-at? cloned-globals 0 "first-global")
      (compiler-ir-smoke-extern-seq-count? compact-externs 2)
      (compiler-ir-smoke-extern-seq-name-at? compact-externs 0 "first-extern")
      (compiler-ir-smoke-extern-seq-name-at? compact-externs 1 "second-extern")
      (compiler-ir-smoke-extern-seq-name-at? cloned-externs 0 "first-extern")
      (compiler-ir-smoke-extern-seq-name-at? cloned-externs 1 "second-extern")
      (= (compiler_ir_types.compiler-ir-summary-globals summary) 2)
      (= (compiler_ir_types.compiler-ir-summary-functions summary) 0)
      (= (compiler_ir_types.compiler-ir-summary-externs summary) 2))))

(define (compiler-ir-smoke-function-seq-roundtrip-ok?) : bool
  (let
    [entry-instrs : compiler_ir_types.CompilerIrInstrSeq
      (compiler-ir-types-smoke-instr-seq-prepend
        (Mov 1 (I64 10) (I64))
        (compiler-ir-types-smoke-instr-seq-prepend
          (Return (Some (Var 1)))
          (compiler_ir_types.compiler-ir-instr-seq-empty)))]
    [blocks : compiler_ir_types.CompilerIrBlockList
      (compiler_ir_types.compiler-ir-blocks
        (compiler_ir_types.CompilerIrBlock.Block
          (compiler_ir_types.compiler-ir-label "entry")
          entry-instrs))]
    [first : compiler_ir_types.CompilerIrFunction
      (Function
        (compiler-ir-smoke-symbol-id "first")
        (compiler_ir_types.compiler-ir-param-seq-empty)
        (I64)
        2
        (compiler_ir_types.compiler-ir-clone-block-list
          (ast.ast-node-pool-reader-context-current)
          (& blocks))
        Ordinary
        false)]
    [second : compiler_ir_types.CompilerIrFunction
      (Function
        (compiler-ir-smoke-symbol-id "second")
        (compiler_ir_types.compiler-ir-param-seq-empty)
        (I64)
        2
        blocks
        Ordinary
        false)]
    [functions : compiler_ir_types.CompilerIrFunctionSeq
      (compiler_ir_types.compiler-ir-function-seq-prepend
        first
        (compiler_ir_types.compiler-ir-function-seq-prepend
          second
          (compiler_ir_types.compiler-ir-function-seq-empty)))]
    [compact : compiler_ir_types.CompilerIrFunctionSeq functions]
    [cloned : compiler_ir_types.CompilerIrFunctionSeq
      (compiler_ir_types.compiler-ir-clone-function-seq
        (ast.ast-node-pool-reader-context-current)
        (& compact))]
    [summary : compiler_ir_types.CompilerIrSummary
      (compiler_ir_types.compiler-ir-program-summary
        (&
          (Program
            (compiler_ir_types.compiler-ir-global-seq-empty)
            (compiler_ir_types.compiler-ir-clone-function-seq
              (ast.ast-node-pool-reader-context-current)
              (& compact))
            (compiler_ir_types.compiler-ir-extern-seq-empty)
            (compiler_ir_types.CompilerIrReturnStorageAuthority.None))))]
    (and
      (compiler-ir-smoke-function-seq-count-two? compact)
      (compiler-ir-smoke-function-seq-count-two? cloned)
      (= (compiler_ir_types.compiler-ir-function-seq-count compact) 2)
      (compiler-ir-smoke-function-seq-first-name? compact "first")
      (= (compiler_ir_types.compiler-ir-function-seq-block-count compact) 2)
      (=
        (compiler_ir_types.compiler-ir-function-seq-instruction-count compact)
        4)
      (= (compiler_ir_types.compiler-ir-summary-functions summary) 2)
      (= (compiler_ir_types.compiler-ir-summary-blocks summary) 2)
      (= (compiler_ir_types.compiler-ir-summary-instructions summary) 4))))

(define (compiler-ir-smoke-reversed-compaction-ok?) : bool
  (let
    [first-block : compiler_ir_types.CompilerIrBlock
      (Block
        (compiler_ir_types.compiler-ir-label "first")
        (compiler_ir_types.compiler-ir-instr-seq-empty))]
    [second-block : compiler_ir_types.CompilerIrBlock
      (Block
        (compiler_ir_types.compiler-ir-label "second")
        (compiler_ir_types.compiler-ir-instr-seq-empty))]
    [third-block : compiler_ir_types.CompilerIrBlock
      (Block
        (compiler_ir_types.compiler-ir-label "third")
        (compiler_ir_types.compiler-ir-instr-seq-empty))]
    [compact-blocks : compiler_ir_types.CompilerIrBlockList
      (compiler_ir_types.compiler-ir-blocks
        first-block
        second-block
        third-block)]
    [first-func : compiler_ir_types.CompilerIrFunction
      (Function
        (compiler-ir-smoke-symbol-id "first-func")
        (compiler_ir_types.compiler-ir-param-seq-empty)
        (Unit)
        0
        (compiler_ir_types.compiler-ir-clone-block-list
          (ast.ast-node-pool-reader-context-current)
          (& compact-blocks))
        Ordinary
        false)]
    [second-func : compiler_ir_types.CompilerIrFunction
      (Function
        (compiler-ir-smoke-symbol-id "second-func")
        (compiler_ir_types.compiler-ir-param-seq-empty)
        (Unit)
        0
        (compiler_ir_types.compiler-ir-clone-block-list
          (ast.ast-node-pool-reader-context-current)
          (& compact-blocks))
        Ordinary
        false)]
    [third-func : compiler_ir_types.CompilerIrFunction
      (Function
        (compiler-ir-smoke-symbol-id "third-func")
        (compiler_ir_types.compiler-ir-param-seq-empty)
        (Unit)
        0
        (compiler_ir_types.compiler-ir-clone-block-list
          (ast.ast-node-pool-reader-context-current)
          (& compact-blocks))
        Ordinary
        false)]
    [reversed-functions : compiler_ir_types.CompilerIrFunctionSeq
      (compiler_ir_types.compiler-ir-function-seq-prepend
        (compiler_ir_types.clone-compiler-ir-function (& third-func))
        (compiler_ir_types.compiler-ir-function-seq-prepend
          (compiler_ir_types.clone-compiler-ir-function (& second-func))
          (compiler_ir_types.compiler-ir-function-seq-prepend
            (compiler_ir_types.clone-compiler-ir-function (& first-func))
            (compiler_ir_types.compiler-ir-function-seq-empty))))]
    [compact-functions : compiler_ir_types.CompilerIrFunctionSeq
      (compiler_ir_types.compiler-ir-function-seq-prepend
        first-func
        (compiler_ir_types.compiler-ir-function-seq-prepend
          second-func
          (compiler_ir_types.compiler-ir-function-seq-prepend
            third-func
            (compiler_ir_types.compiler-ir-function-seq-empty))))]
    [array-reversed-functions : compiler_ir_types.CompilerIrFunctionSeq
      reversed-functions]
    (and
      (= (compiler_ir_types.compiler-ir-block-list-count compact-blocks) 3)
      (compiler-ir-smoke-block-list-label-at?
        compact-blocks
        0
        (compiler_ir_types.compiler-ir-label "first"))
      (compiler-ir-smoke-block-list-label-at?
        compact-blocks
        1
        (compiler_ir_types.compiler-ir-label "second"))
      (compiler-ir-smoke-block-list-label-at?
        compact-blocks
        2
        (compiler_ir_types.compiler-ir-label "third"))
      (= (compiler_ir_types.compiler-ir-function-seq-count compact-functions) 3)
      (compiler-ir-smoke-function-seq-name-at? compact-functions 0 "first-func")
      (compiler-ir-smoke-function-seq-name-at?
        compact-functions
        1
        "second-func")
      (compiler-ir-smoke-function-seq-name-at? compact-functions 2 "third-func")
      (compiler-ir-smoke-function-seq-name-at?
        array-reversed-functions
        0
        "third-func")
      (compiler-ir-smoke-function-seq-name-at?
        array-reversed-functions
        2
        "first-func"))))

(define (compiler-ir-smoke-map-value
  [delta : i64]
  [value : compiler_ir_types.CompilerIrValue]) : compiler_ir_types.CompilerIrValue
  (match (& value)
    [(Var id) (Var (+ id delta))]
    [_ value]))

(define (compiler-ir-smoke-spmd-map-value
  [delta : i64]
  [class : compiler_ir_types.CompilerIrSpmdValueClass]
  [value : compiler_ir_types.CompilerIrValue]) : compiler_ir_types.CompilerIrValue
  (compiler-ir-smoke-map-value
    (+
      delta
      (match class
        [(Uniform) 0]
        [(Varying) 100]
        [(Mask) 200]))
    value))

(define (compiler-ir-smoke-value-code
  [value : (& value compiler_ir_types.CompilerIrValue)]) : i64
  (match value
    [(Var id) id]
    [(I64 n) (+ 1000 n)]
    [(Bool b)
      (if b
        2001
        2000)]
    [_ (- 0 1)]))

(define (compiler-ir-smoke-many-values) : (__tl_dyn-array
    compiler_ir_types.CompilerIrValue)
  (__tl_make-array
    (compiler_ir_types.CompilerIrValue.Var 3)
    (compiler_ir_types.CompilerIrValue.I64 9)
    (compiler_ir_types.CompilerIrValue.Var 4)
    (compiler_ir_types.CompilerIrValue.Bool true)))

(define (compiler-ir-smoke-call-arg-map-ok?) : bool
  (let
    [nil-mapped : compiler_ir_types.CompilerIrCallArgs
      (compiler_ir_types.compiler-ir-call-args-map
        (compiler_ir_types.CompilerIrCallArgs.Nil)
        compiler-ir-smoke-map-value
        10)]
    [one-mapped : compiler_ir_types.CompilerIrCallArgs
      (compiler_ir_types.compiler-ir-call-args-map
        (compiler_ir_types.CompilerIrCallArgs.One (Var 1))
        compiler-ir-smoke-map-value
        10)]
    [two-mapped : compiler_ir_types.CompilerIrCallArgs
      (compiler_ir_types.compiler-ir-call-args-map
        (compiler_ir_types.compiler-ir-call-args-two (I64 7) (Var 2))
        compiler-ir-smoke-map-value
        10)]
    [many-mapped : compiler_ir_types.CompilerIrCallArgs
      (compiler_ir_types.compiler-ir-call-args-map
        (compiler_ir_types.CompilerIrCallArgs.Array
          (compiler-ir-smoke-many-values))
        compiler-ir-smoke-map-value
        10)]
    [sret-mapped : compiler_ir_types.CompilerIrCallArgs
      (compiler_ir_types.compiler-ir-call-args-map
        (compiler_ir_types.compiler-ir-call-args-sret
          (compiler-ir-smoke-many-values)
          2)
        compiler-ir-smoke-map-value
        10)]
    (and
      (match nil-mapped
        [(Nil) true]
        [_ false])
      (match one-mapped
        [(One (Var id)) (= id 11)]
        [_ false])
      (match two-mapped
        [(Two (box pair))
          (match pair.first
            [(I64 literal)
              (match pair.second
                [(Var id) (and (= literal 7) (= id 12))]
                [_ false])]
            [_ false])]
        [_ false])
      (match many-mapped
        [(Array values)
          (and
            (= (array-length values) 4)
            (= (compiler-ir-smoke-value-code (array-ref values 0)) 13)
            (= (compiler-ir-smoke-value-code (array-ref values 1)) 1009)
            (= (compiler-ir-smoke-value-code (array-ref values 2)) 14)
            (= (compiler-ir-smoke-value-code (array-ref values 3)) 2001))]
        [_ false])
      (match sret-mapped
        [(Sret (box (fields values index)))
          (and
            (= index 2)
            (= (array-length values) 4)
            (= (compiler-ir-smoke-value-code (array-ref values 0)) 13)
            (= (compiler-ir-smoke-value-code (array-ref values 1)) 1009)
            (= (compiler-ir-smoke-value-code (array-ref values 2)) 14)
            (= (compiler-ir-smoke-value-code (array-ref values 3)) 2001))]
        [_ false]))))

(define (compiler-ir-smoke-value-seq-map-ok?) : bool
  (let
    [slots : (__tl_dyn-array compiler_ir_types.CompilerIrValue)
      (__tl_make-array compiler_ir_types.CompilerIrValue 4)]
    [_slots-init : unit
      (begin
        (set! (array-ref slots 0) (compiler_ir_types.CompilerIrValue.Var 5))
        (set! (array-ref slots 1) (compiler_ir_types.CompilerIrValue.I64 11))
        (set! (array-ref slots 2) (compiler_ir_types.CompilerIrValue.Var 99))
        (set! (array-ref slots 3) (compiler_ir_types.CompilerIrValue.Var 100)))]
    [values : compiler_ir_types.CompilerIrValueSeq
      (compiler_ir_types.CompilerIrValueSeq slots 2)]
    [mapped : compiler_ir_types.CompilerIrValueSeq
      (compiler_ir_types.compiler-ir-value-seq-map
        (compiler_ir_types.clone-compiler-ir-value-seq (& values))
        compiler-ir-smoke-map-value
        10)]
    (and
      (= mapped.len 2)
      (= (array-length mapped.slots) 2)
      (= (compiler-ir-smoke-value-code (array-ref mapped.slots 0)) 15)
      (= (compiler-ir-smoke-value-code (array-ref mapped.slots 1)) 1011))))

(define (compiler-ir-smoke-spmd-map-ok?) : bool
  (let
    ;; Six physical slots and four logical arguments make an accidental
    ;; capacity walk observable through the result size.
    [slots : (__tl_dyn-array compiler_ir_types.CompilerIrSpmdCallArg)
      (__tl_make-array compiler_ir_types.CompilerIrSpmdCallArg 6)]
    [_slots-init : unit
      (begin
        (set!
          (array-ref slots 0)
          (compiler_ir_types.CompilerIrSpmdCallArg.Arg Uniform (Var 1) (I64)))
        (set!
          (array-ref slots 1)
          (compiler_ir_types.CompilerIrSpmdCallArg.Arg Varying (Var 2) (Bool)))
        (set!
          (array-ref slots 2)
          (compiler_ir_types.CompilerIrSpmdCallArg.Arg Mask (Var 3) (Char)))
        (set!
          (array-ref slots 3)
          (compiler_ir_types.CompilerIrSpmdCallArg.Arg Mask (I64 7) (String)))
        (set!
          (array-ref slots 4)
          (compiler_ir_types.CompilerIrSpmdCallArg.Arg Uniform (Var 99) (Unit)))
        (set!
          (array-ref slots 5)
          (compiler_ir_types.CompilerIrSpmdCallArg.Arg Uniform (Var 100) (Unit))))]
    [args : compiler_ir_types.CompilerIrSpmdCallArgSeq
      (compiler_ir_types.CompilerIrSpmdCallArgSeq slots 4)]
    [mapped : compiler_ir_types.CompilerIrSpmdCallArgSeq
      (compiler_ir_types.compiler-ir-spmd-call-args-map
        (compiler_ir_types.clone-compiler-ir-spmd-call-arg-seq (& args))
        compiler-ir-smoke-spmd-map-value
        10)]
    (and
      (= mapped.len 4)
      (= (array-length mapped.slots) 4)
      (match (& (array-ref mapped.slots 0))
        [(Arg (Uniform) (Var id) (I64)) (= id 11)]
        [_ false])
      (match (& (array-ref mapped.slots 1))
        [(Arg (Varying) (Var id) (Bool)) (= id 112)]
        [_ false])
      (match (& (array-ref mapped.slots 2))
        [(Arg (Mask) (Var id) (Char)) (= id 213)]
        [_ false])
      (match (& (array-ref mapped.slots 3))
        [(Arg (Mask) (I64 literal) (String)) (= literal 7)]
        [_ false]))))

(define (compiler-ir-smoke-spmd-call-args) : compiler_ir_types.CompilerIrSpmdCallArgSeq
  (let
    [builder : compiler_ir_types.CompilerIrSpmdCallArgBuilder
      (compiler_ir_types.compiler-ir-spmd-call-arg-builder-with-capacity 1)]
    (compiler_ir_types.compiler-ir-spmd-call-arg-builder-push!
      (&mut builder)
      (compiler_ir_types.CompilerIrSpmdCallArg.Arg (Uniform) (Var 21) (I64)))
    (compiler_ir_types.compiler-ir-spmd-call-arg-builder-push!
      (&mut builder)
      (compiler_ir_types.CompilerIrSpmdCallArg.Arg (Varying) (Var 22) (I64)))
    (compiler_ir_types.compiler-ir-spmd-call-arg-builder-to-seq builder)))

(define (compiler-ir-smoke-spmd-call-shape-ok?) : bool
  (let
    [args : compiler_ir_types.CompilerIrSpmdCallArgSeq
      (compiler-ir-smoke-spmd-call-args)]
    [instr : compiler_ir_types.CompilerIrInstr
      (compiler_ir_types.compiler-ir-test-spmd-private-call
        (compiler-ir-smoke-symbol-id "helper")
        (Avx2)
        8
        (& (Var 20))
        (& args)
        (& (Value 6 (Varying) (I64))))]
    [span : ast.AstSourceSpan (ast.ast-source-span 3 4 3 9)]
    [span-function : compiler_ir_types.CompilerIrSymbolId
      (compiler_ir_types.compiler-ir-symbol-typed-id 7)]
    [spans : compiler_ir_types.CompilerSourceSpans
      (compiler_ir_types.compiler-source-spans-insert-instr
        (compiler_ir_types.compiler-source-spans-empty)
        span-function
        (& instr)
        span)]
    (and
      (string.eq
        (compiler_ir_types.compiler-ir-instr-render
          (cis.InternStructuralSessionHandle 0)
          (ast.ast-node-pool-reader-type-segment-bases)
          (& instr))
        (str_cat.str-cat
          "  spmd_call helper backend avx2 lanes 8 mask %20(uniform %21 : i64, varying %22 : i64) : varying i64"
          " private spmd-private-v1 @helper avx2 lanes 8 [0 active-mask : bool,"
          " 1 source 0 uniform i64 : i64, 2 source 1 varying i64 : i64]"
          " index none result varying i64"))
      (= (compiler_ir_types.compiler-ir-instr-dst instr) 6)
      (match (& instr)
        [(SpmdCall payload-box)
          (let
            [stored-args (& (deref payload-box).args)]
            (and (= stored-args.len 2) (= (array-length stored-args.slots) 2)))]
        [_ false])
      (compiler-ir-access-is?
        (compiler_ir_types.clone-compiler-ir-instr (& instr))
        Call)
      (= (compiler_ir_types.compiler-ir-instr-call-arg-count (& instr)) 2)
      (string.eq
        (compiler_ir_types.compiler-ir-instr-render
          (cis.InternStructuralSessionHandle 0)
          (ast.ast-node-pool-reader-type-segment-bases)
          (&
            (compiler_ir_types.compiler-ir-clone-instr
              (ast.ast-node-pool-reader-context-current)
              (compiler_ir_types.clone-compiler-ir-instr (& instr)))))
        (compiler_ir_types.compiler-ir-instr-render
          (cis.InternStructuralSessionHandle 0)
          (ast.ast-node-pool-reader-type-segment-bases)
          (& instr)))
      (match (compiler_ir_types.compiler-source-spans-lookup-instr-location
        (& spans)
        span-function
        (& instr))
        [(Some (compiler_ir_types.CompilerSourceLocation _ found))
          (and
            (= (ast.ast-source-span-start-line found) 3)
            (= (ast.ast-source-span-end-col found) 9))]
        [(No) false]))))

(define (compiler-ir-smoke-spmd-catalog-origin-ok?) : bool
  (let
    [args : compiler_ir_types.CompilerIrSpmdCallArgSeq
      (compiler-ir-smoke-spmd-call-args)]
    [callee : i64 (compiler-ir-smoke-symbol-id "helper")]
    [selected : compiler_ir_types.CompilerIrImportedSpmdCall
      (compiler_ir_types.CompilerIrImportedSpmdCall
        "fixture"
        "1.0.0"
        "fixture/helper"
        "(-> i64 i64 i64)"
        "spmd-call-v2"
        "avx512"
        8
        "uv"
        "v"
        -1
        "_tl_helper")]
    [call : compiler_ir_types.CompilerIrInstr
      (compiler_ir_types.ir-instr-spmd-call-with-origin
        callee
        Avx512
        8
        (Var 20)
        args
        (Value 6 Varying (I64))
        (Imported (box selected)))]
    [cloned : compiler_ir_types.CompilerIrInstr
      (compiler_ir_types.compiler-ir-clone-instr
        (ast.ast-node-pool-reader-context-current)
        (compiler_ir_types.clone-compiler-ir-instr (& call)))]
    (and
      (match (& call)
        [(SpmdCall payload-box)
          (string.eq
            (compiler_ir_types.compiler-ir-spmd-call-descriptor-error
              (& (deref payload-box)))
            "")]
        [_ false])
      (match cloned
        [(SpmdCall payload-box)
          (match (& (deref payload-box).origin)
            [(Imported origin-box)
              (let
                [origin origin-box]
                (and
                  (string.eq origin.package-owner "fixture")
                  (string.eq origin.package-version "1.0.0")
                  (string.eq origin.link-symbol "_tl_helper")))]
            [(Private _) false])]
        [_ false])
      (>
        (string.string-length
          (compiler_ir_types.compiler-ir-spmd-call-descriptor-error
            (&
              (compiler_ir_types.CompilerIrInstrSpmdCallPayload
                callee
                Scalar
                8
                (Var 20)
                (compiler-ir-smoke-spmd-call-args)
                (Value 6 Varying (I64))
                (Imported
                  (box
                    (compiler_ir_types.CompilerIrImportedSpmdCall
                      "fixture"
                      "1.0.0"
                      "fixture/helper"
                      "(-> i64 i64 i64)"
                      "spmd-call-v2"
                      "avx512"
                      8
                      "uv"
                      "v"
                      -1
                      "_tl_helper")))))))
        0))))

(define (compiler-ir-smoke-spmd-catalog-invalid?
  [signature : String]
  [abi : String]
  [args-code : String]
  [result-code : String]
  [index-param : i64]
  [link-symbol : String]) : bool
  (>
    (string.string-length
      (compiler_ir_types.compiler-ir-spmd-call-descriptor-error
        (&
          (compiler_ir_types.CompilerIrInstrSpmdCallPayload
            (compiler-ir-smoke-symbol-id "helper")
            Avx512
            8
            (Var 20)
            (compiler-ir-smoke-spmd-call-args)
            (Value 6 Varying (I64))
            (Imported
              (box
                (compiler_ir_types.CompilerIrImportedSpmdCall
                  "fixture"
                  "1.0.0"
                  "fixture/helper"
                  signature
                  abi
                  "avx512"
                  8
                  args-code
                  result-code
                  index-param
                  link-symbol)))))))
    0))

(define (compiler-ir-smoke-spmd-catalog-varying-index-ok?) : bool
  (let
    [payload : compiler_ir_types.CompilerIrInstrSpmdCallPayload
      (compiler_ir_types.CompilerIrInstrSpmdCallPayload
        (compiler-ir-smoke-symbol-id "helper")
        Avx512
        8
        (Var 20)
        (compiler-ir-smoke-spmd-call-args)
        (Value 6 Varying (I64))
        (Imported
          (box
            (compiler_ir_types.CompilerIrImportedSpmdCall
              "fixture"
              "1.0.0"
              "fixture/helper"
              "(-> i64 i64 i64)"
              "spmd-call-v2"
              "avx512"
              8
              "uv"
              "v"
              1
              "_tl_helper"))))]
    (string.eq
      (compiler_ir_types.compiler-ir-spmd-call-descriptor-error (& payload))
      "")))

(define (compiler-ir-smoke-spmd-catalog-mismatches-ok?) : bool
  (and
    (compiler-ir-smoke-spmd-catalog-varying-index-ok?)
    (compiler-ir-smoke-spmd-catalog-invalid?
      "(-> i64 i64 i64)"
      "spmd-call-v2"
      "uv"
      "v"
      0
      "_tl_helper")
    (compiler-ir-smoke-spmd-catalog-invalid?
      "(-> i64 i64 u64)"
      "spmd-call-v2"
      "uv"
      "v"
      -1
      "_tl_helper")
    (compiler-ir-smoke-spmd-catalog-invalid?
      "(-> i64 i64 i64)"
      "spmd-call-v1"
      "uv"
      "v"
      -1
      "_tl_helper")
    (compiler-ir-smoke-spmd-catalog-invalid?
      "(-> i64 i64 i64)"
      "spmd-call-v2"
      "uu"
      "v"
      -1
      "_tl_helper")
    (compiler-ir-smoke-spmd-catalog-invalid?
      "(-> i64 i64 i64)"
      "spmd-call-v2"
      "uv"
      "u"
      -1
      "_tl_helper")
    (compiler-ir-smoke-spmd-catalog-invalid?
      "(-> i64 i64 i64)"
      "spmd-call-v2"
      "uv"
      "v"
      2
      "_tl_helper")
    (compiler-ir-smoke-spmd-catalog-invalid?
      "(-> i64 i64 i64)"
      "spmd-call-v2"
      "uv"
      "v"
      0
      "_tl_helper")
    (compiler-ir-smoke-spmd-catalog-invalid?
      "(-> i64 i64 i64)"
      "spmd-call-v2"
      "uv"
      "v"
      -1
      "_tl_other")
    (not
      (compiler-ir-smoke-spmd-catalog-invalid?
        "(-> i64 i64 i64)"
        "spmd-call-v2"
        "uv"
        "v"
        1
        "_tl_helper"))))

(define (compiler-ir-smoke-store-owned-ok?) : bool
  (let
    [store : compiler_ir_types.CompilerIrInstr
      (StoreOwned (Var 4) (Var 3) (String))]
    [session : cis.InternStructuralSessionHandle
      (cis.InternStructuralSessionHandle 0)]
    [bases : i64 (ast.ast-node-pool-reader-type-segment-bases)]
    (and
      (string.eq
        (compiler_ir_types.compiler-ir-instr-render session bases (& store))
        "  store_owned %3 -> %4 : String")
      (compiler-ir-access-is?
        (compiler_ir_types.clone-compiler-ir-instr (& store))
        (Write (Pointer)))
      (string.eq
        (compiler_ir_types.compiler-ir-instr-render
          session
          bases
          (&
            (compiler_ir_types.compiler-ir-clone-instr
              (ast.ast-node-pool-reader-context-current)
              store)))
        "  store_owned %3 -> %4 : String"))))

(define (compiler-ir-smoke-access-helpers-ok?) : bool
  (let
    [call-indirect : compiler_ir_types.CompilerIrInstr
      (compiler_ir_types.ir-instr-call-indirect 9 (Var 1) Nil (I64) (Unit))]
    [instrs : compiler_ir_types.CompilerIrInstrSeq
      (compiler-ir-types-smoke-instr-seq-prepend
        (Mov 7 (I64 10) (I64))
        (compiler-ir-types-smoke-instr-seq-prepend
          (BoundsCheck
            (Var 7)
            (I64 10)
            (compiler_ir_types.compiler-ir-label "ok"))
          (compiler-ir-types-smoke-instr-seq-prepend
            (compiler_ir_types.ir-binop 8 (Add) (Var 7) (I64 1) (I64))
            (compiler-ir-types-smoke-instr-seq-prepend
              (Return (Some (Var 8)))
              (compiler_ir_types.compiler-ir-instr-seq-empty)))))]
    [seq : compiler_ir_types.CompilerIrInstrSeq instrs]
    (and
      (=
        (compiler_ir_types.compiler-ir-instr-loop-dst-or
          (& call-indirect)
          (- 0 1))
        (- 0 1))
      (=
        (compiler_ir_types.compiler-ir-instr-array-loop-dst-or
          (& seq.slots)
          0
          (- 0 1))
        7)
      (=
        (compiler_ir_types.compiler-ir-instr-array-loop-dst-or
          (& seq.slots)
          1
          (- 0 1))
        (- 0 1))
      (=
        (compiler_ir_types.compiler-ir-instr-seq-loop-dst-or
          (compiler_ir_types.clone-compiler-ir-instr-seq (& seq))
          0
          (- 0 1))
        7)
      (=
        (compiler_ir_types.compiler-ir-instr-seq-loop-dst-or
          (compiler_ir_types.clone-compiler-ir-instr-seq (& seq))
          1
          (- 0 1))
        (- 0 1))
      (not (compiler_ir_types.compiler-ir-instr-seq-phi? seq 0))
      (not (compiler-ir-instr-seq-return? seq 0))
      (not (compiler_ir_types.compiler-ir-instr-seq-bounds-check? seq 0))
      (compiler_ir_types.compiler-ir-instr-seq-bounds-check? seq 1)
      (compiler-ir-instr-seq-return? seq 3)
      (match (compiler_ir_types.compiler-ir-instr-seq-borrow seq 2)
        [(BinOp dst _ (Var lhs) _ _) (and (= dst 8) (= lhs 7))]
        [_ false]))))

(define (compiler-ir-smoke-slice-type-render-clone-ok?) : bool
  (let
    [pools : ast.AstNodePoolContext
      (ast.ast-node-pool-context-new-with-capacities 8 8)]
    [lifetime : i64 (ci.intern "ir-slice")]
    [slice : ast.AstType (ast.ast-ty-slice-with-pools pools (& (I64)))]
    [borrowed : ast.AstType
      (ast.ast-ty-ref-with-pools pools lifetime (& slice))]
    [bases : i64 (ast.ast-node-pool-context-type-segment-bases (& pools))]
    [clone : ast.AstType
      (compiler_ir_types.compiler-ir-clone-type-ref pools (& borrowed))]
    [render-original : String
      (compiler_ir_types.compiler-ir-type-render
        (cis.InternStructuralSessionHandle 0)
        bases
        (& borrowed))]
    [render-original-again : String
      (compiler_ir_types.compiler-ir-type-render
        (cis.InternStructuralSessionHandle 0)
        bases
        (& borrowed))]
    [name-original : String
      (compiler_ir_types.compiler-ir-type-name bases (& borrowed))]
    [name-original-again : String
      (compiler_ir_types.compiler-ir-type-name bases (& borrowed))]
    [render-clone : String
      (compiler_ir_types.compiler-ir-type-render
        (cis.InternStructuralSessionHandle 0)
        bases
        (& clone))]
    [name-clone : String
      (compiler_ir_types.compiler-ir-type-name bases (& clone))]
    (and
      (string.eq render-original "(& ir-slice (Slice i64))")
      (string.eq render-original-again render-original)
      (string.eq name-original "(& ir-slice (Slice i64))")
      (string.eq name-original-again name-original)
      (string.eq render-clone render-original)
      (string.eq name-clone name-original)
      (match clone
        [(Ref cloned-lifetime cloned-inner)
          (and
            (= cloned-lifetime lifetime)
            (match (ast.ast-node-pool-context-type-get (& pools) cloned-inner)
              [(Slice cloned-elem)
                (match (ast.ast-node-pool-context-type-get
                  (& pools)
                  cloned-elem)
                  [(I64) true]
                  [_ false])]
              [_ false]))]
        [_ false]))))

(define (compiler-ir-smoke-type-variable-render-ok?
  [pools : ast.AstNodePoolContext]
  [session : cis.InternStructuralSessionHandle]
  [name : i64]
  [expected : String]) : bool
  (let
    [plain : ast.AstType (Var name)]
    [life : i64 (ci.intern "type-variable-life")]
    [args : ast.AstType
      (VarArgs
        name
        (let
          [lives : ast.AstLifetimeList
            (ast.ast-lifetime-cons life (& (ast.ast-lifetime-list-new)))]
          (ast.ast-id-list-intern-with-pools
            (& pools)
            (& lives.slots)
            lives.len)))]
    [nested : ast.AstType
      (ast.ast-ty-slice-with-pools
        pools
        (& (ast.ast-ty-ptr-with-pools pools (& plain))))]
    [bases : i64 (ast.ast-node-pool-context-type-segment-bases pools)]
    (and
      (string.eq
        (compiler_ir_types.compiler-ir-type-render session bases (& plain))
        expected)
      (string.eq
        (compiler_ir_types.compiler-ir-type-render session bases (& args))
        (str_cat.str-cat "(" (string.copy (& expected)) " type-variable-life)"))
      (string.eq
        (compiler_ir_types.compiler-ir-type-render session bases (& nested))
        (str_cat.str-cat "(Slice (Ptr " (string.copy (& expected)) "))")))))

(define (compiler-ir-smoke-structural-lifetime-render-ok?) : bool
  (let
    [pools : ast.AstNodePoolContext
      (ast.ast-node-pool-context-new-with-capacities 8 8)]
    [source : i64 (ci.intern "macro-local-life")]
    [module-id : i64 (ci.intern "macro-local-module")]
    [macro-name-id : i64 (ci.intern "macro-local-definition")]
    [active-intern : ci.InternCompatState
      (ci.intern-compat-state-capture-active)]
    [session : cis.InternStructuralSessionHandle
      (cis.intern-structural-session-handle-from-source-names
        (ci.intern-source-name-session-handle-from-state (& active-intern)))]
    [definition : cis.InternMacroDefinitionIdentity
      (cis.intern-structural-session-macro-definition-identity
        session
        module-id
        macro-name-id)]
    [lifetime : i64
      (cis.intern-macro-local-identity-raw
        (cis.intern-structural-session-macro-local-identity
          session
          definition
          7
          source))]
    [invalid-global : i64
      (cis.intern-macro-global-identity-raw
        (cis.intern-structural-session-macro-global-identity
          session
          Context
          module-id
          (ci.intern-capacity)))]
    [invalid-local : i64
      (cis.intern-macro-local-identity-raw
        (cis.intern-structural-session-macro-local-identity
          session
          definition
          9
          (ci.intern-capacity)))]
    [borrowed : ast.AstType
      (ast.ast-ty-ref-with-pools pools lifetime (& (I64)))]
    [arithmetic-borrowed : ast.AstType
      (ast.ast-ty-ref-with-pools
        pools
        (cis.intern-fresh-local-identity-raw
          (cis.intern-structural-session-fresh-local-identity session 8 source))
        (& (I64)))]
    [other-intern : ci.InternCompatState (ci.intern-compat-state-new)]
    [other-session : cis.InternStructuralSessionHandle
      (cis.intern-structural-session-handle-from-source-names
        (ci.intern-source-name-session-handle-from-state (& other-intern)))]
    [invalid : ast.AstType
      (ast.ast-ty-ref-with-pools pools (ci.intern-capacity) (& (I64)))]
    [bases : i64 (ast.ast-node-pool-context-type-segment-bases (& pools))]
    (and
      (compiler-ir-smoke-type-variable-render-ok?
        pools
        session
        invalid-global
        (str_cat.str-cat "<id:" (string.int->string invalid-global) ">"))
      (compiler-ir-smoke-type-variable-render-ok?
        pools
        session
        invalid-local
        (str_cat.str-cat "<id:" (string.int->string invalid-local) ">"))
      (compiler-ir-smoke-type-variable-render-ok?
        pools
        session
        source
        "macro-local-life")
      (compiler-ir-smoke-type-variable-render-ok?
        pools
        session
        lifetime
        "macro-local-life")
      (compiler-ir-smoke-type-variable-render-ok?
        pools
        session
        (cis.intern-fresh-local-identity-raw
          (cis.intern-structural-session-fresh-local-identity session 8 source))
        "macro-local-life")
      (compiler-ir-smoke-type-variable-render-ok?
        pools
        other-session
        lifetime
        (str_cat.str-cat "<id:" (string.int->string lifetime) ">"))
      (compiler-ir-smoke-type-variable-render-ok?
        pools
        session
        (ci.intern-capacity)
        (str_cat.str-cat "<id:" (string.int->string (ci.intern-capacity)) ">"))
      (compiler-ir-smoke-type-variable-render-ok? pools session -1 "<id:-1>")
      (string.eq
        (compiler_ir_types.compiler-ir-type-name bases (& (Var source)))
        "'macro-local-life'")
      (string.eq
        (compiler_ir_types.compiler-ir-type-name bases (& (Var lifetime)))
        (str_cat.str-cat "'<id:" (string.int->string lifetime) ">'"))
      (string.eq
        (compiler_ir_types.compiler-ir-type-name bases (& (Var -1)))
        "'<id:-1>'")
      (string.eq
        (compiler_ir_types.compiler-ir-type-name
          bases
          (& (ast.ast-ty-var-args lifetime (ast.ast-lifetime-list-new))))
        (str_cat.str-cat "(<id:" (string.int->string lifetime) "> )"))
      (string.eq
        (compiler_ir_types.compiler-ir-type-render session bases (& borrowed))
        "(& macro-local-life i64)")
      (string.eq
        (compiler_ir_types.compiler-ir-type-name bases (& arithmetic-borrowed))
        "(& macro-local-life i64)")
      ;; Equal-looking record indexes from another owner never decode this
      ;; compile's table-backed lifetime.
      (string.eq
        (compiler_ir_types.compiler-ir-type-render
          other-session
          bases
          (& borrowed))
        (str_cat.str-cat "(& <id:" (string.int->string lifetime) "> i64)"))
      (string.eq
        (compiler_ir_types.compiler-ir-type-render session bases (& invalid))
        (str_cat.str-cat
          "(& <id:"
          (string.int->string (ci.intern-capacity))
          "> i64)")))))

(define (compiler-ir-smoke-structural-type-variable-render-ok?) : bool
  (let
    [saved : ci.InternCompatState (ci.intern-compat-state-capture-active)]
    [owner : ci.InternCompatState (ci.intern-compat-state-new)]
    [source : i64 (ci.intern-compat-state-intern (&mut owner) "TypeParameter")]
    [scope : i64 (ci.intern-compat-state-intern (&mut owner) "scope")]
    [session : cis.InternStructuralSessionHandle
      (cis.intern-structural-session-handle-from-source-names
        (ci.intern-source-name-session-handle-from-state (& owner)))]
    [name : i64
      (cis.intern-fresh-local-identity-raw
        (cis.intern-structural-session-fresh-local-identity session 7 source))]
    [lifetime : i64
      (cis.intern-template-source-identity-raw
        (cis.intern-structural-session-template-source-identity session scope))]
    [lifetimes : ast.AstLifetimeList (ast.ast-lifetime-list-new)]
    [_scope : unit (ast.ast-lifetime-list-push (&mut lifetimes) lifetime)]
    [decoy : ci.InternCompatState (ci.intern-compat-state-new)]
    [decoy-source : i64
      (ci.intern-compat-state-intern (&mut decoy) "WrongParameter")]
    [decoy-session : cis.InternStructuralSessionHandle
      (cis.intern-structural-session-handle-from-source-names
        (ci.intern-source-name-session-handle-from-state (& decoy)))]
    [fallback : String (str_cat.str-cat "<id:" (string.int->string name) ">")]
    [unknown : i64 (ci.intern-cfg-key-domain-base)]
    [unknown-text : String
      (str_cat.str-cat "<id:" (string.int->string unknown) ">")]
    [_install-owner : unit (ci.intern-compat-state-install! (& owner))]
    [legacy-ok : bool
      (and
        (= source decoy-source)
        (string.eq
          (compiler_ir_types.compiler-ir-type-name
            0
            (& (ast.AstType.Var source)))
          "'TypeParameter'")
        (string.eq
          (compiler_ir_types.compiler-ir-type-name 0 (& (ast.AstType.Var name)))
          "'TypeParameter'")
        (string.eq
          (compiler_ir_types.compiler-ir-type-name
            (ast.ast-node-pool-reader-type-segment-bases)
            (&
              (ast.ast-ty-var-args
                name
                (ast.ast-lifetime-list-copy (& lifetimes)))))
          "(TypeParameter scope)"))]
    [_install-decoy : unit (ci.intern-compat-state-install! (& decoy))]
    [explicit-ok : bool
      (and
        (string.eq
          (compiler_ir_types.compiler-ir-type-render
            session
            0
            (& (ast.AstType.Var source)))
          "TypeParameter")
        (string.eq
          (compiler_ir_types.compiler-ir-type-render
            session
            0
            (& (ast.AstType.Var name)))
          "TypeParameter")
        (string.eq
          (compiler_ir_types.compiler-ir-type-render
            session
            (ast.ast-node-pool-reader-type-segment-bases)
            (&
              (ast.ast-ty-var-args
                name
                (ast.ast-lifetime-list-copy (& lifetimes)))))
          "(TypeParameter scope)")
        (string.eq
          (compiler_ir_types.compiler-ir-type-render
            decoy-session
            0
            (& (ast.AstType.Var name)))
          fallback)
        (string.eq
          (compiler_ir_types.compiler-ir-type-name 0 (& (ast.AstType.Var name)))
          (str_cat.str-cat "'" (string.copy fallback) "'"))
        (string.eq
          (compiler_ir_types.compiler-ir-type-render
            session
            0
            (& (ast.AstType.Var unknown)))
          unknown-text)
        (string.eq
          (compiler_ir_types.compiler-ir-type-name
            0
            (& (ast.AstType.Var unknown)))
          (str_cat.str-cat "'" (string.copy unknown-text) "'"))
        (string.eq
          (compiler_ir_types.compiler-ir-type-render
            session
            (ast.ast-node-pool-reader-type-segment-bases)
            (& (ast.ast-ty-var-args unknown lifetimes)))
          (str_cat.str-cat "(" (string.copy unknown-text) " scope)"))
        (string.eq
          (compiler_ir_types.compiler-ir-type-name
            0
            (& (ast.ast-ty-var-args unknown (ast.ast-lifetime-list-new))))
          (str_cat.str-cat "(" unknown-text " )")))]
    [_retire-owner : unit (ci.intern-compat-state-reset! (&mut owner))]
    [stale-ok : bool
      (and
        (string.eq
          (compiler_ir_types.compiler-ir-type-render
            session
            0
            (& (ast.AstType.Var name)))
          fallback)
        (string.eq
          (compiler_ir_types.compiler-ir-type-render
            session
            0
            (& (ast.ast-ty-var-args name (ast.ast-lifetime-list-new))))
          (str_cat.str-cat "(" fallback " )")))]
    (ci.intern-compat-state-install! (& saved))
    (and legacy-ok explicit-ok stale-ok)))

;; The derived-symbol table exists because the fixed intern pool cannot hold
;; the generated ids of a whole-program self-compile (refs #6293), so what has
;; to hold is: one id per spelling and that spelling back unchanged, growth past
;; the initial slab without losing earlier entries, a capacity-independent
;; one-word domain that cannot collide with any u32 source handle or neighboring
;; compiler identity, and no cost at all to the intern lanes -- the budget the
;; table exists to buy back.
(define (compiler-ir-smoke-derived-symbol-table-ok?) : bool
  (let
    [pool-id : i64 (ci.intern "ir-smoke-pool-name")]
    [canonical-id : i64
      (ci.intern-generated-canonical-name "ir-smoke/canonical")]
    [pool-before : i64 (ci.intern-pool-len)]
    [generated-before : i64 (ci.intern-generated-count)]
    [capacity : i64 (ci.intern-capacity)]
    [domain-width : i64 (ci.intern-compiler-identity-domain-width)]
    [compact-limit : i64 (ci.intern-compact-id-domain-limit)]
    [cfg-base : i64 (ci.intern-cfg-key-domain-base)]
    [base : i64 (compiler_ir_types.compiler-ir-symbol-base)]
    [domain-limit : i64 (ci.intern-ir-symbol-domain-limit)]
    [structural-base : i64 (ci.intern-structural-key-base)]
    [old-collision-base : i64 (* 4 capacity)]
    [current-cfg-key : i64 (+ capacity (- capacity 1))]
    [count-before : i64 (compiler_ir_types.compiler-ir-symbol-count-value)]
    [canonical-symbol : i64
      (compiler_ir_types.compiler-ir-symbol "ir-smoke/canonical")]
    [first : i64 (compiler_ir_types.compiler-ir-symbol "ir-smoke/one")]
    [second : i64 (compiler_ir_types.compiler-ir-symbol "ir-smoke/two")]
    [first-again : i64 (compiler_ir_types.compiler-ir-symbol "ir-smoke/one")]
    [last-grown : i64 0]
    [ok : bool true]
    ;; An existing canonical generated name remains a pooled identity and
    ;; does not consume an IR-owned slot.
    (unless (= canonical-symbol canonical-id) (set! ok false))
    ;; Equal spellings are one id; distinct spellings are distinct ids.
    (unless (= first first-again) (set! ok false))
    (unless (not (= first second)) (set! ok false))
    (unless
      (= (compiler_ir_types.compiler-ir-symbol-count-value) (+ count-before 2))
      (set! ok false))
    ;; Round trip, through the raw render and through the typed handle.
    (unless
      (string.eq
        (compiler_ir_types.compiler-ir-symbol-text first)
        "ir-smoke/one")
      (set! ok false))
    (unless
      (string.eq
        (compiler_ir_types.compiler-ir-symbol-text second)
        "ir-smoke/two")
      (set! ok false))
    (unless
      (string.eq
        (compiler_ir_types.compiler-ir-symbol-id-text
          (compiler_ir_types.compiler-ir-symbol-typed-id second))
        "ir-smoke/two")
      (set! ok false))
    ;; The full namespace is capacity-independent: compact u32 ids, cfg,
    ;; IR-owned and session structural identities occupy disjoint domains.
    (unless (= compact-limit 4294967296) (set! ok false))
    (unless (= cfg-base domain-width) (set! ok false))
    (unless (= base (* 2 domain-width)) (set! ok false))
    (unless (= domain-limit (* 3 domain-width)) (set! ok false))
    (unless (= structural-base 4611686018427387904) (set! ok false))
    (unless (= compact-limit cfg-base) (set! ok false))
    (unless (< cfg-base base) (set! ok false))
    (unless (< domain-limit structural-base) (set! ok false))
    ;; Allocated IR ids remain dense inside their fixed tagged domain.
    (unless (= first (+ base count-before)) (set! ok false))
    (unless (= second (+ first 1)) (set! ok false))
    (unless (< second domain-limit) (set! ok false))
    (unless (= (compiler-ir-symbol-slot first) (- first base)) (set! ok false))
    (unless (compiler_ir_types.compiler-ir-symbol-owned? first) (set! ok false))
    (unless
      (compiler_ir_types.compiler-ir-symbol-domain? first)
      (set! ok false))
    (unless (not (ci.intern-renderable-id? first)) (set! ok false))
    ;; More than today's `intern-capacity` source handles -- including the old
    ;; 4*capacity collision point -- all fail ownership and slot decoding.
    ;; This deliberately uses raw u32-domain handles because today's fixed
    ;; pool cannot allocate the future values the namespace must reserve.
    (for [logical-source-handle (iterator.range 0 (+ capacity 1))]
      (if (compiler_ir_types.compiler-ir-symbol-owned? logical-source-handle)
        (set! ok false)
        unit)
      (unless
        (= (compiler-ir-symbol-slot logical-source-handle) -1)
        (set! ok false)))
    (unless (< old-collision-base compact-limit) (set! ok false))
    (unless
      (not (compiler_ir_types.compiler-ir-symbol-owned? old-collision-base))
      (set! ok false))
    (unless (= (compiler-ir-symbol-slot old-collision-base) -1) (set! ok false))
    (unless
      (string.eq
        (compiler_ir_types.compiler-ir-symbol-text old-collision-base)
        "")
      (set! ok false))
    ;; Tagged IR payloads around that old boundary stay in the IR domain but
    ;; are not table-owned until actually minted, so they cannot alias or
    ;; index either the source pool or the side table.
    (for [index
      (iterator.range (- old-collision-base 1) (+ (+ old-collision-base 1) 1))]
      (let
        [unallocated : i64
          (compiler_ir_types.compiler-ir-symbol-domain-id-for-index index)]
        (unless
          (compiler_ir_types.compiler-ir-symbol-domain? unallocated)
          (set! ok false))
        (if (compiler_ir_types.compiler-ir-symbol-owned? unallocated)
          (set! ok false)
          unit)
        (unless (= (compiler-ir-symbol-slot unallocated) -1) (set! ok false))
        (unless
          (string.eq (compiler_ir_types.compiler-ir-symbol-text unallocated) "")
          (set! ok false))))
    ;; Adjacent identity domains, the compact-u32 limit, and sentinels also
    ;; fail closed rather than indexing or reaching intern-str.
    (unless
      (= (compiler-ir-symbol-slot (- compact-limit 1)) -1)
      (set! ok false))
    (unless (= (compiler-ir-symbol-slot cfg-base) -1) (set! ok false))
    (unless (= (compiler-ir-symbol-slot current-cfg-key) -1) (set! ok false))
    (unless (= (compiler-ir-symbol-slot structural-base) -1) (set! ok false))
    ;; Unminted ids in the IR domain, other tags, and the negative sentinel
    ;; render empty rather than aborting: diagnostics reach this path with
    ;; whatever the IR is holding.
    (unless
      (string.eq
        (compiler_ir_types.compiler-ir-symbol-text
          (+ base (compiler_ir_types.compiler-ir-symbol-count-value)))
        "")
      (set! ok false))
    (unless
      (string.eq (compiler_ir_types.compiler-ir-symbol-text cfg-base) "")
      (set! ok false))
    (unless
      (string.eq (compiler_ir_types.compiler-ir-symbol-text structural-base) "")
      (set! ok false))
    (unless
      (string.eq (compiler_ir_types.compiler-ir-symbol-text (- 0 1)) "")
      (set! ok false))
    ;; Pool ids still render from the pool through the same entry point.
    (unless
      (string.eq
        (compiler_ir_types.compiler-ir-symbol-text pool-id)
        "ir-smoke-pool-name")
      (set! ok false))
    ;; Growth: mint past the initial 1024-slot slab, then re-read the first
    ;; spelling, which the doubling copy has to have carried over.
    (for [index (iterator.range 0 2048)]
      (set!
        last-grown
        (compiler_ir_types.compiler-ir-symbol
          (str_cat.str-cat "ir-smoke/grow-" (string.int->string index)))))
    (unless
      (=
        (compiler_ir_types.compiler-ir-symbol-count-value)
        (+ count-before 2050))
      (set! ok false))
    (unless (= last-grown (+ base (+ count-before 2049))) (set! ok false))
    (unless
      (string.eq
        (compiler_ir_types.compiler-ir-symbol-text first)
        "ir-smoke/one")
      (set! ok false))
    (unless
      (= (compiler_ir_types.compiler-ir-symbol "ir-smoke/one") first)
      (set! ok false))
    (unless
      (string.eq
        (compiler_ir_types.compiler-ir-symbol-text last-grown)
        "ir-smoke/grow-2047")
      (set! ok false))
    ;; The whole batch cost the intern pool nothing in either lane.
    (unless (= (ci.intern-generated-count) generated-before) (set! ok false))
    (unless (= (ci.intern-pool-len) pool-before) (set! ok false))
    ;; The table is its own spelling authority: resetting and reseeding the
    ;; front-end pool cannot change an answer it has already returned.
    (ci.intern-reset!)
    (cbi.compiler-builtin-reset!)
    (ci.intern-source-slice "ir-smoke-reset-prefix" 0 21)
    (cbi.compiler-builtin-initialize-for-parse!)
    (unless
      (= (compiler_ir_types.compiler-ir-symbol "ir-smoke/one") first)
      (set! ok false))
    (unless
      (string.eq
        (compiler_ir_types.compiler-ir-symbol-text first)
        "ir-smoke/one")
      (set! ok false))
    ok))

;; Arenas destroyed from here on are poisoned, so a read of a retired label
;; generation traps instead of passing silently.
(unsafe
  (extern (tl_arena_poison_enable) : unit (:safe)))

(define (compiler-ir-smoke-label-spelling [index : i64]) : String
  (str_cat.str-cat "ir-smoke-label-" (string.int->string index)))

;; The label table across at least three generation boundaries (#8409): ids stay
;; dense and in creation order, every spelling and every text view taken before
;; a growth survive the retired generations, re-interning returns the same id,
;; and `compiler-ir-label-existing` answers without creating an id.
(define (compiler-ir-smoke-label-table-growth-ok?) : bool
  (let
    [first : i64
      (compiler_ir_types.compiler-ir-label
        (& (compiler-ir-smoke-label-spelling 0)))]
    [first-text : String (compiler_ir_types.compiler-ir-label-text first)]
    [base : i64 (- (compiler_ir_types.compiler-ir-label-count-value) 1)]
    [total : i64 5000]
    [ok : bool true]
    [past-end : String ""]
    (tl_arena_poison_enable)
    (for [index (iterator.range 1 total)]
      (unless
        (=
          (compiler_ir_types.compiler-ir-label
            (& (compiler-ir-smoke-label-spelling index)))
          (+ base index))
        (set! ok false)))
    (unless (string.eq (& first-text) "ir-smoke-label-0") (set! ok false))
    (for [index (iterator.range 0 total)]
      (let
        [spelling : String (compiler-ir-smoke-label-spelling index)]
        [text : String
          (compiler_ir_types.compiler-ir-label-text (+ base index))]
        (unless (string.eq (& text) (& spelling)) (set! ok false))
        (unless
          (=
            (compiler_ir_types.compiler-ir-label-existing (& spelling))
            (+ base index))
          (set! ok false))))
    (and
      ok
      (= (compiler_ir_types.compiler-ir-label-count-value) (+ base total))
      ;; Re-interning an existing spelling returns its id and adds nothing.
      (=
        (compiler_ir_types.compiler-ir-label
          (& (compiler-ir-smoke-label-spelling 4321)))
        (+ base 4321))
      (=
        (compiler_ir_types.compiler-ir-label-existing
          "ir-smoke-label-never-created")
        -1)
      (= (compiler_ir_types.compiler-ir-label-count-value) (+ base total))
      (begin
        (set!
          past-end
          (compiler_ir_types.compiler-ir-label-text (+ base total)))
        (string.eq (& past-end) "")))))

;; Build a spans table entirely inside a throwaway arena, escape it into the
;; enclosing arena, then destroy the throwaway arena and read the escape. Every
;; lookup below dereferences the escaped slot arrays, so a shallow escape that
;; kept pointing at the destroyed arena's storage faults or reads garbage here.
;; This is the ownership boundary `optimize-program-with-spans-...` relies on
;; when it runs the inliner in its own arena.
(define (compiler-ir-smoke-spmd-spans
  [spans : compiler_ir_types.CompilerSourceSpans]
  [function : compiler_ir_types.CompilerIrSymbolId]) : compiler_ir_types.CompilerSourceSpans
  (let
    [facts : compiler_ir_types.CompilerSpmdDecisions
      (compiler_ir_types.compiler-spmd-decisions-empty)]
    (compiler_ir_types.compiler-spmd-decision-list-append!
      (&mut facts.decisions)
      (compiler_ir_types.CompilerSpmdDecision
        (compiler_ir_types.CompilerSpmdSiteId function 2)
        -1
        (Foreach)
        (Avx2)
        4
        (NativeGangs)
        (DirectMap)
        (compiler_ir_types.CompilerSourceLocation
          3
          (ast.ast-source-span 8 1 8 9))
        (compiler_ir_types.CompilerSourceLocation
          4
          (ast.ast-source-span 9 2 9 8))
        0
        1))
    (compiler_ir_types.compiler-spmd-macro-frame-list-append!
      (&mut facts.frames)
      (compiler_ir_types.CompilerSpmdMacroFrame 19))
    (compiler_ir_types.compiler-source-spans-set-spmd spans facts)))

(define (compiler-ir-smoke-spmd-spans-ok?
  [spans : (& spans compiler_ir_types.CompilerSourceSpans)]) : bool
  (let
    [facts : (& spans compiler_ir_types.CompilerSpmdDecisions)
      (compiler_ir_types.compiler-source-spans-spmd spans)]
    (and
      (= facts.decisions.len 1)
      (= facts.frames.len 1)
      (let
        [item : compiler_ir_types.CompilerSpmdDecision
          (compiler_ir_types.clone-compiler-spmd-decision
            (& (array-ref facts.decisions.slots 0)))]
        [frame : compiler_ir_types.CompilerSpmdMacroFrame
          (compiler_ir_types.clone-compiler-spmd-macro-frame
            (& (array-ref facts.frames.slots 0)))]
        (and
          (= item.site.ordinal 2)
          (= item.parent-ordinal -1)
          (= item.lanes 4)
          (= item.primary.path-id 3)
          (= item.actionable.path-id 4)
          (= (ast.ast-source-span-start-line item.primary.span) 8)
          (= (ast.ast-source-span-start-line item.actionable.span) 9)
          (= item.frame-start 0)
          (= item.frame-count 1)
          (= frame.name-id 19))))))

(define (compiler-ir-smoke-source-spans-escape-ok?) : bool
  (let
    [enclosing : i64 (arena.tl_arena_current)]
    [scratch : i64 (arena.tl_arena_make)]
    [first : compiler_ir_types.CompilerIrSymbolId
      (compiler_ir_types.compiler-ir-symbol-typed-id
        (compiler-ir-smoke-symbol-id "spans-escape-first"))]
    [second : compiler_ir_types.CompilerIrSymbolId
      (compiler_ir_types.compiler-ir-symbol-typed-id
        (compiler-ir-smoke-symbol-id "spans-escape-second"))]
    [instr-key : compiler_ir_types.CompilerSourceSpansInstrKey (Value first 12)]
    [store-key : compiler_ir_types.CompilerSourceSpansInstrKey
      (Store second 14)]
    [_enter : unit
      (unsafe
        (arena.tl_arena_set scratch))]
    ;; The empty table starts with zero-length slot arrays, so the first append
    ;; on each side allocates the live storage inside `scratch`.
    [built : compiler_ir_types.CompilerSourceSpans
      (compiler_ir_types.compiler-source-spans-insert-instr-entry-located
        (compiler_ir_types.compiler-source-spans-insert-instr-entry-located
          (compiler_ir_types.compiler-source-spans-insert-located
            (compiler_ir_types.compiler-source-spans-insert-located
              (compiler_ir_types.compiler-source-spans-empty)
              first
              3
              (ast.ast-source-span 10 20 30 40))
            second
            4
            (ast.ast-source-span 50 60 70 80))
          instr-key
          5
          (ast.ast-source-span 90 100 110 120))
        store-key
        6
        (ast.ast-source-span 130 140 150 160))]
    [with-spmd : compiler_ir_types.CompilerSourceSpans
      (compiler-ir-smoke-spmd-spans built first)]
    [_leave : unit
      (unsafe
        (arena.tl_arena_set enclosing))]
    [escaped : compiler_ir_types.CompilerSourceSpans
      (compiler_ir_types.compiler-source-spans-escape (& with-spmd))]
    [_destroy : unit
      (unsafe
        (arena.tl_arena_destroy scratch))]
    (and
      (compiler-ir-smoke-spmd-spans-ok? (& escaped))
      (= (compiler_ir_types.compiler-source-spans-count (& escaped)) 2)
      (= (compiler_ir_types.compiler-source-spans-instr-count (& escaped)) 2)
      (match (compiler_ir_types.compiler-source-spans-lookup-location
        (& escaped)
        first)
        [(Some (compiler_ir_types.CompilerSourceLocation path-id span))
          (and
            (= path-id 3)
            (= (ast.ast-source-span-start-line span) 10)
            (= (ast.ast-source-span-end-col span) 40))]
        [_ false])
      (match (compiler_ir_types.compiler-source-spans-lookup-location
        (& escaped)
        second)
        [(Some (compiler_ir_types.CompilerSourceLocation path-id span))
          (and (= path-id 4) (= (ast.ast-source-span-start-line span) 50))]
        [_ false])
      (match escaped
        [(Spans _ instr-entries _ _)
          (and
            (match (compiler_ir_types.compiler-source-spans-instr-entry-list-lookup
              (& instr-entries)
              instr-key)
              [(Some (compiler_ir_types.CompilerSourceLocation path-id span))
                (and
                  (= path-id 5)
                  (= (ast.ast-source-span-start-line span) 90)
                  (= (ast.ast-source-span-end-col span) 120))]
              [_ false])
            (match (compiler_ir_types.compiler-source-spans-instr-entry-list-lookup
              (& instr-entries)
              store-key)
              [(Some (compiler_ir_types.CompilerSourceLocation path-id span))
                (and
                  (= path-id 6)
                  (= (ast.ast-source-span-start-line span) 130))]
              [_ false]))]))))

(define (compiler-ir-smoke-representation-kind-group?
  [kind : compiler_ir_types.CompilerIrRepresentationKind]
  [count : i64]
  [mask : i64]) : bool
  (match kind
    [(RegisterGroup found-count found-mask)
      (and (= found-count count) (= found-mask mask))]
    [_ false]))

(define (compiler-ir-smoke-representation-kind-one?
  [kind : compiler_ir_types.CompilerIrRepresentationKind]) : bool
  (match kind
    [(KnownOneWord) true]
    [_ false]))

(define (compiler-ir-smoke-representation-kind-unknown?
  [kind : compiler_ir_types.CompilerIrRepresentationKind]) : bool
  (match kind
    [(Unknown) true]
    [_ false]))

(define (compiler-ir-smoke-representation-index-failure) : i64
  (let
    [pools : ast.AstNodePoolContext
      (ast.ast-node-pool-context-new-with-capacities 8 8)]
    [group-name : i64 (ci.intern "RepresentationGroup")]
    [one-name : i64 (ci.intern "RepresentationOne")]
    [conflict-name : i64 (ci.intern "RepresentationConflict")]
    [signature-name : i64
      (compiler_ir_types.compiler-ir-symbol
        "__tl_internal_abi_group_m2__RepresentationSignature")]
    [private-name : i64
      (compiler_ir_types.compiler-ir-symbol
        "__tl_internal_abi_mem_s16__RepresentationPrivate")]
    [malformed-name : i64
      (compiler_ir_types.compiler-ir-symbol
        "__tl_internal_abi_group_m9__RepresentationMalformed")]
    [group-ty : ast.AstType (Struct group-name)]
    [one-ty : ast.AstType (Enum one-name)]
    [conflict-ty : ast.AstType (Struct conflict-name)]
    [signature-ty : ast.AstType (Struct signature-name)]
    [private-ty : ast.AstType (Struct private-name)]
    [malformed-ty : ast.AstType (Struct malformed-name)]
    [external-ty : ast.AstType
      (Struct
        (compiler_ir_types.compiler-ir-symbol
          "__tl_internal_abi_group_m1__RepresentationExternal"))]
    [external-name : i64 (ci.intern "representation_external")]
    [group-id : i64
      (ast.ast-node-pool-context-type-push
        (ast.AstNodePoolContext
          pools.expr-pool
          pools.type-pool
          pools.owner-arena)
        (deref (& group-ty)))]
    [region-ty : ast.AstType (Region 77 group-id)]
    [words-gp-sse : compiler_ir_types.CompilerIrValueSeq
      (compiler_ir_types.compiler-ir-value-seq-prepend
        (& (I64 1))
        (&
          (compiler_ir_types.compiler-ir-value-seq-prepend
            (& (F64 0))
            (& (compiler_ir_types.compiler-ir-value-seq-empty)))))]
    [words-gp-gp : compiler_ir_types.CompilerIrValueSeq
      (compiler_ir_types.compiler-ir-value-seq-prepend
        (& (I64 1))
        (&
          (compiler_ir_types.compiler-ir-value-seq-prepend
            (& (I64 2))
            (& (compiler_ir_types.compiler-ir-value-seq-empty)))))]
    [words-sse-gp : compiler_ir_types.CompilerIrValueSeq
      (compiler_ir_types.compiler-ir-value-seq-prepend
        (& (F64 0))
        (&
          (compiler_ir_types.compiler-ir-value-seq-prepend
            (& (I64 2))
            (& (compiler_ir_types.compiler-ir-value-seq-empty)))))]
    [instrs : compiler_ir_types.CompilerIrInstrSeq
      (compiler-ir-types-smoke-instr-seq-prepend
        (Pack 1 words-gp-sse (deref (& group-ty)))
        (compiler-ir-types-smoke-instr-seq-prepend
          (Mov 2 (I64 0) (deref (& one-ty)))
          (compiler-ir-types-smoke-instr-seq-prepend
            (Pack 3 words-gp-gp (deref (& conflict-ty)))
            (compiler-ir-types-smoke-instr-seq-prepend
              (Pack 4 words-sse-gp (deref (& conflict-ty)))
              (compiler-ir-types-smoke-instr-seq-prepend
                (Mov 5 (I64 0) (deref (& private-ty)))
                (compiler-ir-types-smoke-instr-seq-prepend
                  (Mov 6 (I64 0) (deref (& malformed-ty)))
                  (compiler-ir-types-smoke-instr-seq-prepend
                    (compiler_ir_types.ir-instr-descriptor-pair-pack
                      7
                      (& (I64 0))
                      (& (I64 0))
                      (OwnedString))
                    (compiler_ir_types.compiler-ir-instr-seq-empty))))))))]
    [params : compiler_ir_types.CompilerIrParamSeq
      (compiler_ir_types.compiler-ir-param-seq-prepend
        (Param "group" (deref (& signature-ty)) 0)
        (compiler_ir_types.compiler-ir-param-seq-empty))]
    [program : compiler_ir_types.CompilerIrProgram
      (Program
        (compiler_ir_types.compiler-ir-global-seq-empty)
        (compiler_ir_types.compiler-ir-function-seq-prepend
          (Function
            (ci.intern "representation_index")
            params
            (deref (& one-ty))
            8
            (compiler_ir_types.compiler-ir-blocks
              (compiler_ir_types.CompilerIrBlock.Block
                (compiler_ir_types.compiler-ir-label "entry")
                instrs))
            Ordinary
            false)
          (compiler_ir_types.compiler-ir-function-seq-empty))
        (compiler_ir_types.compiler-ir-extern-seq1
          (Extern
            external-name
            external-name
            "representation_external"
            (ast.ast-ty-func-with-pools
              pools
              (ast.ast-type-list-new)
              (& external-ty))
            (TypeLisp)
            external-name
            (ast.ast-extern-link-input-list-new)
            false
            (compiler_ir_types.CompilerIrReturnStorage.None)
            false
            (compiler_ir_types.CompilerIrGlobalStorage.Word)
            false))
        (compiler_ir_types.CompilerIrReturnStorageAuthority.None))]
    [bases : i64 (ast.ast-node-pool-context-type-segment-bases pools)]
    [index : compiler_ir_types.CompilerIrRepresentationIndex
      (match (& program)
        [(Program globals functions externs _)
          (compiler_ir_types.compiler-ir-representation-index-build
            bases
            globals
            functions
            externs
            (compiler_ir_types.compiler-ir-representation-index-empty))])]
    (unless
      (compiler-ir-smoke-representation-kind-group?
        (compiler_ir_types.compiler-ir-representation-index-kind
          bases
          index
          (& group-ty))
        2
        2)
      (return 1))
    (unless
      (compiler-ir-smoke-representation-kind-group?
        (compiler_ir_types.compiler-ir-representation-index-kind
          bases
          index
          (& region-ty))
        2
        2)
      (return 2))
    (unless
      (compiler-ir-smoke-representation-kind-group?
        (compiler_ir_types.compiler-ir-representation-index-kind
          bases
          index
          (& signature-ty))
        2
        2)
      (return 3))
    (unless
      (compiler-ir-smoke-representation-kind-one?
        (compiler_ir_types.compiler-ir-representation-index-kind
          bases
          index
          (& one-ty)))
      (return 4))
    (unless
      (compiler-ir-smoke-representation-kind-unknown?
        (compiler_ir_types.compiler-ir-representation-index-kind
          bases
          index
          (& conflict-ty)))
      (return 5))
    (unless
      (compiler-ir-smoke-representation-kind-unknown?
        (compiler_ir_types.compiler-ir-representation-index-kind
          bases
          index
          (& private-ty)))
      (return 6))
    (unless
      (compiler-ir-smoke-representation-kind-unknown?
        (compiler_ir_types.compiler-ir-representation-index-kind
          bases
          index
          (& malformed-ty)))
      (return 7))
    (unless
      (compiler-ir-smoke-representation-kind-unknown?
        (compiler_ir_types.compiler-ir-representation-index-kind
          bases
          index
          (& (Var 99))))
      (return 8))
    (unless
      (compiler-ir-smoke-representation-kind-unknown?
        (compiler_ir_types.compiler-ir-representation-index-kind
          bases
          index
          (& (String))))
      (return 9))
    (unless
      (compiler-ir-smoke-representation-kind-group?
        (compiler_ir_types.compiler-ir-representation-index-kind
          bases
          index
          (& external-ty))
        2
        1)
      (return 10))
    0))

(define (compiler-ir-smoke-representation-index-consolidated-failure) : i64
  (let
    [pools : ast.AstNodePoolContext
      (ast.ast-node-pool-context-new-with-capacities 8 8)]
    [key : i64 4611686018427387905]
    [bit63-key : i64 4611686018427387907]
    [all-bits-key : i64 4611686018427387909]
    [next : compiler_ir_types.CompilerIrRepresentationIndex
      (compiler_ir_types.compiler-ir-representation-index-empty)]
    (set!
      next
      (compiler_ir_types.compiler-ir-representation-index-merge-group
        next
        key
        2
        5))
    (set!
      next
      (compiler_ir_types.compiler-ir-representation-index-merge-one-word
        next
        777))
    (compiler_ir_types.compiler-ir-representation-index-set-stable-mask!
      (&mut next)
      key
      0)
    (compiler_ir_types.compiler-ir-representation-index-set-header-mask!
      (&mut next)
      key
      16)
    (compiler_ir_types.compiler-ir-representation-index-set-header-free-mask!
      (&mut next)
      key
      -1)
    (compiler_ir_types.compiler-ir-representation-index-set-stable-mask!
      (&mut next)
      bit63-key
      (shl 1 63))
    (compiler_ir_types.compiler-ir-representation-index-set-stable-mask!
      (&mut next)
      all-bits-key
      -1)
    (compiler_ir_types.compiler-ir-representation-index-set-header-free-mask!
      (&mut next)
      bit63-key
      (shl 1 63))
    (match (compiler_ir_types.compiler-ir-representation-index-kind-for-key
      (& next)
      key)
      [(RegisterGroup 2 5) unit]
      [_ (return 1)])
    (match (compiler_ir_types.compiler-ir-representation-index-kind-for-key
      (& next)
      777)
      [(KnownOneWord) unit]
      [_ (return 2)])
    (unless
      (and
        (=
          (compiler_ir_types.compiler-ir-representation-index-stable-mask
            (& next)
            key)
          0)
        (compiler_ir_types.compiler-ir-representation-index-stable-mask-known?
          (& next)
          key)
        (=
          (compiler_ir_types.compiler-ir-representation-index-header-mask
            (& next)
            key)
          16)
        (compiler_ir_types.compiler-ir-representation-index-has-header-masks?
          (& next))
        (=
          (compiler_ir_types.compiler-ir-representation-index-header-free-mask
            (& next)
            key)
          -1)
        (=
          (compiler_ir_types.compiler-ir-representation-index-header-free-mask
            (& next)
            777)
          0)
        (=
          (compiler_ir_types.compiler-ir-representation-index-stable-mask
            (& next)
            bit63-key)
          (shl 1 63))
        (compiler_ir_types.compiler-ir-representation-index-stable-mask-known?
          (& next)
          bit63-key)
        (=
          (compiler_ir_types.compiler-ir-representation-index-stable-mask
            (& next)
            all-bits-key)
          -1)
        (compiler_ir_types.compiler-ir-representation-index-stable-mask-known?
          (& next)
          all-bits-key)
        (=
          (compiler_ir_types.compiler-ir-representation-index-header-free-mask
            (& next)
            bit63-key)
          (shl 1 63)))
      (return 3))
    (let
      [cloned : compiler_ir_types.CompilerIrRepresentationIndex
        (compiler_ir_types.compiler-ir-clone-representation-index
          pools
          (& next))]
      [copy : compiler_ir_types.CompilerIrRepresentationIndex
        (compiler_ir_types.compiler-ir-clone-representation-index
          pools
          (& next))]
      (set!
        copy
        (compiler_ir_types.compiler-ir-representation-index-merge-one-word
          copy
          9))
      (unless
        (and
          (=
            (compiler_ir_types.compiler-ir-representation-index-header-free-mask
              (& cloned)
              key)
            -1)
          (match (compiler_ir_types.compiler-ir-representation-index-kind-for-key
            (& cloned)
            key)
            [(RegisterGroup 2 5) true]
            [_ false])
          (match (compiler_ir_types.compiler-ir-representation-index-kind-for-key
            (& copy)
            9)
            [(KnownOneWord) true]
            [_ false])
          (match (compiler_ir_types.compiler-ir-representation-index-kind-for-key
            (& cloned)
            9)
            [(Unknown) true]
            [_ false])
          (=
            (compiler_ir_types.compiler-ir-representation-index-stable-mask
              (& cloned)
              bit63-key)
            (shl 1 63))
          (compiler_ir_types.compiler-ir-representation-index-stable-mask-known?
            (& cloned)
            bit63-key)
          (=
            (compiler_ir_types.compiler-ir-representation-index-stable-mask
              (& cloned)
              all-bits-key)
            -1))
        (return 4))
      (let
        [conflict : compiler_ir_types.CompilerIrRepresentationIndex next]
        (set!
          conflict
          (compiler_ir_types.compiler-ir-representation-index-merge-group
            conflict
            key
            2
            6))
        (unless
          (and
            (match (compiler_ir_types.compiler-ir-representation-index-kind-for-key
              (& conflict)
              key)
              [(Unknown) true]
              [_ false])
            (=
              (compiler_ir_types.compiler-ir-representation-index-header-free-mask
                (& conflict)
                key)
              -1)
            (compiler_ir_types.compiler-ir-representation-index-stable-mask-known?
              (& conflict)
              key))
          (return 5))))
    0))

(define (compiler-ir-smoke-representation-index-geometric-growth-failure) : i64
  (let
    [pools : ast.AstNodePoolContext
      (ast.ast-node-pool-context-new-with-capacities 8 8)]
    [index : compiler_ir_types.CompilerIrRepresentationIndex
      (compiler_ir_types.compiler-ir-representation-index-empty)]
    (for [offset (iterator.range 0 40)]
      (set!
        index
        (compiler_ir_types.compiler-ir-representation-index-merge-one-word
          index
          (+ 1000 offset))))
    (compiler_ir_types.compiler-ir-representation-index-set-stable-mask!
      (&mut index)
      1000
      (shl 1 63))
    (compiler_ir_types.compiler-ir-representation-index-set-stable-mask!
      (&mut index)
      1039
      -1)
    (compiler_ir_types.compiler-ir-representation-index-set-stable-mask!
      (&mut index)
      2000
      (shl 1 63))
    (for [offset (iterator.range 0 40)]
      (match (compiler_ir_types.compiler-ir-representation-index-kind-for-key
        (& index)
        (+ 1000 offset))
        [(KnownOneWord) unit]
        [_ (return 1)]))
    (unless
      (and
        (=
          (compiler_ir_types.compiler-ir-representation-index-stable-mask
            (& index)
            1000)
          (shl 1 63))
        (compiler_ir_types.compiler-ir-representation-index-stable-mask-known?
          (& index)
          1000)
        (=
          (compiler_ir_types.compiler-ir-representation-index-stable-mask
            (& index)
            1039)
          -1)
        (compiler_ir_types.compiler-ir-representation-index-stable-mask-known?
          (& index)
          1039)
        (=
          (compiler_ir_types.compiler-ir-representation-index-stable-mask
            (& index)
            2000)
          (shl 1 63))
        (compiler_ir_types.compiler-ir-representation-index-stable-mask-known?
          (& index)
          2000)
        (=
          (compiler_ir_types.compiler-ir-representation-index-header-free-mask
            (& index)
            2000)
          0)
        (match (compiler_ir_types.compiler-ir-representation-index-kind-for-key
          (& index)
          2000)
          [(Unknown) true]
          [_ false]))
      (return 2))
    (let
      [cloned : compiler_ir_types.CompilerIrRepresentationIndex
        (compiler_ir_types.compiler-ir-clone-representation-index
          pools
          (& index))]
      (for [offset (iterator.range 0 40)]
        (match (compiler_ir_types.compiler-ir-representation-index-kind-for-key
          (& cloned)
          (+ 1000 offset))
          [(KnownOneWord) unit]
          [_ (return 3)]))
      (unless
        (and
          (=
            (compiler_ir_types.compiler-ir-representation-index-stable-mask
              (& cloned)
              1000)
            (shl 1 63))
          (=
            (compiler_ir_types.compiler-ir-representation-index-stable-mask
              (& cloned)
              1039)
            -1)
          (=
            (compiler_ir_types.compiler-ir-representation-index-stable-mask
              (& cloned)
              2000)
            (shl 1 63)))
        (return 4))
      (set!
        cloned
        (compiler_ir_types.compiler-ir-representation-index-merge-one-word
          cloned
          3000))
      (unless
        (and
          (match (compiler_ir_types.compiler-ir-representation-index-kind-for-key
            (& cloned)
            3000)
            [(KnownOneWord) true]
            [_ false])
          (match (compiler_ir_types.compiler-ir-representation-index-kind-for-key
            (& index)
            3000)
            [(Unknown) true]
            [_ false])
          (match (compiler_ir_types.compiler-ir-representation-index-kind-for-key
            (& index)
            1039)
            [(KnownOneWord) true]
            [_ false]))
        (return 5)))
    0))

;; --- private SPMD ABI integrity (#7405) ---------------------------------------
;;
;; The base fixture is an AVX-512 helper `@helper` with physical parameters
;; [active mask bool, source 0 varying i64, source 1 uniform i64, index base
;; i64], an appended index mapping, and a varying i64 result, plus a caller
;; `@caller` whose one `spmd_call` passes the three matching arguments. Each
;; case below changes one fact and names the check that must reject it.
(define (pabi-sym [name : String]) : i64
  (compiler-ir-smoke-symbol-id name))

(define (pabi-param
  [ordinal : i64]
  [role : compiler_ir_types.CompilerIrSpmdPrivateParamRole]
  [ty : ast.AstType]) : compiler_ir_types.CompilerIrSpmdPrivateParam
  (Param ordinal role ty))

(define (pabi-source
  [source : i64]
  [class : compiler_ir_types.CompilerIrSpmdValueClass]
  [ty : ast.AstType]) : compiler_ir_types.CompilerIrSpmdPrivateParamRole
  (Source source class ty))

;; Parameter `index` of parameter layout `variant`. Variant 0 is the base
;; layout; 10 drops the index base; the others each break one rule.
(define (pabi-param-at [variant : i64] [index : i64]) : compiler_ir_types.CompilerIrSpmdPrivateParam
  (cond
    [(= index 0)
      (cond
        [(= variant 3) (pabi-param 0 (pabi-source 0 (Varying) (I64)) (I64))]
        [(= variant 4) (pabi-param 0 (ActiveMask) (I64))]
        [else (pabi-param 0 (ActiveMask) (Bool))])]
    [(= index 1)
      (cond
        [(= variant 2) (pabi-param 1 (pabi-source 1 (Varying) (I64)) (I64))]
        [(= variant 5) (pabi-param 1 (IndexBase) (I64))]
        [(= variant 8) (pabi-param 1 (pabi-source 0 (Varying) (Bool)) (Bool))]
        [(= variant 9) (pabi-param 1 (ActiveMask) (Bool))]
        [else (pabi-param 1 (pabi-source 0 (Varying) (I64)) (I64))])]
    [(= index 2)
      (cond
        [(= variant 1) (pabi-param 5 (pabi-source 1 (Uniform) (I64)) (I64))]
        [(= variant 2) (pabi-param 2 (pabi-source 0 (Uniform) (I64)) (I64))]
        [(= variant 7) (pabi-param 2 (pabi-source 1 (Mask) (I64)) (I64))]
        [(= variant 11) (pabi-param 2 (pabi-source 1 (Uniform) (I64)) (U64))]
        [else (pabi-param 2 (pabi-source 1 (Uniform) (I64)) (I64))])]
    [else
      (pabi-param
        3
        (IndexBase)
        (if (= variant 6)
          (I32)
          (I64)))]))

(define (pabi-params [variant : i64]) : compiler_ir_types.CompilerIrSpmdPrivateParamSeq
  (let
    [count : i64
      (if (= variant 10)
        3
        4)]
    [params : compiler_ir_types.CompilerIrSpmdPrivateParamSeq
      (compiler_ir_types.compiler-ir-spmd-private-param-seq-with-capacity count)]
    (for [index (iterator.range 0 count)]
      (compiler_ir_types.compiler-ir-spmd-private-param-seq-push!
        (&mut params)
        (pabi-param-at variant index)))
    params))

(define (pabi-result-varying-i64) : compiler_ir_types.CompilerIrSpmdPrivateResult
  (Value (Varying) (I64)))

(define (pabi
  [callee : String]
  [backend : compiler_ir_types.CompilerIrSpmdBackend]
  [lanes : i64]
  [variant : i64]
  [index : compiler_ir_types.CompilerIrSpmdPrivateIndex]
  [result : compiler_ir_types.CompilerIrSpmdPrivateResult]) : compiler_ir_types.CompilerIrSpmdPrivateAbi
  (compiler_ir_types.CompilerIrSpmdPrivateAbi
    (V1)
    (pabi-sym callee)
    backend
    lanes
    (pabi-params variant)
    index
    result))

(define (pabi-base) : compiler_ir_types.CompilerIrSpmdPrivateAbi
  (pabi "helper" (Avx512) 8 0 (Appended 3) (pabi-result-varying-i64)))

(define (pabi-with-params [variant : i64]) : compiler_ir_types.CompilerIrSpmdPrivateAbi
  (pabi "helper" (Avx512) 8 variant (Appended 3) (pabi-result-varying-i64)))

(define (pabi-contains? [text : String] [fragment : String]) : bool
  (string.contains text fragment))

(define (pabi-shape-rejects?
  [abi : compiler_ir_types.CompilerIrSpmdPrivateAbi]
  [fragment : String]) : bool
  (pabi-contains?
    (compiler_ir_types.compiler-ir-spmd-private-abi-shape-error (& abi))
    fragment))

;; The helper's actual parameters for the base fixture; `variant` 1 drops the
;; index base and 2 retypes parameter 2 as i32.
(define (pabi-signature-params [variant : i64]) : compiler_ir_types.CompilerIrParamSeq
  (let
    [builder : compiler_ir_types.CompilerIrParamBuilder
      (compiler_ir_types.compiler-ir-param-builder-with-capacity 4)]
    (compiler_ir_types.compiler-ir-param-builder-push!
      (&mut builder)
      (compiler_ir_types.CompilerIrParam.Param "mask" (Bool) 0))
    (compiler_ir_types.compiler-ir-param-builder-push!
      (&mut builder)
      (compiler_ir_types.CompilerIrParam.Param "x" (I64) 1))
    (compiler_ir_types.compiler-ir-param-builder-push!
      (&mut builder)
      (compiler_ir_types.CompilerIrParam.Param
        "k"
        (if (= variant 2)
          (I32)
          (I64))
        2))
    (if (= variant 1)
      unit
      (compiler_ir_types.compiler-ir-param-builder-push!
        (&mut builder)
        (compiler_ir_types.CompilerIrParam.Param "base" (I64) 3)))
    (compiler_ir_types.compiler-ir-param-builder-to-seq builder)))

(define (pabi-signature-rejects?
  [name : String]
  [variant : i64]
  [ret : ast.AstType]
  [abi : compiler_ir_types.CompilerIrSpmdPrivateAbi]
  [fragment : String]) : bool
  (let
    [message : String
      (compiler_ir_types.compiler-ir-spmd-private-abi-signature-error
        (pabi-sym name)
        (pabi-signature-params variant)
        ret
        abi)]
    (and
      (pabi-contains? (string.copy message) "private SPMD ABI of @")
      (pabi-contains? message fragment))))

;; Call arguments for the base fixture; `variant` 1 drops the index base, 2
;; makes argument 0 uniform, 3 retypes argument 0 as i32, 4 swaps arguments
;; 0 and 1, 5 makes the index base varying.
(define (pabi-call-args [variant : i64]) : compiler_ir_types.CompilerIrSpmdCallArgSeq
  (let
    [builder : compiler_ir_types.CompilerIrSpmdCallArgBuilder
      (compiler_ir_types.compiler-ir-spmd-call-arg-builder-with-capacity 3)]
    (compiler_ir_types.compiler-ir-spmd-call-arg-builder-push!
      (&mut builder)
      (compiler_ir_types.CompilerIrSpmdCallArg.Arg
        (if (or (= variant 2) (= variant 4))
          (Uniform)
          (Varying))
        (Var 21)
        (if (= variant 3)
          (I32)
          (I64))))
    (compiler_ir_types.compiler-ir-spmd-call-arg-builder-push!
      (&mut builder)
      (compiler_ir_types.CompilerIrSpmdCallArg.Arg
        (if (= variant 4)
          (Varying)
          (Uniform))
        (Var 22)
        (I64)))
    (if (= variant 1)
      unit
      (compiler_ir_types.compiler-ir-spmd-call-arg-builder-push!
        (&mut builder)
        (compiler_ir_types.CompilerIrSpmdCallArg.Arg
          (if (= variant 5)
            (Varying)
            (Uniform))
          (Var 23)
          (I64))))
    (compiler_ir_types.compiler-ir-spmd-call-arg-builder-to-seq builder)))

(define (pabi-call-result [variant : i64]) : compiler_ir_types.CompilerIrSpmdCallResult
  (cond
    [(= variant 1) (Unit)]
    [(= variant 2) (Value 6 (Uniform) (I64))]
    [(= variant 3) (Value 6 (Varying) (I32))]
    [else (Value 6 (Varying) (I64))]))

(define (pabi-call-payload
  [callee : String]
  [backend : compiler_ir_types.CompilerIrSpmdBackend]
  [lanes : i64]
  [mask : compiler_ir_types.CompilerIrValue]
  [args-variant : i64]
  [result-variant : i64]
  [origin : compiler_ir_types.CompilerIrSpmdCallOrigin]) : compiler_ir_types.CompilerIrInstrSpmdCallPayload
  (compiler_ir_types.CompilerIrInstrSpmdCallPayload
    (pabi-sym callee)
    backend
    lanes
    mask
    (pabi-call-args args-variant)
    (pabi-call-result result-variant)
    origin))

(define (pabi-base-payload [args-variant : i64] [result-variant : i64]) : compiler_ir_types.CompilerIrInstrSpmdCallPayload
  (pabi-call-payload
    "helper"
    (Avx512)
    8
    (Var 20)
    args-variant
    result-variant
    (compiler_ir_types.compiler-ir-spmd-call-origin-private (pabi-base))))

(define (pabi-call-rejects?
  [payload : compiler_ir_types.CompilerIrInstrSpmdCallPayload]
  [abi : compiler_ir_types.CompilerIrSpmdPrivateAbi]
  [fragment : String]) : bool
  (let
    [message : String
      (compiler_ir_types.compiler-ir-spmd-private-call-error payload abi)]
    (and
      (pabi-contains? (string.copy message) "private SPMD call to @")
      (pabi-contains? message fragment))))

(define (pabi-helper-function
  [name : String]
  [function-abi : compiler_ir_types.CompilerIrFunctionAbi]) : compiler_ir_types.CompilerIrFunction
  (Function
    (pabi-sym name)
    (pabi-signature-params 0)
    (I64)
    4
    (compiler_ir_types.compiler-ir-blocks
      (compiler_ir_types.CompilerIrBlock.Block
        (compiler_ir_types.compiler-ir-label "entry")
        (compiler_ir_types.compiler-ir-instr-seq1 (Return (Some (Var 1))))))
    function-abi
    false))

(define (pabi-caller-function
  [payload : compiler_ir_types.CompilerIrInstrSpmdCallPayload]) : compiler_ir_types.CompilerIrFunction
  (Function
    (pabi-sym "caller")
    (compiler_ir_types.compiler-ir-param-seq-empty)
    (Unit)
    30
    (compiler_ir_types.compiler-ir-blocks
      (compiler_ir_types.CompilerIrBlock.Block
        (compiler_ir_types.compiler-ir-label "entry")
        (compiler_ir_types.compiler-ir-instr-seq2
          (SpmdCall (box payload))
          (Return No))))
    Ordinary
    false))

(define (pabi-program-error
  [helper : compiler_ir_types.CompilerIrFunction]
  [payload : compiler_ir_types.CompilerIrInstrSpmdCallPayload]) : String
  (let
    [builder : compiler_ir_types.CompilerIrFunctionBuilder
      (compiler_ir_types.compiler-ir-function-builder-new)]
    (compiler_ir_types.compiler-ir-function-builder-push!
      (&mut builder)
      (pabi-caller-function payload))
    (compiler_ir_types.compiler-ir-function-builder-push! (&mut builder) helper)
    (let
      [functions : compiler_ir_types.CompilerIrFunctionSeq
        (compiler_ir_types.compiler-ir-function-builder-to-seq builder)]
      (compiler_ir_types.compiler-ir-spmd-private-abi-program-error functions))))

(define (pabi-program-rejects?
  [helper : compiler_ir_types.CompilerIrFunction]
  [payload : compiler_ir_types.CompilerIrInstrSpmdCallPayload]
  [fragment : String]) : bool
  (pabi-contains? (pabi-program-error helper payload) fragment))

(define (pabi-private-helper) : compiler_ir_types.CompilerIrFunction
  (pabi-helper-function
    "helper"
    (compiler_ir_types.compiler-ir-function-abi-private (pabi-base))))

(define (pabi-render-function [func : compiler_ir_types.CompilerIrFunction]) : String
  (compiler_ir_types.compiler-ir-function-render
    (cis.InternStructuralSessionHandle 0)
    (ast.ast-node-pool-reader-type-segment-bases)
    (& func)))

(define (pabi-function-private-abi
  [func : compiler_ir_types.CompilerIrFunction]) : compiler_ir_types.CompilerIrSpmdPrivateAbi
  (match (compiler-ir-function-abi func)
    [(SpmdPrivate private-box) (deref private-box)]
    [(Ordinary) (pabi "ordinary" (Scalar) 1 10 (None) (Unit))]
    ;; A return-storage ABI is not an SPMD private ABI; render it distinctly
    ;; so a round-trip that changed the ABI kind cannot compare equal.
    [(compiler_ir_types.CompilerIrFunctionAbi.ReturnStorage _)
      (pabi
        "return-storage"
        (compiler_ir_types.CompilerIrSpmdBackend.Scalar)
        1
        10
        (compiler_ir_types.CompilerIrSpmdPrivateIndex.None)
        (compiler_ir_types.CompilerIrSpmdPrivateResult.Unit))]))

;; 0 when every case holds, else the number of the first failing case.
(define (compiler-ir-smoke-spmd-private-abi-failure) : i64
  (let
    [bases : i64 (ast.ast-node-pool-reader-type-segment-bases)]
    [pools : ast.AstNodePoolContext (ast.ast-node-pool-reader-context-current)]
    [i64-ty : ast.AstType (I64)]
    (cond
      ;; The base fixture is valid on every level.
      [(not
          (string.eq
            (compiler_ir_types.compiler-ir-spmd-private-abi-shape-error
              (& (pabi-base)))
            ""))
        1]
      [(not
          (string.eq
            (compiler_ir_types.compiler-ir-spmd-private-abi-signature-error
              (pabi-sym "helper")
              (pabi-signature-params 0)
              (deref (& i64-ty))
              (pabi-base))
            ""))
        2]
      [(not
          (string.eq
            (compiler_ir_types.compiler-ir-spmd-private-call-error
              (pabi-base-payload 0 0)
              (pabi-base))
            ""))
        3]
      [(not
          (string.eq
            (pabi-program-error (pabi-private-helper) (pabi-base-payload 0 0))
            ""))
        4]
      [(not
          (string.eq
            (compiler_ir_types.compiler-ir-spmd-call-descriptor-error
              (& (pabi-base-payload 0 0)))
            ""))
        5]
      ;; Descriptor shape: lanes, parameter roles and ordinals, index mapping,
      ;; and result class.
      [(not
          (pabi-shape-rejects?
            (pabi "helper" (Scalar) 8 10 (None) (pabi-result-varying-i64))
            "scalar descriptor has 8 lanes"))
        6]
      [(not
          (pabi-shape-rejects?
            (pabi "helper" (Avx512) 6 0 (Appended 3) (pabi-result-varying-i64))
            "not a power of two"))
        7]
      [(not (pabi-shape-rejects? (pabi-with-params 1) "records ordinal 5")) 8]
      [(not
          (pabi-shape-rejects?
            (pabi-with-params 2)
            "maps source parameter 1, not 0"))
        9]
      [(not
          (pabi-shape-rejects?
            (pabi-with-params 3)
            "physical parameter 0 is not the active mask"))
        10]
      [(not
          (pabi-shape-rejects?
            (pabi-with-params 4)
            "active mask parameter is not bool"))
        11]
      [(not
          (pabi-shape-rejects? (pabi-with-params 5) "is not the last parameter"))
        12]
      [(not
          (pabi-shape-rejects?
            (pabi-with-params 6)
            "index base parameter is not i64"))
        13]
      [(not
          (pabi-shape-rejects?
            (pabi-with-params 7)
            "mask source parameter 1 is not bool"))
        14]
      [(not
          (pabi-shape-rejects? (pabi-with-params 8) "a varying bool is a mask"))
        15]
      [(not
          (pabi-shape-rejects?
            (pabi-with-params 9)
            "active mask at physical parameter 1"))
        16]
      [(not
          (pabi-shape-rejects?
            (pabi "helper" (Avx512) 8 0 (None) (pabi-result-varying-i64))
            "without an appended index mapping"))
        17]
      [(not
          (pabi-shape-rejects?
            (pabi "helper" (Avx512) 8 10 (Appended 2) (pabi-result-varying-i64))
            "appended index mapping without an index base parameter"))
        18]
      [(not
          (pabi-shape-rejects?
            (pabi "helper" (Avx512) 8 0 (Appended 2) (pabi-result-varying-i64))
            "not the last"))
        19]
      [(not
          (pabi-shape-rejects?
            (pabi
              "helper"
              (Avx512)
              8
              10
              (ReuseSource 1)
              (pabi-result-varying-i64))
            "reused index source parameter 1 is not varying"))
        20]
      [(not
          (pabi-shape-rejects?
            (pabi
              "helper"
              (Avx512)
              8
              10
              (ReuseSource 2)
              (pabi-result-varying-i64))
            "reused index source parameter 2 is out of range"))
        21]
      [(not
          (pabi-shape-rejects?
            (pabi
              "helper"
              (Avx512)
              8
              0
              (ReuseSource 0)
              (pabi-result-varying-i64))
            "index base parameter with a reused source index"))
        22]
      [(not
          (pabi-shape-rejects?
            (pabi
              "helper"
              (Scalar)
              1
              10
              (ReuseSource 0)
              (pabi-result-varying-i64))
            "scalar descriptor maps a logical index"))
        23]
      [(not
          (pabi-shape-rejects?
            (pabi "helper" (Avx512) 8 0 (Appended 3) (Value (Mask) (I64)))
            "mask result is not bool"))
        24]
      [(not
          (pabi-shape-rejects?
            (pabi "helper" (Avx512) 8 0 (Appended 3) (Value (Varying) (Bool)))
            "varying result is bool"))
        25]
      [(not
          (pabi-shape-rejects?
            (pabi "helper" (Avx512) 8 0 (Appended 3) (Value (Uniform) (Unit)))
            "valued result has type unit"))
        26]
      ;; Helper side: the descriptor against the actual signature.
      [(not
          (pabi-signature-rejects?
            "other"
            0
            (deref (& i64-ty))
            (pabi-base)
            "descriptor names callee @helper"))
        27]
      [(not
          (pabi-signature-rejects?
            "helper"
            1
            (deref (& i64-ty))
            (pabi-base)
            "descriptor has 4 physical parameters, the signature has 3"))
        28]
      [(not
          (pabi-signature-rejects?
            "helper"
            2
            (deref (& i64-ty))
            (pabi-base)
            "physical parameter 2 type differs from the signature"))
        29]
      [(not
          (pabi-signature-rejects?
            "helper"
            0
            (I32)
            (pabi-base)
            "result type differs from the signature"))
        30]
      [(not
          (pabi-signature-rejects?
            "helper"
            0
            (deref (& i64-ty))
            (pabi "helper" (Avx512) 8 0 (Appended 3) (Unit))
            "unit result but the signature returns a value"))
        31]
      ;; Call side: the payload against the descriptor it carries.
      [(not
          (pabi-call-rejects?
            (pabi-call-payload
              "other"
              (Avx512)
              8
              (Var 20)
              0
              0
              (compiler_ir_types.compiler-ir-spmd-call-origin-private
                (pabi-base)))
            (pabi-base)
            "the descriptor names callee @helper"))
        32]
      [(not
          (pabi-call-rejects?
            (pabi-call-payload
              "helper"
              (Avx2)
              8
              (Var 20)
              0
              0
              (compiler_ir_types.compiler-ir-spmd-call-origin-private
                (pabi-base)))
            (pabi-base)
            "call backend avx2, the descriptor says avx512"))
        33]
      [(not
          (pabi-call-rejects?
            (pabi-call-payload
              "helper"
              (Avx512)
              16
              (Var 20)
              0
              0
              (compiler_ir_types.compiler-ir-spmd-call-origin-private
                (pabi-base)))
            (pabi-base)
            "call has 16 lanes, the descriptor 8"))
        34]
      [(not
          (pabi-call-rejects?
            (pabi-call-payload
              "helper"
              (Avx512)
              8
              (I64 1)
              0
              0
              (compiler_ir_types.compiler-ir-spmd-call-origin-private
                (pabi-base)))
            (pabi-base)
            "active mask is not a bool value"))
        35]
      [(not
          (pabi-call-rejects?
            (pabi-base-payload 1 0)
            (pabi-base)
            "call has 2 arguments, the descriptor 3"))
        36]
      [(not
          (pabi-call-rejects?
            (pabi-base-payload 2 0)
            (pabi-base)
            "argument 0 is uniform, the descriptor says varying"))
        37]
      [(not
          (pabi-call-rejects?
            (pabi-base-payload 3 0)
            (pabi-base)
            "argument 0 type differs from the descriptor"))
        38]
      [(not
          (pabi-call-rejects?
            (pabi-base-payload 4 0)
            (pabi-base)
            "argument 0 is uniform, the descriptor says varying"))
        39]
      [(not
          (pabi-call-rejects?
            (pabi-base-payload 5 0)
            (pabi-base)
            "argument 2 is not the uniform i64 index base"))
        40]
      [(not
          (pabi-call-rejects?
            (pabi-base-payload 0 1)
            (pabi-base)
            "unit call of a valued helper"))
        41]
      [(not
          (pabi-call-rejects?
            (pabi-base-payload 0 2)
            (pabi-base)
            "result is uniform, the descriptor says varying"))
        42]
      [(not
          (pabi-call-rejects?
            (pabi-base-payload 0 3)
            (pabi-base)
            "result type differs from the descriptor"))
        43]
      [(not
          (pabi-call-rejects?
            (pabi-base-payload 0 0)
            (pabi "helper" (Avx512) 8 0 (Appended 3) (Unit))
            "valued call of a unit helper"))
        44]
      ;; The optimizer's per-call integrity check sees the same call-side error.
      [(not
          (pabi-contains?
            (compiler_ir_types.compiler-ir-spmd-call-descriptor-error
              (& (pabi-base-payload 2 0)))
            "argument 0 is uniform"))
        45]
      ;; Whole program: the call's descriptor must be its callee's.
      [(not
          (pabi-program-rejects?
            (pabi-helper-function "helper" Ordinary)
            (pabi-base-payload 0 0)
            "in @caller: private SPMD call to @helper: the callee has the ordinary ABI"))
        46]
      [(not
          (pabi-program-rejects?
            (pabi-helper-function "elsewhere" Ordinary)
            (pabi-base-payload 0 0)
            "no same-program private helper has that name"))
        47]
      [(not
          (pabi-program-rejects?
            (pabi-helper-function
              "helper"
              (compiler_ir_types.compiler-ir-function-abi-private
                (pabi-with-params 11)))
            (pabi-base-payload 0 0)
            "private SPMD ABI of @helper: physical parameter 2 type differs from the signature"))
        48]
      [(not
          (pabi-program-rejects?
            (Function
              (pabi-sym "helper")
              (let
                [builder : compiler_ir_types.CompilerIrParamBuilder
                  (compiler_ir_types.compiler-ir-param-builder-with-capacity 4)]
                (compiler_ir_types.compiler-ir-param-builder-push!
                  (&mut builder)
                  (compiler_ir_types.CompilerIrParam.Param "mask" (Bool) 0))
                (compiler_ir_types.compiler-ir-param-builder-push!
                  (&mut builder)
                  (compiler_ir_types.CompilerIrParam.Param "x" (I64) 1))
                (compiler_ir_types.compiler-ir-param-builder-push!
                  (&mut builder)
                  (compiler_ir_types.CompilerIrParam.Param "k" (U64) 2))
                (compiler_ir_types.compiler-ir-param-builder-push!
                  (&mut builder)
                  (compiler_ir_types.CompilerIrParam.Param "base" (I64) 3))
                (compiler_ir_types.compiler-ir-param-builder-to-seq builder))
              (I64)
              4
              (compiler_ir_types.compiler-ir-block-list-empty)
              (compiler_ir_types.compiler-ir-function-abi-private
                (pabi-with-params 11))
              false)
            (pabi-base-payload 0 0)
            "the call's descriptor differs from the helper's"))
        49]
      [(not
          (pabi-program-rejects?
            (pabi-private-helper)
            (pabi-call-payload
              "helper"
              (Avx512)
              8
              (Var 20)
              0
              0
              (Imported
                (box
                  (compiler_ir_types.CompilerIrImportedSpmdCall
                    "fixture"
                    "1.0.0"
                    "fixture/helper"
                    "(-> i64 i64 i64)"
                    "spmd-call-v2"
                    "avx512"
                    8
                    "vuu"
                    "v"
                    -1
                    "helper"))))
            "imported call targets a same-program private helper"))
        50]
      [(not
          (pabi-program-rejects?
            (pabi-private-helper)
            (pabi-base-payload 3 0)
            "in @caller: private SPMD call to @helper: argument 0 type differs"))
        51]
      ;; Round trips: clone, compaction, and rendering keep the exact record.
      [(not
          (compiler_ir_types.compiler-ir-spmd-private-abi-eq?
            bases
            (pabi-function-private-abi
              (compiler_ir_types.compiler-ir-clone-function
                pools
                (& (pabi-private-helper))))
            (pabi-base)))
        52]
      [(not
          (compiler_ir_types.compiler-ir-spmd-private-abi-eq?
            bases
            (pabi-function-private-abi (pabi-private-helper))
            (pabi-base)))
        53]
      [(compiler_ir_types.compiler-ir-spmd-private-abi-eq?
          bases
          (pabi-with-params 11)
          (pabi-base))
        54]
      [(not
          (string.eq
            (pabi-render-function
              (compiler_ir_types.compiler-ir-clone-function
                pools
                (& (pabi-private-helper))))
            (pabi-render-function (pabi-private-helper))))
        55]
      [(not
          (pabi-contains?
            (pabi-render-function (pabi-private-helper))
            (str_cat.str-cat
              "vars 4 abi spmd-private-v1 @helper avx512 lanes 8 [0 active-mask : bool,"
              " 1 source 0 varying i64 : i64, 2 source 1 uniform i64 : i64,"
              " 3 index-base : i64] index appended 3 result varying i64 {")))
        56]
      [(pabi-contains?
          (pabi-render-function (pabi-helper-function "helper" Ordinary))
          " abi ")
        57]
      [(not
          (match (compiler_ir_types.compiler-ir-clone-instr
            pools
            (SpmdCall (box (pabi-base-payload 0 0))))
            [(SpmdCall payload-box)
              (match (deref payload-box).origin
                [(Private private-box)
                  (compiler_ir_types.compiler-ir-spmd-private-abi-eq?
                    bases
                    (deref private-box)
                    (pabi-base))]
                [_ false])]
            [_ false]))
        58]
      [else 0])))

;; Operand API: one sample per instruction variant. Uses are numbered from 10
;; in constructor order, the def is 1 and labels count from 70. The expected
;; summary pins each variant's uses (role letter and var), def, successor
;; labels and whether it states a destination type; the remaining checks hold
;; the rewrite macros consistent with the collected uses.
(define compiler-ir-smoke-operand-labels : String
  "")

(define (operand-var [id : i64]) : compiler_ir_types.CompilerIrValue
  (Var id))

(define (compiler-ir-smoke-operand-origin) : compiler_ir_types.CompilerIrSpmdCallOrigin
  (Imported
    (box
      (compiler_ir_types.CompilerIrImportedSpmdCall
        "pkg"
        "1.0.0"
        "helper"
        "sig"
        "spmd-call-v2"
        "avx2"
        4
        "args"
        "result"
        0
        "link"))))

(define (compiler-ir-smoke-operand-slots) : compiler_ir_types.CompilerIrCAbiReturnSlotSeq
  (let
    [slots : (__tl_dyn-array compiler_ir_types.CompilerIrCAbiReturnSlot)
      (__tl_make-array compiler_ir_types.CompilerIrCAbiReturnSlot 1)]
    (set!
      (array-ref slots 0)
      (compiler_ir_types.CompilerIrCAbiReturnSlot.Slot (I64) 0))
    (compiler_ir_types.CompilerIrCAbiReturnSlotSeq slots 1)))

(define (compiler-ir-smoke-role-letter
  [role : compiler_ir_types.CompilerIrOperandRole]) : String
  (match role
    [(Scalar) "S"]
    [(Address) "A"]
    [(Vector) "V"]
    [(Mask) "M"]
    [(CallArg) "C"]
    [(PhiInput) "P"]
    [(Condition) "D"]))

(define (compiler-ir-smoke-uses-text
  [instr : (& instr compiler_ir_types.CompilerIrInstr)]
  [delta : i64]) : String
  (let
    [uses : compiler_ir_types.CompilerIrUseList
      (compiler_ir_types.compiler-ir-use-list-new)]
    [text : String ""]
    (compiler_ir_types.compiler-ir-instr-uses-into! instr (&mut uses))
    (for [index (iterator.range 0 uses.len)]
      (let
        [use : compiler_ir_types.CompilerIrUse (array-ref uses.slots index)]
        (set!
          text
          (str_cat.str-cat
            text
            " "
            (compiler-ir-smoke-role-letter use.role)
            (match use.kind
              [(VarUse) (string.int->string (+ use.id delta))]
              [_ "?"])))))
    text))

(define (compiler-ir-smoke-shift-use
  [delta : i64]
  [_role : compiler_ir_types.CompilerIrOperandRole]
  [value : compiler_ir_types.CompilerIrValue]) : compiler_ir_types.CompilerIrValue
  (match (& value)
    [(Var id) (operand-var (+ id delta))]
    [_ value]))

(define (compiler-ir-smoke-shift-def [dst : i64]) : i64
  (+ dst 1000))

(define (compiler-ir-smoke-shift-label [label : i64]) : i64
  (+ label 7))

(define (compiler-ir-smoke-note-label [delta : i64] [label : i64]) : unit
  (set!
    compiler-ir-smoke-operand-labels
    (str_cat.str-cat
      (& compiler-ir-smoke-operand-labels)
      " "
      (string.int->string (+ label delta)))))

(define (compiler-ir-smoke-successor-text
  [instr : (& instr compiler_ir_types.CompilerIrInstr)]
  [delta : i64]) : String
  (set! compiler-ir-smoke-operand-labels "")
  (compiler_ir_types.compiler-ir-instr-visit-successors
    instr
    compiler-ir-smoke-note-label
    delta)
  (string.copy (& compiler-ir-smoke-operand-labels)))

(define (compiler-ir-smoke-operand-summary
  [instr : compiler_ir_types.CompilerIrInstr]) : String
  (str_cat.str-cat
    (compiler-ir-smoke-uses-text instr 0)
    " | dst "
    (string.int->string (compiler_ir_types.compiler-ir-instr-dst instr))
    " | succ"
    (compiler-ir-smoke-successor-text instr 0)
    (match (compiler_ir_types.compiler-ir-instr-dst-type instr)
      [(Some _) " | typed"]
      [(No) ""])))

(define (compiler-ir-smoke-instr-eq?
  [a : (& a compiler_ir_types.CompilerIrInstr)]
  [b : (& b compiler_ir_types.CompilerIrInstr)]) : bool
  (opt.opt-instr-eq (ast.ast-node-pool-reader-type-segment-bases) a b))

;; 0, or the number of the failed check.
(define (compiler-ir-smoke-operand-failure
  [instr : compiler_ir_types.CompilerIrInstr]
  [expected : String]) : i64
  (let
    [dst : i64 (compiler_ir_types.compiler-ir-instr-dst instr)]
    [spmd? : bool
      (match (& instr)
        [(SpmdCall _) true]
        [_ false])]
    [mapped : compiler_ir_types.CompilerIrInstr
      (compiler_ir_types.compiler-ir-instr-map
        (compiler_ir_types.clone-compiler-ir-instr (& instr))
        compiler-ir-smoke-shift-use
        _
        _
        _
        100)]
    [renamed : compiler_ir_types.CompilerIrInstr
      (compiler_ir_types.compiler-ir-instr-map
        (compiler_ir_types.clone-compiler-ir-instr (& instr))
        _
        compiler-ir-smoke-shift-def
        _
        compiler-ir-smoke-shift-label)]
    (cond
      [(not
          (string.eq
            (compiler-ir-smoke-operand-summary
              (compiler_ir_types.clone-compiler-ir-instr (& instr)))
            expected))
        1]
      [(not
          (string.eq
            (compiler-ir-smoke-uses-text mapped 0)
            (compiler-ir-smoke-uses-text instr 100)))
        3]
      [(not
          (=
            (compiler_ir_types.compiler-ir-instr-dst renamed)
            (if (< dst 0)
              dst
              (+ dst 1000))))
        4]
      [(not
          (string.eq
            (compiler-ir-smoke-successor-text renamed 0)
            (compiler-ir-smoke-successor-text instr 7)))
        5]
      [(= (compiler-ir-smoke-instr-eq? instr instr) spmd?) 6]
      [(and
          (not (string.eq (compiler-ir-smoke-uses-text instr 0) ""))
          (compiler-ir-smoke-instr-eq? instr mapped))
        7]
      [(and
          (not spmd?)
          (not
            (compiler-ir-smoke-instr-eq?
              (&
                (compiler_ir_types.compiler-ir-clone-instr
                  (ast.ast-node-pool-reader-context-current)
                  (compiler_ir_types.clone-compiler-ir-instr (& instr))))
              instr)))
        8]
      ;; Destinations and successor labels are identities, even when uses agree.
      [(and
          (or
            (>= dst 0)
            (not (string.eq (compiler-ir-smoke-successor-text instr 0) "")))
          (compiler-ir-smoke-instr-eq? instr renamed))
        10]
      [(not
          (=
            (let
              [instr (compiler_ir_types.compiler-ir-instr-with-dst instr 5)]
              (compiler_ir_types.compiler-ir-instr-dst instr))
            (if (< dst 0)
              dst
              5)))
        9]
      [else 0])))

(define compiler-ir-smoke-operand-sample-count : i64
  57)

;; 0, or 100 * the sample index plus the failed check.
(define (compiler-ir-smoke-operand-api-failure) : i64
  (let
    [index : i64 1]
    [failure : i64 0]
    (while (and (= failure 0) (<= index compiler-ir-smoke-operand-sample-count))
      (set!
        failure
        (compiler-ir-smoke-operand-failure
          (compiler-ir-smoke-operand-sample index)
          (compiler-ir-smoke-operand-expect index)))
      (+= index 1))
    (if (= failure 0)
      0
      (+ (* (- index 1) 100) failure))))

(define (compiler-ir-smoke-operand-sample [index : i64]) : compiler_ir_types.CompilerIrInstr
  (cond
    [(= index 1) (Mov 1 (operand-var 10) (I64))]
    [(= index 2) (Lend 1 (operand-var 10) (I64))]
    [(= index 3) (AddrOf 1 50 1 (I64))]
    [(= index 4)
      (compiler_ir_types.ir-gep 1 (operand-var 10) (operand-var 11) (I64))]
    [(= index 5) (Load 1 (operand-var 10) (I64))]
    [(= index 6) (StoreOwned (operand-var 10) (operand-var 11) (I64))]
    [(= index 7) (StorePtr (operand-var 10) (operand-var 11) (I64))]
    [(= index 8) (CopyBytes (operand-var 10) (operand-var 11) 4)]
    [(= index 9) (BoundsCheck (operand-var 10) (operand-var 11) 70)]
    [(= index 10) (compiler_ir_types.ir-cast 1 (operand-var 10) (I64) (I64))]
    [(= index 11) (compiler_ir_types.ir-bitcast 1 (operand-var 10) (I64) (I64))]
    [(= index 12)
      (compiler_ir_types.ir-binop
        1
        (Add)
        (operand-var 10)
        (operand-var 11)
        (I64))]
    [(= index 13) (UnOp 1 (Neg) (operand-var 10) (I64))]
    [(= index 14) (LaneId 1 4 (I64))]
    [(= index 15) (Splat 1 (operand-var 10) 4 (I64))]
    [(= index 16)
      (compiler_ir_types.ir-instr-vector-bin-op
        1
        (Add)
        (operand-var 10)
        (operand-var 11)
        4
        (I64))]
    [(= index 17)
      (compiler_ir_types.ir-instr-vector-prefix
        1
        (Sum)
        (operand-var 10)
        (operand-var 11)
        4
        (I64))]
    [(= index 18)
      (compiler_ir_types.ir-vector-reduce 1 (Sum) (operand-var 10) 4 (I64))]
    [(= index 19)
      (compiler_ir_types.ir-instr-vector-compare
        1
        (Add)
        (operand-var 10)
        (operand-var 11)
        4
        (I64))]
    [(= index 20) (MaskBinOp 1 (And) (operand-var 10) (operand-var 11) 4)]
    [(= index 21) (MaskNot 1 (operand-var 10) 4)]
    [(= index 22) (MaskReduce 1 (Any) (operand-var 10) 4)]
    [(= index 23)
      (compiler_ir_types.ir-instr-select
        1
        (operand-var 10)
        (operand-var 11)
        (operand-var 12)
        4
        (I64))]
    [(= index 24)
      (compiler_ir_types.ir-vector-load
        1
        (operand-var 10)
        (operand-var 11)
        4
        (I64))]
    [(= index 25)
      (compiler_ir_types.ir-instr-vector-store
        (operand-var 10)
        (operand-var 11)
        (operand-var 12)
        4
        (I64))]
    [(= index 26)
      (compiler_ir_types.ir-instr-predicated-store
        (operand-var 10)
        (operand-var 11)
        (operand-var 12)
        (operand-var 13)
        4
        (I64))]
    [(= index 27)
      (compiler_ir_types.ir-instr-predicated-load
        1
        (operand-var 10)
        (operand-var 11)
        (operand-var 12)
        4
        (I64))]
    [(= index 28)
      (compiler_ir_types.ir-instr-gather-load
        1
        (operand-var 10)
        (operand-var 11)
        (operand-var 12)
        1
        4
        (I64))]
    [(= index 29)
      (compiler_ir_types.ir-instr-vector-shuffle
        1
        (operand-var 10)
        (operand-var 11)
        (Some (operand-var 12))
        (operand-var 13)
        4
        (I64))]
    [(= index 30) (TailMask 1 (operand-var 10) (operand-var 11) 4)]
    [(= index 31) (EntryArgc 1)]
    [(= index 32) (EntryArgv 1)]
    [(= index 33) (EntryEnvp 1)]
    [(= index 34) (CpuId 1 (operand-var 10) (operand-var 11) 4)]
    [(= index 35) (Xgetbv 1 (operand-var 10))]
    [(= index 36)
      (Syscall
        1
        (compiler_ir_types.compiler-ir-call-args-two
          (operand-var 10)
          (operand-var 11)))]
    [(= index 37)
      (compiler_ir_types.ir-call
        1
        0
        (compiler_ir_types.compiler-ir-call-args-two
          (operand-var 10)
          (operand-var 11))
        (I64))]
    [(= index 38)
      (compiler_ir_types.ir-instr-call-indirect
        1
        (operand-var 10)
        (compiler_ir_types.compiler-ir-call-args-two
          (operand-var 11)
          (operand-var 12))
        (I64)
        (Unit))]
    [(= index 39)
      (compiler_ir_types.ir-instr-call-indirect-c
        1
        (operand-var 10)
        (compiler_ir_types.compiler-ir-call-args-two
          (operand-var 11)
          (operand-var 12))
        (compiler_ir_types.ir-type-pack (I64)))]
    [(= index 40)
      (compiler_ir_types.ir-instr-call-cabi-store-result
        (operand-var 10)
        0
        (compiler_ir_types.compiler-ir-call-args-two
          (operand-var 11)
          (operand-var 12))
        (compiler-ir-smoke-operand-slots))]
    [(= index 41)
      (compiler_ir_types.ir-instr-call-indirect-cabi-store-result
        (operand-var 10)
        (operand-var 11)
        (compiler_ir_types.compiler-ir-call-args-two
          (operand-var 12)
          (operand-var 13))
        (compiler-ir-smoke-operand-slots)
        (compiler_ir_types.ir-type-pack (Unit)))]
    [(= index 42)
      (SpmdCall
        (box
          (compiler_ir_types.CompilerIrInstrSpmdCallPayload
            0
            (Avx2)
            4
            (operand-var 10)
            (compiler_ir_types.compiler-ir-spmd-call-arg-seq2
              (Arg (Uniform) (operand-var 11) (I64))
              (Arg (Varying) (operand-var 12) (I64)))
            (Value 1 (Varying) (I64))
            (compiler-ir-smoke-operand-origin))))]
    [(= index 43)
      (TailCall
        0
        (compiler_ir_types.compiler-ir-call-args-two
          (operand-var 10)
          (operand-var 11))
        (I64))]
    [(= index 44) (Store 0 (operand-var 10) (I64))]
    [(= index 45) (Jump 70)]
    [(= index 46) (Branch (operand-var 10) 70 71)]
    [(= index 47) (TotalEnumBranch (operand-var 10) 70 71)]
    [(= index 48) (Return (Some (operand-var 10)))]
    [(= index 49)
      (Phi
        1
        (compiler_ir_types.compiler-ir-phi-input-seq-prepend
          (operand-var 10)
          70
          (&
            (compiler_ir_types.compiler-ir-phi-input-seq-prepend
              (operand-var 11)
              71
              (& (compiler_ir_types.compiler-ir-phi-input-seq-empty)))))
        (I64))]
    [(= index 50)
      (Pack
        1
        (compiler_ir_types.compiler-ir-value-seq2
          (operand-var 10)
          (operand-var 11))
        (I64))]
    [(= index 51) (Word 1 (operand-var 10) 4 (I64))]
    [(= index 52)
      (compiler_ir_types.ir-tail-call-indirect
        (operand-var 10)
        (compiler_ir_types.compiler-ir-call-args-two
          (operand-var 11)
          (operand-var 12))
        (I64))]
    [(= index 53)
      (Switch
        (operand-var 10)
        4
        (compiler_ir_types.compiler-ir-switch-case-seq2 (Case 0 70) (Case 1 71))
        72
        (compiler_ir_types.ir-type-pack (I64)))]
    [(= index 54)
      (TotalEnumSwitch
        (operand-var 10)
        4
        (compiler_ir_types.compiler-ir-switch-case-seq2 (Case 0 70) (Case 1 71))
        72
        73)]
    [(= index 55)
      (compiler_ir_types.ir-instr-vector-un-op-masked
        1
        (Sqrt)
        (operand-var 10)
        (Some (operand-var 11))
        4
        (F64))]
    [(= index 56)
      (compiler_ir_types.ir-instr-float-mul-add
        1
        (operand-var 10)
        (operand-var 11)
        (operand-var 12)
        (F64))]
    [(= index 57)
      (compiler_ir_types.ir-instr-vector-convert
        1
        (operand-var 10)
        (Some (operand-var 11))
        0
        4
        (I64)
        (I32))]
    [else (Jump 0)]))

(define (compiler-ir-smoke-operand-expect [index : i64]) : String
  (cond
    [(= index 1) " S10 | dst 1 | succ | typed"]
    [(= index 2) " S10 | dst 1 | succ"]
    [(= index 3) " | dst 1 | succ"]
    [(= index 4) " A10 S11 | dst 1 | succ"]
    [(= index 5) " A10 | dst 1 | succ | typed"]
    [(= index 6) " A10 S11 | dst -1 | succ"]
    [(= index 7) " A10 S11 | dst -1 | succ"]
    [(= index 8) " A10 A11 | dst -1 | succ"]
    [(= index 9) " S10 S11 | dst -1 | succ"]
    [(= index 10) " S10 | dst 1 | succ | typed"]
    [(= index 11) " S10 | dst 1 | succ | typed"]
    [(= index 12) " S10 S11 | dst 1 | succ | typed"]
    [(= index 13) " S10 | dst 1 | succ | typed"]
    [(= index 14) " | dst 1 | succ"]
    [(= index 15) " S10 | dst 1 | succ"]
    [(= index 16) " V10 V11 | dst 1 | succ"]
    [(= index 17) " V10 S11 | dst 1 | succ"]
    [(= index 18) " V10 | dst 1 | succ | typed"]
    [(= index 19) " V10 V11 | dst 1 | succ"]
    [(= index 20) " M10 M11 | dst 1 | succ"]
    [(= index 21) " M10 | dst 1 | succ"]
    [(= index 22) " M10 | dst 1 | succ | typed"]
    [(= index 23) " M10 V11 V12 | dst 1 | succ"]
    [(= index 24) " A10 S11 | dst 1 | succ"]
    [(= index 25) " A10 S11 V12 | dst -1 | succ"]
    [(= index 26) " A10 S11 V12 M13 | dst -1 | succ"]
    [(= index 27) " A10 S11 M12 | dst 1 | succ"]
    [(= index 28) " A10 V11 S12 | dst 1 | succ"]
    [(= index 29) " V10 V11 V12 S13 | dst 1 | succ"]
    [(= index 30) " S10 S11 | dst 1 | succ"]
    [(= index 31) " | dst 1 | succ"]
    [(= index 32) " | dst 1 | succ"]
    [(= index 33) " | dst 1 | succ"]
    [(= index 34) " S10 S11 | dst 1 | succ"]
    [(= index 35) " S10 | dst 1 | succ"]
    [(= index 36) " C10 C11 | dst 1 | succ"]
    [(= index 37) " C10 C11 | dst 1 | succ | typed"]
    [(= index 38) " A10 C11 C12 | dst 1 | succ | typed"]
    [(= index 39) " A10 C11 C12 | dst 1 | succ | typed"]
    [(= index 40) " A10 C11 C12 | dst -1 | succ"]
    [(= index 41) " A10 A11 C12 C13 | dst -1 | succ"]
    [(= index 42) " M10 C11 V12 | dst 1 | succ | typed"]
    [(= index 43) " C10 C11 | dst -1 | succ"]
    [(= index 44) " S10 | dst -1 | succ"]
    [(= index 45) " | dst -1 | succ 70"]
    [(= index 46) " D10 | dst -1 | succ 70 71"]
    [(= index 47) " D10 | dst -1 | succ 70 71"]
    [(= index 48) " S10 | dst -1 | succ"]
    [(= index 49) " P10 P11 | dst 1 | succ | typed"]
    [(= index 50) " S10 S11 | dst 1 | succ | typed"]
    [(= index 51) " S10 | dst 1 | succ | typed"]
    [(= index 52) " A10 C11 C12 | dst -1 | succ"]
    [(= index 53) " D10 | dst -1 | succ 72 70 71"]
    [(= index 54) " D10 | dst -1 | succ 72 73 70 71"]
    [(= index 55) " V10 M11 | dst 1 | succ"]
    [(= index 56) " S10 S11 S12 | dst 1 | succ | typed"]
    [(= index 57) " V10 V11 | dst 1 | succ"]
    [else ""]))

;; Exhaustive variant-to-sample table: a new `CompilerIrInstr` case does not
;; compile until it has a sample number. Every sample is checked against it.
(define (compiler-ir-smoke-operand-variant-sample-number
  [instr : (& instr compiler_ir_types.CompilerIrInstr)]) : i64
  (match instr
    [(compiler_ir_types.CompilerIrInstr.Mov _ _ _) 1]
    [(compiler_ir_types.CompilerIrInstr.Lend _ _ _) 2]
    [(compiler_ir_types.CompilerIrInstr.AddrOf _ _ _ _) 3]
    [(compiler_ir_types.CompilerIrInstr.Gep _ _ _ _) 4]
    [(compiler_ir_types.CompilerIrInstr.Load _ _ _) 5]
    [(compiler_ir_types.CompilerIrInstr.Cast _ _ _ _) 10]
    [(compiler_ir_types.CompilerIrInstr.Bitcast _ _ _ _) 11]
    [(compiler_ir_types.CompilerIrInstr.BinOp _ _ _ _ _) 12]
    [(compiler_ir_types.CompilerIrInstr.UnOp _ _ _ _) 13]
    [(compiler_ir_types.CompilerIrInstr.LaneId _ _ _) 14]
    [(compiler_ir_types.CompilerIrInstr.Splat _ _ _ _) 15]
    [(compiler_ir_types.CompilerIrInstr.VectorReduce _ _ _ _ _) 18]
    [(compiler_ir_types.CompilerIrInstr.MaskBinOp _ _ _ _ _) 20]
    [(compiler_ir_types.CompilerIrInstr.MaskNot _ _ _) 21]
    [(compiler_ir_types.CompilerIrInstr.MaskReduce _ _ _ _) 22]
    [(compiler_ir_types.CompilerIrInstr.VectorLoad _ _ _ _ _) 24]
    [(compiler_ir_types.CompilerIrInstr.TailMask _ _ _ _) 30]
    [(compiler_ir_types.CompilerIrInstr.EntryArgc _) 31]
    [(compiler_ir_types.CompilerIrInstr.EntryArgv _) 32]
    [(compiler_ir_types.CompilerIrInstr.EntryEnvp _) 33]
    [(compiler_ir_types.CompilerIrInstr.CpuId _ _ _ _) 34]
    [(compiler_ir_types.CompilerIrInstr.Xgetbv _ _) 35]
    [(compiler_ir_types.CompilerIrInstr.Syscall _ _) 36]
    [(compiler_ir_types.CompilerIrInstr.Call _ _ _ _) 37]
    [(compiler_ir_types.CompilerIrInstr.Phi _ _ _) 49]
    [(compiler_ir_types.CompilerIrInstr.Pack _ _ _) 50]
    [(compiler_ir_types.CompilerIrInstr.Word _ _ _ _) 51]
    [(compiler_ir_types.CompilerIrInstr.StoreOwned _ _ _) 6]
    [(compiler_ir_types.CompilerIrInstr.StorePtr _ _ _) 7]
    [(compiler_ir_types.CompilerIrInstr.CopyBytes _ _ _) 8]
    [(compiler_ir_types.CompilerIrInstr.BoundsCheck _ _ _) 9]
    [(compiler_ir_types.CompilerIrInstr.VectorStore _) 25]
    [(compiler_ir_types.CompilerIrInstr.PredicatedStore _) 26]
    [(compiler_ir_types.CompilerIrInstr.CallCAbiStoreResult _) 40]
    [(compiler_ir_types.CompilerIrInstr.CallIndirectCAbiStoreResult _) 41]
    [(compiler_ir_types.CompilerIrInstr.TailCall _ _ _) 43]
    [(compiler_ir_types.CompilerIrInstr.Store _ _ _) 44]
    [(compiler_ir_types.CompilerIrInstr.Jump _) 45]
    [(compiler_ir_types.CompilerIrInstr.Branch _ _ _) 46]
    [(compiler_ir_types.CompilerIrInstr.TotalEnumBranch _ _ _) 47]
    [(compiler_ir_types.CompilerIrInstr.Return _) 48]
    [(compiler_ir_types.CompilerIrInstr.TailCallIndirect _ _ _) 52]
    [(compiler_ir_types.CompilerIrInstr.Switch _ _ _ _ _) 53]
    [(compiler_ir_types.CompilerIrInstr.TotalEnumSwitch _ _ _ _ _) 54]
    [(compiler_ir_types.CompilerIrInstr.VectorBinOp _) 16]
    [(compiler_ir_types.CompilerIrInstr.VectorUnOp _) 55]
    [(compiler_ir_types.CompilerIrInstr.VectorPrefix _) 17]
    [(compiler_ir_types.CompilerIrInstr.VectorCompare _) 19]
    [(compiler_ir_types.CompilerIrInstr.Select _) 23]
    [(compiler_ir_types.CompilerIrInstr.FloatMulAdd _) 56]
    [(compiler_ir_types.CompilerIrInstr.PredicatedLoad _) 27]
    [(compiler_ir_types.CompilerIrInstr.GatherLoad _) 28]
    [(compiler_ir_types.CompilerIrInstr.VectorShuffle _) 29]
    [(compiler_ir_types.CompilerIrInstr.VectorConvert _) 57]
    [(compiler_ir_types.CompilerIrInstr.CallIndirect _) 38]
    [(compiler_ir_types.CompilerIrInstr.CallIndirectC _) 39]
    [(compiler_ir_types.CompilerIrInstr.SpmdCall _) 42]))

;; Hand-written complex-variant list: these are exactly the variants whose
;; short decoder reports the -3 "not short" marker.
(define (compiler-ir-smoke-operand-variant-complex?
  [instr : (& instr compiler_ir_types.CompilerIrInstr)]) : bool
  (match instr
    [(compiler_ir_types.CompilerIrInstr.Mov _ _ _) false]
    [(compiler_ir_types.CompilerIrInstr.AddrOf _ _ _ _) false]
    [(compiler_ir_types.CompilerIrInstr.Lend _ _ _) false]
    [(compiler_ir_types.CompilerIrInstr.Gep _ _ _ _) false]
    [(compiler_ir_types.CompilerIrInstr.Load _ _ _) false]
    [(compiler_ir_types.CompilerIrInstr.Cast _ _ _ _) false]
    [(compiler_ir_types.CompilerIrInstr.Bitcast _ _ _ _) false]
    [(compiler_ir_types.CompilerIrInstr.BinOp _ _ _ _ _) false]
    [(compiler_ir_types.CompilerIrInstr.UnOp _ _ _ _) false]
    [(compiler_ir_types.CompilerIrInstr.LaneId _ _ _) false]
    [(compiler_ir_types.CompilerIrInstr.Splat _ _ _ _) false]
    [(compiler_ir_types.CompilerIrInstr.VectorReduce _ _ _ _ _) false]
    [(compiler_ir_types.CompilerIrInstr.MaskBinOp _ _ _ _ _) false]
    [(compiler_ir_types.CompilerIrInstr.MaskNot _ _ _) false]
    [(compiler_ir_types.CompilerIrInstr.MaskReduce _ _ _ _) false]
    [(compiler_ir_types.CompilerIrInstr.VectorLoad _ _ _ _ _) false]
    [(compiler_ir_types.CompilerIrInstr.TailMask _ _ _ _) false]
    [(compiler_ir_types.CompilerIrInstr.EntryArgc _) false]
    [(compiler_ir_types.CompilerIrInstr.EntryArgv _) false]
    [(compiler_ir_types.CompilerIrInstr.EntryEnvp _) false]
    [(compiler_ir_types.CompilerIrInstr.CpuId _ _ _ _) false]
    [(compiler_ir_types.CompilerIrInstr.Xgetbv _ _) false]
    [(compiler_ir_types.CompilerIrInstr.Syscall _ _) true]
    [(compiler_ir_types.CompilerIrInstr.Call _ _ _ _) true]
    [(compiler_ir_types.CompilerIrInstr.Phi _ _ _) true]
    [(compiler_ir_types.CompilerIrInstr.Pack _ _ _) true]
    [(compiler_ir_types.CompilerIrInstr.Word _ _ _ _) false]
    [(compiler_ir_types.CompilerIrInstr.StoreOwned _ _ _) false]
    [(compiler_ir_types.CompilerIrInstr.StorePtr _ _ _) false]
    [(compiler_ir_types.CompilerIrInstr.CopyBytes _ _ _) false]
    [(compiler_ir_types.CompilerIrInstr.BoundsCheck _ _ _) false]
    [(compiler_ir_types.CompilerIrInstr.VectorStore _) true]
    [(compiler_ir_types.CompilerIrInstr.PredicatedStore _) true]
    [(compiler_ir_types.CompilerIrInstr.CallCAbiStoreResult _) true]
    [(compiler_ir_types.CompilerIrInstr.CallIndirectCAbiStoreResult _) true]
    [(compiler_ir_types.CompilerIrInstr.TailCall _ _ _) true]
    [(compiler_ir_types.CompilerIrInstr.Store _ _ _) false]
    [(compiler_ir_types.CompilerIrInstr.Jump _) false]
    [(compiler_ir_types.CompilerIrInstr.Branch _ _ _) false]
    [(compiler_ir_types.CompilerIrInstr.TotalEnumBranch _ _ _) false]
    [(compiler_ir_types.CompilerIrInstr.Return _) true]
    [(compiler_ir_types.CompilerIrInstr.TailCallIndirect _ _ _) true]
    [(compiler_ir_types.CompilerIrInstr.Switch _ _ _ _ _) false]
    [(compiler_ir_types.CompilerIrInstr.TotalEnumSwitch _ _ _ _ _) false]
    [(compiler_ir_types.CompilerIrInstr.VectorBinOp _) true]
    [(compiler_ir_types.CompilerIrInstr.VectorUnOp _) true]
    [(compiler_ir_types.CompilerIrInstr.VectorPrefix _) true]
    [(compiler_ir_types.CompilerIrInstr.VectorCompare _) true]
    [(compiler_ir_types.CompilerIrInstr.Select _) true]
    [(compiler_ir_types.CompilerIrInstr.FloatMulAdd _) true]
    [(compiler_ir_types.CompilerIrInstr.PredicatedLoad _) true]
    [(compiler_ir_types.CompilerIrInstr.GatherLoad _) true]
    [(compiler_ir_types.CompilerIrInstr.VectorShuffle _) true]
    [(compiler_ir_types.CompilerIrInstr.VectorConvert _) true]
    [(compiler_ir_types.CompilerIrInstr.CallIndirect _) true]
    [(compiler_ir_types.CompilerIrInstr.CallIndirectC _) true]
    [(compiler_ir_types.CompilerIrInstr.SpmdCall _) true]))

;; Extra hand-written shapes: optional vector operands, empty/mixed returns,
;; call-argument forms, a wide phi, mixed SPMD arguments, repeated ids, symbol
;; operands beside constants and AddrOf's storage operand.
(define compiler-ir-smoke-extra-sample-count : i64
  19)

(define (compiler-ir-smoke-operand-mixed-call-slots) : (__tl_dyn-array
    compiler_ir_types.CompilerIrValue)
  (__tl_make-array
    (compiler_ir_types.CompilerIrValue.Var 33)
    (compiler_ir_types.CompilerIrValue.GlobalAddr 301)
    (compiler_ir_types.CompilerIrValue.I64 7)
    (compiler_ir_types.CompilerIrValue.GlobalAddr 302)
    (compiler_ir_types.CompilerIrValue.Function 303)
    (compiler_ir_types.CompilerIrValue.Function 304)))

(define (compiler-ir-smoke-operand-extra-spmd-args) : compiler_ir_types.CompilerIrSpmdCallArgSeq
  (let
    [builder : compiler_ir_types.CompilerIrSpmdCallArgBuilder
      (compiler_ir_types.compiler-ir-spmd-call-arg-builder-with-capacity 3)]
    (compiler_ir_types.compiler-ir-spmd-call-arg-builder-push!
      (&mut builder)
      (compiler_ir_types.CompilerIrSpmdCallArg.Arg (Uniform) (Var 50) (I64)))
    (compiler_ir_types.compiler-ir-spmd-call-arg-builder-push!
      (&mut builder)
      (compiler_ir_types.CompilerIrSpmdCallArg.Arg
        (Varying)
        (GlobalAddr 305)
        (I64)))
    (compiler_ir_types.compiler-ir-spmd-call-arg-builder-push!
      (&mut builder)
      (compiler_ir_types.CompilerIrSpmdCallArg.Arg (Mask) (I64 9) (Bool)))
    (compiler_ir_types.compiler-ir-spmd-call-arg-builder-to-seq builder)))

(define (compiler-ir-smoke-extra-sample [index : i64]) : compiler_ir_types.CompilerIrInstr
  (cond
    [(= index 1)
      (compiler_ir_types.ir-instr-vector-un-op-masked
        1
        (Sqrt)
        (Var 20)
        (Some (Var 21))
        4
        (F64))]
    [(= index 2)
      (compiler_ir_types.ir-instr-vector-un-op-masked
        1
        (Sqrt)
        (Var 22)
        (No)
        4
        (F64))]
    [(= index 3)
      (compiler_ir_types.ir-instr-vector-shuffle
        1
        (Var 10)
        (Var 11)
        (Some (Var 12))
        (Var 13)
        4
        (I64))]
    [(= index 4)
      (compiler_ir_types.ir-instr-vector-shuffle
        1
        (Var 14)
        (Var 15)
        (No)
        (Var 16)
        4
        (I64))]
    [(= index 5) (Return (No))]
    [(= index 6) (Return (Some (GlobalAddr 311)))]
    [(= index 7) (compiler_ir_types.ir-call 1 0 (Nil) (I64))]
    [(= index 8) (compiler_ir_types.ir-call 1 0 (One (Var 30)) (I64))]
    [(= index 9)
      (compiler_ir_types.ir-call
        1
        0
        (compiler_ir_types.compiler-ir-call-args-two (Var 31) (Var 32))
        (I64))]
    [(= index 10)
      (compiler_ir_types.ir-call
        1
        0
        (compiler_ir_types.CompilerIrCallArgs.Array
          (compiler-ir-smoke-operand-mixed-call-slots))
        (I64))]
    [(= index 11)
      (Phi
        1
        (compiler_ir_types.compiler-ir-phi-input-seq-prepend
          (Var 40)
          80
          (&
            (compiler_ir_types.compiler-ir-phi-input-seq-prepend
              (GlobalAddr 301)
              81
              (&
                (compiler_ir_types.compiler-ir-phi-input-seq-prepend
                  (I64 5)
                  82
                  (& (compiler_ir_types.compiler-ir-phi-input-seq-empty)))))))
        (I64))]
    [(= index 12)
      (compiler_ir_types.ir-instr-spmd-call-with-origin
        0
        (Avx2)
        4
        (Var 10)
        (compiler-ir-smoke-operand-extra-spmd-args)
        (Value 12 (Varying) (I64))
        (compiler-ir-smoke-operand-origin))]
    [(= index 13) (compiler_ir_types.ir-binop 1 (Add) (Var 60) (Var 60) (I64))]
    [(= index 14)
      (compiler_ir_types.ir-instr-vector-bin-op
        1
        (Add)
        (Var 61)
        (Var 61)
        4
        (I64))]
    [(= index 15)
      (compiler_ir_types.ir-binop 1 (Add) (GlobalAddr 306) (I64 4) (I64))]
    [(= index 16) (StoreOwned (GlobalAddr 307) (Function 308) (I64))]
    [(= index 17) (compiler_ir_types.ir-gep 1 (Function 309) (I64 3) (I64))]
    [(= index 18) (AddrOf 1 65 2 (I64))]
    [(= index 19)
      (compiler_ir_types.ir-instr-vector-convert
        1
        (Var 66)
        (No)
        1
        4
        (Bool)
        (Bool))]
    [else (Jump 0)]))

(define (compiler-ir-smoke-operand-extra-uses-expect [index : i64]) : String
  (cond
    [(= index 1) " Vv20 Mv21"]
    [(= index 2) " Vv22"]
    [(= index 3) " Vv10 Vv11 Vv12 Sv13"]
    [(= index 4) " Vv14 Vv15 Sv16"]
    [(= index 5) ""]
    [(= index 6) " Sa311"]
    [(= index 7) ""]
    [(= index 8) " Cv30"]
    [(= index 9) " Cv31 Cv32"]
    [(= index 10) " Cv33 Ca301 Ca302 Cf303 Cf304"]
    [(= index 11) " Pv40 Pa301"]
    [(= index 12) " Mv10 Cv50 Va305"]
    [(= index 13) " Sv60 Sv60"]
    [(= index 14) " Vv61 Vv61"]
    [(= index 15) " Sa306"]
    [(= index 16) " Aa307 Sf308"]
    [(= index 17) " Af309"]
    [(= index 18) ""]
    [(= index 19) " Vv66"]
    [else ""]))

(define (compiler-ir-smoke-operand-extra-var-ids-expect [index : i64]) : String
  (cond
    [(= index 1) " 20 21"]
    [(= index 2) " 22"]
    [(= index 3) " 10 11 12 13"]
    [(= index 4) " 14 15 16"]
    [(= index 5) ""]
    [(= index 6) ""]
    [(= index 7) ""]
    [(= index 8) " 30"]
    [(= index 9) " 31 32"]
    [(= index 10) " 33"]
    [(= index 11) " 40"]
    [(= index 12) " 10 50"]
    [(= index 13) " 60 60"]
    [(= index 14) " 61 61"]
    [(= index 15) ""]
    [(= index 16) ""]
    [(= index 17) ""]
    [(= index 18) ""]
    [(= index 19) " 66"]
    [else ""]))

(define (compiler-ir-smoke-operand-extra-symbols-expect [index : i64]) : String
  (cond
    [(= index 1) ""]
    [(= index 2) ""]
    [(= index 3) ""]
    [(= index 4) ""]
    [(= index 5) ""]
    [(= index 6) " Sa311"]
    [(= index 7) ""]
    [(= index 8) ""]
    [(= index 9) ""]
    [(= index 10) " Ca301 Ca302 Cf303 Cf304"]
    [(= index 11) " Pa301"]
    [(= index 12) " Va305"]
    [(= index 13) ""]
    [(= index 14) ""]
    [(= index 15) " Sa306"]
    [(= index 16) " Aa307 Sf308"]
    [(= index 17) " Af309"]
    [(= index 18) ""]
    [(= index 19) ""]
    [else ""]))

(define (compiler-ir-smoke-operand-use-kind-letter
  [kind : compiler_ir_types.CompilerIrUseKind]) : String
  (match kind
    [(VarUse) "v"]
    [(GlobalAddrUse) "a"]
    [(FunctionUse) "f"]
    [(NoUse) "n"]))

(define (compiler-ir-smoke-operand-use-text
  [use : compiler_ir_types.CompilerIrUse]) : String
  (str_cat.str-cat
    " "
    (compiler-ir-smoke-role-letter use.role)
    (compiler-ir-smoke-operand-use-kind-letter use.kind)
    (string.int->string use.id)))

(define (compiler-ir-smoke-operand-use-list-text
  [uses : (& uses compiler_ir_types.CompilerIrUseList)]) : String
  (let
    [text : String ""]
    (for [index (iterator.range 0 uses.len)]
      (set!
        text
        (str_cat.str-cat
          text
          (compiler-ir-smoke-operand-use-text (array-ref uses.slots index)))))
    text))

(define (compiler-ir-smoke-operand-id-list-text
  [ids : (& ids compiler_ir_types.CompilerIrIdList)]) : String
  (let
    [text : String ""]
    (for [index (iterator.range 0 ids.len)]
      (set!
        text
        (str_cat.str-cat
          text
          " "
          (string.int->string (array-ref ids.slots index)))))
    text))

(define (compiler-ir-smoke-operand-uses-rich-text
  [instr : (& instr compiler_ir_types.CompilerIrInstr)]) : String
  (let
    [uses : compiler_ir_types.CompilerIrUseList
      (compiler_ir_types.compiler-ir-use-list-new)]
    (compiler_ir_types.compiler-ir-instr-uses-into! instr (&mut uses))
    (compiler-ir-smoke-operand-use-list-text (& uses))))

(define (compiler-ir-smoke-operand-symbol-uses-rich-text
  [instr : (& instr compiler_ir_types.CompilerIrInstr)]) : String
  (let
    [uses : compiler_ir_types.CompilerIrUseList
      (compiler_ir_types.compiler-ir-use-list-new)]
    (compiler_ir_types.compiler-ir-instr-symbol-uses-into! instr (&mut uses))
    (compiler-ir-smoke-operand-use-list-text (& uses))))

(define (compiler-ir-smoke-operand-instr-var-ids-text
  [instr : (& instr compiler_ir_types.CompilerIrInstr)]) : String
  (let
    [ids : compiler_ir_types.CompilerIrIdList
      (compiler_ir_types.compiler-ir-id-list-new)]
    (compiler_ir_types.compiler-ir-instr-use-var-ids-into! instr (&mut ids))
    (compiler-ir-smoke-operand-id-list-text (& ids))))

(define (compiler-ir-smoke-operand-var-ids-from-uses
  [uses : (& uses compiler_ir_types.CompilerIrUseList)]) : String
  (let
    [text : String ""]
    (for [index (iterator.range 0 uses.len)]
      (let
        [use : compiler_ir_types.CompilerIrUse (array-ref uses.slots index)]
        (when
          (= use.kind (compiler_ir_types.CompilerIrUseKind.VarUse))
          (set! text (str_cat.str-cat text " " (string.int->string use.id))))))
    text))

(define (compiler-ir-smoke-operand-symbols-from-uses
  [uses : (& uses compiler_ir_types.CompilerIrUseList)]) : String
  (let
    [text : String ""]
    (for [index (iterator.range 0 uses.len)]
      (let
        [use : compiler_ir_types.CompilerIrUse (array-ref uses.slots index)]
        (match use.kind
          [(VarUse) unit]
          [_
            (set!
              text
              (str_cat.str-cat text (compiler-ir-smoke-operand-use-text use)))])))
    text))

(define (compiler-ir-smoke-operand-projection-ok?
  [instr : (& instr compiler_ir_types.CompilerIrInstr)]) : bool
  (let
    [uses : compiler_ir_types.CompilerIrUseList
      (compiler_ir_types.compiler-ir-use-list-new)]
    (compiler_ir_types.compiler-ir-instr-uses-into! instr (&mut uses))
    (and
      (string.eq
        (compiler-ir-smoke-operand-instr-var-ids-text instr)
        (compiler-ir-smoke-operand-var-ids-from-uses (& uses)))
      (string.eq
        (compiler-ir-smoke-operand-symbol-uses-rich-text instr)
        (compiler-ir-smoke-operand-symbols-from-uses (& uses))))))

(define (compiler-ir-smoke-operand-short-split-ok?
  [instr : (& instr compiler_ir_types.CompilerIrInstr)]) : bool
  (let
    [short : compiler_ir_types.CompilerIrShortVarUses
      (compiler_ir_types.compiler-ir-instr-short-var-uses instr)]
    (= (= short.second -3) (compiler-ir-smoke-operand-variant-complex? instr))))

(define (compiler-ir-smoke-operand-use-eq?
  [left : (& left compiler_ir_types.CompilerIrUse)]
  [right : (& right compiler_ir_types.CompilerIrUse)]) : bool
  (and (= left.role right.role) (= left.kind right.kind) (= left.id right.id)))

(define (compiler-ir-smoke-operand-rewrite-at
  [instr : (& instr compiler_ir_types.CompilerIrInstr)]
  [index : i64]
  [fresh : i64]) : compiler_ir_types.CompilerIrInstr
  (let
    [rw : compiler_ir_types.CompilerIrInstrRewrite
      (compiler_ir_types.compiler-ir-instr-rewrite-new)]
    (compiler_ir_types.compiler-ir-instr-rewrite-begin! (&mut rw) instr)
    (compiler_ir_types.compiler-ir-instr-rewrite-use!
      (&mut rw)
      index
      (Var fresh))
    (compiler_ir_types.compiler-ir-instr-rewrite-finish
      (&mut rw)
      (compiler_ir_types.clone-compiler-ir-instr instr))))

(define (compiler-ir-smoke-operand-rewrite-ok?
  [instr : (& instr compiler_ir_types.CompilerIrInstr)]) : bool
  (let
    [orig : compiler_ir_types.CompilerIrUseList
      (compiler_ir_types.compiler-ir-use-list-new)]
    (compiler_ir_types.compiler-ir-instr-uses-into! instr (&mut orig))
    (if (= orig.len 0)
      (let
        [rw : compiler_ir_types.CompilerIrInstrRewrite
          (compiler_ir_types.compiler-ir-instr-rewrite-new)]
        (compiler_ir_types.compiler-ir-instr-rewrite-begin! (&mut rw) instr)
        (let
          [rewritten : compiler_ir_types.CompilerIrInstr
            (compiler_ir_types.compiler-ir-instr-rewrite-finish
              (&mut rw)
              (compiler_ir_types.clone-compiler-ir-instr instr))]
          (compiler-ir-smoke-instr-eq? instr (& rewritten))))
      (let
        [ok : bool true]
        (for [index (iterator.range 0 orig.len)]
          (when
            ok
            (let
              [fresh : i64 (+ 9000 index)]
              [rewritten : compiler_ir_types.CompilerIrInstr
                (compiler-ir-smoke-operand-rewrite-at instr index fresh)]
              [after : compiler_ir_types.CompilerIrUseList
                (compiler_ir_types.compiler-ir-use-list-new)]
              (compiler_ir_types.compiler-ir-instr-uses-into!
                (& rewritten)
                (&mut after))
              (if (!= after.len orig.len)
                (set! ok false)
                (for [other (iterator.range 0 orig.len)]
                  (when
                    ok
                    (let
                      [before-use : compiler_ir_types.CompilerIrUse
                        (array-ref orig.slots other)]
                      [after-use : compiler_ir_types.CompilerIrUse
                        (array-ref after.slots other)]
                      (if (= other index)
                        (unless
                          (and
                            (= after-use.role before-use.role)
                            (=
                              after-use.kind
                              (compiler_ir_types.CompilerIrUseKind.VarUse))
                            (= after-use.id fresh))
                          (set! ok false))
                        (unless
                          (compiler-ir-smoke-operand-use-eq?
                            (& before-use)
                            (& after-use))
                          (set! ok false))))))))))
        ok))))

(define (compiler-ir-smoke-operand-rewrite-absent-ok?) : bool
  (let
    [vec-un : compiler_ir_types.CompilerIrInstr
      (compiler-ir-smoke-operand-rewrite-at
        (& (compiler-ir-smoke-extra-sample 2))
        0
        9000)]
    [shuffle : compiler_ir_types.CompilerIrInstr
      (compiler-ir-smoke-operand-rewrite-at
        (& (compiler-ir-smoke-extra-sample 4))
        2
        9000)]
    (and
      (match (& vec-un)
        [(VectorUnOp payload-box)
          (match (deref payload-box).mask
            [(No) true]
            [_ false])]
        [_ false])
      (match (& shuffle)
        [(VectorShuffle payload-box)
          (match (deref payload-box).selector-high
            [(No) true]
            [_ false])]
        [_ false]))))

(define (compiler-ir-smoke-operand-record-opt-use!
  [ids : (&mut ids compiler_ir_types.CompilerIrIdList)]
  [id : i64]) : unit
  (compiler_ir_types.compiler-ir-id-push! ids id))

(define (compiler-ir-smoke-operand-opt-sequence
  [instr : (& instr compiler_ir_types.CompilerIrInstr)]) : compiler_ir_types.CompilerIrIdList
  (let
    [ids : compiler_ir_types.CompilerIrIdList
      (compiler_ir_types.compiler-ir-id-list-new)]
    (opt.opt-update-instr-uses!
      instr
      compiler-ir-smoke-operand-record-opt-use!
      compiler-ir-smoke-operand-record-opt-use!
      (&mut ids))
    ids))

(define (compiler-ir-smoke-operand-opt-expected-text
  [instr : (& instr compiler_ir_types.CompilerIrInstr)]) : String
  (let
    [ids : compiler_ir_types.CompilerIrIdList
      (compiler_ir_types.compiler-ir-id-list-new)]
    (compiler_ir_types.compiler-ir-instr-use-var-ids-into! instr (&mut ids))
    (let
      [text : String (compiler-ir-smoke-operand-id-list-text (& ids))]
      (match instr
        [(AddrOf _ src _ _) (str_cat.str-cat text " " (string.int->string src))]
        [_ text]))))

(define (compiler-ir-smoke-operand-optimizer-ok?
  [instr : (& instr compiler_ir_types.CompilerIrInstr)]) : bool
  (let
    [seq : compiler_ir_types.CompilerIrIdList
      (compiler-ir-smoke-operand-opt-sequence instr)]
    [rare : compiler_ir_types.CompilerIrIdList
      (opt.opt-instr-rare-var-uses! instr)]
    [expected-var : String (compiler-ir-smoke-operand-instr-var-ids-text instr)]
    (and
      (string.eq
        (compiler-ir-smoke-operand-id-list-text (& seq))
        (compiler-ir-smoke-operand-opt-expected-text instr))
      (if (compiler-ir-smoke-operand-variant-complex? instr)
        (string.eq
          (compiler-ir-smoke-operand-id-list-text (& rare))
          expected-var)
        (string.eq (compiler-ir-smoke-operand-id-list-text (& rare)) "")))))

(define (compiler-ir-smoke-operand-push-distinct!
  [ids : (&mut ids compiler_ir_types.CompilerIrIdList)]
  [id : i64]) : unit
  (let
    [found : bool false]
    (for [index (iterator.range 0 ids.len)]
      (when (= (array-ref ids.slots index) id) (set! found true)))
    (unless found (compiler_ir_types.compiler-ir-id-push! ids id))))

(define (compiler-ir-smoke-operand-live-expected
  [instr : (& instr compiler_ir_types.CompilerIrInstr)]) : compiler_ir_types.CompilerIrIdList
  (let
    [ids : compiler_ir_types.CompilerIrIdList
      (compiler_ir_types.compiler-ir-id-list-new)]
    [src-ids : compiler_ir_types.CompilerIrIdList
      (compiler_ir_types.compiler-ir-id-list-new)]
    (compiler_ir_types.compiler-ir-instr-use-var-ids-into! instr (&mut src-ids))
    (for [index (iterator.range 0 src-ids.len)]
      (let
        [id : i64 (array-ref src-ids.slots index)]
        (when
          (>= id 0)
          (compiler-ir-smoke-operand-push-distinct! (&mut ids) id))))
    ids))

(define (compiler-ir-smoke-operand-live-set
  [ids : (& ids compiler_ir_types.CompilerIrIdList)]) : live.CompilerLiveI64Set
  (let
    [set : live.CompilerLiveI64Set (live.compiler-live-set-empty)]
    (for [index (iterator.range 0 ids.len)]
      (set! set (live.compiler-live-set-insert set (array-ref ids.slots index))))
    set))

(define (compiler-ir-smoke-operand-liveness-ok?
  [instr : (& instr compiler_ir_types.CompilerIrInstr)]) : bool
  (let
    [expected : compiler_ir_types.CompilerIrIdList
      (compiler-ir-smoke-operand-live-expected instr)]
    [count : i64 expected.len]
    [exact : (__tl_dyn-array i64) (__tl_make-array i64 count)]
    [zero : (__tl_dyn-array i64) (__tl_make-array i64 0)]
    [expected-set : live.CompilerLiveI64Set
      (compiler-ir-smoke-operand-live-set (& expected))]
    [fallback : live.CompilerLiveI64Set (live.compiler-live-instr-uses instr)]
    [ok : bool
      (live.compiler-live-set-eq?
        fallback
        (live.clone-compiler-live-i64-set (& expected-set)))]
    (let
      [n : i64 (live.compiler-live-instr-use-ids-into! instr (&mut exact))]
      (unless (= n count) (set! ok false))
      (for [index (iterator.range 0 count)]
        (unless
          (= (array-ref exact index) (array-ref expected.slots index))
          (set! ok false))))
    (let
      [n : i64 (live.compiler-live-instr-use-ids-into! instr (&mut zero))]
      (if (= count 0)
        (unless (= n 0) (set! ok false))
        (begin
          (unless (= n -1) (set! ok false))
          (when
            (= n -1)
            (unless
              (live.compiler-live-set-eq?
                (live.compiler-live-instr-uses instr)
                (live.clone-compiler-live-i64-set (& expected-set)))
              (set! ok false))))))
    (when
      (> count 0)
      (let
        [small : (__tl_dyn-array i64) (__tl_make-array i64 (- count 1))]
        [n : i64 (live.compiler-live-instr-use-ids-into! instr (&mut small))]
        (unless (= n -1) (set! ok false))
        (when
          (= n -1)
          (unless
            (live.compiler-live-set-eq?
              (live.compiler-live-instr-uses instr)
              (live.clone-compiler-live-i64-set (& expected-set)))
            (set! ok false)))))
    ok))

(define (compiler-ir-smoke-operand-variant-coverage-ok?) : bool
  (let
    [index : i64 1]
    [ok : bool true]
    (while (and ok (<= index compiler-ir-smoke-operand-sample-count))
      (let
        [instr : compiler_ir_types.CompilerIrInstr
          (compiler-ir-smoke-operand-sample index)]
        (unless
          (= (compiler-ir-smoke-operand-variant-sample-number (& instr)) index)
          (set! ok false)))
      (+= index 1))
    ok))

(define (compiler-ir-smoke-operand-extra-literals-ok?) : bool
  (let
    [index : i64 1]
    [ok : bool true]
    (while (and ok (<= index compiler-ir-smoke-extra-sample-count))
      (let
        [instr : compiler_ir_types.CompilerIrInstr
          (compiler-ir-smoke-extra-sample index)]
        (unless
          (and
            (string.eq
              (compiler-ir-smoke-operand-uses-rich-text (& instr))
              (compiler-ir-smoke-operand-extra-uses-expect index))
            (string.eq
              (compiler-ir-smoke-operand-instr-var-ids-text (& instr))
              (compiler-ir-smoke-operand-extra-var-ids-expect index))
            (string.eq
              (compiler-ir-smoke-operand-symbol-uses-rich-text (& instr))
              (compiler-ir-smoke-operand-extra-symbols-expect index)))
          (set! ok false)))
      (+= index 1))
    ok))

(define (compiler-ir-smoke-operand-all-projections-ok?) : bool
  (let
    [index : i64 1]
    [ok : bool true]
    (while (and ok (<= index compiler-ir-smoke-operand-sample-count))
      (let
        [instr : compiler_ir_types.CompilerIrInstr
          (compiler-ir-smoke-operand-sample index)]
        (unless
          (compiler-ir-smoke-operand-projection-ok? (& instr))
          (set! ok false)))
      (+= index 1))
    (set! index 1)
    (while (and ok (<= index compiler-ir-smoke-extra-sample-count))
      (let
        [instr : compiler_ir_types.CompilerIrInstr
          (compiler-ir-smoke-extra-sample index)]
        (unless
          (compiler-ir-smoke-operand-projection-ok? (& instr))
          (set! ok false)))
      (+= index 1))
    ok))

(define (compiler-ir-smoke-operand-short-split-all-ok?) : bool
  (let
    [index : i64 1]
    [ok : bool true]
    (while (and ok (<= index compiler-ir-smoke-operand-sample-count))
      (let
        [instr : compiler_ir_types.CompilerIrInstr
          (compiler-ir-smoke-operand-sample index)]
        (unless
          (compiler-ir-smoke-operand-short-split-ok? (& instr))
          (set! ok false)))
      (+= index 1))
    (set! index 1)
    (while (and ok (<= index compiler-ir-smoke-extra-sample-count))
      (let
        [instr : compiler_ir_types.CompilerIrInstr
          (compiler-ir-smoke-extra-sample index)]
        (unless
          (compiler-ir-smoke-operand-short-split-ok? (& instr))
          (set! ok false)))
      (+= index 1))
    ok))

(define (compiler-ir-smoke-operand-rewrite-all-ok?) : bool
  (let
    [index : i64 1]
    [ok : bool true]
    (while (and ok (<= index compiler-ir-smoke-operand-sample-count))
      (let
        [instr : compiler_ir_types.CompilerIrInstr
          (compiler-ir-smoke-operand-sample index)]
        (unless
          (compiler-ir-smoke-operand-rewrite-ok? (& instr))
          (set! ok false)))
      (+= index 1))
    (set! index 1)
    (while (and ok (<= index compiler-ir-smoke-extra-sample-count))
      (let
        [instr : compiler_ir_types.CompilerIrInstr
          (compiler-ir-smoke-extra-sample index)]
        (unless
          (compiler-ir-smoke-operand-rewrite-ok? (& instr))
          (set! ok false)))
      (+= index 1))
    (when
      ok
      (unless (compiler-ir-smoke-operand-rewrite-absent-ok?) (set! ok false)))
    ok))

(define (compiler-ir-smoke-operand-optimizer-all-ok?) : bool
  (let
    [index : i64 1]
    [ok : bool true]
    (while (and ok (<= index compiler-ir-smoke-operand-sample-count))
      (let
        [instr : compiler_ir_types.CompilerIrInstr
          (compiler-ir-smoke-operand-sample index)]
        (unless
          (compiler-ir-smoke-operand-optimizer-ok? (& instr))
          (set! ok false)))
      (+= index 1))
    (set! index 1)
    (while (and ok (<= index compiler-ir-smoke-extra-sample-count))
      (let
        [instr : compiler_ir_types.CompilerIrInstr
          (compiler-ir-smoke-extra-sample index)]
        (unless
          (compiler-ir-smoke-operand-optimizer-ok? (& instr))
          (set! ok false)))
      (+= index 1))
    ok))

(define (compiler-ir-smoke-operand-liveness-all-ok?) : bool
  (let
    [index : i64 1]
    [ok : bool true]
    (while (and ok (<= index compiler-ir-smoke-operand-sample-count))
      (let
        [instr : compiler_ir_types.CompilerIrInstr
          (compiler-ir-smoke-operand-sample index)]
        (unless
          (compiler-ir-smoke-operand-liveness-ok? (& instr))
          (set! ok false)))
      (+= index 1))
    (set! index 1)
    (while (and ok (<= index compiler-ir-smoke-extra-sample-count))
      (let
        [instr : compiler_ir_types.CompilerIrInstr
          (compiler-ir-smoke-extra-sample index)]
        (unless
          (compiler-ir-smoke-operand-liveness-ok? (& instr))
          (set! ok false)))
      (+= index 1))
    ok))

;; Dense index of a symbol this table minted, for callers keeping a side table;
;; malformed, foreign-domain and unallocated ids fail closed.
(define (compiler-ir-symbol-slot [symbol : i64]) : i64
  (if (compiler_ir_types.compiler-ir-symbol-owned? symbol)
    (compiler_ir_types.compiler-ir-symbol-slot-unchecked symbol)
    -1))

(define (compiler-ir-instr-seq-return?
  [instrs : (& compiler_ir_types.CompilerIrInstrSeq)]
  [index : i64]) : bool
  (match (& (array-ref instrs.slots index))
    [(Return _) true]
    [_ false]))

(define (compiler-ir-function-abi [func : compiler_ir_types.CompilerIrFunction]) : compiler_ir_types.CompilerIrFunctionAbi
  (match func
    [(Function _ _ _ _ _ function-abi _)
      (compiler_ir_types.clone-compiler-ir-function-abi (& function-abi))]))

(defenum CompilerIrMaybeDescriptorPairKind
  (No)
  (Some compiler_ir_types.CompilerIrDescriptorPairKind))

(define (compiler-ir-descriptor-pair-kind-for-handle-type [ty : ast.AstType]) : CompilerIrMaybeDescriptorPairKind
  (match ty
    [(String) (Some (OwnedString))]
    [(DynArray elem) (Some (DynamicArray elem))]
    [_ (No)]))

(define (compiler-ir-switch-case-seq-empty) : compiler_ir_types.CompilerIrSwitchCaseSeq
  (compiler_ir_types.compiler-ir-switch-case-seq-of
    (__tl_make-array compiler_ir_types.CompilerIrSwitchCase 0)
    0))

(define (compiler-ir-instr-seq-rewrite!
  [instrs : (&mut compiler_ir_types.CompilerIrInstrSeq)]
  [rewrite
    : (-> compiler_ir_types.CompilerIrInstr compiler_ir_types.CompilerIrInstr)]) : unit
  (let
    [count : i64 instrs.len]
    (for [index (iterator.range 0 count)]
      (compiler_ir_types.compiler-ir-instr-seq-set!
        instrs
        index
        (rewrite (compiler_ir_types.compiler-ir-instr-seq-take! instrs index))))))

(define (compiler-ir-instr-seq-compact!
  [instrs : (&mut instrs compiler_ir_types.CompilerIrInstrSeq)]
  [keep? : (-> compiler_ir_types.CompilerIrInstr bool)]) : unit
  (let
    [write : i64 0]
    [count : i64 instrs.len]
    (for [read (iterator.range 0 count)]
      (when
        (keep?
          (compiler_ir_types.clone-compiler-ir-instr
            (& (array-ref instrs.slots read))))
        (if (not (= write read))
          (set!
            (array-ref instrs.slots write)
            (compiler_ir_types.clone-compiler-ir-instr
              (& (array-ref instrs.slots read))))
          unit)
        (+= write 1)))
    (set! instrs.len write)))

(define (compiler-ir-value-var-eq?
  [value : (& compiler_ir_types.CompilerIrValue)]
  [want : i64]) : bool
  (match value
    [(Var id) (= id want)]
    [_ false]))

(define (compiler-ir-access-is?
  [instr : compiler_ir_types.CompilerIrInstr]
  [effect : compiler_ir_types.CompilerIrMemAccess]) : bool
  (compiler-ir-smoke-access-eq?
    (compiler_ir_types.compiler-ir-instr-mem-access (& instr))
    effect))

(define (compiler-ir-instruction-effects-ok?) : bool
  (and
    (compiler-ir-access-is? (Mov 0 (I64 1) (I64)) None)
    (compiler-ir-access-is? (AddrOf 1 0 1 (I64)) None)
    (compiler-ir-access-is? (Lend 1 (Var 0) (I64)) None)
    (compiler-ir-access-is?
      (compiler_ir_types.ir-gep 2 (Var 1) (I64 0) (I64))
      None)
    (compiler-ir-access-is?
      (compiler_ir_types.ir-cast 3 (Var 2) (I64) (I32))
      None)
    (compiler-ir-access-is?
      (compiler_ir_types.ir-binop 4 (Add) (Var 2) (I64 1) (I64))
      None)
    (compiler-ir-access-is? (UnOp 5 (Neg) (Var 4) (I64)) None)
    (compiler-ir-access-is?
      (Phi
        6
        (compiler_ir_types.compiler-ir-phi-input-seq-prepend
          (I64 1)
          (compiler_ir_types.compiler-ir-label "entry")
          (& (compiler_ir_types.compiler-ir-phi-input-seq-empty)))
        (I64))
      None)
    (compiler-ir-access-is? (Load 7 (Var 1) (I64)) Read)
    (compiler-ir-access-is? (StorePtr (Var 1) (I64 2) (I64)) (Write (Pointer)))
    (compiler-ir-access-is? (CopyBytes (Var 1) (Var 2) 16) (Write (Pointer)))
    (compiler-ir-access-is?
      (Store (compiler_ir_types.compiler-ir-test-symbol "global") (I64 3) (I64))
      (Write (Cell (compiler_ir_types.compiler-ir-test-symbol "global"))))
    (compiler-ir-access-is?
      (compiler_ir_types.ir-call
        9
        cbi.compiler-builtin-id-tl-region-mark
        (Nil)
        (I64))
      Call)
    (compiler-ir-access-is?
      (compiler_ir_types.ir-call
        9
        cbi.compiler-builtin-id-tl-oob-abort
        (Nil)
        (Unit))
      Exit)
    (compiler-ir-access-is?
      (compiler_ir_types.ir-call
        9
        (compiler_ir_types.compiler-ir-test-symbol "die")
        (Nil)
        (Never))
      Exit)
    (compiler-ir-access-is? (CpuId 10 (I64 1) (I64 0) 0) Barrier)
    (compiler-ir-access-is? (Xgetbv 11 (I64 0)) Barrier)
    (compiler-ir-access-is?
      (BoundsCheck
        (Var 0)
        (Var 1)
        (compiler_ir_types.compiler-ir-label "bounds_ok"))
      Exit)
    (compiler-ir-access-is?
      (TailCall
        (compiler_ir_types.compiler-ir-test-symbol "fact_loop")
        (compiler_ir_types.compiler-ir-call-args-two (Var 3) (I64 1))
        (I64))
      Call)
    (compiler-ir-access-is?
      (TailCallIndirect
        (Var 2)
        (compiler_ir_types.compiler-ir-call-args-two (Var 3) (I64 1))
        (compiler_ir_types.ir-type-pack (ast.AstType.Func 11 22)))
      Call)
    (compiler-ir-access-is?
      (Jump (compiler_ir_types.compiler-ir-label "done"))
      Exit)
    (compiler-ir-access-is?
      (Branch
        (Bool true)
        (compiler_ir_types.compiler-ir-label "then")
        (compiler_ir_types.compiler-ir-label "else"))
      Exit)
    (compiler-ir-access-is?
      (Switch
        (Var 0)
        1
        (compiler_ir_types.compiler-ir-switch-case-seq2
          (Case 1 (compiler_ir_types.compiler-ir-label "one"))
          (Case 2 (compiler_ir_types.compiler-ir-label "two")))
        (compiler_ir_types.compiler-ir-label "default")
        (compiler_ir_types.ir-type-pack (I64)))
      Exit)
    (compiler-ir-access-is? (Return (Some (I64 0))) Exit)))

(define (compiler-ir-vector-mask-effects-ok?) : bool
  (and
    (compiler-ir-access-is? (LaneId 20 4 (I64)) None)
    (compiler-ir-access-is? (Splat 21 (Var 0) 4 (I64)) None)
    (compiler-ir-access-is?
      (compiler_ir_types.ir-instr-vector-bin-op
        22
        (Add)
        (Var 20)
        (Var 21)
        4
        (I64))
      None)
    (compiler-ir-access-is?
      (compiler_ir_types.ir-instr-vector-prefix
        32
        (Sum)
        (Var 22)
        (I64 0)
        4
        (I64))
      None)
    (compiler-ir-access-is?
      (compiler_ir_types.ir-vector-reduce 23 (Sum) (Var 22) 4 (I64))
      None)
    (compiler-ir-access-is?
      (compiler_ir_types.ir-instr-vector-compare
        24
        (Lt)
        (Var 20)
        (Var 21)
        4
        (I64))
      None)
    (compiler-ir-access-is? (MaskBinOp 25 (And) (Var 24) (Var 24) 4) None)
    (compiler-ir-access-is? (MaskNot 26 (Var 25) 4) None)
    (compiler-ir-access-is? (MaskReduce 27 (Any) (Var 26) 4) None)
    (compiler-ir-access-is?
      (compiler_ir_types.ir-instr-select 28 (Var 24) (Var 20) (Var 21) 4 (I64))
      None)
    (compiler-ir-access-is? (TailMask 29 (Var 0) (Var 1) 4) None)
    (compiler-ir-access-is?
      (compiler_ir_types.ir-vector-load 30 (Var 2) (Var 0) 4 (I64))
      Read)
    (compiler-ir-access-is?
      (compiler_ir_types.ir-instr-predicated-load
        31
        (Var 2)
        (Var 0)
        (Var 29)
        4
        (I64))
      Read)
    (compiler-ir-access-is?
      (compiler_ir_types.ir-instr-vector-store (Var 2) (Var 0) (Var 22) 4 (I64))
      (Write (Pointer)))
    (compiler-ir-access-is?
      (compiler_ir_types.ir-instr-predicated-store
        (Var 2)
        (Var 0)
        (Var 22)
        (Var 29)
        4
        (I64))
      (Write (Pointer)))))

;; Fault rows (#7274). The exhaustive matches already force a row for a new
;; instruction or operator; these tables pin what each row says, one letter per
;; entry: N none, O operands, K check, C call. The instruction table follows
;; `compiler-ir-smoke-operand-sample` 1..`compiler-ir-smoke-operand-sample-count`;
;; the operator table follows the `CompilerIrBinOp` declaration order.
(define (compiler-ir-smoke-fault-letter
  [fault : compiler_ir_types.CompilerIrFault]) : String
  (match fault
    [(None) "N"]
    [(Operands) "O"]
    [(Check) "K"]
    [(Call) "C"]))

(define (compiler-ir-smoke-instr-fault-rows) : String
  (let
    [out : String ""]
    (for [index (iterator.range 1 (+ compiler-ir-smoke-operand-sample-count 1))]
      (set!
        out
        (str_cat.str-cat
          out
          (compiler-ir-smoke-fault-letter
            (compiler_ir_types.compiler-ir-instr-fault
              (& (compiler-ir-smoke-operand-sample index)))))))
    out))

(define (compiler-ir-smoke-binop-fault-rows) : String
  (let
    [i64-ty : ast.AstType (I64)]
    [ops : (Array compiler_ir_types.CompilerIrBinOp 22)
      (array
        (compiler_ir_types.CompilerIrBinOp.Add)
        (compiler_ir_types.CompilerIrBinOp.Sub)
        (compiler_ir_types.CompilerIrBinOp.Mul)
        (compiler_ir_types.CompilerIrBinOp.Div)
        (compiler_ir_types.CompilerIrBinOp.Mod)
        (compiler_ir_types.CompilerIrBinOp.SafeDiv)
        (compiler_ir_types.CompilerIrBinOp.SafeMod)
        (compiler_ir_types.CompilerIrBinOp.Eq)
        (compiler_ir_types.CompilerIrBinOp.Ne)
        (compiler_ir_types.CompilerIrBinOp.Lt)
        (compiler_ir_types.CompilerIrBinOp.Le)
        (compiler_ir_types.CompilerIrBinOp.Gt)
        (compiler_ir_types.CompilerIrBinOp.Ge)
        (compiler_ir_types.CompilerIrBinOp.BitTestEq)
        (compiler_ir_types.CompilerIrBinOp.BitTestNe)
        (compiler_ir_types.CompilerIrBinOp.And)
        (compiler_ir_types.CompilerIrBinOp.Or)
        (compiler_ir_types.CompilerIrBinOp.BitAnd)
        (compiler_ir_types.CompilerIrBinOp.BitOr)
        (compiler_ir_types.CompilerIrBinOp.BitXor)
        (compiler_ir_types.compiler-ir-binop-shl (& i64-ty))
        (compiler_ir_types.compiler-ir-binop-shr (& i64-ty)))]
    [out : String ""]
    (for [index (iterator.range 0 22)]
      (set!
        out
        (str_cat.str-cat
          out
          (compiler-ir-smoke-fault-letter
            (compiler_ir_types.compiler-ir-binop-fault
              (& (array-ref ops index)))))))
    out))

(define (compiler-ir-fault-rows-ok?) : bool
  (and
    (string.eq
      (compiler-ir-smoke-instr-fault-rows)
      "NNNNNNNNKNNNNNNNNNNNNNNNNNNNKNNNNNNCCCCCCCCNNNNNNNNCNNNNN")
    (string.eq (compiler-ir-smoke-binop-fault-rows) "NNNOOOONNNNNNNNNNNNNOO")
    ;; A vector operator carries the scalar operator's row.
    (string.eq
      (compiler-ir-smoke-fault-letter
        (compiler_ir_types.compiler-ir-instr-fault
          (&
            (compiler_ir_types.ir-instr-vector-bin-op
              1
              (Div)
              (Var 10)
              (Var 11)
              4
              (I64)))))
      "O")
    (compiler_ir_types.compiler-ir-binop-may-fault? (& (Mod)))
    (compiler_ir_types.compiler-ir-binop-may-fault? (& (SafeMod)))
    (not (compiler_ir_types.compiler-ir-binop-may-fault? (& (Mul))))))

(define (compiler-ir-effect-predicates-ok?) : bool
  (and
    (not
      (compiler_ir_types.compiler-ir-instr-may-write? (& (Mov 0 (I64 1) (I64)))))
    (not
      (compiler_ir_types.compiler-ir-instr-may-write?
        (& (Load 7 (Var 1) (I64)))))
    (compiler_ir_types.compiler-ir-instr-may-write? (& (Xgetbv 11 (I64 0))))
    (not (compiler_ir_types.compiler-ir-instr-may-write? (& (Return (No)))))
    (compiler_ir_types.compiler-ir-instr-may-write?
      (& (StorePtr (Var 1) (I64 2) (I64))))
    (compiler_ir_types.compiler-ir-instr-may-write?
      (&
        (compiler_ir_types.ir-call
          9
          (compiler_ir_types.compiler-ir-test-symbol "f")
          (Nil)
          (I64))))))

(define (compiler-ir-renders-as?
  [instr : compiler_ir_types.CompilerIrInstr]
  [want : String]) : bool
  (string.eq
    (compiler_ir_types.compiler-ir-instr-render
      (cis.InternStructuralSessionHandle 0)
      (ast.ast-node-pool-reader-type-segment-bases)
      (& instr))
    want))

(define (compiler-ir-display-op-names-ok?) : bool
  (and
    (compiler-ir-renders-as?
      (compiler_ir_types.ir-vector-reduce 8 Sum (Var 2) 4 (I64))
      "  %8 = vector_reduce_sum %2 lanes 4 : i64")
    (compiler-ir-renders-as?
      (compiler_ir_types.ir-vector-reduce 8 Min (Var 2) 4 (I64))
      "  %8 = vector_reduce_min %2 lanes 4 : i64")
    (compiler-ir-renders-as?
      (compiler_ir_types.ir-vector-reduce 8 Max (Var 2) 4 (I64))
      "  %8 = vector_reduce_max %2 lanes 4 : i64")
    (compiler-ir-renders-as?
      (compiler_ir_types.ir-vector-reduce 8 LastLane (Var 2) 4 (I64))
      "  %8 = vector_reduce_last_lane %2 lanes 4 : i64")
    (compiler-ir-renders-as?
      (compiler_ir_types.ir-instr-vector-prefix 42 Sum (Var 7) (Var 9) 4 (I64))
      "  %42 = vector_prefix_sum %7, carry %9 lanes 4 : i64")
    (compiler-ir-renders-as?
      (compiler_ir_types.ir-instr-vector-prefix
        42
        SplatLast
        (Var 7)
        Unit
        4
        (I64))
      "  %42 = vector_prefix_splat_last %7, carry unit lanes 4 : i64")
    (compiler-ir-renders-as?
      (compiler_ir_types.ir-instr-vector-prefix 42 Max (Var 7) (Var 9) 4 (I64))
      "  %42 = vector_prefix_max %7, carry %9 lanes 4 : i64")
    (compiler-ir-renders-as?
      (compiler_ir_types.ir-instr-vector-prefix 42 All (Var 7) (Var 9) 4 (I64))
      "  %42 = vector_prefix_all %7, carry %9 lanes 4 : i64")
    (compiler-ir-renders-as?
      (compiler_ir_types.ir-instr-vector-prefix 42 Any (Var 7) (Var 9) 4 (I64))
      "  %42 = vector_prefix_any %7, carry %9 lanes 4 : i64")
    (compiler-ir-renders-as?
      (MaskReduce 9 All (Var 5) 4)
      "  %9 = mask_reduce_all %5 lanes 4")
    (compiler-ir-renders-as?
      (MaskBinOp 4 And (Var 3) (Var 3) 4)
      "  %4 = mask_and %3, %3 lanes 4")))

(define (compiler-ir-display-instrs-ok?) : bool
  (and
    (compiler-ir-renders-as? (LaneId 0 4 (I64)) "  %0 = lane_id 4 : i64")
    (compiler-ir-renders-as?
      (Splat 1 (I64 7) 4 (I64))
      "  %1 = splat 7 lanes 4 : i64")
    (compiler-ir-renders-as?
      (compiler_ir_types.ir-instr-vector-bin-op 2 (Add) (Var 0) (Var 1) 4 (I64))
      "  %2 = vector_add %0, %1 lanes 4 : i64")
    (compiler-ir-renders-as?
      (compiler_ir_types.ir-vector-reduce 8 (Sum) (Var 2) 4 (I64))
      "  %8 = vector_reduce_sum %2 lanes 4 : i64")
    (compiler-ir-renders-as?
      (compiler_ir_types.ir-instr-vector-compare 3 (Lt) (Var 0) (Var 1) 4 (I64))
      "  %3 = vector_compare_lt %0, %1 lanes 4 : i64")
    (compiler-ir-renders-as?
      (MaskBinOp 4 (Or) (Var 3) (Var 3) 4)
      "  %4 = mask_or %3, %3 lanes 4")
    (compiler-ir-renders-as? (MaskNot 5 (Var 4) 4) "  %5 = mask_not %4 lanes 4")
    (compiler-ir-renders-as?
      (compiler_ir_types.ir-instr-vector-convert
        5
        (Var 4)
        (Some (Var 3))
        0
        8
        (I64)
        (I32))
      "  %5 = vector_convert %4, %3 lanes 8 : i64 to i32")
    (compiler-ir-renders-as?
      (compiler_ir_types.ir-instr-vector-convert
        5
        (Var 4)
        (No)
        1
        4
        (Bool)
        (Bool))
      "  %5 = vector_convert %4 half 1 lanes 4 : bool to bool")
    (compiler-ir-renders-as?
      (MaskReduce 9 (Any) (Var 5) 4)
      "  %9 = mask_reduce_any %5 lanes 4")
    (compiler-ir-renders-as?
      (compiler_ir_types.ir-instr-select 6 (Var 5) (Var 2) (Var 1) 4 (I64))
      "  %6 = select %5, %2, %1 lanes 4 : i64")
    (compiler-ir-renders-as?
      (compiler_ir_types.ir-vector-load 7 (Var 10) (Var 11) 4 (I64))
      "  %7 = vector_load %10, %11 lanes 4 : i64")
    (compiler-ir-renders-as?
      (compiler_ir_types.ir-instr-vector-store
        (Var 12)
        (Var 11)
        (Var 6)
        4
        (I64))
      "  vector_store %12, %11, %6 lanes 4 : i64")
    (compiler-ir-renders-as?
      (compiler_ir_types.ir-instr-predicated-store
        (Var 12)
        (Var 11)
        (Var 6)
        (Var 5)
        4
        (I64))
      "  predicated_store %12, %11, %6 mask %5 lanes 4 : i64")
    (compiler-ir-renders-as?
      (compiler_ir_types.ir-instr-predicated-load
        10
        (Var 12)
        (Var 11)
        (Var 5)
        4
        (I64))
      "  %10 = predicated_load %12, %11 mask %5 lanes 4 : i64")))

(define (compiler-ir-vector-prefix-display-clone-ok?) : bool
  (let
    [instr : compiler_ir_types.CompilerIrInstr
      (compiler_ir_types.ir-instr-vector-prefix
        42
        (Min)
        (Var 7)
        (Var 9)
        4
        (I64))]
    [pools : ast.AstNodePoolContext (ast.ast-node-pool-reader-context-current)]
    [cloned : compiler_ir_types.CompilerIrInstr
      (compiler_ir_types.compiler-ir-clone-instr
        pools
        (compiler_ir_types.clone-compiler-ir-instr (& instr)))]
    (and
      (string.eq
        (compiler_ir_types.compiler-ir-instr-render
          (cis.InternStructuralSessionHandle 0)
          (ast.ast-node-pool-reader-type-segment-bases)
          (& instr))
        "  %42 = vector_prefix_min %7, carry %9 lanes 4 : i64")
      (compiler-ir-access-is? instr None)
      (match cloned
        [(VectorPrefix payload-box)
          (let
            [dst (deref payload-box).dst]
            [op (& (deref payload-box).op)]
            [src (& (deref payload-box).src)]
            [carry (& (deref payload-box).carry)]
            [lanes (deref payload-box).lanes]
            [ty (& (deref payload-box).ty)]
            (and
              (= dst 42)
              (match op
                [(Min) true]
                [_ false])
              (compiler-ir-value-var-eq? src 7)
              (compiler-ir-value-var-eq? carry 9)
              (= lanes 4)
              (match ty
                [(I64) true]
                [_ false])))]
        [_ false]))))

(define (compiler-ir-display-tail-mask-ok?) : bool
  (let
    [instr : compiler_ir_types.CompilerIrInstr (TailMask 9 (Var 1) (Var 2) 8)]
    (and
      (compiler-ir-renders-as?
        (compiler_ir_types.clone-compiler-ir-instr (& instr))
        "  %9 = tail_mask %1, %2 lanes 8")
      (compiler-ir-access-is?
        (compiler_ir_types.clone-compiler-ir-instr (& instr))
        None)
      (match instr
        [(TailMask dst index len lanes)
          (and
            (= dst 9)
            (compiler-ir-value-var-eq? index 1)
            (compiler-ir-value-var-eq? len 2)
            (= lanes 8))]
        [_ false]))))

(define (compiler-ir-display-self-test-ok?) : bool
  (and
    (compiler-ir-display-op-names-ok?)
    (compiler-ir-display-instrs-ok?)
    (compiler-ir-vector-prefix-display-clone-ok?)
    (compiler-ir-display-tail-mask-ok?)))

(define (compiler-ir-tail-call-render-ok?) : bool
  (string.eq
    (compiler_ir_types.compiler-ir-instr-render
      (cis.InternStructuralSessionHandle 0)
      (ast.ast-node-pool-reader-type-segment-bases)
      (&
        (TailCall
          (compiler_ir_types.compiler-ir-test-symbol "fact_loop")
          (compiler_ir_types.compiler-ir-call-args-two (Var 3) (I64 1))
          (I64))))
    "  tailcall fact_loop(%3, 1) : i64"))

(define (compiler-ir-switch-render-ok?) : bool
  (let
    [cases : compiler_ir_types.CompilerIrSwitchCaseSeq
      (compiler_ir_types.compiler-ir-switch-case-seq2
        (Case 4 (compiler_ir_types.compiler-ir-label "four"))
        (Case 5 (compiler_ir_types.compiler-ir-label "five")))]
    [instr : compiler_ir_types.CompilerIrInstr
      (Switch
        (Var 9)
        4
        cases
        (compiler_ir_types.compiler-ir-label "other")
        (compiler_ir_types.ir-type-pack (I64)))]
    (compiler-ir-renders-as?
      instr
      "  switch %9 base 4 [4:four, 5:five] default other : i64")))

;; Span entries are flat records: an array slot holds exactly the fields, with
;; no outer variant tag (a function entry 32 bytes, an instruction entry 48).
(define (compiler-ir-source-spans-entry-strides-pinned?) : bool
  (let
    [entries : (__tl_dyn-array compiler_ir_types.CompilerSourceSpansEntry)
      (__tl_make-array compiler_ir_types.CompilerSourceSpansEntry 2)]
    [instr-entries : (__tl_dyn-array
      compiler_ir_types.CompilerSourceSpansInstrEntry)
      (__tl_make-array compiler_ir_types.CompilerSourceSpansInstrEntry 2)]
    (and
      (=
        (-
          (unsafe
            (ptr->int (ptr-offset (__tl_array-data entries) 1)))
          (unsafe
            (ptr->int (__tl_array-data entries))))
        32)
      (=
        (-
          (unsafe
            (ptr->int (ptr-offset (__tl_array-data instr-entries) 1)))
          (unsafe
            (ptr->int (__tl_array-data instr-entries))))
        48))))

(define (compiler-ir-source-spans-entry-list-ok?) : bool
  (let
    [span1 : ast.AstSourceSpan (ast.ast-source-span 1 2 1 3)]
    [span2 : ast.AstSourceSpan (ast.ast-source-span 4 5 4 8)]
    [span3 : ast.AstSourceSpan (ast.ast-source-span 7 8 7 12)]
    [first : compiler_ir_types.CompilerIrSymbolId
      (compiler_ir_types.compiler-ir-symbol-typed-id
        (ci.intern-generated-canonical-name "first"))]
    [second : compiler_ir_types.CompilerIrSymbolId
      (compiler_ir_types.compiler-ir-symbol-typed-id
        (ci.intern-generated-canonical-name "second"))]
    [one : compiler_ir_types.CompilerIrSymbolId
      (compiler_ir_types.compiler-ir-symbol-typed-id
        (ci.intern-generated-canonical-name "one"))]
    [two : compiler_ir_types.CompilerIrSymbolId
      (compiler_ir_types.compiler-ir-symbol-typed-id
        (ci.intern-generated-canonical-name "two"))]
    [same : compiler_ir_types.CompilerIrSymbolId
      (compiler_ir_types.compiler-ir-symbol-typed-id
        (ci.intern-generated-canonical-name "same"))]
    [source-provenance : compiler_ir_types.CompilerIrSymbolId
      (compiler_ir_types.compiler-ir-symbol-typed-id
        (ci.intern-source-slice "span-same-provenance" 0 20))]
    [generated-provenance : compiler_ir_types.CompilerIrSymbolId
      (compiler_ir_types.compiler-ir-symbol-typed-id
        (ci.intern-generated-name "span-same-provenance"))]
    [grow : compiler_ir_types.CompilerIrSymbolId
      (compiler_ir_types.compiler-ir-symbol-typed-id
        (ci.intern-generated-canonical-name "grow"))]
    [entries : compiler_ir_types.CompilerSourceSpansEntryList
      (compiler_ir_types.compiler-source-spans-entry-list-append
        (compiler_ir_types.compiler-source-spans-entry-list-append
          (compiler_ir_types.compiler-source-spans-entry-list-empty)
          (compiler_ir_types.CompilerSourceSpansEntry first 0 span1))
        (compiler_ir_types.CompilerSourceSpansEntry second 0 span2))]
    [spans : compiler_ir_types.CompilerSourceSpans
      (compiler_ir_types.compiler-source-spans-insert
        (compiler_ir_types.compiler-source-spans-insert
          (compiler_ir_types.compiler-source-spans-empty)
          one
          span1)
        two
        span2)]
    [shadowed : compiler_ir_types.CompilerSourceSpans
      (compiler_ir_types.compiler-source-spans-insert
        (compiler_ir_types.compiler-source-spans-insert
          (compiler_ir_types.compiler-source-spans-empty)
          same
          span1)
        same
        span3)]
    [same-spelling : compiler_ir_types.CompilerSourceSpans
      (compiler_ir_types.compiler-source-spans-insert
        (compiler_ir_types.compiler-source-spans-insert
          (compiler_ir_types.compiler-source-spans-empty)
          source-provenance
          span1)
        generated-provenance
        span2)]
    [instr : compiler_ir_types.CompilerIrInstr (Mov 9 (I64 1) (I64))]
    [instr-function : compiler_ir_types.CompilerIrSymbolId one]
    [instr-spans : compiler_ir_types.CompilerSourceSpans
      (compiler_ir_types.compiler-source-spans-insert-instr
        (compiler_ir_types.compiler-source-spans-insert-instr
          (compiler_ir_types.compiler-source-spans-empty)
          instr-function
          (& instr)
          span1)
        instr-function
        (& instr)
        span3)]
    [provenance-instr-spans : compiler_ir_types.CompilerSourceSpans
      (compiler_ir_types.compiler-source-spans-insert-instr
        (compiler_ir_types.compiler-source-spans-insert-instr
          (compiler_ir_types.compiler-source-spans-empty)
          source-provenance
          (& instr)
          span1)
        generated-provenance
        (& instr)
        span2)]
    [grown-entries : compiler_ir_types.CompilerSourceSpansEntryList
      (compiler_ir_types.compiler-source-spans-entry-list-empty)]
    [grown-instr-spans : compiler_ir_types.CompilerSourceSpans
      (compiler_ir_types.compiler-source-spans-empty)]
    (for [i (iterator.range 0 6)]
      (set!
        grown-entries
        (compiler_ir_types.compiler-source-spans-entry-list-append
          grown-entries
          (compiler_ir_types.CompilerSourceSpansEntry
            grow
            0
            (if (= i 5)
              span3
              span1))))
      (set!
        grown-instr-spans
        (compiler_ir_types.compiler-source-spans-insert-instr
          grown-instr-spans
          instr-function
          (& instr)
          (if (= i 5)
            span3
            span1))))
    (and
      (= (compiler_ir_types.compiler-source-spans-entry-list-count entries) 2)
      (= (compiler_ir_types.compiler-source-spans-count (& spans)) 2)
      (=
        (compiler_ir_types.compiler-source-spans-entry-list-count grown-entries)
        6)
      (= (array-length grown-entries.slots) 8)
      (match (& grown-instr-spans)
        [(Spans _ grown-instr-entries grown-instr-count _)
          (and
            (= grown-instr-count 6)
            (= grown-instr-entries.len 6)
            (= (array-length grown-instr-entries.slots) 8))])
      (match (compiler_ir_types.compiler-source-spans-entry-array-lookup-location
        (& entries.slots)
        (- entries.len 1)
        second)
        [(Some (fields [found span]))
          (and
            (= (ast.ast-source-span-start-line found) 4)
            (= (ast.ast-source-span-end-col found) 8))]
        [(No) false])
      (match (compiler_ir_types.compiler-source-spans-entry-array-lookup-location
        (& grown-entries.slots)
        (- grown-entries.len 1)
        grow)
        [(Some (fields [found span]))
          (and
            (= (ast.ast-source-span-start-line found) 7)
            (= (ast.ast-source-span-end-col found) 12))]
        [(No) false])
      (match (compiler_ir_types.compiler-source-spans-lookup-location
        (& shadowed)
        same)
        [(Some (fields [found span]))
          (and
            (= (ast.ast-source-span-start-line found) 7)
            (= (ast.ast-source-span-end-col found) 12))]
        [(No) false])
      (not
        (compiler_ir_types.compiler-ir-symbol-id-eq?
          source-provenance
          generated-provenance))
      (string.eq
        (compiler_ir_types.compiler-ir-symbol-id-text source-provenance)
        (compiler_ir_types.compiler-ir-symbol-id-text generated-provenance))
      (match (compiler_ir_types.compiler-source-spans-lookup-location
        (& same-spelling)
        source-provenance)
        [(Some (fields [found span]))
          (= (ast.ast-source-span-start-line found) 1)]
        [(No) false])
      (match (compiler_ir_types.compiler-source-spans-lookup-location
        (& same-spelling)
        generated-provenance)
        [(Some (fields [found span]))
          (= (ast.ast-source-span-start-line found) 4)]
        [(No) false])
      (match (compiler_ir_types.compiler-source-spans-lookup-instr-location
        (& instr-spans)
        instr-function
        (& instr))
        [(Some (compiler_ir_types.CompilerSourceLocation _ found))
          (and
            (= (ast.ast-source-span-start-line found) 7)
            (= (ast.ast-source-span-end-col found) 12))]
        [(No) false])
      (match (compiler_ir_types.compiler-source-spans-lookup-instr-location
        (& grown-instr-spans)
        instr-function
        (& instr))
        [(Some (compiler_ir_types.CompilerSourceLocation _ found))
          (and
            (= (ast.ast-source-span-start-line found) 7)
            (= (ast.ast-source-span-end-col found) 12))]
        [(No) false])
      (match (compiler_ir_types.compiler-source-spans-lookup-instr-location
        (& provenance-instr-spans)
        source-provenance
        (& instr))
        [(Some (compiler_ir_types.CompilerSourceLocation _ found))
          (= (ast.ast-source-span-start-line found) 1)]
        [(No) false])
      (match (compiler_ir_types.compiler-source-spans-lookup-instr-location
        (& provenance-instr-spans)
        generated-provenance
        (& instr))
        [(Some (compiler_ir_types.CompilerSourceLocation _ found))
          (= (ast.ast-source-span-start-line found) 4)]
        [(No) false]))))

(define (compiler-ir-instr-seq-mov-dst?
  [instrs : (& instrs compiler_ir_types.CompilerIrInstrSeq)]
  [index : i64]
  [want : i64]) : bool
  (match (compiler_ir_types.compiler-ir-instr-seq-borrow instrs index)
    [(Mov dst _ _) (= dst want)]
    [_ false]))

(define (compiler-ir-instr-seq-return-var?
  [instrs : compiler_ir_types.CompilerIrInstrSeq]
  [index : i64]
  [want : i64]) : bool
  (match (compiler_ir_types.compiler-ir-instr-seq-borrow instrs index)
    [(Return (Some (Var var))) (= var want)]
    [_ false]))

(define (compiler-ir-instr-seq-test-rewrite
  [instr : compiler_ir_types.CompilerIrInstr]) : compiler_ir_types.CompilerIrInstr
  (match (compiler_ir_types.clone-compiler-ir-instr (& instr))
    [(Mov dst value ty) (Mov (+ dst 10) value ty)]
    [(AddrOf dst object words ty) (AddrOf dst object words ty)]
    [(Return value) (Return value)]
    [_ instr]))

(define (compiler-ir-instr-seq-test-keep-non-address?
  [instr : compiler_ir_types.CompilerIrInstr]) : bool
  (match instr
    [(AddrOf _ _ _ _) false]
    [_ true]))

(define (compiler-ir-instr-seq-mutable-rewrite-ok?) : bool
  (let
    [seq : compiler_ir_types.CompilerIrInstrSeq
      (compiler_ir_types.compiler-ir-instr-seq3
        (Mov 1 (I64 10) (I64))
        (Mov 2 (I64 20) (I64))
        (Return (Some (Var 2))))]
    (compiler-ir-instr-seq-rewrite!
      (&mut seq)
      compiler-ir-instr-seq-test-rewrite)
    (and
      (= (compiler_ir_types.compiler-ir-instr-seq-count seq) 3)
      (compiler-ir-instr-seq-mov-dst? seq 0 11)
      (compiler-ir-instr-seq-mov-dst? seq 1 12)
      (compiler-ir-instr-seq-return-var? seq 2 2))))

(define (compiler-ir-instr-seq-mutable-compact-ok?) : bool
  (let
    [seq : compiler_ir_types.CompilerIrInstrSeq
      (compiler_ir_types.compiler-ir-instr-seq4
        (Mov 1 (I64 10) (I64))
        (AddrOf 9 10 1 (I64))
        (Mov 2 (I64 20) (I64))
        (Return (Some (Var 2))))]
    (compiler-ir-instr-seq-compact!
      (&mut seq)
      compiler-ir-instr-seq-test-keep-non-address?)
    (and
      (= (compiler_ir_types.compiler-ir-instr-seq-count seq) 3)
      (compiler-ir-instr-seq-mov-dst? seq 0 1)
      (compiler-ir-instr-seq-mov-dst? seq 1 2)
      (compiler-ir-instr-seq-return-var? seq 2 2))))

(define (compiler-ir-block-list-first-label?
  [blocks : (& blocks (Slice compiler_ir_types.CompilerIrBlock))]
  [want : String]) : bool
  (match blocks
    [(slice block & _)
      (match block
        [(Block label _)
          (string.eq (compiler_ir_types.compiler-ir-label-text label) want)])]
    [(slice) false]))

(define (compiler-ir-block-slice-label-at?
  [blocks : (& blocks (Slice compiler_ir_types.CompilerIrBlock))]
  [index : i64]
  [want : String]) : bool
  (match blocks
    [(slice) false]
    [(slice block & rest)
      (if (= index 0)
        (match block
          [(Block label _)
            (string.eq (compiler_ir_types.compiler-ir-label-text label) want)])
        (compiler-ir-block-slice-label-at? rest (- index 1) want))]))

(define (compiler-ir-block-list-label-at?
  [blocks : (& compiler_ir_types.CompilerIrBlockList)]
  [index : i64]
  [want : String]) : bool
  (compiler-ir-block-slice-label-at?
    (compiler_ir_types.compiler-ir-block-list-view blocks)
    index
    want))

(define (compiler-ir-function-seq-name-at?
  [functions : (& functions compiler_ir_types.CompilerIrFunctionSeq)]
  [index : i64]
  [want : String]) : bool
  (if (or (< index 0) (>= index functions.len))
    false
    (match (array-ref functions.slots index)
      [(Function name _ _ _ _ _ _)
        (string.eq (compiler_ir_types.compiler-ir-symbol-text name) want)])))

(define (compiler-ir-test-function [name : String]) : compiler_ir_types.CompilerIrFunction
  (Function
    (compiler_ir_types.compiler-ir-test-symbol name)
    (compiler_ir_types.compiler-ir-param-seq-empty)
    (I64)
    1
    (compiler_ir_types.compiler-ir-block-list-empty)
    Ordinary
    false))

(define (compiler-ir-dense-builders-order-ok?) : bool
  (let
    [instr-builder : compiler_ir_types.CompilerIrInstrBuilder
      (compiler_ir_types.compiler-ir-instr-builder-with-capacity 1)]
    [block-builder : compiler_ir_types.CompilerIrBlockBuilder
      (compiler_ir_types.compiler-ir-block-builder-with-capacity 1)]
    [function-builder : compiler_ir_types.CompilerIrFunctionBuilder
      (compiler_ir_types.compiler-ir-function-builder-with-capacity 1)]
    [instrs : compiler_ir_types.CompilerIrInstrSeq
      (compiler_ir_types.compiler-ir-instr-seq-empty)]
    [blocks : compiler_ir_types.CompilerIrBlockList
      (compiler_ir_types.compiler-ir-block-list-empty)]
    [functions : compiler_ir_types.CompilerIrFunctionSeq
      (compiler_ir_types.compiler-ir-function-seq-empty)]
    (compiler_ir_types.compiler-ir-instr-builder-push!
      (&mut instr-builder)
      (compiler_ir_types.CompilerIrInstr.Mov 1 (I64 10) (I64)))
    (compiler_ir_types.compiler-ir-instr-builder-push!
      (&mut instr-builder)
      (compiler_ir_types.CompilerIrInstr.Mov 2 (I64 20) (I64)))
    (compiler_ir_types.compiler-ir-instr-builder-push!
      (&mut instr-builder)
      (compiler_ir_types.CompilerIrInstr.Return (Some (Var 2))))
    (set!
      instrs
      (compiler_ir_types.compiler-ir-instr-builder-to-seq instr-builder))
    (compiler_ir_types.compiler-ir-block-builder-push!
      (&mut block-builder)
      (compiler_ir_types.CompilerIrBlock.Block
        (compiler_ir_types.compiler-ir-label "entry")
        (compiler_ir_types.compiler-ir-instr-seq-empty)))
    (compiler_ir_types.compiler-ir-block-builder-push!
      (&mut block-builder)
      (compiler_ir_types.CompilerIrBlock.Block
        (compiler_ir_types.compiler-ir-label "middle")
        (compiler_ir_types.compiler-ir-instr-seq-empty)))
    (compiler_ir_types.compiler-ir-block-builder-push!
      (&mut block-builder)
      (compiler_ir_types.CompilerIrBlock.Block
        (compiler_ir_types.compiler-ir-label "done")
        (compiler_ir_types.compiler-ir-instr-seq-empty)))
    (set!
      blocks
      (compiler_ir_types.compiler-ir-block-builder-to-list block-builder))
    (compiler_ir_types.compiler-ir-function-builder-push!
      (&mut function-builder)
      (compiler-ir-test-function "first"))
    (compiler_ir_types.compiler-ir-function-builder-push!
      (&mut function-builder)
      (compiler-ir-test-function "second"))
    (compiler_ir_types.compiler-ir-function-builder-push!
      (&mut function-builder)
      (compiler-ir-test-function "third"))
    (set!
      functions
      (compiler_ir_types.compiler-ir-function-builder-to-seq function-builder))
    (and
      (= (compiler_ir_types.compiler-ir-instr-seq-count instrs) 3)
      (compiler-ir-instr-seq-mov-dst? instrs 0 1)
      (compiler-ir-instr-seq-mov-dst? instrs 1 2)
      (compiler-ir-instr-seq-return-var? instrs 2 2)
      (= (compiler_ir_types.compiler-ir-block-list-count blocks) 3)
      (compiler-ir-block-list-label-at? blocks 0 "entry")
      (compiler-ir-block-list-label-at? blocks 1 "middle")
      (compiler-ir-block-list-label-at? blocks 2 "done")
      (= (compiler_ir_types.compiler-ir-function-seq-count functions) 3)
      (compiler-ir-function-seq-name-at? functions 0 "first")
      (compiler-ir-function-seq-name-at? functions 1 "second")
      (compiler-ir-function-seq-name-at? functions 2 "third"))))

(define (compiler-ir-param-seq-entry-i64?
  [seq : (& seq compiler_ir_types.CompilerIrParamSeq)]
  [index : i64]
  [want-name : String]
  [want-var : i64]) : bool
  (if (or (< index 0) (>= index (cast seq.len : i64)))
    false
    (match (& (array-ref seq.slots index))
      [(Param name ty var)
        (and
          (string.eq name want-name)
          (= var want-var)
          (match ty
            [(I64) true]
            [_ false]))])))

(define (compiler-ir-param-seq-entry-bool?
  [seq : compiler_ir_types.CompilerIrParamSeq]
  [index : i64]
  [want-name : String]
  [want-var : i64]) : bool
  (if (or (< index 0) (>= index (cast seq.len : i64)))
    false
    (match (owned_view.compiler-owned-element-view seq.slots index)
      [(Param name ty var)
        (and
          (string.eq name want-name)
          (= var want-var)
          (match ty
            [(Bool) true]
            [_ false]))])))

(define (compiler-ir-param-seq-dense-order-ok?) : bool
  (let
    [pools : ast.AstNodePoolContext (ast.ast-node-pool-reader-context-current)]
    [builder : compiler_ir_types.CompilerIrParamBuilder
      (compiler_ir_types.compiler-ir-param-builder-with-capacity 1)]
    [snapshot : compiler_ir_types.CompilerIrParamSeq
      (compiler_ir_types.compiler-ir-param-seq-empty)]
    [params : compiler_ir_types.CompilerIrParamSeq
      (compiler_ir_types.compiler-ir-param-seq-empty)]
    [cloned : compiler_ir_types.CompilerIrParamSeq
      (compiler_ir_types.compiler-ir-param-seq-empty)]
    [func : compiler_ir_types.CompilerIrFunction
      (Function
        (compiler_ir_types.compiler-ir-test-symbol "dense_params")
        params
        (Unit)
        8
        (compiler_ir_types.compiler-ir-block-list-empty)
        Ordinary
        false)]
    [cloned-func : compiler_ir_types.CompilerIrFunction func]
    (compiler_ir_types.compiler-ir-param-builder-push!
      (&mut builder)
      (compiler_ir_types.CompilerIrParam.Param "value" (I64) 3))
    (set!
      snapshot
      (compiler_ir_types.compiler-ir-param-builder-snapshot (& builder)))
    (compiler_ir_types.compiler-ir-param-builder-push!
      (&mut builder)
      (compiler_ir_types.CompilerIrParam.Param "flag" (Bool) 7))
    (set! params (compiler_ir_types.compiler-ir-param-builder-to-seq builder))
    (set!
      cloned
      (compiler_ir_types.compiler-ir-clone-param-seq pools (& params)))
    (set!
      func
      (Function
        (compiler_ir_types.compiler-ir-test-symbol "dense_params")
        (compiler_ir_types.compiler-ir-clone-param-seq pools (& params))
        (Unit)
        8
        (compiler_ir_types.compiler-ir-block-list-empty)
        Ordinary
        false))
    (set!
      cloned-func
      (compiler_ir_types.compiler-ir-clone-function pools (& func)))
    (and
      (= (compiler_ir_types.compiler-ir-param-seq-count snapshot) 1)
      (compiler-ir-param-seq-entry-i64? snapshot 0 "value" 3)
      (= (compiler_ir_types.compiler-ir-param-seq-count params) 2)
      (compiler-ir-param-seq-entry-i64? params 0 "value" 3)
      (compiler-ir-param-seq-entry-bool? params 1 "flag" 7)
      (= (compiler_ir_types.compiler-ir-param-seq-count cloned) 2)
      (compiler-ir-param-seq-entry-i64? cloned 0 "value" 3)
      (compiler-ir-param-seq-entry-bool? cloned 1 "flag" 7)
      (match cloned-func
        [(Function _ cloned-params _ _ _ _ _)
          (and
            (= (compiler_ir_types.compiler-ir-param-seq-count cloned-params) 2)
            (compiler-ir-param-seq-entry-i64? cloned-params 0 "value" 3)
            (compiler-ir-param-seq-entry-bool? cloned-params 1 "flag" 7))]))))

(define (compiler-ir-c-abi-return-slot-seq-entry-i64-offset?
  [seq : (& seq compiler_ir_types.CompilerIrCAbiReturnSlotSeq)]
  [index : i64]
  [want-offset : i64]) : bool
  (if (or (< index 0) (>= index (cast seq.len : i64)))
    false
    (match (array-ref seq.slots index)
      [(Slot ty offset)
        (and
          (= offset want-offset)
          (match ty
            [(I64) true]
            [_ false]))])))

(define (compiler-ir-c-abi-return-slot-seq-entry-f64-offset?
  [seq : compiler_ir_types.CompilerIrCAbiReturnSlotSeq]
  [index : i64]
  [want-offset : i64]) : bool
  (if (or (< index 0) (>= index (cast seq.len : i64)))
    false
    (match (owned_view.compiler-owned-element-view seq.slots index)
      [(Slot ty offset)
        (and
          (= offset want-offset)
          (match ty
            [(F64) true]
            [_ false]))])))

(define (compiler-ir-c-abi-return-slot-dense-order-ok?) : bool
  (let
    [pools : ast.AstNodePoolContext (ast.ast-node-pool-reader-context-current)]
    [slot-data : (__tl_dyn-array compiler_ir_types.CompilerIrCAbiReturnSlot)
      (__tl_make-array compiler_ir_types.CompilerIrCAbiReturnSlot 2)]
    [_fill : unit
      (begin
        (set!
          (array-ref slot-data 0)
          (compiler_ir_types.CompilerIrCAbiReturnSlot.Slot (I64) 0))
        (set!
          (array-ref slot-data 1)
          (compiler_ir_types.CompilerIrCAbiReturnSlot.Slot (F64) 8)))]
    [slots : compiler_ir_types.CompilerIrCAbiReturnSlotSeq
      (compiler_ir_types.CompilerIrCAbiReturnSlotSeq slot-data 2)]
    [cloned : compiler_ir_types.CompilerIrCAbiReturnSlotSeq
      (match (compiler_ir_types.compiler-ir-clone-instr
        pools
        (compiler_ir_types.ir-instr-call-cabi-store-result
          (Var 0)
          0
          (Nil)
          (compiler_ir_types.clone-compiler-ir-c-abi-return-slot-seq (& slots))))
        [(CallCAbiStoreResult payload-box) (deref payload-box).slots]
        [_
          (compiler_ir_types.CompilerIrCAbiReturnSlotSeq
            (__tl_make-array compiler_ir_types.CompilerIrCAbiReturnSlot 0)
            0)])]
    (and
      (= slots.len 2)
      (compiler-ir-c-abi-return-slot-seq-entry-i64-offset? slots 0 0)
      (compiler-ir-c-abi-return-slot-seq-entry-f64-offset? slots 1 8)
      (= cloned.len 2)
      (compiler-ir-c-abi-return-slot-seq-entry-i64-offset? cloned 0 0)
      (compiler-ir-c-abi-return-slot-seq-entry-f64-offset? cloned 1 8))))

(define (compiler-ir-value-seq-entry-var?
  [seq : (& seq compiler_ir_types.CompilerIrValueSeq)]
  [index : i64]
  [want : i64]) : bool
  (if (or (< index 0) (>= index (cast seq.len : i64)))
    false
    (match (array-ref seq.slots index)
      [(Var id) (= id want)]
      [_ false])))

(define (compiler-ir-pack-value-seq-dense-order-ok?) : bool
  (let
    [builder : compiler_ir_types.CompilerIrValueBuilder
      (compiler_ir_types.compiler-ir-value-builder-with-capacity 1)]
    [_first-two : unit
      (begin
        (compiler_ir_types.compiler-ir-value-builder-push!
          (&mut builder)
          (compiler_ir_types.CompilerIrValue.Var 10))
        (compiler_ir_types.compiler-ir-value-builder-push!
          (&mut builder)
          (compiler_ir_types.CompilerIrValue.Var 20)))]
    [snapshot : compiler_ir_types.CompilerIrValueSeq
      (compiler_ir_types.compiler-ir-value-builder-snapshot (& builder))]
    [_third : unit
      (compiler_ir_types.compiler-ir-value-builder-push!
        (&mut builder)
        (compiler_ir_types.CompilerIrValue.Var 30))]
    [words : compiler_ir_types.CompilerIrValueSeq
      (compiler_ir_types.compiler-ir-value-builder-to-seq builder)]
    [cloned : compiler_ir_types.CompilerIrValueSeq
      (match (compiler_ir_types.compiler-ir-clone-instr
        (ast.ast-node-pool-reader-context-current)
        (Pack
          40
          (compiler_ir_types.clone-compiler-ir-value-seq (& words))
          (I64)))
        [(Pack _ cloned-words _) cloned-words]
        [_ (compiler_ir_types.compiler-ir-value-seq-empty)])]
    [instr : compiler_ir_types.CompilerIrInstr
      (Pack
        40
        (compiler_ir_types.clone-compiler-ir-value-seq (& words))
        (Struct (ci.intern "Triple")))]
    (and
      (= snapshot.len 2)
      (= (array-length snapshot.slots) 2)
      (compiler-ir-value-seq-entry-var? snapshot 0 10)
      (compiler-ir-value-seq-entry-var? snapshot 1 20)
      (match instr
        [(Pack _ packed _)
          (and
            (= packed.len 3)
            (= (array-length packed.slots) 3)
            (compiler-ir-value-seq-entry-var? packed 0 10)
            (compiler-ir-value-seq-entry-var? packed 1 20)
            (compiler-ir-value-seq-entry-var? packed 2 30))]
        [_ false])
      (= cloned.len 3)
      (compiler-ir-value-seq-entry-var? cloned 0 10)
      (compiler-ir-value-seq-entry-var? cloned 1 20)
      (compiler-ir-value-seq-entry-var? cloned 2 30)
      (string.eq
        (compiler_ir_types.compiler-ir-value-seq-render (& words))
        "%10, %20, %30"))))

(define (compiler-ir-descriptor-pair-capability-ok?) : bool
  (let
    [string-kind : compiler_ir_types.CompilerIrDescriptorPairKind (OwnedString)]
    [array-kind : compiler_ir_types.CompilerIrDescriptorPairKind
      (DynamicArray 77)]
    [pack : compiler_ir_types.CompilerIrInstr
      (compiler_ir_types.ir-instr-descriptor-pair-pack
        30
        (& (Var 10))
        (& (Var 20))
        string-kind)]
    [data : compiler_ir_types.CompilerIrInstr
      (compiler_ir_types.ir-instr-descriptor-pair-data 31 (Var 30))]
    [length : compiler_ir_types.CompilerIrInstr
      (compiler_ir_types.ir-instr-descriptor-pair-length 32 (Var 30))]
    (and
      (match (compiler-ir-descriptor-pair-kind-for-handle-type (String))
        [(Some kind)
          (match kind
            [(OwnedString) true]
            [_ false])]
        [(No) false])
      (match (compiler-ir-descriptor-pair-kind-for-handle-type (DynArray 77))
        [(Some kind)
          (match kind
            [(DynamicArray elem) (= elem 77)]
            [_ false])]
        [(No) false])
      (match (compiler-ir-descriptor-pair-kind-for-handle-type (Array 77 4))
        [(No) true]
        [_ false])
      (match (compiler-ir-descriptor-pair-kind-for-handle-type (Str))
        [(No) true]
        [_ false])
      (match (compiler_ir_types.compiler-ir-descriptor-pair-handle-type
        array-kind)
        [(DynArray elem) (= elem 77)]
        [_ false])
      (match pack
        [(Pack dst words ty)
          (and
            (= dst 30)
            (match ty
              [(String) true]
              [_ false])
            (= words.len 2)
            (compiler-ir-value-seq-entry-var? words 0 10)
            (compiler-ir-value-seq-entry-var? words 1 20))]
        [_ false])
      (match data
        [(Word dst (Var src) index ty)
          (and
            (= dst 31)
            (= src 30)
            (= index 0)
            (match ty
              [(U64) true]
              [_ false]))]
        [_ false])
      (match length
        [(Word dst (Var src) index ty)
          (and
            (= dst 32)
            (= src 30)
            (= index 1)
            (match ty
              [(I64) true]
              [_ false]))]
        [_ false]))))

(define (compiler-ir-phi-input-seq-entry-var-label?
  [seq : (& compiler_ir_types.CompilerIrPhiInputSeq)]
  [index : i64]
  [want-var : i64]
  [want-label : String]) : bool
  (if (or (< index 0) (>= index (cast seq.len : i64)))
    false
    (let
      [input : compiler_ir_types.CompilerIrPhiInput
        (compiler_ir_types.compiler-ir-phi-input-seq-ref seq index)]
      (and
        (string.eq
          (compiler_ir_types.compiler-ir-label-text input.label)
          want-label)
        (match input.value
          [(Var id) (= id want-var)]
          [_ false])))))

(define (compiler-ir-phi-input-dense-order-ok?) : bool
  (let
    [inputs : compiler_ir_types.CompilerIrPhiInputSeq
      (compiler_ir_types.compiler-ir-phi-input-seq-prepend
        (Var 10)
        (compiler_ir_types.compiler-ir-label "entry")
        (&
          (compiler_ir_types.compiler-ir-phi-input-seq-prepend
            (Var 20)
            (compiler_ir_types.compiler-ir-label "loop")
            (& (compiler_ir_types.compiler-ir-phi-input-seq-empty)))))]
    [cloned : compiler_ir_types.CompilerIrPhiInputSeq
      (match (compiler_ir_types.compiler-ir-clone-instr
        (ast.ast-node-pool-reader-context-current)
        (Phi
          1
          (compiler_ir_types.clone-compiler-ir-phi-input-seq (& inputs))
          (I64)))
        [(Phi _ cloned-inputs _) cloned-inputs]
        [_ (compiler_ir_types.compiler-ir-phi-input-seq-empty)])]
    [tail : compiler_ir_types.CompilerIrPhiInputSeq
      (let
        [phi-inputs-at-9678-7 : compiler_ir_types.CompilerIrPhiInputSeq
          (compiler_ir_types.clone-compiler-ir-phi-input-seq (& inputs))]
        (if (<= (cast phi-inputs-at-9678-7.len : i64) 0)
          (compiler_ir_types.compiler-ir-phi-input-seq-empty)
          (let
            [rest : compiler_ir_types.CompilerIrPhiInputSeq
              (compiler_ir_types.compiler-ir-phi-input-seq-of
                phi-inputs-at-9678-7.slots
                (+ (cast phi-inputs-at-9678-7.start : i64) 1)
                (- (cast phi-inputs-at-9678-7.len : i64) 1))]
            rest)))]
    (and
      (= (compiler_ir_types.compiler-ir-phi-input-seq-count inputs) 2)
      (compiler-ir-phi-input-seq-entry-var-label? inputs 0 10 "entry")
      (compiler-ir-phi-input-seq-entry-var-label? inputs 1 20 "loop")
      (compiler-ir-phi-input-seq-entry-var-label? cloned 0 10 "entry")
      (= (compiler_ir_types.compiler-ir-phi-input-seq-count tail) 1)
      (compiler-ir-phi-input-seq-entry-var-label? tail 0 20 "loop"))))

(define (compiler-ir-switch-case-seq-entry-tag-label?
  [seq : (& seq compiler_ir_types.CompilerIrSwitchCaseSeq)]
  [index : i64]
  [want-tag : i64]
  [want-label : String]) : bool
  (if (or (< index 0) (>= index (cast seq.len : i64)))
    false
    (match (compiler_ir_types.compiler-ir-switch-case-seq-borrow seq index)
      [(Case tag label)
        (and
          (= tag want-tag)
          (string.eq
            (compiler_ir_types.compiler-ir-label-text label)
            want-label))])))

(define (compiler-ir-switch-case-dense-order-ok?) : bool
  (let
    [builder : compiler_ir_types.CompilerIrSwitchCaseBuilder
      (compiler_ir_types.compiler-ir-switch-case-builder-with-capacity 1)]
    (compiler_ir_types.compiler-ir-switch-case-builder-push!
      (&mut builder)
      (compiler_ir_types.CompilerIrSwitchCase.Case
        4
        (compiler_ir_types.compiler-ir-label "four")))
    (compiler_ir_types.compiler-ir-switch-case-builder-push!
      (&mut builder)
      (compiler_ir_types.CompilerIrSwitchCase.Case
        5
        (compiler_ir_types.compiler-ir-label "five")))
    (let
      [cases : compiler_ir_types.CompilerIrSwitchCaseSeq
        (compiler_ir_types.compiler-ir-switch-case-builder-to-seq builder)]
      [cloned : compiler_ir_types.CompilerIrSwitchCaseSeq
        (match (compiler_ir_types.compiler-ir-clone-instr
          (ast.ast-node-pool-reader-context-current)
          (Switch
            (I64 0)
            0
            (compiler_ir_types.clone-compiler-ir-switch-case-seq (& cases))
            (compiler_ir_types.compiler-ir-label "default")
            (compiler_ir_types.ir-type-pack (I64))))
          [(Switch _ _ cloned-cases _ _) cloned-cases]
          [_ (compiler-ir-switch-case-seq-empty)])]
      (and
        (= (compiler_ir_types.compiler-ir-switch-case-seq-count cases) 2)
        (string.eq
          (compiler_ir_types.compiler-ir-switch-case-seq-render cases)
          "4:four, 5:five")
        (compiler-ir-switch-case-seq-entry-tag-label? cases 0 4 "four")
        (compiler-ir-switch-case-seq-entry-tag-label? cases 1 5 "five")
        (compiler-ir-switch-case-seq-entry-tag-label? cloned 0 4 "four")
        (compiler-ir-switch-case-seq-entry-tag-label? cloned 1 5 "five")))))

(define (compiler-ir-instr-seq-dense-construction-ok?) : bool
  (let
    [seq : compiler_ir_types.CompilerIrInstrSeq
      (compiler_ir_types.compiler-ir-instr-seq3
        (Mov 1 (I64 10) (I64))
        (Mov 2 (I64 20) (I64))
        (Return (Some (Var 2))))]
    [block-list : compiler_ir_types.CompilerIrBlockList
      (compiler_ir_types.compiler-ir-blocks
        (compiler_ir_types.compiler-ir-block
          (compiler_ir_types.compiler-ir-label "entry")
          (compiler_ir_types.clone-compiler-ir-instr-seq (& seq))))]
    [compact-blocks (& block-list)]
    (and
      (= (compiler_ir_types.compiler-ir-instr-seq-count seq) 3)
      (not (compiler_ir_types.compiler-ir-instr-seq-empty? seq))
      (match (compiler_ir_types.compiler-ir-instr-seq-borrow seq 2)
        [(Return _) true]
        [_ false])
      (=
        (compiler_ir_types.compiler-ir-block-list-instruction-count
          (& block-list))
        3)
      (= (compiler_ir_types.compiler-ir-block-list-count compact-blocks) 1)
      (compiler-ir-block-list-first-label?
        (compiler_ir_types.compiler-ir-block-list-view compact-blocks)
        "entry")
      (compiler-ir-instr-seq-mov-dst? seq 0 1))))

(define (compiler-ir-effect-self-test) : i64
  (unless (compiler-ir-instruction-effects-ok?) (return 1))
  (unless (compiler-ir-vector-mask-effects-ok?) (return 1))
  (unless (compiler-ir-effect-predicates-ok?) (return 1))
  (unless (compiler-ir-fault-rows-ok?) (return 1))
  (unless (compiler-ir-display-self-test-ok?) (return 1))
  (unless (compiler-ir-tail-call-render-ok?) (return 1))
  (unless (compiler-ir-switch-render-ok?) (return 1))
  (unless (compiler-ir-source-spans-entry-list-ok?) (return 1))
  (unless (compiler-ir-source-spans-entry-strides-pinned?) (return 1))
  (unless (compiler-ir-instr-seq-dense-construction-ok?) (return 1))
  (unless (compiler-ir-instr-seq-mutable-rewrite-ok?) (return 1))
  (unless (compiler-ir-instr-seq-mutable-compact-ok?) (return 1))
  (unless (compiler-ir-dense-builders-order-ok?) (return 1))
  (unless (compiler-ir-param-seq-dense-order-ok?) (return 1))
  (unless (compiler-ir-c-abi-return-slot-dense-order-ok?) (return 1))
  (unless (compiler-ir-pack-value-seq-dense-order-ok?) (return 1))
  (unless (compiler-ir-descriptor-pair-capability-ok?) (return 1))
  (unless (compiler-ir-phi-input-dense-order-ok?) (return 1))
  (unless (compiler-ir-switch-case-dense-order-ok?) (return 1))
  42)

(define (compiler-ir-smoke-blocks-expose-frame?
  [blocks : compiler_ir_types.CompilerIrBlockList]) : bool
  (compiler_ir_types.compiler-ir-blocks-expose-frame? (& blocks)))

(define (compiler-ir-smoke-instrs-expose-frame?
  [instrs : compiler_ir_types.CompilerIrInstrSeq]) : bool
  (compiler_ir_types.compiler-ir-instrs-expose-frame? (& instrs)))

;; Per-site exposure: a producer reaches only the blocks a CFG path leads to.
;;   entry -> alloc | clean; alloc -> after; after -> entry when `loop?`.
(define (compiler-ir-smoke-frame-site-blocks [loop? : bool] [captured? : bool]) : compiler_ir_types.CompilerIrBlockList
  (let
    [entry : i64 (compiler_ir_types.compiler-ir-label "frame.site.entry")]
    [alloc : i64 (compiler_ir_types.compiler-ir-label "frame.site.alloc")]
    [clean : i64 (compiler_ir_types.compiler-ir-label "frame.site.clean")]
    [after : i64 (compiler_ir_types.compiler-ir-label "frame.site.after")]
    [done : compiler_ir_types.CompilerIrInstr
      (compiler_ir_types.CompilerIrInstr.Return
        (compiler_ir_types.CompilerIrMaybeValue.Some
          (compiler_ir_types.CompilerIrValue.I64 0)))]
    [slots : (__tl_dyn-array compiler_ir_types.CompilerIrBlock)
      (__tl_make-array compiler_ir_types.CompilerIrBlock 4)]
    (set!
      (array-ref slots 0)
      (compiler_ir_types.CompilerIrBlock.Block
        entry
        (compiler_ir_types.compiler-ir-instr-seq1
          (compiler_ir_types.CompilerIrInstr.Branch
            (compiler_ir_types.CompilerIrValue.Var 0)
            alloc
            clean))))
    (set!
      (array-ref slots 1)
      (compiler_ir_types.CompilerIrBlock.Block
        alloc
        (if captured?
          ;; Storing the slot's address through an incoming pointer lets it
          ;; outlive the activation.
          (compiler_ir_types.compiler-ir-instr-seq3
            (compiler_ir_types.CompilerIrInstr.AddrOf 1 3 1 (ast.AstType.I64))
            (compiler_ir_types.CompilerIrInstr.StorePtr
              (compiler_ir_types.CompilerIrValue.Var 2)
              (compiler_ir_types.CompilerIrValue.Var 1)
              (ast.AstType.I64))
            (compiler_ir_types.CompilerIrInstr.Jump after))
          (compiler_ir_types.compiler-ir-instr-seq2
            (compiler_ir_types.CompilerIrInstr.AddrOf 1 3 1 (ast.AstType.I64))
            (compiler_ir_types.CompilerIrInstr.Jump after)))))
    (set!
      (array-ref slots 2)
      (compiler_ir_types.CompilerIrBlock.Block
        clean
        (compiler_ir_types.compiler-ir-instr-seq1
          (compiler_ir_types.clone-compiler-ir-instr (& done)))))
    (set!
      (array-ref slots 3)
      (compiler_ir_types.CompilerIrBlock.Block
        after
        (compiler_ir_types.compiler-ir-instr-seq1
          (if loop?
            (compiler_ir_types.CompilerIrInstr.Jump entry)
            done))))
    (compiler_ir_types.CompilerIrBlockList.Array
      (compiler_ir_types.CompilerIrBlockSeq slots 4))))

(define (compiler-ir-smoke-frame-site-exposed?
  [blocks : (& compiler_ir_types.CompilerIrBlockList)]
  [name : (& name str)]) : bool
  (compiler_ir_types.compiler-ir-blocks-expose-frame-at?
    blocks
    (compiler_ir_types.compiler-ir-label name)))

(define (compiler-ir-smoke-clone-block-slots
  [slots : (& (__tl_dyn-array compiler_ir_types.CompilerIrBlock))]) : (__tl_dyn-array
    compiler_ir_types.CompilerIrBlock)
  (let
    [len : i64 (array-length slots)]
    [out : (__tl_dyn-array compiler_ir_types.CompilerIrBlock)
      (__tl_make-array compiler_ir_types.CompilerIrBlock len)]
    (for [index (iterator.range 0 len)]
      (set!
        (array-ref out index)
        (compiler_ir_types.clone-compiler-ir-block (& (array-ref slots index)))))
    out))

(define (compiler-ir-smoke-clone-instr-slots
  [slots : (& (__tl_dyn-array compiler_ir_types.CompilerIrInstr))]) : (__tl_dyn-array
    compiler_ir_types.CompilerIrInstr)
  (let
    [len : i64 (array-length slots)]
    [out : (__tl_dyn-array compiler_ir_types.CompilerIrInstr)
      (__tl_make-array compiler_ir_types.CompilerIrInstr len)]
    (for [index (iterator.range 0 len)]
      (set!
        (array-ref out index)
        (compiler_ir_types.clone-compiler-ir-instr (& (array-ref slots index)))))
    out))

(define (compiler-ir-smoke-frame-copy-blocks [stored : i64]) : compiler_ir_types.CompilerIrBlockList
  (let
    [slots : (__tl_dyn-array compiler_ir_types.CompilerIrBlock)
      (__tl_make-array compiler_ir_types.CompilerIrBlock 1)]
    [instrs : (__tl_dyn-array compiler_ir_types.CompilerIrInstr)
      (__tl_make-array
        (compiler_ir_types.CompilerIrInstr.AddrOf 2 1 1 (ast.AstType.I64))
        (compiler_ir_types.CompilerIrInstr.AddrOf 4 3 1 (ast.AstType.I64))
        (compiler_ir_types.CompilerIrInstr.StorePtr
          (compiler_ir_types.CompilerIrValue.Var 4)
          (compiler_ir_types.CompilerIrValue.Var stored)
          (ast.AstType.I64))
        (compiler_ir_types.CompilerIrInstr.Load
          5
          (compiler_ir_types.CompilerIrValue.Var 4)
          (ast.AstType.I64))
        (compiler_ir_types.CompilerIrInstr.Return
          (compiler_ir_types.CompilerIrMaybeValue.Some
            (compiler_ir_types.CompilerIrValue.Var 5))))]
    (set!
      (array-ref slots 0)
      (compiler_ir_types.CompilerIrBlock.Block
        (compiler_ir_types.compiler-ir-label "frame.copy.entry")
        (compiler_ir_types.CompilerIrInstrSeq instrs 5)))
    (compiler_ir_types.CompilerIrBlockList.Array
      (compiler_ir_types.CompilerIrBlockSeq slots 1))))

;; A frame address stored into another object is in memory: loaded back from
;; there it reaches the return (#11978 review). A number stored there does not.
(define (compiler-ir-smoke-frame-copy-failure) : i64
  (let
    [taken : compiler_ir_types.CompilerIrBlockList
      (compiler-ir-smoke-frame-copy-blocks 2)]
    [plain : compiler_ir_types.CompilerIrBlockList
      (compiler-ir-smoke-frame-copy-blocks 0)]
    (unless
      (compiler_ir_types.compiler-ir-blocks-frame-may-escape? (& taken))
      (return 1))
    (when
      (compiler_ir_types.compiler-ir-blocks-frame-may-escape? (& plain))
      (return 2))
    0))

(define (compiler-ir-smoke-frame-site-failure) : i64
  (let
    [acyclic : compiler_ir_types.CompilerIrBlockList
      (compiler-ir-smoke-frame-site-blocks false true)]
    [cyclic : compiler_ir_types.CompilerIrBlockList
      (compiler-ir-smoke-frame-site-blocks true true)]
    [contained : compiler_ir_types.CompilerIrBlockList
      (compiler-ir-smoke-frame-site-blocks true false)]
    (when
      (compiler-ir-smoke-frame-site-exposed? (& acyclic) "frame.site.entry")
      (return 1))
    (when
      (compiler-ir-smoke-frame-site-exposed? (& acyclic) "frame.site.clean")
      (return 2))
    (unless
      (compiler-ir-smoke-frame-site-exposed? (& acyclic) "frame.site.alloc")
      (return 3))
    (unless
      (compiler-ir-smoke-frame-site-exposed? (& acyclic) "frame.site.after")
      (return 4))
    ;; A label that names no block of the body is not a proof.
    (unless
      (compiler-ir-smoke-frame-site-exposed? (& acyclic) "frame.site.none")
      (return 5))
    ;; The back edge lets the producer's address reach every block.
    (unless
      (compiler-ir-smoke-frame-site-exposed? (& cyclic) "frame.site.entry")
      (return 6))
    (unless
      (compiler-ir-smoke-frame-site-exposed? (& cyclic) "frame.site.clean")
      (return 7))
    ;; A slot whose address never leaves the activation cannot outlive a
    ;; frame-reusing jump, wherever the jump is.
    (when
      (compiler-ir-smoke-frame-site-exposed? (& contained) "frame.site.after")
      (return 8))
    (when
      (compiler-ir-smoke-frame-site-exposed? (& contained) "frame.site.alloc")
      (return 9))
    0))

(define (compiler-ir-smoke-frame-exposure-failure) : i64
  (let
    [plain : compiler_ir_types.CompilerIrInstrSeq
      (compiler_ir_types.compiler-ir-instr-seq2
        (compiler_ir_types.CompilerIrInstr.Mov
          1
          (compiler_ir_types.CompilerIrValue.Var 0)
          (ast.AstType.I64))
        (compiler_ir_types.ir-gep
          2
          (compiler_ir_types.CompilerIrValue.Var 1)
          (compiler_ir_types.CompilerIrValue.I64 8)
          (ast.AstType.I64)))]
    [address : compiler_ir_types.CompilerIrInstrSeq
      (compiler_ir_types.compiler-ir-instr-seq2
        (compiler_ir_types.CompilerIrInstr.Mov
          1
          (compiler_ir_types.CompilerIrValue.Var 0)
          (ast.AstType.I64))
        (compiler_ir_types.CompilerIrInstr.AddrOf 2 1 1 (ast.AstType.I64)))]
    [allocation : compiler_ir_types.CompilerIrInstrSeq
      (compiler_ir_types.compiler-ir-instr-seq1
        (compiler_ir_types.CompilerIrInstr.AddrOf 0 1 1 (ast.AstType.I64)))]
    [plain-block : compiler_ir_types.CompilerIrBlock
      (compiler_ir_types.CompilerIrBlock.Block
        0
        (compiler_ir_types.clone-compiler-ir-instr-seq (& plain)))]
    [address-block : compiler_ir_types.CompilerIrBlock
      (compiler_ir_types.CompilerIrBlock.Block
        1
        (compiler_ir_types.clone-compiler-ir-instr-seq (& address)))]
    [allocation-block : compiler_ir_types.CompilerIrBlock
      (compiler_ir_types.CompilerIrBlock.Block
        2
        (compiler_ir_types.clone-compiler-ir-instr-seq (& allocation)))]
    [slots : (__tl_dyn-array compiler_ir_types.CompilerIrBlock)
      (__tl_make-array compiler_ir_types.CompilerIrBlock 3)]
    (when
      (compiler-ir-smoke-blocks-expose-frame?
        (compiler_ir_types.compiler-ir-block-list-empty))
      (return 1))
    (when
      (compiler-ir-smoke-blocks-expose-frame?
        (let
          [cons-builder (compiler_ir_types.compiler-ir-block-builder-new)]
          (compiler_ir_types.compiler-ir-block-builder-push!
            (&mut cons-builder)
            (compiler_ir_types.clone-compiler-ir-block (& plain-block)))
          (compiler_ir_types.compiler-ir-block-builder-append-list!
            (&mut cons-builder)
            (compiler_ir_types.compiler-ir-block-list-empty))
          (compiler_ir_types.compiler-ir-block-builder-to-list cons-builder)))
      (return 2))
    (unless
      (compiler-ir-smoke-blocks-expose-frame?
        (let
          [cons-builder (compiler_ir_types.compiler-ir-block-builder-new)]
          (compiler_ir_types.compiler-ir-block-builder-push!
            (&mut cons-builder)
            (compiler_ir_types.clone-compiler-ir-block (& plain-block)))
          (compiler_ir_types.compiler-ir-block-builder-append-list!
            (&mut cons-builder)
            (let
              [cons-builder (compiler_ir_types.compiler-ir-block-builder-new)]
              (compiler_ir_types.compiler-ir-block-builder-push!
                (&mut cons-builder)
                (compiler_ir_types.clone-compiler-ir-block (& address-block)))
              (compiler_ir_types.compiler-ir-block-builder-append-list!
                (&mut cons-builder)
                (compiler_ir_types.compiler-ir-block-list-empty))
              (compiler_ir_types.compiler-ir-block-builder-to-list cons-builder)))
          (compiler_ir_types.compiler-ir-block-builder-to-list cons-builder)))
      (return 3))
    (unless
      (compiler-ir-smoke-blocks-expose-frame?
        (let
          [cons-builder (compiler_ir_types.compiler-ir-block-builder-new)]
          (compiler_ir_types.compiler-ir-block-builder-push!
            (&mut cons-builder)
            (compiler_ir_types.clone-compiler-ir-block (& allocation-block)))
          (compiler_ir_types.compiler-ir-block-builder-append-list!
            (&mut cons-builder)
            (compiler_ir_types.compiler-ir-block-list-empty))
          (compiler_ir_types.compiler-ir-block-builder-to-list cons-builder)))
      (return 4))
    (set!
      (array-ref slots 0)
      (compiler_ir_types.clone-compiler-ir-block (& plain-block)))
    (set!
      (array-ref slots 1)
      (compiler_ir_types.clone-compiler-ir-block (& address-block)))
    (set!
      (array-ref slots 2)
      (compiler_ir_types.clone-compiler-ir-block (& allocation-block)))
    ;; Capacity beyond len is not part of the body, even when it contains a
    ;; frame producer. Both dense and instruction scans honor logical len.
    (when
      (compiler-ir-smoke-blocks-expose-frame?
        (compiler_ir_types.CompilerIrBlockList.Array
          (compiler_ir_types.CompilerIrBlockSeq
            (compiler-ir-smoke-clone-block-slots (& slots))
            1)))
      (return 5))
    (unless
      (compiler-ir-smoke-blocks-expose-frame?
        (compiler_ir_types.CompilerIrBlockList.Array
          (compiler_ir_types.CompilerIrBlockSeq
            (compiler-ir-smoke-clone-block-slots (& slots))
            2)))
      (return 6))
    (unless
      (compiler-ir-smoke-blocks-expose-frame?
        (let
          [cons-builder (compiler_ir_types.compiler-ir-block-builder-new)]
          (compiler_ir_types.compiler-ir-block-builder-push!
            (&mut cons-builder)
            (compiler_ir_types.clone-compiler-ir-block (& plain-block)))
          (compiler_ir_types.compiler-ir-block-builder-append-list!
            (&mut cons-builder)
            (compiler_ir_types.CompilerIrBlockList.Array
              (compiler_ir_types.CompilerIrBlockSeq
                (compiler-ir-smoke-clone-block-slots (& slots))
                2)))
          (compiler_ir_types.compiler-ir-block-builder-to-list cons-builder)))
      (return 7))
    (when
      (compiler-ir-smoke-instrs-expose-frame?
        (compiler_ir_types.CompilerIrInstrSeq
          (compiler-ir-smoke-clone-instr-slots (& address.slots))
          1))
      (return 8))
    (when
      (compiler-ir-smoke-instrs-expose-frame?
        (compiler_ir_types.CompilerIrInstrSeq
          (compiler-ir-smoke-clone-instr-slots (& address.slots))
          0))
      (return 9))
    (unless
      (compiler-ir-smoke-instrs-expose-frame?
        (compiler_ir_types.CompilerIrInstrSeq
          (compiler-ir-smoke-clone-instr-slots (& address.slots))
          -1))
      (return 10))
    (unless
      (compiler-ir-smoke-instrs-expose-frame?
        (compiler_ir_types.CompilerIrInstrSeq
          (compiler-ir-smoke-clone-instr-slots (& address.slots))
          3))
      (return 11))
    (unless
      (compiler-ir-smoke-blocks-expose-frame?
        (compiler_ir_types.CompilerIrBlockList.Array
          (compiler_ir_types.CompilerIrBlockSeq
            (compiler-ir-smoke-clone-block-slots (& slots))
            -1)))
      (return 12))
    (unless
      (compiler-ir-smoke-blocks-expose-frame?
        (compiler_ir_types.CompilerIrBlockList.Array
          (compiler_ir_types.CompilerIrBlockSeq
            (compiler-ir-smoke-clone-block-slots (& slots))
            4)))
      (return 13))
    (when
      (compiler-ir-smoke-blocks-expose-frame?
        (compiler_ir_types.CompilerIrBlockList.Array
          (compiler_ir_types.CompilerIrBlockSeq
            (compiler-ir-smoke-clone-block-slots (& slots))
            0)))
      (return 14))
    ;; Returning false does not classify calls as pure. It only says a call
    ;; cannot receive this frame's address if the function never made one.
    (when
      (compiler-ir-smoke-instrs-expose-frame?
        (compiler_ir_types.compiler-ir-instr-seq2
          (compiler_ir_types.ir-call
            2
            (compiler-ir-smoke-symbol-id "frame_test_callee")
            (compiler_ir_types.CompilerIrCallArgs.One
              (compiler_ir_types.CompilerIrValue.Var 0))
            (ast.AstType.I64))
          (compiler_ir_types.CompilerIrInstr.Return
            (compiler_ir_types.CompilerIrMaybeValue.Some
              (compiler_ir_types.CompilerIrValue.Var 2)))))
      (return 15))
    0))

;; Pin the compacted IR layout sizes and verify hot accessors on inline and
;; boxed variants so layout regressions fail immediately.
(define (compiler-ir-smoke-compact-layout-ok?) : bool
  (let
    [shl-u8 : compiler_ir_types.CompilerIrBinOp
      (compiler_ir_types.compiler-ir-binop-shl (& (ast.AstType.U8)))]
    [shr-i32 : compiler_ir_types.CompilerIrBinOp
      (compiler_ir_types.compiler-ir-binop-shr (& (ast.AstType.I32)))]
    [reg-u8 : ast.AstType
      (ast.ast-ty-region (compiler-ir-smoke-symbol-id "r") (& (ast.AstType.U8)))]
    [shr-reg-u8 : compiler_ir_types.CompilerIrBinOp
      (compiler_ir_types.compiler-ir-binop-shr (& reg-u8))]
    [call-ind : compiler_ir_types.CompilerIrInstr
      (compiler_ir_types.ir-instr-call-indirect
        77
        (compiler_ir_types.CompilerIrValue.Var 3)
        (compiler_ir_types.compiler-ir-call-args-two
          (compiler_ir_types.CompilerIrValue.Var 5)
          (compiler_ir_types.CompilerIrValue.I64 9))
        (ast.AstType.I64)
        (Unit))]
    [call-ind-c : compiler_ir_types.CompilerIrInstr
      (compiler_ir_types.ir-instr-call-indirect-c
        88
        (compiler_ir_types.CompilerIrValue.Var 4)
        (compiler_ir_types.CompilerIrCallArgs.One
          (compiler_ir_types.CompilerIrValue.String
            (compiler_ir_types.compiler-ir-payload "ok")))
        (compiler_ir_types.ir-type-pack (ast.AstType.I64)))]
    [binop : compiler_ir_types.CompilerIrInstr
      (compiler_ir_types.ir-binop
        19
        shl-u8
        (compiler_ir_types.CompilerIrValue.Var 11)
        (compiler_ir_types.CompilerIrValue.I64 3)
        (ast.AstType.U64))]
    [short : compiler_ir_types.CompilerIrShortVarUses
      (compiler_ir_types.compiler-ir-instr-short-var-uses (& binop))]
    (and
      (= (comptime (size-of (type compiler_ir_types.CompilerIrBinOp))) 8)
      (= (comptime (size-of (type compiler_ir_types.CompilerIrValue))) 16)
      (= (comptime (size-of (type compiler_ir_types.CompilerIrMaybeValue))) 24)
      (= (comptime (size-of (type compiler_ir_types.CompilerIrCallArgs))) 24)
      (= (comptime (size-of (type compiler_ir_types.CompilerIrInstr))) 64)
      (= (comptime (size-of (type compiler_ir_types.CompilerIrType))) 8)
      (= (comptime (size-of (type compiler_ir_types.CompilerIrPhiInputSeq))) 24)
      (=
        (comptime (size-of (type compiler_ir_types.CompilerIrSwitchCaseSeq)))
        16)
      (=
        (comptime (size-of (type compiler_ir_types.CompilerIrShortVarUses)))
        16)
      (compiler_ir_types.compiler-ir-binop-shl? (& shl-u8))
      (compiler_ir_types.compiler-ir-binop-shr? (& shr-i32))
      (match shr-reg-u8
        [(ShrU8) true]
        [_ false])
      (= (compiler_ir_types.compiler-ir-instr-dst (& binop)) 19)
      (= (compiler_ir_types.compiler-ir-instr-dst (& call-ind)) 77)
      (= (compiler_ir_types.compiler-ir-instr-dst (& call-ind-c)) 88)
      (>= short.second -2)
      (= short.first 11)
      (= short.second -1))))

(define (compiler-ir-smoke-ast-type-exact-eq?
  [a : ast.AstType]
  [b : ast.AstType]) : bool
  (match a
    [(ast.AstType.I64)
      (match b
        [(ast.AstType.I64) true]
        [_ false])]
    [(ast.AstType.I32)
      (match b
        [(ast.AstType.I32) true]
        [_ false])]
    [(ast.AstType.I16)
      (match b
        [(ast.AstType.I16) true]
        [_ false])]
    [(ast.AstType.I8)
      (match b
        [(ast.AstType.I8) true]
        [_ false])]
    [(ast.AstType.U64)
      (match b
        [(ast.AstType.U64) true]
        [_ false])]
    [(ast.AstType.U32)
      (match b
        [(ast.AstType.U32) true]
        [_ false])]
    [(ast.AstType.U16)
      (match b
        [(ast.AstType.U16) true]
        [_ false])]
    [(ast.AstType.U8)
      (match b
        [(ast.AstType.U8) true]
        [_ false])]
    [(ast.AstType.F64)
      (match b
        [(ast.AstType.F64) true]
        [_ false])]
    [(ast.AstType.F32)
      (match b
        [(ast.AstType.F32) true]
        [_ false])]
    [(ast.AstType.Bool)
      (match b
        [(ast.AstType.Bool) true]
        [_ false])]
    [(ast.AstType.Char)
      (match b
        [(ast.AstType.Char) true]
        [_ false])]
    [(ast.AstType.String)
      (match b
        [(ast.AstType.String) true]
        [_ false])]
    [(ast.AstType.Str)
      (match b
        [(ast.AstType.Str) true]
        [_ false])]
    [(ast.AstType.Bytes)
      (match b
        [(ast.AstType.Bytes) true]
        [_ false])]
    [(ast.AstType.Unit)
      (match b
        [(ast.AstType.Unit) true]
        [_ false])]
    [(ast.AstType.Never)
      (match b
        [(ast.AstType.Never) true]
        [_ false])]
    [(ast.AstType.Expr)
      (match b
        [(ast.AstType.Expr) true]
        [_ false])]
    [(ast.AstType.ExprList)
      (match b
        [(ast.AstType.ExprList) true]
        [_ false])]
    [(ast.AstType.Func p r)
      (match b
        [(ast.AstType.Func p2 r2) (and (= p p2) (= r r2))]
        [_ false])]
    [(ast.AstType.Tuple x)
      (match b
        [(ast.AstType.Tuple y) (= x y)]
        [_ false])]
    [(ast.AstType.Array e n)
      (match b
        [(ast.AstType.Array e2 n2) (and (= e e2) (= n n2))]
        [_ false])]
    [(ast.AstType.DynArray x)
      (match b
        [(ast.AstType.DynArray y) (= x y)]
        [_ false])]
    [(ast.AstType.Box x)
      (match b
        [(ast.AstType.Box y) (= x y)]
        [_ false])]
    [(ast.AstType.Region a1 b1)
      (match b
        [(ast.AstType.Region a2 b2) (and (= a1 a2) (= b1 b2))]
        [_ false])]
    [(ast.AstType.Ref a1 b1)
      (match b
        [(ast.AstType.Ref a2 b2) (and (= a1 a2) (= b1 b2))]
        [_ false])]
    [(ast.AstType.MutRef a1 b1)
      (match b
        [(ast.AstType.MutRef a2 b2) (and (= a1 a2) (= b1 b2))]
        [_ false])]
    [(ast.AstType.Enum x)
      (match b
        [(ast.AstType.Enum y) (= x y)]
        [_ false])]
    [(ast.AstType.EnumArgs a1 b1)
      (match b
        [(ast.AstType.EnumArgs a2 b2) (and (= a1 a2) (= b1 b2))]
        [_ false])]
    [(ast.AstType.Struct x)
      (match b
        [(ast.AstType.Struct y) (= x y)]
        [_ false])]
    [(ast.AstType.StructArgs a1 b1)
      (match b
        [(ast.AstType.StructArgs a2 b2) (and (= a1 a2) (= b1 b2))]
        [_ false])]
    [(ast.AstType.Var x)
      (match b
        [(ast.AstType.Var y) (= x y)]
        [_ false])]
    [(ast.AstType.VarArgs a1 b1)
      (match b
        [(ast.AstType.VarArgs a2 b2) (and (= a1 a2) (= b1 b2))]
        [_ false])]
    [(ast.AstType.Ptr x)
      (match b
        [(ast.AstType.Ptr y) (= x y)]
        [_ false])]
    [(ast.AstType.MutPtr x)
      (match b
        [(ast.AstType.MutPtr y) (= x y)]
        [_ false])]
    [(ast.AstType.Slice x)
      (match b
        [(ast.AstType.Slice y) (= x y)]
        [_ false])]
    [(ast.AstType.CFunc a1 m1)
      (match b
        [(ast.AstType.CFunc a2 m2) (and (= a1 a2) (= m1 m2))]
        [_ false])]
    [(ast.AstType.Invalidate a1 b1)
      (match b
        [(ast.AstType.Invalidate a2 b2) (and (= a1 a2) (= b1 b2))]
        [_ false])]
    [(ast.AstType.ElemPtr x)
      (match b
        [(ast.AstType.ElemPtr y) (= x y)]
        [_ false])]))

(define (compiler-ir-smoke-ir-type-check
  [ty : ast.AstType]
  [expect-inline? : bool]) : bool
  (let
    [packed : compiler_ir_types.CompilerIrType
      (compiler_ir_types.ir-type-pack ty)]
    [is-inline? : bool (!= (bit-and packed.bits 1) 0)]
    [unpacked : ast.AstType (compiler_ir_types.ir-type-unpack packed)]
    (and
      (!= packed.bits 0)
      (if expect-inline?
        is-inline?
        (not is-inline?))
      (compiler-ir-smoke-ast-type-exact-eq? ty unpacked))))

(define (compiler-ir-smoke-ir-type-word-cases-ok?
  [p : i64]
  [expect-inline? : bool]) : bool
  (and
    (compiler-ir-smoke-ir-type-check (ast.AstType.Tuple p) expect-inline?)
    (compiler-ir-smoke-ir-type-check (ast.AstType.DynArray p) expect-inline?)
    (compiler-ir-smoke-ir-type-check (ast.AstType.Box p) expect-inline?)
    (compiler-ir-smoke-ir-type-check (ast.AstType.Enum p) expect-inline?)
    (compiler-ir-smoke-ir-type-check (ast.AstType.Struct p) expect-inline?)
    (compiler-ir-smoke-ir-type-check (ast.AstType.Var p) expect-inline?)
    (compiler-ir-smoke-ir-type-check (ast.AstType.Ptr p) expect-inline?)
    (compiler-ir-smoke-ir-type-check (ast.AstType.MutPtr p) expect-inline?)
    (compiler-ir-smoke-ir-type-check (ast.AstType.Slice p) expect-inline?)))

(define (compiler-ir-smoke-ir-type-roundtrip-ok?) : bool
  (let
    [zii : compiler_ir_types.CompilerIrType
      (compiler_ir_types.CompilerIrType 0)]
    [max-inline : i64 144115188075855871]
    [first-boxed : i64 144115188075855872]
    [min-i64 : i64 (- (- 0 9223372036854775807) 1)]
    [cloned-func : compiler_ir_types.CompilerIrInstr
      (let
        [enclosing : i64 (arena.tl_arena_current)]
        [scratch : i64 (arena.tl_arena_make)]
        [_set : unit
          (unsafe
            (arena.tl_arena_set scratch))]
        [src : compiler_ir_types.CompilerIrInstr
          (compiler_ir_types.ir-cast
            7
            (compiler_ir_types.CompilerIrValue.Var 1)
            (ast.AstType.Func 11 22)
            (ast.AstType.Struct -1))]
        [_restore : unit
          (unsafe
            (arena.tl_arena_set enclosing))]
        [dst : compiler_ir_types.CompilerIrInstr
          (compiler_ir_types.clone-compiler-ir-instr (& src))]
        [_destroy : unit
          (unsafe
            (arena.tl_arena_destroy scratch))]
        dst)]
    (and
      (compiler-ir-smoke-ast-type-exact-eq?
        (ast.AstType.I64)
        (compiler_ir_types.ir-type-unpack zii))
      (= (compiler_ir_types.clone-compiler-ir-type zii).bits 0)
      (compiler-ir-smoke-ir-type-check (ast.AstType.I64) true)
      (compiler-ir-smoke-ir-type-check (ast.AstType.I32) true)
      (compiler-ir-smoke-ir-type-check (ast.AstType.I16) true)
      (compiler-ir-smoke-ir-type-check (ast.AstType.I8) true)
      (compiler-ir-smoke-ir-type-check (ast.AstType.U64) true)
      (compiler-ir-smoke-ir-type-check (ast.AstType.U32) true)
      (compiler-ir-smoke-ir-type-check (ast.AstType.U16) true)
      (compiler-ir-smoke-ir-type-check (ast.AstType.U8) true)
      (compiler-ir-smoke-ir-type-check (ast.AstType.F64) true)
      (compiler-ir-smoke-ir-type-check (ast.AstType.F32) true)
      (compiler-ir-smoke-ir-type-check (ast.AstType.Bool) true)
      (compiler-ir-smoke-ir-type-check (ast.AstType.Char) true)
      (compiler-ir-smoke-ir-type-check (ast.AstType.String) true)
      (compiler-ir-smoke-ir-type-check (ast.AstType.Str) true)
      (compiler-ir-smoke-ir-type-check (ast.AstType.Bytes) true)
      (compiler-ir-smoke-ir-type-check (ast.AstType.Unit) true)
      (compiler-ir-smoke-ir-type-check (ast.AstType.Never) true)
      (compiler-ir-smoke-ir-type-check (ast.AstType.Expr) true)
      (compiler-ir-smoke-ir-type-check (ast.AstType.ExprList) true)
      (compiler-ir-smoke-ir-type-word-cases-ok? 0 true)
      (compiler-ir-smoke-ir-type-word-cases-ok? 42 true)
      (compiler-ir-smoke-ir-type-word-cases-ok? max-inline true)
      (compiler-ir-smoke-ir-type-word-cases-ok? first-boxed false)
      (compiler-ir-smoke-ir-type-word-cases-ok? -1 false)
      (compiler-ir-smoke-ir-type-word-cases-ok? min-i64 false)
      (compiler-ir-smoke-ir-type-check (ast.AstType.Func 3 4) false)
      (compiler-ir-smoke-ir-type-check (ast.AstType.Array 5 8) false)
      (compiler-ir-smoke-ir-type-check (ast.AstType.Region 6 7) false)
      (compiler-ir-smoke-ir-type-check (ast.AstType.Ref 8 9) false)
      (compiler-ir-smoke-ir-type-check (ast.AstType.MutRef 10 11) false)
      (compiler-ir-smoke-ir-type-check (ast.AstType.EnumArgs 12 13) false)
      (compiler-ir-smoke-ir-type-check (ast.AstType.StructArgs 14 15) false)
      (compiler-ir-smoke-ir-type-check (ast.AstType.VarArgs 16 17) false)
      (compiler-ir-smoke-ir-type-check
        (ast.AstType.CFunc 18 (ast.AstCFunctionMode.NonNull))
        false)
      (compiler-ir-smoke-ir-type-check (ast.AstType.Invalidate 19 20) false)
      (compiler-ir-smoke-ir-type-check (ast.AstType.ElemPtr 24) false)
      (match (& cloned-func)
        [(Cast 7 _ from-ty to-ty)
          (and
            (compiler-ir-smoke-ast-type-exact-eq?
              (ast.AstType.Func 11 22)
              (compiler_ir_types.ir-type-unpack from-ty))
            (compiler-ir-smoke-ast-type-exact-eq?
              (ast.AstType.Struct -1)
              (compiler_ir_types.ir-type-unpack to-ty)))]
        [_ false]))))

(define (compiler-ir-smoke-dst-or-reference
  [instr : (& instr compiler_ir_types.CompilerIrInstr)]
  [none : i64]) : i64
  (match instr
    [(or (Mov dst _ _) (AddrOf dst _ _ _) (Lend dst _ _) (Gep dst _ _ _)
         (Load dst _ _) (Cast dst _ _ _) (Bitcast dst _ _ _) (BinOp dst _ _ _ _)
         (UnOp dst _ _ _) (LaneId dst _ _) (Splat dst _ _ _)
         (VectorReduce dst _ _ _ _) (MaskBinOp dst _ _ _ _) (MaskNot dst _ _)
         (MaskReduce dst _ _ _) (VectorLoad dst _ _ _ _) (TailMask dst _ _ _)
         (EntryArgc dst) (EntryArgv dst) (EntryEnvp dst) (CpuId dst _ _ _)
         (Xgetbv dst _) (Syscall dst _) (Call dst _ _ _) (Phi dst _ _)
         (Pack dst _ _) (Word dst _ _ _))
      dst]
    [(or (StoreOwned _ _ _) (StorePtr _ _ _) (CopyBytes _ _ _)
         (BoundsCheck _ _ _) (VectorStore _) (PredicatedStore _)
         (CallCAbiStoreResult _) (CallIndirectCAbiStoreResult _)
         (TailCall _ _ _) (Store _ _ _) (Jump _) (Branch _ _ _)
         (TotalEnumBranch _ _ _) (Return _) (TailCallIndirect _ _ _)
         (Switch _ _ _ _ _) (TotalEnumSwitch _ _ _ _ _))
      none]
    [(VectorBinOp p) p.dst]
    [(VectorUnOp p) p.dst]
    [(VectorPrefix p) p.dst]
    [(VectorCompare p) p.dst]
    [(Select p) p.dst]
    [(FloatMulAdd p) p.dst]
    [(PredicatedLoad p) p.dst]
    [(GatherLoad p) p.dst]
    [(VectorShuffle p) p.dst]
    [(VectorConvert p) p.dst]
    [(CallIndirect p) p.dst]
    [(CallIndirectC p) p.dst]
    [(SpmdCall p)
      (match (& p.result)
        [(Unit) none]
        [(Value dst _ _) dst])]))

(define (compiler-ir-smoke-dst-or-check
  [instr : compiler_ir_types.CompilerIrInstr]
  [expected-neg1 : i64]
  [expected-777 : i64]) : bool
  (and
    (= (compiler_ir_types.compiler-ir-instr-dst-or (& instr) -1) expected-neg1)
    (= (compiler_ir_types.compiler-ir-instr-dst-or (& instr) -777) expected-777)
    (= (compiler-ir-smoke-dst-or-reference (& instr) -1) expected-neg1)
    (= (compiler-ir-smoke-dst-or-reference (& instr) -777) expected-777)))

(define (compiler-ir-smoke-empty-cabi) : compiler_ir_types.CompilerIrCAbiReturnSlotSeq
  (compiler_ir_types.CompilerIrCAbiReturnSlotSeq
    (__tl_make-array compiler_ir_types.CompilerIrCAbiReturnSlot 0)
    0))

(define (compiler-ir-smoke-spmd-origin) : compiler_ir_types.CompilerIrSpmdCallOrigin
  (compiler_ir_types.CompilerIrSpmdCallOrigin.Imported
    (box
      (compiler_ir_types.CompilerIrImportedSpmdCall
        "smoke"
        "1.0.0"
        "smoke/h"
        "(-> i64)"
        "spmd-call-v2"
        "scalar"
        4
        ""
        ""
        -1
        "_tl_h"))))

(define (compiler-ir-smoke-dst-or-parity-ok?) : bool
  (let
    [v0 : compiler_ir_types.CompilerIrValue
      (compiler_ir_types.CompilerIrValue.I64 0)]
    [t0 : ast.AstType (ast.AstType.I64)]
    [lbl : i64 (compiler_ir_types.compiler-ir-label "bb")]
    (and
      (compiler-ir-smoke-dst-or-check
        (compiler_ir_types.CompilerIrInstr.Mov 100 v0 t0)
        100
        100)
      (compiler-ir-smoke-dst-or-check
        (compiler_ir_types.CompilerIrInstr.AddrOf 102 0 1 t0)
        102
        102)
      (compiler-ir-smoke-dst-or-check
        (compiler_ir_types.CompilerIrInstr.Lend 102 v0 t0)
        102
        102)
      (compiler-ir-smoke-dst-or-check
        (compiler_ir_types.ir-gep 103 v0 v0 t0)
        103
        103)
      (compiler-ir-smoke-dst-or-check
        (compiler_ir_types.CompilerIrInstr.Load 104 v0 t0)
        104
        104)
      (compiler-ir-smoke-dst-or-check
        (compiler_ir_types.ir-cast 105 v0 t0 t0)
        105
        105)
      (compiler-ir-smoke-dst-or-check
        (compiler_ir_types.ir-bitcast 106 v0 t0 t0)
        106
        106)
      (compiler-ir-smoke-dst-or-check
        (compiler_ir_types.ir-binop
          107
          (compiler_ir_types.CompilerIrBinOp.Add)
          v0
          v0
          t0)
        107
        107)
      (compiler-ir-smoke-dst-or-check
        (compiler_ir_types.CompilerIrInstr.UnOp
          108
          (compiler_ir_types.CompilerIrUnOp.Neg)
          v0
          t0)
        108
        108)
      (compiler-ir-smoke-dst-or-check
        (compiler_ir_types.CompilerIrInstr.LaneId 109 4 t0)
        109
        109)
      (compiler-ir-smoke-dst-or-check
        (compiler_ir_types.CompilerIrInstr.Splat 110 v0 4 t0)
        110
        110)
      (compiler-ir-smoke-dst-or-check
        (compiler_ir_types.ir-vector-reduce
          111
          (compiler_ir_types.CompilerIrVectorReduceOp.Sum)
          v0
          4
          t0)
        111
        111)
      (compiler-ir-smoke-dst-or-check
        (compiler_ir_types.CompilerIrInstr.MaskBinOp
          112
          (compiler_ir_types.CompilerIrMaskBinOp.And)
          v0
          v0
          4)
        112
        112)
      (compiler-ir-smoke-dst-or-check
        (compiler_ir_types.CompilerIrInstr.MaskNot 113 v0 4)
        113
        113)
      (compiler-ir-smoke-dst-or-check
        (compiler_ir_types.CompilerIrInstr.MaskReduce
          114
          (compiler_ir_types.CompilerIrMaskReduceOp.Any)
          v0
          4)
        114
        114)
      (compiler-ir-smoke-dst-or-check
        (compiler_ir_types.ir-vector-load 115 v0 v0 4 t0)
        115
        115)
      (compiler-ir-smoke-dst-or-check
        (compiler_ir_types.CompilerIrInstr.TailMask 116 v0 v0 4)
        116
        116)
      (compiler-ir-smoke-dst-or-check
        (compiler_ir_types.CompilerIrInstr.EntryArgc 117)
        117
        117)
      (compiler-ir-smoke-dst-or-check
        (compiler_ir_types.CompilerIrInstr.EntryArgv 118)
        118
        118)
      (compiler-ir-smoke-dst-or-check
        (compiler_ir_types.CompilerIrInstr.EntryEnvp 119)
        119
        119)
      (compiler-ir-smoke-dst-or-check
        (compiler_ir_types.CompilerIrInstr.CpuId 120 v0 v0 0)
        120
        120)
      (compiler-ir-smoke-dst-or-check
        (compiler_ir_types.CompilerIrInstr.Xgetbv 121 v0)
        121
        121)
      (compiler-ir-smoke-dst-or-check
        (compiler_ir_types.CompilerIrInstr.Syscall
          122
          (compiler_ir_types.CompilerIrCallArgs.Nil))
        122
        122)
      (compiler-ir-smoke-dst-or-check
        (compiler_ir_types.ir-call
          123
          lbl
          (compiler_ir_types.CompilerIrCallArgs.Nil)
          t0)
        123
        123)
      (compiler-ir-smoke-dst-or-check
        (compiler_ir_types.CompilerIrInstr.Phi
          124
          (compiler_ir_types.compiler-ir-phi-input-seq-empty)
          t0)
        124
        124)
      (compiler-ir-smoke-dst-or-check
        (compiler_ir_types.CompilerIrInstr.Pack
          125
          (compiler_ir_types.compiler-ir-value-seq-empty)
          t0)
        125
        125)
      (compiler-ir-smoke-dst-or-check
        (compiler_ir_types.CompilerIrInstr.Word 126 v0 0 t0)
        126
        126)
      (compiler-ir-smoke-dst-or-check
        (compiler_ir_types.CompilerIrInstr.StoreOwned v0 v0 t0)
        -1
        -777)
      (compiler-ir-smoke-dst-or-check
        (compiler_ir_types.CompilerIrInstr.StorePtr v0 v0 t0)
        -1
        -777)
      (compiler-ir-smoke-dst-or-check
        (compiler_ir_types.CompilerIrInstr.CopyBytes v0 v0 8)
        -1
        -777)
      (compiler-ir-smoke-dst-or-check
        (compiler_ir_types.CompilerIrInstr.BoundsCheck v0 v0 lbl)
        -1
        -777)
      (compiler-ir-smoke-dst-or-check
        (compiler_ir_types.CompilerIrInstr.VectorStore
          (box
            (compiler_ir_types.CompilerIrInstrVectorStorePayload v0 v0 v0 4 t0)))
        -1
        -777)
      (compiler-ir-smoke-dst-or-check
        (compiler_ir_types.CompilerIrInstr.PredicatedStore
          (box
            (compiler_ir_types.CompilerIrInstrPredicatedStorePayload
              v0
              v0
              v0
              v0
              4
              t0)))
        -1
        -777)
      (compiler-ir-smoke-dst-or-check
        (compiler_ir_types.ir-instr-call-cabi-store-result
          v0
          lbl
          (compiler_ir_types.CompilerIrCallArgs.Nil)
          (compiler-ir-smoke-empty-cabi))
        -1
        -777)
      (compiler-ir-smoke-dst-or-check
        (compiler_ir_types.ir-instr-call-indirect-cabi-store-result
          v0
          v0
          (compiler_ir_types.CompilerIrCallArgs.Nil)
          (compiler-ir-smoke-empty-cabi)
          (compiler_ir_types.ir-type-pack (Unit)))
        -1
        -777)
      (compiler-ir-smoke-dst-or-check
        (compiler_ir_types.CompilerIrInstr.TailCall
          lbl
          (compiler_ir_types.CompilerIrCallArgs.Nil)
          t0)
        -1
        -777)
      (compiler-ir-smoke-dst-or-check
        (compiler_ir_types.CompilerIrInstr.Store lbl v0 t0)
        -1
        -777)
      (compiler-ir-smoke-dst-or-check
        (compiler_ir_types.CompilerIrInstr.Jump lbl)
        -1
        -777)
      (compiler-ir-smoke-dst-or-check
        (compiler_ir_types.CompilerIrInstr.Branch v0 lbl lbl)
        -1
        -777)
      (compiler-ir-smoke-dst-or-check
        (compiler_ir_types.CompilerIrInstr.TotalEnumBranch v0 lbl lbl)
        -1
        -777)
      (compiler-ir-smoke-dst-or-check
        (compiler_ir_types.CompilerIrInstr.Return
          (compiler_ir_types.CompilerIrMaybeValue.No))
        -1
        -777)
      (compiler-ir-smoke-dst-or-check
        (compiler_ir_types.ir-tail-call-indirect
          v0
          (compiler_ir_types.CompilerIrCallArgs.Nil)
          t0)
        -1
        -777)
      (compiler-ir-smoke-dst-or-check
        (compiler_ir_types.CompilerIrInstr.Switch
          v0
          0
          (compiler-ir-switch-case-seq-empty)
          lbl
          (compiler_ir_types.ir-type-pack (I64)))
        -1
        -777)
      (compiler-ir-smoke-dst-or-check
        (compiler_ir_types.CompilerIrInstr.TotalEnumSwitch
          v0
          0
          (compiler-ir-switch-case-seq-empty)
          lbl
          lbl)
        -1
        -777)
      (compiler-ir-smoke-dst-or-check
        (compiler_ir_types.CompilerIrInstr.VectorBinOp
          (box
            (compiler_ir_types.CompilerIrInstrVectorBinOpPayload
              144
              (compiler_ir_types.CompilerIrBinOp.Add)
              v0
              v0
              4
              t0)))
        144
        144)
      (compiler-ir-smoke-dst-or-check
        (compiler_ir_types.CompilerIrInstr.VectorUnOp
          (box
            (compiler_ir_types.CompilerIrInstrVectorUnOpPayload
              145
              (compiler_ir_types.CompilerIrUnOp.Neg)
              v0
              (compiler_ir_types.CompilerIrMaybeValue.No)
              4
              t0)))
        145
        145)
      (compiler-ir-smoke-dst-or-check
        (compiler_ir_types.CompilerIrInstr.VectorPrefix
          (box
            (compiler_ir_types.CompilerIrInstrVectorPrefixPayload
              146
              (compiler_ir_types.CompilerIrVectorPrefixOp.Sum)
              v0
              v0
              4
              t0)))
        146
        146)
      (compiler-ir-smoke-dst-or-check
        (compiler_ir_types.CompilerIrInstr.VectorCompare
          (box
            (compiler_ir_types.CompilerIrInstrVectorComparePayload
              147
              (compiler_ir_types.CompilerIrBinOp.Eq)
              v0
              v0
              4
              t0)))
        147
        147)
      (compiler-ir-smoke-dst-or-check
        (compiler_ir_types.CompilerIrInstr.Select
          (box
            (compiler_ir_types.CompilerIrInstrSelectPayload 148 v0 v0 v0 4 t0)))
        148
        148)
      (compiler-ir-smoke-dst-or-check
        (compiler_ir_types.CompilerIrInstr.FloatMulAdd
          (box
            (compiler_ir_types.CompilerIrInstrFloatMulAddPayload
              149
              v0
              v0
              v0
              t0)))
        149
        149)
      (compiler-ir-smoke-dst-or-check
        (compiler_ir_types.CompilerIrInstr.PredicatedLoad
          (box
            (compiler_ir_types.CompilerIrInstrPredicatedLoadPayload
              150
              v0
              v0
              v0
              4
              t0)))
        150
        150)
      (compiler-ir-smoke-dst-or-check
        (compiler_ir_types.CompilerIrInstr.GatherLoad
          (box
            (compiler_ir_types.CompilerIrInstrGatherLoadPayload
              151
              v0
              v0
              v0
              0
              4
              t0)))
        151
        151)
      (compiler-ir-smoke-dst-or-check
        (compiler_ir_types.CompilerIrInstr.VectorShuffle
          (box
            (compiler_ir_types.CompilerIrInstrVectorShufflePayload
              152
              v0
              v0
              (compiler_ir_types.CompilerIrMaybeValue.No)
              v0
              4
              t0)))
        152
        152)
      (compiler-ir-smoke-dst-or-check
        (compiler_ir_types.ir-instr-call-indirect
          153
          v0
          (compiler_ir_types.CompilerIrCallArgs.Nil)
          t0
          t0)
        153
        153)
      (compiler-ir-smoke-dst-or-check
        (compiler_ir_types.ir-instr-call-indirect-c
          154
          v0
          (compiler_ir_types.CompilerIrCallArgs.Nil)
          (compiler_ir_types.ir-type-pack t0))
        154
        154)
      (compiler-ir-smoke-dst-or-check
        (compiler_ir_types.ir-instr-spmd-call-with-origin
          lbl
          (compiler_ir_types.CompilerIrSpmdBackend.Scalar)
          4
          v0
          (compiler_ir_types.compiler-ir-spmd-call-arg-seq-empty)
          (compiler_ir_types.CompilerIrSpmdCallResult.Unit)
          (compiler-ir-smoke-spmd-origin))
        -1
        -777)
      (compiler-ir-smoke-dst-or-check
        (compiler_ir_types.ir-instr-spmd-call-with-origin
          lbl
          (compiler_ir_types.CompilerIrSpmdBackend.Scalar)
          4
          v0
          (compiler_ir_types.compiler-ir-spmd-call-arg-seq-empty)
          (compiler_ir_types.CompilerIrSpmdCallResult.Value
            155
            (compiler_ir_types.CompilerIrSpmdValueClass.Uniform)
            t0)
          (compiler-ir-smoke-spmd-origin))
        155
        155))))

(define (compiler-ir-smoke-make-phi [g-sym : i64]) : compiler_ir_types.CompilerIrInstr
  (compiler_ir_types.CompilerIrInstr.Phi
    9
    (compiler_ir_types.compiler-ir-phi-input-seq-prepend
      (compiler_ir_types.CompilerIrValue.Var 13)
      (compiler_ir_types.compiler-ir-label "bb0")
      (&
        (compiler_ir_types.compiler-ir-phi-input-seq-prepend
          (compiler_ir_types.CompilerIrValue.GlobalAddr g-sym)
          (compiler_ir_types.compiler-ir-label "bb1")
          (&
            (compiler_ir_types.compiler-ir-phi-input-seq-prepend
              (compiler_ir_types.CompilerIrValue.I64 7)
              (compiler_ir_types.compiler-ir-label "bb2")
              (& (compiler_ir_types.compiler-ir-phi-input-seq-empty)))))))
    (ast.AstType.I64)))

;; Phi operands keep their PhiInput role in both use collections; the symbol
;; collection drops the var and both drop the constant.
(define (compiler-ir-smoke-phi-role-ok?) : bool
  (let
    [g-sym : i64 (compiler-ir-smoke-symbol-id "phi_global")]
    [phi : compiler_ir_types.CompilerIrInstr (compiler-ir-smoke-make-phi g-sym)]
    [all : compiler_ir_types.CompilerIrUseList
      (compiler_ir_types.compiler-ir-use-list-new)]
    [symbols : compiler_ir_types.CompilerIrUseList
      (compiler_ir_types.compiler-ir-use-list-new)]
    (compiler_ir_types.compiler-ir-instr-uses-into! (& phi) (&mut all))
    (compiler_ir_types.compiler-ir-instr-symbol-uses-into!
      (& phi)
      (&mut symbols))
    (and
      (= all.len 2)
      (compiler-ir-smoke-phi-use-is? (& all) 0 (VarUse) 13)
      (compiler-ir-smoke-phi-use-is? (& all) 1 (GlobalAddrUse) g-sym)
      (= symbols.len 1)
      (compiler-ir-smoke-phi-use-is? (& symbols) 0 (GlobalAddrUse) g-sym))))

(define (compiler-ir-smoke-phi-use-is?
  [uses : (& uses compiler_ir_types.CompilerIrUseList)]
  [index : i64]
  [kind : compiler_ir_types.CompilerIrUseKind]
  [id : i64]) : bool
  (let
    [use : compiler_ir_types.CompilerIrUse (array-ref uses.slots index)]
    (and
      (= use.role (compiler_ir_types.CompilerIrOperandRole.PhiInput))
      (= use.kind kind)
      (= use.id id))))

(define (compiler-ir-smoke-ir-type-primitive-ref-ok?
  [ty : ast.AstType]
  [primitive? : bool]) : bool
  (let
    [packed : compiler_ir_types.CompilerIrType
      (compiler_ir_types.ir-type-pack-primitive-ref (& ty))]
    (if primitive?
      (and
        (= packed.bits (compiler_ir_types.ir-type-pack ty).bits)
        (compiler_ir_types.ir-type-primitive? packed))
      (and
        (= packed.bits 39)
        (not (compiler_ir_types.ir-type-primitive? packed))
        (= (compiler_ir_types.ir-type-tag packed) 19)))))

(define (compiler-ir-smoke-switch-case-slots [lbl-a : i64] [lbl-b : i64]) : (__tl_dyn-array
    compiler_ir_types.CompilerIrSwitchCase)
  (__tl_make-array
    (let
      [first : compiler_ir_types.CompilerIrSwitchCase (Case 10 lbl-a)]
      first)
    (Case 20 lbl-b)))

(define (compiler-ir-smoke-switch-case-seq-bounds-ok?) : bool
  (let
    [empty-of : compiler_ir_types.CompilerIrSwitchCaseSeq
      (compiler_ir_types.compiler-ir-switch-case-seq-of
        (__tl_make-array compiler_ir_types.CompilerIrSwitchCase 0)
        0)]
    [zii : compiler_ir_types.CompilerIrSwitchCaseSeq
      (compiler_ir_types.CompilerIrSwitchCaseSeq
        (unsafe
          (int->ptr 0 : (Ptr compiler_ir_types.CompilerIrSwitchCase)))
        0)]
    [lbl-a : i64 (compiler_ir_types.compiler-ir-label "sw_a")]
    [lbl-b : i64 (compiler_ir_types.compiler-ir-label "sw_b")]
    [prefix0 : compiler_ir_types.CompilerIrSwitchCaseSeq
      (compiler_ir_types.compiler-ir-switch-case-seq-of
        (compiler-ir-smoke-switch-case-slots lbl-a lbl-b)
        0)]
    [prefix1 : compiler_ir_types.CompilerIrSwitchCaseSeq
      (compiler_ir_types.compiler-ir-switch-case-seq-of
        (compiler-ir-smoke-switch-case-slots lbl-a lbl-b)
        1)]
    [full : compiler_ir_types.CompilerIrSwitchCaseSeq
      (compiler_ir_types.compiler-ir-switch-case-seq-of
        (compiler-ir-smoke-switch-case-slots lbl-a lbl-b)
        2)]
    [cloned-zii : compiler_ir_types.CompilerIrSwitchCaseSeq
      (compiler_ir_types.clone-compiler-ir-switch-case-seq (& zii))]
    [cloned-full : compiler_ir_types.CompilerIrSwitchCaseSeq
      (compiler_ir_types.clone-compiler-ir-switch-case-seq (& full))]
    (and
      (= (compiler_ir_types.compiler-ir-switch-case-seq-count (& empty-of)) 0)
      (string.eq
        (compiler_ir_types.compiler-ir-switch-case-seq-render (& empty-of))
        "")
      (= (compiler_ir_types.compiler-ir-switch-case-seq-count (& zii)) 0)
      (string.eq
        (compiler_ir_types.compiler-ir-switch-case-seq-render (& zii))
        "")
      (= (compiler_ir_types.compiler-ir-switch-case-seq-count (& cloned-zii)) 0)
      (= (compiler_ir_types.compiler-ir-switch-case-seq-count (& prefix0)) 0)
      (= (compiler_ir_types.compiler-ir-switch-case-seq-count (& prefix1)) 1)
      (compiler-ir-switch-case-seq-entry-tag-label? (& prefix1) 0 10 "sw_a")
      (= (compiler_ir_types.compiler-ir-switch-case-seq-count (& full)) 2)
      (compiler-ir-switch-case-seq-entry-tag-label? (& full) 0 10 "sw_a")
      (compiler-ir-switch-case-seq-entry-tag-label? (& full) 1 20 "sw_b")
      (=
        (compiler_ir_types.compiler-ir-switch-case-seq-count (& cloned-full))
        2)
      (compiler-ir-switch-case-seq-entry-tag-label? (& cloned-full) 0 10 "sw_a")
      (compiler-ir-switch-case-seq-entry-tag-label? (& cloned-full) 1 20 "sw_b")
      (compiler-ir-smoke-ir-type-primitive-ref-ok? (ast.AstType.I64) true)
      (compiler-ir-smoke-ir-type-primitive-ref-ok? (ast.AstType.I32) true)
      (compiler-ir-smoke-ir-type-primitive-ref-ok? (ast.AstType.I16) true)
      (compiler-ir-smoke-ir-type-primitive-ref-ok? (ast.AstType.I8) true)
      (compiler-ir-smoke-ir-type-primitive-ref-ok? (ast.AstType.U64) true)
      (compiler-ir-smoke-ir-type-primitive-ref-ok? (ast.AstType.U32) true)
      (compiler-ir-smoke-ir-type-primitive-ref-ok? (ast.AstType.U16) true)
      (compiler-ir-smoke-ir-type-primitive-ref-ok? (ast.AstType.U8) true)
      (compiler-ir-smoke-ir-type-primitive-ref-ok? (ast.AstType.F64) true)
      (compiler-ir-smoke-ir-type-primitive-ref-ok? (ast.AstType.F32) true)
      (compiler-ir-smoke-ir-type-primitive-ref-ok? (ast.AstType.Bool) true)
      (compiler-ir-smoke-ir-type-primitive-ref-ok? (ast.AstType.Char) true)
      (compiler-ir-smoke-ir-type-primitive-ref-ok? (ast.AstType.String) true)
      (compiler-ir-smoke-ir-type-primitive-ref-ok? (ast.AstType.Str) true)
      (compiler-ir-smoke-ir-type-primitive-ref-ok? (ast.AstType.Bytes) true)
      (compiler-ir-smoke-ir-type-primitive-ref-ok? (ast.AstType.Unit) true)
      (compiler-ir-smoke-ir-type-primitive-ref-ok? (ast.AstType.Never) true)
      (compiler-ir-smoke-ir-type-primitive-ref-ok? (ast.AstType.Expr) true)
      (compiler-ir-smoke-ir-type-primitive-ref-ok? (ast.AstType.ExprList) true)
      (compiler-ir-smoke-ir-type-primitive-ref-ok? (ast.AstType.Ptr 1) false)
      (compiler-ir-smoke-ir-type-primitive-ref-ok? (ast.AstType.Struct 2) false)
      (compiler-ir-smoke-ir-type-primitive-ref-ok? (ast.AstType.Func 3 4) false)
      (compiler-ir-smoke-ir-type-primitive-ref-ok?
        (ast.AstType.Array 5 8)
        false)
      (compiler-ir-smoke-ir-type-primitive-ref-ok?
        (ast.AstType.CFunc 6 (ast.AstCFunctionMode.NonNull))
        false)
      (compiler-ir-smoke-ir-type-primitive-ref-ok?
        (ast.AstType.Invalidate 7 8)
        false))))

(define (main) : i64
  (unless (compiler-ir-smoke-compact-layout-ok?) (return 29))
  (unless (compiler-ir-smoke-ir-type-roundtrip-ok?) (return 31))
  (unless (compiler-ir-smoke-switch-case-seq-bounds-ok?) (return 33))
  (unless (compiler-ir-smoke-dst-or-parity-ok?) (return 32))
  (unless (compiler-ir-smoke-phi-role-ok?) (return 30))
  (let
    [frame-failure : i64 (compiler-ir-smoke-frame-exposure-failure)]
    [site-failure : i64 (compiler-ir-smoke-frame-site-failure)]
    [copy-failure : i64 (compiler-ir-smoke-frame-copy-failure)]
    (unless (= frame-failure 0) (return (+ 150 frame-failure)))
    (unless (= site-failure 0) (return (+ 180 site-failure)))
    (unless (= copy-failure 0) (return (+ 190 copy-failure))))
  (unless (compiler-ir-smoke-function-seq-roundtrip-ok?) (return 1))
  (unless (compiler-ir-smoke-reversed-compaction-ok?) (return 2))
  (unless (compiler-ir-smoke-spmd-call-shape-ok?) (return 3))
  (unless (compiler-ir-smoke-spmd-catalog-origin-ok?) (return 22))
  (unless (compiler-ir-smoke-spmd-catalog-mismatches-ok?) (return 23))
  (unless (compiler-ir-smoke-dense-function-params-ok?) (return 4))
  (unless (compiler-ir-smoke-global-extern-seq-roundtrip-ok?) (return 5))
  (unless (compiler-ir-smoke-access-helpers-ok?) (return 6))
  (unless (compiler-ir-smoke-runtime-effect-self-test-ok?) (return 7))
  (unless (compiler-ir-smoke-slice-type-render-clone-ok?) (return 8))
  (unless (compiler-ir-smoke-derived-symbol-table-ok?) (return 9))
  (unless (compiler-ir-smoke-structural-lifetime-render-ok?) (return 10))
  (unless (compiler-ir-smoke-structural-type-variable-render-ok?) (return 26))
  (unless (compiler-ir-smoke-source-spans-escape-ok?) (return 11))
  (unless (compiler-ir-smoke-label-table-growth-ok?) (return 28))
  (let
    [representation-failure : i64
      (compiler-ir-smoke-representation-index-failure)]
    (unless (= representation-failure 0) (return (+ 11 representation-failure))))
  (let
    [consolidated-failure : i64
      (compiler-ir-smoke-representation-index-consolidated-failure)]
    (unless (= consolidated-failure 0) (return (+ 40 consolidated-failure))))
  (let
    [geometric-failure : i64
      (compiler-ir-smoke-representation-index-geometric-growth-failure)]
    (unless (= geometric-failure 0) (return (+ 60 geometric-failure))))
  (unless (compiler-ir-smoke-store-owned-ok?) (return 21))
  (unless (compiler-ir-smoke-call-arg-map-ok?) (return 22))
  (unless (compiler-ir-smoke-spmd-map-ok?) (return 23))
  (unless (compiler-ir-smoke-value-seq-map-ok?) (return 24))
  (unless (= (compiler-ir-smoke-operand-api-failure) 0) (return 25))
  (unless (compiler-ir-smoke-operand-variant-coverage-ok?) (return 43))
  (unless (compiler-ir-smoke-operand-extra-literals-ok?) (return 44))
  (unless (compiler-ir-smoke-operand-all-projections-ok?) (return 45))
  (unless (compiler-ir-smoke-operand-short-split-all-ok?) (return 46))
  (unless (compiler-ir-smoke-operand-rewrite-all-ok?) (return 47))
  (unless (compiler-ir-smoke-operand-optimizer-all-ok?) (return 48))
  (unless (compiler-ir-smoke-operand-liveness-all-ok?) (return 49))
  (let
    [private-abi-failure : i64 (compiler-ir-smoke-spmd-private-abi-failure)]
    (unless (= private-abi-failure 0) (return (+ 100 private-abi-failure))))
  (compiler-ir-effect-self-test))