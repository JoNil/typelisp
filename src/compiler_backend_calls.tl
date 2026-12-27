;; compiler_backend_calls.tl - Call, argument-move, allocation and switch emission.
(import compiler_backend_scalar as be_scalar)
(import compiler_backend_peephole as be_peephole)
(import compiler_backend_simd as be_simd)
(import compiler_backend_operands as be_operand)
(import compiler_backend_program_facts as be_facts)
(import compiler_backend_state as be_state)
(import stdlib.iterator)
(import compiler_ir_types)
(import compiler_ast_types)
(import compiler_builtin_ids as cbi)
(import compiler_diagnostic)
(import compiler_abi)
(import compiler_regalloc)
(import compiler_liveness)
(import compiler_optimize)
(import compiler_parallel_move as pmove)
(import compiler_backend_runtime_common as runtime_common)
(import stdlib.string)
(import compiler_str_cat as str_cat)
(import compiler_owned_view as owned_view)

;; Float argument loads stay on the String emitter (a cold family next to the
;; scalar loads); the sequence buffer takes their text in one append.
(define (compiler-backend-emit-load-float-value-into
  [out : (&mut out be_state.CompilerBackendAsmBuf)]
  [assignments : compiler_regalloc.CompilerRegAssignmentTable]
  [value : compiler_ir_types.CompilerIrValue]
  [ty : compiler_ast_types.AstType]
  [reg : String]
  [backend-state : be_state.CompilerBackendState]) : be_state.ResultCompilerBackend
  (let
    [head
      (try
        (be_operand.compiler-backend-emit-load-float-value
          assignments
          value
          ty
          reg
          backend-state))]
    (be_state.compiler-backend-asm-append out head)
    (Ok "")))

(define (compiler-backend-fast-alloc-size
  [args : (& compiler_ir_types.CompilerIrCallArgs)]) : i64
  (match args
    [(One (I64 size))
      (if (or (<= size 0) (> size 64))
        0
        (* (/ (+ size 7) 8) 8))]
    [_ 0]))

(define (compiler-backend-fast-alloc-symbol
  [backend-state : be_state.CompilerBackendState]
  [size : i64]) : String
  (runtime_common.compiler-backend-runtime-fast-alloc-label
    size
    (be_state.compiler-backend-state-external-runtime? backend-state)))

(define (compiler-backend-param-list-from-types
  [type-segment-bases : i64]
  [types : (& types compiler_ast_types.AstTypeList)]
  [idx : i64]) : compiler_ir_types.CompilerIrParamSeq
  (let
    [builder : compiler_ir_types.CompilerIrParamBuilder
      (compiler_ir_types.compiler-ir-param-builder-with-capacity
        (- (compiler_ast_types.ast-type-list-len (& types)) idx))]
    (compiler-backend-param-list-from-types-into!
      type-segment-bases
      (& types)
      idx
      (&mut builder))
    (compiler_ir_types.compiler-ir-param-builder-to-seq builder)))

(define (compiler-backend-param-list-from-types-into!
  [type-segment-bases : i64]
  [types : (& types compiler_ast_types.AstTypeList)]
  [idx : i64]
  [builder : (&mut builder compiler_ir_types.CompilerIrParamBuilder)]) : unit
  (unless
    (>= idx (compiler_ast_types.ast-type-list-len types))
    (compiler_ir_types.compiler-ir-param-builder-push!
      builder
      (compiler_ir_types.CompilerIrParam.Param
        (str_cat.str-cat "arg" (string.int->string idx))
        (compiler_ast_types.ast-type-segment-bases-get
          type-segment-bases
          (compiler_ast_types.ast-type-list-get
            types
            idx
            (compiler_ast_types.ast-type-id-fallback)))
        idx))
    (compiler-backend-param-list-from-types-into!
      type-segment-bases
      types
      (+ idx 1)
      builder)))

;; System V assigns a two-eightbyte aggregate atomically. Test both required
;; register banks before consuming either one: if one word cannot be assigned,
;; the caller/callee must put both words on the stack and roll both cursors back.
(define (compiler-backend-linux-group-register-banks-fit-ref?
  [type-segment-bases : i64]
  [target : be_state.CompilerBackendTarget]
  [convention : compiler_abi.CompilerCallConvention]
  [program-index : be_state.CompilerBackendProgramIndex]
  [ty : (& ty compiler_ast_types.AstType)]
  [int-idx : i64]
  [float-idx : i64]
  [position : i64]) : bool
  (let
    [w0-sse : bool
      (be_facts.compiler-backend-group-word-sse?
        type-segment-bases
        program-index
        ty
        0)]
    [int1 : i64
      (if w0-sse
        int-idx
        (+ int-idx 1))]
    [float1 : i64
      (if w0-sse
        (+ float-idx 1)
        float-idx)]
    [w1-sse : bool
      (be_facts.compiler-backend-group-word-sse?
        type-segment-bases
        program-index
        ty
        1)]
    (and
      (be_state.compiler-backend-target-sysv-aggregates? target convention)
      (not
        (be_scalar.compiler-backend-stack-call-arg-for-banks?
          target
          convention
          w0-sse
          int-idx
          float-idx
          position))
      (not
        (be_scalar.compiler-backend-stack-call-arg-for-banks?
          target
          convention
          w1-sse
          int1
          float1
          (+ position 1))))))

(define (compiler-backend-linux-group-register-banks-fit?
  [type-segment-bases : i64]
  [target : be_state.CompilerBackendTarget]
  [convention : compiler_abi.CompilerCallConvention]
  [program-index : be_state.CompilerBackendProgramIndex]
  [ty : (& compiler_ast_types.AstType)]
  [int-idx : i64]
  [float-idx : i64]
  [position : i64]) : bool
  (compiler-backend-linux-group-register-banks-fit-ref?
    type-segment-bases
    target
    convention
    program-index
    ty
    int-idx
    float-idx
    position))

(define (compiler-backend-extern-call-info-fixed-count [info : i64]) : i64
  (- (/ info 4) 1))

(define (compiler-backend-runtime-param-types-id [name-id : i64]) : compiler_ast_types.AstTypeList
  (cond
    [(cbi.compiler-builtin-backend-tl-array-zero-id? name-id)
      (compiler_ast_types.ast-type-cons
        (& (compiler_ast_types.ast-ty-mut-ptr (& (U8))))
        (&
          (compiler_ast_types.ast-type-cons
            (& (I64))
            (& (compiler_ast_types.ast-type-list-new)))))]
    [(cbi.compiler-builtin-backend-tl-mem-fill8-id? name-id)
      (compiler_ast_types.ast-type-cons
        (& (compiler_ast_types.ast-ty-mut-ptr (& (U8))))
        (&
          (compiler_ast_types.ast-type-cons
            (& (I64))
            (&
              (compiler_ast_types.ast-type-cons
                (& (U64))
                (& (compiler_ast_types.ast-type-list-new)))))))]
    [(cbi.compiler-builtin-backend-tl-mem-copy-fwd-id? name-id)
      (compiler_ast_types.ast-type-cons
        (& (compiler_ast_types.ast-ty-mut-ptr (& (U8))))
        (&
          (compiler_ast_types.ast-type-cons
            (& (compiler_ast_types.ast-ty-ptr (& (U8))))
            (&
              (compiler_ast_types.ast-type-cons
                (& (I64))
                (& (compiler_ast_types.ast-type-list-new)))))))]
    [(cbi.compiler-builtin-backend-tl-mem-copy8-fwd-id? name-id)
      (compiler_ast_types.ast-type-cons
        (& (compiler_ast_types.ast-ty-mut-ptr (& (U8))))
        (&
          (compiler_ast_types.ast-type-cons
            (& (compiler_ast_types.ast-ty-ptr (& (U8))))
            (&
              (compiler_ast_types.ast-type-cons
                (& (I64))
                (& (compiler_ast_types.ast-type-list-new)))))))]
    [else (compiler_ast_types.ast-type-list-new)]))

(define (compiler-backend-varargs-linux-vector-count
  [type-segment-bases : i64]
  [types : (& compiler_ast_types.AstTypeList)]
  [float-idx : i64]
  [count : i64]) : i64
  (compiler-backend-varargs-linux-vector-count-at
    type-segment-bases
    (& types)
    float-idx
    count))

(define (compiler-backend-varargs-linux-vector-count-at
  [type-segment-bases : i64]
  [types : (& types compiler_ast_types.AstTypeList)]
  [float-idx : i64]
  [count : i64]) : i64
  (for [index (iterator.range 0 (compiler_ast_types.ast-type-list-len types))]
    (let
      [ty : compiler_ast_types.AstType
        (compiler_ast_types.ast-type-segment-bases-get
          type-segment-bases
          (compiler_ast_types.ast-type-list-get
            types
            index
            (compiler_ast_types.ast-type-id-fallback)))]
      [is-float : bool (be_operand.compiler-backend-float-type? ty)]
      [next-float : i64
        (if is-float
          (+ float-idx 1)
          float-idx)]
      [next-count : i64
        (if (and
          is-float
          (<
            float-idx
            (compiler_abi.compiler-abi-float-arg-register-count
              Linux
              (Platform))))
          (+ count 1)
          count)]
      (set! float-idx next-float)
      (set! count next-count)))
  count)

(define (compiler-backend-windows-vararg-int-reg [position : i64]) : String
  (compiler_abi.compiler-abi-gp-arg-register Windows (Platform) position))

(define (compiler-backend-windows-vararg-dup-asm
  [type-segment-bases : i64]
  [types : (& compiler_ast_types.AstTypeList)]
  [fixed-count : i64]
  [position : i64]) : String
  (compiler-backend-windows-vararg-dup-asm-at
    type-segment-bases
    (& types)
    fixed-count
    position))

(define (compiler-backend-windows-vararg-dup-asm-at
  [type-segment-bases : i64]
  [types : (& types compiler_ast_types.AstTypeList)]
  [fixed-count : i64]
  [position : i64]) : String
  (if (>= position (compiler_ast_types.ast-type-list-len types))
    ""
    (let
      [ty : compiler_ast_types.AstType
        (compiler_ast_types.ast-type-segment-bases-get
          type-segment-bases
          (compiler_ast_types.ast-type-list-get
            types
            position
            (compiler_ast_types.ast-type-id-fallback)))]
      [tail : String
        (compiler-backend-windows-vararg-dup-asm-at
          type-segment-bases
          types
          fixed-count
          (+ position 1))]
      [reg : String (compiler-backend-windows-vararg-int-reg position)]
      (if (and
        (>= position fixed-count)
        (<
          position
          (compiler_abi.compiler-abi-gp-arg-register-count Windows (Platform)))
        (be_operand.compiler-backend-float-type? ty))
        (str_cat.str-cat
          "    movq %xmm"
          (string.int->string position)
          ", "
          reg
          "\n"
          tail)
        tail))))

(define (compiler-backend-varargs-pre-call
  [type-segment-bases : i64]
  [target : be_state.CompilerBackendTarget]
  [extern-call-info : i64]
  [param-types : (& compiler_ast_types.AstTypeList)]) : String
  (let
    [fixed-count : i64
      (compiler-backend-extern-call-info-fixed-count extern-call-info)]
    (if (< fixed-count 0)
      ""
      (if (compiler_abi.compiler-abi-varargs-vector-count-in-al?
        (be_state.compiler-backend-target-abi target)
        (Platform))
        (str_cat.str-cat
          "    movb $"
          (string.int->string
            (compiler-backend-varargs-linux-vector-count
              type-segment-bases
              param-types
              0
              0))
          ", %al\n")
        (compiler-backend-windows-vararg-dup-asm
          type-segment-bases
          param-types
          fixed-count
          0)))))

(define (compiler-backend-call-param-types-index
  [name : i64]
  [index : be_state.CompilerBackendProgramIndex]) : compiler_ast_types.AstTypeList
  (match (be_facts.compiler-backend-index-signature index name)
    [(Some param-types _) param-types]
    [(No) (compiler-backend-runtime-param-types-id name)]))

(define (compiler-backend-stack-slots-for-size [size : i64]) : i64
  (if (<= size 0)
    0
    (/ (+ size 7) 8)))

(define (compiler-backend-private-memory-type?
  [type-segment-bases : i64]
  [target : be_state.CompilerBackendTarget]
  [convention : compiler_abi.CompilerCallConvention]
  [c-abi? : bool]
  [ty : (& compiler_ast_types.AstType)]) : bool
  (and
    (not c-abi?)
    (be_state.compiler-backend-target-sysv-aggregates? target convention)
    (> (be_facts.compiler-backend-abi-memory-size-ref type-segment-bases ty) 0)))

;; The size of the struct that the C argument at `index` passes by value in
;; memory, or 0. Lowering writes such an argument as three values: its address,
;; its size and `(Unit)`. No other C argument is `(Unit)`, so the marker finds the
;; struct wherever earlier arguments put it.
(define (compiler-backend-c-memory-arg-size
  [target : be_state.CompilerBackendTarget]
  [c-abi? : bool]
  [args : (& compiler_ir_types.CompilerIrCallArgs)]
  [index : i64]) : i64
  (if (and
    c-abi?
    (be_state.compiler-backend-target-sysv-aggregates? target (Platform))
    (< (+ index 2) (compiler_ir_types.compiler-ir-call-args-count args)))
    (match (be_facts.compiler-backend-call-arg-at args (+ index 2))
      [(Unit)
        (match (be_facts.compiler-backend-call-arg-at args (+ index 1))
          [(I64 size) size]
          [_ 0])]
      [_ 0])
    0))

;; Advance ABI bank cursor `banks = [int-idx, float-idx, position, stack-idx]`
;; by one parameter/argument of type `ty`. Returns the incoming/outgoing stack
;; slot index (`>= 0`) when `ty` is a scalar/float stack argument, or `-1`
;; otherwise (register arg, register-group arg, or SysV memory aggregate).
(define (compiler-backend-abi-bank-step!
  [type-segment-bases : i64]
  [target : be_state.CompilerBackendTarget]
  [convention : compiler_abi.CompilerCallConvention]
  [program-index : be_state.CompilerBackendProgramIndex]
  [ty : (& compiler_ast_types.AstType)]
  [banks : (&mut banks (Array i64 4))]) : i64
  (let
    [int-idx : i64 (array-ref banks 0)]
    [float-idx : i64 (array-ref banks 1)]
    [position : i64 (array-ref banks 2)]
    [stack-idx : i64 (array-ref banks 3)]
    [is-float : bool (be_operand.compiler-backend-float-type? ty)]
    [private-memory-size : i64
      (be_facts.compiler-backend-abi-memory-size-ref type-segment-bases ty)]
    (cond
      [(and
        (be_state.compiler-backend-target-sysv-aggregates? target convention)
        (> private-memory-size 0))
        (set! (array-ref banks 2) (+ position 1))
        (set!
          (array-ref banks 3)
          (+
            stack-idx
            (compiler-backend-stack-slots-for-size private-memory-size)))
        (- 0 1)]
      [(be_facts.compiler-backend-group-type?
        type-segment-bases
        program-index
        ty)
        (let
          [linux-group-fits : bool
            (compiler-backend-linux-group-register-banks-fit-ref?
              type-segment-bases
              target
              convention
              program-index
              ty
              int-idx
              float-idx
              position)]
          [w0-sse : bool
            (be_facts.compiler-backend-group-word-sse?
              type-segment-bases
              program-index
              ty
              0)]
          [w0-stack : bool
            (be_scalar.compiler-backend-stack-call-arg-for-banks?
              target
              convention
              w0-sse
              int-idx
              float-idx
              position)]
          [int1 : i64
            (if w0-sse
              int-idx
              (+ int-idx 1))]
          [float1 : i64
            (if w0-sse
              (+ float-idx 1)
              float-idx)]
          [stack1 : i64
            (if w0-stack
              (+ stack-idx 1)
              stack-idx)]
          [w1-sse : bool
            (be_facts.compiler-backend-group-word-sse?
              type-segment-bases
              program-index
              ty
              1)]
          [w1-stack : bool
            (be_scalar.compiler-backend-stack-call-arg-for-banks?
              target
              convention
              w1-sse
              int1
              float1
              (+ position 1))]
          (if (and
            (be_state.compiler-backend-target-sysv-aggregates?
              target
              convention)
            (not linux-group-fits))
            (begin
              (set! (array-ref banks 2) (+ position 2))
              (set! (array-ref banks 3) (+ stack-idx 2)))
            (begin
              (set!
                (array-ref banks 0)
                (if w1-sse
                  int1
                  (+ int1 1)))
              (set!
                (array-ref banks 1)
                (if w1-sse
                  (+ float1 1)
                  float1))
              (set! (array-ref banks 2) (+ position 2))
              (set!
                (array-ref banks 3)
                (if w1-stack
                  (+ stack1 1)
                  stack1)))))
        (- 0 1)]
      [else
        (let
          [on-stack? : bool
            (be_scalar.compiler-backend-stack-call-arg-for-banks?
              target
              convention
              is-float
              int-idx
              float-idx
              position)]
          (set!
            (array-ref banks 0)
            (if is-float
              int-idx
              (+ int-idx 1)))
          (set!
            (array-ref banks 1)
            (if is-float
              (+ float-idx 1)
              float-idx))
          (set! (array-ref banks 2) (+ position 1))
          (when on-stack? (set! (array-ref banks 3) (+ stack-idx 1)))
          (if on-stack?
            stack-idx
            (- 0 1)))])))

(define (compiler-backend-call-stack-arg-count
  [type-segment-bases : i64]
  [target : be_state.CompilerBackendTarget]
  [convention : compiler_abi.CompilerCallConvention]
  [args : (& compiler_ir_types.CompilerIrCallArgs)]
  [types : (& types compiler_ast_types.AstTypeList)]
  [c-abi? : bool]
  [arg-index : i64]
  [int-idx : i64]
  [float-idx : i64]
  [position : i64]
  [stack-count : i64]
  [program-index : be_state.CompilerBackendProgramIndex]) : i64
  (if (>= arg-index (compiler_ir_types.compiler-ir-call-args-count args))
    stack-count
    (let
      [arg-ty : compiler_ast_types.AstType
        (if (< arg-index (compiler_ast_types.ast-type-list-len (& types)))
          (compiler_ast_types.ast-type-segment-bases-get
            type-segment-bases
            (compiler_ast_types.ast-type-list-get
              (& types)
              arg-index
              (compiler_ast_types.ast-type-id-fallback)))
          (I64))]
      [is-float : bool (be_operand.compiler-backend-float-type? arg-ty)]
      [memory-size : i64
        (compiler-backend-c-memory-arg-size target c-abi? args arg-index)]
      [private-memory-size : i64
        (if (not c-abi?)
          (be_facts.compiler-backend-abi-memory-size-ref
            type-segment-bases
            arg-ty)
          0)]
      ;; A register-group arg occupies two ABI word positions and, when it does
      ;; not fit in the required register banks, two stack slots -- mirror exactly
      ;; what emit-call-args does so the reserved frame space matches. That
      ;; includes Windows: emit-call-args groups on BOTH targets (indexing by
      ;; `position` there), so counting a Windows group arg as one scalar slot
      ;; made tail-call stack accounting diverge from emission.
      (cond
        [(and
            (be_state.compiler-backend-target-sysv-aggregates?
              target
              convention)
            (> private-memory-size 0))
          (compiler-backend-call-stack-arg-count
            type-segment-bases
            target
            convention
            args
            types
            c-abi?
            (+ arg-index 1)
            int-idx
            float-idx
            (+ position 1)
            (+
              stack-count
              (compiler-backend-stack-slots-for-size private-memory-size))
            program-index)]
        [(> memory-size 0)
          (compiler-backend-call-stack-arg-count
            type-segment-bases
            target
            convention
            args
            types
            c-abi?
            (+ arg-index 3)
            int-idx
            float-idx
            (+ position 1)
            (+ stack-count (compiler-backend-stack-slots-for-size memory-size))
            program-index)]
        [(be_facts.compiler-backend-group-type?
            type-segment-bases
            program-index
            arg-ty)
          (let
            [linux-group-fits : bool
              (compiler-backend-linux-group-register-banks-fit?
                type-segment-bases
                target
                convention
                program-index
                arg-ty
                int-idx
                float-idx
                position)]
            [w0-sse : bool
              (be_facts.compiler-backend-group-word-sse?
                type-segment-bases
                program-index
                arg-ty
                0)]
            [w0-stack : bool
              (be_scalar.compiler-backend-stack-call-arg-for-banks?
                target
                convention
                w0-sse
                int-idx
                float-idx
                position)]
            [int1 : i64
              (if w0-sse
                int-idx
                (+ int-idx 1))]
            [float1 : i64
              (if w0-sse
                (+ float-idx 1)
                float-idx)]
            [pos1 : i64 (+ position 1)]
            [w1-sse : bool
              (be_facts.compiler-backend-group-word-sse?
                type-segment-bases
                program-index
                arg-ty
                1)]
            [w1-stack : bool
              (be_scalar.compiler-backend-stack-call-arg-for-banks?
                target
                convention
                w1-sse
                int1
                float1
                pos1)]
            (if (and
              (be_state.compiler-backend-target-sysv-aggregates?
                target
                convention)
              (not linux-group-fits))
              (compiler-backend-call-stack-arg-count
                type-segment-bases
                target
                convention
                args
                types
                c-abi?
                (+ arg-index 1)
                int-idx
                float-idx
                (+ position 2)
                (+ stack-count 2)
                program-index)
              (compiler-backend-call-stack-arg-count
                type-segment-bases
                target
                convention
                args
                types
                c-abi?
                (+ arg-index 1)
                (if w1-sse
                  int1
                  (+ int1 1))
                (if w1-sse
                  (+ float1 1)
                  float1)
                (+ position 2)
                (+
                  stack-count
                  (+
                    (if w0-stack
                      1
                      0)
                    (if w1-stack
                      1
                      0)))
                program-index)))]
        [else
          (compiler-backend-call-stack-arg-count
            type-segment-bases
            target
            convention
            args
            types
            c-abi?
            (+ arg-index 1)
            (if is-float
              int-idx
              (+ int-idx 1))
            (if is-float
              (+ float-idx 1)
              float-idx)
            (+ position 1)
            (if (be_scalar.compiler-backend-stack-call-arg-for-banks?
              target
              convention
              is-float
              int-idx
              float-idx
              position)
              (+ stack-count 1)
              stack-count)
            program-index)]))))

;; Build the synthetic var-id set used by closure-entry adapters. Unlike an
;; ordinary IR function, an adapter is emitted directly from its signature, so
;; it never passes through regalloc's function-group scan. Its parameter homes
;; still need the group classification: otherwise word 1 of parameter N falls
;; back to scalar slot N+1 and aliases word 0 of the following parameter.
(define (compiler-backend-type-list-group-vars-at
  [type-segment-bases : i64]
  [types : (& types compiler_ast_types.AstTypeList)]
  [program-index : be_state.CompilerBackendProgramIndex]
  [index : i64]
  [out : compiler_liveness.CompilerLiveI64Set]) : compiler_liveness.CompilerLiveI64Set
  (if (>= index (compiler_ast_types.ast-type-list-len types))
    out
    (compiler-backend-type-list-group-vars-at
      type-segment-bases
      types
      program-index
      (+ index 1)
      (if (let
        [ty
          (compiler_ast_types.ast-type-segment-bases-get
            type-segment-bases
            (compiler_ast_types.ast-type-list-get
              types
              index
              (compiler_ast_types.ast-type-id-fallback)))]
        (be_facts.compiler-backend-group-type?
          type-segment-bases
          program-index
          ty))
        (compiler_liveness.compiler-live-set-insert out index)
        out))))

(define (compiler-backend-type-list-group-vars
  [type-segment-bases : i64]
  [types : (& types compiler_ast_types.AstTypeList)]
  [program-index : be_state.CompilerBackendProgramIndex]) : compiler_liveness.CompilerLiveI64Set
  (compiler-backend-type-list-group-vars-at
    type-segment-bases
    (& types)
    program-index
    0
    (compiler_liveness.compiler-live-set-empty)))

;; Stack-passed outgoing argument bytes for one call. This is the layout size,
;; not necessarily a per-call %rsp adjustment: Linux/Win64 reserve the maximum
;; needed outgoing area in the prologue frame.
(define (compiler-backend-call-stack-arg-space
  [type-segment-bases : i64]
  [target : be_state.CompilerBackendTarget]
  [convention : compiler_abi.CompilerCallConvention]
  [args : (& compiler_ir_types.CompilerIrCallArgs)]
  [types : (& compiler_ast_types.AstTypeList)]
  [c-abi? : bool]
  [program-index : be_state.CompilerBackendProgramIndex]) : i64
  (let
    [stack-count : i64
      (compiler-backend-call-stack-arg-count
        type-segment-bases
        target
        convention
        args
        types
        c-abi?
        0
        0
        0
        0
        0
        program-index)]
    (if (= stack-count 0)
      0
      (be_operand.compiler-backend-round-up-16 (* stack-count 8)))))

;; Offset where a C-ABI sret base can be saved without clobbering outgoing args.
;; Windows must skip the callee shadow space as well as stack args because the
;; callee owns the shadow area during the call.
(define (compiler-backend-call-stack-arg-layout-space
  [type-segment-bases : i64]
  [target : be_state.CompilerBackendTarget]
  [convention : compiler_abi.CompilerCallConvention]
  [args : (& compiler_ir_types.CompilerIrCallArgs)]
  [types : (& compiler_ast_types.AstTypeList)]
  [c-abi? : bool]
  [program-index : be_state.CompilerBackendProgramIndex]) : i64
  (+
    (be_facts.compiler-backend-outgoing-shadow-space target convention)
    (compiler-backend-call-stack-arg-space
      type-segment-bases
      target
      convention
      args
      types
      c-abi?
      program-index)))

;; The physical argument types of a private scalar SPMD call: the active mask
;; precedes the source helper parameters.
(define (compiler-backend-spmd-scalar-call-types
  [args : (& compiler_ir_types.CompilerIrSpmdCallArgSeq)]) : compiler_ast_types.AstTypeList
  (compiler_ast_types.ast-type-cons
    (& (Bool))
    (& (compiler-backend-spmd-call-types-from args 0 false))))

;; The argument types of a closure call. The emitter, the outgoing-area planner
;; and the closure entry adapter all classify the same physical signature.
(define (compiler-backend-closure-call-param-types
  [type-segment-bases : i64]
  [signature : (& compiler_ast_types.AstType)]) : compiler_ast_types.AstTypeList
  (match (be_facts.compiler-backend-program-index-extern-signature
    type-segment-bases
    (deref signature))
    [(Some param-types _) param-types]
    [(No) (compiler_ast_types.ast-type-list-new)]))

(define (compiler-backend-emit-scalar-stack-call-arg-into
  [out : (&mut out be_state.CompilerBackendAsmBuf)]
  [type-segment-bases : i64]
  [target : be_state.CompilerBackendTarget]
  [convention : compiler_abi.CompilerCallConvention]
  [assignments : compiler_regalloc.CompilerRegAssignmentTable]
  [value : compiler_ir_types.CompilerIrValue]
  [arg-ty : compiler_ast_types.AstType]
  [is-float : bool]
  [stack-idx : i64]
  [backend-state : be_state.CompilerBackendState]) : be_state.ResultCompilerBackend
  (let
    [slot : String
      (str_cat.str-cat
        (string.int->string
          (be_facts.compiler-backend-outgoing-stack-arg-store-offset
            target
            convention
            stack-idx
            8
            backend-state))
        "(%rsp)\n")]
    (if is-float
      (let
        [scav : String
          (be_scalar.compiler-backend-stack-call-arg-stage backend-state)]
        [gp-part : String
          (be_scalar.compiler-backend-float-bits-gp-reg
            type-segment-bases
            scav
            arg-ty)]
        [head
          (try
            (be_scalar.compiler-backend-emit-load-float-bits-to-gp
              type-segment-bases
              assignments
              value
              arg-ty
              scav
              backend-state))]
        (be_state.compiler-backend-asm-append out head)
        (be_state.compiler-backend-asm-append5
          out
          "    "
          (be_scalar.compiler-backend-float-bits-load-mnemonic
            type-segment-bases
            arg-ty)
          " "
          gp-part
          ", ")
        (be_state.compiler-backend-asm-append out slot)
        (Ok ""))
      (match (be_operand.compiler-backend-immediate-operand backend-state value)
        [(Some imm)
          (be_state.compiler-backend-asm-append4 out "    movq " imm ", " slot)
          (Ok "")]
        [(No)
          (let
            [scav : String
              (be_scalar.compiler-backend-stack-call-arg-stage backend-state)]
            [_
              (try
                (be_operand.compiler-backend-emit-load-value-into
                  out
                  assignments
                  value
                  (be_scalar.compiler-backend-register-spelling scav)
                  backend-state))]
            (be_state.compiler-backend-asm-append4
              out
              "    movq "
              scav
              ", "
              slot)
            (Ok ""))]))))

;; --- Sound register-arg parallel move (option b) ---------------------------
;; Direct/indirect call args can be register-eligible (regalloc only leaves them
;; eligible when every user arg is GP-register passed within that call shape's
;; target ABI arg-register window). Then one arg's source register can be another
;; arg's destination arg
;; register, so the naive ascending marshalling could clobber a source before it
;; is read. This emits the GP-register arg loads in a safe order, breaking cycles
;; through %r11 (the marshalling scratch, never an arg register). It runs ONLY
;; when a real source/dest conflict exists; the overwhelming common case
;; (self-moves / memory sources) falls through to the byte-identical naive path.
(defenum CompilerBackendArgMoveSource
  (BackendArgMoveValue compiler_ir_types.CompilerIrValue)
  ;; A float argument's value, bound for an XMM argument register; the flag
  ;; marks an f32. GP and XMM moves never share a register, so one move list
  ;; carries both classes and their moves stay independent.
  (BackendArgMoveFloatValue compiler_ir_types.CompilerIrValue bool)
  ;; A memory-homed register-group word `(var, word-index, vars, sse?)`, bound
  ;; for an argument register; its source is memory (never blocks another move).
  (BackendArgMoveGroupWord i64 i64 i64 bool)
  (BackendArgMoveReg i64)
  ;; The register-free cycle break: the move's source value was saved in the
  ;; reserved cycle-temp frame slot and is loaded into `dest` here. Behaves like
  ;; a memory source (source-reg invalid -- never blocks another move).
  (BackendArgMoveStackPop))

(defenum CompilerBackendArgMove
  (BackendArgMove i64 CompilerBackendArgMoveSource))

(defstruct CompilerBackendArgMoveSeq
  (slots (__tl_dyn-array CompilerBackendArgMove))
  (len i64))

(define (compiler-backend-arg-move-seq-with-capacity [capacity : i64]) : CompilerBackendArgMoveSeq
  (CompilerBackendArgMoveSeq
    (__tl_make-array CompilerBackendArgMove capacity)
    0))

(define (compiler-backend-arg-move-copy-range!
  [dst : (&mut dst (__tl_dyn-array CompilerBackendArgMove))]
  [src : (& src (__tl_dyn-array CompilerBackendArgMove))]
  [count : i64]) : unit
  (for [index (iterator.range 0 count)]
    (set!
      (array-ref dst index)
      (owned_view.compiler-owned-element-view src index))))

(define (compiler-backend-arg-move-push!
  [seq : (&mut seq CompilerBackendArgMoveSeq)]
  [move : CompilerBackendArgMove]) : unit
  (if (< seq.len (array-length seq.slots))
    unit
    (let
      [bigger : (__tl_dyn-array CompilerBackendArgMove)
        (__tl_make-array
          CompilerBackendArgMove
          (be_state.compiler-backend-seq-capacity (array-length seq.slots)))]
      (compiler-backend-arg-move-copy-range!
        (&mut bigger)
        (& seq.slots)
        seq.len)
      (set! seq.slots bigger)))
  (let
    [index : i64 seq.len]
    (set! (array-ref seq.slots index) move)
    (set! seq.len (+ index 1))))

(defenum CompilerBackendMaybeArgMove
  (BackendNoArgMove)
  (BackendSomeArgMove CompilerBackendArgMove))

(define (compiler-backend-arg-move-source-reg
  [backend-state : be_state.CompilerBackendState]
  [assignments : compiler_regalloc.CompilerRegAssignmentTable]
  [source : (& CompilerBackendArgMoveSource)]) : i64
  (match source
    [(BackendArgMoveReg r) r]
    [(BackendArgMoveStackPop) compiler_abi.compiler-reg-id-invalid]
    [(BackendArgMoveGroupWord _ _ _ _) compiler_abi.compiler-reg-id-invalid]
    [(BackendArgMoveValue value)
      (compiler-backend-arg-value-source-reg backend-state assignments value)]
    [(BackendArgMoveFloatValue value _)
      (compiler-backend-arg-value-source-reg backend-state assignments value)]))

;; The register an argument value is read from (GP or XMM), or invalid for an
;; immediate, a memory home or a forwarded address.
(define (compiler-backend-arg-value-source-reg
  [backend-state : be_state.CompilerBackendState]
  [assignments : compiler_regalloc.CompilerRegAssignmentTable]
  [value : (& compiler_ir_types.CompilerIrValue)]) : i64
  (match value
    [(Var id)
      (if (>=
        (be_operand.compiler-backend-forwarded-addr-of-src backend-state id)
        0)
        compiler_abi.compiler-reg-id-invalid
        (match (be_operand.compiler-backend-emit-assignment-lookup
          backend-state
          assignments
          id)
          [(Some loc)
            (match loc
              [(Register home) home]
              [_ compiler_abi.compiler-reg-id-invalid])]
          [(No) compiler_abi.compiler-reg-id-invalid]))]
    [_ compiler_abi.compiler-reg-id-invalid]))

(define (compiler-backend-parallel-reg-id-resource [reg : i64]) : i64
  (if (= reg compiler_abi.compiler-reg-id-invalid)
    0
    (+ reg 1)))

(define (compiler-backend-parallel-move-missing [kind : String] [id : i64]) : be_state.ResultCompilerBackend
  (be_scalar.backend-err
    (str_cat.str-cat
      "backend: "
      kind
      " parallel-move decision id missing: "
      (string.int->string id))))

(define (compiler-backend-arg-move-parallel-edge
  [backend-state : be_state.CompilerBackendState]
  [assignments : compiler_regalloc.CompilerRegAssignmentTable]
  [move : (& CompilerBackendArgMove)]) : pmove.CompilerParallelMoveEdge
  (match move
    [(BackendArgMove dest source)
      (ParallelMoveEdge
        (compiler-backend-parallel-reg-id-resource dest)
        (compiler-backend-parallel-reg-id-resource dest)
        0
        (compiler-backend-parallel-reg-id-resource
          (compiler-backend-arg-move-source-reg
            backend-state
            assignments
            source))
        0)]))

(define (compiler-backend-arg-move-parallel-edges
  [backend-state : be_state.CompilerBackendState]
  [assignments : compiler_regalloc.CompilerRegAssignmentTable]
  [moves : (& CompilerBackendArgMoveSeq)]
  [index : i64]) : pmove.CompilerParallelMoveEdgeSeq
  (let
    [count : i64 moves.len]
    [edges : pmove.CompilerParallelMoveEdgeSeq
      (pmove.compiler-parallel-move-edge-seq-with-capacity (- count index))]
    (for [cursor (iterator.range index count)]
      (pmove.compiler-parallel-move-edge-push!
        (&mut edges)
        (compiler-backend-arg-move-parallel-edge
          backend-state
          assignments
          (& (array-ref moves.slots cursor)))))
    edges))

(define (compiler-backend-arg-move-decision
  [backend-state : be_state.CompilerBackendState]
  [assignments : compiler_regalloc.CompilerRegAssignmentTable]
  [moves : (& CompilerBackendArgMoveSeq)]) : pmove.CompilerParallelMoveDecision
  (let
    [edges : pmove.CompilerParallelMoveEdgeSeq
      (compiler-backend-arg-move-parallel-edges
        backend-state
        assignments
        moves
        0)]
    (pmove.compiler-parallel-move-decision edges edges)))

;; Does some move of `moves` read a register another move of `moves` writes?
(define (compiler-backend-arg-moves-conflict?
  [backend-state : be_state.CompilerBackendState]
  [assignments : compiler_regalloc.CompilerRegAssignmentTable]
  [moves : (& CompilerBackendArgMoveSeq)]) : bool
  (let
    [edges : pmove.CompilerParallelMoveEdgeSeq
      (compiler-backend-arg-move-parallel-edges
        backend-state
        assignments
        moves
        0)]
    (pmove.compiler-parallel-move-seq-has-blocked? (& edges) (& edges))))

(define (compiler-backend-arg-move-list-find
  [moves : (& CompilerBackendArgMoveSeq)]
  [want : i64]) : CompilerBackendMaybeArgMove
  (for [i (iterator.range 0 moves.len)]
    (match (& (array-ref moves.slots i))
      [(BackendArgMove dest _)
        (when
          (= (compiler-backend-parallel-reg-id-resource dest) want)
          (return (BackendSomeArgMove (array-ref moves.slots i))))]))
  BackendNoArgMove)

;; Drops the FIRST move with this dest (the cons form returned the untouched
;; tail on a match); any later same-dest move stays.
(define (compiler-backend-arg-move-list-remove
  [moves : (& CompilerBackendArgMoveSeq)]
  [dest : i64]) : CompilerBackendArgMoveSeq
  (let
    [out : CompilerBackendArgMoveSeq
      (compiler-backend-arg-move-seq-with-capacity moves.len)]
    [removed : bool false]
    (for [i (iterator.range 0 moves.len)]
      (match (& (array-ref moves.slots i))
        [(BackendArgMove d _)
          (if (and (not removed) (= d dest))
            (set! removed true)
            (compiler-backend-arg-move-push!
              (&mut out)
              (array-ref moves.slots i)))]))
    out))

(define (compiler-backend-arg-move-list-redirect
  [backend-state : be_state.CompilerBackendState]
  [assignments : compiler_regalloc.CompilerRegAssignmentTable]
  [moves : (& CompilerBackendArgMoveSeq)]
  [oldreg : i64]
  [newreg : i64]) : CompilerBackendArgMoveSeq
  (let
    [out : CompilerBackendArgMoveSeq
      (compiler-backend-arg-move-seq-with-capacity moves.len)]
    (for [i (iterator.range 0 moves.len)]
      (let
        [move : CompilerBackendArgMove (array-ref moves.slots i)]
        (match (& move)
          [(BackendArgMove dest source)
            (compiler-backend-arg-move-push!
              (&mut out)
              (if (=
                (compiler-backend-arg-move-source-reg
                  backend-state
                  assignments
                  source)
                oldreg)
                (BackendArgMove
                  dest
                  (if (= newreg compiler_abi.compiler-reg-id-invalid)
                    (BackendArgMoveStackPop)
                    (BackendArgMoveReg newreg)))
                move))])))
    out))

(define (compiler-backend-emit-arg-move
  [assignments : compiler_regalloc.CompilerRegAssignmentTable]
  [move : CompilerBackendArgMove]
  [backend-state : be_state.CompilerBackendState]) : be_state.ResultCompilerBackend
  (match move
    [(BackendArgMove dest source)
      (match source
        [(BackendArgMoveReg r)
          (if (= r dest)
            (Ok "")
            (Ok
              (str_cat.str-cat
                (if (and
                  (compiler_abi.compiler-abi-xmm-register-id? r)
                  (compiler_abi.compiler-abi-xmm-register-id? dest))
                  "    movsd "
                  "    movq ")
                (compiler_abi.compiler-abi-register-spelling r)
                ", "
                (compiler_abi.compiler-abi-register-spelling dest)
                "\n")))]
        [(BackendArgMoveGroupWord var word-index vars sse?)
          (let
            [operand
              (try
                (be_scalar.compiler-backend-group-word-operand-with-backend-state
                  assignments
                  var
                  word-index
                  vars
                  backend-state))]
            (Ok
              (be_scalar.compiler-backend-emit-group-word-move
                operand
                (compiler_abi.compiler-abi-register-spelling dest)
                sse?)))]
        [(BackendArgMoveStackPop)
          (Ok
            (str_cat.str-cat
              (compiler-backend-arg-move-mnemonic dest)
              (be_scalar.compiler-backend-cycle-temp-slot-with-backend-state
                backend-state
                0)
              ", "
              (compiler_abi.compiler-abi-register-spelling dest)
              "\n"))]
        [(BackendArgMoveValue value)
          (be_operand.compiler-backend-emit-load-value
            assignments
            value
            (compiler_abi.compiler-abi-register-spelling dest)
            backend-state)]
        [(BackendArgMoveFloatValue value f32?)
          (be_operand.compiler-backend-emit-load-float-value
            assignments
            value
            (&
              (if f32?
                (F32)
                (F64)))
            (compiler_abi.compiler-abi-register-spelling dest)
            backend-state)])]))

;; A whole-register move of an argument register or of the cycle-break value:
;; `movq` for GP, `movsd` (the low 64 bits, which hold any f64 or f32 argument)
;; for XMM.
(define (compiler-backend-arg-move-mnemonic [reg : i64]) : String
  (if (compiler_abi.compiler-abi-xmm-register-id? reg)
    "    movsd "
    "    movq "))

(define (compiler-backend-emit-arg-cycle-temp-save
  [srcreg : i64]
  [backend-state : be_state.CompilerBackendState]) : String
  (str_cat.str-cat
    (compiler-backend-arg-move-mnemonic srcreg)
    (compiler_abi.compiler-abi-register-spelling srcreg)
    ", "
    (be_scalar.compiler-backend-cycle-temp-slot-with-backend-state
      backend-state
      0)
    "\n"))

;; Exclude-mask for the arg parallel-move cycle-break Temp: the pooled-register
;; bit of every pending move's dest arg-register AND source-register. The Temp
;; must be neither -- writing a dest would clobber a pending target, and reusing
;; a source would clobber a value a not-yet-emitted move (including a non-cycle
;; blocked `argreg <- %rN`) still needs to read. ABI-special registers contribute
;; ordinary scavenge bits, so placed/pending %rax/%rsi/%rdi moves are protected by
;; the same mask as the legacy candidate registers.
(define (compiler-backend-arg-move-list-exclude-mask
  [backend-state : be_state.CompilerBackendState]
  [assignments : compiler_regalloc.CompilerRegAssignmentTable]
  [moves : (& CompilerBackendArgMoveSeq)]) : i64
  (let
    [mask : i64 0]
    (for [i (iterator.range 0 moves.len)]
      (match (owned_view.compiler-owned-element-view moves.slots i)
        [(BackendArgMove dest source)
          (set!
            mask
            (bit-or
              mask
              (bit-or
                (be_operand.compiler-backend-scavenge-reg-id-bit dest)
                (be_operand.compiler-backend-scavenge-reg-id-bit
                  (compiler-backend-arg-move-source-reg
                    backend-state
                    assignments
                    source)))))]))
    mask))

(define (compiler-backend-entry-temp-pick-reg
  [backend-state : be_state.CompilerBackendState]
  [assignments : compiler_regalloc.CompilerRegAssignmentTable]
  [moves : (& CompilerBackendArgMoveSeq)]
  [all : (& CompilerBackendArgMoveSeq)]) : i64
  (let
    [exclude-mask : i64
      (bit-or
        (compiler-backend-arg-move-list-exclude-mask
          backend-state
          assignments
          moves)
        (compiler-backend-arg-move-list-exclude-mask
          backend-state
          assignments
          all))]
    (cond
      [(=
          (bit-and
            exclude-mask
            (be_operand.compiler-backend-scavenge-reg-id-bit
              compiler_abi.compiler-reg-id-r10))
          0)
        compiler_abi.compiler-reg-id-r10]
      [(=
          (bit-and
            exclude-mask
            (be_operand.compiler-backend-scavenge-reg-id-bit
              compiler_abi.compiler-reg-id-r11))
          0)
        compiler_abi.compiler-reg-id-r11]
      [(=
          (bit-and
            exclude-mask
            (be_operand.compiler-backend-scavenge-reg-id-bit
              compiler_abi.compiler-reg-id-rax))
          0)
        compiler_abi.compiler-reg-id-rax]
      [else compiler_abi.compiler-reg-id-invalid])))

(define (compiler-backend-arg-temp-pick-reg
  [backend-state : be_state.CompilerBackendState]
  [assignments : compiler_regalloc.CompilerRegAssignmentTable]
  [moves : (& CompilerBackendArgMoveSeq)]
  [all : (& CompilerBackendArgMoveSeq)]) : i64
  (let
    [function-state : be_state.CompilerBackendFunctionState
      (be_state.compiler-backend-state-function-state backend-state)]
    [point : i64
      (be_state.compiler-backend-function-state-emission-point function-state)]
    [occupied-mask : i64
      (be_operand.compiler-backend-scavenge-occupied-mask-at-point
        function-state
        point)]
    ;; The cycle-break Temp must avoid every register the marshalling still needs:
    ;; the sources/dests of the REMAINING moves (incl. redirect temps), AND every
    ;; destination of the ORIGINAL move list. An already-emitted move has placed a
    ;; final arg value into its dest register (live until the call), but that dest
    ;; is no longer in `moves`, so excluding only `moves` could pick it as the Temp
    ;; and clobber a placed argument. The occupancy mask reflects the
    ;; allocation, not these marshalling transients.
    [exclude-mask : i64
      (bit-or
        (compiler-backend-arg-move-list-exclude-mask
          backend-state
          assignments
          moves)
        (compiler-backend-arg-move-list-exclude-mask
          backend-state
          assignments
          all))]
    (compiler-backend-phi-temp-pick-reg-iter
      function-state
      occupied-mask
      exclude-mask
      (be_state.compiler-backend-function-scratch-i64
        function-state
        be_state.compiler-backend-scratch-i64-scavenge-plan-reg-mask)
      (& be_operand.compiler-backend-scavenge-candidate-pool)
      (array-length be_operand.compiler-backend-scavenge-candidate-pool))))

(define (compiler-backend-emit-arg-move-list
  [assignments : compiler_regalloc.CompilerRegAssignmentTable]
  [moves : CompilerBackendArgMoveSeq]
  [backend-state : be_state.CompilerBackendState]) : be_state.ResultCompilerBackend
  (compiler-backend-emit-arg-move-list-with-all
    assignments
    moves
    moves
    false
    backend-state))

(define (compiler-backend-emit-entry-reg-moves
  [assignments : compiler_regalloc.CompilerRegAssignmentTable]
  [moves : CompilerBackendArgMoveSeq]
  [backend-state : be_state.CompilerBackendState]) : be_state.ResultCompilerBackend
  (if (= moves.len 0)
    (Ok "")
    (compiler-backend-emit-arg-move-list-with-all
      assignments
      moves
      moves
      true
      backend-state)))

;; `all` is the ORIGINAL (top-level) move list, carried unchanged through the
;; recursion so the cycle-break Temp pick can exclude every destination register
;; of the whole marshalling -- including those of already-emitted moves, which
;; still hold placed argument values that must survive to the call.
(define (compiler-backend-emit-arg-move-list-with-all
  [assignments : compiler_regalloc.CompilerRegAssignmentTable]
  [moves : (& CompilerBackendArgMoveSeq)]
  [all : (& CompilerBackendArgMoveSeq)]
  [entry-mode? : bool]
  [backend-state : be_state.CompilerBackendState]) : be_state.ResultCompilerBackend
  (match (compiler-backend-arg-move-decision backend-state assignments moves)
    [(CompilerParallelMoveDone) (Ok "")]
    [(CompilerParallelMoveUnblocked move-id)
      (match (compiler-backend-arg-move-list-find moves move-id)
        [(BackendSomeArgMove move)
          (match (& move)
            [(BackendArgMove dest _)
              (let
                [head
                  (try
                    (compiler-backend-emit-arg-move
                      assignments
                      move
                      backend-state))]
                [tail
                  (try
                    (compiler-backend-emit-arg-move-list-with-all
                      assignments
                      (& (compiler-backend-arg-move-list-remove moves dest))
                      all
                      entry-mode?
                      backend-state))]
                (Ok (str_cat.str-cat head tail)))])]
        [(BackendNoArgMove)
          (compiler-backend-parallel-move-missing "arg" move-id)])]
    [(CompilerParallelMoveCycle move-id)
      (match (compiler-backend-arg-move-list-find moves move-id)
        [(BackendSomeArgMove move)
          (match (& move)
            [(BackendArgMove dest source)
              (let
                [srcreg : i64
                  (compiler-backend-arg-move-source-reg
                    backend-state
                    assignments
                    source)]
                ;; Cycle decisions should name a register-sourced move; this
                ;; branch is defensive if a malformed graph reaches the emitter.
                (if (= srcreg compiler_abi.compiler-reg-id-invalid)
                  (let
                    [head
                      (try
                        (compiler-backend-emit-arg-move
                          assignments
                          move
                          backend-state))]
                    [tail
                      (try
                        (compiler-backend-emit-arg-move-list-with-all
                          assignments
                          (& (compiler-backend-arg-move-list-remove moves dest))
                          all
                          entry-mode?
                          backend-state))]
                    (Ok (str_cat.str-cat head tail)))
                  (let
                    ;; An XMM cycle always breaks through the frame temp: the
                    ;; scratch pool is GP-only.
                    [picked : i64
                      (if (compiler_abi.compiler-abi-xmm-register-id? srcreg)
                        compiler_abi.compiler-reg-id-invalid
                        (if entry-mode?
                          (compiler-backend-entry-temp-pick-reg
                            backend-state
                            assignments
                            (& moves)
                            (& all))
                          (compiler-backend-arg-temp-pick-reg
                            backend-state
                            assignments
                            (& moves)
                            (& all))))]
                    (if (= picked compiler_abi.compiler-reg-id-invalid)
                      ;; No free scratch register at saturation: break the cycle
                      ;; through the reserved frame temp. This saves `srcreg`
                      ;; before any move overwrites it, and its single consumer
                      ;; (each cycle register is read exactly once) reloads it from
                      ;; the temp slot.
                      (let
                        [tail
                          (try
                            (compiler-backend-emit-arg-move-list-with-all
                              assignments
                              (&
                                (compiler-backend-arg-move-list-redirect
                                  backend-state
                                  assignments
                                  moves
                                  srcreg
                                  compiler_abi.compiler-reg-id-invalid))
                              all
                              entry-mode?
                              backend-state))]
                        (Ok
                          (str_cat.str-cat
                            (compiler-backend-emit-arg-cycle-temp-save
                              srcreg
                              backend-state)
                            tail)))
                      (let
                        [tail
                          (try
                            (compiler-backend-emit-arg-move-list-with-all
                              assignments
                              (&
                                (compiler-backend-arg-move-list-redirect
                                  backend-state
                                  assignments
                                  moves
                                  srcreg
                                  picked))
                              all
                              entry-mode?
                              backend-state))]
                        (Ok
                          (str_cat.str-cat
                            "    movq "
                            (compiler_abi.compiler-abi-register-spelling srcreg)
                            ", "
                            (compiler_abi.compiler-abi-register-spelling picked)
                            "\n"
                            tail)))))))])]
        [(BackendNoArgMove)
          (compiler-backend-parallel-move-missing "arg" move-id)])]))

(define (compiler-backend-arg-moves-build-from
  [target : be_state.CompilerBackendTarget]
  [convention : compiler_abi.CompilerCallConvention]
  [args : (& compiler_ir_types.CompilerIrCallArgs)]
  [arg-index : i64]
  [count : i64]
  [int-idx : i64]
  [position : i64]) : CompilerBackendArgMoveSeq
  (let
    [out : CompilerBackendArgMoveSeq
      (compiler-backend-arg-move-seq-with-capacity 0)]
    [i : i64 arg-index]
    [ints : i64 int-idx]
    [pos : i64 position]
    (while (< i count)
      (let
        [reg : i64
          (compiler_abi.compiler-abi-gp-arg-register-id
            (be_state.compiler-backend-target-abi target)
            convention
            (be_facts.compiler-backend-call-bank-index
              target
              convention
              ints
              pos))]
        (if (= reg compiler_abi.compiler-reg-id-invalid)
          unit
          (compiler-backend-arg-move-push!
            (&mut out)
            (BackendArgMove
              reg
              (BackendArgMoveValue
                (be_facts.compiler-backend-call-arg-at args i))))))
      (+= i 1)
      (+= ints 1)
      (+= pos 1))
    out))

(define (compiler-backend-arg-moves-build-at
  [target : be_state.CompilerBackendTarget]
  [convention : compiler_abi.CompilerCallConvention]
  [args : (& compiler_ir_types.CompilerIrCallArgs)]
  [int-idx : i64]
  [position : i64]) : CompilerBackendArgMoveSeq
  (compiler-backend-arg-moves-build-from
    target
    convention
    args
    0
    (compiler_ir_types.compiler-ir-call-args-count args)
    int-idx
    position))

(define (compiler-backend-call-args-gp-fit-from?
  [target : be_state.CompilerBackendTarget]
  [convention : compiler_abi.CompilerCallConvention]
  [count : i64]
  [int-idx : i64]
  [position : i64]) : bool
  (for [index (iterator.range 0 count)]
    (unless
      (not
        (be_scalar.compiler-backend-stack-call-arg-for-banks?
          target
          convention
          false
          int-idx
          0
          position))
      (return false))
    (set! int-idx (+ int-idx 1))
    (set! position (+ position 1)))
  true)

(define (compiler-backend-call-args-gp-parallel-from?
  [type-segment-bases : i64]
  [target : be_state.CompilerBackendTarget]
  [convention : compiler_abi.CompilerCallConvention]
  [args : (& compiler_ir_types.CompilerIrCallArgs)]
  [types : (& types compiler_ast_types.AstTypeList)]
  [c-abi? : bool]
  [program-index : be_state.CompilerBackendProgramIndex]
  [int-idx : i64]
  [position : i64]) : bool
  (let
    [count : i64 (compiler_ir_types.compiler-ir-call-args-count args)]
    (and
      (> count 0)
      (compiler-backend-call-args-gp-fit-from?
        target
        convention
        count
        int-idx
        position)
      (compiler-backend-types-all-gp-int?
        type-segment-bases
        target
        convention
        args
        types
        c-abi?
        program-index))))

(define (compiler-backend-types-all-gp-int?
  [type-segment-bases : i64]
  [target : be_state.CompilerBackendTarget]
  [convention : compiler_abi.CompilerCallConvention]
  [args : (& compiler_ir_types.CompilerIrCallArgs)]
  [types : (& types compiler_ast_types.AstTypeList)]
  [c-abi? : bool]
  [program-index : be_state.CompilerBackendProgramIndex]) : bool
  (for [index (iterator.range 0 (compiler_ast_types.ast-type-list-len types))]
    (let
      [ty : compiler_ast_types.AstType
        (compiler_ast_types.ast-type-segment-bases-get
          type-segment-bases
          (compiler_ast_types.ast-type-list-get
            types
            index
            (compiler_ast_types.ast-type-id-fallback)))]
      (when
        (or
          (be_operand.compiler-backend-float-type? (& ty))
          (be_facts.compiler-backend-group-type?
            type-segment-bases
            program-index
            (& ty))
          (> (compiler-backend-c-memory-arg-size target c-abi? args index) 0)
          (compiler-backend-private-memory-type?
            type-segment-bases
            target
            convention
            c-abi?
            (& ty)))
        (return false))))
  true)

;; GP thresholds match compiler-reg-arg-reg-limit-for-abi: six for Internal,
;; six for SysV Platform and four for Win64 Platform.
;; The argument marshalling loop appends straight into the caller's sequence
;; buffer rather than building one String per argument and folding them with
;; `append`, which would re-copy the whole accumulated prefix at every step.
(define (compiler-backend-emit-call-args-with-assignments-into
  [out : (&mut out be_state.CompilerBackendAsmBuf)]
  [type-segment-bases : i64]
  [target : be_state.CompilerBackendTarget]
  [convention : compiler_abi.CompilerCallConvention]
  [arg-assignments : compiler_regalloc.CompilerRegAssignmentTable]
  [args : (& compiler_ir_types.CompilerIrCallArgs)]
  [types : (& compiler_ast_types.AstTypeList)]
  [c-abi? : bool]
  [arg-index : i64]
  [int-idx : i64]
  [float-idx : i64]
  [position : i64]
  [stack-idx : i64]
  [func-diag : (& compiler_diagnostic.CompilerDiagnostic)]
  [program-index : be_state.CompilerBackendProgramIndex]
  [vars : i64]
  [backend-state : be_state.CompilerBackendState]) : be_state.ResultCompilerBackend
  (if (>= arg-index (compiler_ir_types.compiler-ir-call-args-count args))
    (Ok "")
    (let
      [value : compiler_ir_types.CompilerIrValue
        (be_facts.compiler-backend-call-arg-at args arg-index)]
      [arg-ty : compiler_ast_types.AstType
        (if (< arg-index (compiler_ast_types.ast-type-list-len (& types)))
          (compiler_ast_types.ast-type-segment-bases-get
            type-segment-bases
            (compiler_ast_types.ast-type-list-get
              (& types)
              arg-index
              (compiler_ast_types.ast-type-id-fallback)))
          (I64))]
      [is-float : bool (be_operand.compiler-backend-float-type? arg-ty)]
      [next-int : i64
        (if is-float
          int-idx
          (+ int-idx 1))]
      [next-float : i64
        (if is-float
          (+ float-idx 1)
          float-idx)]
      [memory-size : i64
        (compiler-backend-c-memory-arg-size target c-abi? args arg-index)]
      [private-memory-size : i64
        (if (not c-abi?)
          (be_facts.compiler-backend-abi-memory-size-ref
            type-segment-bases
            arg-ty)
          0)]
      ;; A register-group argument occupies two eightbytes. Linux SysV assigns
      ;; each word from its INTEGER/SSE class bank and falls back atomically to
      ;; two stack slots when either bank cannot fit the whole group. Windows
      ;; retains the existing unified-position group convention.
      (cond
        [(and
            (be_state.compiler-backend-target-sysv-aggregates?
              target
              convention)
            (> private-memory-size 0))
          (let
            [head
              (try
                (be_scalar.compiler-backend-emit-c-memory-stack-arg
                  type-segment-bases
                  target
                  convention
                  arg-assignments
                  value
                  stack-idx
                  private-memory-size
                  backend-state))]
            (be_state.compiler-backend-asm-append out head)
            (compiler-backend-emit-call-args-with-assignments-into
              out
              type-segment-bases
              target
              convention
              arg-assignments
              args
              types
              c-abi?
              (+ arg-index 1)
              int-idx
              float-idx
              (+ position 1)
              (+
                stack-idx
                (compiler-backend-stack-slots-for-size private-memory-size))
              func-diag
              program-index
              vars
              backend-state))]
        [(> memory-size 0)
          (let
            [head
              (try
                (be_scalar.compiler-backend-emit-c-memory-stack-arg
                  type-segment-bases
                  target
                  convention
                  arg-assignments
                  value
                  stack-idx
                  memory-size
                  backend-state))]
            (be_state.compiler-backend-asm-append out head)
            (compiler-backend-emit-call-args-with-assignments-into
              out
              type-segment-bases
              target
              convention
              arg-assignments
              args
              types
              c-abi?
              (+ arg-index 3)
              int-idx
              float-idx
              (+ position 1)
              (+ stack-idx (compiler-backend-stack-slots-for-size memory-size))
              func-diag
              program-index
              vars
              backend-state))]
        [(be_facts.compiler-backend-group-type?
            type-segment-bases
            program-index
            arg-ty)
          (let
            [linux-group-fits : bool
              (compiler-backend-linux-group-register-banks-fit?
                type-segment-bases
                target
                convention
                program-index
                arg-ty
                int-idx
                float-idx
                position)]
            [w0-sse : bool
              (be_facts.compiler-backend-group-word-sse?
                type-segment-bases
                program-index
                arg-ty
                0)]
            [w0-stack : bool
              (be_scalar.compiler-backend-stack-call-arg-for-banks?
                target
                convention
                w0-sse
                int-idx
                float-idx
                position)]
            [int1 : i64
              (if w0-sse
                int-idx
                (+ int-idx 1))]
            [float1 : i64
              (if w0-sse
                (+ float-idx 1)
                float-idx)]
            [stack1 : i64
              (if w0-stack
                (+ stack-idx 1)
                stack-idx)]
            [w1-sse : bool
              (be_facts.compiler-backend-group-word-sse?
                type-segment-bases
                program-index
                arg-ty
                1)]
            [w1-stack : bool
              (be_scalar.compiler-backend-stack-call-arg-for-banks?
                target
                convention
                w1-sse
                int1
                float1
                (+ position 1))]
            (if (and
              (be_state.compiler-backend-target-sysv-aggregates?
                target
                convention)
              (not linux-group-fits))
              (let
                [head
                  (try
                    (be_scalar.compiler-backend-emit-group-stack-arg
                      target
                      convention
                      arg-assignments
                      value
                      stack-idx
                      vars
                      arg-ty
                      program-index
                      backend-state))]
                (be_state.compiler-backend-asm-append out head)
                (compiler-backend-emit-call-args-with-assignments-into
                  out
                  type-segment-bases
                  target
                  convention
                  arg-assignments
                  args
                  types
                  c-abi?
                  (+ arg-index 1)
                  int-idx
                  float-idx
                  (+ position 2)
                  (+ stack-idx 2)
                  func-diag
                  program-index
                  vars
                  backend-state))
              (let
                [head0
                  (try
                    (be_scalar.compiler-backend-emit-group-word-call-arg
                      type-segment-bases
                      target
                      convention
                      arg-assignments
                      value
                      0
                      int-idx
                      float-idx
                      position
                      stack-idx
                      vars
                      arg-ty
                      program-index
                      func-diag
                      backend-state))]
                [head1
                  (try
                    (be_scalar.compiler-backend-emit-group-word-call-arg
                      type-segment-bases
                      target
                      convention
                      arg-assignments
                      value
                      1
                      int1
                      float1
                      (+ position 1)
                      stack1
                      vars
                      arg-ty
                      program-index
                      func-diag
                      backend-state))]
                (be_state.compiler-backend-asm-append2 out head0 head1)
                (compiler-backend-emit-call-args-with-assignments-into
                  out
                  type-segment-bases
                  target
                  convention
                  arg-assignments
                  args
                  types
                  c-abi?
                  (+ arg-index 1)
                  (if w1-sse
                    int1
                    (+ int1 1))
                  (if w1-sse
                    (+ float1 1)
                    float1)
                  (+ position 2)
                  (if w1-stack
                    (+ stack1 1)
                    stack1)
                  func-diag
                  program-index
                  vars
                  backend-state))))]
        [(be_scalar.compiler-backend-stack-call-arg-for-banks?
            target
            convention
            is-float
            int-idx
            float-idx
            position)
          (let
            [_
              (try
                (compiler-backend-emit-scalar-stack-call-arg-into
                  out
                  type-segment-bases
                  target
                  convention
                  arg-assignments
                  value
                  arg-ty
                  is-float
                  stack-idx
                  backend-state))]
            (compiler-backend-emit-call-args-with-assignments-into
              out
              type-segment-bases
              target
              convention
              arg-assignments
              args
              types
              c-abi?
              (+ arg-index 1)
              next-int
              next-float
              (+ position 1)
              (+ stack-idx 1)
              func-diag
              program-index
              vars
              backend-state))]
        [else
          (match (if is-float
            (be_facts.compiler-backend-target-float-arg-reg-for-banks
              target
              convention
              float-idx
              position)
            (be_facts.compiler-backend-target-arg-reg-for-banks
              target
              convention
              int-idx
              position))
            [(Ok reg)
              (let
                [_
                  (try
                    (if is-float
                      (compiler-backend-emit-load-float-value-into
                        out
                        arg-assignments
                        value
                        arg-ty
                        reg
                        backend-state)
                      (be_operand.compiler-backend-emit-load-value-into
                        out
                        arg-assignments
                        value
                        reg
                        backend-state)))]
                (compiler-backend-emit-call-args-with-assignments-into
                  out
                  type-segment-bases
                  target
                  convention
                  arg-assignments
                  args
                  types
                  c-abi?
                  (+ arg-index 1)
                  next-int
                  next-float
                  (+ position 1)
                  stack-idx
                  func-diag
                  program-index
                  vars
                  backend-state))]
            [(Err message)
              (Err
                (box
                  (compiler_diagnostic.compiler-diagnostic-with-message
                    func-diag
                    message)))])]))))

;; --- Any-arity GP argument marshalling (stack-first) -----------------------
;; A call whose arguments are ALL single-GP-register class can still overflow
;; the ABI's argument registers; everything past the register prefix is stored
;; into the outgoing stack area. The naive ascending emitter is sound only while
;; no argument SOURCE can be overwritten before it is read, which memory-homed
;; arg vars guarantee. Once such a call's args may stay register-homed, two
;; orders go wrong: a cycle inside the register
;; prefix, and a STACK argument read out of a register the prefix has already
;; overwritten.
;;
;; Both are answered by the same observation: an outgoing stack slot is never
;; the SOURCE of another argument (arg sources are register homes, frame slots,
;; immediates, globals and forwarded addr-of leas), so a stack store has no
;; incoming dependency and may be emitted FIRST. This path emits, in order,
;;   1. the stack stores whose source is a register home -- a plain
;;      `movq %home, off(%rsp)` issued before any argument register is written,
;;      and needing no staging scratch at all;
;;   2. the register prefix, through the existing sound parallel move
;;      (compiler-backend-emit-arg-move-list), which breaks prefix cycles;
;;   3. the remaining stack stores, whose sources are immediates or memory and
;;      so cannot have been clobbered by anything step 2 wrote. Their staging
;;      scratch is scavenged exactly as the naive path scavenges it, with every
;;      argument register already excluded by the c-abi stage mask -- and by
;;      then no register source is left to protect, which is what keeps the
;;      "a source dying at the call may read as free" scavenge hazard out of
;;      this path.
;; The invariant is that no argument source is overwritten before it is read.
;; Mirrored in regalloc by compiler-reg-call-gp-overflow-from?; only the call
;; kinds whose emitter reaches this path may use that rule.
;; How many leading arguments of an all-GP-int call are passed in GP ARGUMENT
;; REGISTERS from the caller's current bank position. Every argument is one GP
;; register wide here, so the split is a prefix: once the bank is full it stays
;; full, and the remaining args take one outgoing stack slot each.
(define (compiler-backend-call-args-gp-register-prefix
  [target : be_state.CompilerBackendTarget]
  [convention : compiler_abi.CompilerCallConvention]
  [count : i64]
  [int-idx : i64]
  [position : i64]) : i64
  (let
    [index : i64 0]
    [done : bool false]
    (while (and (< index count) (not done))
      (if (be_scalar.compiler-backend-stack-call-arg-for-banks?
        target
        convention
        false
        (+ int-idx index)
        0
        (+ position index))
        (set! done true)
        (+= index 1)))
    index))

;; The argument type at `index`, read exactly as the naive marshalling loop
;; reads it: past the declared parameter list (a vararg tail) an argument is
;; i64-class.
(define (compiler-backend-call-arg-type-at
  [type-segment-bases : i64]
  [types : (& types compiler_ast_types.AstTypeList)]
  [index : i64]) : compiler_ast_types.AstType
  (if (< index (compiler_ast_types.ast-type-list-len (& types)))
    (compiler_ast_types.ast-type-segment-bases-get
      type-segment-bases
      (compiler_ast_types.ast-type-list-get
        (& types)
        index
        (compiler_ast_types.ast-type-id-fallback)))
    (I64)))

;; An all-GP-int call that does NOT fit its ABI's argument registers from the
;; caller's current bank position -- the shape the stack-first order exists for.
;; Deliberately the complement of compiler-backend-call-args-gp-parallel-from?'s
;; fit test, so exactly one of the two paths can claim a call.
(define (compiler-backend-call-args-gp-overflow-from?
  [type-segment-bases : i64]
  [target : be_state.CompilerBackendTarget]
  [convention : compiler_abi.CompilerCallConvention]
  [args : (& compiler_ir_types.CompilerIrCallArgs)]
  [types : (& types compiler_ast_types.AstTypeList)]
  [c-abi? : bool]
  [program-index : be_state.CompilerBackendProgramIndex]
  [int-idx : i64]
  [position : i64]) : bool
  (let
    [count : i64 (compiler_ir_types.compiler-ir-call-args-count args)]
    (and
      (> count 0)
      (not
        (compiler-backend-call-args-gp-fit-from?
          target
          convention
          count
          int-idx
          position))
      (compiler-backend-types-all-gp-int?
        type-segment-bases
        target
        convention
        args
        types
        c-abi?
        program-index))))

;; Does any STACK-passed argument read a register home? Those are exactly the
;; sources the register prefix -- and a staging scratch scavenged after it --
;; can destroy, so their presence is what makes the stack-first order necessary.
;; With every arg var memory-homed (the pre-existing rule for an over-arity
;; call) this is false, no prefix move has a register source either, and the
;; call keeps the byte-identical naive path.
(define (compiler-backend-call-stack-args-register-sourced?
  [backend-state : be_state.CompilerBackendState]
  [assignments : compiler_regalloc.CompilerRegAssignmentTable]
  [args : (& compiler_ir_types.CompilerIrCallArgs)]
  [prefix : i64]
  [count : i64]) : bool
  (let
    [index : i64 prefix]
    [found : bool false]
    (while (and (< index count) (not found))
      (if (=
        (compiler-backend-arg-value-source-reg
          backend-state
          assignments
          (& (be_facts.compiler-backend-call-arg-at args index)))
        compiler_abi.compiler-reg-id-invalid)
        unit
        (set! found true))
      (+= index 1))
    found))

;; Does this over-arity all-GP call need the stack-first order? Either the
;; register prefix has a real source/dest conflict, or a stack argument is read
;; out of a register. Neither can hold while the args are memory-homed, so the
;; pre-existing emission of every such call is untouched.
(define (compiler-backend-call-args-gp-stack-first?
  [type-segment-bases : i64]
  [target : be_state.CompilerBackendTarget]
  [convention : compiler_abi.CompilerCallConvention]
  [assignments : compiler_regalloc.CompilerRegAssignmentTable]
  [args : (& compiler_ir_types.CompilerIrCallArgs)]
  [types : (& types compiler_ast_types.AstTypeList)]
  [c-abi? : bool]
  [program-index : be_state.CompilerBackendProgramIndex]
  [int-idx : i64]
  [position : i64]
  [backend-state : be_state.CompilerBackendState]) : bool
  (and
    (compiler-backend-call-args-gp-overflow-from?
      type-segment-bases
      target
      convention
      args
      types
      c-abi?
      program-index
      int-idx
      position)
    (let
      [count : i64 (compiler_ir_types.compiler-ir-call-args-count args)]
      [prefix : i64
        (compiler-backend-call-args-gp-register-prefix
          target
          convention
          count
          int-idx
          position)]
      (or
        (compiler-backend-arg-moves-conflict?
          backend-state
          assignments
          (&
            (compiler-backend-arg-moves-build-from
              target
              convention
              args
              0
              prefix
              int-idx
              position)))
        (compiler-backend-call-stack-args-register-sourced?
          backend-state
          assignments
          args
          prefix
          count)))))

;; --- Parallel argument marshalling for all-scalar calls ---------------------
;; Where a call's stack arguments go: the outgoing area of an ordinary call, or
;; the caller's own incoming area for a direct tail call, whose callee reads the
;; same slots the caller received.
(defenum CompilerBackendStackArgArea
  (OutgoingStackArgArea)
  (IncomingStackArgArea))

(define (compiler-backend-stack-arg-area-slot
  [area : CompilerBackendStackArgArea]
  [target : be_state.CompilerBackendTarget]
  [convention : compiler_abi.CompilerCallConvention]
  [stack-idx : i64]
  [backend-state : be_state.CompilerBackendState]) : String
  (match area
    [(OutgoingStackArgArea)
      (str_cat.str-cat
        (string.int->string
          (be_facts.compiler-backend-outgoing-stack-arg-store-offset
            target
            convention
            stack-idx
            8
            backend-state))
        "(%rsp)")]
    [(IncomingStackArgArea)
      (compiler-backend-tail-final-stack-slot target stack-idx backend-state)]))

;; Argument classes in a scalar argument plan.
(define compiler-backend-scalar-arg-gp : i64
  0)
(define compiler-backend-scalar-arg-f64 : i64
  1)
(define compiler-backend-scalar-arg-f32 : i64
  2)

;; Where each argument of an all-scalar call goes and where it is read from,
;; resolved once so every step below partitions the same arguments:
;; - `dests`: the argument register (GP or XMM id), or invalid when the
;;   argument is stack-passed;
;; - `stack-slots`: the stack index of a stack-passed argument, -1 otherwise;
;; - `classes`: GP, f64 or f32;
;; - `sources`: the register the value is read from, or invalid for an
;;   immediate or a memory home.
(defstruct CompilerBackendScalarArgPlan
  (dests (__tl_dyn-array i64))
  (stack-slots (__tl_dyn-array i64))
  (classes (__tl_dyn-array i64))
  (sources (__tl_dyn-array i64)))

(define (compiler-backend-scalar-arg-plan
  [type-segment-bases : i64]
  [target : be_state.CompilerBackendTarget]
  [convention : compiler_abi.CompilerCallConvention]
  [assignments : compiler_regalloc.CompilerRegAssignmentTable]
  [args : (& args compiler_ir_types.CompilerIrCallArgs)]
  [types : (& types compiler_ast_types.AstTypeList)]
  [int-idx : i64]
  [float-idx : i64]
  [position : i64]
  [stack-idx : i64]
  [backend-state : be_state.CompilerBackendState]) : CompilerBackendScalarArgPlan
  (let
    [count : i64 (compiler_ir_types.compiler-ir-call-args-count args)]
    [dests : (__tl_dyn-array i64) (__tl_make-array i64 count)]
    [stack-slots : (__tl_dyn-array i64) (__tl_make-array i64 count)]
    [classes : (__tl_dyn-array i64) (__tl_make-array i64 count)]
    [sources : (__tl_dyn-array i64) (__tl_make-array i64 count)]
    [ints : i64 int-idx]
    [floats : i64 float-idx]
    [pos : i64 position]
    [stack : i64 stack-idx]
    [index : i64 0]
    (while (< index count)
      (let
        [ty : compiler_ast_types.AstType
          (compiler-backend-call-arg-type-at type-segment-bases types index)]
        [is-float : bool (be_operand.compiler-backend-float-type? (& ty))]
        (set!
          (array-ref classes index)
          (match ty
            [(F32) compiler-backend-scalar-arg-f32]
            [(F64) compiler-backend-scalar-arg-f64]
            [_ compiler-backend-scalar-arg-gp]))
        (set!
          (array-ref sources index)
          (compiler-backend-arg-value-source-reg
            backend-state
            assignments
            (& (be_facts.compiler-backend-call-arg-at args index))))
        (if (be_scalar.compiler-backend-stack-call-arg-for-banks?
          target
          convention
          is-float
          ints
          floats
          pos)
          (begin
            (set! (array-ref dests index) compiler_abi.compiler-reg-id-invalid)
            (set! (array-ref stack-slots index) stack)
            (set! stack (+ stack 1)))
          (begin
            (set!
              (array-ref dests index)
              (if is-float
                (compiler_abi.compiler-abi-float-arg-register-id
                  (be_state.compiler-backend-target-abi target)
                  convention
                  (be_facts.compiler-backend-call-bank-index
                    target
                    convention
                    floats
                    pos))
                (compiler_abi.compiler-abi-gp-arg-register-id
                  (be_state.compiler-backend-target-abi target)
                  convention
                  (be_facts.compiler-backend-call-bank-index
                    target
                    convention
                    ints
                    pos))))
            (set! (array-ref stack-slots index) -1)))
        (if is-float
          (set! floats (+ floats 1))
          (set! ints (+ ints 1)))
        (set! pos (+ pos 1)))
      (set! index (+ index 1)))
    (CompilerBackendScalarArgPlan dests stack-slots classes sources)))

;; The register moves of a plan, GP and XMM alike, in argument order.
(define (compiler-backend-scalar-arg-plan-moves
  [args : (& args compiler_ir_types.CompilerIrCallArgs)]
  [plan : (& plan CompilerBackendScalarArgPlan)]) : CompilerBackendArgMoveSeq
  (let
    [out : CompilerBackendArgMoveSeq
      (compiler-backend-arg-move-seq-with-capacity 0)]
    [index : i64 0]
    (while (< index (array-length plan.dests))
      (let
        [dest : i64 (array-ref plan.dests index)]
        [class : i64 (array-ref plan.classes index)]
        (if (= dest compiler_abi.compiler-reg-id-invalid)
          unit
          (compiler-backend-arg-move-push!
            (&mut out)
            (BackendArgMove
              dest
              (if (= class compiler-backend-scalar-arg-gp)
                (BackendArgMoveValue
                  (be_facts.compiler-backend-call-arg-at args index))
                (BackendArgMoveFloatValue
                  (be_facts.compiler-backend-call-arg-at args index)
                  (= class compiler-backend-scalar-arg-f32)))))))
      (set! index (+ index 1)))
    out))

;; One stack argument whose source is an immediate or memory, through the
;; emitter of its area.
(define (compiler-backend-emit-stack-arg-to-area-into
  [out : (&mut out be_state.CompilerBackendAsmBuf)]
  [area : CompilerBackendStackArgArea]
  [type-segment-bases : i64]
  [target : be_state.CompilerBackendTarget]
  [convention : compiler_abi.CompilerCallConvention]
  [assignments : compiler_regalloc.CompilerRegAssignmentTable]
  [value : compiler_ir_types.CompilerIrValue]
  [arg-ty : compiler_ast_types.AstType]
  [is-float : bool]
  [stack-idx : i64]
  [backend-state : be_state.CompilerBackendState]) : be_state.ResultCompilerBackend
  (match area
    [(OutgoingStackArgArea)
      (compiler-backend-emit-scalar-stack-call-arg-into
        out
        type-segment-bases
        target
        convention
        assignments
        value
        arg-ty
        is-float
        stack-idx
        backend-state)]
    [(IncomingStackArgArea)
      (let
        [store
          (try
            (compiler-backend-emit-direct-tail-stack-call-arg
              type-segment-bases
              target
              assignments
              value
              arg-ty
              is-float
              stack-idx
              backend-state))]
        (be_state.compiler-backend-asm-append out store)
        (Ok ""))]))

;; Step 3: the stack arguments whose source is an immediate or memory, in
;; argument order. The registers are already placed, so the staging scratch
;; only has to avoid the argument registers and whatever the occupancy mask
;; reports live -- the sequential path's own conditions.
(define (compiler-backend-emit-memory-sourced-stack-args-into
  [out : (&mut out be_state.CompilerBackendAsmBuf)]
  [area : CompilerBackendStackArgArea]
  [type-segment-bases : i64]
  [target : be_state.CompilerBackendTarget]
  [convention : compiler_abi.CompilerCallConvention]
  [assignments : compiler_regalloc.CompilerRegAssignmentTable]
  [args : (& args compiler_ir_types.CompilerIrCallArgs)]
  [types : (& types compiler_ast_types.AstTypeList)]
  [plan : (& plan CompilerBackendScalarArgPlan)]
  [index : i64]
  [backend-state : be_state.CompilerBackendState]) : be_state.ResultCompilerBackend
  (cond
    [(>= index (array-length plan.dests)) (Ok "")]
    [(or
        (< (array-ref plan.stack-slots index) 0)
        (not
          (=
            (array-ref plan.sources index)
            compiler_abi.compiler-reg-id-invalid)))
      (compiler-backend-emit-memory-sourced-stack-args-into
        out
        area
        type-segment-bases
        target
        convention
        assignments
        args
        types
        plan
        (+ index 1)
        backend-state)]
    [else
      (let
        [_
          (try
            (compiler-backend-emit-stack-arg-to-area-into
              out
              area
              type-segment-bases
              target
              convention
              assignments
              (be_facts.compiler-backend-call-arg-at args index)
              (compiler-backend-call-arg-type-at type-segment-bases types index)
              (not
                (=
                  (array-ref plan.classes index)
                  compiler-backend-scalar-arg-gp))
              (array-ref plan.stack-slots index)
              backend-state))]
        (compiler-backend-emit-memory-sourced-stack-args-into
          out
          area
          type-segment-bases
          target
          convention
          assignments
          args
          types
          plan
          (+ index 1)
          backend-state))]))

;; Argument marshalling as one parallel move, for a call whose arguments are
;; all scalars. An argument register can hold another argument's source (a
;; parameter kept in its incoming register, or a value regalloc left in an
;; argument register), so no register is written while a pending argument
;; still reads it:
;;   1. the stack arguments read out of a register are stored first, before
;;      any register is written: `movq` from a GP source, `movsd`/`movss` from
;;      an XMM one;
;;   2. every argument register, GP and XMM, is filled by one parallel move
;;      (compiler-backend-emit-arg-move-list). The two classes share no
;;      register, so their moves never block each other. A GP cycle breaks
;;      through a scavenged scratch register, an XMM cycle through the
;;      reserved cycle-temp slot;
;;   3. the stack arguments whose source is an immediate or memory are stored
;;      last.
;; `area` names where the stack arguments go. For a direct tail call that is
;; the caller's incoming area: a parameter still read from that area is one no
;; store of this call changes (compiler-backend-direct-stack-param-tail-clobbers!),
;; so the order of these stores never matters to a source.
(define (compiler-backend-emit-call-args-parallel-into
  [out : (&mut out be_state.CompilerBackendAsmBuf)]
  [area : CompilerBackendStackArgArea]
  [type-segment-bases : i64]
  [target : be_state.CompilerBackendTarget]
  [convention : compiler_abi.CompilerCallConvention]
  [assignments : compiler_regalloc.CompilerRegAssignmentTable]
  [args : (& args compiler_ir_types.CompilerIrCallArgs)]
  [types : (& types compiler_ast_types.AstTypeList)]
  [int-idx : i64]
  [float-idx : i64]
  [position : i64]
  [stack-idx : i64]
  [backend-state : be_state.CompilerBackendState]) : be_state.ResultCompilerBackend
  (let
    [plan : CompilerBackendScalarArgPlan
      (compiler-backend-scalar-arg-plan
        type-segment-bases
        target
        convention
        assignments
        args
        types
        int-idx
        float-idx
        position
        stack-idx
        backend-state)]
    [index : i64 0]
    (while (< index (array-length plan.dests))
      (let
        [slot : i64 (array-ref plan.stack-slots index)]
        [source : i64 (array-ref plan.sources index)]
        [class : i64 (array-ref plan.classes index)]
        (if (or (< slot 0) (= source compiler_abi.compiler-reg-id-invalid))
          unit
          (be_state.compiler-backend-asm-append5
            out
            (cond
              [(not (compiler_abi.compiler-abi-xmm-register-id? source))
                "    movq "]
              [(= class compiler-backend-scalar-arg-f32) "    movss "]
              [(= class compiler-backend-scalar-arg-f64) "    movsd "]
              [else "    movq "])
            (compiler_abi.compiler-abi-register-spelling source)
            ", "
            (compiler-backend-stack-arg-area-slot
              area
              target
              convention
              slot
              backend-state)
            "\n")))
      (set! index (+ index 1)))
    (let
      [moves
        (try
          (compiler-backend-emit-arg-move-list
            assignments
            (compiler-backend-scalar-arg-plan-moves args (& plan))
            backend-state))]
      (be_state.compiler-backend-asm-append out moves)
      (compiler-backend-emit-memory-sourced-stack-args-into
        out
        area
        type-segment-bases
        target
        convention
        assignments
        args
        types
        (& plan)
        0
        backend-state))))

(define compiler-backend-group-word-class-gp : i64
  0)
(define compiler-backend-group-word-class-f32 : i64
  1)
(define compiler-backend-group-word-class-f64 : i64
  2)
(define compiler-backend-group-word-class-group-gp : i64
  3)
(define compiler-backend-group-word-class-group-sse : i64
  4)
(define compiler-backend-group-word-class-sysv-mem : i64
  5)

(defstruct CompilerBackendGroupCallPlan
  (word-count i64)
  (arg-indices (__tl_dyn-array i64))
  (sub-indices (__tl_dyn-array i64))
  (dests (__tl_dyn-array i64))
  (stack-slots (__tl_dyn-array i64))
  (classes (__tl_dyn-array i64))
  (sources (__tl_dyn-array i64))
  (mem-sizes (__tl_dyn-array i64)))

(define (compiler-backend-call-args-group-parallel-eligible?
  [type-segment-bases : i64]
  [target : be_state.CompilerBackendTarget]
  [convention : compiler_abi.CompilerCallConvention]
  [args : (& args compiler_ir_types.CompilerIrCallArgs)]
  [types : (& types compiler_ast_types.AstTypeList)]
  [c-abi? : bool]
  [program-index : be_state.CompilerBackendProgramIndex]) : bool
  (let
    [count : i64 (compiler_ir_types.compiler-ir-call-args-count args)]
    [has-group? : bool false]
    [has-private-mem? : bool false]
    [ok : bool true]
    [index : i64 0]
    (while (and ok (< index count))
      (let
        [ty : compiler_ast_types.AstType
          (compiler-backend-call-arg-type-at type-segment-bases types index)]
        [is-group? : bool
          (be_facts.compiler-backend-group-type?
            type-segment-bases
            program-index
            (& ty))]
        [mem-agg? : bool
          (> (compiler-backend-c-memory-arg-size target c-abi? args index) 0)]
        [private-mem? : bool
          (compiler-backend-private-memory-type?
            type-segment-bases
            target
            convention
            c-abi?
            (& ty))]
        (cond
          [mem-agg? (set! ok false)]
          [private-mem? (set! has-private-mem? true)]
          [is-group?
            (match (be_facts.compiler-backend-call-arg-at args index)
              [(Var _) (set! has-group? true)]
              [_ (set! ok false)])]
          [else unit]))
      (set! index (+ index 1)))
    (and ok (or has-group? has-private-mem?))))

(define (compiler-backend-group-word-source-reg
  [backend-state : be_state.CompilerBackendState]
  [assignments : compiler_regalloc.CompilerRegAssignmentTable]
  [var : i64]
  [word-index : i64]) : i64
  (match (be_facts.compiler-backend-const-pack-word
    backend-state
    var
    word-index)
    [(Some _) compiler_abi.compiler-reg-id-invalid]
    [(No)
      (match (be_operand.compiler-backend-emit-assignment-lookup
        backend-state
        assignments
        var)
        [(Some location)
          (match location
            [(RegisterPair r0 r1)
              (if (= word-index 0)
                r0
                r1)]
            [_ compiler_abi.compiler-reg-id-invalid])]
        [(No) compiler_abi.compiler-reg-id-invalid])]))

(define (compiler-backend-group-call-plan
  [type-segment-bases : i64]
  [target : be_state.CompilerBackendTarget]
  [convention : compiler_abi.CompilerCallConvention]
  [assignments : compiler_regalloc.CompilerRegAssignmentTable]
  [args : (& args compiler_ir_types.CompilerIrCallArgs)]
  [types : (& types compiler_ast_types.AstTypeList)]
  [c-abi? : bool]
  [int-idx : i64]
  [float-idx : i64]
  [position : i64]
  [stack-idx : i64]
  [program-index : be_state.CompilerBackendProgramIndex]
  [backend-state : be_state.CompilerBackendState]) : CompilerBackendGroupCallPlan
  (let
    [count : i64 (compiler_ir_types.compiler-ir-call-args-count args)]
    [cap : i64 (* 2 count)]
    [arg-indices : (__tl_dyn-array i64) (__tl_make-array i64 cap)]
    [sub-indices : (__tl_dyn-array i64) (__tl_make-array i64 cap)]
    [dests : (__tl_dyn-array i64) (__tl_make-array i64 cap)]
    [stack-slots : (__tl_dyn-array i64) (__tl_make-array i64 cap)]
    [classes : (__tl_dyn-array i64) (__tl_make-array i64 cap)]
    [sources : (__tl_dyn-array i64) (__tl_make-array i64 cap)]
    [mem-sizes : (__tl_dyn-array i64) (__tl_make-array i64 cap)]
    [w : i64 0]
    [ints : i64 int-idx]
    [floats : i64 float-idx]
    [pos : i64 position]
    [stack : i64 stack-idx]
    [index : i64 0]
    (while (< index count)
      (let
        [ty : compiler_ast_types.AstType
          (compiler-backend-call-arg-type-at type-segment-bases types index)]
        [private-memory-size : i64
          (if (not c-abi?)
            (be_facts.compiler-backend-abi-memory-size
              type-segment-bases
              (compiler-backend-call-arg-type-at type-segment-bases types index))
            0)]
        (cond
          [(and
            (be_state.compiler-backend-target-sysv-aggregates?
              target
              convention)
            (> private-memory-size 0))
            (set! (array-ref arg-indices w) index)
            (set! (array-ref sub-indices w) -2)
            (set! (array-ref dests w) compiler_abi.compiler-reg-id-invalid)
            (set! (array-ref stack-slots w) stack)
            (set!
              (array-ref classes w)
              compiler-backend-group-word-class-sysv-mem)
            (set!
              (array-ref sources w)
              (compiler-backend-arg-value-source-reg
                backend-state
                assignments
                (& (be_facts.compiler-backend-call-arg-at args index))))
            (set! (array-ref mem-sizes w) private-memory-size)
            (set! w (+ w 1))
            (set! pos (+ pos 1))
            (set!
              stack
              (+
                stack
                (compiler-backend-stack-slots-for-size private-memory-size)))]
          [(be_facts.compiler-backend-group-type?
              type-segment-bases
              program-index
              (& ty))
            (let
              [var-id : i64
                (match (be_facts.compiler-backend-call-arg-at args index)
                  [(Var v) v]
                  [_ -1])]
              [linux-group-fits : bool
                (compiler-backend-linux-group-register-banks-fit?
                  type-segment-bases
                  target
                  convention
                  program-index
                  (&
                    (compiler-backend-call-arg-type-at
                      type-segment-bases
                      types
                      index))
                  ints
                  floats
                  pos)]
              [atomic-stack? : bool
                (and
                  (be_state.compiler-backend-target-sysv-aggregates?
                    target
                    convention)
                  (not linux-group-fits))]
              (for [sub (iterator.range 0 2)]
                (let
                  [sse? : bool
                    (be_facts.compiler-backend-group-word-sse?
                      type-segment-bases
                      program-index
                      (& ty)
                      sub)]
                  [to-stack? : bool
                    (or
                      atomic-stack?
                      (be_scalar.compiler-backend-stack-call-arg-for-banks?
                        target
                        convention
                        sse?
                        ints
                        floats
                        pos))]
                  (set! (array-ref arg-indices w) index)
                  (set! (array-ref sub-indices w) sub)
                  (set!
                    (array-ref classes w)
                    (if sse?
                      compiler-backend-group-word-class-group-sse
                      compiler-backend-group-word-class-group-gp))
                  (set!
                    (array-ref sources w)
                    (compiler-backend-group-word-source-reg
                      backend-state
                      assignments
                      var-id
                      sub))
                  (set! (array-ref mem-sizes w) 0)
                  (if to-stack?
                    (begin
                      (set!
                        (array-ref dests w)
                        compiler_abi.compiler-reg-id-invalid)
                      (set! (array-ref stack-slots w) stack)
                      (set! stack (+ stack 1)))
                    (begin
                      (set!
                        (array-ref dests w)
                        (if sse?
                          (compiler_abi.compiler-abi-float-arg-register-id
                            (be_state.compiler-backend-target-abi target)
                            convention
                            (be_facts.compiler-backend-call-bank-index
                              target
                              convention
                              floats
                              pos))
                          (compiler_abi.compiler-abi-gp-arg-register-id
                            (be_state.compiler-backend-target-abi target)
                            convention
                            (be_facts.compiler-backend-call-bank-index
                              target
                              convention
                              ints
                              pos))))
                      (set! (array-ref stack-slots w) -1)))
                  (if atomic-stack?
                    unit
                    (if sse?
                      (set! floats (+ floats 1))
                      (set! ints (+ ints 1))))
                  (set! pos (+ pos 1))
                  (set! w (+ w 1)))))]
          [else
            (let
              [is-float : bool (be_operand.compiler-backend-float-type? (& ty))]
              (set! (array-ref arg-indices w) index)
              (set! (array-ref sub-indices w) -1)
              (set!
                (array-ref classes w)
                (match ty
                  [(F32) compiler-backend-group-word-class-f32]
                  [(F64) compiler-backend-group-word-class-f64]
                  [_ compiler-backend-group-word-class-gp]))
              (set!
                (array-ref sources w)
                (compiler-backend-arg-value-source-reg
                  backend-state
                  assignments
                  (& (be_facts.compiler-backend-call-arg-at args index))))
              (set! (array-ref mem-sizes w) 0)
              (if (be_scalar.compiler-backend-stack-call-arg-for-banks?
                target
                convention
                is-float
                ints
                floats
                pos)
                (begin
                  (set!
                    (array-ref dests w)
                    compiler_abi.compiler-reg-id-invalid)
                  (set! (array-ref stack-slots w) stack)
                  (set! stack (+ stack 1)))
                (begin
                  (set!
                    (array-ref dests w)
                    (if is-float
                      (compiler_abi.compiler-abi-float-arg-register-id
                        (be_state.compiler-backend-target-abi target)
                        convention
                        (be_facts.compiler-backend-call-bank-index
                          target
                          convention
                          floats
                          pos))
                      (compiler_abi.compiler-abi-gp-arg-register-id
                        (be_state.compiler-backend-target-abi target)
                        convention
                        (be_facts.compiler-backend-call-bank-index
                          target
                          convention
                          ints
                          pos))))
                  (set! (array-ref stack-slots w) -1)))
              (if is-float
                (set! floats (+ floats 1))
                (set! ints (+ ints 1)))
              (set! pos (+ pos 1))
              (set! w (+ w 1)))]))
      (set! index (+ index 1)))
    (CompilerBackendGroupCallPlan
      w
      arg-indices
      sub-indices
      dests
      stack-slots
      classes
      sources
      mem-sizes)))

(define (compiler-backend-group-call-plan-moves
  [backend-state : be_state.CompilerBackendState]
  [args : (& args compiler_ir_types.CompilerIrCallArgs)]
  [plan : (& plan CompilerBackendGroupCallPlan)]
  [vars : i64]) : CompilerBackendArgMoveSeq
  (let
    [out : CompilerBackendArgMoveSeq
      (compiler-backend-arg-move-seq-with-capacity plan.word-count)]
    (for [i (iterator.range 0 plan.word-count)]
      (let
        [dest : i64 (array-ref plan.dests i)]
        [sub : i64 (array-ref plan.sub-indices i)]
        [cls : i64 (array-ref plan.classes i)]
        [src-reg : i64 (array-ref plan.sources i)]
        [arg-idx : i64 (array-ref plan.arg-indices i)]
        (if (= dest compiler_abi.compiler-reg-id-invalid)
          unit
          (compiler-backend-arg-move-push!
            (&mut out)
            (BackendArgMove
              dest
              (cond
                [(>= sub 0)
                  (if (not (= src-reg compiler_abi.compiler-reg-id-invalid))
                    (BackendArgMoveReg src-reg)
                    (let
                      [var-id : i64
                        (match (be_facts.compiler-backend-call-arg-at
                          args
                          arg-idx)
                          [(Var v) v]
                          [_ -1])]
                      (match (be_facts.compiler-backend-const-pack-word
                        backend-state
                        var-id
                        sub)
                        [(Some const-val) (BackendArgMoveValue const-val)]
                        [(No)
                          (BackendArgMoveGroupWord
                            var-id
                            sub
                            vars
                            (= cls compiler-backend-group-word-class-group-sse))])))]
                [(= cls compiler-backend-group-word-class-gp)
                  (BackendArgMoveValue
                    (be_facts.compiler-backend-call-arg-at args arg-idx))]
                [else
                  (BackendArgMoveFloatValue
                    (be_facts.compiler-backend-call-arg-at args arg-idx)
                    (= cls compiler-backend-group-word-class-f32))]))))))
    out))

(define (compiler-backend-group-call-plan-hazard?
  [backend-state : be_state.CompilerBackendState]
  [assignments : compiler_regalloc.CompilerRegAssignmentTable]
  [args : (& args compiler_ir_types.CompilerIrCallArgs)]
  [plan : (& plan CompilerBackendGroupCallPlan)]
  [vars : i64]) : bool
  (let
    [reg-stack-or-mem? : bool false]
    [seen-stack? : bool false]
    [has-group-or-xmm? : bool false]
    [stage-bit : i64
      (be_scalar.compiler-backend-stack-call-arg-stage-peek-bit backend-state)]
    [xmm15-id : i64 (+ compiler_abi.compiler-reg-id-xmm-base 15)]
    (for [i (iterator.range 0 plan.word-count)]
      (let
        [cls : i64 (array-ref plan.classes i)]
        [sub : i64 (array-ref plan.sub-indices i)]
        [dest : i64 (array-ref plan.dests i)]
        [src : i64 (array-ref plan.sources i)]
        (when
          (or
            (>= sub 0)
            (= cls compiler-backend-group-word-class-f32)
            (= cls compiler-backend-group-word-class-f64)
            (and
              (!= dest compiler_abi.compiler-reg-id-invalid)
              (compiler_abi.compiler-abi-xmm-register-id? dest))
            (and
              (!= src compiler_abi.compiler-reg-id-invalid)
              (compiler_abi.compiler-abi-xmm-register-id? src)))
          (set! has-group-or-xmm? true))))
    (for [i (iterator.range 0 plan.word-count)]
      (let
        [cls : i64 (array-ref plan.classes i)]
        [slot : i64 (array-ref plan.stack-slots i)]
        [src : i64 (array-ref plan.sources i)]
        (cond
          [(= cls compiler-backend-group-word-class-sysv-mem)
            (when has-group-or-xmm? (set! reg-stack-or-mem? true))
            (when
              (!= src compiler_abi.compiler-reg-id-invalid)
              (when
                (or
                  (= src compiler_abi.compiler-reg-id-r10)
                  (= src compiler_abi.compiler-reg-id-r11)
                  (and
                    seen-stack?
                    (!=
                      (bit-and
                        stage-bit
                        (be_operand.compiler-backend-scavenge-reg-id-bit src))
                      0)))
                (set! reg-stack-or-mem? true))
              (for [j (iterator.range 0 i)]
                (when
                  (= (array-ref plan.dests j) src)
                  (set! reg-stack-or-mem? true))))]
          [(not (= src compiler_abi.compiler-reg-id-invalid))
            (when
              (or
                (= src compiler_abi.compiler-reg-id-r10)
                (= src compiler_abi.compiler-reg-id-r11)
                (= src xmm15-id)
                (and
                  (or (>= slot 0) seen-stack?)
                  (not
                    (=
                      (bit-and
                        stage-bit
                        (be_operand.compiler-backend-scavenge-reg-id-bit src))
                      0))))
              (set! reg-stack-or-mem? true))
            (when
              (>= slot 0)
              (for [j (iterator.range 0 i)]
                (when
                  (= (array-ref plan.dests j) src)
                  (set! reg-stack-or-mem? true))))]
          [else unit])
        (when (>= slot 0) (set! seen-stack? true))))
    (or
      reg-stack-or-mem?
      (compiler-backend-arg-moves-conflict?
        backend-state
        assignments
        (&
          (compiler-backend-group-call-plan-moves backend-state args plan vars))))))

(define (compiler-backend-group-sysv-mem-step1-gp-scratch [exclude-mask : i64]) : String
  (cond
    [(=
        (bit-and
          exclude-mask
          (be_operand.compiler-backend-scavenge-reg-id-bit
            compiler_abi.compiler-reg-id-r10))
        0)
      "%r10"]
    [(=
        (bit-and
          exclude-mask
          (be_operand.compiler-backend-scavenge-reg-id-bit
            compiler_abi.compiler-reg-id-r11))
        0)
      "%r11"]
    [(=
        (bit-and
          exclude-mask
          (be_operand.compiler-backend-scavenge-reg-id-bit
            compiler_abi.compiler-reg-id-rax))
        0)
      "%rax"]
    [(=
        (bit-and
          exclude-mask
          (be_operand.compiler-backend-scavenge-reg-id-bit
            compiler_abi.compiler-reg-id-r9))
        0)
      "%r9"]
    [(=
        (bit-and
          exclude-mask
          (be_operand.compiler-backend-scavenge-reg-id-bit
            compiler_abi.compiler-reg-id-r8))
        0)
      "%r8"]
    [(=
        (bit-and
          exclude-mask
          (be_operand.compiler-backend-scavenge-reg-id-bit
            compiler_abi.compiler-reg-id-rcx))
        0)
      "%rcx"]
    [(=
        (bit-and
          exclude-mask
          (be_operand.compiler-backend-scavenge-reg-id-bit
            compiler_abi.compiler-reg-id-rdx))
        0)
      "%rdx"]
    [(=
        (bit-and
          exclude-mask
          (be_operand.compiler-backend-scavenge-reg-id-bit
            compiler_abi.compiler-reg-id-rsi))
        0)
      "%rsi"]
    [(=
        (bit-and
          exclude-mask
          (be_operand.compiler-backend-scavenge-reg-id-bit
            compiler_abi.compiler-reg-id-rdi))
        0)
      "%rdi"]
    [else ""]))

(define (compiler-backend-group-sysv-mem-step1-xmm-scratch-id
  [xmm-exclude-mask : i64]) : i64
  (let
    [idx : i64 15]
    (while (>= idx 0)
      (when
        (= (bit-and xmm-exclude-mask (shl 1 idx)) 0)
        (return (compiler_abi.compiler-abi-xmm-register-id idx)))
      (set! idx (- idx 1)))
    (compiler_abi.compiler-abi-xmm-register-id 15)))

(define (compiler-backend-emit-group-call-plan-into
  [out : (&mut out be_state.CompilerBackendAsmBuf)]
  [area : CompilerBackendStackArgArea]
  [type-segment-bases : i64]
  [target : be_state.CompilerBackendTarget]
  [convention : compiler_abi.CompilerCallConvention]
  [assignments : compiler_regalloc.CompilerRegAssignmentTable]
  [args : (& args compiler_ir_types.CompilerIrCallArgs)]
  [types : (& types compiler_ast_types.AstTypeList)]
  [plan : (& plan CompilerBackendGroupCallPlan)]
  [vars : i64]
  [backend-state : be_state.CompilerBackendState]) : be_state.ResultCompilerBackend
  ;; Step 1a: emit all non-sysv-mem register-sourced stack words before any
  ;; argument or scratch register is overwritten.
  (for [i (iterator.range 0 plan.word-count)]
    (let
      [cls : i64 (array-ref plan.classes i)]
      [slot : i64 (array-ref plan.stack-slots i)]
      [source : i64 (array-ref plan.sources i)]
      (when
        (and
          (>= slot 0)
          (not (= cls compiler-backend-group-word-class-sysv-mem))
          (not (= source compiler_abi.compiler-reg-id-invalid)))
        (be_state.compiler-backend-asm-append5
          out
          (cond
            [(not (compiler_abi.compiler-abi-xmm-register-id? source))
              "    movq "]
            [(= cls compiler-backend-group-word-class-f32) "    movss "]
            [(= cls compiler-backend-group-word-class-f64) "    movsd "]
            [else "    movq "])
          (compiler_abi.compiler-abi-register-spelling source)
          ", "
          (compiler-backend-stack-arg-area-slot
            area
            target
            convention
            slot
            backend-state)
          "\n"))))
  ;; Step 1b: emit register-homed SysV private-memory copies before Step 2
  ;; overwrites argument registers, choosing GP/XMM staging scratches disjoint
  ;; from every live Step-2 source and remaining register-homed sysv-mem source.
  (let
    [step2-gp-src-mask : i64 0]
    [step2-xmm-src-mask : i64 0]
    [has-reg-sysv-mem? : bool false]
    (for [i (iterator.range 0 plan.word-count)]
      (let
        [cls : i64 (array-ref plan.classes i)]
        [dest : i64 (array-ref plan.dests i)]
        [source : i64 (array-ref plan.sources i)]
        (when
          (and
            (= cls compiler-backend-group-word-class-sysv-mem)
            (not (= source compiler_abi.compiler-reg-id-invalid)))
          (set! has-reg-sysv-mem? true))
        (when
          (and
            (not (= dest compiler_abi.compiler-reg-id-invalid))
            (not (= source compiler_abi.compiler-reg-id-invalid)))
          (if (compiler_abi.compiler-abi-xmm-register-id? source)
            (set!
              step2-xmm-src-mask
              (bit-or
                step2-xmm-src-mask
                (shl 1 (- source compiler_abi.compiler-reg-id-xmm-base))))
            (set!
              step2-gp-src-mask
              (bit-or
                step2-gp-src-mask
                (be_operand.compiler-backend-scavenge-reg-id-bit source)))))))
    (when
      has-reg-sysv-mem?
      (let
        [copy-xmm-id : i64
          (compiler-backend-group-sysv-mem-step1-xmm-scratch-id
            step2-xmm-src-mask)]
        [copy-xmm : String
          (compiler_abi.compiler-abi-register-spelling copy-xmm-id)]
        [save-xmm : String
          (compiler_abi.compiler-abi-register-spelling
            (compiler-backend-group-sysv-mem-step1-xmm-scratch-id
              (bit-or
                step2-xmm-src-mask
                (shl 1 (- copy-xmm-id compiler_abi.compiler-reg-id-xmm-base)))))]
        (for [i (iterator.range 0 plan.word-count)]
          (let
            [cls : i64 (array-ref plan.classes i)]
            [slot : i64 (array-ref plan.stack-slots i)]
            [source : i64 (array-ref plan.sources i)]
            [arg-idx : i64 (array-ref plan.arg-indices i)]
            [mem-size : i64 (array-ref plan.mem-sizes i)]
            (when
              (and
                (= cls compiler-backend-group-word-class-sysv-mem)
                (not (= source compiler_abi.compiler-reg-id-invalid)))
              (let
                [direct-gp? : bool
                  (and
                    (= (% mem-size 4) 0)
                    (not (compiler_abi.compiler-abi-xmm-register-id? source)))]
                [gp-exclude : i64 step2-gp-src-mask]
                (unless
                  direct-gp?
                  (for [j (iterator.range (+ i 1) plan.word-count)]
                    (let
                      [j-src : i64 (array-ref plan.sources j)]
                      (when
                        (and
                          (=
                            (array-ref plan.classes j)
                            compiler-backend-group-word-class-sysv-mem)
                          (!= j-src compiler_abi.compiler-reg-id-invalid))
                        (set!
                          gp-exclude
                          (bit-or
                            gp-exclude
                            (be_operand.compiler-backend-scavenge-reg-id-bit
                              j-src)))))))
                (let
                  [picked : String
                    (if direct-gp?
                      (compiler_abi.compiler-abi-register-spelling source)
                      (compiler-backend-group-sysv-mem-step1-gp-scratch
                        gp-exclude))]
                  [spill-r10? : bool (string.eq (& picked) "")]
                  [src-reg : String
                    (if spill-r10?
                      "%r10"
                      picked)]
                  [head
                    (try
                      (be_scalar.compiler-backend-emit-c-memory-stack-arg-with-regs
                        type-segment-bases
                        target
                        convention
                        assignments
                        (be_facts.compiler-backend-call-arg-at args arg-idx)
                        slot
                        mem-size
                        src-reg
                        (string.copy (& copy-xmm))
                        backend-state))]
                  (when
                    spill-r10?
                    (be_state.compiler-backend-asm-append-movq!
                      out
                      "%r10"
                      (string.copy (& save-xmm))))
                  (be_state.compiler-backend-asm-append out head)
                  (when
                    spill-r10?
                    (be_state.compiler-backend-asm-append-movq!
                      out
                      (string.copy (& save-xmm))
                      "%r10"))))))))))
  ;; Step 2: fill all GP and XMM argument registers (scalars and group words)
  ;; via the parallel-move scheduler.
  (let
    [moves
      (try
        (compiler-backend-emit-arg-move-list
          assignments
          (compiler-backend-group-call-plan-moves backend-state args plan vars)
          backend-state))]
    (be_state.compiler-backend-asm-append out moves))
  ;; Step 3: emit all memory-, immediate-, and const-pack-sourced stack words,
  ;; including memory-homed SysV private-memory copies (after Step 2 has
  ;; finished reading all live register sources).
  (for [i (iterator.range 0 plan.word-count)]
    (let
      [cls : i64 (array-ref plan.classes i)]
      [slot : i64 (array-ref plan.stack-slots i)]
      [source : i64 (array-ref plan.sources i)]
      [sub : i64 (array-ref plan.sub-indices i)]
      [arg-idx : i64 (array-ref plan.arg-indices i)]
      (cond
        [(or (< slot 0) (not (= source compiler_abi.compiler-reg-id-invalid)))
          unit]
        [(= cls compiler-backend-group-word-class-sysv-mem)
          (let
            [head
              (try
                (be_scalar.compiler-backend-emit-c-memory-stack-arg
                  type-segment-bases
                  target
                  convention
                  assignments
                  (be_facts.compiler-backend-call-arg-at args arg-idx)
                  slot
                  (array-ref plan.mem-sizes i)
                  backend-state))]
            (be_state.compiler-backend-asm-append out head))]
        [(>= sub 0)
          (let
            [var-id : i64
              (match (be_facts.compiler-backend-call-arg-at args arg-idx)
                [(Var v) v]
                [_ -1])]
            [slot-str : String
              (compiler-backend-stack-arg-area-slot
                area
                target
                convention
                slot
                backend-state)]
            [scratch : String
              (be_scalar.compiler-backend-stack-call-arg-stage backend-state)]
            (match (be_facts.compiler-backend-const-pack-word
              backend-state
              var-id
              sub)
              [(Some const-val)
                (let
                  [asm
                    (try
                      (be_scalar.compiler-backend-emit-const-pack-stack-word
                        assignments
                        (& const-val)
                        scratch
                        slot-str
                        backend-state))]
                  (be_state.compiler-backend-asm-append out asm))]
              [(No)
                (let
                  [operand
                    (try
                      (be_scalar.compiler-backend-group-word-operand-with-backend-state
                        assignments
                        var-id
                        sub
                        vars
                        backend-state))]
                  ;; A word already in its incoming slot (a direct-home
                  ;; parameter forwarded to the slot it arrived in) stays.
                  (unless
                    (string.eq operand slot-str)
                    (be_state.compiler-backend-asm-append
                      out
                      (be_scalar.compiler-backend-emit-group-stack-word-copy
                        operand
                        scratch
                        slot-str))))]))]
        [else
          (let
            [_
              (try
                (compiler-backend-emit-stack-arg-to-area-into
                  out
                  area
                  type-segment-bases
                  target
                  convention
                  assignments
                  (be_facts.compiler-backend-call-arg-at args arg-idx)
                  (compiler-backend-call-arg-type-at
                    type-segment-bases
                    types
                    arg-idx)
                  (not (= cls compiler-backend-group-word-class-gp))
                  slot
                  backend-state))]
            unit)])))
  (Ok ""))

(define (compiler-backend-emit-call-args-into
  [out : (&mut out be_state.CompilerBackendAsmBuf)]
  [type-segment-bases : i64]
  [target : be_state.CompilerBackendTarget]
  [convention : compiler_abi.CompilerCallConvention]
  [assignments : compiler_regalloc.CompilerRegAssignmentTable]
  [args : (& compiler_ir_types.CompilerIrCallArgs)]
  [types : (& compiler_ast_types.AstTypeList)]
  [c-abi? : bool]
  [arg-index : i64]
  [int-idx : i64]
  [float-idx : i64]
  [position : i64]
  [stack-idx : i64]
  [func-diag : (& compiler_diagnostic.CompilerDiagnostic)]
  [program-index : be_state.CompilerBackendProgramIndex]
  [vars : i64]
  [backend-state : be_state.CompilerBackendState]) : be_state.ResultCompilerBackend
  ;; Intercept only a fresh (arg-index 0) call whose args are all GP
  ;; register-passed scalars from the caller's current ABI bank position AND that
  ;; has a real register source/dest conflict; emit those via the sound parallel
  ;; move. Every other call (including the conflict-free common case) delegates
  ;; to the byte-identical naive path.
  (let
    [parallel? : bool
      (and
        (= arg-index 0)
        (compiler-backend-call-args-gp-parallel-from?
          type-segment-bases
          target
          convention
          args
          types
          c-abi?
          program-index
          int-idx
          position))]
    ;; Built once: the conflict test and the parallel emission read the same
    ;; moves.
    [arg-moves : CompilerBackendArgMoveSeq
      (if parallel?
        (compiler-backend-arg-moves-build-at
          target
          convention
          args
          int-idx
          position)
        (compiler-backend-arg-move-seq-with-capacity 0))]
    (cond
      [(and
          parallel?
          (compiler-backend-arg-moves-conflict?
            backend-state
            assignments
            arg-moves))
        (let
          [moves
            (try
              (compiler-backend-emit-arg-move-list
                assignments
                arg-moves
                backend-state))]
          (be_state.compiler-backend-asm-append out moves)
          (Ok ""))]
      ;; The same interception one arity up: an all-GP call that OVERFLOWS its
      ;; argument registers and whose stack args or register prefix read a
      ;; register. Its overflow is stored before any argument register is written
      ;; (compiler-backend-emit-call-args-parallel-into).
      [(and
          (= arg-index 0)
          (compiler-backend-call-args-gp-stack-first?
            type-segment-bases
            target
            convention
            assignments
            args
            types
            c-abi?
            program-index
            int-idx
            position
            backend-state))
        (compiler-backend-emit-call-args-parallel-into
          out
          (OutgoingStackArgArea)
          type-segment-bases
          target
          convention
          assignments
          args
          types
          int-idx
          float-idx
          position
          stack-idx
          backend-state)]
      [(and
          (= arg-index 0)
          (not
            (compiler_regalloc.compiler-reg-assignment-table-empty? assignments))
          (compiler-backend-call-args-group-parallel-eligible?
            type-segment-bases
            target
            convention
            args
            types
            c-abi?
            program-index))
        (let
          [group-plan : CompilerBackendGroupCallPlan
            (compiler-backend-group-call-plan
              type-segment-bases
              target
              convention
              assignments
              args
              types
              c-abi?
              int-idx
              float-idx
              position
              stack-idx
              program-index
              backend-state)]
          (if (compiler-backend-group-call-plan-hazard?
            backend-state
            assignments
            args
            (& group-plan)
            vars)
            (compiler-backend-emit-group-call-plan-into
              out
              (OutgoingStackArgArea)
              type-segment-bases
              target
              convention
              assignments
              args
              types
              (& group-plan)
              vars
              backend-state)
            (compiler-backend-emit-call-args-with-assignments-into
              out
              type-segment-bases
              target
              convention
              assignments
              args
              types
              c-abi?
              arg-index
              int-idx
              float-idx
              position
              stack-idx
              func-diag
              program-index
              vars
              backend-state)))]
      [else
        (compiler-backend-emit-call-args-with-assignments-into
          out
          type-segment-bases
          target
          convention
          assignments
          args
          types
          c-abi?
          arg-index
          int-idx
          float-idx
          position
          stack-idx
          func-diag
          program-index
          vars
          backend-state)])))

;; String-returning shim for the call emitters that still hand their argument
;; block back as text: one sequence buffer for the whole marshalling block
;; instead of one String per argument plus a re-copying append fold.
(define (compiler-backend-emit-call-args
  [type-segment-bases : i64]
  [target : be_state.CompilerBackendTarget]
  [convention : compiler_abi.CompilerCallConvention]
  [assignments : compiler_regalloc.CompilerRegAssignmentTable]
  [args : (& compiler_ir_types.CompilerIrCallArgs)]
  [types : (& compiler_ast_types.AstTypeList)]
  [c-abi? : bool]
  [arg-index : i64]
  [int-idx : i64]
  [float-idx : i64]
  [position : i64]
  [stack-idx : i64]
  [func-diag : (& func-diag compiler_diagnostic.CompilerDiagnostic)]
  [program-index : be_state.CompilerBackendProgramIndex]
  [vars : i64]
  [backend-state : be_state.CompilerBackendState]) : be_state.ResultCompilerBackend
  (let
    [seq : be_state.CompilerBackendAsmBuf
      (be_state.compiler-backend-asm-buf-with-capacity
        be_state.compiler-backend-asm-seq-capacity)]
    [_
      (try
        (compiler-backend-emit-call-args-into
          (&mut seq)
          type-segment-bases
          target
          convention
          assignments
          args
          types
          c-abi?
          arg-index
          int-idx
          float-idx
          position
          stack-idx
          func-diag
          program-index
          vars
          backend-state))]
    (Ok (be_state.compiler-backend-asm-buf-finish (& seq)))))

(define (compiler-backend-tail-final-stack-slot
  [target : be_state.CompilerBackendTarget]
  [stack-idx : i64]
  [backend-state : be_state.CompilerBackendState]) : String
  (be_operand.compiler-backend-frame-offset-with-backend-state
    backend-state
    (be_facts.compiler-backend-incoming-stack-arg-offset target stack-idx)))

(define (compiler-backend-emit-direct-tail-stack-call-arg
  [type-segment-bases : i64]
  [target : be_state.CompilerBackendTarget]
  [assignments : compiler_regalloc.CompilerRegAssignmentTable]
  [value : compiler_ir_types.CompilerIrValue]
  [arg-ty : compiler_ast_types.AstType]
  [is-float : bool]
  [stack-idx : i64]
  [backend-state : be_state.CompilerBackendState]) : be_state.ResultCompilerBackend
  (let
    [slot : String
      (compiler-backend-tail-final-stack-slot target stack-idx backend-state)]
    (cond
      [(compiler-backend-tail-stack-arg-in-place?
          target
          assignments
          (& value)
          stack-idx
          backend-state)
        (Ok "")]
      [is-float
        (let
          [scav : String
            (be_scalar.compiler-backend-stack-call-arg-stage backend-state)]
          [gp-part : String
            (be_scalar.compiler-backend-float-bits-gp-reg
              type-segment-bases
              scav
              arg-ty)]
          [head
            (try
              (be_scalar.compiler-backend-emit-load-float-bits-to-gp
                type-segment-bases
                assignments
                value
                arg-ty
                scav
                backend-state))]
          (Ok
            (str_cat.str-cat
              head
              "    "
              (be_scalar.compiler-backend-float-bits-load-mnemonic
                type-segment-bases
                arg-ty)
              " "
              gp-part
              ", "
              slot
              "\n")))]
      [else
        (match (be_operand.compiler-backend-immediate-operand
          backend-state
          value)
          [(Some imm) (Ok (be_scalar.asm2 "    movq " imm slot))]
          [(No)
            (let
              [scav : String
                (be_scalar.compiler-backend-stack-call-arg-stage backend-state)]
              [head
                (try
                  (be_operand.compiler-backend-emit-load-value
                    assignments
                    value
                    scav
                    backend-state))]
              (Ok (str_cat.str-cat head "    movq " scav ", " slot "\n")))])])))

;; True when `value` is a variable whose home is incoming stack slot
;; `stack-idx` itself: a direct-home parameter forwarded by a tail call to the
;; slot it arrived in, so the store would rewrite the value already there.
(define (compiler-backend-tail-stack-arg-in-place?
  [target : be_state.CompilerBackendTarget]
  [assignments : compiler_regalloc.CompilerRegAssignmentTable]
  [value : (& compiler_ir_types.CompilerIrValue)]
  [stack-idx : i64]
  [backend-state : be_state.CompilerBackendState]) : bool
  (match value
    [(Var var)
      (match (be_operand.compiler-backend-emit-assignment-lookup
        backend-state
        assignments
        var)
        [(Some location)
          (match location
            [(Spill offset)
              (=
                offset
                (be_facts.compiler-backend-incoming-stack-arg-offset
                  target
                  stack-idx))]
            [_ false])]
        [(No) false])]
    [_ false]))

(define (compiler-backend-phi-temp-pick-reg-iter
  [function-state : be_state.CompilerBackendFunctionState]
  [occupied-mask : i64]
  [exclude-mask : i64]
  [plan-mask : i64]
  [cands : (& cands (__tl_dyn-array i64))]
  [n : i64]) : i64
  (for [i (iterator.range 0 n)]
    (when
      (be_operand.compiler-backend-scavenge-candidate-ok?
        function-state
        occupied-mask
        exclude-mask
        plan-mask
        (array-ref cands i))
      (return (array-ref cands i))))
  compiler_abi.compiler-reg-id-invalid)

;; The phi copies a two-way branch owes each successor, and the labels it
;; jumps to so they run: a side with copies goes through an edge block of its
;; own, emitted after the branch by compiler-backend-emit-branch-edges.
(defstruct CompilerBackendBranchEdges
  (true-copies String)
  (false-copies String)
  (true-target i64)
  (false-target i64)
  (fallthrough be_state.CompilerBackendMaybeLabel))

(defenum ResultCompilerBackendBranchEdges
  (:must-use)
  (Ok CompilerBackendBranchEdges)
  (Err (Box compiler_diagnostic.CompilerDiagnostic)))

;; C leaves the bits above a bool result undefined, and a bool is read from its
;; whole register. A narrow integer is not: its readers use the type's width.
(define (compiler-backend-call-result-normalize
  [normalize? : bool]
  [reg : (& reg str)]
  [ty : (& ty compiler_ast_types.AstType)]) : String
  (if (and normalize? (string.eq reg "%rax"))
    (match ty
      [(Bool) "    movzbl %al, %eax\n"]
      [_ ""])
    ""))

(define (compiler-backend-tls-current-arena-call-id? [name-id : i64]) : bool
  (cbi.compiler-builtin-backend-tls-current-arena-call-id? name-id))

(define (compiler-backend-inline-arena-tls?
  [name : i64]
  [index : be_state.CompilerBackendProgramIndex]) : bool
  (and
    (compiler-backend-tls-current-arena-call-id? name)
    (not (be_state.compiler-backend-state-host-arena? index.backend-state))
    (not (be_operand.compiler-backend-index-function-defines? index name))))

(define (compiler-backend-atomic-i32-call? [name : (& name str)]) : bool
  (or
    (string.eq name "tl_atomic_i32_load_ptr")
    (string.eq name "tl_atomic_i32_store_ptr")
    (string.eq name "tl_atomic_i32_add_ptr")
    (string.eq name "tl_atomic_i32_fetch_add_ptr")
    (string.eq name "tl_atomic_i32_cas_ptr")))

(define (compiler-backend-atomic-op-load? [name : (& name str)]) : bool
  (or
    (string.eq name "tl_atomic_i64_load_ptr")
    (string.eq name "tl_atomic_i32_load_ptr")))

(define (compiler-backend-atomic-op-store? [name : (& name str)]) : bool
  (or
    (string.eq name "tl_atomic_i64_store_ptr")
    (string.eq name "tl_atomic_i32_store_ptr")))

(define (compiler-backend-atomic-op-add? [name : (& name str)]) : bool
  (or
    (string.eq name "tl_atomic_i64_add_ptr")
    (string.eq name "tl_atomic_i32_add_ptr")))

(define (compiler-backend-atomic-op-fetch-add? [name : String]) : bool
  (or
    (string.eq name "tl_atomic_i64_fetch_add_ptr")
    (string.eq name "tl_atomic_i32_fetch_add_ptr")))

(define (compiler-backend-volatile-i32-call? [name : (& name str)]) : bool
  (or
    (string.eq name "tl_volatile_i32_load_ptr")
    (string.eq name "tl_volatile_i32_store_ptr")))

(define (compiler-backend-volatile-op-load? [name : String]) : bool
  (or
    (string.eq name "tl_volatile_i64_load_ptr")
    (string.eq name "tl_volatile_i32_load_ptr")))

;; Largest fill (in 8-byte slots) emitted as straight-line vector stores
;; instead of `rep stosq`: 32 slots is 256 bytes of stores.
(define compiler-backend-fixed-zero-fill-store-max-slots : i64
  32)

(define (compiler-backend-spmd-call-arg-at
  [args : (& args compiler_ir_types.CompilerIrSpmdCallArgSeq)]
  [index : i64]) : compiler_ir_types.CompilerIrSpmdCallArg
  (if (and (>= index 0) (< index args.len))
    (owned_view.compiler-owned-element-view (& args.slots) index)
    (Arg (Uniform) Unit (Unit))))

(define (compiler-backend-spmd-class-uniform?
  [class : compiler_ir_types.CompilerIrSpmdValueClass]) : bool
  (match class
    [(Uniform) true]
    [_ false]))

(define (compiler-backend-spmd-call-values-into!
  [args : (& compiler_ir_types.CompilerIrSpmdCallArgSeq)]
  [uniform-only : bool]
  [builder : (&mut builder compiler_ir_types.CompilerIrValueBuilder)]) : unit
  (for [index
    (iterator.range
      0
      (compiler_ir_types.compiler-ir-spmd-call-arg-seq-count args))]
    (match (compiler-backend-spmd-call-arg-at args index)
      [(Arg class value _)
        (if (or (not uniform-only) (compiler-backend-spmd-class-uniform? class))
          (compiler_ir_types.compiler-ir-value-builder-push! builder value)
          unit)
        unit])))

(define (compiler-backend-spmd-call-values
  [args : (& compiler_ir_types.CompilerIrSpmdCallArgSeq)]
  [uniform-only : bool]) : compiler_ir_types.CompilerIrValueSeq
  (let
    [builder : compiler_ir_types.CompilerIrValueBuilder
      (compiler_ir_types.compiler-ir-value-builder-with-capacity args.len)]
    (compiler-backend-spmd-call-values-into! args uniform-only (&mut builder))
    (compiler_ir_types.compiler-ir-value-builder-to-seq builder)))

(define (compiler-backend-spmd-scalar-args
  [active-mask : (& compiler_ir_types.CompilerIrValue)]
  [args : (& compiler_ir_types.CompilerIrSpmdCallArgSeq)]) : compiler_ir_types.CompilerIrCallArgs
  (let
    [values : compiler_ir_types.CompilerIrValueSeq
      (compiler_ir_types.compiler-ir-value-seq-prepend
        active-mask
        (& (compiler-backend-spmd-call-values args false)))]
    (compiler_ir_types.compiler-ir-call-args-from-seq (& values))))

;; What an SPMD call passes as an Internal call does, and its types: on the
;; scalar backend everything, on a vector one the uniform arguments.
(define (compiler-backend-spmd-internal-args
  [payload : (& compiler_ir_types.CompilerIrInstrSpmdCallPayload)]) : compiler_ir_types.CompilerIrCallArgs
  (match payload.backend
    [(Scalar)
      (compiler-backend-spmd-scalar-args
        (& payload.active-mask)
        (& payload.args))]
    [_
      (compiler_ir_types.compiler-ir-call-args-from-seq
        (& (compiler-backend-spmd-call-values (& payload.args) true)))]))

(define (compiler-backend-spmd-internal-arg-types
  [payload : (& compiler_ir_types.CompilerIrInstrSpmdCallPayload)]) : compiler_ast_types.AstTypeList
  (match payload.backend
    [(Scalar) (compiler-backend-spmd-scalar-call-types (& payload.args))]
    [_ (compiler-backend-spmd-call-types-from (& payload.args) 0 true)]))

(define (compiler-backend-spmd-call-types-from
  [args : (& compiler_ir_types.CompilerIrSpmdCallArgSeq)]
  [index : i64]
  [uniform-only : bool]) : compiler_ast_types.AstTypeList
  (if (>= index (compiler_ir_types.compiler-ir-spmd-call-arg-seq-count args))
    (compiler_ast_types.ast-type-list-new)
    (match (compiler-backend-spmd-call-arg-at args index)
      [(Arg class _ ty)
        (let
          [rest : compiler_ast_types.AstTypeList
            (compiler-backend-spmd-call-types-from
              args
              (+ index 1)
              uniform-only)]
          (if (or
            (not uniform-only)
            (compiler-backend-spmd-class-uniform? class))
            (compiler_ast_types.ast-type-cons (& ty) (& rest))
            rest))])))

(define (compiler-backend-total-switch-trap-instrs?
  [instrs : (& instrs compiler_ir_types.CompilerIrInstrSeq)]
  [label : i64]) : bool
  (and
    (= (compiler_ir_types.compiler-ir-instr-seq-count instrs) 2)
    (match (compiler_ir_types.compiler-ir-instr-seq-borrow instrs 0)
      [(Call _ name _ _) (cbi.compiler-builtin-backend-tl-oob-abort-id? name)]
      [_ false])
    (match (compiler_ir_types.compiler-ir-instr-seq-borrow instrs 1)
      [(Jump target) (= target label)]
      [_ false])))

(define (compiler-backend-switch-cases-contain-label?
  [cases : (& cases compiler_ir_types.CompilerIrSwitchCaseSeq)]
  [label : i64]) : bool
  (let
    [count : i64 (be_facts.compiler-backend-switch-case-count cases)]
    (for [i (iterator.range 0 count)]
      (match (compiler_ir_types.compiler-ir-switch-case-seq-borrow cases i)
        [(Case _ target) (when (= target label) (return true))]))
    false))

;; A late TotalEnumSwitch trap block (`call tl_oob_abort; jmp self`) is never
;; referenced in emitted code once every switch targeting it omits the default
;; range check (`compiler-backend-total-switch?`). Skipping it avoids emitting
;; dead unreachable stubs and spurious `tl_oob_abort` references in standalone
;; library objects.
(define (compiler-backend-dead-total-switch-trap-block?
  [blocks : (& blocks compiler_ir_types.CompilerIrBlockSeq)]
  [block-index : i64]
  [label : i64]
  [instrs : (& instrs compiler_ir_types.CompilerIrInstrSeq)]) : bool
  (when
    (or
      (= block-index 0)
      (not (compiler-backend-total-switch-trap-instrs? instrs label)))
    (return false))
  (let
    [count : i64 (compiler_ir_types.compiler-ir-block-seq-count blocks)]
    [saw-total-switch : bool false]
    (for [p (iterator.range 0 count)]
      (when
        (!= p block-index)
        (match (compiler_ir_types.compiler-ir-block-seq-borrow blocks p)
          [(Block _ pinstrs)
            (let
              [plen : i64
                (compiler_ir_types.compiler-ir-instr-seq-count pinstrs)]
              (if (= plen 0)
                (when (= (+ p 1) block-index) (return false))
                (match (compiler_ir_types.compiler-ir-instr-seq-borrow
                  pinstrs
                  (- plen 1))
                  [(Jump target) (when (= target label) (return false))]
                  [(or (Branch _ t f) (TotalEnumBranch _ t f))
                    (when (or (= t label) (= f label)) (return false))]
                  [(Switch _ _ cases default-label _)
                    (when
                      (or
                        (= default-label label)
                        (compiler-backend-switch-cases-contain-label?
                          cases
                          label))
                      (return false))]
                  [(TotalEnumSwitch _ base cases default-label trap-label)
                    (when
                      (compiler-backend-switch-cases-contain-label? cases label)
                      (return false))
                    (when
                      (= default-label label)
                      (if (and
                        (= base 0)
                        (>
                          (be_facts.compiler-backend-switch-case-count cases)
                          0)
                        (be_facts.compiler-backend-switch-cases-contiguous-from?
                          cases
                          0)
                        (= trap-label label))
                        (set! saw-total-switch true)
                        (return false)))]
                  [(or (Return _) (TailCall _ _ _) (TailCallIndirect _ _ _))
                    unit]
                  [_ (when (= (+ p 1) block-index) (return false))])))])))
    saw-total-switch))

(define (az-size-eq?
  [a : (& compiler_ir_types.CompilerIrValue)]
  [b : (& compiler_ir_types.CompilerIrValue)]) : bool
  (match a
    [(Var x)
      (match b
        [(Var y) (= x y)]
        [_ false])]
    [(I64 x)
      (match b
        [(I64 y) (and (>= x 0) (= x y))]
        [_ false])]
    [_ false]))

(define (az-word-ty? [ty : (& compiler_ast_types.AstType)]) : bool
  (match ty
    [(or (U64) (I64) (Ptr _) (MutPtr _) (Ref _ _) (MutRef _ _)) true]
    [_ false]))

(define (az-word-ir-ty? [ty : compiler_ir_types.CompilerIrType]) : bool
  (let
    [tag : u64 (compiler_ir_types.ir-type-tag ty)]
    (and (<= tag 34) (!= (bit-and (shr (cast 25870467089 : u64) tag) 1) 0))))

(define (az-var? [v : i64] [al : (& (Array i64 4))] [n : i64]) : bool
  (when (< v 0) (return false))
  (for [i (iterator.range 0 n)]
    (when (= (array-ref al i) v) (return true)))
  false)

(define (az-val?
  [v : (& compiler_ir_types.CompilerIrValue)]
  [al : (& (Array i64 4))]
  [n : i64]) : bool
  (match v
    [(Var id) (az-var? id al n)]
    [_ false]))

;; True when `alloc` allocates a buffer and the very next instruction, `zero`,
;; zero-fills exactly that buffer for the same byte count.
(define (compiler-backend-alloc-zero-pair?
  [alloc : (& alloc compiler_ir_types.CompilerIrInstr)]
  [zero : (& zero compiler_ir_types.CompilerIrInstr)]) : bool
  (match alloc
    [(Call dst name (One size) _)
      (and
        (= name cbi.compiler-builtin-id-tl-alloc)
        (match zero
          [(Call _ zname (Two pair) ty)
            (and
              (= ty.bits 31)
              (= zname cbi.compiler-builtin-id-tl-array-zero)
              (match (& pair.first)
                [(Var buf) (= buf dst)]
                [_ false])
              (az-size-eq? size (& pair.second)))]
          [_ false]))]
    [_ false]))

;; True when `%b = tl_alloc(N)` + `tl_array_zero(%b, N)` is followed in the same
;; block by a full `tl_memcpy` / `tl_memcpy_fresh` overwriting `%b` (or a pure
;; 64-bit alias) from a disjoint source with exact `N` and no intervening
;; read/write/call/escape/alias of `%b` or mutation of `N`.
(define (az-elidable?
  [pi : be_state.CompilerBackendProgramIndex]
  [instrs : (& compiler_ir_types.CompilerIrInstrSeq)]
  [dst : i64]
  [size : (& compiler_ir_types.CompilerIrValue)]
  [start : i64]
  [n : i64]) : bool
  (let
    [sv : i64
      (match size
        [(Var v) v]
        [_ -1])]
    [al : (Array i64 4) (make-array i64 4)]
    [ac : i64 1]
    (when (or (< dst 0) (= dst sv)) (return false))
    (set! (array-ref al 0) dst)
    (for [k (iterator.range start n)]
      (let
        [ins (compiler_ir_types.compiler-ir-instr-seq-borrow instrs k)]
        [def : i64 (compiler_ir_types.compiler-ir-instr-dst-or ins -1)]
        (match ins
          [(Call _ cid args _)
            (let
              [lid
                (be_operand.compiler-backend-index-extern-link-symbol-id pi cid)]
              (return
                (and
                  (or
                    (= lid cbi.compiler-builtin-id-tl-memcpy)
                    (= lid cbi.compiler-builtin-id-tl-memcpy-fresh))
                  (match args
                    [(Array vs)
                      (and
                        (= (array-length vs) 3)
                        (az-val? (& (array-ref vs 0)) (& al) ac)
                        (not (az-val? (& (array-ref vs 1)) (& al) ac))
                        (az-size-eq? size (& (array-ref vs 2))))]
                    [_ false]))))]
          [_
            (when
              (and (>= def 0) (or (= def sv) (az-var? def (& al) ac)))
              (return false))
            (match ins
              [(Mov d v ty)
                (when
                  (az-val? v (& al) ac)
                  (when (or (>= ac 4) (not (az-word-ty? ty))) (return false))
                  (set! (array-ref al ac) d)
                  (+= ac 1))]
              [(or (Cast d v ft ty) (Bitcast d v ft ty))
                (when
                  (az-val? v (& al) ac)
                  (when
                    (or
                      (>= ac 4)
                      (not (az-word-ir-ty? ty))
                      (not (az-word-ir-ty? ft)))
                    (return false))
                  (set! (array-ref al ac) d)
                  (+= ac 1))]
              [(or (Gep _ _ _ _) (Load _ _ _) (UnOp _ _ _ _) (Word _ _ _ _)
                   (BinOp _ _ _ _ _))
                (let
                  [u (compiler_ir_types.compiler-ir-instr-short-var-uses ins)]
                  (when
                    (or
                      (< u.second -2)
                      (az-var? u.first (& al) ac)
                      (az-var? u.second (& al) ac)
                      (match ins
                        [(BinOp _ (or (Div) (Mod) (SafeDiv) (SafeMod)) _ _ _)
                          true]
                        [_ false]))
                    (return false)))]
              [_ (return false)])])))
    false))

;; Replace each adjacent allocate/zero-fill pair with either a bare `tl_alloc`
;; (when a same-block full `tl_memcpy` provably overwrites the fresh buffer
;; before any read, escape, or call) or one call to `tl_alloc_zeroed`.
(define (compiler-backend-fuse-alloc-zero-blocks
  [program-index : be_state.CompilerBackendProgramIndex]
  [blocks : compiler_ir_types.CompilerIrBlockList]) : compiler_ir_types.CompilerIrBlockList
  (match blocks
    [(Array seq)
      (let
        [block-count : i64 (compiler_ir_types.compiler-ir-block-seq-count seq)]
        [fused-counts : (__tl_dyn-array i64) (__tl_make-array i64 block-count)]
        [any-fused : bool false]
        (for [b (iterator.range 0 block-count)]
          (match (compiler_ir_types.compiler-ir-block-seq-borrow seq b)
            [(Block _ instrs)
              (let
                [n : i64 instrs.len]
                [fused : i64 0]
                (for [j (iterator.range 1 n)]
                  (when
                    (compiler-backend-alloc-zero-pair?
                      (compiler_ir_types.compiler-ir-instr-seq-borrow
                        instrs
                        (- j 1))
                      (compiler_ir_types.compiler-ir-instr-seq-borrow instrs j))
                    (+= fused 1)))
                (set! (array-ref fused-counts b) fused)
                (when (> fused 0) (set! any-fused true)))]))
        (if (not any-fused)
          (Array seq)
          (begin
            (for [b (iterator.range 0 block-count)]
              (let
                [fused : i64 (array-ref fused-counts b)]
                (when
                  (> fused 0)
                  (match (compiler_ir_types.compiler-ir-block-seq-take!
                    (&mut seq)
                    b)
                    [(Block label instrs)
                      (let
                        [n : i64 instrs.len]
                        [out : (__tl_dyn-array
                          compiler_ir_types.CompilerIrInstr)
                          (__tl_make-array
                            compiler_ir_types.CompilerIrInstr
                            (- n fused))]
                        [at : i64 0]
                        [j : i64 0]
                        (while (< j n)
                          (let
                            [fuse-pair? : bool
                              (and
                                (< (+ j 1) n)
                                (compiler-backend-alloc-zero-pair?
                                  (compiler_ir_types.compiler-ir-instr-seq-borrow
                                    instrs
                                    j)
                                  (compiler_ir_types.compiler-ir-instr-seq-borrow
                                    instrs
                                    (+ j 1))))]
                            (if fuse-pair?
                              (begin
                                (match (compiler_ir_types.compiler-ir-instr-seq-borrow
                                  instrs
                                  j)
                                  [(Call dst _ (One size) _)
                                    (set!
                                      (array-ref out at)
                                      (Call
                                        dst
                                        (if (az-elidable?
                                          program-index
                                          (& instrs)
                                          dst
                                          size
                                          (+ j 2)
                                          n)
                                          cbi.compiler-builtin-id-tl-alloc
                                          cbi.compiler-builtin-id-tl-alloc-zeroed)
                                        (One size)
                                        (compiler_ir_types.CompilerIrType 9)))]
                                  [_ unit])
                                (set! j (+ j 2)))
                              (begin
                                (set!
                                  (array-ref out at)
                                  (compiler_ir_types.compiler-ir-instr-seq-take!
                                    (&mut instrs)
                                    j))
                                (set! j (+ j 1)))))
                          (set! at (+ at 1)))
                        (set!
                          (array-ref seq.slots b)
                          (Block
                            label
                            (compiler_ir_types.CompilerIrInstrSeq out at))))]))))
            (Array seq))))]))

;; Use the caller's aggregate bank walk. A parameter that advances the GP
;; bank by two and takes no stack space has exactly the same transport as
;; two scalar GP arguments, even following a mixed or rolled-back group.
;; `words` marks each such parameter 1; it is empty when there is none.
(define (compiler-backend-entry-word-params
  [type-segment-bases : i64]
  [target : be_state.CompilerBackendTarget]
  [program-index : be_state.CompilerBackendProgramIndex]
  [func : (& compiler_ir_types.CompilerIrFunction)]) : (__tl_dyn-array i64)
  (match func
    [(Function _ params _ vars (Array _) _ _)
      (let
        [banks : (Array i64 4) (make-array i64 4)]
        [words : (__tl_dyn-array i64) (__tl_make-array i64 0)]
        (for [i (iterator.range 0 params.len)]
          (match (compiler_ir_types.compiler-ir-param-seq-borrow params i)
            [(Param _ ty var)
              (let
                [gp (array-ref banks 0)]
                [stack (array-ref banks 3)]
                [_slot
                  (compiler-backend-abi-bank-step!
                    type-segment-bases
                    target
                    (Internal)
                    program-index
                    ty
                    (&mut banks))]
                (when
                  (and
                    (= (array-ref banks 0) (+ gp 2))
                    (= stack (array-ref banks 3)))
                  (when
                    (= (array-length words) 0)
                    (set! words (__tl_make-array i64 vars)))
                  (set! (array-ref words var) 1)))]))
        words)]
    [_ (__tl_make-array i64 0)]))

;; --- hidden-result reuse ----------------------------------------------------
;; A hidden-result call returns the slot pointer it was passed: an internal
;; leading return-storage callee returns its hidden argument as `u64` on every
;; path (a C callee returns it in the same register by its ABI). After the
;; call, its result and the slot pointer name one address. Lowering reads the
;; result through the slot pointer, which slot forwarding and scalarization key
;; on; left that way at emission, the slot pointer stays live across the call
;; and takes a callee-saved register, while the result already sits in the
;; return register. So, before the register plan, later reads of a slot
;; pointer that exactly one call fills read that call's result instead, and
;; the slot pointer ends at the call. A call fills its marked Sret argument, or
;; the hidden argument of a direct callee the program index declares internal
;; leading. The slot pointer must have one definition, earlier in the call's
;; own block, and the result no other: that block then dominates every other
;; use, and every path to such a use runs the call after the definition. A
;; parameter is defined on entry, so one reassignment is a second definition.
;; Only reads after the call in walk order are renamed; phi inputs keep the
;; slot pointer.
;;
;; A site is `block * compiler-backend-sret-reuse-block-stride + index`; the
;; per-var tables hold `site + 1` for one definition (or fill), 0 for none and
;; -1 for more than one.
(define compiler-backend-sret-reuse-block-stride : i64
  4294967296)

(define (compiler-backend-sret-reuse-value-var
  [value : (& value compiler_ir_types.CompilerIrValue)]) : i64
  (match value
    [(Var id) id]
    [_ -1]))

;; The var at `index` of `args`, or -1.
(define (compiler-backend-sret-reuse-arg-var
  [args : (& args compiler_ir_types.CompilerIrCallArgs)]
  [index : i64]) : i64
  (match args
    [(One value)
      (if (= index 0)
        (compiler-backend-sret-reuse-value-var value)
        -1)]
    [(Two pair)
      (cond
        [(= index 0) (compiler-backend-sret-reuse-value-var (& pair.first))]
        [(= index 1) (compiler-backend-sret-reuse-value-var (& pair.second))]
        [else -1])]
    [(or (Array _) (Sret _))
      (match (compiler_ir_types.compiler-ir-call-args-slice args)
        [(Some values)
          (if (and (>= index 0) (< index (array-length values)))
            (compiler-backend-sret-reuse-value-var (& (array-ref values index)))
            -1)]
        [(None) -1])]
    [_ -1]))

;; The slot var a hidden-result call fills, or -1.
(define (compiler-backend-sret-reuse-call-slot
  [program-index : be_state.CompilerBackendProgramIndex]
  [instr : (& instr compiler_ir_types.CompilerIrInstr)]) : i64
  (match instr
    [(Call dst callee args _)
      (cond
        [(< dst 0) -1]
        [else
          (match args
            [(Sret sret) (compiler-backend-sret-reuse-arg-var args sret.index)]
            [_
              (compiler-backend-sret-reuse-arg-var
                args
                (be_operand.compiler-backend-index-function-leading-sret
                  program-index
                  callee))])])]
    [(CallIndirect payload)
      (if (< payload.dst 0)
        -1
        (match (& payload.args)
          [(Sret sret)
            (compiler-backend-sret-reuse-arg-var (& payload.args) sret.index)]
          [_ -1]))]
    [_ -1]))

(define (compiler-backend-sret-reuse-note!
  [table : (&mut table (__tl_dyn-array i64))]
  [var : i64]
  [site : i64]) : unit
  (when
    (and (>= var 0) (< var (array-length table)))
    (set!
      (array-ref table var)
      (if (= (array-ref table var) 0)
        (+ site 1)
        -1))))

;; `old`'s first `len` entries in an array with room for one more.
(define (compiler-backend-sret-reuse-grown
  [old : (__tl_dyn-array i64)]
  [len : i64]) : (__tl_dyn-array i64)
  (if (< len (array-length old))
    old
    (let
      [grown : (__tl_dyn-array i64) (__tl_make-array i64 (+ (* len 2) 8))]
      (for [k (iterator.range 0 len)]
        (set! (array-ref grown k) (array-ref old k)))
      grown)))

;; One function's admitted hidden-result calls in walk order (the slot each
;; fills, its result and its site), and by var the `site + 1` of an admitted
;; slot's call, else 0.
(defstruct CompilerBackendSretReuseCalls
  (slot (__tl_dyn-array i64))
  (dst (__tl_dyn-array i64))
  (site (__tl_dyn-array i64))
  (count i64)
  (fills (__tl_dyn-array i64)))

;; Whether `var` is one of `params`.
(define (compiler-backend-sret-reuse-param?
  [params : (& params compiler_ir_types.CompilerIrParamSeq)]
  [var : i64]) : bool
  (let
    [found : bool false]
    (for [k (iterator.range 0 params.len)]
      (match (compiler_ir_types.compiler-ir-param-seq-borrow params k)
        [(Param _ _ id) (when (= id var) (set! found true))]))
    found))

;; At -Os, keep a local slot address when another call precedes its
;; first use. A spilled AddrOf can be formed again at the use, whereas
;; keeping the returned pointer across that call can cost a spill and
;; reload. Count the next call's arguments before its clobbers. Stopping
;; there also keeps the scans from successive fills disjoint.
(define (compiler-backend-sret-delayed-local?
  [seq : (& seq compiler_ir_types.CompilerIrBlockSeq)]
  [def : i64]
  [at : i64]
  [slot : i64]) : bool
  (let
    [stride : i64 compiler-backend-sret-reuse-block-stride]
    (match (compiler_ir_types.compiler-ir-block-seq-borrow seq (/ at stride))
      [(Block _ instrs)
        (match (compiler_ir_types.compiler-ir-instr-seq-borrow
          instrs
          (% def stride))
          [(or (AddrOf _ _ _) (Lend _ _ _))
            (for [j (iterator.range (+ (% at stride) 1) instrs.len)]
              (let
                [instr
                  (compiler_ir_types.compiler-ir-instr-seq-borrow instrs j)]
                [count : i64
                  (compiler_liveness.compiler-live-instr-use-ids-nophi! instr)]
                [ids : (__tl_dyn-array i64)
                  (compiler_liveness.compiler-live-instr-ids)]
                (when
                  (or
                    (< count 0)
                    (any? [k (iterator.range 0 count)]
                      (= (array-ref ids k) slot)))
                  (return false))
                (when
                  (compiler_regalloc.compiler-reg-call-instr? instr)
                  (return true))))]
          [_ unit])])
    false))

;; One walk records definitions and fills; then the calls that admit their
;; slot. A parameter's entry value reaches every block, so no instruction is
;; its one definition and it is never admitted.
(define (compiler-backend-sret-reuse-admit
  [program-index : be_state.CompilerBackendProgramIndex]
  [params : (& params compiler_ir_types.CompilerIrParamSeq)]
  [vars : i64]
  [seq : (& seq compiler_ir_types.CompilerIrBlockSeq)]) : CompilerBackendSretReuseCalls
  (let
    [defs : (__tl_dyn-array i64) (__tl_make-array i64 vars)]
    [fills : (__tl_dyn-array i64) (__tl_make-array i64 vars)]
    [slot : (__tl_dyn-array i64) (__tl_make-array i64 0)]
    [dst : (__tl_dyn-array i64) (__tl_make-array i64 0)]
    [site : (__tl_dyn-array i64) (__tl_make-array i64 0)]
    [seen : i64 0]
    [admitted : i64 0]
    [size? : bool
      (be_state.compiler-backend-state-optimize-for-size?
        program-index.backend-state)]
    (for [b
      (iterator.range 0 (compiler_ir_types.compiler-ir-block-seq-count seq))]
      (match (compiler_ir_types.compiler-ir-block-seq-borrow seq b)
        [(Block _ instrs)
          (let
            [base : i64 (* b compiler-backend-sret-reuse-block-stride)]
            (for [j (iterator.range 0 instrs.len)]
              (let
                [instr : (& instrs compiler_ir_types.CompilerIrInstr)
                  (compiler_ir_types.compiler-ir-instr-seq-borrow instrs j)]
                [at : i64 (+ base j)]
                [def : i64 (compiler_ir_types.compiler-ir-instr-dst instr)]
                (when
                  (and (>= def 0) (< def vars))
                  (set!
                    (array-ref defs def)
                    (if (= (array-ref defs def) 0)
                      (+ at 1)
                      -1)))
                (match instr
                  [(or (Call _ _ _ _) (CallIndirect _))
                    (let
                      [filled : i64
                        (compiler-backend-sret-reuse-call-slot
                          program-index
                          instr)]
                      (when
                        (and (>= filled 0) (< filled vars))
                        (compiler-backend-sret-reuse-note!
                          (&mut fills)
                          filled
                          at)
                        (set!
                          slot
                          (compiler-backend-sret-reuse-grown slot seen))
                        (set! dst (compiler-backend-sret-reuse-grown dst seen))
                        (set!
                          site
                          (compiler-backend-sret-reuse-grown site seen))
                        (set! (array-ref slot seen) filled)
                        (set! (array-ref dst seen) def)
                        (set! (array-ref site seen) at)
                        (+= seen 1)))]
                  [_ unit]))))]))
    (for [k (iterator.range 0 seen)]
      (let
        [s : i64 (array-ref slot k)]
        [r : i64 (array-ref dst k)]
        [at : i64 (array-ref site k)]
        [def : i64 (- (array-ref defs s) 1)]
        (if (and
          (< r vars)
          (= (array-ref fills s) (+ at 1))
          (= (array-ref defs r) (+ at 1))
          (>= def 0)
          (=
            (/ def compiler-backend-sret-reuse-block-stride)
            (/ at compiler-backend-sret-reuse-block-stride))
          (< def at)
          (not (compiler-backend-sret-reuse-param? params s))
          (not (and size? (compiler-backend-sret-delayed-local? seq def at s))))
          (begin
            (set! (array-ref slot admitted) s)
            (set! (array-ref dst admitted) r)
            (set! (array-ref site admitted) at)
            (+= admitted 1))
          ;; Only admitted slots keep a fill: a refused slot that one call
          ;; fills has no other call filling it.
          (when (> (array-ref fills s) 0) (set! (array-ref fills s) 0)))))
    (CompilerBackendSretReuseCalls slot dst site admitted fills)))

;; Whether every admitted slot `instr` reads (outside phi inputs) was filled
;; earlier in walk order than `at`, and it reads one. A read before its call
;; keeps the whole instruction unrenamed.
(define (compiler-backend-sret-reuse-renames?
  [fills : (& fills (__tl_dyn-array i64))]
  [at : i64]
  [instr : (& instr compiler_ir_types.CompilerIrInstr)]) : bool
  (let
    [ids : (__tl_dyn-array i64) (compiler_liveness.compiler-live-instr-ids)]
    [count : i64 (compiler_liveness.compiler-live-instr-use-ids-nophi! instr)]
    [after : bool false]
    [before : bool false]
    (for [k (iterator.range 0 count)]
      (let
        [v : i64 (array-ref ids k)]
        (when
          (and (>= v 0) (< v (array-length fills)) (> (array-ref fills v) 0))
          (if (<= (array-ref fills v) at)
            (set! after true)
            (set! before true)))))
    (and after (not before))))

;; Entry: the blocks with every admitted slot pointer read after its call
;; renamed, or the input list when none is.
(define (compiler-backend-sret-reuse-blocks
  [program-index : be_state.CompilerBackendProgramIndex]
  [params : (& params compiler_ir_types.CompilerIrParamSeq)]
  [vars : i64]
  [blocks : compiler_ir_types.CompilerIrBlockList]) : compiler_ir_types.CompilerIrBlockList
  (match blocks
    [(Array seq)
      (if (<= vars 0)
        (Array seq)
        (let
          [calls : CompilerBackendSretReuseCalls
            (compiler-backend-sret-reuse-admit
              program-index
              params
              vars
              (& seq))]
          (if (= calls.count 0)
            (Array seq)
            (let
              [block-count : i64
                (compiler_ir_types.compiler-ir-block-seq-count (& seq))]
              [map : (__tl_dyn-array i64) (__tl_make-array i64 vars)]
              [_unmapped : unit
                (for [v (iterator.range 0 vars)]
                  (set! (array-ref map v) -1))]
              [_mapped : unit
                (for [k (iterator.range 0 calls.count)]
                  (set!
                    (array-ref map (array-ref calls.slot k))
                    (array-ref calls.dst k)))]
              [rename : compiler_optimize.OptOperandRewrite
                (compiler_optimize.OptOperandRewrite.Rename map)]
              [rw : compiler_ir_types.CompilerIrInstrRewrite
                (compiler_ir_types.compiler-ir-instr-rewrite-new)]
              [start : i64 (array-ref calls.site 0)]
              [start-block : i64
                (/ start compiler-backend-sret-reuse-block-stride)]
              (for [b (iterator.range start-block block-count)]
                (match (compiler_ir_types.compiler-ir-block-seq-take!
                  (&mut seq)
                  b)
                  [(Block label instrs)
                    (let
                      [base : i64
                        (* b compiler-backend-sret-reuse-block-stride)]
                      [n : i64 instrs.len]
                      [start-j : i64
                        (if (= b start-block)
                          (+ (- start base) 1)
                          0)]
                      [changed? : bool false]
                      (for [j (iterator.range start-j n)]
                        (when
                          (compiler-backend-sret-reuse-renames?
                            (& calls.fills)
                            (+ base j)
                            (compiler_ir_types.compiler-ir-instr-seq-borrow
                              instrs
                              j))
                          (set! changed? true)))
                      (if (not changed?)
                        (set! (array-ref seq.slots b) (Block label instrs))
                        (let
                          [out : (__tl_dyn-array
                            compiler_ir_types.CompilerIrInstr)
                            (__tl_make-array
                              compiler_ir_types.CompilerIrInstr
                              n)]
                          (for [j (iterator.range 0 n)]
                            (let
                              [instr
                                (compiler_ir_types.compiler-ir-instr-seq-take!
                                  (&mut instrs)
                                  j)]
                              (set!
                                (array-ref out j)
                                (if (and
                                  (>= j start-j)
                                  (compiler-backend-sret-reuse-renames?
                                    (& calls.fills)
                                    (+ base j)
                                    (& instr)))
                                  (compiler_optimize.opt-rewrite-operands
                                    (&mut rw)
                                    (& rename)
                                    instr)
                                  instr))))
                          (set!
                            (array-ref seq.slots b)
                            (Block
                              label
                              (compiler_ir_types.CompilerIrInstrSeq out n))))))]))
              (Array seq)))))]))