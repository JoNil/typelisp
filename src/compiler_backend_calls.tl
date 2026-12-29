;; compiler_backend_calls.tl - Facts about a call: parameter types, ABI register
;; banks, SPMD arguments and the operations calls to builtins stand for.
(import compiler_backend_operands as be_operand)
(import compiler_backend_program_facts as be_facts)
(import compiler_backend_state as be_state)
(import stdlib.iterator)
(import compiler_ir_types)
(import compiler_ast_types)
(import compiler_builtin_ids as cbi)
(import compiler_abi)
(import compiler_backend_runtime_common as runtime_common)
(import stdlib.string)
(import compiler_owned_view as owned_view)

;; Whether the argument at the given bank indexes is passed on the stack.
;; Windows shares one positional slot bank (`position`); System V keeps
;; the integer and float banks independent, so an arg spills only once its own
;; bank is exhausted (rdi..r9 / xmm0..xmm7).
(define (compiler-backend-stack-call-arg-for-banks?
  [target : be_state.CompilerBackendTarget]
  [convention : compiler_abi.CompilerCallConvention]
  [is-float : bool]
  [int-idx : i64]
  [float-idx : i64]
  [position : i64]) : bool
  (compiler_abi.compiler-abi-stack-call-arg-for-banks?
    (be_state.compiler-backend-target-abi target)
    convention
    is-float
    int-idx
    float-idx
    position))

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
        (compiler-backend-stack-call-arg-for-banks?
          target
          convention
          w0-sse
          int-idx
          float-idx
          position))
      (not
        (compiler-backend-stack-call-arg-for-banks?
          target
          convention
          w1-sse
          int1
          float1
          (+ position 1))))))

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
            (compiler-backend-stack-call-arg-for-banks?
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
            (compiler-backend-stack-call-arg-for-banks?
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
            (compiler-backend-stack-call-arg-for-banks?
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