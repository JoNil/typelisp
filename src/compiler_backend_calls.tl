;; compiler_backend_calls.tl - Call, argument-move, allocation and switch emission.
(import compiler_backend_scalar as be_scalar)
(import compiler_backend_operands as be_operand)
(import compiler_backend_program_facts as be_facts)
(import compiler_backend_state as be_state)
(import stdlib.iterator)
(import compiler_ir_types)
(import compiler_ast_types)
(import compiler_builtin_ids as cbi)
(import compiler_abi)
(import compiler_regalloc)
(import compiler_liveness)
(import compiler_optimize)
(import compiler_backend_runtime_common as runtime_common)
(import stdlib.string)
(import compiler_owned_view as owned_view)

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
;; range check. Skipping it avoids emitting dead unreachable stubs and spurious
;; `tl_oob_abort` references in standalone library objects.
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