;; compiler_backend_test_support.tl - Backend helpers that only tests use:
;; lowering a source for one target, planning the runtime for a hand-built
;; program, and reading the sizes of the retained backend caches.
(import compiler_backend as backend)
(import compiler_backend_operands as be_operand)
(import compiler_backend_program_data as be_data)
(import compiler_backend_program_facts as be_facts)
(import compiler_backend_state as be_state)
(import compiler_builtin_ids as cbi)
(import compiler_ir_types)
(import compiler_lower)
(import stdlib.hashmap)
(import (hashmap.hashmap i64 i64) as backend_i64_i64_map)
(import stdlib.string)

(define (compiler-backend-lower-source-for-target
  [src : String]
  [target : be_state.CompilerBackendTarget]) : compiler_lower.ResultCompilerLower
  (when
    (compiler_lower.lower-resetting-entry-in-live-session?)
    (return
      (compiler_lower.lower-resetting-entry-live-session-error
        "compiler-backend-lower-source-for-target"
        "<source>")))
  (let
    [request : compiler_lower.CompilerLowerRequest
      (compiler_lower.compiler-lower-request
        (backend.compiler-backend-lower-mode-for-target target (Scalar)))]
    (set! request.executable true)
    (compiler_lower.lower-compiler-source-with-request
      "<source>"
      src
      (& request))))

;; Additive jobs share the enclosing node/name owners and use private import
;; and typecheck request state; they never reset the enclosing session.
(define (compiler-backend-lower-source-for-target-in-session
  [src : String]
  [target : be_state.CompilerBackendTarget]) : compiler_lower.ResultCompilerLower
  (let
    [request : compiler_lower.CompilerLowerRequest
      (compiler_lower.compiler-lower-request
        (backend.compiler-backend-lower-mode-for-target target (Scalar)))]
    (set! request.in-session true)
    (set! request.executable true)
    (compiler_lower.lower-compiler-source-with-request
      "<source>"
      src
      (& request))))

(define (compiler-backend-string-count
  [text : (& text str)]
  [needle : (& needle str)]) : i64
  (let
    [text-len : i64 (string.string-length text)]
    [needle-len : i64 (string.string-length needle)]
    (if (= needle-len 0)
      0
      (let
        [i : i64 0]
        [count : i64 0]
        (while (<= (+ i needle-len) text-len)
          (if (be_operand.compiler-backend-string-prefix-at? text needle i)
            (begin
              (+= count 1)
              (+= i needle-len))
            (+= i 1)))
        count))))

(define (compiler-backend-runtime-helper-program) : compiler_ir_types.CompilerIrProgram
  (Program
    (compiler_ir_types.compiler-ir-global-seq-empty)
    (compiler_ir_types.compiler-ir-function-seq-prepend
      (Function
        cbi.compiler-builtin-id-fix-main
        (compiler_ir_types.compiler-ir-param-seq-empty)
        (I64)
        4
        (compiler_ir_types.compiler-ir-blocks
          (compiler_ir_types.CompilerIrBlock.Block
            (compiler_ir_types.compiler-ir-label "entry")
            (compiler_ir_types.compiler-ir-instr-seq4
              (compiler_ir_types.ir-call
                0
                cbi.compiler-builtin-id-tl-alloc
                (One (I64 8))
                (I64))
              (compiler_ir_types.ir-call
                1
                cbi.compiler-builtin-id-tl-substring
                (compiler_ir_types.compiler-ir-call-args-from-seq
                  (&
                    (compiler_ir_types.compiler-ir-value-seq3
                      (I64 0)
                      (I64 0)
                      (I64 0))))
                (I64))
              (compiler_ir_types.ir-call
                2
                cbi.compiler-builtin-id-tl-string-concat
                (compiler_ir_types.compiler-ir-call-args-from-seq
                  (&
                    (compiler_ir_types.compiler-ir-value-seq4
                      (I64 0)
                      (I64 0)
                      (I64 0)
                      (I64 0))))
                (I64))
              (Return (Some (I64 42))))))
        Ordinary
        false)
      (compiler_ir_types.compiler-ir-function-seq-empty))
    (compiler_ir_types.compiler-ir-extern-seq4
      (compiler_ir_types.compiler-ir-extern-default-id
        cbi.compiler-builtin-id-tl-alloc
        "tl_alloc"
        (I64))
      (compiler_ir_types.compiler-ir-extern-default-id
        cbi.compiler-builtin-id-tl-substring
        "tl_substring"
        (I64))
      (compiler_ir_types.compiler-ir-extern-default-id
        cbi.compiler-builtin-id-tl-string-concat
        "tl_string_concat"
        (I64))
      (compiler_ir_types.compiler-ir-extern-default-id
        cbi.compiler-builtin-id-tl-int-to-string
        "tl_int_to_string"
        (String)))
    (compiler_ir_types.CompilerIrReturnStorageAuthority.None)))

;; Standalone collection entry point used by backend unit tests; shares the
;; fused pre-emission scanner.
(define (compiler-backend-collect-program-collections
  [globals : compiler_ir_types.CompilerIrGlobalSeq]
  [functions : (& compiler_ir_types.CompilerIrFunctionSeq)]) : be_state.CompilerBackendProgramCollections
  (let
    [collections : be_state.CompilerBackendProgramCollections
      (be_state.compiler-backend-program-collections-new)]
    [runtime-index : be_state.CompilerBackendRuntimeIndex
      (be_data.compiler-backend-runtime-index-empty)]
    [empty-copy-counts : (__tl_dyn-array i64) (__tl_make-array i64 0)]
    (be_data.compiler-backend-collect-global-collections!
      (&mut collections)
      (& globals))
    (be_facts.compiler-backend-preemit-scan-functions!
      (&mut collections)
      (&mut runtime-index)
      functions
      (&mut empty-copy-counts)
      (&mut (compiler_ir_types.compiler-ir-id-list-new)))
    collections))

(define (compiler-backend-runtime-plan-for-with-backend-state
  [backend-state : be_state.CompilerBackendState]
  [functions : compiler_ir_types.CompilerIrFunctionSeq]
  [externs : compiler_ir_types.CompilerIrExternSeq]) : be_state.ResultBackendRuntimePlan
  (let
    [collections : be_state.CompilerBackendProgramCollections
      (be_state.compiler-backend-program-collections-new)]
    [runtime-index : be_state.CompilerBackendRuntimeIndex
      (be_data.compiler-backend-runtime-index-externs
        backend-state
        (be_data.compiler-backend-runtime-index-empty)
        (& externs))]
    [empty-copy-counts : (__tl_dyn-array i64) (__tl_make-array i64 0)]
    (be_facts.compiler-backend-preemit-scan-functions!
      (&mut collections)
      (&mut runtime-index)
      (& functions)
      (&mut empty-copy-counts)
      (&mut (compiler_ir_types.compiler-ir-id-list-new)))
    (let
      [final-index : be_state.CompilerBackendRuntimeIndex
        (be_data.compiler-backend-runtime-index-arena-debug-call-links
          runtime-index
          (& externs))]
      (Ok
        (be_data.compiler-backend-runtime-plan-from-index
          backend-state
          (& functions)
          (& final-index))))))

(define (compiler-backend-runtime-plan-with-backend-state
  [backend-state : be_state.CompilerBackendState]
  [program : compiler_ir_types.CompilerIrProgram]) : be_state.ResultBackendRuntimePlan
  ;; Seed builtin/runtime ids before scratch-backed per-function emission. The
  ;; runtime-plan id predicates are then lookup-only in scratch arenas.
  (cbi.compiler-builtin-refresh!)
  (match program
    [(Program _ functions externs _authority)
      (compiler-backend-runtime-plan-for-with-backend-state
        backend-state
        functions
        externs)]))

;; By-value adapter for unit tests that inspect one instruction's facts.
(define (compiler-backend-collect-instr-collections
  [collections : be_state.CompilerBackendProgramCollections]
  [instr : compiler_ir_types.CompilerIrInstr]) : be_state.CompilerBackendProgramCollections
  (let
    [out : be_state.CompilerBackendProgramCollections collections]
    [calls : backend_i64_i64_map.Map (backend_i64_i64_map.with-capacity 1)]
    [has-returning-call : bool false]
    [has-switch : bool false]
    [copy-counts : (__tl_dyn-array i64) (__tl_make-array i64 0)]
    [pending-copy-buckets : (__tl_dyn-array i64) (__tl_make-array i64 0)]
    [pending-copy-len : i64 0]
    (be_facts.compiler-backend-preemit-scan-instr!
      (&mut out)
      (&mut calls)
      (& instr)
      (&mut has-returning-call)
      (&mut has-switch)
      false
      (&mut copy-counts)
      (&mut pending-copy-buckets)
      (&mut pending-copy-len))
    out))

(define (compiler-backend-state-size) : i64
  (comptime (size-of (type be_state.CompilerBackendState))))

;; Public observations for the retained operand-render storage.  The backing
;; StateData remains opaque; capacities are reported from the actual arrays so
;; a fresh state (and a state that was only reset) is observably allocation-free.
(define (compiler-backend-state-lazy-table-arena
  [state : be_state.CompilerBackendState]) : i64
  (unsafe
    (deref (be_state.compiler-backend-state-view state)).lazy-table-arena))

(define (compiler-backend-state-slot-cache-capacity
  [state : be_state.CompilerBackendState]) : i64
  (array-length
    (unsafe
      (deref (be_state.compiler-backend-state-view state)).slot-cache-values)))

(define (compiler-backend-state-frame-offset-cache-capacity
  [state : be_state.CompilerBackendState]) : i64
  (array-length
    (unsafe
      (deref (be_state.compiler-backend-state-view state)).frame-offset-cache-values)))

(define (compiler-backend-state-immediate-cache-capacity
  [state : be_state.CompilerBackendState]) : i64
  (array-length
    (unsafe
      (deref (be_state.compiler-backend-state-view state)).immediate-cache-values)))

(define (compiler-backend-state-operand-cache-retained-bytes
  [state : be_state.CompilerBackendState]) : i64
  ;; Each fixed-cache entry retains one eight-byte String handle and one i64
  ;; epoch lane: 16 bytes per slot, frame-offset, immediate, or rsp-offset entry.
  (*
    (+
      (compiler-backend-state-slot-cache-capacity state)
      (compiler-backend-state-frame-offset-cache-capacity state)
      (compiler-backend-state-immediate-cache-capacity state)
      (array-length
        (unsafe
          (deref (be_state.compiler-backend-state-view state)).rsp-offset-cache-values)))
    16))

(define (compiler-backend-state-user-symbol-cache-count
  [state : be_state.CompilerBackendState]) : i64
  (unsafe
    (deref (be_state.compiler-backend-state-view state)).user-symbol-cache-count))

(define (compiler-backend-state-user-symbol-cache-capacity
  [state : be_state.CompilerBackendState]) : i64
  (array-length
    (unsafe
      (deref (be_state.compiler-backend-state-view state)).user-symbol-cache-keys)))

(define (compiler-backend-state-user-symbol-cache-retained-bytes
  [state : be_state.CompilerBackendState]) : i64
  ;; Three i64 lanes plus one String handle per slot.  This observation is
  ;; intentionally explicit rather than exposing the backing arrays.
  (* (compiler-backend-state-user-symbol-cache-capacity state) 32))