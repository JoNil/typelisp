;; compiler_backend_test_support.tl - Backend helpers that only tests use:
;; lowering a source for one target, planning the runtime for a hand-built
;; program, and reading the sizes of the retained backend caches.
(import compiler_ast_types)
(import compiler_backend as backend)
(import compiler_backend_operands as be_operand)
(import compiler_backend_program_data as be_data)
(import compiler_backend_program_facts as be_facts)
(import compiler_backend_runtime_common as runtime_common)
(import compiler_backend_runtime_linux as runtime_linux)
(import compiler_backend_runtime_windows as runtime_windows)
(import compiler_backend_state as be_state)
(import compiler_builtin_ids as cbi)
(import compiler_driver_core)
(import compiler_ir_types)
(import compiler_lower)
(import compiler_profile_state as profile_state)
(import compiler_str_cat as str_cat)
(import compiler_x64_mir_entry as mir_entry)
(import compiler_x64_mir_object as mir_obj)
(import compiler_x64_mir_print as mir_print)
(import stdlib.hashmap)
(import (hashmap.hashmap i64 i64) as backend_i64_i64_map)
(import stdlib.iterator)
(import stdlib.string)
(import stdlib.text_buf)

;; A test that emits a Linux program without the driver needs the runtime module
;; first. Compiling it leaves the caller's compiler state as it was.
(define (need-runtime-module!) : unit
  (compiler_driver_core.compiler-driver-prepare-runtime-module!))

;; The MIR object of a whole program.
(define (emit-program-mir-object
  [backend-state : be_state.CompilerBackendState]
  [pools : compiler_ast_types.AstNodePoolContext]
  [program : compiler_ir_types.CompilerIrProgram]
  [target : be_state.CompilerBackendTarget]
  [mode : be_state.CompilerBackendMode]
  [spans : compiler_ir_types.CompilerSourceSpans]
  [emit-entry : bool]
  [crt-entry : bool]
  [profile-state : profile_state.CompilerProfileState]) : mir_obj.ResultMirObjectUnit
  (need-runtime-module!)
  (backend.compiler-backend-emit-program-mir-object-with-pools-and-crt-and-profile-state-backend-state
    backend-state
    pools
    program
    target
    mode
    spans
    emit-entry
    crt-entry
    profile-state))

;; The typed MIR functions of the Linux runtime, printed.
(define (compiler-backend-test-linux-mir-runtime
  [features : (& runtime_common.CompilerBackendRuntimeFeatures)]) : String
  (compiler-backend-test-linux-mir-runtime-for features false))

(define (compiler-backend-test-linux-mir-runtime-for
  [features : (& runtime_common.CompilerBackendRuntimeFeatures)]
  [shared-object? : bool]) : String
  (need-runtime-module!)
  (let
    [sink (mir_obj.mir-data-sink-new false false)]
    (mir_entry.commit-linux-runtime!
      sink
      features
      false
      false
      shared-object?
      false
      ".L_tl_null_arena")
    (mir_print.mir-object-unit-print-asm
      (& (mir_obj.mir-data-sink-finish sink (text_buf.empty))))))

;; The typed MIR functions of the Windows runtime, printed.
(define (compiler-backend-test-windows-mir-runtime
  [features : (& runtime_common.CompilerBackendRuntimeFeatures)]) : String
  (let
    [sink (mir_obj.mir-data-sink-new true false)]
    (runtime_windows.compiler-backend-runtime-windows-commit-functions!
      sink
      features)
    (mir_print.mir-object-unit-print-asm
      (& (mir_obj.mir-data-sink-finish sink (text_buf.empty))))))

;; The functions of an executable's runtime, printed: on Windows those that are
;; text, then the typed ones.
(define (compiler-backend-test-runtime-functions
  [windows? : bool]
  [features : (& runtime_common.CompilerBackendRuntimeFeatures)]) : String
  (if windows?
    (str_cat.str-cat
      (runtime_windows.compiler-backend-runtime-functions-for-executable
        features
        true)
      (compiler-backend-test-windows-mir-runtime features))
    (compiler-backend-test-linux-mir-runtime features)))

;; Whether the runtime module defines `symbol`.
(define (runtime-module-symbol? [symbol : (& str)]) : bool
  (for [prefix
    (array
      ".L_rt_"
      ".L_tl_alloc"
      "tl_alloc"
      "tl_arena_"
      "tl_region_mark"
      "tl_region_reset")]
    (when (string.is-string-prefix-at symbol prefix 0) (return true)))
  false)

;; The functions of `object-unit` but for those of the runtime module.
(define (functions-beside-runtime-module
  [object-unit : (& mir_obj.MirObjectUnit)]) : i64
  (let
    [count : i64 0]
    (for [f (iterator.range 0 object-unit.fn-units.len)]
      (unless
        (runtime-module-symbol?
          (& (array-ref object-unit.fn-units.slots f).symbol))
        (+= count 1)))
    count))

(define (compiler-backend-lower-source-for-target
  [src : String]
  [target : be_state.CompilerBackendTarget]) : compiler_lower.ResultCompilerLower
  (need-runtime-module!)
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
  (need-runtime-module!)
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
  (need-runtime-module!)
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

;; The runtime data and extern declarations of TARGET.
(define (compiler-backend-runtime-data-unit
  [target : be_state.CompilerBackendTarget]
  [features : (& runtime_common.CompilerBackendRuntimeFeatures)]
  [freestanding : bool]
  [member? : bool]) : mir_obj.MirObjectUnit
  (let
    [sink
      (mir_obj.mir-data-sink-new
        (be_state.compiler-backend-target-coff? target)
        false)]
    (match target
      [(Linux)
        (runtime_linux.compiler-backend-runtime-emit-data!
          sink
          features
          freestanding
          member?)]
      [(Windows)
        (runtime_windows.compiler-backend-runtime-emit-data!
          sink
          features
          freestanding
          member?)
        (runtime_windows.compiler-backend-runtime-emit-externs! sink features)])
    (mir_obj.mir-data-sink-finish sink (text_buf.empty))))

;; The typed string literals of a Linux program or library object, printed.
(define (compiler-backend-string-rodata-text
  [strings : be_state.BackendStringSeq]
  [sectioned : bool]) : String
  (let
    [sink (mir_obj.mir-data-sink-new false false)]
    (be_data.compiler-backend-emit-string-rodata! sink strings sectioned)
    (let
      [unit-out (mir_obj.mir-data-sink-finish sink (text_buf.empty))]
      (mir_print.mir-object-unit-print-asm (& unit-out)))))

;; The typed bytes literals ITEMS of a Linux object, printed.
(define (compiler-backend-bytes-data-text
  [items : (& be_state.BackendStringSeq)]
  [descs : (& be_state.BackendStringSet)]) : String
  (let
    [sink (mir_obj.mir-data-sink-new false false)]
    (be_data.compiler-backend-emit-bytes-data! sink items descs)
    (let
      [unit-out (mir_obj.mir-data-sink-finish sink (text_buf.empty))]
      (mir_print.mir-object-unit-print-asm (& unit-out)))))

;; The bytes literal BYTES of a Linux object with its descriptor, printed.
(define (compiler-backend-bytes-literal-text [bytes : (& str)]) : String
  (let
    [descs (be_state.compiler-backend-string-set-new 1)]
    [items : be_state.BackendStringSeq
      (be_state.BackendStringSeq (__tl_make-array (string.copy bytes)) 1)]
    (be_state.compiler-backend-string-set-add! (&mut descs) (string.copy bytes))
    (compiler-backend-bytes-data-text (& items) (& descs))))

;; The typed initializer INIT of a Linux global of type TY, printed.
(define (compiler-backend-global-init-text
  [bases : i64]
  [ty : (& compiler_ast_types.AstType)]
  [init : (& compiler_ir_types.CompilerIrGlobalInit)]
  [index : be_state.CompilerBackendProgramIndex]) : be_state.ResultCompilerBackend
  (let
    [sink (mir_obj.mir-data-sink-new false false)]
    [start : i64 (mir_obj.mir-data-sink-begin-unit sink)]
    [section : mir_obj.MirSectionSpec (mir_obj.MirSectionSpec.Data)]
    [emitted
      (be_data.compiler-backend-emit-global-init! sink bases ty init index)]
    (mir_obj.mir-data-sink-end-unit! sink (& section) 0 start)
    (let
      [unit-out (mir_obj.mir-data-sink-finish sink (text_buf.empty))]
      (match emitted
        [(Ok _) (Ok (mir_print.mir-object-unit-print-asm (& unit-out)))]
        [(Err message) (Err message)]))))

(define (compiler-backend-runtime-data-text
  [target : be_state.CompilerBackendTarget]
  [features : (& runtime_common.CompilerBackendRuntimeFeatures)]
  [freestanding : bool]
  [member? : bool]) : String
  (need-runtime-module!)
  (let
    [unit-out
      (compiler-backend-runtime-data-unit target features freestanding member?)]
    (mir_print.mir-object-unit-print-asm (& unit-out))))