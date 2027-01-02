;; The assembly text of a program that typed MIR lowers, for tests of the backend.
;;
;; Each function takes the arguments of the entry of `compiler_backend` it is
;; named after. A function that MIR refuses is an error, never older text.
(import compiler_ast_types as ast)
(import compiler_backend as backend)
(import compiler_backend_state as be_state)
(import compiler_backend_test_support as test_support)
(import compiler_intern as ci)
(import compiler_ir_types as ir)
(import compiler_lower as lower)
(import compiler_profile_state as profile_state)
(import compiler_x64_mir_object as mir_obj)
(import compiler_x64_mir_print as mir_print)
(import stdlib.text_buf)

(define (finish-program
  [state : be_state.CompilerBackendState]
  [sink : mir_obj.MirDataSinkHandle]
  [emitted : be_state.ResultCompilerBackendBuffer]) : be_state.ResultCompilerBackendBuffer
  (match (backend.compiler-backend-finish-mir-object state sink emitted)
    [(Ok unit-out) (mir_print.mir-object-unit-print-asm-buf (& unit-out))]
    [(Err diag) (Err diag)]))

(define (emit-program-with-state
  [state : be_state.CompilerBackendState]
  [bases : i64]
  [program : ir.CompilerIrProgram]
  [target : be_state.CompilerBackendTarget]
  [mode : be_state.CompilerBackendMode]
  [spans : ir.CompilerSourceSpans]
  [emit-entry : bool]
  [crt-entry : bool]
  [profile : profile_state.CompilerProfileState]) : be_state.ResultCompilerBackendBuffer
  (test_support.need-runtime-module!)
  (let
    [sink (mir_obj.mir-data-sink-attach! state target)]
    (finish-program
      state
      sink
      (backend.compiler-backend-emit-program-target-with-mode-final-buffer-with-type-segment-bases-and-crt-and-profile-state-backend-state
        state
        bases
        program
        target
        mode
        spans
        emit-entry
        crt-entry
        profile))))

(define (emit-program-with-pools
  [state : be_state.CompilerBackendState]
  [pools : ast.AstNodePoolContext]
  [program : ir.CompilerIrProgram]
  [target : be_state.CompilerBackendTarget]
  [mode : be_state.CompilerBackendMode]
  [spans : ir.CompilerSourceSpans]
  [emit-entry : bool]
  [crt-entry : bool]
  [profile : profile_state.CompilerProfileState]) : be_state.ResultCompilerBackend
  (test_support.need-runtime-module!)
  (let
    [sink (mir_obj.mir-data-sink-attach! state target)]
    [buf
      (try
        (finish-program
          state
          sink
          (backend.compiler-backend-emit-program-target-with-mode-final-buffer-with-pools-and-crt-and-profile-state-backend-state
            state
            pools
            program
            target
            mode
            spans
            emit-entry
            crt-entry
            profile)))]
    (Ok (text_buf.render buf))))

(define (emit-program-target-with-mode
  [program : ir.CompilerIrProgram]
  [target : be_state.CompilerBackendTarget]
  [mode : be_state.CompilerBackendMode]
  [spans : ir.CompilerSourceSpans]
  [emit-entry : bool]) : be_state.ResultCompilerBackend
  (let
    [buf
      (try
        (emit-program-with-state
          (be_state.compiler-backend-state-new
            (ci.intern-compat-state-capture-active))
          (ast.ast-node-pool-reader-type-segment-bases)
          program
          target
          mode
          spans
          emit-entry
          false
          (profile_state.compiler-profile-state-new)))]
    (Ok (text_buf.render buf))))

(define (emit-program-for-target
  [program : ir.CompilerIrProgram]
  [target : be_state.CompilerBackendTarget]) : be_state.ResultCompilerBackend
  (emit-program-target-with-mode
    program
    target
    (Scalar)
    (ir.compiler-source-spans-empty)
    true))

(define (emit-program-linux [program : ir.CompilerIrProgram]) : be_state.ResultCompilerBackend
  (emit-program-for-target program (Linux)))

(define (emit-source [src : String]) : be_state.ResultCompilerBackend
  (emit-source-for-target src (Linux)))

(define (emit-source-for-target
  [src : String]
  [target : be_state.CompilerBackendTarget]) : be_state.ResultCompilerBackend
  (match (test_support.compiler-backend-lower-source-for-target src target)
    [(Ok program spans lower-state)
      (let
        [result : be_state.ResultCompilerBackend
          (emit-program-target-with-mode program target (Scalar) spans true)]
        (lower.compiler-lower-arena-state-release!
          (lower.compiler-lower-state-arenas lower-state))
        result)]
    [(Err diag) (Err diag)]))