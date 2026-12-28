;; compiler_backend_runtime_fixture.tl - emit runtime-helper backend fixture assembly.
(import compiler_backend_state as be_state)
(import compiler_backend_test_support as test_support)
(import compiler_builtin_ids as cbi)
(import compiler_diagnostic as diagnostic)
(import stdlib.byte_buf)
(import stdlib.io)
(import stdlib.string)
(import tests.backend_mir_text as mir_text)

(define (compiler-backend-runtime-fixture-emit [target-name : String]) : be_state.ResultCompilerBackend
  (cond
    [(string.eq target-name "linux-x86_64")
      (mir_text.emit-program-linux
        (test_support.compiler-backend-runtime-helper-program))]
    [(string.eq target-name "windows-x86_64")
      (mir_text.emit-program-for-target
        (test_support.compiler-backend-runtime-helper-program)
        (Windows))]
    [else
      (Err
        (box
          (diagnostic.compiler-diagnostic-at-start
            ""
            "compiler-backend-runtime-fixture: unknown target")))]))

(define (main) : i64
  (cbi.compiler-builtin-initialize-for-parse!)
  (if (< (io.arg-count) 2)
    (begin
      (io.print-error "compiler-backend-runtime-fixture: expected output path")
      1)
    (match (compiler-backend-runtime-fixture-emit
      (if (< (io.arg-count) 3)
        "linux-x86_64"
        (io.arg 2)))
      [(Ok asm)
        (io.write-file (io.arg 1) (byte_buf.str-as-bytes (& asm)))
        0]
      [(Err diag)
        (io.print-error (diagnostic.compiler-diagnostic-render (deref diag)))
        1])))