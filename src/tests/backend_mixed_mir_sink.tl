(import compiler_ast_types as ast)
(import compiler_backend as backend)
(import compiler_backend_state as state)
(import compiler_builtin_ids as builtins)
(import compiler_intern as intern)
(import compiler_ir_text as irt)
(import compiler_ir_types as ir)
(import compiler_profile_state as profile)
(import stdlib.string)
(import stdlib.test)

;; Every function goes to the object, and so do the entry of the executable and
;; the typed thread functions and memory helpers of the runtime.
(test
  backend-mir-sink-takes-program-entry
  (builtins.compiler-builtin-initialize-for-parse!)
  (let
    [bs
      (state.compiler-backend-state-new
        (intern.intern-compat-state-capture-active))]
    [functions (ir.compiler-ir-function-builder-with-capacity 2)]
    (ir.compiler-ir-function-builder-push!
      (&mut functions)
      (irt.func "function @direct() -> i64 vars 0 {
entry:
  return 7
}"))
    ;; Entry validation requires the parser's builtin ID for main.
    (ir.compiler-ir-function-builder-push!
      (&mut functions)
      (Function
        builtins.compiler-builtin-id-fix-main
        (ir.compiler-ir-param-seq-empty)
        (I64)
        1
        (ir.compiler-ir-blocks
          (ir.CompilerIrBlock.Block
            (ir.compiler-ir-label "entry")
            (irt.instrs "%0 = call direct() : i64
  return %0")))
        Ordinary
        false))
    (state.compiler-backend-state-set-opt-level! bs 1)
    (match (backend.compiler-backend-emit-program-mir-object-with-pools-and-crt-and-profile-state-backend-state
      bs
      (ast.ast-node-pool-reader-context-current)
      (Program
        (ir.compiler-ir-global-seq-empty)
        (ir.compiler-ir-function-builder-to-seq functions)
        (ir.compiler-ir-extern-seq-empty)
        (ir.CompilerIrReturnStorageAuthority.None))
      (state.CompilerBackendTarget.Linux)
      (state.CompilerBackendMode.Scalar)
      (ir.compiler-source-spans-empty)
      true
      false
      (profile.compiler-profile-state-new))
      [(Ok u)
        (test.assert-true
          (and
            (= u.fn-units.len 8)
            (string.eq (& (array-ref u.fn-units.slots 0).symbol) "_tl_start")
            (not (string.contains (& u.legacy-asm) "_tl_direct:"))
            (not (string.contains (& u.legacy-asm) "_tl_start:"))
            (not (string.contains (& u.legacy-asm) "    call main\n")))
          "the entry comes first, before main and a direct MIR leaf")]
      [(Err _) (test.assert-true false "mixed MIR emission failed")])))