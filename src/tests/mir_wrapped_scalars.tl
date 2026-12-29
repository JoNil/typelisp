;; A scalar behind a region or an invalidation marker has the width, signedness
;; and register class of the scalar itself: typed MIR picks every compare,
;; extension, division and shift from this one type code.
(import compiler_ast_types as ast)
(import compiler_backend_program_facts as be_facts)
(import compiler_backend_state as be_state)
(import compiler_intern as ci)
(import compiler_ir_types as ir)
(import compiler_profile_state as profile_state)
(import compiler_x64_mir_leaf as mir_leaf)
(import stdlib.iterator)
(import stdlib.test)

(test
  mir-wrapped-scalars-keep-their-type-code
  (let
    [pools : ast.AstNodePoolContext
      (ast.ast-node-pool-context-new-with-capacities 4 64)]
    [scalars
      (array
        (ast.AstType.I8)
        (ast.AstType.U8)
        (ast.AstType.I16)
        (ast.AstType.U16)
        (ast.AstType.I32)
        (ast.AstType.U32)
        (ast.AstType.I64)
        (ast.AstType.U64)
        (ast.AstType.F32)
        (ast.AstType.F64)
        (ast.AstType.Bool))]
    ;; Width in bytes, plus 16 when signed, 32 when unsigned; -1 where the code
    ;; only has to differ from the others.
    [codes : (Array i64 11) (array 17 33 18 34 20 36 24 40 -1 -1 -1)]
    (for [i (iterator.range 0 11)]
      (let
        [id : i64
          (ast.ast-node-pool-context-type-push pools (array-ref scalars i))]
        [region : ast.AstType (Region 3 id)]
        [region-id : i64
          (ast.ast-node-pool-context-type-push pools (Region 3 id))]
        [nested : ast.AstType (Region 4 region-id)]
        [gone : ast.AstType (ast.ast-ty-invalidate-id 5 id)]
        [bases : i64 (ast.ast-node-pool-context-type-segment-bases pools)]
        [index
          (be_facts.compiler-backend-program-index-build-with-backend-state-and-profile-state
            (be_state.compiler-backend-state-new
              (ci.intern-compat-state-capture-active))
            bases
            (& (ir.compiler-ir-global-seq-empty))
            (& (ir.compiler-ir-function-seq-empty))
            (& (ir.compiler-ir-extern-seq-empty))
            (profile_state.compiler-profile-state-new))]
        [plain : i64
          (mir_leaf.ty-of bases index (& (array-ref scalars i)) false)]
        (test.assert-true (!= plain 0) "a scalar has a type code")
        (when
          (>= (array-ref codes i) 0)
          (test.assert-i64-eq plain (array-ref codes i) "width and signedness"))
        (test.assert-i64-eq
          (mir_leaf.ty-of bases index (& region) false)
          plain
          "a region keeps the code")
        (test.assert-i64-eq
          (mir_leaf.ty-of bases index (& nested) false)
          plain
          "a region in a region keeps the code")
        (test.assert-i64-eq
          (mir_leaf.ty-of bases index (& gone) false)
          plain
          "an invalidation marker keeps the code")))))