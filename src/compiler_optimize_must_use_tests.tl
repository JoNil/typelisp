;; compiler_optimize_must_use_tests.tl - must-use declaration gate, production
;; zero-finding lint check and verifier-rejection fallback coverage for #7603.
;;
;; See tests/tlci/must-use-inventory.d/optimizer-regalloc.md for the decisions.
(import stdlib.iterator)
(import compiler_ast_types as ast)
(import compiler_intern as ci)
(import compiler_parse_core as parser)
(import stdlib.byte_buf)
(import stdlib.io)
(import stdlib.str_cat)
(import stdlib.string)
(cfg test (import stdlib.test))
(cfg test (import compiler_ir_types as ir))
(cfg test (import compiler_ir_text as irt))
(cfg test (import compiler_optimize as opt))
(cfg test (import compiler_check_core))
(cfg test (import lint_core))
(cfg test (import lint_driver_core as lint_driver))
(cfg test (import lint_manual_result))
(cfg test (import lint_match_coverage))
(cfg test (import lint_reborrow))
(cfg test (import stdlib.vector))
(cfg test (import (vector.vector String) as lint_svec))

(defstruct OptimizeMustUseDecision
  (module String)
  (name String)
  (marked bool))

(define (optimize-must-use-enum-has-err? [variants : (& ast.AstVariantDefList)]) : bool
  (let
    [found false]
    (for [index (iterator.range 0 variants.len)]
      (match (array-ref variants.slots index)
        [(Def name-id _ _)
          (when (string.eq (& (ci.intern-str name-id)) "Err") (set! found true))]))
    found))

(define (optimize-must-use-check-module!
  [module : (& str)]
  [expected : (& (Slice OptimizeMustUseDecision))]
  [seen : (&mut (__tl_dyn-array bool))]) : unit
  (let
    [source
      (byte_buf.to-string
        (io.read-file (str_cat.str-cat "src/" (string.copy module) ".tl")))]
    [pools (ast.ast-node-pool-context-new-with-capacities 16 16)]
    [program
      (match (parser.parse-ast-source-with-cfg-and-pools
        (& source)
        (parser.compiler-cfg-empty)
        pools)
        [(Err message) (io.panic message)]
        [(Ok parsed) parsed])]
    (match program
      [(Program boxed-decls)
        (let
          [decls (& (deref boxed-decls))]
          (for [index (iterator.range 0 (ast.ast-decl-list-len decls))]
            (let
              [decl (ast.ast-decl-list-ref-borrowed decls index)]
              [marked (ast.ast-decl-must-use? decl)]
              [required : bool marked]
              [name-id
                (match decl
                  [(or (DefEnum _ id _ variants)
                       (DefEnumLifetimes _ id _ _ variants))
                    (when
                      (optimize-must-use-enum-has-err? variants)
                      (set! required true))
                    id]
                  [(or (DefStruct _ id _ _ _) (DefStructLifetimes _ id _ _ _ _))
                    id]
                  [_ -1])]
              (when
                (>= name-id 0)
                (let
                  [name (ci.intern-str name-id)]
                  [result-like : bool (string.contains (& name) "Result")]
                  [slot : i64 -1]
                  (for [candidate (iterator.range 0 (array-length expected))]
                    (when
                      (and
                        (string.eq
                          module
                          (& (array-ref expected candidate).module))
                        (string.eq
                          (& name)
                          (& (array-ref expected candidate).name)))
                      (set! slot candidate)
                      (break)))
                  (when
                    (and (or required result-like) (< slot 0))
                    (io.panic
                      (str_cat.str-cat
                        "Optimizer must-use inventory has no entry for "
                        (string.copy module)
                        "."
                        name)))
                  (when (< slot 0) (continue))
                  (when
                    (array-ref seen slot)
                    (io.panic
                      (str_cat.str-cat "Duplicate must-use declaration " name)))
                  (unless
                    (= marked (array-ref expected slot).marked)
                    (io.panic
                      (str_cat.str-cat
                        (if marked
                          "Excluded declaration is marked must-use: "
                          "Must-use declaration missing or unmarked: ")
                        name)))
                  (set! (array-ref seen slot) true))))))])
    (ast.ast-node-pool-context-destroy-storage! pools)))

(define (optimize-must-use-check-inventory!) : unit
  (let
    [expected
      (array
        (OptimizeMustUseDecision "compiler_optimize" "OptInstrResult" false)
        (OptimizeMustUseDecision "compiler_optimize" "OptCseResult" false)
        (OptimizeMustUseDecision
          "compiler_optimize"
          "OptFunctionCtxResult"
          false)
        (OptimizeMustUseDecision "compiler_optimize" "OptBlockCtxResult" false)
        (OptimizeMustUseDecision
          "compiler_optimize"
          "OptFunctionPassResult"
          false)
        (OptimizeMustUseDecision
          "compiler_optimize"
          "OptBlockListPassResult"
          false)
        (OptimizeMustUseDecision "compiler_optimize" "OptBlockPassResult" false)
        (OptimizeMustUseDecision
          "compiler_optimize"
          "OptBlockRewriteResult"
          false)
        (OptimizeMustUseDecision
          "compiler_optimize"
          "OptFunctionRewriteResult"
          false)
        (OptimizeMustUseDecision
          "compiler_optimize"
          "ResultCompilerOptimizeVerify"
          true)
        (OptimizeMustUseDecision
          "compiler_optimize"
          "OptSsaConstructResult"
          false)
        (OptimizeMustUseDecision
          "compiler_optimize"
          "OptGlobalCopyPassResult"
          false)
        (OptimizeMustUseDecision
          "compiler_optimize"
          "OptLoopPreheadersApplyResult"
          false)
        (OptimizeMustUseDecision
          "compiler_optimize"
          "OptLoopPreheadersSynthResult"
          false)
        (OptimizeMustUseDecision
          "compiler_optimize"
          "OptLicmGlobalHeaderResult"
          false)
        (OptimizeMustUseDecision
          "compiler_optimize"
          "OptMaybeLicmUnswitchResult"
          false)
        (OptimizeMustUseDecision
          "compiler_optimize"
          "OptInductionApplyResult"
          false)
        (OptimizeMustUseDecision
          "compiler_optimize"
          "OptFlagExitPassResult"
          false)
        (OptimizeMustUseDecision "compiler_optimize" "OptLftrApplyResult" false)
        (OptimizeMustUseDecision
          "compiler_optimize"
          "OptSwitchRewriteResult"
          false)
        (OptimizeMustUseDecision
          "compiler_optimize"
          "OptLateRewriteResult"
          false)
        (OptimizeMustUseDecision "compiler_optimize" "OptGvnBlockResult" false)
        (OptimizeMustUseDecision
          "compiler_optimize"
          "OptDomLoadCseResult"
          false)
        (OptimizeMustUseDecision "compiler_optimize" "OptBoundsDomResult" false)
        (OptimizeMustUseDecision
          "compiler_optimize"
          "OptMaybeBoundsDomResult"
          false)
        (OptimizeMustUseDecision "compiler_optimize" "OptUnrollResult" false)
        (OptimizeMustUseDecision
          "compiler_optimize"
          "OptUnrollScanResult"
          false)
        (OptimizeMustUseDecision
          "compiler_optimize"
          "OptBceVersionGuardResult"
          false)
        (OptimizeMustUseDecision "compiler_optimize" "OptBceMbFarResult" false)
        (OptimizeMustUseDecision "compiler_optimize" "OptBceHoistResult" false)
        (OptimizeMustUseDecision
          "compiler_optimize"
          "OptGepOffsetPreheaderResult"
          false)
        (OptimizeMustUseDecision
          "compiler_optimize"
          "OptGepOffsetPlanResult"
          false)
        (OptimizeMustUseDecision "compiler_optimize" "OptPhiPreMatResult" false)
        (OptimizeMustUseDecision "compiler_optimize" "OptBgPlanResult" false)
        (OptimizeMustUseDecision "compiler_optimize" "OptBgBlocksResult" false)
        (OptimizeMustUseDecision
          "compiler_optimize"
          "OptBgPreheaderResult"
          false)
        (OptimizeMustUseDecision
          "compiler_optimize"
          "OptLevel1PreDceResult"
          false)
        (OptimizeMustUseDecision "compiler_optimize" "OptSccResult" false)
        (OptimizeMustUseDecision
          "compiler_optimize"
          "OptCallGraphBuildResult"
          false)
        (OptimizeMustUseDecision
          "compiler_optimize"
          "OptInlinePassResult"
          false)
        (OptimizeMustUseDecision
          "compiler_optimize"
          "OptInlinePreCleanupResult"
          false)
        (OptimizeMustUseDecision
          "compiler_regalloc"
          "CompilerRegSvParentsResult"
          false)
        (OptimizeMustUseDecision
          "compiler_regalloc"
          "CompilerRegCallHoleOccResult"
          false)
        (OptimizeMustUseDecision
          "compiler_regalloc"
          "CompilerRegGreedyResult"
          false)
        (OptimizeMustUseDecision
          "compiler_regalloc"
          "CompilerRegPlanAndSplitResult"
          false)
        (OptimizeMustUseDecision
          "compiler_ir_types"
          "CompilerIrSpmdCallResult"
          false)
        (OptimizeMustUseDecision
          "compiler_ir_types"
          "CompilerIrInstrCallCAbiStoreResultPayload"
          false)
        (OptimizeMustUseDecision
          "compiler_ir_types"
          "CompilerIrInstrCallIndirectCAbiStoreResultPayload"
          false)
        (OptimizeMustUseDecision
          "compiler_ir_types"
          "CompilerIrSpmdPrivateResult"
          false)
        (OptimizeMustUseDecision
          "compiler_float"
          "CompilerFiniteCastResult"
          false)
        (OptimizeMustUseDecision "compiler_optimize" "OptRewriteVerdict" false)
        (OptimizeMustUseDecision
          "compiler_optimize"
          "OptLoopPreheadersPlan"
          false)
        (OptimizeMustUseDecision
          "compiler_optimize"
          "OptFlagExitMaybePlan"
          false)
        (OptimizeMustUseDecision "compiler_optimize" "OptLftrMaybePlan" false)
        (OptimizeMustUseDecision "compiler_optimize" "OptRangeMergePlan" false)
        (OptimizeMustUseDecision "compiler_optimize" "OptUcePlan" false)
        (OptimizeMustUseDecision "compiler_optimize" "OptBceMbPreCheck" false)
        (OptimizeMustUseDecision "compiler_optimize" "OptBgMaybeCheck" false)
        (OptimizeMustUseDecision "compiler_optimize" "OptBgSeqPlan" false)
        (OptimizeMustUseDecision "compiler_optimize" "OptBgBoundPlan" false)
        (OptimizeMustUseDecision "compiler_optimize" "OptBgMaybePlan" false)
        (OptimizeMustUseDecision "compiler_optimize" "OptSsaVerdict" false)
        (OptimizeMustUseDecision
          "compiler_optimize"
          "OptInlineMaybeSpanBlockRewrite"
          false)
        (OptimizeMustUseDecision
          "compiler_optimize"
          "OptInlineMaybeSitePlan"
          false)
        (OptimizeMustUseDecision
          "compiler_optimize"
          "OptLoopCallGuardPlan"
          false)
        (OptimizeMustUseDecision
          "compiler_regalloc"
          "CompilerRegCallSplit"
          false)
        (OptimizeMustUseDecision "compiler_regalloc" "CompilerRegPlan" false)
        (OptimizeMustUseDecision
          "compiler_regalloc"
          "CompilerRegAssignState"
          false)
        (OptimizeMustUseDecision
          "compiler_regalloc"
          "CompilerRegCallSaveRewrite"
          false)
        (OptimizeMustUseDecision
          "compiler_regalloc"
          "CompilerRegColdCallRewrite"
          false)
        (OptimizeMustUseDecision
          "compiler_regalloc"
          "CompilerRegColdCallCandidate"
          false)
        (OptimizeMustUseDecision
          "compiler_regalloc"
          "CompilerRegParamAssignPlan"
          false)
        (OptimizeMustUseDecision
          "compiler_regalloc"
          "CompilerRegMaybeSelection"
          false)
        (OptimizeMustUseDecision
          "compiler_regalloc"
          "CompilerRegCallRegionMaybeStat"
          false)
        (OptimizeMustUseDecision
          "compiler_regalloc"
          "CompilerRegCallHoleSplit"
          false)
        (OptimizeMustUseDecision
          "compiler_regalloc"
          "CompilerRegScratchFillState"
          false)
        (OptimizeMustUseDecision
          "compiler_ir_types"
          "CompilerSpmdDecision"
          false)
        (OptimizeMustUseDecision
          "compiler_ir_types"
          "CompilerSpmdDecisionList"
          false)
        (OptimizeMustUseDecision
          "compiler_ir_types"
          "CompilerSpmdDecisions"
          false)
        (OptimizeMustUseDecision "compiler_float" "CompilerFloatMaybeF64" false)
        (OptimizeMustUseDecision
          "compiler_float"
          "CompilerFloatMaybeBits"
          false)
        (OptimizeMustUseDecision
          "compiler_float"
          "CompilerFiniteCastInput"
          false))]
    [seen (__tl_make-array bool (array-length expected))]
    (for [index (iterator.range 0 (array-length expected))]
      (let
        [first : bool true]
        (for [earlier (iterator.range 0 index)]
          (when
            (string.eq
              (& (array-ref expected earlier).module)
              (& (array-ref expected index).module))
            (set! first false)
            (break)))
        (when
          first
          (optimize-must-use-check-module!
            (& (array-ref expected index).module)
            (& expected)
            (&mut seen)))))
    (for [index (iterator.range 0 (array-length expected))]
      (unless
        (array-ref seen index)
        (io.panic
          (str_cat.str-cat
            "Must-use declaration missing: "
            (string.copy (& (array-ref expected index).module))
            "."
            (string.copy (& (array-ref expected index).name))))))))

(test compiler-optimize-must-use-inventory (optimize-must-use-check-inventory!))

(cfg
  test
  (define (optimize-must-use-production-finding-count [path : String]) : i64
    (let
      [source : String
        (byte_buf.to-string (io.read-file (string.copy (& path))))]
      [roots : lint_svec.Vec (lint_svec.new)]
      [_src-root : unit (lint_svec.push-ref! (&mut roots) "src")]
      [cfgs
        (lint_driver.selfhost-lint-language-cfgs
          (& (lint_driver.selfhost-lint-default-invocation true)))]
      [findings : lint_core.LintFindings
        (lint_driver.selfhost-lint-typed-findings-for-baseline
          (& path)
          (& source)
          (compiler_check_core.CompilerCheckEntry.Text (string.copy (& source)))
          (& roots)
          (& (lint_driver.SelfhostLintCheckContext.FileContext))
          cfgs
          false
          true
          0
          false
          (lint_manual_result.manual-result-scan-disabled)
          (lint_match_coverage.coverage-scan-disabled)
          (lint_reborrow.reborrow-scan-disabled))]
      (unless
        (string.eq (& lint_driver.selfhost-lint-check-error) "")
        (io.panic
          (str_cat.str-cat
            "Optimizer must-use source lint failed for "
            path
            ": "
            (string.copy (& lint_driver.selfhost-lint-check-error)))))
      (let
        [count : i64 0]
        (for [index (iterator.range 0 findings.len)]
          (let
            [finding (lint_core.lint-findings-ref (& findings) index)]
            (when
              (string.eq
                (& finding.rule-id)
                (lint_core.lint-rule-unused-must-use-value-id))
              (+= count 1))))
        count))))

(cfg
  test
  (test
    compiler-optimize-must-use-production-zero-findings
    (:timeout-ms 600000)
    (let
      [optimize : i64
        (optimize-must-use-production-finding-count "src/compiler_optimize.tl")]
      [regalloc : i64
        (optimize-must-use-production-finding-count "src/compiler_regalloc.tl")]
      [ir-types : i64
        (optimize-must-use-production-finding-count "src/compiler_ir_types.tl")]
      [float : i64
        (optimize-must-use-production-finding-count "src/compiler_float.tl")]
      (unless
        (and (= optimize 0) (= regalloc 0) (= ir-types 0) (= float 0))
        (io.panic
          "optimizer/regalloc production source has unused-must-use-value findings")))
    (lint_driver.selfhost-lint-reset-file-state!)))

(cfg
  test
  (test
    compiler-optimize-must-use-verifier-rejection-fallback
    (let
      [before : ir.CompilerIrFunction
        (irt.func "function @before() -> unit vars 0 {\nentry:\nreturn\n}")]
      [broken : ir.CompilerIrFunction
        (irt.func
          "function @after() -> unit vars 0 {\nentry:\nreturn\nreturn\n}")]
      [context : opt.OptCfgContext
        (opt.opt-cfg-context-build (opt.opt-function-blocks before))]
      [verdict : opt.ResultCompilerOptimizeVerify
        (opt.opt-verify-function (& broken))]
      [_capture : unit (opt.opt-rewrite-ice-capture! true)]
      [result : opt.OptFunctionRewriteResult
        (opt.opt-function-rewrite-commit
          before
          context
          (opt.OptBlockRewriteResult.Result
            (opt.opt-function-blocks broken)
            0
            true))]
      [ice : String (opt.opt-rewrite-ice-last)]
      [_release : unit (opt.opt-rewrite-ice-capture! false)]
      (test.assert-true
        (match verdict
          [(opt.ResultCompilerOptimizeVerify.Err _) true]
          [(opt.ResultCompilerOptimizeVerify.Ok) false])
        "the crafted rewrite is rejected by the verifier")
      (test.assert-true
        (string.eq (& ice) "")
        "a rejected unverified candidate is not an internal error")
      (match result
        [(opt.OptFunctionRewriteResult.Result next _ changed?)
          (test.assert-true
            (and
              (not changed?)
              (opt.opt-function-eq
                (ast.ast-node-pool-reader-type-segment-bases)
                before
                next))
            "the verifier-rejected fallback returns the exact input")])
      (test.assert-true
        (string.eq
          (& (ir.compiler-ir-symbol-text (opt.opt-function-name (& before))))
          "before")
        "the fallback input remains the verified function"))))