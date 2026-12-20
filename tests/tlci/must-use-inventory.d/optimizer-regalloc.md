## Optimizer and register-allocation Result carriers (#7603)

Mark 1 declaration in `src/compiler_optimize.tl` at `c4558f5f00`:
`ResultCompilerOptimizeVerify` (`Ok` / `Err String`). Its `Err` is a verifier
rejection; ignoring it is correctness-critical, while existing pass fallbacks
deliberately match it and keep the last verified function/no-change result.

Deleted: dead declaration `ResultCompilerOptimizeLevel` (`Ok i64` / `Err`) in
`src/compiler_optimize.tl`. A grep of `src/`, `tests/` and `scripts/` found no
producer, consumer or reference after optimize-level parsing became
integer-based, so no backward-compatibility mark or row remains. The CLI-level
invalid `--opt-level` diagnostic is preserved by the test case below.

The issue baseline (`1254fef7` / `198bd546`) named 46 optimizer Result-named
enums, 3 regalloc Result-named enums and edge-copy refusal classifiers. Current
main has evolved: after deleting the dead declaration, 52 Result-named
declarations remain = 43 optimizer (36 enums + 7 structs), 4 regalloc structs
(0 enums), 4 IR declarations and 1 float declaration; all 51 non-verifier
declarations stay unmarked. The retired edge-copy classifiers
(`CompilerRegEdgeCopyPlacementResult`, `CompilerRegEdgeCopyPlan`,
`CompilerRegEdgeCopyRewrite`) no longer exist. `CompilerIrSpmdPrivateResult` is
present on main and excluded like `CompilerIrSpmdCallResult`.

| Role | Count | Declarations | Rationale |
| --- | ---: | --- | --- |
| Marked verifier | 1 | `ResultCompilerOptimizeVerify` | Preserve the verifier's `Err String`; pass fallbacks match `Ok`/`Err` and retain fail-closed rejection. |
| Optimizer one-variant `Result` product wrappers | 25 | `OptInstrResult`, `OptCseResult`, `OptFunctionCtxResult`, `OptBlockCtxResult`, `OptFunctionPassResult`, `OptBlockListPassResult`, `OptBlockPassResult`, `OptBlockRewriteResult`, `OptFunctionRewriteResult`, `OptSsaConstructResult`, `OptLoopPreheadersSynthResult`, `OptInductionApplyResult`, `OptFlagExitPassResult`, `OptLftrApplyResult`, `OptSwitchRewriteResult`, `OptLateRewriteResult`, `OptDomLoadCseResult`, `OptBoundsDomResult`, `OptUnrollResult`, `OptGepOffsetPreheaderResult`, `OptGepOffsetPlanResult`, `OptBgBlocksResult`, `OptBgPreheaderResult`, `OptLevel1PreDceResult`, `OptPureCallFunctionResult` | Single-variant `(Result ...)` state/IR/changed product wrappers with no failure variant. |
| Optimizer product structs | 7 | `OptGlobalCopyPassResult`, `OptLoopPreheadersApplyResult`, `OptLicmGlobalHeaderResult`, `OptPhiPreMatResult`, `OptSccResult`, `OptCallGraphBuildResult`, `OptBgHoistedResult` | Infallible rewritten blocks, scan maps, instruction/var products or SCC/call-graph products; `OptSccResult` is explicitly infallible. |
| Optimizer optional/refusal sums | 8 | `OptMaybeLicmUnswitchResult`, `OptGvnBlockResult`, `OptMaybeBoundsDomResult`, `OptUnrollScanResult`, `OptBceVersionGuardResult`, `OptBceMbFarResult`, `OptBceHoistResult`, `OptBgPlanResult` | `No`/`Some` or `No`/`Same` pass probes and best-effort refusal decisions; no error payload. |
| Optimizer no-change/rewrite outcomes | 2 | `OptInlinePassResult`, `OptInlinePreCleanupResult` | `Unchanged`/`Rewritten` or `Cleaned`/`Unchanged` deliberate pass decisions, not failures. |
| Regalloc product structs | 4 | `CompilerRegSvParentsResult`, `CompilerRegCallHoleOccResult`, `CompilerRegGreedyResult`, `CompilerRegPlanAndSplitResult` | Infallible parent/copy-var, occupancy, greedy assignment and split/liveness products; regalloc behavior unchanged. |
| IR value shapes and payloads | 4 | `CompilerIrSpmdCallResult`, `CompilerIrSpmdPrivateResult`, `CompilerIrInstrCallCAbiStoreResultPayload`, `CompilerIrInstrCallIndirectCAbiStoreResultPayload` | SPMD `Unit`/`Value` call/private value shapes and boxed records storing C-ABI return values; not status carriers. |
| Numeric-fold query | 1 | `CompilerFiniteCastResult` | Optional constant-fold query (`NoResult` or typed value), not a recoverable failure. |

Non-`Result` boundary outcomes remain excluded (32 rows in the audit inventory):

- Optimizer pass plans/verdicts/state (15): `OptRewriteVerdict` (`Rejected`
  string is deliberately consumed by fallback/ICE), `OptSsaVerdict`,
  `OptLoopPreheadersPlan`, `OptFlagExitMaybePlan`, `OptLftrMaybePlan`,
  `OptRangeMergePlan`, `OptUcePlan`, `OptBceMbPreCheck`, `OptBgMaybeCheck`,
  `OptBgSeqPlan`, `OptBgBoundPlan`, `OptBgMaybePlan`,
  `OptInlineMaybeSpanBlockRewrite`, `OptInlineMaybeSitePlan` and
  `OptLoopCallGuardPlan` are ordinary pass decisions, plans or probes.
- Regalloc products/probes (11): `CompilerRegCallSplit`, `CompilerRegPlan`,
  `CompilerRegAssignState`, `CompilerRegCallSaveRewrite`,
  `CompilerRegColdCallRewrite`, `CompilerRegColdCallCandidate`,
  `CompilerRegParamAssignPlan`, `CompilerRegMaybeSelection`,
  `CompilerRegCallRegionMaybeStat`, `CompilerRegCallHoleSplit` and
  `CompilerRegScratchFillState` are infallible products, optional lookups or
  scratch fill state. The single ignored `CompilerRegScratchFillState` return
  at `src/compiler_regalloc.tl:41056` is an excluded state product whose
  mutating fill already updates the output arrays.
- IR/float data and helpers (6): `CompilerSpmdDecision`,
  `CompilerSpmdDecisionList`, `CompilerSpmdDecisions`, `CompilerFloatMaybeF64`,
  `CompilerFloatMaybeBits` and `CompilerFiniteCastInput` are decision records,
  optional conversions or input classifications, not failure carriers.

No primary carrier has a silent discard: a temporary mark-all lint probe over
all 51 initial Result-named declarations found zero `unused-must-use-value`
findings, so no call-site propagation or `_ack` change is needed.

`compiler-optimize-must-use-inventory` in
[`src/compiler_optimize_must_use_tests.tl`](../../../src/compiler_optimize_must_use_tests.tl)
parses all four audited modules and requires a row for every marked
declaration, every enum with an `Err` variant and every declaration whose name
contains `Result`; the name only selects the gate's scope, while each row's
`marked` decision is explicit. It also requires every listed exclusion to stay
unmarked and every listed declaration to remain present.

The repository `typelisp-source-lint` gate (`scripts/check-tl-lint.sh`) already
enforces zero `unused-must-use-value` findings over the four production
modules; a discarded `ResultCompilerOptimizeVerify` probe fails it as a new
baseline finding, so no duplicate inline lint-collector test is checked in.

The verifier-rejection fallback is already covered by
`unverified-rewrite-commit-falls-back` in
[`src/compiler_optimize_tests.tl`](../../../src/compiler_optimize_tests.tl)
(~line 89111): it commits a deliberately broken rewrite through
`opt-function-rewrite-commit`, requires no internal error and returns the exact
verified input.

`tests/cli/optimize-regalloc-must-use.cases` (gate
`stage2-optimize-regalloc-must-use`) verifies a direct discard of
`ResultCompilerOptimizeVerify` warns, while returned/tail, matched,
local-binding and `_ack` uses plus product, no-change, refusal, `OptSccResult`,
regalloc, SPMD and finite-cast exclusions stay silent. It also forces invalid
`--opt-level 3` input and asserts the preserved CLI diagnostic.
