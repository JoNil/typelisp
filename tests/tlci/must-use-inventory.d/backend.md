## Backend emission and planning (#7604)

Mark 21 backend declarations at `c4558f5f00`: every fallible `Result*` enum in
the 16 production `src/compiler_backend*.tl` modules, plus the non-`Result*`
error carriers `CompilerBackendSharedObjectLine` and `SimdBinaryOperands`. Three
MIR object carriers (`ResultMirObjectUnit`, `ResultMirObjectEmit`,
`ResultMirObjectWrite`) were already marked before #7604 and are included in
the inventory so the whole backend emission boundary is checked together. A
discarded backend failure could otherwise publish a partial assembly or object
image, or lose the primary diagnostic.

`compiler-backend-check-must-use-inventory!` in
[`src/compiler_backend_must_use_tests.tl`](../../../src/compiler_backend_must_use_tests.tl)
parses all 16 production `src/compiler_backend*.tl` modules plus
`src/compiler_x64_mir_object.tl`. It fails when a marked declaration or a
`Result*` / `*Maybe*` / `Err`-variant enum is missing a decision, when a
declaration is listed twice, when a listed exclusion gains `(:must-use)`, or
when a listed must-use declaration loses it.

Direct consumers are the call sites, tests included, of the functions that
return each type, in declaration order.

| Module | Count | Declarations | Direct consumers | Rationale |
| --- | ---: | --- | --- | --- |
| `compiler_backend` | 2 | `ResultCompilerBackendPicSlots`, `ResultCompilerBackendPicPatches` | 1, 2 | Preserve PIC slot-table construction and pointer-patch planning errors. `ExternalSymbol` is a classified unsupported PIC outcome; `Err` remains fatal. |
| `compiler_backend_calls` | 1 | `ResultCompilerBackendBranchEdges` | 4 | Preserve branch-edge phi-copy emission failures before joining the branch text. |
| `compiler_backend_program_data` | 2 | `ResultCompilerBackendGlobals`, `CompilerBackendSharedObjectLine` | 1, 3 | Preserve global emission and shared-object TLS/extern line rewrite failures. `CompilerBackendSharedObjectLine` is the module's `Ok`/`Err` fallible carrier even though its name is not `Result*`. |
| `compiler_backend_simd` | 1 | `SimdBinaryOperands` | 8 | Preserve SIMD binary operand lookup failures for the five-operand string result. |
| `compiler_backend_state` | 15 | `ResultBackendReg`, `ResultBackendRegId`, `ResultBackendValue`, `ResultBackendPhiCopies`, `ResultBackendPhiReturnMatch`, `ResultBackendVectorUse`, `ResultBackendGatherAdjust`, `ResultBackendMaskUse`, `ResultCompilerBackend`, `ResultCompilerBackendAddressBase`, `ResultCompilerBackendSimdIndexedAddress`, `ResultCompilerBackendPic`, `ResultCompilerBackendBuffer`, `ResultCompilerBackendSymbolValidation`, `ResultBackendRuntimePlan` | 79, 1, 3, 7, 2, 46, 1, 13, 2081, 7, 13, 16, 45, 18, 14 | Preserve register/operand lookup, phi/vector/mask planning, address/PIC/buffer/symbol validation, runtime planning and the main backend emission error diagnostic. `ResultCompilerBackend` is the outer assembly/emission result; a failure must never become partial success. |
| `compiler_x64_mir_object` | 3 | `ResultMirObjectUnit`, `ResultMirObjectEmit`, `ResultMirObjectWrite` | 26, 6, 2 | Already marked MIR direct-object carriers; a failed object unit, emit or write stays fatal. |

Exclusions:

- All 18 optional fold/probe wrappers stay unmarked; their `No`/`None` refusal
  is a normal no-change path. The five whose `Some` payload carries a marked
  `ResultCompilerBackend` are listed first:
  `CompilerBackendMaybeGepLoadPairAluDivmodEmission`,
  `CompilerBackendMaybeGepLoadPairAluEmission`,
  `CompilerBackendMaybeGepLoadCmpEmission`,
  `CompilerBackendMaybeGepRmwEmission`, `CompilerBackendMaybeDivmodPolish`,
  `CompilerBackendMaybeGepLoadPairAluDivmodStore`,
  `CompilerBackendMaybeBitTest`, `CompilerBackendMaybeFlagsBranch`,
  `CompilerBackendMaybeSpmdMaskEntryMove`, `CompilerBackendMaybeVarImm`,
  `CompilerBackendMaybePlacement`, `CompilerBackendMaybeArgMove`,
  `CompilerBackendMaybePhiCopy`, `CompilerBackendMaybeImmediate`,
  `CompilerBackendMaybeAsm`, `CompilerBackendMaybeStackOperand`,
  `CompilerBackendMaybeLabel`, `CompilerBackendMaybeSignature`.
  A present inner `ResultCompilerBackend` must still be consumed; the CLI case
  verifies that discarding one is flagged and consuming it passes.
- Value, policy and success-payload structs/enums stay unmarked:
  `CompilerBackendRuntimePlan`, `CompilerBackendRuntimeTailPlan`,
  `CompilerBackendRuntimeIndex`, `CompilerBackendRuntimeHelperOwner`,
  `CompilerBackendPhiCopy`, `CompilerBackendPhiSource`,
  `CompilerBackendPhiReturnMatch`, `CompilerBackendVectorUse`,
  `CompilerBackendGatherAdjust`, `CompilerBackendMaskUse`,
  `CompilerBackendAddressBase`, `CompilerBackendSimdIndexedAddress`,
  `CompilerBackendPicOutput`, `CompilerBackendTarget`,
  `CompilerBackendObjectFormatPolicy`, `CompilerBackendTargetPolicy`,
  `CompilerBackendMode`, `CompilerBackendEmissionSymbols`,
  `CompilerBackendDebugTypes`, and the other backend register/state/plan
  structs. Their values are consumed data or policy inputs, not failures.

Retired or renamed types from the original #7604 inventory do not exist on this
tree and are not marked: `ResultCompilerBackendObject` and
`CompilerBackendObjectEligibility` were retired with the interim IR-to-object
emitter (#10193); `CompilerBackendSwitchValidation` no longer exists;
`ResultBackendRuntimePlanWithIndex` is now represented by
`ResultBackendRuntimePlan`; and `GlobalsAndCollections` (`ResultCompilerBackendGlobalsAndCollections`) was
renamed to `ResultCompilerBackendGlobals`. The current direct-object route is
the MIR object route above; it has no unsupported-eligibility fallback, and an
emission `Err` remains fatal.

The #7349 `unused-must-use-value` scan across the backend consumers in `src/`
found zero discards after these marks, so no call site needed a disposition
change. `tests/cli/backend-must-use.cases` (gate `stage2-backend-must-use`)
checks every marked carrier's discard diagnostic, underscore acknowledgement and
match consumption, the unmarked `CompilerBackendMaybe*` controls, and the
nested `Maybe`-with-`ResultCompilerBackend` discard/consume pair.
