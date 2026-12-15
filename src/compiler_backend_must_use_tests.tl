;; compiler_backend_must_use_tests.tl - must-use declaration gate and focused
;; failure-propagation checks for the backend emission and planning carriers
;; (#7604).
;;
;; See tests/tlci/must-use-inventory.d/backend.md for the decisions.
(import stdlib.iterator)
(import compiler_ast_types as ast)
(import compiler_backend as backend)
(import compiler_backend_operands as be_operand)
(import compiler_backend_scalar as be_scalar)
(import compiler_backend_state as be_state)
(import compiler_diagnostic as diagnostic)
(import compiler_intern as ci)
(import compiler_parse_core as parser)
(import compiler_x64_mir_object as mir_obj)
(import stdlib.byte_buf)
(import stdlib.io)
(import stdlib.str_cat)
(import stdlib.string)

(defstruct BackendMustUseDecision
  (module String)
  (name String)
  (marked bool))

(define (compiler-backend-must-use-enum-has-err?
  [variants : (& ast.AstVariantDefList)]) : bool
  (let
    [found false]
    (for [index (iterator.range 0 variants.len)]
      (match (array-ref variants.slots index)
        [(Def name-id _ _)
          (when (string.eq (& (ci.intern-str name-id)) "Err") (set! found true))]))
    found))

(define (compiler-backend-must-use-fallible-name? [name : (& str)]) : bool
  (let
    [length : i64 (string.string-length name)]
    [found : bool (string.is-string-prefix-at name "Result" 0)]
    [index : i64 0]
    (while (and (not found) (<= (+ index 5) length))
      (if (string.is-string-prefix-at name "Maybe" index)
        (set! found true)
        (+= index 1)))
    found))

(define (compiler-backend-must-use-check-module!
  [module : (& str)]
  [expected : (& (Slice BackendMustUseDecision))]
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
              ;; Every marked declaration, every enum with an Err variant, and
              ;; every Result*/Maybe* enum needs a decision; a listed exclusion
              ;; must stay unmarked.
              [required : bool marked]
              [name-id
                (match decl
                  [(or (DefEnum _ id _ variants)
                       (DefEnumLifetimes _ id _ _ variants))
                    (when
                      (or
                        (compiler-backend-must-use-enum-has-err? variants)
                        (compiler-backend-must-use-fallible-name?
                          (ci.intern-str id)))
                      (set! required true))
                    id]
                  [(or (DefStruct _ id _ _ _) (DefStructLifetimes _ id _ _ _ _))
                    (if marked
                      id
                      -1)]
                  [_ -1])]
              (when
                (>= name-id 0)
                (let
                  [name (ci.intern-str name-id)]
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
                    (and required (< slot 0))
                    (io.panic
                      (str_cat.str-cat
                        "Backend must-use inventory has no entry for "
                        (string.copy module)
                        "."
                        name)))
                  (when (< slot 0) (continue))
                  (when
                    (array-ref seen slot)
                    (io.panic
                      (str_cat.str-cat
                        "Duplicate backend must-use declaration "
                        name)))
                  (unless
                    (= marked (array-ref expected slot).marked)
                    (io.panic
                      (str_cat.str-cat
                        (if marked
                          "Excluded backend declaration is marked must-use: "
                          "Backend must-use declaration missing or unmarked: ")
                        name)))
                  (set! (array-ref seen slot) true))))))])
    (ast.ast-node-pool-context-destroy-storage! pools)))

(define (compiler-backend-check-must-use-inventory!) : unit
  (let
    [modules
      (array
        "compiler_backend"
        "compiler_backend_calls"
        "compiler_backend_div_magic"
        "compiler_backend_frame"
        "compiler_backend_operands"
        "compiler_backend_peephole"
        "compiler_backend_program_data"
        "compiler_backend_program_facts"
        "compiler_backend_runtime_common"
        "compiler_backend_runtime_linux"
        "compiler_backend_runtime_prune"
        "compiler_backend_runtime_sanitize"
        "compiler_backend_runtime_windows"
        "compiler_backend_scalar"
        "compiler_backend_simd"
        "compiler_backend_state"
        "compiler_x64_mir_object")]
    [expected
      (array
        ;; Production backend failure carriers.
        (BackendMustUseDecision
          "compiler_backend"
          "ResultCompilerBackendPicSlots"
          true)
        (BackendMustUseDecision
          "compiler_backend"
          "ResultCompilerBackendPicPatches"
          true)
        (BackendMustUseDecision
          "compiler_backend_calls"
          "ResultCompilerBackendBranchEdges"
          true)
        (BackendMustUseDecision
          "compiler_backend_program_data"
          "ResultCompilerBackendGlobals"
          true)
        (BackendMustUseDecision
          "compiler_backend_program_data"
          "CompilerBackendSharedObjectLine"
          true)
        (BackendMustUseDecision
          "compiler_backend_simd"
          "SimdBinaryOperands"
          true)
        (BackendMustUseDecision
          "compiler_backend_state"
          "ResultBackendReg"
          true)
        (BackendMustUseDecision
          "compiler_backend_state"
          "ResultBackendRegId"
          true)
        (BackendMustUseDecision
          "compiler_backend_state"
          "ResultBackendValue"
          true)
        (BackendMustUseDecision
          "compiler_backend_state"
          "ResultBackendPhiCopies"
          true)
        (BackendMustUseDecision
          "compiler_backend_state"
          "ResultBackendPhiReturnMatch"
          true)
        (BackendMustUseDecision
          "compiler_backend_state"
          "ResultBackendVectorUse"
          true)
        (BackendMustUseDecision
          "compiler_backend_state"
          "ResultBackendGatherAdjust"
          true)
        (BackendMustUseDecision
          "compiler_backend_state"
          "ResultBackendMaskUse"
          true)
        (BackendMustUseDecision
          "compiler_backend_state"
          "ResultCompilerBackend"
          true)
        (BackendMustUseDecision
          "compiler_backend_state"
          "ResultCompilerBackendAddressBase"
          true)
        (BackendMustUseDecision
          "compiler_backend_state"
          "ResultCompilerBackendSimdIndexedAddress"
          true)
        (BackendMustUseDecision
          "compiler_backend_state"
          "ResultCompilerBackendPic"
          true)
        (BackendMustUseDecision
          "compiler_backend_state"
          "ResultCompilerBackendBuffer"
          true)
        (BackendMustUseDecision
          "compiler_backend_state"
          "ResultCompilerBackendSymbolValidation"
          true)
        (BackendMustUseDecision
          "compiler_backend_state"
          "ResultBackendRuntimePlan"
          true)
        ;; MIR object carriers already marked before #7604.
        (BackendMustUseDecision
          "compiler_x64_mir_object"
          "ResultMirObjectUnit"
          true)
        (BackendMustUseDecision
          "compiler_x64_mir_object"
          "ResultMirObjectEmit"
          true)
        (BackendMustUseDecision
          "compiler_x64_mir_object"
          "ResultMirObjectWrite"
          true)
        ;; Optional probes and fold observations stay unmarked.
        (BackendMustUseDecision
          "compiler_backend"
          "CompilerBackendMaybeGepLoadPairAluDivmodEmission"
          false)
        (BackendMustUseDecision
          "compiler_backend"
          "CompilerBackendMaybeGepLoadPairAluDivmodStore"
          false)
        (BackendMustUseDecision
          "compiler_backend"
          "CompilerBackendMaybeGepLoadPairAluEmission"
          false)
        (BackendMustUseDecision
          "compiler_backend"
          "CompilerBackendMaybeGepLoadCmpEmission"
          false)
        (BackendMustUseDecision
          "compiler_backend"
          "CompilerBackendMaybeGepRmwEmission"
          false)
        (BackendMustUseDecision
          "compiler_backend"
          "CompilerBackendMaybeDivmodPolish"
          false)
        (BackendMustUseDecision
          "compiler_backend"
          "CompilerBackendMaybeBitTest"
          false)
        (BackendMustUseDecision
          "compiler_backend"
          "CompilerBackendMaybeFlagsBranch"
          false)
        (BackendMustUseDecision
          "compiler_backend"
          "CompilerBackendMaybeSpmdMaskEntryMove"
          false)
        (BackendMustUseDecision
          "compiler_backend"
          "CompilerBackendMaybeVarImm"
          false)
        (BackendMustUseDecision
          "compiler_backend"
          "CompilerBackendMaybePlacement"
          false)
        (BackendMustUseDecision
          "compiler_backend_calls"
          "CompilerBackendMaybeArgMove"
          false)
        (BackendMustUseDecision
          "compiler_backend_state"
          "CompilerBackendMaybePhiCopy"
          false)
        (BackendMustUseDecision
          "compiler_backend_state"
          "CompilerBackendMaybeImmediate"
          false)
        (BackendMustUseDecision
          "compiler_backend_state"
          "CompilerBackendMaybeAsm"
          false)
        (BackendMustUseDecision
          "compiler_backend_state"
          "CompilerBackendMaybeStackOperand"
          false)
        (BackendMustUseDecision
          "compiler_backend_state"
          "CompilerBackendMaybeLabel"
          false)
        (BackendMustUseDecision
          "compiler_backend_state"
          "CompilerBackendMaybeSignature"
          false))]
    [seen (__tl_make-array bool (array-length expected))]
    (for [index (iterator.range 0 (array-length modules))]
      (compiler-backend-must-use-check-module!
        (& (array-ref modules index))
        (& expected)
        (&mut seen)))
    (for [index (iterator.range 0 (array-length expected))]
      (unless
        (array-ref seen index)
        (io.panic
          (str_cat.str-cat
            "Backend must-use declaration missing: "
            (string.copy (& (array-ref expected index).module))
            "."
            (string.copy (& (array-ref expected index).name))))))))

(test
  compiler-backend-must-use-inventory
  (compiler-backend-check-must-use-inventory!))

;; A present inner ResultCompilerBackend inside an unmarked optional probe must
;; still propagate failure rather than flattening to partial success.
(define (compiler-backend-must-use-consume-probe
  [wrapper : backend.CompilerBackendMaybeGepLoadPairAluEmission]) : be_state.ResultCompilerBackend
  (match wrapper
    [(No) (be_state.ResultCompilerBackend.Ok "")]
    [(Some result) result]))

(define (compiler-backend-must-use-nested-failure-ok?) : bool
  (let
    [diag : diagnostic.CompilerDiagnostic
      (diagnostic.compiler-diagnostic-at-start "input.tl" "nested failure")]
    [wrapper : backend.CompilerBackendMaybeGepLoadPairAluEmission
      (backend.CompilerBackendMaybeGepLoadPairAluEmission.Some
        (be_state.ResultCompilerBackend.Err (box diag)))]
    [consumed : be_state.ResultCompilerBackend
      (compiler-backend-must-use-consume-probe wrapper)]
    (match consumed
      [(Ok _) false]
      [(Err kept)
        (string.eq
          (diagnostic.compiler-diagnostic-message (& (deref kept)))
          "nested failure")])))

(define (compiler-backend-must-use-nested-failure-test!) : unit
  (unless
    (compiler-backend-must-use-nested-failure-ok?)
    (io.panic "backend must-use: nested failure must not yield partial success")))

(test
  compiler-backend-must-use-nested-failure-not-partial
  (compiler-backend-must-use-nested-failure-test!))

;; The retired object-eligibility fallback (#10193) no longer exists: an inner
;; direct-object emission Err stays fatal and detaches the MIR data sink instead
;; of producing a partial MirObjectUnit or a legacy assembly fallback.
(define (compiler-backend-must-use-direct-object-error-ok?) : bool
  (let
    [state : be_state.CompilerBackendState
      (be_state.compiler-backend-state-new
        (ci.intern-compat-state-capture-active))]
    [sink : mir_obj.MirDataSinkHandle
      (mir_obj.mir-data-sink-attach!
        state
        (be_state.CompilerBackendTarget.Linux))]
    [diag : diagnostic.CompilerDiagnostic
      (diagnostic.compiler-diagnostic-at-start
        "input.tl"
        "direct object failed")]
    [result : mir_obj.ResultMirObjectUnit
      (mir_obj.mir-data-sink-detach-and-finish
        state
        sink
        (be_state.ResultCompilerBackendBuffer.Err (box diag)))]
    [detached : bool
      (= (be_state.compiler-backend-state-mir-data-sink-address state) 0)]
    [failed : bool
      (match result
        [(Ok _) false]
        [(Err kept)
          (string.eq
            (diagnostic.compiler-diagnostic-message (& (deref kept)))
            "direct object failed")])]
    (backend.compiler-backend-state-release-final-arenas! state)
    (and detached failed)))

(define (compiler-backend-must-use-direct-object-error-test!) : unit
  (unless
    (compiler-backend-must-use-direct-object-error-ok?)
    (io.panic "backend must-use: direct-object error must remain fatal")))

(test
  compiler-backend-must-use-direct-object-error-not-fallback
  (compiler-backend-must-use-direct-object-error-test!))

;; A refused optional probe returns No without producing a rewrite, and a
;; non-imm32 immediate refuses instead of silently truncating. Missing/No results
;; remain ordinary no-change paths.
(define (compiler-backend-must-use-optional-probe-refusal-ok?) : bool
  (let
    [state : be_state.CompilerBackendState
      (be_state.compiler-backend-state-new
        (ci.intern-compat-state-capture-active))]
    [immediate : be_state.CompilerBackendMaybeImmediate
      (be_operand.compiler-backend-immediate-i64 state 5000000000)]
    [displacement : be_state.CompilerBackendMaybeAsm
      (be_scalar.compiler-backend-gep-immediate-base-asm "%rax" 5000000000)]
    [unchanged? : bool
      (and
        (match immediate
          [(No) true]
          [(Some _) false])
        (match displacement
          [(No) true]
          [(Some _) false]))]
    (backend.compiler-backend-state-release-final-arenas! state)
    unchanged?))

(define (compiler-backend-must-use-optional-probe-refusal-test!) : unit
  (unless
    (compiler-backend-must-use-optional-probe-refusal-ok?)
    (io.panic "backend must-use: refused optional probe must stay no-change")))

(test
  compiler-backend-must-use-optional-probe-refusal-no-change
  (compiler-backend-must-use-optional-probe-refusal-test!))