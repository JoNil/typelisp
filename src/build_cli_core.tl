(import compiler_build_identity as producer)
(import package_archive as pa)
(import cli_event_core as events)
(import native_tool_config_core as native_tools)
(import (vector.vector load.ResolvedCompilerOrigin core) as worker_origins)
(import package_lock_controls_core as lock_controls)
(import compiler_check_core)
(import check_cli_core)
(import lint_driver_core)
(import lint_config_core as lint_config)
(import lint_baseline_cli as lint_baseline)
(import lint_config_schema as lint_schema)
(import lint_core)
(import lint_policy_core as lint_policy)
(import (vector.vector lint_config.ConfigError core) as lint_config_errors)
(import package_profile_core as pkg_profile)
(import package_dep_core)
(import package_git_remote as git_remote)
(import package_git_refs as git_refs)
(import package_git_events as git_events)
(import git_acquire_core as acquire)
(import git_checkout_materialize_core as git_checkout)
(import package_policy_core as pkg_policy)

;; build_cli_core.tl - Selfhost build command logic.
;;
;; Source-file builds assemble and link in-process through stdlib fs/process
;; helpers. Package builds are handled in-process by the selfhost compiler:
;; parse/discover `typelisp.pkg`, emit assembly for the manifest entry, and
;; produce the package artifact selected by manifest kind.
(import compiler_backend_program_facts as be_facts)
(import compiler_backend_state as be_state)
(import stdlib.iterator)
(import compiler_owned_view as owned_view)
(import stdlib.fs)

;; lint-allow: unused-import -- used only by cfg-gated code.
(import stdlib.arena)
(import compiler_cfg_core as cfg_core)
(import stdlib.byte_buf)
(import stdlib.crypto_sha256 as sha256)
(import user_config_core as user_config)
(import stdlib.io)
(import stdlib.process)
(import stdlib.string)
(import stdlib.text_buf)
(import stdlib.str_cat_runtime as str_cat)
(import stdlib.hashmap)
(import stdlib.vector)
(import compiler_builtin_ids as cbi)
(import (hashmap.hashmap String i64) as build_string_i64_map)
(import (vector.vector String) as cli_svec)
(import cli_option_core as cli_option)
(import tli_cli_core as tli_cli)
(import compiler_target_cfg_core as target_cfg)
(import build_run_core)
(import native_link_facts as nlf)
(import native_link_lower as native_lower)
(import native_link_classify as link_classify)
(import native_link_manifest_types as native_types)
(import external_link_plan_windows as win_plan)
(import linker_input_file as link_input)
(import linker_pe_input as pe_input)
(import build_artifact_generation as gen)
(import build_artifact_transaction as txn)
(import build_package_generation as pg)
(import stdlib.fs_rooted as rooted)
(import compiler_ast_types as ast)
(import compiler_load as load)
(import compiler_symbols as csym)
(import compiler_intern as ci)
(import compiler_ir_types as ir)
(import compiler_lower as lower)
(cfg
  (any compiler-surface-producer compiler-build-identity embedded-stdlib-tlci)
  (import compiler_opt_level as opt_level))
(cfg
  (any compiler-surface-producer compiler-build-identity embedded-stdlib-tlci)
  (import compiler_abi))
(cfg
  (any compiler-surface-producer compiler-build-identity embedded-stdlib-tlci)
  (import compiler_ffi_abi as ffi_abi))
(cfg
  (any compiler-surface-producer compiler-build-identity embedded-stdlib-tlci)
  (import compiler_ffi_abi_return_provenance as ffi_prov))
(cfg
  (any compiler-surface-producer compiler-build-identity embedded-stdlib-tlci)
  (import compiler_pointer_proof_input as pointer_proof))
(cfg
  (any compiler-surface-producer compiler-build-identity embedded-stdlib-tlci)
  (import ffi_header_core as ffi_header))
(import doc_test)
(import test_cli_core)
(import compiler_source_overlay as source_overlay)
(import package_source_core)
(import package_cache_core)
(import package_cache_transaction as cache_tx)
(import stdlib.fs_rooted as rooted)
(import package_cache_inventory as cache_inventory)
(import git_checkout_inventory_core as inventory_codec)
(import package_lock_core)
(import (vector.vector package_lock_core.PackageLockEntry core) as package_lock_entry_vec)
(import compiler_diagnostic)
(import compiler_parse_core)
(import compiler_driver_core)
(import native_link_manifest_profiles as native_profiles)
(import compiler_dependency_tlci)
(import tlci_core as tlci)
(import compiler_tlci_native_producer)
(cfg
  (any compiler-surface-producer compiler-build-identity embedded-stdlib-tlci)
  (import compiler_tli_types as tli))
(cfg
  (any compiler-surface-producer compiler-build-identity embedded-stdlib-tlci)
  (import compiler_tli_codec as tli_codec))
(cfg
  (any compiler-surface-producer compiler-build-identity embedded-stdlib-tlci)
  (import compiler_specialize as spec))
(cfg
  (any compiler-surface-producer compiler-build-identity embedded-stdlib-tlci)
  (import compiler_tli_compact_ir as compact_ir))
(import compiler_tli_extract as tli_extract)
(import (vector.vector tli_extract.TliPartitionMember core) as partition_members)
(cfg
  (any compiler-surface-producer compiler-build-identity embedded-stdlib-tlci)
  (import compiler_typecheck_api as tc_api))
(import compiler_typecheck_core as tc_core)
(import sym_i64_env)

;; The package-build parser's result. `Source` only records that a source-file
;; argument was seen: `build` sends source files to `build-cli-config-from`,
;; and `run` rejects a source that follows run options.
(defenum BuildConfig
  (Source)
  (Package String bool cli_option.CliCompileOptions))

(defenum ResultBuildConfig
  (:must-use)
  (Ok BuildConfig)
  (Err String))

(defenum BuildCliConfig
  (Config
    String
    load.ResolvedCompilerConfig
    String
    bool
    build_run_core.SourceToolNativeLink
    cli_option.CompilerInvocationPaths))

(defenum ResultBuildCliConfig
  (:must-use)
  (Ok BuildCliConfig)
  (Err String))

(defenum BuildPackageFailure
  (FetchedManifestFailure
    String
    (Box compiler_diagnostic.CompilerDiagnostic)
    String)
  (ManifestFailure (Box compiler_diagnostic.CompilerDiagnostic))
  (DependencyManifestFailure
    String
    (Box compiler_diagnostic.CompilerDiagnostic))
  (PackageFailure (Box compiler_diagnostic.CompilerDiagnostic))
  (CacheFailure (Box compiler_diagnostic.CompilerDiagnostic))
  (OperationalFailure String))

(defenum ResultBuildPackageString
  (:must-use)
  (Ok String)
  (Err BuildPackageFailure))

(defenum ResultBuildPackageLockEntry
  (:must-use)
  (Ok package_lock_core.PackageLockEntry)
  (Err BuildPackageFailure))

(defenum ResultBuildManifest
  (:must-use)
  (Ok load.CompilerPkgManifest)
  (Err BuildPackageFailure))

(defstruct BuildPackageCompileContext
  (root-compiler bool)
  (error String))

(defenum BuildPackageSourceProvenance
  (Local)
  ;; Declared alias, locked physical checkout root, optional subdir, and its event redaction policy.
  (Fetched String String String events.CacheRemote))

(defstruct BuildPackageGraphNode
  (manifest-path String)
  (manifest load.CompilerPkgManifest)
  (provenance BuildPackageSourceProvenance)
  ;; False for a node that only test-only aliases request. Such a node may be
  ;; built for the root's validation subphases but never enters production
  ;; catalogs or link inputs.
  (production bool))

;; How a graph node validates its test material (inline tests and doctests)
;; while `build` emits it.
(defenum BuildPackageValidation
  ;; The command root checks test material against its resolved
  ;; test-validation view.
  (ValidateRoot load.CompilerPkgDeps)
  ;; An acquired library checks test material against its production view.
  ;; Its test-only declarations belong to its own validation as a command
  ;; root, so a library that declares any skips that check here.
  (ValidateAcquired))

(defstruct BuildPackageArtifactPaths
  (runtime String)
  ;; Empty for executable packages.
  (tli String)
  ;; Optional for library packages (emitted only when macros or SPMD callables exist).
  (tlci String))

(defstruct BuildPackageStagePaths
  (dir String)
  (asm String)
  (obj String)
  (artifact String)
  (fingerprint String)
  (tli String)
  (tlci String)
  ;; A library's lint stamp, or none for a runtime artifact.
  (lint String)
  (c-header String)
  (c-manifest String))

(defenum ResultBuildPackageStagePaths
  (:must-use)
  (Ok BuildPackageStagePaths)
  (Err String))

(defenum ResultBuildPackageFileContent
  (:must-use)
  (Ok i64 String)
  (Err String))

(defstruct BuildPackageRuntimeV5Inputs
  (canonical String)
  (sidecar String))

(defenum ResultBuildPackageRuntimeV5Inputs
  (:must-use)
  (Ok BuildPackageRuntimeV5Inputs)
  (Err String))

(defstruct BuildPackageGraphNodeVec
  (slots (__tl_dyn-array BuildPackageGraphNode))
  (len i64))

(defstruct BuildPackageGraph
  (order BuildPackageGraphNodeVec))

(defstruct BuildPackageGraphState
  (seen build_string_i64_map.Map)
  (names build_string_i64_map.Map)
  (name-paths cli_svec.Vec)
  (stack cli_svec.Vec)
  (lock-entries package_lock_entry_vec.Vec)
  (has-remote bool)
  (check-names bool)
  (order BuildPackageGraphNodeVec))

(defenum ResultBuildPackageResolvedGraph
  (:must-use)
  (Ok load.CompilerPkgManifest BuildPackageGraph)
  (Err BuildPackageFailure))

(defenum ResultBuildPackageGraphState
  (:must-use)
  (Ok BuildPackageGraphState)
  (Err BuildPackageFailure))

(defenum ResultBuildPackageGraphNode
  (:must-use)
  (Ok BuildPackageGraphNode)
  (Err BuildPackageFailure))

(defstruct BuildGitDependency
  (remote String)
  (pin-kind String)
  (pin-value String)
  (subdir String))

(defstruct BuildResolvedGitDependency
  (dep-root String)
  (lock-entry package_lock_core.PackageLockEntry))

(defenum ResultBuildGitDependency
  (:must-use)
  (Ok BuildGitDependency)
  (Err BuildPackageFailure))

(defenum ResultBuildResolvedGitDependency
  (:must-use)
  (Ok BuildResolvedGitDependency)
  (Err BuildPackageFailure))

(defenum ResultBuildString
  (:must-use)
  (Ok String)
  (Err String))

(defenum BuildMaybeLockEntry
  (No)
  (Some package_lock_core.PackageLockEntry))

(defstruct BuildPackageLockState
  (path String)
  (entries package_lock_entry_vec.Vec)
  (has-lock bool)
  (snapshot package_lock_core.PackageEditSnapshot))

(defenum ResultBuildPackageLockState
  (:must-use)
  (Ok BuildPackageLockState)
  (Err BuildPackageFailure))

(defstruct BuildPackageWorkerConfig
  (manifest-path String)
  (tools native_tools.SourceToolBindings)
  (inputs load.CompilerPackageManifestInputs)
  (resolved load.ResolvedCompilerConfig)
  (graph-options cli_option.CliCompileOptions)
  (manifest load.CompilerPkgManifest)
  (dependency-context package_dep_core.PackageDepContext)
  ;; The artifact package's resolved lint value: `--worker-lint` fields and
  ;; alternating `--worker-lint-rule` ids and levels, empty when it has none.
  (lint-fields cli_svec.Vec)
  (lint-rules cli_svec.Vec))

(defenum ResultBuildPackageWorkerConfig
  (:must-use)
  (Ok BuildPackageWorkerConfig)
  (Err String))

;; A package artifact's resolved compiler configuration and, when it publishes
;; one, its configured lint (#7430). Each artifact package uses its own
;; resolved lint configuration: the root's carries the root-only CLI controls,
;; a dependency's does not. The dependency builds `lint`, `check`, `test` and
;; `run` request publish none.
(defenum BuildPackageNodeConfig
  (Unlinted load.ResolvedCompilerConfig)
  (Linted lint_config.ResolvedLintConfig))

(defenum ResultBuildPackageNodeConfig
  (:must-use)
  (Ok BuildPackageNodeConfig)
  (Err String))

(defstruct BuildPackageNodeParts
  (resolved load.ResolvedCompilerConfig)
  (lint check_cli_core.SelfhostCheckLint))

;: Split `node` into the compiler configuration and the lint its check
;: publishes under the started baseline `run` (or 0).
(define (build-package-node-parts [node : BuildPackageNodeConfig] [run : i64])
  (:cold) : BuildPackageNodeParts
  (match node
    [(Unlinted resolved)
      (BuildPackageNodeParts resolved check_cli_core.SelfhostCheckLint.Disabled)]
    [(Linted config)
      (BuildPackageNodeParts
        config.compiler
        (check_cli_core.SelfhostCheckLint.Enabled config.policy run))]))

(define (build-package-node-compiler [node : (& BuildPackageNodeConfig)])
  (:cold) : (& load.ResolvedCompilerConfig)
  (match node
    [(Unlinted resolved) resolved]
    [(Linted config) (& config.compiler)]))

;: The lint configuration `typelisp lint` resolves for the package at
;: `manifest-path`, bound to the invocation directory and path remap.
(define (build-package-lint-config
  [manifest : (& load.CompilerPkgManifest)]
  [manifest-path : (& str)]
  [compiler : load.ResolvedCompilerConfig]
  [paths : (& cli_option.CompilerInvocationPaths)]
  [root : bool])
  (:cold) : BuildPackageNodeConfig
  (let
    [flags : lint_config.LintCompatibility (lint_config.lint-compatibility)]
    (Linted
      (lint_config.resolve-lint-config
        (& manifest.settings)
        compiler
        (string.copy (& manifest.name))
        (string.copy manifest-path)
        ""
        (& paths.cwd)
        (& paths.debug-path-remap)
        root
        (& flags)))))

(define (build-package-lint-level-name [level : (& lint_core.LintLevel)])
  (:cold) : String
  (match level
    [(Allow) "allow"]
    [(Warn) "warn"]
    [(Deny) "deny"]
    [(Forbid) "forbid"]))

;: A dependency artifact's configuration: its lint is its own package's,
;: without the root-only CLI controls, or none for `lint` and `check`. A
;: fetched checkout's baseline is read-only: `generate` reads the baseline it
;: holds as `check` does, or none when it holds none.
(define (build-package-dependency-node
  [artifact-lint : bool]
  [manifest : (& load.CompilerPkgManifest)]
  [manifest-path : (& str)]
  [compiler : load.ResolvedCompilerConfig]
  [options : (& cli_option.CliCompileOptions)]
  [provenance : (& BuildPackageSourceProvenance)])
  (:cold) : BuildPackageNodeConfig
  (unless artifact-lint (return (Unlinted compiler)))
  (match (build-package-lint-config
    manifest
    manifest-path
    compiler
    (& options.paths)
    false)
    [(Linted config)
      (let
        [out : lint_config.ResolvedLintConfig config]
        (match provenance
          [(Fetched _ _ _ _)
            (match out.baseline.mode
              [(Generate)
                (set!
                  out.baseline.mode
                  (if (build-package-file-regular? (& out.baseline.bound-path))
                    lint_schema.BaselineMode.Check
                    lint_schema.BaselineMode.Disabled))]
              [_ unit])]
          [(Local) unit])
        (Linted out))]
    [(Unlinted compiler) (Unlinted compiler)]))

;: The rule decisions of `config` that differ from the registry defaults.
(define (build-package-lint-configured-rules
  [config : (& lint_config.ResolvedLintConfig)])
  (:cold) : cli_svec.Vec
  (let
    [out : cli_svec.Vec (cli_svec.new)]
    (for [index (iterator.range 0 config.policy.decisions.len)]
      (match (array-ref config.policy.decisions.slots index).layer
        [(Builtin) unit]
        [_
          (cli_svec.push-ref!
            (&mut out)
            (string.copy
              (& (array-ref config.policy.decisions.slots index).rule-id)))
          (cli_svec.push-ref!
            (&mut out)
            (build-package-lint-level-name
              (& (array-ref config.policy.decisions.slots index).level)))]))
    out))

;: The lint inputs a library archive's stored warnings depend on: the rule
;: levels its check publishes under and its baseline's mode, path and bytes.
(define (build-package-lint-identity [node : (& BuildPackageNodeConfig)])
  (:cold) : String
  (match node
    [(Unlinted _) ""]
    [(Linted config)
      (let
        [rules : cli_svec.Vec (build-package-lint-configured-rules config)]
        (str_cat.str-cat
          (pg.field "rules" (pg.rows "item" (& rules)))
          (pg.field
            "baseline-mode"
            (lint_schema.baseline-mode-name (& config.baseline.mode)))
          (pg.field
            "baseline-path"
            (string.copy (& config.baseline.bound-path)))
          (pg.field
            "baseline-sha256"
            (if (string.eq (& config.baseline.bound-path) "")
              ""
              (match (load.compiler-load-try-read-file-text
                (& config.baseline.bound-path))
                [(OkIoString text) (pg.digest (& text))]
                [(ErrIoString _) "unreadable"])))))]))

;: The worker flags carrying `lint`, the artifact package's resolved value.
(define (build-package-worker-append-lint
  [args : process.ProcessStringList]
  [node : (& BuildPackageNodeConfig)])
  (:cold) : process.ProcessStringList
  (match node
    [(Unlinted _) args]
    [(Linted config)
      (let
        [out : process.ProcessStringList
          (build_run_core.source-tool-args-append args "--worker-lint")]
        [fields : cli_svec.Vec (cli_svec.new)]
        [rules : cli_svec.Vec (build-package-lint-configured-rules config)]
        (cli_svec.push-ref! (&mut fields) (string.copy (& config.package)))
        (cli_svec.push-ref! (&mut fields) (string.copy (& config.manifest)))
        (cli_svec.push-ref! (&mut fields) (string.copy (& config.remap.from)))
        (cli_svec.push-ref! (&mut fields) (string.copy (& config.remap.to)))
        (cli_svec.push-ref!
          (&mut fields)
          (lint_schema.baseline-mode-name (& config.baseline.mode)))
        (cli_svec.push-ref!
          (&mut fields)
          (string.copy (& config.baseline.logical)))
        (cli_svec.push-ref!
          (&mut fields)
          (string.copy (& config.baseline.bound-path)))
        (cli_svec.push-ref!
          (&mut fields)
          (string.copy (& config.baseline.remapped-path)))
        (for [index (iterator.range 0 (cli_svec.len (& fields)))]
          (set!
            out
            (build_run_core.source-tool-args-append
              out
              (& (cli_svec.get (& fields) index "")))))
        (for [index (iterator.range 0 (/ (cli_svec.len (& rules)) 2))]
          (set!
            out
            (build_run_core.source-tool-args-append out "--worker-lint-rule"))
          (set!
            out
            (build_run_core.source-tool-args-append
              out
              (& (cli_svec.get (& rules) (* index 2) ""))))
          (set!
            out
            (build_run_core.source-tool-args-append
              out
              (& (cli_svec.get (& rules) (+ (* index 2) 1) "")))))
        out)]))

(define (build-package-lint-worker-origin)
  (:cold) : lint_policy.LintPolicyOrigin
  (lint_policy.lint-policy-origin "worker" "artifact package lint"))

;: Rebuild the resolved lint value a package worker received: `fields` are
;: the `--worker-lint` values and `rules` alternate rule ids and levels.
(define (build-package-worker-node
  [compiler : load.ResolvedCompilerConfig]
  [fields : (& cli_svec.Vec)]
  [rules : (& cli_svec.Vec)])
  (:cold) : ResultBuildPackageNodeConfig
  (when (= (cli_svec.len fields) 0) (return (Ok (Unlinted compiler))))
  (let
    [count : i64 (/ (cli_svec.len rules) 2)]
    [assignments : lint_policy.LintPolicyAssignments
      (lint_policy.LintPolicyAssignments
        (__tl_make-array lint_policy.LintPolicyAssignment count)
        0)]
    [mode-name : String (cli_svec.get fields 4 "")]
    [mode : lint_schema.BaselineMode
      (cond
        [(string.eq (& mode-name) "disabled") lint_schema.BaselineMode.Disabled]
        [(string.eq (& mode-name) "check") lint_schema.BaselineMode.Check]
        [(string.eq (& mode-name) "ratchet") lint_schema.BaselineMode.Ratchet]
        [(string.eq (& mode-name) "generate") lint_schema.BaselineMode.Generate]
        [else (return (Err "build: invalid worker lint baseline mode"))])]
    (for [index (iterator.range 0 count)]
      (let
        [level-name : String (cli_svec.get rules (+ (* index 2) 1) "")]
        [level : lint_core.LintLevel
          (cond
            [(string.eq (& level-name) "allow") lint_core.LintLevel.Allow]
            [(string.eq (& level-name) "warn") lint_core.LintLevel.Warn]
            [(string.eq (& level-name) "deny") lint_core.LintLevel.Deny]
            [(string.eq (& level-name) "forbid") lint_core.LintLevel.Forbid]
            [else (return (Err "build: invalid worker lint level"))])]
        (set!
          (array-ref assignments.slots index)
          (lint_policy.LintPolicyAssignment
            (lint_policy.LintPolicySubject.Rule
              (cli_svec.get rules (* index 2) ""))
            level
            lint_policy.LintPolicyLayer.Project
            lint_policy.LintPolicyAssignmentMode.Exact
            true
            (build-package-lint-worker-origin)))
        (+= assignments.len 1)))
    (Ok
      (Linted
        (lint_config.ResolvedLintConfig
          compiler
          (cli_svec.get fields 0 "")
          (cli_svec.get fields 1 "")
          ""
          (ir.CompilerDebugPathRemap
            (cli_svec.get fields 2 "")
            (cli_svec.get fields 3 ""))
          (build-package-lint-worker-origin)
          (lint_policy.lint-policy-resolve
            (lint_policy.lint-policy-groups-empty)
            assignments)
          (lint_config.BaselineBinding
            mode
            (cli_svec.get fields 5 "")
            (cli_svec.get fields 6 "")
            (cli_svec.get fields 7 "")
            (build-package-lint-worker-origin)
            (build-package-lint-worker-origin))
          false
          (build-package-lint-worker-origin)
          (lint_config_errors.new))))))

(defstruct BuildPackageGraphWorker
  (:cleanup cleanup-build-package-graph-worker)
  (node BuildPackageGraphNode)
  (options cli_option.CliCompileOptions)
  (artifact-lint bool)
  (expected String)
  (child process.ProcessChild (:owned)))

(defenum ResultBuildPackageGraphWorker
  (:cleanup cleanup-result-build-package-graph-worker)
  (:must-use)
  (Ok BuildPackageGraphWorker (:owned))
  (Err BuildPackageFailure))

(defenum BuildPackageGraphWorkerList
  (:cleanup cleanup-build-package-graph-worker-list)
  (Empty)
  (More
    BuildPackageGraphWorker
    (:owned)
    (Box BuildPackageGraphWorkerList)
    (:cleanup cleanup-build-package-graph-worker-list-tail)))

(define (cleanup-build-package-graph-worker-list-tail
  [tail : (Box BuildPackageGraphWorkerList)])
  (:cold) : unit
  (cleanup-build-package-graph-worker-list (deref tail)))

(defstruct BuildPackageSchedulePass
  (:cleanup cleanup-build-package-schedule-pass)
  (scheduled build_string_i64_map.Map)
  (workers BuildPackageGraphWorkerList (:owned)))

(defenum ResultBuildPackageSchedulePass
  (:cleanup cleanup-result-build-package-schedule-pass)
  (:must-use)
  (Ok BuildPackageSchedulePass (:owned))
  (Err BuildPackageFailure))

(defenum ResultBuildPackageWait
  (:must-use)
  (Ok build_string_i64_map.Map)
  (Err i64))

(define build-status-ok : i64
  0)
(define build-status-already-exists : i64
  17)

(define (build-string-index-map-put
  [map : build_string_i64_map.Map]
  [key : String]
  [value : i64])
  (:cold) : build_string_i64_map.Map
  (let
    [out : build_string_i64_map.Map map]
    (build_string_i64_map.insert-ref! (&mut out) key value)
    out))

(define (build-string-index-map-put!
  [map : (&mut map build_string_i64_map.Map)]
  [key : String]
  [value : i64])
  (:cold) : unit
  (build_string_i64_map.insert-ref! map key value))

(define (build-invalid-manifest-message
  [diag : compiler_diagnostic.CompilerDiagnostic])
  (:cold) : String
  (str_cat.str-cat
    "invalid package manifest: "
    (load.compiler-load-render-manifest-diagnostic diag)))

(define (build-package-failure
  [kind : compiler_diagnostic.CompilerPackageKind]
  [path : String]
  [message : String])
  (:cold) : BuildPackageFailure
  (build-package-failure-at kind path (ast.ast-source-span 1 1 1 1) message))

(define (build-package-failure-at
  [kind : compiler_diagnostic.CompilerPackageKind]
  [path : String]
  [span : ast.AstSourceSpan]
  [message : String])
  (:cold) : BuildPackageFailure
  (let
    [cache?
      (match kind
        [(or (CacheAdmission) (CacheIntegrity)) true]
        [_ false])]
    [diag
      (box
        (compiler_diagnostic.compiler-diagnostic-package
          kind
          (compiler_diagnostic.compiler-diagnostic-simple
            path
            (ast.ast-source-span-start-line span)
            (ast.ast-source-span-start-col span)
            message)))]
    (if cache?
      (CacheFailure diag)
      (PackageFailure diag))))

(define (build-package-render-failure [failure : BuildPackageFailure])
  (:cold) : String
  (match failure
    [(FetchedManifestFailure alias diag source)
      (build_run_core.source-tool-dependency-error
        (& alias)
        (str_cat.str-cat
          "invalid package manifest: "
          (compiler_diagnostic.compiler-diagnostic-render-source
            (deref diag)
            source)))]
    [(ManifestFailure diag) (build-invalid-manifest-message (deref diag))]
    [(DependencyManifestFailure alias diag)
      (build_run_core.source-tool-dependency-error
        (& alias)
        (build-invalid-manifest-message (deref diag)))]
    [(or (PackageFailure diag) (CacheFailure diag))
      (compiler_diagnostic.compiler-diagnostic-render-tool-source
        (& (deref diag)))]
    [(OperationalFailure message) message]))

;; Cache paths are display labels. Only the authenticated manifest has
;; source bytes. Never resolve these labels against the caller's directory.
(define (build-package-cache-emit!
  [diag : (& compiler_diagnostic.CompilerDiagnostic)]
  [source : compiler_diagnostic.CompilerDiagnosticSource])
  (:cold) : unit
  (let
    [sources (compiler_diagnostic.compiler-diagnostic-sources-new)]
    [_
      (compiler_diagnostic.compiler-diagnostic-sources-add!
        (&mut sources)
        (compiler_diagnostic.compiler-diagnostic-path diag)
        source)]
    (compiler_diagnostic.compiler-diagnostic-emit-from!
      diag
      ""
      (&mut sources)
      (lambda ([_path : (& callback-path str)]) : compiler_diagnostic.CompilerDiagnosticSource
        (compiler_diagnostic.compiler-diagnostic-source-unavailable))
      compiler_diagnostic.diagnostic-identity-path)))

(define (build-package-print-failure [failure : BuildPackageFailure])
  (:cold) : unit
  (if (events.machine?)
    (match failure
      [(FetchedManifestFailure _ diag source)
        (build-package-cache-emit!
          (& (deref diag))
          (compiler_diagnostic.compiler-diagnostic-source-index source))]
      [(CacheFailure diag)
        (build-package-cache-emit!
          (& (deref diag))
          (compiler_diagnostic.compiler-diagnostic-source-unavailable))]
      [(or (ManifestFailure diag) (DependencyManifestFailure _ diag)
           (PackageFailure diag))
        (compiler_driver_core.compiler-driver-emit-diagnostic! (& (deref diag)))]
      [(OperationalFailure message) (events.report-error message)])
    (io.print-error (build-package-render-failure failure))))

(define (build-backend-mode-name [mode : be_state.CompilerBackendMode])
  (:cold) : String
  (match mode
    [(Scalar) "scalar"]
    [(Sse2) "sse2"]
    [(Avx2) "avx2"]
    [(Avx512) "avx512"]))

(define (build-config-from [idx : i64] [count : i64])
  (:cold) : ResultBuildConfig
  (let
    [args : cli_option.CliArgs
      (cli_option.cli-args
        "build"
        (build_run_core.build-package-cli-options)
        idx
        count)]
    [has-source : bool false]
    [has-output : bool false]
    [manifest : String ""]
    [has-manifest : bool false]
    [options : cli_option.CliCompileOptions (cli_option.cli-compile-options)]
    (while (cli_option.cli-args-next! (&mut args))
      (cond
        [(tli_cli.tli-sysroot-option! (&mut options.paths.sysroot) (&mut args))
          unit]
        [(cli_option.cli-package-option! (&mut options) (&mut args)) unit]
        [(cli_option.cli-compile-option! (&mut options) (&mut args)) unit]
        [(cli_option.cli-toolchain-profile-option! (&mut options) (&mut args))
          unit]
        [(string.eq args.name "-o")
          (if has-output
            (cli_option.cli-args-fail!
              (&mut args)
              "build: -o was provided more than once")
            (set! has-output true))]
        [(string.eq args.name "--manifest-path")
          (if has-manifest
            (cli_option.cli-args-fail!
              (&mut args)
              "build: --manifest-path was provided more than once")
            (begin
              (set! manifest (cli_option.cli-args-value (& args)))
              (set! has-manifest true)))]
        [(cli_option.cli-flag? args.arg)
          (cli_option.cli-args-fail-arg! (&mut args) "build: unknown flag ")]
        [has-source
          (cli_option.cli-args-fail!
            (&mut args)
            "build: accepts only one source file")]
        [else (set! has-source true)]))
    (compiler_driver_core.compiler-driver-use-error-limit!
      options.paths.max-errors)
    (compiler_driver_core.compiler-driver-use-comptime-fuel!
      options.paths.comptime-fuel)
    (cond
      [args.failed (Err args.error)]
      [(and has-source has-manifest)
        (Err "build: cannot combine a source file with --manifest-path")]
      [has-source (Ok (Source))]
      [has-output (Err "build: -o requires a source file argument")]
      [else (Ok (Package manifest has-manifest options))])))

(define (build-package-worker-windows-manifest-add!
  [manifest : (&mut load.CompilerPkgWindowsManifest)]
  [args : (&mut cli_option.CliArgs)]
  [field : (& str)]
  [value : String]) : unit
  (cond
    [(string.eq field "manifest")
      (cond
        [(string.eq (& value) "none")
          (set! (deref manifest) (load.compiler-pkg-windows-manifest-none))]
        [(string.eq (& value) "default")
          (set! (deref manifest) (load.compiler-pkg-windows-manifest-default))]
        [else
          (cli_option.cli-args-fail!
            args
            "build: invalid worker windows-manifest value")])]
    [(string.eq field "manifest-file")
      (set! (deref manifest) (load.compiler-pkg-windows-manifest-file value))]
    [(string.eq field "manifest-structured")
      (let
        [sep (string.index-of-byte (& value) 0 (cast 58 : u8))]
        (if (< sep 0)
          (cli_option.cli-args-fail!
            args
            "build: invalid worker windows-manifest structured value")
          (let
            [level-name (string.substring (& value) 0 sep)]
            [cp-name
              (string.substring
                (& value)
                (+ sep 1)
                (string.string-length (& value)))]
            [code
              (load.compiler-pkg-windows-execution-level-code (& level-name))]
            (cond
              [(< code 0)
                (cli_option.cli-args-fail!
                  args
                  "build: invalid worker windows-manifest execution level")]
              [(string.eq (& cp-name) "utf-8")
                (set!
                  (deref manifest)
                  (load.compiler-pkg-windows-manifest-structured
                    (load.compiler-pkg-windows-execution-level-from-code code)
                    true))]
              [(string.eq (& cp-name) "none")
                (set!
                  (deref manifest)
                  (load.compiler-pkg-windows-manifest-structured
                    (load.compiler-pkg-windows-execution-level-from-code code)
                    false))]
              [else
                (cli_option.cli-args-fail!
                  args
                  "build: invalid worker windows-manifest active code page")]))))]
    [else (cli_option.cli-args-fail! args "build: invalid worker link field")]))

(define (build-package-worker-link-add!
  [set : (&mut load.CompilerPkgLinkSet)]
  [args : (&mut cli_option.CliArgs)]
  [field : String]
  [value : String]) : unit
  (cond
    [(string.eq field "lib")
      (fs.string-vector-push! (&mut set.libraries) value)]
    [(string.eq field "search")
      (fs.string-vector-push! (&mut set.search-paths) value)]
    [(string.eq field "arg") (fs.string-vector-push! (&mut set.args) value)]
    [else (cli_option.cli-args-fail! args "build: invalid worker link field")]))

;; Parse the private `--package-worker` / `--package-doctest-worker` protocol.
(define (build-package-worker-origin
  [args : (& cli_option.CliArgs)]
  [index : i64]) : load.ResultResolvedCompilerOrigin
  (load.resolved-compiler-origin-from-reason
    (& (cli_option.cli-args-value-at args index))))

(define (build-package-worker-config-from [idx : i64] [count : i64])
  (:cold) : ResultBuildPackageWorkerConfig
  (let
    [args : cli_option.CliArgs
      (cli_option.cli-args
        "build"
        (str_cat.str-cat
          "--cfg <name> --stdlib-root <dir> --max-errors <n> --comptime-fuel <n> --target <target> --opt-level <0|1|2|s> -Os
           --debug|-g|--backtrace --manifest-path <file> --backend-mode <mode>
            --locked --update-lock --resolved-dep <alias> <path> <context> <targets> <remote> <subdir> --dependency-context <context>
            --package-metadata <name> <version> <kind> <entry> <digest>
            --package-link <scope> <field> <value> --worker-cache-remote <component> <public>
            --worker-tools <linker> <cc> <cwd> <as-origin> <link-origin> <cc-origin>
            --worker-tool-env <role> <name> <value> --worker-stdlib-env <root>
            --worker-toolchain-profile <id> <origin> <generation> <store>
            --worker-link-mode <mode>
            --worker-invocation <cwd> <stdlib> <exe> <remap> <temp> <lazy> <unified> <image> <verify> <force-source> <temp-origin> <lazy-origin> <image-origin> <program-origin> <git> <embedded-source-manifest> <package-policy>
            --worker-source-inventory <root> <digest> --worker-lock-controls <fault> <pause> <has-release> <release> --worker-extra-tli <file> --worker-stdlib-root-spelling <dir> --worker-entry-boundary <dir> --worker-edit-input <manifest-size> <presence> <lock-size> --worker-manifest-input <path> <kind> <entry> <boundary> <size> --worker-config-origins <directory> <target> <backend> <opt> <debug> <profile> --worker-root-origin <origin> --worker-cfg-origin <origin> --worker-logical-root <root> --graph-cfg <name> --graph-stdlib-root <dir> --graph-debug --graph-source-stdlib --worker-sysroot-env <root> --worker-lint <package> <manifest> <remap-from> <remap-to> <mode> <logical> <bound> <remapped> --worker-lint-rule <rule> <level> "
          (cli_option.cli-package-options)
          (tli_cli.tli-sysroot-cli-options))
        idx
        count)]
    [manifest-path : String ""]
    [has-manifest : bool false]
    [graph-cfg-names : cli_svec.Vec (cli_svec.new)]
    [graph-roots : cli_svec.Vec (cli_svec.new)]
    [lint-fields : cli_svec.Vec (cli_svec.new)]
    [lint-rules : cli_svec.Vec (cli_svec.new)]
    [inputs : load.CompilerPackageManifestInputs
      (load.compiler-package-manifest-inputs-empty)]
    [extra-tli : cli_svec.Vec (cli_svec.new)]
    [stdlib-root-spellings : cli_svec.Vec (cli_svec.new)]
    [origins : load.ResolvedCompilerOrigins
      (load.ResolvedCompilerOrigins
        ""
        Builtin
        Builtin
        Builtin
        (worker_origins.new)
        (worker_origins.new)
        Builtin
        Builtin)]
    [has-origins : bool false]
    [logical-roots : cli_svec.Vec (cli_svec.new)]
    [graph-debug : bool false]
    [resolved-deps : load.CompilerPkgDepList (load.compiler-pkg-dep-list-empty)]
    [dependency-context : package_dep_core.PackageDepContext
      (package_dep_core.PackageDepContext.NormalContext)]
    [manifest : load.CompilerPkgManifest
      (load.CompilerPkgManifest
        ""
        ""
        (CompilerPkgKindLib)
        ""
        (load.compiler-pkg-deps-empty)
        (load.compiler-pkg-link-empty)
        (load.compiler-pkg-settings-empty)
        ""
        ""
        ""
        (load.compiler-pkg-unread-lock))]
    [has-metadata : bool false]
    [has-tools : bool false]
    [has-invocation : bool false]
    [tools : native_tools.SourceToolBindings (native_tools.empty-bindings)]
    [selected : native_tools.SelectionSource
      (native_tools.SelectionSource "" "" "" "")]
    [sysroot : cli_option.TliSysrootOptions
      (cli_option.TliSysrootOptions "" false "" "" "" "")]
    [options : cli_option.CliCompileOptions
      (cli_option.cli-compile-options-with-paths
        (cli_option.CompilerInvocationPaths
          ""
          ""
          ""
          ""
          ""
          false
          ""
          true
          false
          (cli_option.TliSysrootOptions "" false "" "" "" "")
          (cli_svec.new)
          false
          (cli_svec.new)
          false
          false
          false
          (cli_option.CompilerInvocationOrigins "" "" "" "")
          (package_cache_core.package-source-inputs-empty)
          (lock_controls.empty)
          (native_tools.empty)
          (pkg_policy.package-policy-default)
          compiler_diagnostic.compiler-error-budget-default
          compiler_diagnostic.compiler-comptime-fuel-default))]
    (when
      (= count (+ idx 1))
      (build_run_core.source-tool-read-worker-header!
        (&mut args)
        (& (cli_option.cli-argv idx))))
    (while (cli_option.cli-args-next! (&mut args))
      (cond
        [(tli_cli.tli-sysroot-option! (&mut sysroot) (&mut args)) unit]
        [(cli_option.cli-package-option! (&mut options) (&mut args)) unit]
        [(cli_option.cli-compile-option! (&mut options) (&mut args)) unit]
        [(build_run_core.source-tool-worker-manifest-input-option!
            (&mut inputs)
            (&mut args))
          unit]
        [(string.eq args.name "--worker-source-inventory")
          (match (package_cache_core.package-source-inputs-restore!
            (&mut options.paths.fetched-sources)
            (& (cli_option.cli-args-value-at (& args) 1))
            (& (cli_option.cli-args-value-at (& args) 2)))
            [(Ok _) unit]
            [(Err message) (cli_option.cli-args-fail! (&mut args) message)])]
        [(string.eq args.name "--worker-cache-remote")
          (let
            [component : String (cli_option.cli-args-value-at (& args) 1)]
            [public : String (cli_option.cli-args-value-at (& args) 2)]
            (events.set-cache-remote!
              (events.CacheRemote component (string.eq public "1"))))]
        [(string.eq args.name "--worker-lock-controls")
          (set!
            options.paths.lock-controls
            (lock_controls.PackageLockTestControls
              (cli_option.cli-args-value-at (& args) 1)
              (cli_option.cli-args-value-at (& args) 2)
              (if (string.eq (cli_option.cli-args-value-at (& args) 3) "1")
                (EnvSomeString (cli_option.cli-args-value-at (& args) 4))
                EnvNoString)))]
        [(string.eq args.name "--worker-extra-tli")
          (cli_svec.push-ref!
            (&mut extra-tli)
            (cli_option.cli-args-value (& args)))]
        [(string.eq args.name "--worker-stdlib-root-spelling")
          (cli_svec.push-ref!
            (&mut stdlib-root-spellings)
            (cli_option.cli-args-value (& args)))]
        [(string.eq args.name "--worker-config-origins")
          (set!
            origins.manifest-directory
            (cli_option.cli-args-value-at (& args) 1))
          (set! origins.target (try (build-package-worker-origin (& args) 2)))
          (set!
            origins.backend-mode
            (try (build-package-worker-origin (& args) 3)))
          (set!
            origins.opt-level
            (try (build-package-worker-origin (& args) 4)))
          (set! origins.debug (try (build-package-worker-origin (& args) 5)))
          (set! origins.profile (try (build-package-worker-origin (& args) 6)))
          (set! has-origins true)]
        [(string.eq args.name "--worker-root-origin")
          (worker_origins.push-ref!
            (&mut origins.stdlib-roots)
            (try (build-package-worker-origin (& args) 1)))]
        [(string.eq args.name "--worker-cfg-origin")
          (worker_origins.push-ref!
            (&mut origins.cfgs)
            (try (build-package-worker-origin (& args) 1)))]
        [(string.eq args.name "--worker-logical-root")
          (cli_svec.push-ref!
            (&mut logical-roots)
            (cli_option.cli-args-value (& args)))]
        [(string.eq args.name "--graph-cfg")
          (cli_svec.push-ref!
            (&mut graph-cfg-names)
            (cli_option.cli-args-value (& args)))]
        [(string.eq args.name "--graph-stdlib-root")
          (cli_svec.push-ref!
            (&mut graph-roots)
            (cli_option.cli-args-value (& args)))]
        [(string.eq args.name "--graph-debug") (set! graph-debug true)]
        [(string.eq args.name "--graph-source-stdlib")
          (set! options.paths.force-stdlib-source true)]
        [(string.eq args.name "--worker-lint")
          (for [index (iterator.range 1 9)]
            (cli_svec.push-ref!
              (&mut lint-fields)
              (cli_option.cli-args-value-at (& args) index)))]
        [(string.eq args.name "--worker-lint-rule")
          (cli_svec.push-ref!
            (&mut lint-rules)
            (cli_option.cli-args-value-at (& args) 1))
          (cli_svec.push-ref!
            (&mut lint-rules)
            (cli_option.cli-args-value-at (& args) 2))]
        [(string.eq args.name "--worker-sysroot-env")
          (set! sysroot.environment-root (cli_option.cli-args-value (& args)))]
        [(string.eq args.name "--manifest-path")
          (set! manifest-path (cli_option.cli-args-value (& args)))
          (set! has-manifest true)]
        [(string.eq args.name "--resolved-dep")
          (let
            [dep
              (load.CompilerPkgDep
                (cli_option.cli-args-value-at (& args) 1)
                (cli_option.cli-args-value-at (& args) 2)
                (cli_option.cli-args-value-at (& args) 6)
                (string.eq (& (cli_option.cli-args-value-at (& args) 5)) "1")
                (match (package_dep_core.package-dep-activation-from-names
                  (& (cli_option.cli-args-value-at (& args) 3))
                  (& (cli_option.cli-args-value-at (& args) 4)))
                  [(Ok activation) activation]
                  [(Err message)
                    (return
                      (Err
                        (str_cat.str-cat
                          "build: invalid worker dependency: "
                          message)))]))]
            (if (= inputs.items.len 0)
              (set!
                resolved-deps
                (load.compiler-pkg-dep-list-push (& resolved-deps) dep))
              (load.compiler-package-manifest-inputs-add-dep! (&mut inputs) dep)))]
        [(string.eq args.name "--dependency-context")
          (match (package_dep_core.package-dep-context-parse
            (& (cli_option.cli-args-value (& args))))
            [(Ok context) (set! dependency-context context)]
            [(Err message)
              (return
                (Err (str_cat.str-cat "build: invalid worker option: " message)))])]
        [(string.eq args.name "--worker-edit-input")
          (set!
            manifest.source-text
            (try
              (build_run_core.source-tool-read-worker-manifest
                (& (cli_option.cli-args-value-at (& args) 1)))))
          (let
            [presence : String (cli_option.cli-args-value-at (& args) 2)]
            (unless
              (or
                (string.eq (& presence) "present")
                (string.eq (& presence) "absent"))
              (return (Err "build: invalid worker lock presence")))
            (set!
              manifest.lock-input
              (Ok
                (package_lock_core.PackageLockSnapshot
                  ""
                  (try
                    (build_run_core.source-tool-read-worker-manifest
                      (& (cli_option.cli-args-value-at (& args) 3))))
                  (string.eq (& presence) "present")))))]
        [(string.eq args.name "--worker-entry-boundary")
          (set!
            manifest.entry-boundary
            (cli_option.cli-args-value-at (& args) 1))]
        [(string.eq args.name "--package-metadata")
          (set! manifest.name (cli_option.cli-args-value-at (& args) 1))
          (set! manifest.version (cli_option.cli-args-value-at (& args) 2))
          (let
            [kind : String (cli_option.cli-args-value-at (& args) 3)]
            (cond
              [(string.eq kind "bin") (set! manifest.kind CompilerPkgKindBin)]
              [(string.eq kind "lib") (set! manifest.kind CompilerPkgKindLib)]
              [else
                (cli_option.cli-args-fail!
                  (&mut args)
                  "build: invalid worker package kind")]))
          (set! manifest.entry (cli_option.cli-args-value-at (& args) 4))
          (set!
            manifest.source-digest
            (cli_option.cli-args-value-at (& args) 5))
          (set! has-metadata true)]
        [(string.eq args.name "--worker-invocation")
          (set! options.paths.cwd (cli_option.cli-args-value-at (& args) 1))
          (set!
            options.paths.stdlib-fallback
            (cli_option.cli-args-value-at (& args) 2))
          (set!
            options.paths.executable
            (cli_option.cli-args-value-at (& args) 3))
          (set!
            options.paths.debug-path-remap
            (cli_option.cli-args-value-at (& args) 4))
          (set!
            options.paths.temp-root
            (cli_option.cli-args-value-at (& args) 5))
          (set!
            options.paths.lazy-imports
            (string.eq (cli_option.cli-args-value-at (& args) 6) "1"))
          (set!
            options.paths.unified-worker
            (string.eq (cli_option.cli-args-value-at (& args) 7) "1"))
          (set! sysroot.image-path (cli_option.cli-args-value-at (& args) 8))
          (set!
            options.paths.verify-dependency-tlci
            (string.eq (cli_option.cli-args-value-at (& args) 9) "1"))
          (set!
            options.paths.force-dependency-source
            (string.eq (cli_option.cli-args-value-at (& args) 10) "1"))
          (set!
            options.paths.origins
            (cli_option.CompilerInvocationOrigins
              (cli_option.cli-args-value-at (& args) 11)
              (cli_option.cli-args-value-at (& args) 12)
              (cli_option.cli-args-value-at (& args) 13)
              (cli_option.cli-args-value-at (& args) 14)))
          (set!
            options.paths.native-tools.git
            (cli_option.cli-args-value-at (& args) 15))
          (set!
            options.paths.embedded-stdlib-source-manifest
            (cli_option.cli-args-value-at (& args) 16))
          (match (pkg_policy.package-policy-parse
            (& (cli_option.cli-args-value-at (& args) 17)))
            [(Ok policy) (set! options.paths.package-policy policy)]
            [(Err message) (cli_option.cli-args-fail! (&mut args) message)])
          (set! has-invocation true)]
        [(string.eq args.name "--worker-tools")
          (set!
            tools
            (native_tools.SourceToolBindings
              (process.command
                (cli_option.cli-args-value-at (& args) 1)
                (process.args-empty))
              (process.command
                (cli_option.cli-args-value-at (& args) 2)
                (process.args-empty))
              (cli_option.cli-args-value-at (& args) 3)
              (native_tools.SourceToolOrigins
                (cli_option.cli-args-value-at (& args) 4)
                (cli_option.cli-args-value-at (& args) 5)
                (cli_option.cli-args-value-at (& args) 6))
              (native_tools.NoProfileSelected)
              (native_tools.clone-link-mode
                (& options.paths.native-tools.link-mode))))
          (set! has-tools true)]
        [(string.eq args.name "--worker-link-mode")
          (match (native_tools.link-mode-parse
            (& (cli_option.cli-args-value (& args))))
            [(native_tools.OkLinkMode mode)
              (native_tools.set-link-mode!
                (&mut options.paths.native-tools)
                (native_tools.clone-link-mode (& mode)))
              (set! tools.link-mode mode)]
            [(native_tools.ErrLinkMode why)
              (cli_option.cli-args-fail! (&mut args) why)])]
        [(string.eq args.name "--worker-toolchain-profile")
          (set!
            selected
            (native_tools.SelectionSource
              (cli_option.cli-args-value-at (& args) 1)
              (cli_option.cli-args-value-at (& args) 2)
              (cli_option.cli-args-value-at (& args) 3)
              (cli_option.cli-args-value-at (& args) 4)))]
        [(string.eq args.name "--worker-tool-env")
          (set!
            tools
            (try
              (build_run_core.source-tool-worker-add-env
                tools
                (& (cli_option.cli-args-value-at (& args) 1))
                (cli_option.cli-args-value-at (& args) 2)
                (cli_option.cli-args-value-at (& args) 3))))]
        [(string.eq args.name "--worker-stdlib-env")
          (set!
            sysroot.environment-stdlib-root
            (cli_option.cli-args-value (& args)))]
        [(string.eq args.name "--package-link")
          (let
            [scope : String (cli_option.cli-args-value-at (& args) 1)]
            [field : String (cli_option.cli-args-value-at (& args) 2)]
            [value : String (cli_option.cli-args-value-at (& args) 3)]
            (cond
              [(string.eq scope "all")
                (build-package-worker-link-add!
                  (&mut manifest.link.all)
                  (&mut args)
                  field
                  value)]
              [(string.eq scope "linux")
                (build-package-worker-link-add!
                  (&mut manifest.link.linux)
                  (&mut args)
                  field
                  value)]
              [(string.eq scope "windows")
                (cond
                  [(string.eq (& field) "res")
                    (fs.string-vector-push!
                      (&mut manifest.link.windows-resources)
                      value)]
                  [(or
                      (string.eq (& field) "manifest")
                      (string.eq (& field) "manifest-file")
                      (string.eq (& field) "manifest-structured"))
                    (build-package-worker-windows-manifest-add!
                      (&mut manifest.link.windows-manifest)
                      (&mut args)
                      (& field)
                      value)]
                  [else
                    (build-package-worker-link-add!
                      (&mut manifest.link.windows)
                      (&mut args)
                      field
                      value)])]
              [else
                (cli_option.cli-args-fail!
                  (&mut args)
                  "build: invalid worker link scope")]))]
        [(cli_option.cli-flag? args.arg)
          (cli_option.cli-args-fail-arg!
            (&mut args)
            "build: unknown package worker flag ")]
        [else
          (cli_option.cli-args-fail-arg!
            (&mut args)
            "build: unexpected package worker argument ")]))
    (cli_option.cli-option-validate-target-cfg! (&mut args) (& options) true)
    (compiler_driver_core.compiler-driver-use-error-limit!
      options.paths.max-errors)
    (compiler_driver_core.compiler-driver-use-comptime-fuel!
      options.paths.comptime-fuel)
    (cond
      [args.failed (Err args.error)]
      [(not has-manifest)
        (Err "build: --package-worker requires --manifest-path")]
      [(not has-metadata)
        (Err "build: package worker requires --package-metadata")]
      [else
        (unless
          has-invocation
          (set! options.paths (cli_option.compiler-invocation-paths))
          (set!
            sysroot.environment-root
            (string.copy (& options.paths.sysroot.environment-root)))
          (set!
            sysroot.environment-stdlib-root
            (string.copy (& options.paths.sysroot.environment-stdlib-root)))
          (set!
            sysroot.image-path
            (string.copy (& options.paths.sysroot.image-path))))
        (set! sysroot.directory (string.copy (& options.paths.cwd)))
        (when
          has-tools
          (match options.target
            [(Linux) (set! options.paths.native-tools.linux tools)]
            [(Windows) (set! options.paths.native-tools.windows tools)]))
        ;; The parent resolved the selection once. A worker whose package
        ;; links an artifact loads that same generation and revalidates it
        ;; before its first tool use; a library worker runs no tool.
        (unless
          (string.eq (& selected.id) "")
          (let
            [why : String
              (native_tools.select-worker!
                (&mut options.paths.native-tools)
                (target_cfg.clone-compiler-target-cfg (& options.target))
                selected
                (build-package-kind-entry? manifest.kind))]
            (unless (string.eq (& why) "") (return (Err why)))))
        (set! options.paths.sysroot sysroot)
        (set! options.paths.extra-tli-paths extra-tli)
        (when
          has-invocation
          (set! options.paths.stdlib-root-spellings stdlib-root-spellings))
        (set! manifest.deps (load.compiler-pkg-deps-from-list resolved-deps))
        (let
          [opt-level : i64 (cli_option.cli-package-opt-level (& options))]
          [graph-options : cli_option.CliCompileOptions
            (cli_option.clone-cli-compile-options (& options))]
          (set! graph-options.cfgs graph-cfg-names)
          (cli_option.cli-option-validate-target-cfg!
            (&mut args)
            (& graph-options)
            true)
          (when args.failed (return (Err args.error)))
          (unless
            has-invocation
            (set!
              graph-options.paths.stdlib-root-spellings
              (cli_svec.clone-vec (& graph-roots))))
          (set! graph-options.stdlib-roots graph-roots)
          (set! graph-options.debug graph-debug)
          (if has-origins
            (when
              (or
                (!=
                  (worker_origins.len (& origins.stdlib-roots))
                  (cli_svec.len (& logical-roots)))
                (!=
                  (cli_svec.len (& logical-roots))
                  (cli_svec.len (& options.stdlib-roots)))
                (!=
                  (worker_origins.len (& origins.cfgs))
                  (cli_svec.len (& options.cfgs))))
              (return
                (Err
                  "build: worker configuration origin counts do not match its values")))
            (let
              [source : load.ResolvedCompilerConfig
                (load.compiler-resolve-source-config (& options))]
              (set! origins source.origins)
              (set! logical-roots source.values.stdlib-roots)))
          (Ok
            (BuildPackageWorkerConfig
              manifest-path
              (native_tools.bindings
                (& options.paths.native-tools)
                (target_cfg.clone-compiler-target-cfg (& options.target)))
              inputs
              (load.ResolvedCompilerConfig
                (load.ResolvedCompilerValues
                  options.target
                  (cli_option.cli-compile-options-backend-mode
                    options.backend-mode
                    options.has-backend-mode
                    opt-level)
                  opt-level
                  logical-roots
                  options.cfgs
                  options.debug
                  options.profile)
                options.stdlib-roots
                origins)
              graph-options
              manifest
              dependency-context
              lint-fields
              lint-rules)))])))

(define (build-load-manifest [manifest-path : String])
  (:cold) : ResultBuildManifest
  (build-admit-manifest manifest-path true))

(define (build-admit-manifest [manifest-path : String] [coordinate : bool])
  (:cold) : ResultBuildManifest
  (let
    [input
      (load.compiler-load-admit-manifest-input (& manifest-path) "" coordinate)]
    (match input.value
      [(Admitted manifest) (Ok manifest)]
      [(Rejected _ diag _ _) (Err (ManifestFailure diag))])))

(define (build-package-output-dir-profile
  [manifest-dir : String]
  [_name : (& name str)]
  [profile : pkg_profile.PackageProfile])
  (:cold) : String
  (load.compiler-load-join-root-path
    (load.compiler-load-join-root-path manifest-dir "target")
    (pkg_profile.package-profile-name profile)))

(define (build-package-asm-path-profile
  [manifest-dir : (& str)]
  [name : (& str)]
  [profile : pkg_profile.PackageProfile])
  (:cold) : String
  (load.compiler-load-join-root-path
    (build-package-output-dir-profile (string.copy manifest-dir) "" profile)
    (str_cat.str-cat-scoped name ".s")))

(define (build-package-obj-path-profile
  [manifest-dir : (& str)]
  [name : (& str)]
  [profile : pkg_profile.PackageProfile]
  [target : be_state.CompilerBackendTarget])
  (:cold) : String
  (load.compiler-load-join-root-path
    (build-package-output-dir-profile (string.copy manifest-dir) "" profile)
    (string.concat3-borrowed
      name
      "."
      (& (build_run_core.source-tool-object-extension target)))))

(define (build-package-bin-path-profile
  [manifest-dir : String]
  [name : String]
  [profile : pkg_profile.PackageProfile]
  [target : be_state.CompilerBackendTarget])
  (:cold) : String
  (load.compiler-load-join-root-path
    (build-package-output-dir-profile manifest-dir "" profile)
    (str_cat.str-cat
      name
      (build_run_core.source-tool-executable-extension target))))

(define (build-package-lib-path-profile
  [manifest-dir : String]
  [name : String]
  [profile : pkg_profile.PackageProfile]
  [target : be_state.CompilerBackendTarget])
  (:cold) : String
  (tli_cli.tli-package-archive-path
    profile
    (& manifest-dir)
    (& name)
    (build_run_core.source-tool-backend-target-cfg target)))

(define (build-package-tli-path-profile
  [manifest-dir : (& str)]
  [name : (& str)]
  [profile : pkg_profile.PackageProfile])
  (:cold) : String
  (load.compiler-load-join-root-path
    (build-package-output-dir-profile (string.copy manifest-dir) "" profile)
    (str_cat.str-cat-scoped name ".tli")))

(define (build-package-tlci-path-profile
  [manifest-dir : String]
  [name : String]
  [profile : pkg_profile.PackageProfile])
  (:cold) : String
  (load.compiler-load-join-root-path
    (build-package-output-dir-profile manifest-dir "" profile)
    (str_cat.str-cat name ".tlci")))

(define (build-package-c-header-path-profile
  [manifest-dir : (& str)]
  [name : (& str)]
  [profile : pkg_profile.PackageProfile])
  (:cold) : String
  (load.compiler-load-join-root-path
    (build-package-output-dir-profile (string.copy manifest-dir) "" profile)
    (str_cat.str-cat-scoped name ".h")))

(define (build-package-c-manifest-path-profile
  [manifest-dir : (& str)]
  [name : (& str)]
  [profile : pkg_profile.PackageProfile])
  (:cold) : String
  (load.compiler-load-join-root-path
    (build-package-output-dir-profile (string.copy manifest-dir) "" profile)
    (str_cat.str-cat-scoped name ".c-abi-manifest")))

(define (build-package-artifact-path-profile
  [manifest-dir : (& str)]
  [name : (& str)]
  [kind : load.CompilerPkgKind]
  [profile : pkg_profile.PackageProfile]
  [target : be_state.CompilerBackendTarget])
  (:cold) : String
  (match kind
    [(CompilerPkgKindBin)
      (build-package-bin-path-profile
        (string.copy manifest-dir)
        (string.copy name)
        profile
        target)]
    [(CompilerPkgKindLib)
      (build-package-lib-path-profile
        (string.copy manifest-dir)
        (string.copy name)
        profile
        target)]))

(define (build-package-artifact-paths
  [manifest-dir : (& str)]
  [name : (& str)]
  [kind : load.CompilerPkgKind]
  [profile : pkg_profile.PackageProfile]
  [target : be_state.CompilerBackendTarget])
  (:cold) : BuildPackageArtifactPaths
  (BuildPackageArtifactPaths
    (build-package-artifact-path-profile manifest-dir name kind profile target)
    (if (build-package-kind-lib? kind)
      (build-package-tli-path-profile manifest-dir name profile)
      "")
    (if (build-package-kind-lib? kind)
      (build-package-tlci-path-profile
        (string.copy manifest-dir)
        (string.copy name)
        profile)
      "")))

(define (build-package-runtime-artifact-path
  [artifacts : (& BuildPackageArtifactPaths)])
  (:cold) : String
  (string.copy (& artifacts.runtime)))

(define (build-package-host-tlci-artifact-path
  [artifacts : BuildPackageArtifactPaths])
  (:cold) : String
  artifacts.tlci)

(define (build-package-kind-lib? [kind : load.CompilerPkgKind])
  (:cold) : bool
  (match kind
    [(CompilerPkgKindLib) true]
    [_ false]))

(define (build-package-kind-entry? [kind : load.CompilerPkgKind])
  (:cold) : bool
  (match kind
    [(CompilerPkgKindBin) true]
    [(CompilerPkgKindLib) false]))

(define (build-package-dep-root
  [manifest-dir : (& str)]
  [dep : (& load.CompilerPkgDep)])
  (:cold) : String
  (load.compiler-load-normalize-path
    (load.compiler-load-dependency-root
      (string.copy manifest-dir)
      (string.copy (& dep.path)))))

(define (build-package-dep-manifest-path
  [manifest-dir : (& str)]
  [dep : (& load.CompilerPkgDep)])
  (:cold) : String
  (load.compiler-load-normalize-path
    (load.compiler-load-join-root-path
      (build-package-dep-root manifest-dir dep)
      "typelisp.pkg")))

(define (build-package-checkout-root
  [package-root : (& str)]
  [subdir : (& str)])
  (:cold) : String
  (let
    [current : String (fs.path-normalize package-root)]
    (when (string.eq subdir "") (return current))
    (let
      [n : i64 (string.string-length subdir)]
      [depth : i64 1]
      (for [i (iterator.range 0 n)]
        (when (= (string.string-ref subdir i) '/') (+= depth 1)))
      (for [_ (iterator.range 0 depth)]
        (set! current (fs.dirname (& current))))
      (load.compiler-load-normalize-path current))))

(define (build-package-cache-remote [path : (& str)] [checkout : (& str)])
  (:cold) : events.CacheRemote
  (unless (events.machine?) (return (events.CacheRemote "" false)))
  (let
    [hash (string.index-of-byte path 0 (cast '#' : u8))]
    ;; Preserve redaction for a declaration that included private URL data.
    (events.CacheRemote
      (fs.basename checkout)
      (and
        (> hash 0)
        (not (string.contains (string.substring-view path 0 hash) "?"))
        (match (git_remote.git-remote-from-location path hash)
          [(Ok _) true]
          [(Err _) false])))))

(define (build-package-confine-fetched-dep
  [co : (& str)]
  [owner : (& str)]
  [dir : (& str)]
  [decl : (& load.CompilerPkgDep)]
  [res : (& load.CompilerPkgDep)])
  (:cold) : ResultBuildPackageString
  (let
    [root (load.compiler-load-normalize-path (string.copy co))]
    [dep (build-package-dep-root dir res)]
    [n (string.string-length (& root))]
    [dl (string.string-length (& dep))]
    [mrel
      (cond
        [(or
            (fs.path-absolute? (& decl.path))
            (not (source_overlay.compiler-source-path-under? (& root) (& dep))))
          (string.copy (& decl.path))]
        [(= dl n) "typelisp.pkg"]
        [else
          (fs.path-join
            (string.substring-view (& dep) (+ n 1) (- dl (+ n 1)))
            "typelisp.pkg")])]
    (build-package-checkout-result
      co
      (package_source_core.package-source-confined-existing-file
        (string.copy owner)
        "dependency"
        mrel
        (string.copy co)))))

(define (build-package-checkout-result
  [root : (& str)]
  [result : package_source_core.ResultPackageSourceConfinedPath])
  (:cold) : ResultBuildPackageString
  (match result
    [(Ok path) (Ok path)]
    [(Err message)
      (Err (build-package-failure CacheIntegrity (string.copy root) message))]))

(define (build-package-check-edit-guard-absent [root : (& str)])
  (:cold) : ResultBuildPackageString
  (let
    [guard (package_lock_core.package-edit-guard-name root)]
    [locks (fs.dirname (& guard))]
    [tool-dir (fs.dirname (& locks))]
    ;; A checkout cannot enroll a reader in edit recovery. Its derived
    ;; target/ may contain arbitrary nodes. Check each guard ancestor
    ;; before probing a child, including Windows reparse points.
    (for [member
      (array
        (tuple (package_lock_core.package-edit-area root) false)
        (tuple (fs.dirname (& tool-dir)) true)
        (tuple tool-dir true)
        (tuple locks true)
        (tuple (string.copy (& guard)) false)
        (tuple (package_lock_core.package-edit-claim (& guard)) false))]
      (let
        [path (tuple-ref member 0)]
        [directory (tuple-ref member 1)]
        (match (fs.try-file-kind-no-follow (& path))
          [(OkFsFileKind kind)
            (unless
              (and directory (fs.file-kind-directory? kind))
              (return
                (Err
                  (build-package-failure
                    CacheIntegrity
                    (string.copy root)
                    (if directory
                      "build: fetched package edit guard path is not a physical directory"
                      "build: fetched checkout contains package edit state")))))]
          [(ErrFsFileKind error)
            (match (& error)
              [(IoNotFound _) (when directory (return (Ok "")))]
              [_
                (return
                  (Err
                    (build-package-failure
                      CacheIntegrity
                      (string.copy root)
                      (io.error-message error))))])])))
    (Ok "")))

(define (build-package-validate-fetched-checkout-before-manifest
  [provenance : (& BuildPackageSourceProvenance)])
  (:cold) : ResultBuildPackageString
  (match provenance
    [(Local) (Ok "")]
    [(Fetched alias checkout-root subdir _)
      (let
        [_
          (try
            (build-package-checkout-result
              (& checkout-root)
              (package_source_core.package-source-confined-existing-file
                (string.copy alias)
                "manifest"
                (git_remote.manifest-relative-path (& subdir))
                (string.copy (& checkout-root)))))]
        [_ (try (build-package-check-edit-guard-absent (& checkout-root)))]
        (if (string.eq (& subdir) "")
          (Ok "")
          (build-package-check-edit-guard-absent
            (& (fs.path-join (& checkout-root) (& subdir))))))]))

(define (build-package-fetched-under-package-target?
  [root : (& str)]
  [subdir : (& str)]
  [checkout-rel : (& str)])
  (:cold) : bool
  (let
    [n : i64 (string.string-length checkout-rel)]
    [start : i64 0]
    (while (< start n)
      (let
        [slash : i64 (string.index-of-byte checkout-rel start (cast '/' : u8))]
        [seg-end : i64
          (if (< slash 0)
            n
            slash)]
        [seg (string.substring-view checkout-rel start (- seg-end start))]
        (when
          (cache_inventory.package-inventory-build-output? seg)
          (if (= start 0)
            (return true)
            (let
              [parent : String (string.substring checkout-rel 0 (- start 1))]
              (when
                (or
                  (and
                    (> (string.string-length subdir) 0)
                    (string.eq (& parent) subdir))
                  (io.file-exists?
                    (fs.path-join
                      (& (fs.path-join root (& parent)))
                      "typelisp.pkg")))
                (return true))
              unit)))
        (when (< slash 0) (return false))
        (set! start (+ slash 1))))
    false))

(define (build-package-fetched-search-paths
  [root : (& str)]
  [subdir : (& str)]
  [name : (& str)]
  [field : (& str)]
  [paths : (& fs.FsStringVector)])
  (:cold) : ResultBuildPackageString
  (for [index (iterator.range 0 (fs.string-vector-len paths))]
    (let
      [path : String (fs.string-vector-get paths index "")]
      [local-norm : String (fs.path-normalize (& path))]
      (when
        (or
          (fs.path-absolute? (& path))
          (fs.path-drive-qualified? (& path))
          (fs.path-normalized-escapes? (& local-norm)))
        (return
          (Err
            (build-package-failure
              CacheIntegrity
              (string.copy root)
              (package_source_core.package-source-fetched-boundary-message
                name
                (string.copy field)
                path
                root)))))
      (let
        [checkout-rel : String
          (fs.path-normalize
            (& (git_remote.entry-relative-path subdir (& path))))]
        (unless
          (and
            (cache_inventory.package-inventory-native-search-path?
              (& local-norm))
            (cache_inventory.package-inventory-native-search-path?
              (& checkout-rel))
            (not
              (build-package-fetched-under-package-target?
                root
                subdir
                (& checkout-rel))))
          (return
            (Err
              (build-package-failure
                CacheIntegrity
                (string.copy root)
                (str_cat.str-cat-scoped
                  "build: fetched package `"
                  (string.copy name)
                  "` field `"
                  (string.copy field)
                  "` path `"
                  (string.copy (& path))
                  "` is outside the committed checkout inventory")))))
        (let
          [_
            (try
              (build-package-checkout-result
                root
                (package_source_core.package-source-confined-existing-path
                  (string.copy name)
                  (string.copy field)
                  (string.copy (& checkout-rel))
                  (string.copy root)
                  (Directory))))]
          (unless
            (package_source_core.package-source-fetched-directory-spelling?
              root
              (& checkout-rel))
            (return
              (Err
                (build-package-failure
                  CacheIntegrity
                  (string.copy root)
                  (package_source_core.package-source-fetched-boundary-message
                    name
                    (string.copy field)
                    path
                    root)))))))))
  (Ok ""))

(define (build-package-native-library-name? [name : (& str)])
  (:cold) : bool
  (let
    [size : i64 (string.string-length name)]
    (when (= size 0) (return false))
    (for [i (iterator.range 0 size)]
      (let
        [c : char (string.string-ref name i)]
        (unless
          (or
            (and (load.compiler-load-package-name-char? c) (!= c '-'))
            (and (> i 0) (or (= c '-') (= c '.') (= c '+'))))
          (return false))))
    true))

;; Raw linker arguments cannot be confined to a fetched checkout (#11198).
(define (build-package-fetched-raw-args-message
  [name : (& str)]
  [field : String])
  (:cold) : String
  (str_cat.str-cat-scoped
    "build: fetched dependency `"
    (string.copy name)
    "` declares raw linker arguments in "
    field
    "; only the root package and local path dependencies may pass raw linker arguments"))

(define (build-package-fetched-link-set
  [root : (& str)]
  [subdir : (& str)]
  [name : (& str)]
  [prefix : (& str)]
  [set : (& load.CompilerPkgLinkSet)])
  (:cold) : ResultBuildPackageString
  (when
    (> (fs.string-vector-len (& set.args)) 0)
    (return
      (Err
        (build-package-failure
          DependencyPolicy
          (fs.path-join root (& (git_remote.manifest-relative-path subdir)))
          (build-package-fetched-raw-args-message
            name
            (str_cat.str-cat-scoped
              "`(link ("
              (string.copy prefix)
              "args ...))`"))))))
  (for [i (iterator.range 0 (fs.string-vector-len (& set.libraries)))]
    (let
      [library : String (fs.string-vector-get (& set.libraries) i "")]
      (unless
        (build-package-native-library-name? (& library))
        (return
          (Err
            (build-package-failure
              CacheIntegrity
              (string.copy root)
              (str_cat.str-cat-scoped
                "build: fetched package `"
                (string.copy name)
                "` field `"
                (string.copy prefix)
                "libraries` requires a plain native library name, got `"
                library
                "`")))))))
  (build-package-fetched-search-paths
    root
    subdir
    name
    (& (str_cat.str-cat-scoped prefix "search-paths"))
    (& set.search-paths)))

(define (build-package-fetched-files
  [root : (& str)]
  [subdir : (& str)]
  [name : (& str)]
  [field : (& str)]
  [paths : (& fs.FsStringVector)])
  (:cold) : ResultBuildPackageString
  (for [index (iterator.range 0 (fs.string-vector-len paths))]
    (let
      [path : String (fs.string-vector-get paths index "")]
      [local-norm : String (fs.path-normalize (& path))]
      (when
        (or
          (fs.path-absolute? (& path))
          (fs.path-drive-qualified? (& path))
          (fs.path-normalized-escapes? (& local-norm)))
        (return
          (Err
            (build-package-failure
              CacheIntegrity
              (string.copy root)
              (package_source_core.package-source-fetched-boundary-message
                name
                (string.copy field)
                path
                root)))))
      (let
        [checkout-rel : String
          (fs.path-normalize
            (& (git_remote.entry-relative-path subdir (& path))))]
        (unless
          (and
            (cache_inventory.package-inventory-native-search-path?
              (& local-norm))
            (cache_inventory.package-inventory-native-search-path?
              (& checkout-rel))
            (not
              (build-package-fetched-under-package-target?
                root
                subdir
                (& checkout-rel))))
          (return
            (Err
              (build-package-failure
                CacheIntegrity
                (string.copy root)
                (str_cat.str-cat-scoped
                  "build: fetched package `"
                  (string.copy name)
                  "` field `"
                  (string.copy field)
                  "` path `"
                  (string.copy (& path))
                  "` is outside the committed checkout inventory")))))
        (let
          [_
            (try
              (build-package-checkout-result
                root
                (package_source_core.package-source-confined-existing-path
                  (string.copy name)
                  (string.copy field)
                  (string.copy (& checkout-rel))
                  (string.copy root)
                  (package_source_core.PackageSourceConfinedPathKind.File))))]
          unit))))
  (Ok ""))

(define (build-package-fetched-search-paths-inventory
  [root : (& str)]
  [subdir : (& str)]
  [name : (& str)]
  [field : (& str)]
  [paths : (& fs.FsStringVector)]
  [inventory : (& inventory_codec.GitCheckoutInventory)])
  (:cold) : ResultBuildPackageString
  (for [index (iterator.range 0 (fs.string-vector-len paths))]
    (let
      [path : String (fs.string-vector-get paths index "")]
      [checkout-rel : String
        (fs.path-normalize (& (git_remote.entry-relative-path subdir (& path))))]
      (unless
        (inventory_codec.git-inventory-dir? inventory (& checkout-rel))
        (return
          (Err
            (build-package-failure
              CacheIntegrity
              (string.copy root)
              (str_cat.str-cat-scoped
                "build: fetched package `"
                (string.copy name)
                "` field `"
                (string.copy field)
                "` path `"
                (string.copy (& path))
                "` is outside the committed checkout inventory")))))))
  (Ok ""))

(define (build-package-fetched-files-inventory
  [root : (& str)]
  [subdir : (& str)]
  [name : (& str)]
  [field : (& str)]
  [paths : (& fs.FsStringVector)]
  [inventory : (& inventory_codec.GitCheckoutInventory)])
  (:cold) : ResultBuildPackageString
  (for [index (iterator.range 0 (fs.string-vector-len paths))]
    (let
      [path : String (fs.string-vector-get paths index "")]
      [checkout-rel : String
        (fs.path-normalize (& (git_remote.entry-relative-path subdir (& path))))]
      (when
        (string.eq
          (inventory_codec.git-inventory-file-id inventory (& checkout-rel))
          "")
        (return
          (Err
            (build-package-failure
              CacheIntegrity
              (string.copy root)
              (str_cat.str-cat-scoped
                "build: fetched package `"
                (string.copy name)
                "` field `"
                (string.copy field)
                "` path `"
                (string.copy (& path))
                "` is outside the committed checkout inventory")))))))
  (Ok ""))

(define (build-package-validate-fetched-native-link-inventory
  [root : (& str)]
  [subdir : (& str)]
  [manifest : (& load.CompilerPkgManifest)]
  [inventory : (& inventory_codec.GitCheckoutInventory)])
  (:cold) : ResultBuildPackageString
  (let
    [_
      (try
        (build-package-fetched-search-paths-inventory
          root
          subdir
          (& manifest.name)
          "search-paths"
          (& manifest.link.all.search-paths)
          inventory))]
    [_
      (try
        (build-package-fetched-search-paths-inventory
          root
          subdir
          (& manifest.name)
          "linux-search-paths"
          (& manifest.link.linux.search-paths)
          inventory))]
    [_
      (try
        (build-package-fetched-search-paths-inventory
          root
          subdir
          (& manifest.name)
          "windows-search-paths"
          (& manifest.link.windows.search-paths)
          inventory))]
    [_
      (try
        (build-package-fetched-files-inventory
          root
          subdir
          (& manifest.name)
          "windows-resources"
          (& manifest.link.windows-resources)
          inventory))]
    (match (& manifest.link.windows-manifest.mode)
      [(File)
        (let
          [paths : fs.FsStringVector (fs.string-vector-new)]
          (fs.string-vector-push!
            (&mut paths)
            (string.copy (& manifest.link.windows-manifest.path)))
          (build-package-fetched-files-inventory
            root
            subdir
            (& manifest.name)
            "windows-manifest"
            (& paths)
            inventory))]
      [_ (Ok "")])))

(define (build-package-validate-fetched-native-link
  [root : (& str)]
  [subdir : (& str)]
  [manifest : (& load.CompilerPkgManifest)])
  (:cold) : ResultBuildPackageString
  (let
    [_
      (try
        (build-package-fetched-link-set
          root
          subdir
          (& manifest.name)
          ""
          (& manifest.link.all)))]
    [_
      (try
        (build-package-fetched-link-set
          root
          subdir
          (& manifest.name)
          "linux-"
          (& manifest.link.linux)))]
    [_
      (try
        (build-package-fetched-link-set
          root
          subdir
          (& manifest.name)
          "windows-"
          (& manifest.link.windows)))]
    [_
      (try
        (build-package-fetched-files
          root
          subdir
          (& manifest.name)
          "windows-resources"
          (& manifest.link.windows-resources)))]
    (match (& manifest.link.windows-manifest.mode)
      [(File)
        (let
          [paths : fs.FsStringVector (fs.string-vector-new)]
          (fs.string-vector-push!
            (&mut paths)
            (string.copy (& manifest.link.windows-manifest.path)))
          (build-package-fetched-files
            root
            subdir
            (& manifest.name)
            "windows-manifest"
            (& paths)))]
      [_ (Ok "")])))

;; Use the same bytes for the Git object check, the parse and any error
;; excerpt. The graph carries the parsed manifest into worker metadata.
(define (build-package-read-fetched-manifest
  [path : (& str)]
  [id : (& str)]
  [alias : (& str)])
  (:cold) : ResultBuildManifest
  (when
    (> (string.string-length id) 0)
    (match (load.compiler-load-checked-disk-source
      (OkIoString (string.copy id))
      path)
      [(OkIoString source)
        (match (load.compiler-load-parse-acquired-manifest path (& source))
          [(Ok manifest) (return (Ok manifest))]
          [(Err diag)
            (return
              (Err (FetchedManifestFailure (string.copy alias) diag source)))])]
      [(ErrIoString _) unit]))
  (Err
    (build-package-failure
      CacheIntegrity
      (string.copy path)
      (str_cat.str-cat
        "build: cannot authenticate fetched manifest "
        (string.copy path)))))

;; Locate the nearest tracked `typelisp.pkg` for MEMBER inside a fetched
;; checkout (walking up from MEMBER, falling back to root or the first tracked
;; `typelisp.pkg` in the checkout inventory).
(define (build-package-fetched-manifest-rel
  [index : (& package_cache_core.PackageSourceIndex)]
  [member : (& str)])
  (:cold) : String
  (when
    (> (string.string-length member) 0)
    (let
      [dir : String (load.compiler-load-dirname (string.copy member))]
      (while true
        (let
          [n : i64 (string.string-length (& dir))]
          [trimmed : String
            (if (and (> n 0) (= (string.string-ref (& dir) (- n 1)) '/'))
              (string.substring (& dir) 0 (- n 1))
              (string.copy (& dir)))]
          [candidate : String (git_remote.manifest-relative-path (& trimmed))]
          (match (package_cache_core.package-source-index-member
            index
            (& candidate))
            [(Tracked _) (return candidate)]
            [_ unit])
          (when (string.eq (& trimmed) "") (break))
          (set! dir (load.compiler-load-dirname trimmed))))))
  (match (package_cache_core.package-source-index-member index "typelisp.pkg")
    [(Tracked _) (return "typelisp.pkg")]
    [_ unit])
  (match (package_cache_core.package-cache-read-proof-file
    (& index.root)
    (& cache_inventory.package-cache-inventory-name))
    [(Ok encoded)
      (match (inventory_codec.git-inventory-decode (& encoded))
        [(Ok records)
          (for [i (iterator.range 0 (array-length records.entries))]
            (let
              [entry (& (array-ref records.entries i))]
              [n (string.string-length (& entry.path))]
              (when
                (and
                  (match (& entry.kind)
                    [(Directory) false]
                    [(or (Regular) (Executable)) true])
                  (or
                    (string.eq (& entry.path) "typelisp.pkg")
                    (and
                      (> n 13)
                      (string.is-string-prefix-at
                        (& entry.path)
                        "/typelisp.pkg"
                        (- n 13)))))
                (return (string.copy (& entry.path))))))]
        [(Err _) unit])]
    [(Err _) unit])
  "typelisp.pkg")

;; Extern link metadata from a fetched dependency's sources follows the same
;; policy as its manifest `(link ...)`: no raw arguments, plain library names
;; and search paths confined to the checkout inventory.
;; The checkout's package name, read and authenticated from its manifest.
(define (build-package-fetched-checkout-name
  [index : (& package_cache_core.PackageSourceIndex)]
  [member : (& str)]
  [names : (&mut cli_svec.Vec)]
  [slot : i64])
  (:cold) : ResultBuildPackageString
  (let
    [manifest-rel : String (build-package-fetched-manifest-rel index member)]
    (when
      (string.eq (& manifest-rel) "typelisp.pkg")
      (let
        [cached : String (cli_svec.get names slot "")]
        (when (> (string.string-length (& cached)) 0) (return (Ok cached)))))
    (match (build-package-read-fetched-manifest
      (& (fs.path-join (& index.root) (& manifest-rel)))
      (&
        (match (package_cache_core.package-source-index-member
          index
          (& manifest-rel))
          [(Tracked id) id]
          [_ ""]))
      (& index.root))
      [(Ok manifest)
        (when
          (string.eq (& manifest-rel) "typelisp.pkg")
          (cli_svec.set-ref! names slot (string.copy (& manifest.name))))
        (Ok manifest.name)]
      [(Err failure) (Err failure)])))

(define (build-package-fetched-subdir-from-manifest-rel
  [manifest-rel : (& str)])
  (:cold) : String
  (let
    [n : i64 (string.string-length manifest-rel)]
    (if (and
      (> n 13)
      (string.is-string-prefix-at manifest-rel "/typelisp.pkg" (- n 13)))
      (string.substring manifest-rel 0 (- n 13))
      "")))

(define (build-package-fetched-member-local
  [subdir : (& str)]
  [member : (& str)])
  (:cold) : String
  (let
    [sn : i64 (string.string-length subdir)]
    [mn : i64 (string.string-length member)]
    (cond
      [(= sn 0) (string.copy member)]
      [(and
          (> mn (+ sn 1))
          (string.is-string-prefix-at member subdir 0)
          (= (string.string-ref member sn) '/'))
        (string.substring member (+ sn 1) (- mn (+ sn 1)))]
      [else ""])))

(define (build-package-fetched-index-dir-tracked?
  [index : (& package_cache_core.PackageSourceIndex)]
  [checkout-rel : (& str)])
  (:cold) : bool
  (match (package_cache_core.package-cache-read-proof-file
    (& index.root)
    (& cache_inventory.package-cache-inventory-name))
    [(Ok encoded)
      (when
        (and
          (> (string.string-length (& index.digest)) 0)
          (not
            (string.eq
              (& (cache_inventory.package-inventory-digest (& encoded)))
              (& index.digest))))
        (return false))
      (match (inventory_codec.git-inventory-decode (& encoded))
        [(Ok records)
          (inventory_codec.git-inventory-dir? (& records) checkout-rel)]
        [(Err _) false])]
    [(Err _) false]))

;; `member` is the declaring file below the checkout `root`. It is "" for rows
;; that a macro made outside every checkout: code of a fetched package can have
;; taken part in them, so they may only name libraries (SPEC 4.3).
(define (build-package-fetched-extern-links
  [index : (& package_cache_core.PackageSourceIndex)]
  [subdir : (& str)]
  [root : (& str)]
  [name : (& str)]
  [decl-path : (& str)]
  [member : (& str)]
  [symbol : String]
  [items : (& ast.AstExternLinkInputList)])
  (:cold) : ResultBuildPackageString
  (let
    [member-local : String (build-package-fetched-member-local subdir member)]
    (for [i (iterator.range 0 items.len)]
      (let
        [text : String (string.copy (& (array-ref items.slots i).text))]
        [span : ast.AstSourceSpan
          (ast.clone-ast-source-span (& (array-ref items.slots i).span))]
        [made? : bool (string.eq member "")]
        [key : String
          (match (& (array-ref items.slots i).kind)
            [(Lib) ":link-lib"]
            [(Search) ":link-search"]
            [(Arg) ":link-arg"])]
        [admitted? : bool
          (match (& (array-ref items.slots i).kind)
            [(Lib) (build-package-native-library-name? (& text))]
            [(Arg) (and made? (array-ref items.slots i).source-literal?)]
            [(Search)
              (cond
                [made? (array-ref items.slots i).source-literal?]
                [(string.eq (& member-local) "") false]
                [else
                  (let
                    [resolved-local : String
                      (build_run_core.source-tool-link-resolve-search-path
                        (& (load.compiler-load-dirname (& member-local)))
                        (string.copy (& text)))]
                    [paths : fs.FsStringVector (fs.string-vector-new)]
                    (fs.string-vector-push!
                      (&mut paths)
                      (string.copy (& resolved-local)))
                    (match (build-package-fetched-search-paths
                      root
                      subdir
                      name
                      (& key)
                      (& paths))
                      [(Ok _)
                        (let
                          [checkout-rel : String
                            (fs.path-normalize
                              (&
                                (git_remote.entry-relative-path
                                  subdir
                                  (& resolved-local))))]
                          (build-package-fetched-index-dir-tracked?
                            index
                            (& checkout-rel)))]
                      [(Err _) false]))])])]
        (unless
          admitted?
          (return
            (Err
              (build-package-failure-at
                (if (or made? (string.eq key ":link-arg"))
                  DependencyPolicy
                  CacheIntegrity)
                (string.copy decl-path)
                ;; A row read from a `.tli` has no span.
                (if (= (ast.ast-source-span-start-line span) 0)
                  (ast.ast-source-span 1 1 1 1)
                  span)
                (cond
                  [made?
                    (str_cat.str-cat-scoped
                      "build: a macro makes extern `"
                      symbol
                      "` with `("
                      (& key)
                      " \""
                      text
                      "\")`. This build has a fetched package, `"
                      (string.copy name)
                      "`, so a macro-made extern may only use `:link-search` or `:link-arg` when both the extern and its string literal originate outside fetched packages")]
                  [(string.eq key ":link-arg")
                    (build-package-fetched-raw-args-message
                      name
                      (str_cat.str-cat-scoped
                        "extern `"
                        symbol
                        "` `(:link-arg ...)`"))]
                  [else
                    (str_cat.str-cat-scoped
                      "build: fetched package `"
                      (string.copy name)
                      "` extern `"
                      symbol
                      "` `"
                      (& key)
                      (if (string.eq key ":link-lib")
                        "` requires a plain native library name, got `"
                        "` path `")
                      text
                      (if (string.eq key ":link-lib")
                        "`"
                        (str_cat.str-cat-scoped
                          "` is not confined to locked checkout `"
                          (string.copy root)
                          "`")))]))))))))
  (Ok ""))

(define (build-package-validate-fetched-extern-links
  [invocation : (& cli_option.CompilerInvocationPaths)]
  [decls : (& ast.AstDeclList)]
  [paths : (& ast.AstDeclPathList)])
  (:cold) : ResultBuildPackageString
  (when (= invocation.fetched-sources.indexes.len 0) (return (Ok "")))
  (let
    [names : cli_svec.Vec (cli_svec.new)]
    (for [_ (iterator.range 0 invocation.fetched-sources.indexes.len)]
      (cli_svec.push-ref! (&mut names) ""))
    (for [index (iterator.range 0 (ast.ast-decl-list-len decls))]
      (match (ast.ast-decl-unwrapped-ref
        (ast.ast-decl-list-ref-borrowed decls index))
        [(Extern _ _ _ metadata _)
          (match (& (deref metadata))
            [(Metadata _ _ items _ _)
              (when
                (> items.len 0)
                (let
                  [path : String
                    (build_run_core.source-tool-decl-file paths index)]
                  [canonical : String
                    (source_overlay.compiler-source-canonical-path
                      (& invocation.cwd)
                      (& path))]
                  [own : i64
                    (load.compiler-load-fetched-source-index
                      invocation
                      (& canonical))]
                  ;; Outside every checkout only a macro's rows are checked. The
                  ;; error names the first fetched package.
                  [checkout : i64
                    (if (< own 0)
                      0
                      own)]
                  (when
                    (or
                      (>= own 0)
                      (match (ast.ast-decl-generated-meta-ref
                        (ast.ast-decl-list-ref-borrowed decls index))
                        [(Some _ _ _ _) true]
                        [(No) false]))
                    (let
                      [root : String
                        (string.copy
                          (&
                            (array-ref
                              invocation.fetched-sources.indexes.slots
                              checkout).root))]
                      [start : i64
                        (if (< own 0)
                          (string.string-length (& canonical))
                          (+ (string.string-length (& root)) 1))]
                      [member : String
                        (string.substring
                          (& canonical)
                          start
                          (- (string.string-length (& canonical)) start))]
                      [manifest-rel : String
                        (build-package-fetched-manifest-rel
                          (&
                            (array-ref
                              invocation.fetched-sources.indexes.slots
                              checkout))
                          (& member))]
                      [subdir : String
                        (build-package-fetched-subdir-from-manifest-rel
                          (& manifest-rel))]
                      [name : String
                        (try
                          (build-package-fetched-checkout-name
                            (&
                              (array-ref
                                invocation.fetched-sources.indexes.slots
                                checkout))
                            (& member)
                            (&mut names)
                            checkout))]
                      [_
                        (try
                          (build-package-fetched-extern-links
                            (&
                              (array-ref
                                invocation.fetched-sources.indexes.slots
                                checkout))
                            (& subdir)
                            (& root)
                            (& name)
                            (& path)
                            (& member)
                            (ast.ast-extern-metadata-symbol
                              (& (deref metadata)))
                            items))]
                      unit))))])]
        [_ unit])))
  (Ok ""))

;; The link rows of a package's expanded program, and whether its fetched
;; dependencies may declare theirs.
(defstruct BuildPackageObservedLinks
  (:lifetimes p q)
  (home arena.Arena)
  (invocation (& p cli_option.CompilerInvocationPaths))
  (package (& q str))
  (inputs build_run_core.SourceToolNativeLink)
  (admitted ResultBuildPackageString)
  (expanded-test-paths cli_svec.Vec))

(define (build-package-collect-expanded-test-paths
  [decls : (& ast.AstDeclList)]
  [paths : (& ast.AstDeclPathList)])
  (:cold) : cli_svec.Vec
  (let
    [out : cli_svec.Vec (cli_svec.new)]
    [count : i64 (ast.ast-decl-list-len decls)]
    (for [index (iterator.range 0 count)]
      (match (ast.ast-decl-unwrapped-ref
        (ast.ast-decl-list-ref-borrowed decls index))
        [(ast.AstDecl.Test _ _ _ _)
          (let
            [path : String (ast.ast-decl-path-list-get paths index "")]
            (when
              (> (string.string-length (& path)) 0)
              (let
                [seen? : bool false]
                (for [j (iterator.range 0 (cli_svec.len (& out)))]
                  (when
                    (string.eq (& (cli_svec.get (& out) j "")) (& path))
                    (set! seen? true)))
                (unless
                  seen?
                  (cli_svec.push-ref! (&mut out) (string.copy (& path)))))))]
        [_ unit]))
    out))

(define (build-package-observe-links
  [context : i64]
  [decls : (& ast.AstDeclList)]
  [paths : (& ast.AstDeclPathList)])
  (:cold) : unit
  (let
    [slot : (MutPtr (BuildPackageObservedLinks decls decls))
      (unsafe
        (int->ptr
          (cast context : u64)
          : (MutPtr (BuildPackageObservedLinks decls decls))))]
    (unsafe
      (in-arena
        (deref slot).home
        (set!
          (deref slot).admitted
          (build-package-validate-fetched-extern-links
            (deref slot).invocation
            decls
            paths))
        (set!
          (deref slot).inputs
          (build_run_core.source-tool-link-inputs-from-decls-for-package
            (deref slot).package
            decls
            paths))
        (set!
          (deref slot).expanded-test-paths
          (build-package-collect-expanded-test-paths decls paths))))))

(define (build-package-validate-fetched-manifest
  [alias : (& str)]
  [root : (& str)]
  [subdir : (& str)]
  [inventory : (& inventory_codec.GitCheckoutInventory)])
  (:cold) : ResultBuildPackageString
  (let
    [manifest-rel : String (git_remote.manifest-relative-path subdir)]
    (match (build-package-read-fetched-manifest
      (& (fs.path-join root (& manifest-rel)))
      (& (inventory_codec.git-inventory-file-id inventory (& manifest-rel)))
      alias)
      [(Ok manifest)
        (let
          [entry-local : String (fs.path-normalize (& manifest.entry))]
          [entry-rel : String
            (fs.path-normalize
              (& (git_remote.entry-relative-path subdir (& manifest.entry))))]
          (when
            (or
              (fs.path-absolute? (& manifest.entry))
              (fs.path-drive-qualified? (& manifest.entry))
              (fs.path-normalized-escapes? (& entry-local))
              (string.eq
                (inventory_codec.git-inventory-file-id inventory (& entry-rel))
                ""))
            (return
              (Err
                (build-package-failure
                  CacheIntegrity
                  (string.copy root)
                  (str_cat.str-cat-scoped
                    "build: fetched package `"
                    manifest.name
                    "` field `entry` path `"
                    manifest.entry
                    "` does not name a committed file in the checkout inventory"))))))
        (let
          [_
            (try
              (build-package-validate-fetched-native-link
                root
                subdir
                (& manifest)))]
          (build-package-validate-fetched-native-link-inventory
            root
            subdir
            (& manifest)
            inventory))]
      [(Err failure) (Err failure)])))

(define (build-package-validate-fetched-checkout
  [provenance : (& BuildPackageSourceProvenance)]
  [_manifest-dir : (& str)]
  [manifest : (& load.CompilerPkgManifest)]
  [audit : bool])
  (:cold) : ResultBuildPackageString
  (match provenance
    [(Local) (Ok "")]
    [(Fetched _ checkout-root subdir _)
      (unless
        (fs.path-safe-relative? (& manifest.entry))
        (return
          (Err
            (build-package-failure
              CacheIntegrity
              (string.copy (& checkout-root))
              (package_source_core.package-source-fetched-boundary-message
                (& manifest.name)
                "entry"
                (string.copy (& manifest.entry))
                (& checkout-root))))))
      (let
        [_
          (try
            (build-package-checkout-result
              (& checkout-root)
              (package_source_core.package-source-confined-existing-file
                (string.copy (& manifest.name))
                "entry"
                (git_remote.entry-relative-path (& subdir) (& manifest.entry))
                (string.copy (& checkout-root)))))]
        [_
          (try
            (build-package-validate-fetched-native-link
              (& checkout-root)
              (& subdir)
              manifest))]
        (if audit
          (build-package-checkout-result
            checkout-root
            (package_source_core.package-source-fetched-checkout-audit
              (string.copy (& manifest.name))
              (string.copy checkout-root)))
          (Ok "")))]))

(define (build-package-validate-graph-node-checkout
  [node : (& BuildPackageGraphNode)])
  (:cold) : ResultBuildPackageString
  (build-package-validate-fetched-checkout
    (& node.provenance)
    (& (load.compiler-load-dirname (& node.manifest-path)))
    (& node.manifest)
    true))

(defmacro (build-git-dep-error [alias : Expr] [message : Expr]) : Expr
  `(str_cat.str-cat
    "build: GitHub dependency `"
    (string.substring ,alias 0 (string.string-length ,alias))
    "` "
    ,message))

(define (build-parse-git-dependency
  [manifest-dir : (& str)]
  [alias : String]
  [path : String]
  [subdir : String])
  (:cold) : ResultBuildGitDependency
  (unless
    (or (string.eq (& subdir) "") (git_remote.valid-subdir? (& subdir)))
    (return
      (Err
        (build-package-failure
          DependencyGraph
          (string.copy manifest-dir)
          (build-git-dep-error alias "has invalid subdir")))))
  (match (package_dep_core.package-dep-source-from-location (& path))
    [(Ok (PackageDepGit git))
      (if (load.compiler-load-github-pin-kind-valid?
        (string.copy (& git.pin-kind)))
        (Ok (BuildGitDependency git.remote git.pin-kind git.pin-value subdir))
        (Err
          (build-package-failure
            DependencyGraph
            (string.copy manifest-dir)
            (build-git-dep-error alias "has invalid pin kind"))))]
    [(Ok (PackageDepPath _))
      (Err
        (build-package-failure
          DependencyGraph
          (string.copy manifest-dir)
          (build-git-dep-error alias "has invalid normalized path")))]
    [(Err message)
      (Err
        (build-package-failure
          DependencyGraph
          (string.copy manifest-dir)
          (build-git-dep-error alias message)))]))

(define (build-git-dep-pin-kind
  [alias : String]
  [dep : (& dep BuildGitDependency)])
  (:cold) : package_cache_core.ResultPackageCachePinKind
  (let
    [kind : String (string.copy (& dep.pin-kind))]
    (cond
      [(string.eq kind "rev") (Ok (Rev))]
      [(string.eq kind "tag") (Ok (Tag))]
      [(string.eq kind "branch") (Ok (Branch))]
      [else (Err (build-git-dep-error alias "has invalid pin kind"))])))

(define (build-package-lock-path [manifest-dir : String])
  (:cold) : String
  (load.compiler-load-join-root-path
    manifest-dir
    (package_lock_core.package-lock-file-name)))

(define (build-load-package-lock
  [controls : (& lock_controls.PackageLockTestControls)]
  [manifest-path : (& str)]
  [manifest-text : (& str)]
  [input : (& package_lock_core.ResultPackageLockSnapshot)]
  [replace? : bool])
  (:cold) : ResultBuildPackageLockState
  (let
    [path : String
      (build-package-lock-path
        (load.compiler-load-dirname (string.copy manifest-path)))]
    [_
      (match (package_lock_core.package-lock-transaction-maybe-pause
        controls
        "after-admission")
        [(Ok _) unit]
        [(Err message)
          (return
            (Err
              (build-package-failure
                LockPublication
                (string.copy (& path))
                message)))])]
    [snapshot : package_lock_core.PackageEditSnapshot
      (match input
        [(Err message)
          (return
            (Err
              (build-package-failure
                LockPublication
                (string.copy (& path))
                (str_cat.str-cat "build: " (string.copy message)))))]
        [(Ok file)
          (package_lock_core.PackageEditSnapshot
            (package_lock_core.PackageLockSnapshot
              (string.copy manifest-path)
              (string.copy manifest-text)
              true)
            (package_lock_core.PackageLockSnapshot
              (string.copy (& path))
              (string.copy (& file.source))
              file.existed))])]
    ;; `--update-lock` regenerates every row from the manifest, so it never
    ;; reads the existing rows; that is also how an older version migrates.
    (if (and snapshot.lock.existed (not replace?))
      (match (package_lock_core.package-lock-parse (& snapshot.lock.source))
        [(Err message)
          (Err
            (build-package-failure
              LockFormat
              (string.copy (& path))
              (str_cat.str-cat
                "build: invalid package lock '"
                path
                "': "
                (if (events.machine?)
                  "invalid lock syntax or fields"
                  message))))]
        [(Ok lock) (Ok (BuildPackageLockState path lock.entries true snapshot))])
      (Ok
        (BuildPackageLockState
          path
          (package_lock_entry_vec.new)
          snapshot.lock.existed
          snapshot)))))

(define (build-write-package-lock
  [controls : (& lock_controls.PackageLockTestControls)]
  [state : BuildPackageLockState]
  [entries : package_lock_entry_vec.Vec])
  (:cold) : ResultBuildPackageString
  (let
    [lock : package_lock_core.PackageLockFile
      (package_lock_core.PackageLockFile
        (string.copy (& package_lock_core.package-lock-version))
        entries)]
    [text : String (package_lock_core.package-lock-emit (& lock))]
    [path : String state.path]
    (match (package_lock_core.package-lock-transaction-commit
      controls
      state.snapshot
      text)
      [(Ok _) (Ok path)]
      [(Err message)
        (package_lock_core.package-lock-event! path "" "failed")
        (Err
          (build-package-failure
            LockPublication
            (string.copy (& path))
            (str_cat.str-cat "build: " message)))])))

(define (build-package-lock-entry-matches?
  [entry : (& package_lock_core.PackageLockEntry)]
  [alias : (& str)]
  [dep : (& dep BuildGitDependency)])
  (:cold) : bool
  (match (build-git-dep-pin-kind (string.copy alias) dep)
    [(Err _) false]
    [(Ok kind)
      (and
        (string.eq (& entry.alias) alias)
        (string.eq (& entry.url) (& dep.remote))
        (package_cache_core.package-cache-pin-kind-eq?
          (package_lock_core.package-lock-pin-kind-copy (& entry.pin-kind))
          kind)
        (string.eq (& entry.pin-value) (& dep.pin-value))
        (string.eq (& entry.subdir) (& dep.subdir))
        (or
          (not (build-git-dep-rev? dep))
          (string.eq (& entry.commit) (& dep.pin-value))))]))

(define (build-package-lock-matching-entry
  [entries : (& package_lock_entry_vec.Vec)]
  [alias : (& str)]
  [dep : (& dep BuildGitDependency)])
  (:cold) : BuildMaybeLockEntry
  (match (package_lock_core.package-lock-entry-list-lookup entries alias)
    [(No) (No)]
    [(Some entry)
      (if (build-package-lock-entry-matches? (& entry) alias dep)
        (Some entry)
        (No))]))

(define (build-package-require-lock-entry
  [manifest-dir : (& str)]
  [entries : (& package_lock_entry_vec.Vec)]
  [alias : (& str)]
  [dep : (& BuildGitDependency)]
  [act : (& package_dep_core.PackageDepActivation)])
  (:cold) : ResultBuildPackageLockEntry
  (let
    [message : String
      (match (package_lock_core.package-lock-entry-list-lookup entries alias)
        [(No) (build-package-lock-missing-message (string.copy alias))]
        [(Some entry)
          (when
            (and
              (build-package-lock-entry-matches? (& entry) alias dep)
              (package_dep_core.package-dep-activation-eq?
                (& entry.activation)
                act))
            (return (Ok entry)))
          (build-package-lock-stale-message (string.copy alias))])]
    (Err
      (build-package-failure
        LockMismatch
        (build-package-lock-path (string.copy manifest-dir))
        message))))

(define (build-package-lock-missing-message [alias : String])
  (:cold) : String
  (str_cat.str-cat
    "build: --locked requires typelisp.lock entry for remote dependency `"
    alias
    "`; run with --update-lock to refresh typelisp.lock"))

(define (build-package-lock-stale-message [alias : String])
  (:cold) : String
  (str_cat.str-cat
    "build: package lock entry for remote dependency `"
    alias
    "` is stale; run with --update-lock to refresh typelisp.lock"))

(define (build-package-lock-entry
  [manifest-dir : (& str)]
  [alias : (& str)]
  [dep : (& dep BuildGitDependency)]
  [activation : package_dep_core.PackageDepActivation]
  [commit : String])
  (:cold) : ResultBuildPackageLockEntry
  (let
    [kind
      (match (build-git-dep-pin-kind (string.copy alias) dep)
        [(Ok kind) kind]
        [(Err message)
          (return
            (Err
              (build-package-failure
                LockFormat
                (build-package-lock-path (string.copy manifest-dir))
                message)))])]
    (Ok
      (package_lock_core.PackageLockEntry
        (string.copy alias)
        (string.copy (& dep.remote))
        kind
        (string.copy (& dep.pin-value))
        (string.copy (& dep.subdir))
        activation
        commit))))

(define (build-git-dependency-at-commit
  [dep : (& dep BuildGitDependency)]
  [commit : String])
  (:cold) : BuildGitDependency
  (BuildGitDependency
    (string.copy (& dep.remote))
    "rev"
    commit
    (string.copy (& dep.subdir))))

(define (build-process-output-detail [output : process.ProcessOutput])
  (:cold) : String
  (let
    [stderr : String (process.output-stderr output)]
    [stdout : String (process.output-stdout output)]
    (if (> (string.string-length stderr) 0)
      (str_cat.str-cat ": " stderr)
      (if (> (string.string-length stdout) 0)
        (str_cat.str-cat ": " stdout)
        ""))))

(define (build-git-event!
  [operation : (& str)]
  [alias : (& str)]
  [status : i64]) : unit
  (when
    (events.enabled?)
    (with-scratch
      (let
        [out : events.EventRecord (events.begin-record "git-invocation")]
        (events.string-field (&mut out) "operation" operation)
        (events.nullable-string-field (&mut out) "dependency" alias)
        (events.field (&mut out) "exit_code")
        (events.append
          (&mut out)
          (if (< status 0)
            "null"
            (string.int->string status)))
        (events.finish-record! out)))))

(define (build-run-captured
  [context : String]
  [captured : process.ResultProcessOutput]
  [git-operation : (& str)]
  [alias : (& str)]
  [report-invocation? : bool])
  (:cold) : ResultBuildString
  (match captured
    [(OkProcessOutput output)
      (let
        [status : i64 (process.output-status output)]
        (when report-invocation? (build-git-event! git-operation alias status))
        (if (process.success? output)
          (Ok (process.output-stdout output))
          (Err
            (str_cat.str-cat
              context
              " failed with status "
              (string.int->string status)
              (if (events.machine?)
                ""
                (build-process-output-detail output))))))]
    [(ErrProcessOutput error)
      (when report-invocation? (build-git-event! git-operation alias -1))
      (Err
        (if (events.machine?)
          (str_cat.str-cat context ": Git process error")
          (str_cat.str-cat context ": " (process.error-message error))))]))

(define (build-trim-command-output [output : String])
  (:cold) : String
  (string.trim (& output)))

(define (build-git-dep-rev? [dep : (& dep BuildGitDependency)])
  (:cold) : bool
  (string.eq (& dep.pin-kind) "rev"))

(define (build-package-cache-relative-root)
  (:cold) : String
  (string.concat3-borrowed
    "target/typelisp/cache/packages/"
    (& package_cache_core.package-cache-version)
    ""))

(define (build-configured-package-cache-root [manifest-dir : (& str)]) : String
  (let
    [configured : String (user_config.user-config-cache-dir)]
    (if (string.eq (& configured) "")
      ""
      (let
        [absolute : String
          (cli_option.compiler-invocation-path
            manifest-dir
            (& (load.compiler-load-invocation-cwd)))]
        ;; Checkout build artifacts have package-local identities.
        (match (sha256.digest (byte_buf.str-as-bytes (& absolute)))
          [(Sha256FinalizeOk digest)
            (fs.path-join
              (& (fs.path-join (& configured) (& (sha256.to-hex (& digest)))))
              (& package_cache_core.package-cache-version))]
          [_ (io.panic "could not hash package cache namespace")])))))

(define (build-effective-package-cache-root
  [manifest-dir : (& str)]
  [configured : (& str)])
  (:cold) : String
  (if (string.eq configured "")
    (package_cache_core.package-cache-default-root manifest-dir)
    (string.copy configured)))

(define (build-ensure-directory-tree? [path : (& str)]) : bool
  (if (build-mkdir-ok? path)
    true
    (let
      [parent : String (fs.path-normalize (& (fs.dirname path)))]
      (and
        (not (string.eq path (& parent)))
        (build-ensure-directory-tree? (& parent))
        (build-mkdir-ok? path)))))

(define (build-ensure-package-cache-root [root : (& str)] [alias : (& str)])
  (:cold) : ResultBuildPackageString
  (if (build-ensure-directory-tree? root)
    (Ok (string.copy root))
    (Err
      (build-package-failure
        CacheAdmission
        (string.copy root)
        (build-git-dep-error
          (string.copy alias)
          "could not create package cache directory")))))

(define (build-git-cache-event! [alias : (& str)] [outcome : (& str)]) : unit
  (when
    (events.enabled?)
    (with-scratch
      (let
        [out : events.EventRecord (events.begin-record "git-cache")]
        (events.string-field (&mut out) "dependency" alias)
        (events.string-field (&mut out) "cache" "versioned")
        (events.string-field (&mut out) "outcome" outcome)
        (events.finish-record! out)))))

;; A populated stage: the commit written into it, that commit's raw object,
;; and the inventory of the tree written through the stage handle, decoded
;; and as the encoded bytes the proof records.
(defstruct BuildPackageCheckout
  (commit String)
  (raw String)
  (inventory inventory_codec.GitCheckoutInventory)
  (encoded String))

(defenum ResultBuildPackageCheckout
  (:must-use)
  (Ok BuildPackageCheckout)
  (Err BuildPackageFailure))

(defstruct BuildPackageCacheSource
  (cancel (-> cache_tx.Checkpoint bool))
  ;; Fill the claimed stage through its retained handle. The path only names
  ;; the stage in diagnostics.
  (populate
    (->
      String
      (& dependency BuildGitDependency)
      (& stage rooted.Directory)
      String
      (-> cache_tx.Checkpoint bool)
      (&mut attempt git_events.Attempt)
      ResultBuildPackageCheckout)))

(defstruct BuildPackageCacheFetch
  (policy pkg_policy.PackagePolicy)
  (source BuildPackageCacheSource)
  (mask i64)
  (cancel (-> cache_tx.Checkpoint bool)))

(defenum ResultBuildPackageCheckpoint
  (:must-use)
  (Ok unit)
  (Err BuildPackageFailure))

(define (build-package-cache-checkpoint
  [cancel : (-> cache_tx.Checkpoint bool)]
  [phase : cache_tx.Checkpoint]
  [alias : (& str)]
  [path : (& str)]) : ResultBuildPackageCheckpoint
  (if (cancel phase)
    (Err
      (build-package-cache-problem alias path (cache_tx.cancel-message phase)))
    (Ok unit)))

(define (build-package-cache-fetch-pin
  [dns : (& git_refs.SystemDns)]
  [alias : (& label str)]
  [dep : (& BuildGitDependency)]
  [stage : (& live rooted.Directory)]
  [cancel : (-> cache_tx.Checkpoint bool)]
  [attempt : (&mut git_events.Attempt)])
  (:cold) : git_refs.ResultCheckout
  ;; Connection, transfer and staging share the same cancellation source.
  (let
    ;; The observer runs synchronously. As for the connector in fetch-through,
    ;; only the address crosses the plain callback ABI. The alias owner lives
    ;; in the caller, outside the checkout arena.
    [label-at
      (unsafe
        (ptr-cast (ptr-addr-of alias) : (Ptr u8)))]
    [pin : acquire.RefKind
      (match (& attempt.pin)
        [(ExactId) (ExactId)]
        [(Branch) (Branch)]
        [(Tag) (Tag)])]
    (git_refs.checkout!
      dns
      (& dep.remote)
      (& (user_config.user-config-github-refs-origin))
      pin
      (& dep.pin-value)
      stage
      (lambda ([_at : git_checkout.Poll]) : bool
        (cancel cache_tx.Checkout))
      (&mut attempt.report)
      (lambda ([event : acquire.Event]) : unit
        (unsafe
          (git_events.observe!
            (ptr-read (ptr-cast label-at : (Ptr (& label str))))
            pin
            event))))))

;; Fetch and verify the pin natively and write its tree through the claimed
;; stage handle. Packets, packs, resolver and TLS storage live in a scratch
;; arena. The report has only closed enums and counters.
(define (build-package-cache-checkout
  [alias : String]
  [dep : (& dependency BuildGitDependency)]
  [stage : (& stage rooted.Directory)]
  [path : String]
  [cancel : (-> cache_tx.Checkpoint bool)]
  [attempt : (&mut attempt git_events.Attempt)])
  (:cold) : ResultBuildPackageCheckout
  (let
    [dns : git_refs.SystemDns (Unloaded)]
    (set! attempt.step (Checkout))
    (git_refs.load-dns! (&mut dns))
    (let
      [result
        (with-scratch
          (unsafe
            ;; unsafe: the connector dispatches through platform callbacks.
            ;; The poll only reads the cancellation state. Every exit closes
            ;; the exchange and revokes any Winsock token before reclaiming
            ;; socket storage. The observer retains no scratch data.
            (build-package-cache-fetch-pin
              (& dns)
              (& alias)
              dep
              stage
              cancel
              attempt)))]
      (match result
        [(Err reason)
          (set! attempt.step (Stopped reason))
          (Err
            (OperationalFailure
              (build-git-dep-error
                alias
                (match reason
                  [(Cancelled) "checkout interrupted"]
                  [_ (git_refs.checkout-message reason)]))))]
        [(Ok commit raw encoded)
          (set! attempt.step (Inventory))
          (let
            [_
              (try
                (build-package-cache-checkpoint
                  cancel
                  cache_tx.ReadRevision
                  (& alias)
                  (& path)))]
            (match (inventory_codec.git-inventory-decode (& encoded))
              [(Ok inventory)
                (git_events.progress! (& alias) (& attempt.pin) "inventory")
                (Ok (BuildPackageCheckout commit raw inventory encoded))]
              [(Err reason)
                (Err
                  (build-package-failure
                    CacheIntegrity
                    path
                    (build-git-dep-error alias reason)))]))]))))

(define (build-package-cache-create-proof
  [alias : (& alias str)]
  [subdir : (& str)]
  [attempt : (&mut stage cache_tx.Stage)]
  [key : (& key package_cache_core.PackageCacheKey)]
  [checkout : (& BuildPackageCheckout)]
  [fetch : (& BuildPackageCacheFetch)])
  (:cold) : ResultBuildPackageCheckpoint
  (let
    [cancel : (-> cache_tx.Checkpoint bool) fetch.cancel]
    [stage : (& stage str) (cache_tx.stage-path attempt)]
    [_
      (try
        (build-package-cache-checkpoint cancel cache_tx.ReadProof alias stage))]
    [_
      (try
        (build-package-cache-checkpoint
          cancel
          cache_tx.ValidateInventory
          alias
          stage))]
    [inventory (& checkout.inventory)]
    (match (cache_inventory.package-inventory-verify
      (& (cache_tx.stage-checkout attempt cancel cache_tx.ValidateInventory))
      (& key.commit)
      (& checkout.raw)
      inventory
      false)
      [(Err failure)
        (return
          (Err
            (build-package-failure
              (if failure.unavailable
                CacheAdmission
                CacheIntegrity)
              (string.copy stage)
              (build-git-dep-error
                alias
                (cache_inventory.verification-message
                  (& failure)
                  (& failure.path))))))]
      [(Ok _) unit])
    (unless
      (package_cache_core.package-cache-manifest-regular? stage subdir)
      (return
        (Err
          (build-package-failure
            CacheAdmission
            (string.copy stage)
            (build-git-dep-error
              alias
              (str_cat.str-cat-scoped
                "fetched package is missing "
                (git_remote.manifest-relative-path subdir)))))))
    (let
      [_
        (try
          (build-package-validate-fetched-manifest alias stage subdir inventory))]
      [problem
        (cache_tx.write-proofs!
          attempt
          key
          (& checkout.raw)
          (& checkout.encoded)
          cancel)]
      [path (cache_tx.stage-path attempt)]
      (if (string.eq (& problem) "")
        (Ok unit)
        (Err (build-package-cache-problem alias path problem))))))

(define (build-package-cache-problem
  [alias : (& str)]
  [path : (& str)]
  [message : String]) : BuildPackageFailure
  (build-package-failure
    CacheAdmission
    (string.copy path)
    (build-git-dep-error alias message)))

(define (build-package-cache-finish
  [attempt : (&mut git_events.Attempt)]
  [path : (& str)]
  [result : ResultBuildPackageString]
  [cleanup : String]) : ResultBuildPackageString
  (when (string.eq (& cleanup) "") (return result))
  (set! attempt.cleanup-failed true)
  (match result
    [(Err (or (CacheFailure diag) (PackageFailure diag)))
      (Err
        (CacheFailure
          (box
            (compiler_diagnostic.compiler-diagnostic-with-message
              (& (deref diag))
              (cache_tx.join-errors
                (compiler_diagnostic.compiler-diagnostic-message-ref
                  (& (deref diag)))
                (& cleanup))))))]
    [(Err (FetchedManifestFailure alias diag source))
      (Err
        (FetchedManifestFailure
          alias
          (box
            (compiler_diagnostic.compiler-diagnostic-with-message
              (& (deref diag))
              (cache_tx.join-errors
                (compiler_diagnostic.compiler-diagnostic-message-ref
                  (& (deref diag)))
                (& cleanup))))
          source))]
    [(Err failure)
      (Err
        (OperationalFailure
          (cache_tx.join-errors
            (& (build-package-render-failure failure))
            (& cleanup))))]
    [(Ok _)
      (Err
        (build-package-failure
          CacheAdmission
          (string.copy path)
          (str_cat.str-cat-scoped "build: " cleanup)))]))

;; Report only the operation. A failed open may already have closed the
;; directory, and build-package-cache-parent-close reports that close.
(define (build-package-cache-parent-error [dir : (& rooted.Directory)]) : String
  (let
    [status : rooted.Status (rooted.directory-status dir)]
    (if (rooted.ok? status.operation)
      (cache_tx.status-error
        "check cache parent ownership"
        (rooted.Status (rooted.directory-control dir) rooted.Closed))
      (cache_tx.status-error
        "open cache parent"
        (rooted.Status status.operation rooted.Closed)))))

;; Close a cache parent once. A failed open records its own close, and the
;; explicit close then returns Closed, so keep the recorded result.
(define (build-package-cache-parent-close [dir : (&mut rooted.Directory)]) : String
  (let
    [recorded : rooted.Outcome (rooted.directory-status dir).close]
    [closed : rooted.Outcome (rooted.close-directory! dir)]
    (cache_tx.status-error
      "cache parent"
      (rooted.Status
        rooted.Ok
        (match closed
          [(Closed) recorded]
          [_ closed])))))

(define (build-package-cache-record-proof
  [sources : (&mut package_cache_core.PackageSourceInputs)]
  [attempt : (&mut git_events.Attempt)]
  [alias : (& str)]
  [entry : (& str)]
  [proof : (& package_cache_core.PackageVerifiedInventory)]
  [publication : cache_tx.Publication]) : unit
  (package_cache_core.package-source-inputs-add!
    sources
    (& (load.compiler-load-canonical-path entry))
    (& proof.digest)
    (& proof.records))
  (match attempt.step
    [(Inactive) unit]
    [_
      (git_events.progress! alias (& attempt.pin) "admission")
      (git_events.progress!
        alias
        (& attempt.pin)
        (match publication
          [(Published) "publication"]
          [(ReusedWinner) "winner-reuse"]))
      (set! attempt.step (Accepted))])
  (build-git-cache-event!
    alias
    (match publication
      [(Published) "published"]
      [(ReusedWinner) "hit"])))

;; The initial exact hit and a named pin's winner must pass the same
;; manifest and cancellation checks before exposing the verified proof.
(define (build-package-cache-reuse
  [sources : (&mut package_cache_core.PackageSourceInputs)]
  [attempt : (&mut git_events.Attempt)]
  [alias : (& str)]
  [entry : (& str)]
  [subdir : (& str)]
  [proof : (& package_cache_core.PackageVerifiedInventory)]
  [cancel : (-> cache_tx.Checkpoint bool)]) : ResultBuildPackageCheckpoint
  (try
    (build-package-validate-fetched-manifest
      alias
      entry
      subdir
      (& proof.records)))
  (try (build-package-cache-checkpoint cancel cache_tx.ReuseWinner alias entry))
  (build-package-cache-record-proof
    sources
    attempt
    alias
    entry
    proof
    (ReusedWinner))
  (Ok unit))

(define (build-package-cache-inventory-admission
  [entry : (& str)]
  [key : (& package_cache_core.PackageCacheKey)]
  [checkout : (cache_inventory.Checkout dir)]) : cache_tx.Admission
  (match (package_cache_core.package-cache-verify-checkout entry key checkout)
    [(Err failure)
      (let
        [message
          (cache_inventory.verification-message (& failure) (& failure.path))]
        (if failure.unavailable
          (Unavailable message)
          (Invalid message)))]
    [(Ok proof) (Admitted proof)]))

(define (build-package-cache-complete-stage
  [sources : (&mut package_cache_core.PackageSourceInputs)]
  [attempt : (&mut attempt git_events.Attempt)]
  [alias : (& alias str)]
  [dep : (& dependency BuildGitDependency)]
  [expected : (& str)]
  [fetch : (& BuildPackageCacheFetch)]
  [destination-path : (& str)]
  [destination : (& rooted.Directory)]
  [staging : (& rooted.Directory)]
  [stage : (&mut stage cache_tx.Stage)]) : ResultBuildPackageString
  (let
    [path : String (string.copy (cache_tx.stage-path stage))]
    [cancel : (-> cache_tx.Checkpoint bool) fetch.cancel]
    [populate fetch.source.populate]
    [_
      (try
        (build-package-cache-checkpoint cancel cache_tx.Populate alias (& path)))]
    [checkout : BuildPackageCheckout
      (try
        (populate
          (string.copy alias)
          dep
          (cache_tx.stage-directory stage)
          (string.copy (& path))
          cancel
          attempt))]
    [commit : String (string.copy (& checkout.commit))]
    [_ (set! attempt.step (Admission))]
    [_
      (try
        (build-package-cache-checkpoint
          cancel
          cache_tx.ValidateCheckout
          alias
          (& path)))]
    (unless
      (or (string.eq expected "") (string.eq expected (& commit)))
      (return
        (Err
          (build-package-failure
            CacheIntegrity
            (string.copy (& path))
            (build-git-dep-error
              alias
              (if (events.machine?)
                "checkout commit does not match the requested revision"
                (string.concat5-borrowed
                  "checkout commit mismatch: expected `"
                  expected
                  "`, observed `"
                  (& commit)
                  "`")))))))
    (let
      [key : package_cache_core.PackageCacheKey
        (package_cache_core.PackageCacheKey
          (string.copy (& dep.remote))
          (string.copy (& commit)))]
      [component : String
        (package_cache_core.package-cache-entry-component (& key))]
      [entry : String (fs.path-join destination-path (& component))]
      (when
        (string.eq expected "")
        (try
          (build-package-cache-checkpoint
            cancel
            cache_tx.ValidateWinner
            alias
            (& entry)))
        (match (cache_tx.lookup
          destination
          (& component)
          (& entry)
          (& key)
          cancel
          build-package-cache-inventory-admission)
          [(CompleteHit proof)
            (try
              (build-package-cache-reuse
                sources
                attempt
                alias
                (& entry)
                (& dep.subdir)
                (& proof)
                cancel))
            (return (Ok commit))]
          [(Miss _) (build-git-cache-event! alias "miss")]
          [(PartialOrCorrupt _ _) (build-git-cache-event! alias "corrupt")]
          [(Unavailable message)
            (return (Err (build-package-cache-problem alias (& entry) message)))]))
      (let
        [_
          (try
            (build-package-cache-create-proof
              alias
              (& dep.subdir)
              stage
              (& key)
              (& checkout)
              fetch))]
        (set! attempt.step (Publishing))
        (match (cache_tx.publish!
          stage
          staging
          destination
          destination-path
          (& component)
          (& key)
          cancel
          build-package-cache-inventory-admission)
          [(Ok published)
            (try
              (build-package-validate-fetched-manifest
                alias
                (& entry)
                (& dep.subdir)
                (& published.proof.records)))
            (build-package-cache-record-proof
              sources
              attempt
              alias
              (& entry)
              (& published.proof)
              published.outcome)
            (Ok commit)]
          [(Err message)
            (when
              (string.contains (& message) "validate cache stage: ")
              (set! attempt.step (Admission)))
            (Err (build-package-cache-problem alias (& entry) message))])))))

;; The loader normalizes the checkout while rooted I/O retains the
;; original spelling. Match both, including mixed separators, without
;; normalizing unrelated text in the diagnostic.
(define (build-package-cache-stage-at?
  [text : (& str)]
  [at : i64]
  [stage : (& str)])
  (:cold) : bool
  (let
    [n (string.string-length stage)]
    (when (or (= n 0) (> (+ at n) (string.string-length text))) (return false))
    (for [i (iterator.range 0 n)]
      (let
        [a (string.string-ref text (+ at i))]
        [b (string.string-ref stage i)]
        (unless
          (or (= a b) (and (fs.path-separator? a) (fs.path-separator? b)))
          (return false))))
    true))

(define (build-package-cache-public-text
  [text : (& str)]
  [stage : (& str)]
  [normalized : (& str)])
  (:cold) : String
  (let
    [out (text_buf.empty)]
    [end (string.string-length text)]
    [at : i64 0]
    [start : i64 0]
    (while (< at end)
      (let
        [width
          (cond
            [(build-package-cache-stage-at? text at stage)
              (string.string-length stage)]
            [(build-package-cache-stage-at? text at normalized)
              (string.string-length normalized)]
            [else 0])]
        (if (= width 0)
          (+= at 1)
          (begin
            (set!
              out
              (text_buf.append out (string.substring text start (- at start))))
            (set! out (text_buf.append out "<checkout>"))
            (+= at width)
            (set! start at)))))
    (text_buf.render
      (text_buf.append out (string.substring text start (- end start))))))

(define (build-package-cache-public-label
  [label : (& compiler_diagnostic.CompilerDiagnosticMaybeString)]
  [stage : (& str)]
  [normalized : (& str)])
  (:cold) : compiler_diagnostic.CompilerDiagnosticMaybeString
  (match label
    [(CompilerDiagnosticSomeString text)
      (CompilerDiagnosticSomeString
        (build-package-cache-public-text text stage normalized))]
    [CompilerDiagnosticNoString CompilerDiagnosticNoString]))

(define (build-package-cache-public-path
  [path : (& str)]
  [stage : (& str)]
  [normalized : (& str)])
  (:cold) : String
  (let
    [public (build-package-cache-public-text path stage normalized)]
    (if (or
      (string.eq (& public) "<checkout>/typelisp.pkg")
      (string.eq (& public) "<checkout>\\typelisp.pkg"))
      "typelisp.pkg"
      public)))

;; Preserve the code, category, positions and fetched source while
;; relocating every display path before human or machine rendering.
(define (build-package-cache-public-diagnostic!
  [diag : (&mut compiler_diagnostic.CompilerDiagnostic)]
  [stage : (& str)])
  (:cold) : unit
  (let
    [normalized (fs.path-normalize stage)]
    (set!
      diag.message
      (build-package-cache-public-text (& diag.message) stage (& normalized)))
    (set!
      diag.primary.path
      (build-package-cache-public-path
        (& diag.primary.path)
        stage
        (& normalized)))
    (set!
      diag.help
      (build-package-cache-public-label (& diag.help) stage (& normalized)))
    (for [i (iterator.range 0 diag.secondary.len)]
      (let
        [item (&mut (array-ref diag.secondary.slots i))]
        (set!
          item.span.path
          (build-package-cache-public-path
            (& item.span.path)
            stage
            (& normalized)))
        (set!
          item.label
          (build-package-cache-public-label (& item.label) stage (& normalized)))
        (set!
          item.macro-name
          (build-package-cache-public-label
            (& item.macro-name)
            stage
            (& normalized)))))
    (for [i (iterator.range 0 diag.notes.len)]
      (set!
        (array-ref diag.notes.slots i)
        (build-package-cache-public-text
          (& (array-ref diag.notes.slots i))
          stage
          (& normalized))))
    (for [i (iterator.range 0 diag.fixes.len)]
      (let
        [fix (&mut (array-ref diag.fixes.slots i))]
        (set!
          fix.title
          (build-package-cache-public-text (& fix.title) stage (& normalized)))
        (for [j (iterator.range 0 fix.edits.len)]
          (let
            [edit (&mut (array-ref fix.edits.slots j))]
            (set!
              edit.span.path
              (build-package-cache-public-path
                (& edit.span.path)
                stage
                (& normalized)))
            (set!
              edit.replacement
              (build-package-cache-public-text
                (& edit.replacement)
                stage
                (& normalized)))))))))

(define (build-package-cache-public-result
  [result : ResultBuildPackageString]
  [stage : (& str)]) : ResultBuildPackageString
  (match result
    [(Err (FetchedManifestFailure alias diag source))
      (build-package-cache-public-diagnostic! (&mut (deref diag)) stage)
      (Err (FetchedManifestFailure alias diag source))]
    [(Err (or (CacheFailure diag) (PackageFailure diag)))
      (build-package-cache-public-diagnostic! (&mut (deref diag)) stage)
      (Err (CacheFailure diag))]
    [(Err (OperationalFailure message))
      (Err
        (OperationalFailure
          (build-package-cache-public-text
            (& message)
            stage
            (& (fs.path-normalize stage)))))]
    [_ result]))

(define (build-package-cache-run-stage
  [sources : (&mut package_cache_core.PackageSourceInputs)]
  [attempt : (&mut git_events.Attempt)]
  [alias : (& str)]
  [dep : (& BuildGitDependency)]
  [expected : (& str)]
  [fetch : (& BuildPackageCacheFetch)]
  [destination-path : (& str)]
  [destination : (& rooted.Directory)]
  [staging-path : (& str)]
  [staging : (& rooted.Directory)]) : ResultBuildPackageString
  (match (cache_tx.begin-stage staging staging-path fetch.cancel)
    [(CleanupFailed message)
      (set! attempt.cleanup-failed true)
      (Err (build-package-cache-problem alias destination-path message))]
    [(Err message)
      (set!
        attempt.interrupted
        (build-package-publication-cancelled? fetch.mask))
      (Err (build-package-cache-problem alias destination-path message))]
    [(Ok claimed)
      (with
        ([stage claimed cache_tx.drop-stage])
        (let
          [result : ResultBuildPackageString
            (build-package-cache-complete-stage
              sources
              attempt
              alias
              dep
              expected
              fetch
              destination-path
              destination
              staging
              (&mut stage))]
          ;; Capture a stop before unconditional cleanup. A later interrupt
          ;; must not replace an earlier failure or undo a committed rename.
          [_
            (match result
              [(Err _)
                (set!
                  attempt.interrupted
                  (and
                    (not (cache_tx.committed? (& stage)))
                    (build-package-publication-cancelled? fetch.mask)))]
              [(Ok _) unit])]
          [cleanup : String (cache_tx.finish! (&mut stage) staging)]
          (build-package-cache-finish
            attempt
            destination-path
            (build-package-cache-public-result
              result
              (cache_tx.stage-path (& stage)))
            cleanup)))]))

(define (build-package-cache-populate
  [sources : (&mut package_cache_core.PackageSourceInputs)]
  [attempt : (&mut git_events.Attempt)]
  [alias : (& str)]
  [dep : (& BuildGitDependency)]
  [expected : (& str)]
  [fetch : (& BuildPackageCacheFetch)]
  [root-path : (& str)]
  [root : (& rooted.Directory)]
  [destination-path : (& str)]
  [destination : (& rooted.Directory)]) : ResultBuildPackageString
  (set! attempt.step (Staging))
  (let
    [path : String (package_cache_core.package-cache-staging-root root-path)]
    [_
      (match (build-package-cache-checkpoint
        fetch.cancel
        cache_tx.StagingParent
        alias
        destination-path)
        [(Ok _) unit]
        [(Err failure)
          (set! attempt.interrupted true)
          (return (Err failure))])]
    (with
      ([staging
          (cache_tx.open-parent
            root
            (& package_cache_core.package-cache-staging-component))
          rooted.drop-directory])
      (let
        [error : String (build-package-cache-parent-error (& staging))]
        [result : ResultBuildPackageString
          (if (string.eq (& error) "")
            (build-package-cache-run-stage
              sources
              attempt
              alias
              dep
              expected
              fetch
              destination-path
              destination
              (& path)
              (& staging))
            (Err (build-package-cache-problem alias destination-path error)))]
        (build-package-cache-finish
          attempt
          destination-path
          result
          (build-package-cache-parent-close (&mut staging)))))))

;; `--offline` cannot resolve a tag or branch pin without a matching lock row.
(define (build-package-offline-pin-failure
  [path : String]
  [alias : (& str)]
  [dep : (& BuildGitDependency)])
  (:cold) : BuildPackageFailure
  (build-package-failure
    DependencyPolicy
    path
    (str_cat.str-cat-scoped
      "build: dependency `"
      (string.copy alias)
      "` pins "
      (string.copy (& dep.pin-kind))
      " `"
      (string.copy (& dep.pin-value))
      "`; --offline cannot resolve it without a matching typelisp.lock row")))

;; `--offline` and `--frozen` neither fetch nor repair a cache entry. The
;; failure names the alias, exact commit, and entry path; the remote URL, which
;; may carry credentials, is left out.
(define (build-package-offline-source-failure
  [kind : compiler_diagnostic.CompilerPackageKind]
  [entry : (& str)]
  [alias : (& str)]
  [commit : (& str)]
  [problem : String]
  [policy : (& pkg_policy.PackagePolicy)])
  (:cold) : BuildPackageFailure
  (build-package-failure
    kind
    (string.copy entry)
    (str_cat.str-cat-scoped
      "build: dependency `"
      (string.copy alias)
      "` at commit "
      (string.copy commit)
      ": package cache entry "
      problem
      "; "
      (if (pkg_policy.package-policy-frozen? policy)
        "--frozen"
        "--offline")
      " cannot fetch or repair it; run `typelisp fetch` online first")))

(define (build-package-cache-path-kind [path : (& str)]) : fs.FsFileKind
  (match (fs.try-file-kind-no-follow path)
    [(OkFsFileKind kind) kind]
    [(ErrFsFileKind _) (FsFileOther)]))

;; `--frozen` changes nothing in the source cache: no root, parent, guard, or
;; lease is created. The entry, its guard, and its lease must already exist;
;; locking existing files writes no bytes. Lookup still verifies the entry.
(define (build-package-cache-frozen-check
  [alias : (& str)]
  [root-path : (& str)]
  [dep : (& BuildGitDependency)]
  [expected : (& str)]
  [policy : (& pkg_policy.PackagePolicy)])
  (:cold) : ResultBuildPackageString
  (let
    [entry : String
      (fs.path-join
        (& (package_cache_core.package-cache-git-dir root-path))
        (&
          (package_cache_core.package-cache-entry-component
            (&
              (package_cache_core.PackageCacheKey
                (string.copy (& dep.remote))
                (string.copy expected))))))]
    [present : bool
      (and
        (not (string.eq expected ""))
        (fs.file-kind-directory? (build-package-cache-path-kind (& entry)))
        (fs.file-kind-regular?
          (build-package-cache-path-kind
            (& (str_cat.str-cat-scoped (string.copy (& entry)) ".lock"))))
        (fs.file-kind-regular?
          (build-package-cache-path-kind
            (& (package_cache_core.package-cache-lease-path (& entry))))))]
    (if present
      (Ok "")
      (Err
        (build-package-offline-source-failure
          CacheAdmission
          (& entry)
          alias
          expected
          "is missing"
          policy)))))

(define (build-package-cache-resolve
  [sources : (&mut package_cache_core.PackageSourceInputs)]
  [attempt : (&mut git_events.Attempt)]
  [alias : (& str)]
  [dep : (& BuildGitDependency)]
  [expected : (& str)]
  [fetch : (& BuildPackageCacheFetch)]
  [root-path : (& str)]
  [root : (& rooted.Directory)]
  [destination-path : (& str)]
  [destination : (& rooted.Directory)]) : ResultBuildPackageString
  (if (string.eq expected "")
    (if (pkg_policy.package-policy-offline? (& fetch.policy))
      (Err
        (build-package-offline-pin-failure (string.copy root-path) alias dep))
      (build-package-cache-populate
        sources
        attempt
        alias
        dep
        expected
        fetch
        root-path
        root
        destination-path
        destination))
    (let
      [key : package_cache_core.PackageCacheKey
        (package_cache_core.PackageCacheKey
          (string.copy (& dep.remote))
          (string.copy expected))]
      [component : String
        (package_cache_core.package-cache-entry-component (& key))]
      [entry : String (fs.path-join destination-path (& component))]
      [_
        (try
          (build-package-cache-checkpoint
            fetch.cancel
            cache_tx.ValidateWinner
            alias
            (& entry)))]
      (match (cache_tx.lookup
        destination
        (& component)
        (& entry)
        (& key)
        fetch.cancel
        build-package-cache-inventory-admission)
        [(CompleteHit proof)
          (try
            (build-package-cache-reuse
              sources
              attempt
              alias
              (& entry)
              (& dep.subdir)
              (& proof)
              fetch.cancel))
          (Ok (string.copy expected))]
        [(Miss _)
          (build-git-cache-event! alias "miss")
          (when
            (pkg_policy.package-policy-offline? (& fetch.policy))
            (return
              (Err
                (build-package-offline-source-failure
                  CacheAdmission
                  (& entry)
                  alias
                  expected
                  "is missing"
                  (& fetch.policy)))))
          (build-package-cache-populate
            sources
            attempt
            alias
            dep
            expected
            fetch
            root-path
            root
            destination-path
            destination)]
        [(Unavailable message)
          (Err (build-package-cache-problem alias (& entry) message))]
        [(PartialOrCorrupt _ reason)
          (build-git-cache-event! alias "corrupt")
          (when
            (pkg_policy.package-policy-offline? (& fetch.policy))
            (return
              (Err
                (build-package-offline-source-failure
                  CacheIntegrity
                  (& entry)
                  alias
                  expected
                  (str_cat.str-cat-scoped "is corrupt (" reason ")")
                  (& fetch.policy)))))
          (match (build-package-cache-populate
            sources
            attempt
            alias
            dep
            expected
            fetch
            root-path
            root
            destination-path
            destination)
            [(Ok commit) (Ok commit)]
            [(Err failure)
              (Err
                (build-package-failure
                  CacheIntegrity
                  entry
                  (str_cat.str-cat-scoped
                    "build: corrupt package cache entry: "
                    reason
                    "\n"
                    (build-package-render-failure failure))))])]))))

(define (build-package-cache-under-root
  [sources : (&mut package_cache_core.PackageSourceInputs)]
  [attempt : (&mut git_events.Attempt)]
  [alias : (& str)]
  [dep : (& BuildGitDependency)]
  [expected : (& str)]
  [fetch : (& BuildPackageCacheFetch)]
  [root-path : (& str)]
  [root : (& rooted.Directory)]) : ResultBuildPackageString
  (let
    [path : String (package_cache_core.package-cache-git-dir root-path)]
    [_
      (try
        (build-package-cache-checkpoint
          fetch.cancel
          cache_tx.DestinationParent
          alias
          (& path)))]
    (with
      ([destination
          (cache_tx.open-parent
            root
            (& package_cache_core.package-cache-git-component))
          rooted.drop-directory])
      (let
        [error : String (build-package-cache-parent-error (& destination))]
        [result : ResultBuildPackageString
          (if (string.eq (& error) "")
            (build-package-cache-resolve
              sources
              attempt
              alias
              dep
              expected
              fetch
              root-path
              root
              (& path)
              (& destination))
            (Err (build-package-cache-problem alias (& path) error)))]
        (build-package-cache-finish
          attempt
          (& path)
          result
          (build-package-cache-parent-close (&mut destination)))))))

(defstruct BuildCachedGitCheckout
  (path String)
  (commit String))

(defenum ResultBuildCachedGitCheckout
  (:must-use)
  (Ok BuildCachedGitCheckout)
  (Err BuildPackageFailure))

(define (build-package-cache-transaction
  [sources : (&mut package_cache_core.PackageSourceInputs)]
  [attempt : (&mut git_events.Attempt)]
  [path : (& str)]
  [alias : (& str)]
  [dep : (& BuildGitDependency)]
  [expected : (& str)]
  [policy : (& pkg_policy.PackagePolicy)]
  [source : BuildPackageCacheSource]
  [mask : i64])
  (:cold) : ResultBuildPackageString
  (let
    [injected source.cancel]
    [os-polls : i64 0]
    [p
      (unsafe
        (ptr->int (ptr-addr-of os-polls)))]
    [cancel
      (lambda ([phase : cache_tx.Checkpoint]) : bool
        (or
          (injected phase)
          (and
            (match phase
              [(or (ValidateInventory) (ValidateStage))
                (unsafe
                  (let
                    [cell : (MutPtr i64) (int->ptr p : (MutPtr i64))]
                    [n (ptr-read cell)]
                    (ptr-write! cell (+ n 1))
                    (= (bit-and n 63) 0)))]
              [_
                (unsafe
                  (ptr-write! (int->ptr p : (MutPtr i64)) 0))
                true])
            (build-package-publication-cancelled? mask))))]
    [fetch
      (BuildPackageCacheFetch
        (pkg_policy.clone-package-policy policy)
        source
        mask
        cancel)]
    [_ (try (build-package-cache-checkpoint cancel cache_tx.Root alias path))]
    [_
      (if (pkg_policy.package-policy-frozen? (& fetch.policy))
        (try
          (build-package-cache-frozen-check
            alias
            path
            dep
            expected
            (& fetch.policy)))
        (try (build-ensure-package-cache-root path alias)))]
    (with
      ([root
          (rooted.open-root
            path
            (lambda () : bool
              (cancel cache_tx.Root)))
          rooted.drop-directory])
      (let
        [error : String (build-package-cache-parent-error (& root))]
        [result : ResultBuildPackageString
          (if (string.eq (& error) "")
            (build-package-cache-under-root
              sources
              attempt
              alias
              dep
              expected
              (& fetch)
              path
              (& root))
            (Err (build-package-cache-problem alias path error)))]
        (build-package-cache-finish
          attempt
          path
          result
          (build-package-cache-parent-close (&mut root)))))))

;; The monitor spans the whole transaction, including all early returns,
;; stage cleanup and parent closes. Only the scalar token and the injected
;; poll cross the synchronous callback boundary.
(define (build-fetch-github-dependency-cached
  [sources : (&mut package_cache_core.PackageSourceInputs)]
  [manifest-dir : (& str)]
  [alias : (& str)]
  [dep : (& BuildGitDependency)]
  [expected : (& str)]
  [policy : (& pkg_policy.PackagePolicy)]
  [source : BuildPackageCacheSource])
  (:cold) : ResultBuildCachedGitCheckout
  (let
    [configured : String (build-configured-package-cache-root manifest-dir)]
    [path : String
      (build-effective-package-cache-root manifest-dir (& configured))]
    [attempt
      (git_events.new-attempt
        (cond
          [(build-git-dep-rev? dep) (ExactId)]
          [(string.eq (& dep.pin-kind) "tag") (Tag)]
          [else (Branch)]))]
    [mask (build-package-publication-cancel-enter)]
    (when
      (< mask 0)
      (return
        (Err
          (OperationalFailure
            (build-git-dep-error alias "could not monitor cancellation")))))
    (let
      [result
        (build-package-cache-transaction
          sources
          (&mut attempt)
          (& path)
          alias
          dep
          expected
          policy
          source
          mask)]
      [interrupted
        (cfg
          windows
          false
          (and (events.machine?) (build-checkout-consume-cancel! mask)))]
      [status (build-package-publication-cancel-leave mask)]
      [closed
        (build-package-cache-finish
          (&mut attempt)
          (& path)
          result
          (if (= status 1)
            "failed to restore cancellation delivery"
            ""))]
      [_
        (git_events.finish!
          alias
          (& attempt)
          (match (& closed)
            [(Ok _) true]
            [(Err _) false]))]
      [commit : String (try closed)]
      ;; A late interrupt stops the command, but the cache entry is already
      ;; committed and the acquisition report describes that transaction.
      [_
        (when
          (or interrupted (= status 130))
          (return
            (Err
              (OperationalFailure
                (build-git-dep-error alias "checkout interrupted")))))]
      [relative-root : String
        (if (string.eq (& configured) "")
          (build-package-cache-relative-root)
          configured)]
      [key : package_cache_core.PackageCacheKey
        (package_cache_core.PackageCacheKey
          (string.copy (& dep.remote))
          (string.copy (& commit)))]
      (Ok
        (BuildCachedGitCheckout
          (load.compiler-load-normalize-path
            (package_cache_core.package-cache-entry-path
              (& relative-root)
              (& key)))
          commit)))))

(define (build-resolve-github-dependency-from-lock
  [sources : (&mut package_cache_core.PackageSourceInputs)]
  [manifest-dir : (& str)]
  [alias : (& str)]
  [dep : BuildGitDependency]
  [activation : (& package_dep_core.PackageDepActivation)]
  [entry : package_lock_core.PackageLockEntry]
  [policy : (& pkg_policy.PackagePolicy)])
  (:cold) : ResultBuildResolvedGitDependency
  (let
    [row : package_lock_core.PackageLockEntry entry]
    [locked-dep : BuildGitDependency
      (build-git-dependency-at-commit (& dep) (string.copy (& row.commit)))]
    [checkout : BuildCachedGitCheckout
      (try
        (build-fetch-github-dependency-cached
          sources
          manifest-dir
          alias
          (& locked-dep)
          (& row.commit)
          policy
          (BuildPackageCacheSource
            cache_tx.never-cancelled
            build-package-cache-checkout)))]
    [dep-root : String
      (if (string.eq (& dep.subdir) "")
        checkout.path
        (load.compiler-load-normalize-path
          (load.compiler-load-join-root-path
            checkout.path
            (string.copy (& dep.subdir)))))]
    (package_lock_core.package-lock-event!
      (& (build-package-lock-path (string.copy manifest-dir)))
      alias
      "replayed")
    (set!
      row.activation
      (package_dep_core.clone-package-dep-activation activation))
    (Ok (BuildResolvedGitDependency dep-root row))))

(define (build-resolve-github-dependency-without-lock
  [sources : (&mut package_cache_core.PackageSourceInputs)]
  [manifest-dir : (& str)]
  [alias : (& str)]
  [dep : BuildGitDependency]
  [activation : (& package_dep_core.PackageDepActivation)]
  [policy : (& pkg_policy.PackagePolicy)])
  (:cold) : ResultBuildResolvedGitDependency
  (let
    [expected : String
      (if (build-git-dep-rev? (& dep))
        (string.copy (& dep.pin-value))
        "")]
    [checkout : BuildCachedGitCheckout
      (try
        (build-fetch-github-dependency-cached
          sources
          manifest-dir
          alias
          (& dep)
          (& expected)
          policy
          (BuildPackageCacheSource
            cache_tx.never-cancelled
            build-package-cache-checkout)))]
    [dep-root : String
      (if (string.eq (& dep.subdir) "")
        checkout.path
        (load.compiler-load-normalize-path
          (load.compiler-load-join-root-path
            checkout.path
            (string.copy (& dep.subdir)))))]
    [entry
      (try
        (build-package-lock-entry
          manifest-dir
          alias
          (& dep)
          (package_dep_core.clone-package-dep-activation activation)
          checkout.commit))]
    (Ok (BuildResolvedGitDependency dep-root entry))))

(define (build-resolve-github-dependency
  [sources : (&mut package_cache_core.PackageSourceInputs)]
  [manifest-dir : (& str)]
  [alias : (& str)]
  [dep : BuildGitDependency]
  [activation : (& package_dep_core.PackageDepActivation)]
  [lock-entries : (& package_lock_entry_vec.Vec)]
  [policy : (& pkg_policy.PackagePolicy)])
  (:cold) : ResultBuildResolvedGitDependency
  (if (pkg_policy.package-policy-update? policy)
    (build-resolve-github-dependency-without-lock
      sources
      manifest-dir
      alias
      dep
      activation
      policy)
    (if (pkg_policy.package-policy-locked? policy)
      (let
        [entry
          (try
            (build-package-require-lock-entry
              manifest-dir
              lock-entries
              alias
              (& dep)
              activation))]
        (build-resolve-github-dependency-from-lock
          sources
          manifest-dir
          alias
          dep
          activation
          entry
          policy))
      (match (build-package-lock-matching-entry lock-entries alias (& dep))
        [(Some entry)
          (build-resolve-github-dependency-from-lock
            sources
            manifest-dir
            alias
            dep
            activation
            entry
            policy)]
        [(No)
          (build-resolve-github-dependency-without-lock
            sources
            manifest-dir
            alias
            dep
            activation
            policy)]))))

(define (build-package-dep-active?
  [dep : (& load.CompilerPkgDep)]
  [context : package_dep_core.PackageDepContext]
  [target : target_cfg.CompilerTargetCfg])
  (:cold) : bool
  (package_dep_core.package-dep-active?
    (& dep.activation)
    context
    (& (target_cfg.compiler-target-name target))))

;; `--locked` compares the full declared remote contract with the lock before
;; any source, cache, or Git work. Every declared remote dependency, active or
;; not, in either context and for every target, needs a row with its exact
;; alias, URL, pin, and activation; any other row is surplus. It reads only the
;; manifest declarations and the parsed rows, so it needs no cache root.
(define (build-package-locked-preflight
  [manifest-dir : (& str)]
  [state : (& BuildPackageLockState)]
  [deps : (& load.CompilerPkgDepList)])
  (:cold) : ResultBuildPackageString
  (let
    [matched : i64 0]
    (for [index (iterator.range 0 (load.compiler-pkg-dep-list-count deps))]
      (let
        [dep : load.CompilerPkgDep (load.compiler-pkg-dep-list-at deps index)]
        (when
          dep.remote
          (let
            [git-dep
              (try
                (build-parse-git-dependency
                  manifest-dir
                  (string.copy (& dep.alias))
                  (string.copy (& dep.path))
                  (string.copy (& dep.subdir))))]
            [_
              (try
                (build-package-require-lock-entry
                  manifest-dir
                  (& state.entries)
                  (& dep.alias)
                  (& git-dep)
                  (& dep.activation)))]
            (+= matched 1)))))
    ;; Manifest and lock parsing both enforce unique aliases. Reject any
    ;; surplus direct row immediately (before any I/O); transitive `<pkg>/<alias>`
    ;; rows are verified once the dependency graph is walked.
    (let
      [direct : i64 0]
      (for [i (iterator.range 0 (package_lock_entry_vec.len (& state.entries)))]
        (when
          (or
            (= (load.compiler-pkg-dep-list-count deps) 0)
            (not
              (string.contains (& (array-ref state.entries.slots i).alias) "/")))
          (+= direct 1)))
      (if (= matched direct)
        (Ok "")
        (Err
          (build-package-failure
            LockMismatch
            (string.copy (& state.path))
            "build: package lock is stale; run with --update-lock to refresh typelisp.lock"))))))

(define (build-read-git-ref
  [dns : (& git_refs.SystemDns)]
  [dep : (& BuildGitDependency)]
  [mask : i64])
  (:cold) : git_refs.ResultCommit
  ;; The connector retains the poll callback for the lifetime of the lookup.
  (git_refs.resolve
    dns
    (& dep.remote)
    (& (user_config.user-config-github-refs-origin))
    (string.eq (& dep.pin-kind) "tag")
    (& dep.pin-value)
    (lambda () : bool
      (build-package-publication-cancelled? mask))))

;; Isolate packet, resolver and TLS storage per lookup. Only the result
;; survives the scratch arena, including when a later row fails.
(define (build-resolve-git-pin-remote
  [dns : (&mut git_refs.SystemDns)]
  [alias : (& str)]
  [dep : (& BuildGitDependency)])
  (:cold) : ResultBuildPackageString
  (let
    [mask (build-package-publication-cancel-enter)]
    (when
      (< mask 0)
      (return
        (Err
          (OperationalFailure
            (build-git-dep-error alias "could not monitor cancellation")))))
    (git_refs.load-dns! dns)
    (let
      [result
        (with-scratch
          ;; lint-allow: unused-unsafe -- only the Windows callbacks need it.
          (unsafe
            ;; unsafe: the connector dispatches through platform callbacks.
            ;; The poll only reads the cancellation state. Every exit closes
            ;; the exchange and revokes any Winsock token before reclaiming
            ;; socket storage. Only the cloned result survives this scope.
            (build-read-git-ref (& (deref dns)) dep mask)))]
      [cancelled (build-package-publication-cancelled? mask)]
      [status (build-package-publication-cancel-leave mask)]
      (when
        (or cancelled (!= status 0))
        (return
          (Err
            (OperationalFailure
              (build-git-dep-error alias "ref listing interrupted")))))
      (match result
        [(Ok commit) (Ok commit)]
        [(Err message)
          (Err (OperationalFailure (build-git-dep-error alias message)))]))))

;; Record a lock row for every declared remote dependency this command does not
;; activate, so the lock stays complete for every context and target. A `rev`
;; pin is its own commit; a tag or branch keeps its matching row, or (when
;; missing, stale, or refreshing) uses native smart HTTP discovery. Inactive
;; dependencies are never fetched, checked out, or admitted to the cache.
(define (build-package-lock-insert!
  [st : (&mut BuildPackageGraphState)]
  [path : String]
  [e : package_lock_core.PackageLockEntry])
  (:cold) : ResultBuildPackageString
  (match (package_lock_core.package-lock-entry-list-insert
    (replace! st.lock-entries (package_lock_entry_vec.new))
    e)
    [(Ok entries)
      (set! st.lock-entries entries)
      (set! st.has-remote true)
      (Ok "")]
    [(Err msg) (Err (build-package-failure DependencyGraph path msg))]))

(define (build-package-maybe-write-lock
  [controls : (& lock_controls.PackageLockTestControls)]
  [policy : (& pkg_policy.PackagePolicy)]
  [lock-state : BuildPackageLockState]
  [has-remote : bool]
  [entries : package_lock_entry_vec.Vec])
  (:cold) : ResultBuildPackageString
  (if (and
    (not (pkg_policy.package-policy-locked? policy))
    (or has-remote lock-state.has-lock))
    (build-write-package-lock controls lock-state entries)
    (Ok "")))

(define (build-package-resolve-deps-with-lock
  [sources : (&mut package_cache_core.PackageSourceInputs)]
  [manifest-dir : (& str)]
  [lock-entries : (& package_lock_entry_vec.Vec)]
  [policy : (& pkg_policy.PackagePolicy)]
  [deps : (& load.CompilerPkgDepList)]
  [context : package_dep_core.PackageDepContext]
  [prefix : (& str)]
  [prod : bool]
  [target : (& target_cfg.CompilerTargetCfg)]
  [out : (&mut load.CompilerPkgDepList)]
  [st : (&mut BuildPackageGraphState)])
  (:cold) : ResultBuildPackageString
  (let
    [nested (> (string.string-length prefix) 0)]
    [lpath (build-package-lock-path (string.copy manifest-dir))]
    [dns : git_refs.SystemDns (Unloaded)]
    [inact-err : ResultBuildPackageString (Ok "")]
    (for [pass (iterator.range 0 2)]
      (for [i (iterator.range 0 (load.compiler-pkg-dep-list-count deps))]
        (let
          [dep (load.compiler-pkg-dep-list-at deps i)]
          [active?
            (build-package-dep-active?
              (& dep)
              (package_dep_core.clone-package-dep-context (& context))
              (target_cfg.clone-compiler-target-cfg target))]
          [gh? dep.remote]
          (when
            (= (= pass 1) (or active? (and nested dep.activation.test-only)))
            (cond
              [(and (= pass 1) (not (and active? gh?)))
                (when
                  (or
                    active?
                    (build-package-dep-active?
                      (& dep)
                      (package_dep_core.PackageDepContext.TestContext)
                      (target_cfg.clone-compiler-target-cfg target)))
                  (set! (deref out) (load.compiler-pkg-dep-list-push out dep)))]
              [gh?
                (let
                  [la
                    (if nested
                      (str_cat.str-cat
                        (string.copy prefix)
                        "/"
                        (string.copy (& dep.alias)))
                      (string.copy (& dep.alias)))]
                  [act
                    (package_dep_core.clone-package-dep-activation
                      (& dep.activation))]
                  [gd
                    (try
                      (build-parse-git-dependency
                        manifest-dir
                        (string.copy (& la))
                        (string.copy (& dep.path))
                        (string.copy (& dep.subdir))))]
                  (when nested (set! act.test-only (not prod)))
                  (if active?
                    (let
                      [res
                        (try
                          (build-resolve-github-dependency
                            sources
                            manifest-dir
                            (& la)
                            gd
                            (& act)
                            lock-entries
                            policy))]
                      (try
                        (build-package-lock-insert!
                          st
                          (string.copy (& lpath))
                          res.lock-entry))
                      (set!
                        (deref out)
                        (load.compiler-pkg-dep-list-push
                          out
                          (load.CompilerPkgDep
                            dep.alias
                            (if nested
                              (load.compiler-load-canonical-path
                                (&
                                  (load.compiler-load-dependency-root
                                    manifest-dir
                                    res.dep-root)))
                              res.dep-root)
                            dep.subdir
                            false
                            dep.activation))))
                    (match (cond
                      [(pkg_policy.package-policy-locked? policy)
                        (match (build-package-require-lock-entry
                          manifest-dir
                          lock-entries
                          (& la)
                          (& gd)
                          (& act))
                          [(Ok e) (ResultBuildPackageString.Ok e.commit)]
                          [(Err err) (ResultBuildPackageString.Err err)])]
                      [(build-git-dep-rev? (& gd))
                        (ResultBuildPackageString.Ok
                          (string.copy (& gd.pin-value)))]
                      [else
                        (match (if (pkg_policy.package-policy-update? policy)
                          (No)
                          (build-package-lock-matching-entry
                            lock-entries
                            (& la)
                            (& gd)))
                          [(Some e) (ResultBuildPackageString.Ok e.commit)]
                          [(No)
                            (if (pkg_policy.package-policy-offline? policy)
                              (ResultBuildPackageString.Err
                                (build-package-offline-pin-failure
                                  (string.copy (& lpath))
                                  (& la)
                                  (& gd)))
                              (build-resolve-git-pin-remote
                                (&mut dns)
                                (& la)
                                (& gd)))])])
                      [(Ok commit)
                        (try
                          (build-package-lock-insert!
                            st
                            (string.copy (& lpath))
                            (try
                              (build-package-lock-entry
                                manifest-dir
                                (& la)
                                (& gd)
                                act
                                commit))))
                        unit]
                      [(Err err)
                        (unless
                          (pkg_policy.package-policy-offline? policy)
                          (return (Err err)))
                        (match (& inact-err)
                          [(Ok _) (set! inact-err (Err err))]
                          [(Err _) unit])])))]
              [else unit])))))
    inact-err))

;; Whether a manifest declares any test-only dependency, for any target.
(define (build-package-declares-test-only? [deps : (& load.CompilerPkgDeps)])
  (:cold) : bool
  (for [index
    (iterator.range 0 (load.compiler-pkg-dep-list-count (& deps.ordered)))]
    (let
      [dep : load.CompilerPkgDep
        (load.compiler-pkg-dep-list-at (& deps.ordered) index)]
      (when dep.activation.test-only (return true))))
  false)

(define (build-package-manifest-with-deps
  [manifest : load.CompilerPkgManifest]
  [deps : load.CompilerPkgDeps])
  (:cold) : load.CompilerPkgManifest
  (let
    [out : load.CompilerPkgManifest manifest]
    (set! out.deps deps)
    out))

(define (build-package-resolve-graph-after-worker
  [paths : (&mut cli_option.CompilerInvocationPaths)]
  [manifest-path : String]
  [manifest : load.CompilerPkgManifest]
  [context : package_dep_core.PackageDepContext]
  [target : target_cfg.CompilerTargetCfg])
  (:cold) : ResultBuildPackageResolvedGraph
  (set!
    paths.package-policy
    (pkg_policy.package-policy-after-worker (& paths.package-policy)))
  (set!
    manifest.lock-input
    (package_lock_core.package-edit-read-file
      (build-package-lock-path
        (load.compiler-load-dirname (string.copy (& manifest-path))))))
  (build-package-resolve-graph
    paths
    manifest-path
    (& manifest)
    context
    target
    true))

(define (build-package-fetched-deps
  [paths : cli_option.CompilerInvocationPaths]
  [manifest-path : String]
  [manifest : load.CompilerPkgManifest]
  [context : package_dep_core.PackageDepContext]
  [target : target_cfg.CompilerTargetCfg])
  (:cold) : build_run_core.ResultSourceToolPackageDeps
  (match (build-package-resolve-graph-after-worker
    (&mut paths)
    (string.copy (& manifest-path))
    manifest
    context
    target)
    [(Ok rman graph)
      (let
        [p (build-package-normalize-manifest-path manifest-path)]
        (load.compiler-load-session-set-graph-manifests!
          (& paths)
          (build-package-graph-manifest-inputs (& p) (& rman) (& graph.order))))
      (Ok rman.deps)]
    [(Err failure)
      (when
        (events.machine?)
        (build-package-print-failure failure)
        (return
          (Err (InvocationFailure "failed to build package dependencies"))))
      (Err (Reported (build-package-render-failure failure)))]))

(define (build-package-builder)
  (:cold) : build_run_core.SourceToolPackageBuilder
  (build_run_core.SourceToolPackageBuilder build-package-fetched-deps))

(define (build-package-normalize-manifest-path [manifest-path : String])
  (:cold) : String
  (load.compiler-load-normalize-path manifest-path))

(define (build-package-graph-node-vec-len [v : (& v BuildPackageGraphNodeVec)])
  (:cold) : i64
  v.len)

(define (build-package-graph-node-vec-capacity
  [v : (& v BuildPackageGraphNodeVec)])
  (:cold) : i64
  (array-length v.slots))

(define (build-package-graph-node-vec-with-capacity [capacity : i64])
  (:cold) : BuildPackageGraphNodeVec
  (let
    [cap : i64
      (if (< capacity 1)
        1
        capacity)]
    (BuildPackageGraphNodeVec (__tl_make-array BuildPackageGraphNode cap) 0)))

(define (build-package-graph-node-vec-at
  [v : (& v BuildPackageGraphNodeVec)]
  [index : i64])
  (:cold) : BuildPackageGraphNode
  (owned_view.compiler-owned-element-view v.slots index))

(define (build-package-graph-node-vec-copy-range!
  [dst : (&mut dst (__tl_dyn-array BuildPackageGraphNode))]
  [src : (__tl_dyn-array BuildPackageGraphNode)]
  [count : i64])
  (:cold) : unit
  (for [index (iterator.range 0 count)]
    (set!
      (array-ref dst index)
      (owned_view.compiler-owned-element-view src index))))

(define (build-package-graph-node-vec-grow [v : BuildPackageGraphNodeVec])
  (:cold) : BuildPackageGraphNodeVec
  (let
    [count : i64 (build-package-graph-node-vec-len v)]
    [bigger : (__tl_dyn-array BuildPackageGraphNode)
      (__tl_make-array
        BuildPackageGraphNode
        (* (build-package-graph-node-vec-capacity v) 2))]
    (build-package-graph-node-vec-copy-range! (&mut bigger) v.slots count)
    (BuildPackageGraphNodeVec bigger count)))

(define (build-package-graph-node-vec-push
  [v : BuildPackageGraphNodeVec]
  [node : BuildPackageGraphNode])
  (:cold) : BuildPackageGraphNodeVec
  (if (<
    (build-package-graph-node-vec-len v)
    (build-package-graph-node-vec-capacity v))
    (let
      [index : i64 v.len]
      (set! (array-ref v.slots index) node)
      (BuildPackageGraphNodeVec v.slots (+ index 1)))
    (build-package-graph-node-vec-push
      (build-package-graph-node-vec-grow v)
      node)))

(define (build-package-read-graph-manifest
  [paths : (& cli_option.CompilerInvocationPaths)]
  [provenance : (& BuildPackageSourceProvenance)]
  [path : (& str)]
  [alias : (& str)])
  (:cold) : ResultBuildManifest
  (let
    [id : String
      (match (load.compiler-load-fetched-source paths path)
        [(Tracked blob) blob]
        [(OutsideCheckout)
          (match provenance
            [(Local) (return (build-load-manifest (string.copy path)))]
            [(Fetched _ _ _ _) ""])]
        [(Untracked) ""])]
    (build-package-read-fetched-manifest path (& id) alias)))

(define (build-package-load-dep-node
  [paths : (& cli_option.CompilerInvocationPaths)]
  [dep-manifest-path : String]
  [provenance : BuildPackageSourceProvenance]
  [alias : (& str)]
  [production : bool])
  (:cold) : ResultBuildPackageGraphNode
  (try (build-package-validate-fetched-checkout-before-manifest (& provenance)))
  (match (build-package-read-graph-manifest
    paths
    (& provenance)
    (& dep-manifest-path)
    alias)
    [(Err (ManifestFailure diag))
      (Err (DependencyManifestFailure (string.copy alias) diag))]
    [(Err failure) (Err failure)]
    [(Ok dep-manifest)
      (build-package-admitted-dep-node
        dep-manifest-path
        dep-manifest
        alias
        provenance
        production)]))

;; The graph node of a dependency manifest that was read: its fetched checkout
;; must pass the audit, it must leave the stdlib to the root package, and it
;; must be a static library. A dependency's own lockfile is never consulted.
(define (build-package-admitted-dep-node
  [dep-manifest-path : String]
  [dep-manifest : load.CompilerPkgManifest]
  [alias : (& str)]
  [provenance : BuildPackageSourceProvenance]
  [production : bool])
  (:cold) : ResultBuildPackageGraphNode
  (let
    [_
      (try
        (build-package-validate-fetched-checkout
          (& provenance)
          (& (load.compiler-load-dirname (& dep-manifest-path)))
          (& dep-manifest)
          false))]
    (when
      (load.compiler-pkg-settings-stdlib-root? (& dep-manifest.settings))
      (return
        (Err
          (PackageFailure
            (load.compiler-pkg-dependency-stdlib-root-diagnostic
              (& dep-manifest-path)
              (& dep-manifest))))))
    (if (not (build-package-kind-lib? dep-manifest.kind))
      (Err
        (build-package-failure
          DependencyGraph
          (string.copy (& dep-manifest-path))
          (str_cat.str-cat
            "build: dependency `"
            (string.copy alias)
            "` at "
            dep-manifest-path
            " must be a staticlib package")))
      (Ok
        (BuildPackageGraphNode
          dep-manifest-path
          dep-manifest
          provenance
          production)))))

(define (build-package-graph-check-name!
  [st : (&mut BuildPackageGraphState)]
  [name : (& str)]
  [canon : (& str)])
  (:cold) : ResultBuildPackageString
  (unless st.check-names (return (Ok "")))
  (match (build_string_i64_map.get (& st.names) (string.copy name))
    [(LookupMissing)
      (build_string_i64_map.insert-ref!
        (&mut st.names)
        (string.copy name)
        (cli_svec.len (& st.name-paths)))
      (cli_svec.push-ref! (&mut st.name-paths) (string.copy canon))
      (Ok "")]
    [(LookupFound i)
      (let
        [prev (cli_svec.get (& st.name-paths) i "")]
        (when (string.eq (& prev) canon) (return (Ok "")))
        (Err
          (build-package-failure
            DependencyGraph
            (string.copy canon)
            (str_cat.str-cat
              "build: package `"
              (string.copy name)
              "` is reached at two different sources: "
              prev
              " and "
              (string.copy canon)))))]))

(define (build-package-graph-add-node
  [node : BuildPackageGraphNode]
  [state : BuildPackageGraphState])
  (:cold) : ResultBuildPackageGraphState
  (let
    [canon (load.compiler-load-canonical-path (& node.manifest-path))]
    (try
      (build-package-graph-check-name!
        (&mut state)
        (& node.manifest.name)
        (& canon)))
    (unless
      (build_string_i64_map.contains-borrowed? (& state.seen) (& canon))
      (build_string_i64_map.insert-ref! (&mut state.seen) canon 2)
      (set! state.order (build-package-graph-node-vec-push state.order node)))
    (Ok state)))

(define (build-package-graph-add-deps
  [paths : (&mut cli_option.CompilerInvocationPaths)]
  [target : (& target_cfg.CompilerTargetCfg)]
  [lock-in : (& package_lock_entry_vec.Vec)]
  [pprov : (& BuildPackageSourceProvenance)]
  [mdir : (& str)]
  [decls : (& load.CompilerPkgDepList)]
  [resls : (& load.CompilerPkgDepList)]
  [prod-pass : bool]
  [pprod : bool]
  [state : (&mut BuildPackageGraphState)])
  (:cold) : ResultBuildPackageString
  (let
    [rdir (load.compiler-load-dirname (& (cli_svec.get (& state.stack) 0 "")))]
    [pol (pkg_policy.clone-package-policy (& paths.package-policy))]
    (for [i (iterator.range 0 (load.compiler-pkg-dep-list-count resls))]
      (let
        [decl (load.compiler-pkg-dep-list-at decls i)]
        [res (load.compiler-pkg-dep-list-at resls i)]
        (when
          (and
            (= prod-pass (not decl.activation.test-only))
            (build-package-dep-active?
              (& decl)
              (package_dep_core.PackageDepContext.TestContext)
              (target_cfg.clone-compiler-target-cfg target)))
          (let
            [prod (and pprod prod-pass)]
            [prov : BuildPackageSourceProvenance
              (if decl.remote
                (let
                  [pkg-root (build-package-dep-root mdir (& res))]
                  [co
                    (build-package-checkout-root (& pkg-root) (& decl.subdir))]
                  [rem (build-package-cache-remote (& decl.path) (& co))]
                  (Fetched
                    (string.copy (& decl.alias))
                    co
                    (string.copy (& decl.subdir))
                    rem))
                (match pprov
                  [(Local) (Local)]
                  [(Fetched palias co _psub rem)
                    (try
                      (build-package-confine-fetched-dep
                        co
                        palias
                        mdir
                        (& decl)
                        (& res)))
                    (let
                      [co-norm
                        (load.compiler-load-normalize-path (string.copy co))]
                      [dep-root (build-package-dep-root mdir (& res))]
                      [cn (string.string-length (& co-norm))]
                      [dn (string.string-length (& dep-root))]
                      [sub : String
                        (if (and
                          (> dn (+ cn 1))
                          (source_overlay.compiler-source-path-under?
                            (& co-norm)
                            (& dep-root)))
                          (string.substring
                            (& dep-root)
                            (+ cn 1)
                            (- dn (+ cn 1)))
                          "")]
                      (Fetched
                        (string.copy (& decl.alias))
                        (string.copy co)
                        sub
                        (events.CacheRemote
                          (string.copy (& rem.component))
                          rem.public?)))]))]
            [mpath (build-package-dep-manifest-path mdir (& res))]
            [canon (load.compiler-load-canonical-path (& mpath))]
            (match (build_string_i64_map.get
              (& state.seen)
              (string.copy (& canon)))
              [(LookupFound 1)
                (let
                  [msg : String "build: cyclic package dependency: "]
                  (for [k (iterator.range 0 (cli_svec.len (& state.stack)))]
                    (let
                      [s (cli_svec.get (& state.stack) k "")]
                      (when
                        (or
                          (> (string.string-length (& msg)) 34)
                          (string.eq (& s) (& canon)))
                        (set! msg (str_cat.str-cat msg s " -> ")))))
                  (return
                    (Err
                      (build-package-failure
                        DependencyGraph
                        mpath
                        (str_cat.str-cat msg canon)))))]
              [(LookupFound _) unit]
              [(LookupMissing)
                (let
                  [node
                    (try
                      (build-package-load-dep-node
                        paths
                        mpath
                        prov
                        (& res.alias)
                        prod))]
                  [cdecl
                    (load.clone-compiler-pkg-dep-list
                      (& node.manifest.deps.ordered))]
                  [cactive
                    (build_run_core.source-tool-package-deps-view
                      (& node.manifest.deps)
                      (package_dep_core.PackageDepContext.TestContext)
                      (target_cfg.clone-compiler-target-cfg target))]
                  [cdir (load.compiler-load-dirname (& node.manifest-path))]
                  [cdeps (load.compiler-pkg-dep-list-empty)]
                  (try
                    (build-package-graph-check-name!
                      state
                      (& node.manifest.name)
                      (& canon)))
                  (try
                    (build-package-resolve-deps-with-lock
                      (&mut paths.fetched-sources)
                      (& rdir)
                      lock-in
                      (& pol)
                      (& cdecl)
                      (package_dep_core.PackageDepContext.NormalContext)
                      (& node.manifest.name)
                      node.production
                      target
                      (&mut cdeps)
                      state))
                  (set!
                    node.manifest.deps
                    (load.compiler-pkg-deps-from-list cdeps))
                  (build_string_i64_map.insert-ref!
                    (&mut state.seen)
                    (string.copy (& canon))
                    1)
                  (cli_svec.push-ref!
                    (&mut state.stack)
                    (string.copy (& canon)))
                  (try
                    (build-package-graph-add-deps
                      paths
                      target
                      lock-in
                      (& node.provenance)
                      (& cdir)
                      (& cactive.ordered)
                      (& node.manifest.deps.ordered)
                      true
                      node.production
                      state))
                  (cli_svec.pop-ref! (&mut state.stack))
                  (build_string_i64_map.insert-ref! (&mut state.seen) canon 2)
                  (set!
                    state.order
                    (build-package-graph-node-vec-push
                      (replace!
                        state.order
                        (build-package-graph-node-vec-with-capacity 1))
                      node)))]))))))
  (Ok ""))

(define (build-package-graph-initial-state [root-path : String])
  (:cold) : BuildPackageGraphState
  (let
    [canon (load.compiler-load-canonical-path (& root-path))]
    [stack (cli_svec.new)]
    (cli_svec.push-ref! (&mut stack) (string.copy (& canon)))
    (BuildPackageGraphState
      (build-string-index-map-put
        (build_string_i64_map.with-capacity 32)
        canon
        1)
      (build_string_i64_map.with-capacity 16)
      (cli_svec.new)
      stack
      (package_lock_entry_vec.new)
      false
      true
      (build-package-graph-node-vec-with-capacity 4))))

(define (build-package-resolve-graph
  [paths : (&mut cli_option.CompilerInvocationPaths)]
  [manifest-path : String]
  [manifest : (& load.CompilerPkgManifest)]
  [context : package_dep_core.PackageDepContext]
  [target : target_cfg.CompilerTargetCfg]
  [check-names : bool])
  (:cold) : ResultBuildPackageResolvedGraph
  (let
    [rpath (build-package-normalize-manifest-path manifest-path)]
    [rdir (load.compiler-load-dirname (& rpath))]
    [pol (pkg_policy.clone-package-policy (& paths.package-policy))]
    [ls
      (try
        (build-load-package-lock
          (& paths.lock-controls)
          (& rpath)
          (& manifest.source-text)
          (& manifest.lock-input)
          (pkg_policy.package-policy-update? (& pol))))]
    [_
      (if (pkg_policy.package-policy-locked? (& pol))
        (try
          (build-package-locked-preflight
            (& rdir)
            (& ls)
            (& manifest.deps.ordered)))
        "")]
    [active
      (build_run_core.source-tool-package-deps-view
        (& manifest.deps)
        (package_dep_core.clone-package-dep-context (& context))
        (target_cfg.clone-compiler-target-cfg (& target)))]
    [st (build-package-graph-initial-state (string.copy (& rpath)))]
    [rdeps (load.compiler-pkg-dep-list-empty)]
    (try
      (build-package-resolve-deps-with-lock
        (&mut paths.fetched-sources)
        (& rdir)
        (& ls.entries)
        (& pol)
        (& manifest.deps.ordered)
        context
        ""
        true
        (& target)
        (&mut rdeps)
        (&mut st)))
    (let
      [rman
        (build-package-manifest-with-deps
          (load.clone-compiler-pkg-manifest manifest)
          (load.compiler-pkg-deps-from-list rdeps))]
      (set! st.check-names check-names)
      (when
        (build-package-kind-lib?
          (load.clone-compiler-pkg-kind (& manifest.kind)))
        (let
          [_
            (try
              (build-package-graph-check-name!
                (&mut st)
                (& manifest.name)
                (& (load.compiler-load-canonical-path (& rpath)))))]
          unit))
      (for [pass (iterator.range 0 2)]
        (let
          [_
            (try
              (build-package-graph-add-deps
                paths
                (& target)
                (& ls.entries)
                (& (BuildPackageSourceProvenance.Local))
                (& rdir)
                (& active.ordered)
                (& rman.deps.ordered)
                (= pass 0)
                true
                (&mut st)))]
          unit))
      (when
        (and
          (pkg_policy.package-policy-locked? (& pol))
          (!=
            (package_lock_entry_vec.len (& st.lock-entries))
            (package_lock_entry_vec.len (& ls.entries))))
        (return
          (Err
            (build-package-failure
              LockMismatch
              (string.copy (& ls.path))
              "build: package lock is stale; run with --update-lock to refresh typelisp.lock"))))
      (try
        (build-package-maybe-write-lock
          (& paths.lock-controls)
          (& pol)
          ls
          st.has-remote
          st.lock-entries))
      (Ok rman (BuildPackageGraph st.order)))))

(define (build-mkdir-ok? [path : (& path str)])
  (:cold) : bool
  (let
    [status : i64 (fs.mkdir-status path)]
    (or (= status build-status-ok) (= status build-status-already-exists))))

(define (build-mkdir-ok-owned? [path : String])
  (:cold) : bool
  (let
    [status : i64 (fs.mkdir-status-owned path)]
    (or (= status build-status-ok) (= status build-status-already-exists))))

(define (build-package-root-compiler?
  [manifest-dir : (& str)]
  [manifest : (& manifest load.CompilerPkgManifest)])
  (:cold) : bool
  ;; Keep the compiler-only cfg out of ordinary packages. The source marker
  ;; also prevents an unrelated package named `typelisp` from opting in.
  (and
    (string.eq manifest.name "typelisp")
    (string.eq manifest.entry "src/main.tl")
    (io.file-exists?
      (load.compiler-load-join-root-path
        (string.copy manifest-dir)
        "src/compiler_build_identity.tl"))))

(define (build-package-refresh-root-compiler-identity [manifest-dir : (& str)])
  (:cold) : ResultBuildString
  ;; Always resolve and overwrite the generated input. Reading a pre-existing
  ;; bootstrap stamp here could silently give package-built compilers a stale
  ;; producer identity.
  (let
    [repo-root : String
      (if (= (string.string-length manifest-dir) 0)
        "."
        (string.copy manifest-dir))]
    [target-dir : String
      (load.compiler-load-join-root-path (string.copy manifest-dir) "target")]
    [identity-dir : String
      (load.compiler-load-join-root-path
        (string.copy target-dir)
        "build-stage0")]
    [identity-path : String
      (load.compiler-load-join-root-path
        (string.copy identity-dir)
        "git-hash.txt")]
    [output
      (try
        (build-run-captured
          "build: cannot resolve root compiler source identity"
          (process.output
            (build_run_core.source-tool-git-rev-parse-command
              (string.copy repo-root)
              "HEAD"))
          "rev-parse"
          ""
          true))]
    [identity : String (build-trim-command-output output)]
    [tree-output
      (try
        (build-run-captured
          "build: cannot resolve root compiler source tree"
          (process.output
            (build_run_core.source-tool-git-rev-parse-command
              repo-root
              "HEAD^{tree}"))
          "rev-parse"
          ""
          true))]
    [tree : String (build-trim-command-output tree-output)]
    (cond
      [(not
          (and
            (tlci.tlci-producer-identity-valid? identity)
            (tlci.tlci-producer-identity-valid? tree)))
        (Err
          "build: root compiler source identity is not a full Git object name")]
      [(not (build-mkdir-ok-owned? (string.copy target-dir)))
        (Err
          (str_cat.str-cat
            "build: failed to create root compiler identity directory "
            target-dir))]
      [(not (build-mkdir-ok-owned? (string.copy identity-dir)))
        (Err
          (str_cat.str-cat
            "build: failed to create root compiler identity directory "
            identity-dir))]
      [else
        (let
          [_
            (try
              (build_run_core.source-tool-write-file
                identity-path
                (string.copy identity)
                "build: failed to write root compiler identity"))]
          [_
            (try
              (build_run_core.source-tool-write-file
                (load.compiler-load-join-root-path identity-dir "tree-hash.txt")
                tree
                "build: failed to write root compiler tree identity"))]
          (Ok identity))])))

(define (build-package-compile-context
  [manifest-dir : (& str)]
  [manifest : (& manifest load.CompilerPkgManifest)])
  (:cold) : BuildPackageCompileContext
  (if (build-package-root-compiler? manifest-dir manifest)
    (match (build-package-refresh-root-compiler-identity manifest-dir)
      [(Err message) (BuildPackageCompileContext true message)]
      [(Ok _) (BuildPackageCompileContext true "")])
    (BuildPackageCompileContext false "")))

(define (build-package-compile-cfgs
  [target : be_state.CompilerBackendTarget]
  [root-compiler : bool]
  [cfg-names : (& cfg-names cli_svec.Vec)]
  [debug? : bool])
  (:cold) : sym_i64_env.SymI64Env
  (let
    [cfgs : sym_i64_env.SymI64Env
      (compiler_driver_core.compiler-driver-target-cfgs-with-debug
        target
        (target_cfg.compiler-target-user-cfgs cfg-names)
        debug?)]
    (if root-compiler
      (compiler_parse_core.compiler-cfg-enable
        (compiler_parse_core.compiler-cfg-enable cfgs "compiler-build-identity")
        "compiler-surface-producer")
      cfgs)))

;; Package lowering names declarations by owned `<package>/...` paths and an
;; executable's entry `main` by none. Report the declaring file as `check` does.
(define (build-package-diagnostic-physical-path
  [source : (& test_cli_core.TlTestDiagnosticSource)]
  [path : String])
  (:cold) : String
  ;; An empty label path names the primary file; keep it empty.
  (if (string.eq (& path) "")
    path
    (compiler_driver_core.compiler-driver-diagnostic-physical-path
      path
      (& source.paths))))

(define (build-package-diagnostic-physical
  [entry-path : String]
  [source : (& test_cli_core.TlTestDiagnosticSource)]
  [diag : compiler_diagnostic.CompilerDiagnostic])
  (:cold) : compiler_diagnostic.CompilerDiagnostic
  (let
    [fallback : compiler_diagnostic.CompilerDiagnostic
      (compiler_diagnostic.compiler-diagnostic-with-fallback-path
        diag
        entry-path)]
    [located : compiler_diagnostic.CompilerDiagnostic
      (compiler_diagnostic.compiler-diagnostic-with-path
        (& fallback)
        (&
          (build-package-diagnostic-physical-path
            source
            (compiler_diagnostic.compiler-diagnostic-path (& fallback)))))]
    [labels : compiler_diagnostic.CompilerDiagnosticLabelList
      (compiler_diagnostic.compiler-diagnostic-secondary-spans (& located))]
    [count : i64
      (compiler_diagnostic.compiler-diagnostic-label-list-count (& labels))]
    [mapped : compiler_diagnostic.CompilerDiagnosticLabelList
      (compiler_diagnostic.compiler-diagnostic-label-list-empty)]
    ;; Prepend from the last label to keep the established order.
    (for [index (iterator.range 0 count)]
      (let
        [entry : compiler_diagnostic.CompilerDiagnosticLabel
          (compiler_diagnostic.compiler-diagnostic-label-list-get
            (& labels)
            (- count (+ index 1)))]
        (set!
          mapped
          (compiler_diagnostic.compiler-diagnostic-label-list-prepend
            (compiler_diagnostic.CompilerDiagnosticLabel
              (compiler_diagnostic.CompilerDiagnosticSpan
                (build-package-diagnostic-physical-path
                  source
                  (compiler_diagnostic.compiler-diagnostic-span-path
                    (& entry.span)))
                entry.span.start-line
                entry.span.start-col
                entry.span.end-line
                entry.span.end-col)
              entry.label
              entry.macro-name)
            mapped))))
    (compiler_diagnostic.CompilerDiagnostic
      (compiler_diagnostic.compiler-diagnostic-message (& located))
      (compiler_diagnostic.compiler-diagnostic-level (& located))
      (compiler_diagnostic.compiler-diagnostic-code (& located))
      (compiler_diagnostic.compiler-diagnostic-category (& located))
      (compiler_diagnostic.compiler-diagnostic-primary-span (& located))
      (compiler_diagnostic.compiler-diagnostic-help (& located))
      mapped
      (compiler_diagnostic.compiler-diagnostic-notes (& located))
      (compiler_diagnostic.compiler-diagnostic-fixes (& located)))))

(define (build-package-link-assembly
  [tools : (& native_tools.SourceToolBindings)]
  [classified : (& link_classify.ClassifiedLinkJob)]
  [opt-level : i64]
  [debug? : bool]
  [target : be_state.CompilerBackendTarget]
  [asm-path : (& str)]
  [obj-path : (& str)]
  [artifact-path : (& str)]
  [link-inputs : build_run_core.SourceToolNativeLink]
  [pdb-name : String]
  [cancel : (& build_run_core.SourceToolCancel)]
  [dynamic : (&mut build_run_core.SourceToolDynamicLink)])
  (:cold) : build_run_core.SourceToolCommandStatus
  (build_run_core.source-tool-assemble-and-link
    tools
    target
    classified
    (string.copy asm-path)
    (string.copy obj-path)
    (string.copy artifact-path)
    link-inputs
    opt-level
    debug?
    pdb-name
    cancel
    dynamic))

(define (build-package-pdb-path [artifact-path : (& str)])
  (:cold) : String
  (build_run_core.source-tool-pdb-path artifact-path))

;; The staged image links as `r.exe`; its RSDS record names the published PDB.
(define (build-package-pdb-name [artifact-path : (& str)])
  (:cold) : String
  (fs.basename (& (build-package-pdb-path artifact-path))))

(define (build-package-graph-node-artifact-paths
  [node : (& BuildPackageGraphNode)]
  [profile : pkg_profile.PackageProfile]
  [target : be_state.CompilerBackendTarget])
  (:cold) : BuildPackageArtifactPaths
  (match (& node.manifest)
    [(fields name kind)
      (let
        [paths : BuildPackageArtifactPaths
          (build-package-artifact-paths
            (& (load.compiler-load-dirname (& node.manifest-path)))
            name
            kind
            profile
            target)]
        (unless
          (string.eq (& paths.tli) "")
          (set!
            paths.runtime
            (tli_cli.tli-package-dependency-path (& paths.runtime))))
        paths)]))

(define (build-package-validate-graph-checkouts-from
  [nodes : (& BuildPackageGraphNodeVec)])
  (:cold) : ResultBuildPackageString
  (for [index (iterator.range 0 (build-package-graph-node-vec-len nodes))]
    (let
      [_
        (try
          (build-package-validate-graph-node-checkout
            (& (array-ref nodes.slots index))))]
      unit))
  (Ok ""))

;; The dependency section of a binary's link (#6982): every direct
;; dependency's static archive, and the native requirements its `(link ...)`
;; section declares for `target`, anchored at that dependency's manifest.
;; Libraries, search paths and archives link once; raw arguments stay with
;; each package (nlf.native-link-linked).
(defenum ResultBuildPackageLinkInputs
  (:must-use)
  (Ok build_run_core.SourceToolNativeLink)
  (Err BuildPackageFailure))

(defenum BuildPackageGraphLinks
  (:lifetimes a)
  (Report)
  (Tests)
  (Selected (& a pa.Selections)))

(define (build-package-graph-link-inputs
  [force-source? : bool]
  [links : (& (BuildPackageGraphLinks a))]
  [nodes : (& BuildPackageGraphNodeVec)]
  [profile : pkg_profile.PackageProfile]
  [target : be_state.CompilerBackendTarget])
  (:cold) : ResultBuildPackageLinkInputs
  (let
    [index : i64 (- (build-package-graph-node-vec-len nodes) 1)]
    [archives (pa.empty)]
    [_
      (match links
        [(Selected selected)
          (unless
            (string.eq (& selected.conflict) "")
            (return
              (Err
                (OperationalFailure
                  (str_cat.str-cat
                    "build: superseded library generation "
                    (string.copy (& selected.conflict)))))))]
        [_ unit])]
    [out : build_run_core.SourceToolNativeLink
      (build_run_core.source-tool-link-inputs-empty)]
    (while (>= index 0)
      (let
        [node (& (array-ref nodes.slots index))]
        [archive : String
          (build-package-runtime-artifact-path
            (& (build-package-graph-node-artifact-paths node profile target)))]
        ;; Validation-only nodes never reach the production link.
        (when
          (or
            node.production
            (match links
              [(Tests) true]
              [_ false]))
          (match (& node.provenance)
            [(Local) unit]
            [(Fetched _ checkout-root subdir _)
              (match (build-package-validate-fetched-native-link
                checkout-root
                subdir
                (& node.manifest))
                [(Err failure) (return (Err failure))]
                [(Ok _) unit])
              (when
                (io.file-exists?
                  (fs.path-join
                    checkout-root
                    (& cache_inventory.package-cache-inventory-name)))
                (match (package_cache_core.package-cache-read-proof-file
                  checkout-root
                  (& cache_inventory.package-cache-inventory-name))
                  [(Ok encoded)
                    (match (inventory_codec.git-inventory-decode (& encoded))
                      [(Ok records)
                        (match (build-package-validate-fetched-native-link-inventory
                          checkout-root
                          subdir
                          (& node.manifest)
                          (& records))
                          [(Err failure) (return (Err failure))]
                          [(Ok _) unit])]
                      [(Err _)
                        (return
                          (Err
                            (build-package-failure
                              CacheIntegrity
                              (string.copy checkout-root)
                              "build: cannot verify fetched checkout inventory")))])]
                  [(Err _)
                    (return
                      (Err
                        (build-package-failure
                          CacheIntegrity
                          (string.copy checkout-root)
                          "build: cannot verify fetched checkout inventory")))]))])
          (when
            (and
              (be_facts.compiler-backend-target-windows? target)
              (load.compiler-pkg-windows-manifest-non-default?
                (& node.manifest.link.windows-manifest)))
            (return
              (Err
                (build-package-failure
                  DependencyPolicy
                  (string.copy (& node.manifest-path))
                  (str_cat.str-cat-scoped
                    "build: dependency package `"
                    (string.copy (& node.manifest.name))
                    "` declares a non-default `windows-manifest`; only the root package may own the application manifest")))))
          (match links
            [(Report) unit]
            [(Selected selected)
              (let
                [i (pa.find selected (& archive))]
                (when
                  (< i 0)
                  (return
                    (Err
                      (OperationalFailure
                        (str_cat.str-cat
                          "build: missing selected archive "
                          (string.copy (& archive)))))))
                (let
                  [item (& (array-ref selected.items.slots i))]
                  (when
                    (and
                      (not force-source?)
                      (not (string.eq (& item.head) ""))
                      (not (pg.verify-selected-archive? item)))
                    (return
                      (Err
                        (OperationalFailure
                          (str_cat.str-cat
                            "build: missing or superseded library generation "
                            (string.copy (& archive)))))))
                  (pa.add! (&mut archives) (pa.clone-archive item))))]
            [(Tests)
              ;; Cross-target dependency workers emit interfaces only; host runs link archives.
              (when
                (and (not force-source?) (build-package-target-is-host? target))
                (let
                  [prefix
                    (pg.coordinate
                      (& node.manifest.name)
                      (& node.manifest.version)
                      (pkg_profile.package-profile-name profile)
                      (tli_cli.tli-sysroot-target-triple
                        (build_run_core.source-tool-backend-target-cfg target))
                      true
                      (& (producer.compiler-build-producer-identity)))]
                  [lib (pg.open-library (& archive) (& prefix))]
                  (unless
                    (pg.has-runtime? (& lib))
                    (return
                      (Err
                        (OperationalFailure
                          (str_cat.str-cat
                            "build: missing or invalid library generation "
                            (string.copy (& archive)))))))
                  (pa.add!
                    (&mut archives)
                    (pg.selected-archive
                      (& archive)
                      (&
                        (load.compiler-load-canonical-path
                          (&
                            (load.compiler-load-dirname (& node.manifest-path)))))
                      (& lib)))))])
          (set!
            out
            (let
              [manifest-inputs : build_run_core.SourceToolNativeLink
                (build_run_core.build-package-manifest-link-inputs
                  (& node.manifest.link)
                  (& (load.compiler-load-dirname (& node.manifest-path)))
                  (& node.manifest.name)
                  (& node.manifest-path)
                  target)]
              [node-inputs : build_run_core.SourceToolNativeLink
                (if force-source?
                  manifest-inputs
                  (build_run_core.source-tool-link-inputs-merge-with
                    (&
                      (build_run_core.source-tool-link-inputs-add
                        (build_run_core.source-tool-link-inputs-empty)
                        (nlf.NativeLinkKind.Archive)
                        (& archive)
                        (nlf.NativeLinkOrigin.DependencyArchive
                          (string.copy (& node.manifest.name))
                          (string.copy (& node.manifest-path)))))
                    (& manifest-inputs)))]
              (build_run_core.source-tool-link-inputs-merge-with
                (& out)
                (&
                  (build_run_core.source-tool-link-inputs-scoped
                    (& node-inputs)
                    (& node.manifest-path)))))))
        (-= index 1)))
    (set! out.facts.archives archives)
    (Ok out)))

;; A binary's whole native link plan: the root manifest's `(link ...)` inputs,
;; then its `extern` link metadata, then the dependency section.
(define (build-package-effective-link-inputs
  [package : (& str)]
  [manifest-path : (& str)]
  [manifest-inputs : (& build_run_core.SourceToolNativeLink)]
  [metadata-inputs : (& build_run_core.SourceToolNativeLink)]
  [dep-inputs : (& build_run_core.SourceToolNativeLink)])
  (:cold) : build_run_core.SourceToolNativeLink
  (let
    [out : build_run_core.SourceToolNativeLink
      (build_run_core.source-tool-link-inputs-merge-with
        (&
          (build_run_core.source-tool-link-inputs-merge-with
            manifest-inputs
            metadata-inputs))
        dep-inputs)]
    (set! out.facts.root-package (string.copy package))
    (set! out.facts.root-path (string.copy manifest-path))
    out))

(define (build-package-catalog-dep-root
  [manifest-dir : (& str)]
  [dep : load.CompilerPkgDep])
  (:cold) : String
  (load.compiler-load-canonical-path
    (&
      (if (load.compiler-load-absolute-path? dep.path)
        dep.path
        (load.compiler-load-join-root-path (string.copy manifest-dir) dep.path)))))

(define (build-package-catalog-deps-contain-root?
  [deps : (& deps load.CompilerPkgDepList)]
  [count : i64]
  [manifest-dir : (& str)]
  [root : (& root str)])
  (:cold) : bool
  (let
    [found : bool false]
    (for [index (iterator.range 0 count)]
      (if (string.eq
        (build-package-catalog-dep-root
          manifest-dir
          (load.compiler-pkg-dep-list-at deps index))
        root)
        (set! found true)
        unit))
    found))

(define (build-package-graph-catalog-deps
  [nodes : (& BuildPackageGraphNodeVec)]
  [manifest-dir : String]
  [direct-deps : load.CompilerPkgDepList])
  (:cold) : load.CompilerPkgDepList
  (let
    [count : i64 (build-package-graph-node-vec-len nodes)]
    [direct-count : i64 (load.compiler-pkg-dep-list-count (& direct-deps))]
    [deps : load.CompilerPkgDepList direct-deps]
    (for [index (iterator.range 0 count)]
      (let
        [node : BuildPackageGraphNode
          (build-package-graph-node-vec-at nodes index)]
        [root : String
          (load.compiler-load-canonical-path
            (& (load.compiler-load-dirname node.manifest-path)))]
        ;; Graph construction already canonicalizes and deduplicates node
        ;; roots. Only direct manifest requests need comparison here so
        ;; their aliases and duplicate request telemetry stay intact.
        ;; Validation-only nodes never enter a production catalog.
        (if (or
          (not node.production)
          (build-package-catalog-deps-contain-root?
            deps
            direct-count
            (& manifest-dir)
            root))
          unit
          (set!
            deps
            (load.compiler-pkg-dep-list-push
              (& deps)
              (load.CompilerPkgDep
                node.manifest.name
                root
                ""
                false
                (package_dep_core.package-dep-activation-default)))))))
    deps))

(define (build-package-tlci-owner-stdlib-path?
  [owner : (& str)]
  [path : (& path str)])
  (:cold) : bool
  (if (= (string.string-length owner) 0)
    false
    (let
      [prefix : String (str_cat.str-cat-scoped owner "/stdlib/")]
      [prefix-len : i64 (string.string-length prefix)]
      (and
        (>= (string.string-length path) prefix-len)
        (string.eq (string.substring path 0 prefix-len) prefix)))))

(define (build-package-tlci-stdlib-path?
  [owner : (& str)]
  [path : (& path str)])
  (:cold) : bool
  (or
    (load.compiler-load-stdlib-import? path)
    (build-package-tlci-owner-stdlib-path? owner path)))

(define (build-package-tlci-metadata
  [manifest : (& manifest load.CompilerPkgManifest)]
  [callables : tlci.TlciSpmdCallables])
  (:cold) : tlci.TlciMetadata
  (if (= (tlci.tlci-spmd-callables-len callables) 0)
    (tlci.tlci-make-metadata
      "v1"
      (string.copy (& manifest.name))
      (string.copy (& manifest.version)))
    (tlci.tlci-make-metadata-v2
      (string.copy (& manifest.name))
      (string.copy (& manifest.version))
      callables)))

(defstruct BuildPackageTlciCallableCollector
  (items tlci.TlciSpmdCallables)
  (error String))

;; Ordered insert that drops an exact duplicate. Rebuild the consumed input
;; into one right-sized dense sequence at the located slot.
(define (build-package-tlci-specialization-insert
  [item : tlci.TlciSpmdSpecialization]
  [items : tlci.TlciSpmdSpecializations])
  (:cold) : tlci.TlciSpmdSpecializations
  (let
    [count : i64 (tlci.tlci-spmd-specializations-len items)]
    [position : i64 count]
    [scan : i64 0]
    [duplicate : bool false]
    (while (< scan count)
      (let
        [order : i64
          (tlci.tlci-spmd-specialization-compare
            item
            (& (tlci.tlci-spmd-specializations-ref items scan)))]
        (cond
          [(= order 0)
            (set! duplicate true)
            (set! scan count)]
          [(< order 0)
            (set! position scan)
            (set! scan count)]
          [else (+= scan 1)])))
    (if duplicate
      items
      (let
        [dst : tlci.TlciSpmdSpecializations
          (tlci.tlci-spmd-specializations-with-capacity (+ count 1))]
        [cursor : i64 0]
        (while (< cursor position)
          (tlci.tlci-spmd-specializations-push!
            (&mut dst)
            (tlci.tlci-spmd-specializations-ref items cursor))
          (+= cursor 1))
        (tlci.tlci-spmd-specializations-push! (&mut dst) item)
        (while (< cursor count)
          (tlci.tlci-spmd-specializations-push!
            (&mut dst)
            (tlci.tlci-spmd-specializations-ref items cursor))
          (+= cursor 1))
        dst))))

(define (build-package-tlci-callable-insert
  [item : tlci.TlciSpmdCallable]
  [items : tlci.TlciSpmdCallables])
  (:cold) : tlci.TlciSpmdCallables
  (let
    [count : i64 (tlci.tlci-spmd-callables-len items)]
    [position : i64 count]
    [scan : i64 0]
    [dst : tlci.TlciSpmdCallables
      (tlci.tlci-spmd-callables-with-capacity (+ count 1))]
    [cursor : i64 0]
    (while (< scan count)
      (if (<
        (tlci.tlci-spmd-callable-compare
          item
          (& (tlci.tlci-spmd-callables-ref items scan)))
        0)
        (begin
          (set! position scan)
          (set! scan count))
        (+= scan 1)))
    (while (< cursor position)
      (tlci.tlci-spmd-callables-push!
        (&mut dst)
        (tlci.tlci-spmd-callables-ref items cursor))
      (+= cursor 1))
    (tlci.tlci-spmd-callables-push! (&mut dst) item)
    (while (< cursor count)
      (tlci.tlci-spmd-callables-push!
        (&mut dst)
        (tlci.tlci-spmd-callables-ref items cursor))
      (+= cursor 1))
    dst))

;; :spmd-callable private ABI v1 defines scalar and avx512 package helpers;
;; sse2 packages emit and advertise the scalar helper while vectorizing other
;; loops with SSE2.
(define (build-package-tlci-backend [mode : be_state.CompilerBackendMode])
  (:cold) : ir.CompilerIrSpmdBackend
  (match mode
    [(Scalar) Scalar]
    [(Sse2) Scalar]
    [(Avx2) Avx2]
    [(Avx512) Avx512]))

(define (build-package-tlci-specializations-at
  [package-name : (& str)]
  [canonical-name : (& str)]
  [signature : (& str)]
  [ret : (& ast.AstType)]
  [items : (& items ast.AstSpmdSpecializationList)]
  [index : i64]
  [limit : i64]
  [spmd-backend : ir.CompilerIrSpmdBackend]
  [out : tlci.TlciSpmdSpecializations])
  (:cold) : tlci.TlciSpmdSpecializations
  (if (or
    (>= index limit)
    (>= index (ast.ast-spmd-specialization-list-len items)))
    out
    (let
      [fallback : ast.AstSpmdSpecialization
        (ast.AstSpmdSpecialization
          2
          (box (ast.ast-spmd-param-class-list-new))
          Unit
          -1)]
      [specialization : ast.AstSpmdSpecialization
        (ast.ast-spmd-specialization-list-get items index fallback)]
      [classes : ast.AstSpmdParamClassList (deref specialization.args)]
      [args : String (lower.lower-spmd-ast-param-classes-code classes)]
      [result : String
        (lower.lower-spmd-ast-result-class-code specialization.result)]
      [lanes : i64
        (match spmd-backend
          [(Scalar) 1]
          [_ specialization.lanes])]
      [index-param : i64 specialization.index-param]
      [logical-symbol : String
        (lower.lower-spmd-package-symbol
          (string.copy package-name)
          (string.copy canonical-name)
          (string.copy signature)
          (deref ret)
          spmd-backend
          lanes
          (string.copy (& args))
          (string.copy (& result))
          index-param)]
      [logical-symbol-id : i64
        (ci.intern-generated-canonical-name logical-symbol)]
      [item : tlci.TlciSpmdSpecialization
        (tlci.tlci-make-spmd-specialization
          "spmd-call-v2"
          (lower.lower-spmd-package-backend-name spmd-backend)
          lanes
          args
          result
          index-param
          (be_state.compiler-backend-user-symbol-id logical-symbol-id))]
      (build-package-tlci-specializations-at
        package-name
        canonical-name
        signature
        ret
        items
        (+ index 1)
        limit
        spmd-backend
        (build-package-tlci-specialization-insert item out)))))

(define (build-package-tlci-callable
  [package-name : (& str)]
  [module : String]
  [name : i64]
  [params : (& ast.AstParamList)]
  [ret : (& ast.AstType)]
  [specializations : ast.AstSpmdSpecializationList]
  [mode : be_state.CompilerBackendMode])
  (:cold) : tlci.TlciSpmdCallable
  (let
    [canonical-name : String
      (csym.compiler-symbol-module-key
        (if (= (string.string-length module) 0)
          (string.copy package-name)
          module)
        (ci.intern-str name))]
    [signature : String (lower.lower-spmd-source-signature params ret)]
    [spmd-backend : ir.CompilerIrSpmdBackend (build-package-tlci-backend mode)]
    [count : i64 (ast.ast-spmd-specialization-list-len (& specializations))]
    [built : tlci.TlciSpmdSpecializations
      (build-package-tlci-specializations-at
        package-name
        (& canonical-name)
        (& signature)
        ret
        (& specializations)
        0
        count
        spmd-backend
        (tlci.tlci-spmd-specializations-empty))]
    (tlci.tlci-make-spmd-callable canonical-name signature built)))

(define (build-package-tlci-effective-module
  [module : (& str)]
  [package-name : (& str)]
  [manifest-dir : (& str)]
  [stdlib-roots : (& cli_svec.Vec)]
  [decl-path : (& str)])
  (:cold) : String
  (if (> (string.string-length module) 0)
    (string.copy module)
    (let
      [owned : String
        (load.compiler-load-package-owned-path
          (string.copy package-name)
          manifest-dir
          stdlib-roots
          (string.copy decl-path)
          "")]
      [canonical : String
        (load.compiler-load-canonical-module-id-from-path (& owned))]
      (if (> (string.string-length (& canonical)) 0)
        canonical
        (string.copy package-name)))))

(define (build-package-tlci-collect-decl-callable
  [decl : (& ast.AstDecl)]
  [owned-path : (& str)]
  [module : (& str)]
  [package-name : (& str)]
  [manifest-dir : (& str)]
  [stdlib-roots : (& cli_svec.Vec)]
  [mode : be_state.CompilerBackendMode]
  [collector : BuildPackageTlciCallableCollector])
  (:cold) : BuildPackageTlciCallableCollector
  (match decl
    [(DefFn decl-meta name params ret _ metadata)
      (if (= (string.string-length owned-path) 0)
        collector
        (match (ast.ast-fn-metadata-spmd-callable (& metadata))
          [(No) collector]
          [(Callable specializations)
            (if (match mode
              [(Avx2) true]
              [_ false])
              (begin
                (set!
                  collector.error
                  "build: :spmd-callable is not supported with --backend-mode avx2")
                collector)
              (let
                [eff-mod : String
                  (build-package-tlci-effective-module
                    module
                    package-name
                    manifest-dir
                    stdlib-roots
                    owned-path)]
                (set!
                  collector.items
                  (build-package-tlci-callable-insert
                    (build-package-tlci-callable
                      package-name
                      eff-mod
                      name
                      (& params)
                      (& ret)
                      specializations
                      mode)
                    collector.items))
                collector))]))]
    [(Unsafe inner-box)
      (build-package-tlci-collect-decl-callable
        inner-box
        owned-path
        module
        package-name
        manifest-dir
        stdlib-roots
        mode
        collector)]
    [_ collector]))

(define (build-package-tlci-push-macro-name!
  [out : (&mut out cli_svec.Vec)]
  [name : (& str)])
  (:cold) : bool
  (let
    [index : i64 0]
    [present : bool false]
    (while (and (not present) (< index (cli_svec.len out)))
      (if (string.eq (cli_svec.get out index "") name)
        (set! present true)
        (+= index 1)))
    (if present
      false
      (begin
        (cli_svec.push-ref! out (string.copy name))
        true))))

(defstruct BuildPackageTlciMacroCollector
  (names (__tl_dyn-array String))
  (captures compiler_tlci_native_producer.TlciNativeMacroCaptures))

(define (build-package-tlci-sort-macro-catalog!
  [catalog : (&mut catalog (__tl_dyn-array String))])
  (:cold) : unit
  (let
    [count : i64 (array-length catalog)]
    (for [index (iterator.range 1 count)]
      (let
        [value : String (string.copy (array-ref catalog index))]
        [slot : i64 index]
        (while (if (> slot 0)
          (package_source_core.package-source-string-less?
            (string.copy value)
            (string.copy (array-ref catalog (- slot 1))))
          false)
          (set!
            (array-ref catalog slot)
            (string.copy (array-ref catalog (- slot 1))))
          (-= slot 1))
        (set! (array-ref catalog slot) value)))))

(define (build-package-tlci-finish-macro-collector
  [names : (&mut names cli_svec.Vec)]
  [captures : compiler_tlci_native_producer.TlciNativeMacroCaptures])
  (:cold) : BuildPackageTlciMacroCollector
  (let
    [count : i64 (cli_svec.len names)]
    [catalog (__tl_make-array String count)]
    (for [index (iterator.range 0 count)]
      (set! (array-ref catalog index) (cli_svec.get names index "")))
    (build-package-tlci-sort-macro-catalog! (&mut catalog))
    (BuildPackageTlciMacroCollector catalog captures)))

(define (build-package-tlci-collect-decl-macro!
  [context : (& context compiler_tlci_native_producer.TlciNativeSourceContext)]
  [decl : ast.AstDecl]
  [paths : (& ast.AstDeclPathList)]
  [path-index : i64]
  [module : (& str)]
  [package-name : (& str)]
  [manifest-dir : (& str)]
  [stdlib-roots : (& cli_svec.Vec)]
  [owned-sources : (& owned-sources build_string_i64_map.Map)]
  [scope-sites : i64]
  [out : (&mut out cli_svec.Vec)]
  [captures
    : (&mut captures compiler_tlci_native_producer.TlciNativeMacroCaptures)])
  (:cold) : unit
  (match decl
    [(DefMacro decl-meta name params ret body)
      (let
        [eff-mod : String
          (build-package-tlci-effective-module
            module
            package-name
            manifest-dir
            stdlib-roots
            (& (array-ref paths.slots (+ paths.offset path-index))))]
        [identity : String
          (csym.compiler-symbol-module-key
            eff-mod
            (ci.intern-compat-state-str context.intern-state name))]
        (when
          (and
            (match (& decl-meta)
              [(Rich value)
                (match (& (deref value))
                  [(Comptime (Some generator _ _ _) _)
                    (or
                      (and
                        (string.is-string-prefix-at (& generator) "stdlib." 0)
                        (string.is-string-prefix-at (& identity) "stdlib." 0))
                      (and
                        (!= scope-sites 0)
                        (<
                          (tc_core.macro-scope-id-for-sites
                            scope-sites
                            (if (= (string.string-length module) 0)
                              -1
                              (ci.intern-borrowed module))
                            name)
                          0)))]
                  [_ true])]
              [_ true])
            (not (tc_core.macro-expr-fetched? (& context.pools) body true))
            (build-package-tlci-push-macro-name! out (& identity)))
          (compiler_tlci_native_producer.tlci-native-macro-captures-push!
            captures
            (compiler_tlci_native_producer.TlciNativeMacroCapture
              identity
              params
              (compiler_tlci_native_producer.embedded-native-macro-result-kind
                context
                ret)
              body))))]
    [(Unsafe inner-box)
      (build-package-tlci-collect-decl-macro!
        context
        (deref inner-box)
        paths
        path-index
        module
        package-name
        manifest-dir
        stdlib-roots
        owned-sources
        scope-sites
        out
        captures)]
    [(ModuleBody nested-module body-box)
      (build-package-tlci-collect-macros-into!
        context
        (& (deref body-box))
        paths
        path-index
        (ci.intern-compat-state-str context.intern-state nested-module)
        package-name
        manifest-dir
        stdlib-roots
        owned-sources
        scope-sites
        out
        captures)]
    [_ unit]))

(define (build-package-tlci-source-map [sources : (& sources cli_svec.Vec)])
  (:cold) : build_string_i64_map.Map
  (let
    [out : build_string_i64_map.Map
      (build_string_i64_map.with-capacity (+ (* (cli_svec.len sources) 2) 4))]
    (for [index (iterator.range 0 (cli_svec.len sources))]
      (build_string_i64_map.insert-ref!
        (&mut out)
        (load.compiler-load-canonical-path (& (cli_svec.get sources index "")))
        1))
    out))

(define (build-package-tlci-source-owned?
  [owned-sources : (& owned-sources build_string_i64_map.Map)]
  [path : (& path str)])
  (:cold) : bool
  (match (build_string_i64_map.get
    owned-sources
    (load.compiler-load-canonical-path path))
    [(LookupFound _) (not (load.compiler-load-stdlib-import? path))]
    [(LookupMissing) false]))

;; Module bodies inherit their enclosing declaration's path index. At the
;; top level there is no parent, so a missing path has no package owner.
(define (build-package-tlci-decl-owned?
  [paths : (& ast.AstDeclPathList)]
  [index : i64]
  [owned-sources : (& build_string_i64_map.Map)])
  (:cold) : bool
  (and
    (< index (ast.ast-decl-path-list-len paths))
    (let
      [path (& (array-ref paths.slots (+ paths.offset index)))]
      (and
        (> (string.string-length path) 0)
        (build-package-tlci-source-owned? owned-sources path)))))

(define (build-package-tlci-collect-macros-into!
  [context : (& context compiler_tlci_native_producer.TlciNativeSourceContext)]
  [decls : (& ast.AstDeclList)]
  [paths : (& ast.AstDeclPathList)]
  [parent-index : i64]
  [initial-module : String]
  [package-name : (& str)]
  [manifest-dir : (& str)]
  [stdlib-roots : (& cli_svec.Vec)]
  [owned-sources : (& owned-sources build_string_i64_map.Map)]
  [scope-sites : i64]
  [out : (&mut out cli_svec.Vec)]
  [captures
    : (&mut captures compiler_tlci_native_producer.TlciNativeMacroCaptures)])
  (:cold) : unit
  (let
    [module : String initial-module]
    (for [index (iterator.range 0 (ast.ast-decl-list-len decls))]
      (match (ast.ast-decl-list-ref-borrowed decls index)
        [(Module name)
          (set! module (ci.intern-compat-state-str context.intern-state name))]
        [(or (DefMacro _ _ _ _ _) (Unsafe _) (ModuleBody _ _))
          (let
            [path-index : i64
              (if (< parent-index 0)
                index
                parent-index)]
            (when
              (build-package-tlci-decl-owned? paths path-index owned-sources)
              ;; The capture takes the macro's parameter list by value.
              (build-package-tlci-collect-decl-macro!
                context
                (ast.ast-decl-list-ref decls index)
                paths
                path-index
                (& module)
                package-name
                manifest-dir
                stdlib-roots
                owned-sources
                scope-sites
                out
                captures)))]
        [_ unit]))))

(define (build-package-tlci-macro-collector
  [context : (& context compiler_tlci_native_producer.TlciNativeSourceContext)]
  [manifest-dir : (& str)]
  [owned-sources : (& build_string_i64_map.Map)]
  [manifest : (& manifest load.CompilerPkgManifest)]
  [stdlib-roots : (& cli_svec.Vec)]
  [decls : (& ast.AstDeclList)]
  [paths : (& ast.AstDeclPathList)]
  [scope-sites : i64])
  (:cold) : BuildPackageTlciMacroCollector
  (let
    [out : cli_svec.Vec (cli_svec.new)]
    [captures : compiler_tlci_native_producer.TlciNativeMacroCaptures
      (compiler_tlci_native_producer.tlci-native-macro-captures-new)]
    (build-package-tlci-collect-macros-into!
      context
      decls
      paths
      -1
      ""
      (& manifest.name)
      manifest-dir
      stdlib-roots
      owned-sources
      scope-sites
      (&mut out)
      (&mut captures))
    (build-package-tlci-finish-macro-collector (&mut out) captures)))

(define (build-package-tlci-collect-callables-into!
  [decls : (& ast.AstDeclList)]
  [paths : (& ast.AstDeclPathList)]
  [parent-index : i64]
  [initial-module : String]
  [package-name : (& str)]
  [manifest-dir : (& str)]
  [stdlib-roots : (& cli_svec.Vec)]
  [mode : be_state.CompilerBackendMode]
  [owned-sources : (& owned-sources build_string_i64_map.Map)]
  [collector : BuildPackageTlciCallableCollector])
  (:cold) : BuildPackageTlciCallableCollector
  (let
    [module : String initial-module]
    (for [index (iterator.range 0 (ast.ast-decl-list-len decls))]
      (let
        [decl (ast.ast-decl-list-ref-borrowed decls index)]
        [path-index : i64
          (if (< parent-index 0)
            index
            parent-index)]
        (match decl
          [(Module name) (set! module (ci.intern-str name))]
          [(ModuleBody nested-module body)
            (when
              (build-package-tlci-decl-owned? paths path-index owned-sources)
              (set!
                collector
                (build-package-tlci-collect-callables-into!
                  body
                  paths
                  path-index
                  (ci.intern-str nested-module)
                  package-name
                  manifest-dir
                  stdlib-roots
                  mode
                  owned-sources
                  collector)))]
          [(or (DefFn _ _ _ _ _ _) (Unsafe _))
            (when
              (build-package-tlci-decl-owned? paths path-index owned-sources)
              (set!
                collector
                (build-package-tlci-collect-decl-callable
                  decl
                  (& (array-ref paths.slots (+ paths.offset path-index)))
                  (& module)
                  package-name
                  manifest-dir
                  stdlib-roots
                  mode
                  collector)))]
          [_ unit]))
      (when (> (string.string-length (& collector.error)) 0) (break)))
    collector))

(define (build-package-tlci-image
  [metadata : tlci.TlciMetadata]
  [producer-identity : String]
  [rodata : (__tl_dyn-array u8)])
  (:cold) : tlci.TlciImage
  (tlci.TlciImage
    (tlci.tlci-build-host-platform)
    tlci.tlci-callback-abi-version
    producer-identity
    metadata
    rodata
    (tlci.tlci-empty-bytes)
    (tlci.tlci-empty-bytes)
    (tlci.tlci-empty-bytes)
    (tlci.tlci-empty-bytes)
    (tlci.tlci-empty-bytes)))

(defenum ResultBuildPackageTlciText
  (:must-use)
  (Ok String)
  (Err String))

(cfg
  (any compiler-surface-producer compiler-build-identity embedded-stdlib-tlci)
  (define (build-package-tlci-source-digest
    [manifest-path : (& str)]
    [manifest-dir : (& str)]
    [sources : (& cli_svec.Vec)]
    [producer-identity : (& str)]) : package_source_core.ResultPackageSourceDigest
    (if (not (tlci.tlci-producer-identity-valid? producer-identity))
      (Err "build: exact producer compiler identity is unavailable")
      (match (package_source_core.package-source-files-digest
        manifest-path
        manifest-dir
        sources)
        [(Err failure)
          (Err
            (str_cat.str-cat
              "build: failed to compute package source digest: "
              (package_source_core.package-source-render-digest-failure failure)))]
        [(Ok digest) (Ok digest)]))))

;; Only canonical text and owned catalog strings cross runtime lowering. Native
;; captures themselves contain AST pool indices and must remain inside capture.
(defenum ResultBuildPackageTlciExports
  (:must-use)
  (Ok String (__tl_dyn-array String) String bool)
  (Err String))

(define (clone-result-build-package-tlci-exports
  [value : (& value ResultBuildPackageTlciExports)])
  (:cold) : ResultBuildPackageTlciExports
  (match value
    [(Ok metadata names native-source has-spmd)
      (let
        [count : i64 (array-length names)]
        [dst : (__tl_dyn-array String) (__tl_make-array String count)]
        (for [index (iterator.range 0 count)]
          (set! (array-ref dst index) (string.copy (& (array-ref names index)))))
        (Ok (string.copy metadata) dst (string.copy native-source) has-spmd))]
    [(Err message) (Err (string.copy message))]))

(define (build-package-tlci-capture-exports
  [context : (& context compiler_tlci_native_producer.TlciNativeSourceContext)]
  [manifest : (& manifest load.CompilerPkgManifest)]
  [stdlib-roots : (& cli_svec.Vec)]
  [mode : be_state.CompilerBackendMode]
  [decls : (& ast.AstDeclList)]
  [paths : ast.AstDeclPathList]
  [manifest-dir : (& str)]
  [sources : (& cli_svec.Vec)]
  [scope-sites : i64])
  (:cold) : ResultBuildPackageTlciExports
  ;; The clone-out copies the native report strings before this arena ends.
  (with-scratch
    (unsafe
      (build-package-tlci-collect-exports
        context
        manifest
        stdlib-roots
        mode
        decls
        paths
        manifest-dir
        sources
        scope-sites))))

(define (build-package-tlci-collect-exports
  [context : (& context compiler_tlci_native_producer.TlciNativeSourceContext)]
  [manifest : (& manifest load.CompilerPkgManifest)]
  [stdlib-roots : (& cli_svec.Vec)]
  [mode : be_state.CompilerBackendMode]
  [decls : (& ast.AstDeclList)]
  [paths : ast.AstDeclPathList]
  [manifest-dir : (& str)]
  [sources : (& cli_svec.Vec)]
  [scope-sites : i64])
  (:cold) : ResultBuildPackageTlciExports
  (let
    [owned-sources : build_string_i64_map.Map
      (build-package-tlci-source-map sources)]
    [collector : BuildPackageTlciCallableCollector
      (build-package-tlci-collect-callables-into!
        decls
        (& paths)
        -1
        ""
        (& manifest.name)
        manifest-dir
        stdlib-roots
        mode
        (& owned-sources)
        (BuildPackageTlciCallableCollector (tlci.tlci-spmd-callables-empty) ""))]
    (when
      (> (string.string-length (& collector.error)) 0)
      (return (Err collector.error)))
    (let
      [macro-collector : BuildPackageTlciMacroCollector
        (build-package-tlci-macro-collector
          context
          manifest-dir
          (& owned-sources)
          manifest
          stdlib-roots
          decls
          (& paths)
          scope-sites)]
      [names : (__tl_dyn-array String) macro-collector.names]
      [has-spmd : bool (> (tlci.tlci-spmd-callables-len (& collector.items)) 0)]
      [metadata : String
        (tlci.tlci-metadata-emit
          (& (build-package-tlci-metadata manifest collector.items)))]
      [source : String
        (if (= (array-length names) 0)
          ""
          (compiler_tlci_native_producer.embedded-native-source
            context
            (& names)
            (& macro-collector.captures)))]
      (Ok metadata names source has-spmd))))

(define (build-package-host-capture
  [exports : (& ResultBuildPackageTlciExports)]
  [source : i64]) : String
  (match exports
    [(Err _) ""]
    [(Ok metadata names native-source spmd)
      (when (and (= (array-length names) 0) (not spmd)) (return ""))
      (let
        [out
          (text_buf.append
            (text_buf.empty)
            (str_cat.str-cat
              (pg.field "source-binding" (string.int->string source))
              (pg.field "metadata" (pg.digest metadata))
              (pg.field "transformer" (pg.digest native-source))))]
        (for [name names]
          (set! out (text_buf.append out (pg.field "macro" (string.copy name)))))
        (text_buf.render out))]))

(defenum BuildPackageTlciEmitted
  (NoTlci)
  (SomeTlci String (Array u8 32))
  (Err String))

(define (build-package-bytes-sha256 [bytes : (& (__tl_dyn-array u8))])
  (:cold) : (Array u8 32)
  (let
    [st : sha256.Sha256State (sha256.new)]
    [n : i64 (array-length (deref bytes))]
    (when
      (> n 0)
      (unsafe
        (let
          [_ : sha256.Sha256UpdateResult
            (sha256.update-from-pointer!
              (&mut st)
              (ptr-cast (__tl_array-data (deref bytes)) : (Ptr u8))
              n)]
          unit)))
    (match (sha256.finalize! (&mut st))
      [(Sha256FinalizeOk digest) (sha256.digest-bytes (& digest))]
      [_ (make-array u8 32)])))

(cfg
  (any compiler-surface-producer compiler-build-identity embedded-stdlib-tlci)
  (define (build-package-tlci-emit-optional
    [exports : ResultBuildPackageTlciExports]
    [producer-identity : String]
    [source-digest : i64]
    [capture : (& str)]
    [prior : (& pg.Library)])
    (:cold) : BuildPackageTlciEmitted
    (when
      (and (pg.has-host? prior) (string.eq capture (& prior.host)))
      (return
        (BuildPackageTlciEmitted.SomeTlci
          ""
          (build-package-bytes-sha256 (& prior.image)))))
    (match exports
      [(Err message) (BuildPackageTlciEmitted.Err message)]
      [(Ok metadata-text names native-source has-spmd)
        (if (and (= (array-length names) 0) (not has-spmd))
          (BuildPackageTlciEmitted.NoTlci)
          (let
            [sections : (__tl_dyn-array tlci.TlciAuxSection)
              (__tl_make-array
                (tlci.tlci-package-source-binding-section source-digest))]
            (match (tlci.tlci-aux-pack-rodata
              (&
                (tlci.tlci-string->bytes
                  (& (pg.host-proof (& producer-identity) capture))))
              sections)
              [(Err message)
                (BuildPackageTlciEmitted.Err
                  (str_cat.str-cat
                    "build: failed to pack package source binding: "
                    message))]
              [(Ok rodata)
                (if (= (array-length names) 0)
                  (match (tlci.tlci-metadata-parse (& metadata-text))
                    [(Err message)
                      (BuildPackageTlciEmitted.Err
                        (str_cat.str-cat
                          "build: captured package metadata rejected: "
                          message))]
                    [(Ok metadata)
                      (match (tlci.tlci-emit-image
                        (&
                          (build-package-tlci-image
                            metadata
                            producer-identity
                            rodata)))
                        [(Err message)
                          (BuildPackageTlciEmitted.Err
                            (str_cat.str-cat
                              "build: failed to emit package tlci: "
                              message))]
                        [(Ok bytes)
                          (let
                            [digest : (Array u8 32)
                              (build-package-bytes-sha256 (& bytes))]
                            (BuildPackageTlciEmitted.SomeTlci
                              (tlci.tlci-bytes->string
                                bytes
                                0
                                (array-length bytes))
                              digest))])])
                  (match (compiler_tlci_native_producer.embedded-native-emit-package-source
                    metadata-text
                    producer-identity
                    (cfg windows true false)
                    rodata
                    names
                    native-source)
                    [(Err message)
                      (BuildPackageTlciEmitted.Err
                        (str_cat.str-cat
                          "build: failed to emit package tlci: "
                          message))]
                    [(Ok bytes)
                      (let
                        [digest : (Array u8 32)
                          (build-package-bytes-sha256 (& bytes))]
                        (BuildPackageTlciEmitted.SomeTlci
                          (tlci.tlci-bytes->string bytes 0 (array-length bytes))
                          digest))]))])))])))

(define (build-package-runtime-fingerprint-path [artifact-path : (& str)])
  (:cold) : String
  (str_cat.str-cat-scoped artifact-path ".runtime-inputs"))

;; A library archive's lint stamp: the lint identity its build published
;; under, then that check's findings (see `build-package-lint-stamp-findings`).
(define (build-package-lint-stamp-path [artifact-path : (& str)])
  (:cold) : String
  (str_cat.str-cat-scoped artifact-path ".lint"))

(define (build-package-lint-stamp-findings
  [report : (& check_cli_core.SelfhostCheckLintReport)]) : String
  (str_cat.str-cat
    (pg.field
      "outcome"
      (cond
        [(= report.findings 0) "clean"]
        [(events.machine?) "events"]
        [else "warnings"]))
    (pg.field "findings-sha256" (pg.digest (& report.finding-hashes)))
    (pg.field "rendered" (string.copy (& report.rendered)))))

(defenum BuildPackageLintStamp
  (Unreplayable)
  (Clean)
  (Warnings String))

(define (build-package-lint-stamp [text : (& str)] [header : (& str)])
  (:cold) : BuildPackageLintStamp
  (when (string.eq header "") (return Clean))
  (unless (string.is-string-prefix-at text header 0) (return Unreplayable))
  (let
    [lines (pg.Lines (string.copy text) (string.string-length header) "")]
    [kind (pg.take! (&mut lines) "outcome")]
    [_ (pg.take! (&mut lines) "findings-sha256")]
    [rendered (pg.take! (&mut lines) "rendered")]
    (cond
      [(string.eq (& kind) "clean") Clean]
      [(and (not (events.machine?)) (string.eq (& kind) "warnings"))
        (Warnings rendered)]
      [else Unreplayable])))

(define (build-package-file-regular? [path : (& str)])
  (:cold) : bool
  (match (fs.try-file-metadata path)
    [(OkFsMetadata metadata)
      (fs.file-kind-regular? (fs.metadata-kind metadata))]
    [(ErrFsMetadata _) false]))

(define (build-package-transcript-field [name : String] [value : String]) : String
  (pg.field name value))

(define (build-package-bytes-sha256-hex [bytes : (& (__tl_dyn-array u8))])
  (:cold) : String
  (let
    [d : sha256.Sha256Digest
      (sha256.Sha256Digest (build-package-bytes-sha256 bytes))]
    (sha256.to-hex (& d))))

(define (build-package-file-content-sha256 [path : (& str)] [context : (& str)])
  (:cold) : ResultBuildPackageFileContent
  (match (io.try-read-file path)
    [(ErrIoBytes error)
      (Err
        (str_cat.str-cat (string.copy context) ": " (io.error-message error)))]
    [(OkIoBytes contents)
      (let
        [view (byte_buf.as-bytes (& contents))]
        [size : i64 (byte_buf.bytes-length view)]
        (match (sha256.digest view)
          [(Sha256FinalizeOk hash) (Ok size (sha256.to-hex (& hash)))]
          [(Sha256FinalizeErr _)
            (Err (str_cat.str-cat (string.copy context) ": sha256 failed"))]))]))

(define (build-package-relative-source-path
  [manifest-dir : (& str)]
  [path : (& str)])
  (:cold) : String
  (let
    [norm-src : String (load.compiler-load-normalize-path (string.copy path))]
    [norm-dir : String
      (load.compiler-load-normalize-path (string.copy manifest-dir))]
    (if (or (string.eq (& norm-dir) "") (string.eq (& norm-dir) "."))
      norm-src
      (let
        [prefix : String
          (if (fs.path-ends-separator? (& norm-dir))
            norm-dir
            (str_cat.str-cat norm-dir "/"))]
        [plen : i64 (string.string-length (& prefix))]
        [slen : i64 (string.string-length (& norm-src))]
        (if (and
          (> slen plen)
          (string.is-string-prefix-at (& norm-src) (& prefix) 0))
          (string.substring (& norm-src) plen (- slen plen))
          norm-src)))))

(define (build-package-content-child
  [role : (& str)]
  [name : (& str)]
  [size : i64]
  [digest : (& str)])
  (:cold) : String
  (pg.field
    "content-child"
    (str_cat.str-cat
      (string.copy role)
      " "
      (string.int->string size)
      " "
      (string.copy digest)
      " "
      (string.copy name))))

(define (build-package-v5-file-child [role : (& str)] [path : (& str)])
  (:cold) : ResultBuildString
  (if (build-package-file-regular? path)
    (match (build-package-file-content-sha256
      path
      "build: cannot fingerprint native link input")
      [(Err message) (Err message)]
      [(Ok size digest)
        (Ok
          (build-package-content-child
            role
            (& (gen.host-basename path))
            size
            (& digest)))])
    (Ok "")))

(define (build-package-v5-resource-child
  [path : (& str)]
  [remaining : (&mut i64)])
  (:cold) : ResultBuildString
  (match (link_input.read-bounded path (deref remaining))
    [(link_input.ReadFile.Ok contents)
      (let
        [view (byte_buf.as-bytes (& contents))]
        [size : i64 (byte_buf.bytes-length view)]
        (-= (deref remaining) size)
        (match (sha256.digest view)
          [(Sha256FinalizeOk hash)
            (Ok
              (build-package-content-child
                "windows-resource"
                (& (gen.host-basename path))
                size
                (& (sha256.to-hex (& hash)))))]
          [(Sha256FinalizeErr _) (Err "build: cannot hash native link input")]))]
    [(link_input.ReadFile.Limit)
      (Err
        (str_cat.str-cat
          "build: cannot fingerprint native link input "
          (string.copy path)
          ": resource file exceeds input limit"))]
    [(link_input.ReadFile.Failure why)
      (Err
        (str_cat.str-cat "build: cannot fingerprint native link input: " why))]))

(define (build-package-v5-windows-library-children
  [dirs : (& cli_svec.Vec)]
  [library : (& str)])
  (:cold) : ResultBuildString
  (let
    [lib (str_cat.str-cat-scoped library ".lib")]
    [out : text_buf.TextBuf (text_buf.empty)]
    (for [dir dirs]
      (for [name (array (string.copy library) (string.copy (& lib)))]
        (let
          [candidate : String
            (load.compiler-load-join-root-path dir (string.copy (& name)))]
          [child (try (build-package-v5-file-child "library" (& candidate)))]
          (set! out (text_buf.append out child)))))
    (Ok (text_buf.render out))))

;; Full admitted content children in link/selection order using typed role,
;; exact byte length, full SHA-256, and canonical basename (no host paths).
(define (build-package-v5-admitted-children
  [target : be_state.CompilerBackendTarget]
  [route : (& link_classify.LinkRoute)]
  [inputs : (& build_run_core.SourceToolNativeLink)]
  [dynamic : (& build_run_core.SourceToolDynamicLink)])
  (:cold) : ResultBuildString
  (match dynamic
    [(Prepared plan profile)
      (let
        [request (& plan.request)]
        [direct request.inputs.len]
        [out
          (text_buf.append
            (text_buf.empty)
            (pg.field "dynamic-profile" (string.copy (& profile.generation))))]
        (for [i (iterator.range 0 (+ direct request.profile-files.len))]
          (when (= i plan.object) (continue))
          (let
            [file
              (if (< i direct)
                (& (array-ref request.inputs.slots i))
                (& (array-ref request.profile-files.slots (- i direct))))]
            [known (cli_svec.get (& plan.archive-digests) i "")]
            [size : i64
              (match (& file.data)
                [(or (Binary bytes _) (Script bytes _ _)) (byte_buf.len bytes)]
                [(Err why) (return (Err (string.copy why)))])]
            [digest : String
              (if (not (string.eq (& known) ""))
                known
                (match (& file.data)
                  [(or (Binary bytes _) (Script bytes _ _))
                    (match (sha256.digest (byte_buf.as-bytes bytes))
                      [(Sha256FinalizeOk hash) (sha256.to-hex (& hash))]
                      [(Sha256FinalizeErr _)
                        (return (Err "build: cannot hash native link input"))])]
                  [(Err why) (return (Err (string.copy why)))]))]
            [role : String
              (cond
                [(>= i direct) "named"]
                [(< i request.group-start) "start"]
                [(>= i request.group-end) "runtime"]
                [else "group"])]
            (set!
              out
              (text_buf.append
                out
                (str_cat.str-cat
                  (build-package-content-child
                    (& role)
                    (& (gen.host-basename (& file.path)))
                    size
                    (& digest))
                  (if file.as-needed
                    (pg.field "content-child-attr" "as-needed")
                    ""))))
            (match (& file.data)
              [(Script _ _ targets)
                (set!
                  out
                  (text_buf.append out (pg.field "content-child-kind" "script")))
                (for [index targets]
                  (set!
                    out
                    (text_buf.append
                      out
                      (pg.field
                        "content-child-target"
                        (string.int->string (deref index))))))]
              [_ unit])))
        (Ok (text_buf.render out)))]
    [(Other)
      (let
        [rows : nlf.NativeLinkFacts
          (build_run_core.source-tool-link-rows inputs)]
        [dirs : cli_svec.Vec (nlf.native-link-search-paths (& rows))]
        [remaining : i64 pe_input.max-bytes]
        [out : text_buf.TextBuf (text_buf.empty)]
        (for [row (& rows.rows)]
          (let
            [value : String (string.copy (& row.value))]
            [child
              (try
                (match (& row.kind)
                  [(RawArg) (build-package-v5-file-child "raw-file" (& value))]
                  [(Archive)
                    (let
                      [i (pa.find (& rows.archives) (& value))]
                      (if (< i 0)
                        (build-package-v5-file-child "archive" (& value))
                        (let
                          [item (& (array-ref rows.archives.items.slots i))]
                          (ResultBuildString.Ok
                            (build-package-content-child
                              "archive"
                              (& (gen.host-basename (& value)))
                              item.size
                              (& item.digest))))))]
                  [(Library)
                    (if (be_facts.compiler-backend-target-windows? target)
                      (match route
                        [(link_classify.InternalStaticPe)
                          (let
                            [path : String
                              (build_run_core.source-tool-pe-library-path
                                (& dirs)
                                (& value))]
                            (if (string.eq (& path) "")
                              (Ok "")
                              (build-package-v5-file-child "library" (& path))))]
                        [_
                          (if (> (cli_svec.len (& dirs)) 0)
                            (build-package-v5-windows-library-children
                              (& dirs)
                              (& value))
                            (Ok ""))])
                      (Ok ""))]
                  [(WindowsResource)
                    (build-package-v5-resource-child (& value) (&mut remaining))]
                  [_ (Ok "")]))]
            (set! out (text_buf.append out child))))
        (when
          (be_facts.compiler-backend-target-windows? target)
          (match (& inputs.windows-manifest.mode)
            [(File)
              (set!
                out
                (text_buf.append
                  out
                  (try
                    (build-package-v5-file-child
                      "windows-manifest"
                      (& inputs.windows-manifest.path)))))]
            [_ unit]))
        (Ok (text_buf.render out)))]))

;; Each declared link input's kind, value and declaring package, manifest and
;; field, in declaration order (retained in `.runtime-inputs` sidecar).
(define (build-package-link-origins-transcript
  [inputs : (& build_run_core.SourceToolNativeLink)])
  (:cold) : String
  (let
    [declared : nlf.NativeLinkFacts (nlf.native-link-declared (& inputs.facts))]
    [out : String ""]
    (for [index (iterator.range 0 (nlf.native-link-facts-len (& declared)))]
      (let
        [fact (nlf.native-link-facts-ref (& declared) index)]
        (set!
          out
          (str_cat.str-cat
            out
            (pg.field "native-link" (nlf.native-link-kind-name (& fact.kind)))
            (pg.field "native-link-value" (string.copy (& fact.value)))
            (pg.field
              "native-link-declared-by"
              (nlf.native-link-declared-by fact))))))
    out))

;; Versioned v5 canonical manifest/profile + full admitted content-child
;; freshness identity. `canonical` excludes host paths, cwd, raw argv/env,
;; and sampled digests; `sidecar` appends `native-link*` declaration origins.
(define (build-package-v5-link-identity
  [tools : (& native_tools.SourceToolBindings)]
  [classified : (& link_classify.ClassifiedLinkJob)]
  [base : String]
  [kind : load.CompilerPkgKind]
  [target : be_state.CompilerBackendTarget]
  [link-inputs : (& build_run_core.SourceToolNativeLink)]
  [debug? : bool]
  [dynamic : (& build_run_core.SourceToolDynamicLink)])
  (:cold) : ResultBuildPackageRuntimeV5Inputs
  (match kind
    [(CompilerPkgKindLib)
      (let
        [canonical : String
          (str_cat.str-cat
            base
            (pg.field
              "archive-route"
              (string.copy (& build_run_core.source-tool-archive-route)))
            (pg.field
              "archive-profile"
              (build_run_core.source-tool-archive-profile target)))]
        (Ok (BuildPackageRuntimeV5Inputs (string.copy (& canonical)) canonical)))]
    [(CompilerPkgKindBin)
      (when
        (match (& classified.route)
          [(link_classify.RejectedLink) true]
          [_ false])
        (return (Err (string.copy (& classified.reject-message)))))
      (when
        (= (array-length (& classified.manifest-bytes)) 0)
        (return (Err "build: missing canonical native link manifest")))
      (let
        [route-profile : String
          (match (& classified.route)
            [(link_classify.InternalStaticElf)
              (pg.field
                "link-profile"
                (if debug?
                  (string.copy (& native_profiles.elf-dwarf-profile-id))
                  "typelisp-freestanding-linux-x86_64-v1"))]
            [_ ""])]
        [selection-text : String
          (match (& tools.selection)
            [(ProfileSealed sealed)
              (str_cat.str-cat
                (pg.field
                  "toolchain-profile"
                  (str_cat.str-cat
                    (string.copy (& sealed.source.id))
                    " "
                    (string.copy (& sealed.source.generation))))
                (match (& sealed.linker)
                  [(native_types.ExactContent content)
                    (pg.field
                      "link-tool-sha256"
                      (sha256.to-hex (& (sha256.Sha256Digest content.sha256))))]
                  [_ ""])
                (match (& classified.route)
                  [(link_classify.ExternalWindowsSealed)
                    (pg.field
                      "link-tool-flavor"
                      (win_plan.flavor-name (& sealed.windows-linker-flavor)))]
                  [_ ""]))]
            [(ProfilePending source)
              (pg.field
                "toolchain-profile"
                (str_cat.str-cat
                  (string.copy (& source.id))
                  " "
                  (string.copy (& source.generation))))]
            [_ ""])]
        [children : String
          (try
            (build-package-v5-admitted-children
              target
              (& classified.route)
              link-inputs
              dynamic))]
        [canonical : String
          (str_cat.str-cat
            base
            (pg.field
              "link-route"
              (link_classify.route-name (& classified.route)))
            (pg.field
              "link-mode"
              (native_tools.link-mode-name (& tools.link-mode)))
            (pg.field
              "link-manifest-sha256"
              (build-package-bytes-sha256-hex (& classified.manifest-bytes)))
            route-profile
            selection-text
            children)]
        [sidecar : String
          (str_cat.str-cat
            (string.copy (& canonical))
            (build-package-link-origins-transcript link-inputs))]
        (Ok (BuildPackageRuntimeV5Inputs canonical sidecar)))]))

(define (build-package-collect-dep-interfaces!
  [manifest-dir : (& str)]
  [deps : (& load.CompilerPkgDeps)]
  [profile : pkg_profile.PackageProfile]
  [target : be_state.CompilerBackendTarget]
  [archives : (& pa.Selections)]
  [visited : (&mut build_string_i64_map.Map)]
  [out : text_buf.TextBuf])
  (:cold) : text_buf.TextBuf
  (let
    [active : load.CompilerPkgDeps
      (build_run_core.source-tool-package-deps-view
        deps
        (package_dep_core.PackageDepContext.NormalContext)
        (build_run_core.source-tool-backend-target-cfg target))]
    [ordered : load.CompilerPkgDepList (load.compiler-pkg-deps-list active)]
    [count : i64 (load.compiler-pkg-dep-list-count (& ordered))]
    [buf : text_buf.TextBuf out]
    (for [index (iterator.range 0 count)]
      (let
        [dep : load.CompilerPkgDep
          (load.compiler-pkg-dep-list-at (& ordered) index)]
        [dep-dir : String
          (load.compiler-load-canonical-path
            (&
              (load.compiler-load-dependency-root
                manifest-dir
                (string.copy (& dep.path)))))]
        (match (build_string_i64_map.get visited (string.copy (& dep-dir)))
          [(LookupFound _) unit]
          [(LookupMissing)
            (build_string_i64_map.insert-ref!
              visited
              (string.copy (& dep-dir))
              1)
            (let
              [dep-manifest-path : String
                (fs.path-join (& dep-dir) "typelisp.pkg")]
              (match (load.compiler-load-read-manifest (& dep-manifest-path))
                [(Err _) unit]
                [(Ok dep-manifest)
                  (set!
                    buf
                    (build-package-collect-dep-interfaces!
                      (& dep-dir)
                      (& dep-manifest.deps)
                      profile
                      target
                      archives
                      visited
                      buf))
                  (let
                    [archive : String
                      (tli_cli.tli-package-dependency-path
                        (&
                          (build-package-runtime-artifact-path
                            (&
                              (build-package-artifact-paths
                                (& dep-dir)
                                (& dep-manifest.name)
                                dep-manifest.kind
                                profile
                                target)))))]
                    [slot : i64 (pa.find archives (& archive))]
                    [dep-tli : String
                      (if (>= slot 0)
                        (string.copy
                          (& (array-ref archives.items.slots slot).interface))
                        (let
                          [lib
                            (pg.library-metadata
                              (& (gen.host-dirname (& archive)))
                              (& (pg.record-path (& archive))))]
                          (if (= (array-length lib.metadata) 2)
                            (string.copy (& (array-ref lib.metadata 0).digest))
                            "missing")))]
                    [entry : String
                      (str_cat.str-cat
                        (pg.field
                          "dependency"
                          (str_cat.str-cat
                            (string.copy (& dep-manifest.name))
                            "@"
                            (string.copy (& dep-manifest.version))))
                        (pg.field "dep-tli-sha256" dep-tli))]
                    (set! buf (text_buf.append buf entry)))]))])))
    buf))

(define (build-package-runtime-cfg-digest [cfgs : sym_i64_env.SymI64Env]) : String
  (let
    [digest : sha256.Sha256Digest
      (sha256.Sha256Digest (tli_extract.tli-extract-cfg-digest cfgs))]
    (sha256.to-hex (& digest))))

(define (build-package-stdlib-transcript
  [state : (& load.CompilerLoadSessionState)]) : String
  (let
    [digest : String
      (load.compiler-load-session-state-hydrated-stdlib-sha256 state)]
    [prebuilt? : bool (not (string.eq digest ""))]
    (str_cat.str-cat
      (build-package-transcript-field
        "stdlib-mode"
        (if prebuilt?
          "prebuilt"
          "source"))
      (build-package-transcript-field
        "stdlib-tli-sha256"
        (if prebuilt?
          digest
          "none")))))

(define (build-package-v5-extra-inputs
  [paths : (& cli_option.CompilerInvocationPaths)]
  [manifest-dir : (& str)]
  [manifest : (& load.CompilerPkgManifest)]
  [profile : pkg_profile.PackageProfile]
  [target : be_state.CompilerBackendTarget]
  [archives : (& pa.Selections)]
  [cfg-digest : String]
  [stdlib-roots : (& cli_svec.Vec)]
  [sources : (& cli_svec.Vec)])
  (:cold) : ResultBuildString
  (let
    [out : text_buf.TextBuf (text_buf.empty)]
    [manifest-digest : String (string.copy (& manifest.source-digest))]
    [visited : build_string_i64_map.Map (build_string_i64_map.new)]
    (text_buf.append!
      out
      (build-package-transcript-field "cfg-fingerprint-sha256" cfg-digest))
    (unless
      (string.eq paths.debug-path-remap "")
      (text_buf.append!
        out
        (build-package-transcript-field
          "debug-path-remap"
          (string.copy (& paths.debug-path-remap)))))
    (unless
      (string.eq paths.embedded-stdlib-source-manifest "")
      (text_buf.append!
        out
        (build-package-transcript-field
          "embedded-stdlib-source-manifest"
          (string.copy (& paths.embedded-stdlib-source-manifest)))))
    (text_buf.append!
      out
      (build-package-transcript-field
        "force-source"
        (if paths.force-dependency-source
          "true"
          "false")))
    (text_buf.append!
      out
      (build-package-transcript-field "manifest-sha256" manifest-digest))
    (for [i (iterator.range 0 (cli_svec.len stdlib-roots))]
      (text_buf.append!
        out
        (build-package-transcript-field
          "stdlib-root"
          (cli_svec.get stdlib-roots i ""))))
    (for [i (iterator.range 0 (cli_svec.len sources))]
      (let
        [src : String (cli_svec.get sources i "")]
        (match (build-package-file-content-sha256
          (& src)
          (& (str_cat.str-cat "build: cannot hash file " (string.copy (& src)))))
          [(Err message) (return (Err message))]
          [(Ok src-size src-digest)
            (text_buf.append!
              out
              (pg.field
                "source"
                (build-package-relative-source-path manifest-dir (& src))))
            (text_buf.append!
              out
              (pg.field "source-size" (string.int->string src-size)))
            (text_buf.append! out (pg.field "source-sha256" src-digest))])))
    (set!
      out
      (build-package-collect-dep-interfaces!
        manifest-dir
        (& manifest.deps)
        profile
        target
        archives
        (&mut visited)
        out))
    (Ok (text_buf.render out))))

(define (build-package-runtime-compilation-transcript
  [kind : load.CompilerPkgKind]
  [target : be_state.CompilerBackendTarget]
  [profile : pkg_profile.PackageProfile]
  [mode : be_state.CompilerBackendMode]
  [opt-level : i64]
  [debug-info : bool]
  [producer-identity : String]
  [extra-v5 : String])
  (:cold) : String
  (str_cat.str-cat
    "typelisp-package-runtime-inputs-v5\n"
    (build-package-transcript-field "producer" producer-identity)
    (build-package-transcript-field
      "target"
      (build_run_core.source-tool-target-name target))
    (build-package-transcript-field
      "profile"
      (pkg_profile.package-profile-name profile))
    (build-package-transcript-field "backend" (build-backend-mode-name mode))
    (build-package-transcript-field "opt-level" (string.int->string opt-level))
    (build-package-transcript-field
      "debug"
      (if debug-info
        "true"
        "false"))
    (build-package-transcript-field
      "kind"
      (match kind
        [(CompilerPkgKindBin) "bin"]
        [(CompilerPkgKindLib) "lib"]))
    extra-v5
    (build-package-transcript-field
      "assembler"
      (str_cat.str-cat
        "typelisp-"
        (build_run_core.source-tool-target-name target)))))

;; The ledger records the bytes actually parsed, including external roots;
;; paths from an old fingerprint cannot reveal new, higher-priority matches.
(define (build-package-lib-source-transcript
  [base : (& str)]
  [ledger : (& source_overlay.CompilerSourceLedger)]
  [load-state : (& load.CompilerLoadSessionState)]
  [cwd : (& str)]
  [stdlib-roots : (& cli_svec.Vec)]
  [std-ids : (&mut cli_svec.Vec)]) : String
  (if (source_overlay.compiler-source-ledger-failed? ledger)
    ""
    (let
      [buf : text_buf.TextBuf
        (text_buf.append (text_buf.empty) (string.copy base))]
      [seen-std : cli_svec.Vec (cli_svec.new)]
      (for [i
        (iterator.range 0 (source_overlay.compiler-source-ledger-count ledger))]
        (let
          [entry : source_overlay.CompilerSourceLedgerEntry
            (source_overlay.compiler-source-ledger-get ledger i)]
          [owned : String
            (match entry.class
              [(Disk)
                (let
                  [sid : i64
                    (load.compiler-load-session-state-stdlib-suffix-id
                      load-state
                      (& entry.path))]
                  (cond
                    [(>= sid 0) (str_cat.str-cat "stdlib/" (ci.intern-str sid))]
                    [else
                      (load.compiler-load-stdlib-owned-path-at
                        load-state
                        cwd
                        (string.copy (& entry.path))
                        stdlib-roots)]))]
              [_ (string.copy (& entry.logical-path))])]
          [norm : String (load.compiler-load-normalize-path (& owned))]
          (set!
            buf
            (text_buf.append
              buf
              (str_cat.str-cat
                (pg.field
                  "origin"
                  (match entry.class
                    [(Disk) "disk"]
                    [(Embedded) "embedded"]
                    [(Overlay) "overlay"]))
                (pg.field "path" (string.copy (& entry.path)))
                (pg.field "logical" (string.copy (& entry.logical-path)))
                (pg.field
                  "resolved-source-sha256:"
                  (string.copy (& entry.content.sha256))))))
          (when
            (load.compiler-load-stdlib-import? (& norm))
            (let
              [rel : String (load.compiler-load-stdlib-suffix (& norm))]
              (unless
                (cli_svec.contains? (& seen-std) (& rel))
                (cli_svec.push-ref! (&mut seen-std) (string.copy (& rel)))
                (cli_svec.push-ref!
                  std-ids
                  (build_run_core.source-tool-identity-entry
                    (& rel)
                    (& entry.content.sha256))))))))
      (text_buf.render buf))))

(defstruct BuildPackageRunHandoffState
  (wanted bool (:opaque))
  (slots (__tl_dyn-array txn.VerifiedSupportGeneration) (:opaque))
  (live (__tl_dyn-array bool) (:opaque))
  (scratch-parent String (:opaque)))

(define (close-run-handoff-state! [state : (&mut BuildPackageRunHandoffState)]) : unit
  (let
    [n : i64 (array-length state.live)]
    (for [i (iterator.range 0 n)]
      (let
        [taken : (Tuple bool txn.VerifiedSupportGeneration)
          (__tl_array-take! state.slots state.live i)]
        (when
          (tuple-ref taken 0)
          (let
            [_ : rooted.Outcome
              (txn.close-verified-generation! (tuple-ref taken 1))]
            unit))))))

(define (cleanup-run-handoff-state [state : BuildPackageRunHandoffState]) : unit
  (let
    [mut-state : BuildPackageRunHandoffState state]
    (close-run-handoff-state! (&mut mut-state))))

(defstruct BuildPackageRunHandoff
  (:cleanup drop-build-package-run-handoff)
  (state
    BuildPackageRunHandoffState
    (:opaque)
    (:cleanup cleanup-run-handoff-state)))

(define (build-package-run-handoff-new [wanted : bool]) : BuildPackageRunHandoff
  (BuildPackageRunHandoff
    (BuildPackageRunHandoffState
      wanted
      (__tl_make-array)
      (__tl_make-array bool 0)
      "")))

(define (build-package-run-handoff-store!
  [handoff : (&mut BuildPackageRunHandoff)]
  [gen : txn.VerifiedSupportGeneration]
  [scratch-parent : String]) : unit
  (if handoff.state.wanted
    (begin
      (close-run-handoff-state! (&mut handoff.state))
      (__tl_array-push! handoff.state.slots gen)
      (__tl_array-push! handoff.state.live true)
      (set! handoff.state.scratch-parent scratch-parent))
    (let
      [_ : rooted.Outcome (txn.close-verified-generation! gen)]
      unit)))

(defenum BuildPackageRunResult
  (:must-use)
  (:cleanup drop-build-package-run-result)
  (BuildRunOk txn.VerifiedSupportGeneration (:owned) String)
  (BuildRunErr i64))

(define (build-package-run-handoff-take!
  [handoff : (&mut BuildPackageRunHandoff)]
  [status : i64]) : BuildPackageRunResult
  (let
    [n : i64 (array-length handoff.state.live)]
    (when
      (and (= status 0) (> n 0))
      (let
        [idx : i64 (- n 1)]
        [taken : (Tuple bool txn.VerifiedSupportGeneration)
          (__tl_array-take! handoff.state.slots handoff.state.live idx)]
        (when
          (tuple-ref taken 0)
          (let
            [parent : String (string.copy (& handoff.state.scratch-parent))]
            (return (BuildRunOk (tuple-ref taken 1) parent))))))
    (BuildRunErr
      (if (= status 0)
        1
        status))))

(define (build-package-stage-file
  [dir : (& str)]
  [stem : String]
  [final-path : (& final-path str)])
  (:cold) : String
  (let
    [extension : String (fs.extension final-path)]
    (load.compiler-load-join-root-path
      (string.copy dir)
      (if (= (string.string-length extension) 0)
        stem
        (str_cat.str-cat stem "." extension)))))

(define (build-package-generation-scratch
  [output-dir : (& str)]
  [asm-path : (& asm-path str)]
  [obj-path : (& obj-path str)]
  [artifact-path : (& artifact-path str)]
  [fingerprint-path : (& fingerprint-path str)]
  [tli-path : (& str)]
  [tlci-path : (& str)])
  (:cold) : ResultBuildPackageStagePaths
  (match (pg.create-build-scratch! output-dir)
    [(ScratchErr why)
      (Err
        (str_cat.str-cat
          "build: failed to create package artifact scratch: "
          why))]
    [(ScratchOk dir)
      (Ok
        (build-package-stage-paths-at
          dir
          asm-path
          obj-path
          artifact-path
          fingerprint-path
          tli-path
          tlci-path))]))

(define (build-package-stage-paths-at
  [dir : String]
  [asm-path : (& asm-path str)]
  [obj-path : (& obj-path str)]
  [artifact-path : (& artifact-path str)]
  [fingerprint-path : (& fingerprint-path str)]
  [tli-path : (& tli-path str)]
  [tlci-path : (& tlci-path str)])
  (:cold) : BuildPackageStagePaths
  (BuildPackageStagePaths
    (string.copy (& dir))
    (build-package-stage-file (& dir) "a" asm-path)
    (build-package-stage-file (& dir) "o" obj-path)
    (build-package-stage-file (& dir) "r" artifact-path)
    (build-package-stage-file (& dir) "f" fingerprint-path)
    (if (> (string.string-length tli-path) 0)
      (build-package-stage-file (& dir) "i" tli-path)
      "")
    (if (> (string.string-length tlci-path) 0)
      (build-package-stage-file (& dir) "t" tlci-path)
      "")
    (if (> (string.string-length tli-path) 0)
      (build-package-stage-file
        (& dir)
        "l"
        (& (build-package-lint-stamp-path artifact-path)))
      "")
    (if (> (string.string-length tli-path) 0)
      (load.compiler-load-join-root-path (string.copy (& dir)) "h.h")
      "")
    (if (> (string.string-length tli-path) 0)
      (load.compiler-load-join-root-path
        (string.copy (& dir))
        "m.c-abi-manifest")
      "")))

(define (build-package-clean-stage-checked [paths : (& BuildPackageStagePaths)])
  (:cold) : i64
  (if (pg.remove-scratch! (& paths.dir))
    0
    (begin
      (events.report-error
        (str_cat.str-cat
          "build: failed to clean package stage: "
          (string.copy (& paths.dir))))
      1)))

(define (build-package-clean-stage [paths : (& BuildPackageStagePaths)])
  (:cold) : unit
  (build-package-clean-stage-checked paths)
  unit)

;; Archive publication, ref resolution and checkout run on the CLI thread.
;; Deferring SIGINT/SIGTERM on Linux preserves normal signal delivery after
;; cleanup and lets either operation stop at a cancellation checkpoint.
(cfg
  (not windows)
  (define (build-package-publication-signal-bit [signal : i64])
    (:cold) : i64
    (unsafe
      (let
        [action : (Array i64 4) (make-array i64 4)]
        (cond
          [(!= (syscall 13 signal 0 (ptr->int (__tl_array-data action)) 8) 0)
            -1]
          [(= (array-ref action 0) 0) (shl 1 (- signal 1))]
          [else 0])))))

(cfg
  (not windows)
  (define (build-package-publication-cancel-enter)
    (:cold) : i64
    (unsafe
      (let
        [interrupt : i64 (build-package-publication-signal-bit 2)]
        [terminate : i64 (build-package-publication-signal-bit 15)]
        ;; Query both dispositions before changing the thread mask.
        (when (or (< interrupt 0) (< terminate 0)) (return -1))
        (let
          [signals : i64 (bit-or interrupt terminate)]
          [previous : i64 0]
          (if (=
            (syscall
              14
              0
              (ptr->int (ptr-addr-of signals))
              (ptr->int (ptr-addr-of previous))
              8)
            0)
            (bit-and signals (bit-not previous))
            -1))))))

(cfg
  (not windows)
  (define (build-package-publication-cancelled? [added : i64])
    (:cold) : bool
    (unsafe
      (let
        [pending : i64 0]
        (or
          (!= (syscall 127 (ptr->int (ptr-addr-of pending)) 8) 0)
          (!= (bit-and pending added) 0))))))

(cfg
  (not windows)
  ;; In JSON mode restoring the mask with a signal pending would terminate
  ;; before command-status. Consume only signals blocked by this fetch, once
  ;; each, with a zero-timeout rt_sigtimedwait. Preserve inherited masks.
  (define (build-checkout-consume-cancel! [added : i64])
    (:cold) : bool
    (unsafe
      (let
        [mask added]
        [timeout (make-array i64 2)]
        (while (> mask 0)
          (let
            [signal
              (syscall
                128
                (ptr->int (ptr-addr-of mask))
                0
                (ptr->int (__tl_array-data timeout))
                8)]
            (unless (or (= signal 2) (= signal 15)) (break))
            (set! mask (bit-and mask (bit-not (shl 1 (- signal 1)))))))
        (!= mask added)))))

(cfg
  (not windows)
  (define (build-package-publication-cancel-leave [added : i64])
    (:cold) : i64
    (unsafe
      (let
        [mask : i64 added]
        (if (= (syscall 14 1 (ptr->int (ptr-addr-of mask)) 0 8) 0)
          0
          1)))))

(cfg
  windows
  (define build-package-console-cancel-state : i64
    0))

(cfg
  windows
  (unsafe
    (extern (build-package-set-console-handler [handler : (Ptr u8)] [add : i32]) : i32 (:symbol "SetConsoleCtrlHandler"))))

(cfg
  windows
  (unsafe
    (extern (build-package-console-code-page) : u32 (:symbol "GetConsoleCP") (:safe))))

(cfg
  windows
  (unsafe
    (extern build-package-console-cancel-entry (:symbol "tl_build_package_console_cancel") : u8)))

;; Windows calls this on a system thread. Bit 1 marks an active publication
;; and bit 0 records cancellation. The upper bits identify the publication
;; so a callback suspended after its load cannot cancel a later transaction.
(cfg
  windows
  (define (build-package-console-cancel [event : u32])
    (:export-symbol "tl_build_package_console_cancel") : i32
    (unsafe
      (let
        [state (ptr-addr-of build-package-console-cancel-state)]
        [active (atomic-load state)]
        (if (and (<= event 1) (!= (bit-and active 2) 0))
          (let
            [cancelled (bit-or active 1)]
            [previous (atomic-cas! state active cancelled)]
            (if (or (= previous active) (= previous cancelled))
              1
              0))
          0)))))

(cfg
  windows
  (define (build-package-publication-cancel-enter)
    (:cold) : i64
    (unsafe
      (cond
        [(= (build-package-console-code-page) 0) 0]
        [(!=
            (build-package-set-console-handler
              (ptr-cast
                (ptr-addr-of build-package-console-cancel-entry)
                : (Ptr u8))
              1)
            0)
          (let
            [state (ptr-addr-of build-package-console-cancel-state)]
            [active (+ (atomic-load state) 2)]
            (atomic-store! state active)
            active)]
        [else -1]))))

(cfg
  windows
  (define (build-package-publication-cancelled? [registered : i64])
    (:cold) : bool
    (unsafe
      (and
        (!= registered 0)
        (=
          (atomic-load (ptr-addr-of build-package-console-cancel-state))
          (+ registered 1))))))

(cfg
  windows
  (define (build-package-publication-cancel-leave [registered : i64])
    (:cold) : i64
    (unsafe
      (if (= registered 0)
        0
        (let
          [removed
            (build-package-set-console-handler
              (ptr-cast
                (ptr-addr-of build-package-console-cancel-entry)
                : (Ptr u8))
              0)]
          [state (ptr-addr-of build-package-console-cancel-state)]
          [idle (+ registered 2)]
          [previous (atomic-cas! state registered idle)]
          ;; If cancellation won the CAS, retire that state too. A handler
          ;; still installed after a removal failure now passes events on.
          (when (!= previous registered) (atomic-store! state idle))
          (cond [(= removed 0) 1] [(= previous (+ registered 1)) 130] [else 0]))))))

(define (build-package-write-assembly
  [path : (& path str)]
  [asm : String]
  [target : be_state.CompilerBackendTarget])
  (:cold) : build_run_core.SourceToolCommandStatus
  (let
    [_
      (try
        (build_run_core.source-tool-write-file
          path
          asm
          "build: failed to write package assembly"))]
    [haystack : String asm]
    [needle : String ".note.GNU-stack"]
    [note : String (build_run_core.source-tool-noexecstack-note)]
    (if (and
      (be_facts.compiler-backend-target-linux? target)
      (not (string.contains (& haystack) (& needle))))
      (match (io.try-append-file path (byte_buf.str-as-bytes (& note)))
        [(OkIoUnit) Ok]
        [(ErrIoUnit error)
          (Err
            (str_cat.str-cat
              "build: failed to write package assembly: "
              (io.error-message error)))])
      Ok)))

(defstruct BuildArtifactIdentity
  (name String)
  (target String)
  (profile String))

(define (build-artifact-identity
  [name : (& str)]
  [target : be_state.CompilerBackendTarget]
  [profile : pkg_profile.PackageProfile]) : BuildArtifactIdentity
  (if (events.enabled?)
    (BuildArtifactIdentity
      (string.copy name)
      (build_run_core.source-tool-target-name target)
      (pkg_profile.package-profile-name profile))
    (BuildArtifactIdentity "" "" "")))

(define (build-artifact!
  [identity : (& BuildArtifactIdentity)]
  [kind : (& str)]
  [path : (& str)]
  [dirty : bool]) : unit
  (when
    (and (events.enabled?) (not (string.eq path "")))
    (events.artifact!
      (& identity.name)
      (& identity.target)
      (& identity.profile)
      kind
      path
      dirty)))

(define (build-runtime-artifacts!
  [identity : (& BuildArtifactIdentity)]
  [kind : (& str)]
  [asm : (& str)]
  [object : (& str)]
  [runtime : (& str)]
  [fingerprint : (& str)]
  [dirty : bool]) : unit
  (when
    (events.enabled?)
    (build-artifact! identity kind runtime dirty)
    (build-artifact! identity "assembly" asm dirty)
    (build-artifact! identity "object" object dirty)
    (build-artifact! identity "runtime-inputs" fingerprint dirty)))

(define (build-package-announce-freshness
  [artifact-path : String]
  [tlci-path : String]
  [runtime-dirty : bool]
  [tlci-dirty : bool]
  [announce : bool])
  (:cold) : i64
  (if (and announce (not (user_config.user-config-quiet?)))
    (begin
      (events.write-report
        (&
          (str_cat.str-cat
            (if runtime-dirty
              "Built "
              "Fresh ")
            artifact-path
            "\n")))
      (when
        (> (string.string-length (& tlci-path)) 0)
        (events.write-report
          (&
            (str_cat.str-cat
              (if tlci-dirty
                "Built "
                "Fresh ")
              tlci-path
              "\n"))))
      0)
    0))

(define (build-package-generation-component
  [role : String]
  [scratch : (& str)]
  [view : (& str)])
  (:cold) : pg.Component
  (pg.Component role (string.copy scratch) (string.copy view)))

;; Publish a runtime package's outputs through its authoritative v2 generation
;; record (`build_package_generation`), then report its artifacts.
(define (build-package-commit-generated-artifacts
  [handoff : (&mut BuildPackageRunHandoff)]
  [identity : (& BuildArtifactIdentity)]
  [stage : BuildPackageStagePaths]
  [output-dir : String]
  [asm-path : String]
  [obj-path : String]
  [artifact-path : String]
  [pdb-path : String]
  [retired-pdb : String]
  [fingerprint-path : String]
  [input-transcript : String]
  [meta : pg.RecordMeta]
  [announce : bool])
  (:cold) : i64
  (let
    [staged-pdb : String
      (if (string.eq (& pdb-path) "")
        ""
        (build-package-pdb-path (& stage.artifact)))]
    [components : (__tl_dyn-array pg.Component)
      (__tl_make-array
        pg.Component
        (if (string.eq (& pdb-path) "")
          4
          5))]
    (match (build_run_core.source-tool-write-file
      stage.fingerprint
      input-transcript
      "build: failed to stage package runtime fingerprint")
      [(Err message)
        (build-package-clean-stage (& stage))
        (events.report-error message)
        (return 1)]
      [(Ok) unit])
    (set!
      (array-ref components 0)
      (build-package-generation-component "assembly" (& stage.asm) (& asm-path)))
    (set!
      (array-ref components 1)
      (build-package-generation-component "object" (& stage.obj) (& obj-path)))
    (set!
      (array-ref components 2)
      (build-package-generation-component
        "runtime"
        (& stage.artifact)
        (& artifact-path)))
    (when
      (not (string.eq (& pdb-path) ""))
      (set!
        (array-ref components 3)
        (build-package-generation-component
          "debug-symbols"
          (& staged-pdb)
          (& pdb-path))))
    (set!
      (array-ref components (- (array-length components) 1))
      (build-package-generation-component
        "runtime-inputs"
        (& stage.fingerprint)
        (& fingerprint-path)))
    (let
      [publication : pg.BinPublication
        (pg.BinPublication
          (string.copy (& output-dir))
          (pg.record-path (& artifact-path))
          meta
          components
          retired-pdb)]
      (match (pg.commit-bin! (& publication))
        [(BinCommitFailed why)
          (build-package-clean-stage (& stage))
          (events.report-error
            (str_cat.str-cat
              "build: failed to publish package generation: "
              why))
          1]
        [(BinViewsFailed verified-gen why)
          (let
            [_ : rooted.Outcome (txn.close-verified-generation! verified-gen)]
            unit)
          (build-package-clean-stage (& stage))
          (events.report-error
            (str_cat.str-cat
              "build: published package generation but failed to update its outputs: "
              why))
          1]
        [(BinCommitted verified-gen)
          (build-package-run-handoff-store!
            handoff
            verified-gen
            (pg.generations-dir (& output-dir)))
          (when (!= (build-package-clean-stage-checked (& stage)) 0) (return 1))
          (build-runtime-artifacts!
            identity
            "executable"
            (& asm-path)
            (& obj-path)
            (& artifact-path)
            (& fingerprint-path)
            true)
          (build-artifact! identity "debug-symbols" (& pdb-path) true)
          (build-package-announce-freshness
            artifact-path
            ""
            true
            false
            announce)]))))

(define (build-package-finish-assembly-fresh-artifacts
  [handoff : (&mut BuildPackageRunHandoff)]
  [debug : bool]
  [tools : (& native_tools.SourceToolBindings)]
  [name : String]
  [kind : load.CompilerPkgKind]
  [target : be_state.CompilerBackendTarget]
  [opt-level : i64]
  [profile : pkg_profile.PackageProfile]
  [mode : be_state.CompilerBackendMode]
  [producer-identity : String]
  [output-dir : String]
  [asm-path : String]
  [obj-path : String]
  [artifact-path : String]
  [link-inputs : build_run_core.SourceToolNativeLink]
  [asm : String]
  [extra-v5 : String]
  [announce : bool])
  (:cold) : i64
  (let
    [identity : BuildArtifactIdentity
      (build-artifact-identity (& name) target profile)]
    [pdb-path : String
      (if (match target
        [(Windows) debug]
        [_ false])
        (build-package-pdb-path (& artifact-path))
        "")]
    [retired-pdb : String
      (if (and (not debug) (be_facts.compiler-backend-target-windows? target))
        (let
          [sibling : String (build-package-pdb-path (& artifact-path))]
          (if (build-package-file-regular? (& sibling))
            sibling
            ""))
        "")]
    [fingerprint-path : String
      (build-package-runtime-fingerprint-path (& artifact-path))]
    [augmented-asm : String
      (build_run_core.source-tool-augment-assembly-for-target asm target)]
    [old : pg.Admission (pg.read-record (& (pg.record-path (& artifact-path))))]
    [dynamic : build_run_core.SourceToolDynamicLink (Other)]
    [classified : link_classify.ClassifiedLinkJob
      (if (build-package-kind-entry? kind)
        (begin
          (match (build_run_core.source-tool-check-archives (& link-inputs))
            [(Err message)
              (events.report-error message)
              (return 1)]
            [(Ok) unit])
          (let
            [job : link_classify.ClassifiedLinkJob
              (build_run_core.source-tool-classify-link
                tools
                target
                (& link-inputs)
                debug
                true)]
            (when
              (match (& job.route)
                [(link_classify.RejectedLink) true]
                [_ false])
              (build_run_core.source-tool-link-plan!
                target
                (& link-inputs.facts)
                "")
              (events.report-error (string.copy (& job.reject-message)))
              (return 1))
            job))
        (link_classify.ClassifiedLinkJob
          (link_classify.InternalStaticElf)
          (native_tools.LinkModeAuto)
          (__tl_make-array u8 0)
          (link_classify.NoRejection)
          ""
          (__tl_make-array native_lower.LowerDiagnostic 0)
          0))]
    ;; Prepare selected sealed dynamic profile inputs once before freshness.
    (when
      (and
        (build-package-kind-entry? kind)
        (match (& classified.route)
          [(link_classify.InternalDynamicElf) true]
          [_ false]))
      (match (build_run_core.source-tool-prepare-dynamic-link!
        tools
        target
        (& classified)
        (& link-inputs)
        debug
        (&mut dynamic))
        [(Err message)
          (events.report-error message)
          (return 1)]
        [(Ok) unit]))
    (match (build-package-v5-link-identity
      tools
      (& classified)
      (build-package-runtime-compilation-transcript
        kind
        target
        profile
        mode
        opt-level
        debug
        (string.copy (& producer-identity))
        extra-v5)
      kind
      target
      (& link-inputs)
      debug
      (& dynamic))
      [(Err message)
        (events.report-error message)
        1]
      [(Ok v5)
        (let
          [inputs-digest : String
            (gen.bytes-digest (byte_buf.str-as-bytes (& v5.canonical)))]
          [meta : pg.RecordMeta
            (pg.RecordMeta
              "bin"
              (string.copy (& name))
              (pkg_profile.package-profile-name
                (pkg_profile.clone-package-profile (& profile)))
              (tli_cli.tli-sysroot-target-triple
                (build_run_core.source-tool-backend-target-cfg target))
              (pg.opt-level-token opt-level)
              (pg.debug-token debug)
              producer-identity
              (pg.host-binding)
              inputs-digest)]
          [dynamic-dirty : bool
            (match (& dynamic)
              [(Prepared _ profile) (not profile.reused?)]
              [(Other) false])]
          [resolved-fresh : pg.ResolveBinResult
            (if dynamic-dirty
              (pg.ResolveBinResult.BinStale)
              (pg.resolve-fresh-bin-generation!
                (& output-dir)
                (& old)
                (& meta)
                (not (string.eq (& pdb-path) ""))
                (& augmented-asm)
                pg.never-cancel))]
          (match resolved-fresh
            [(BinFresh verified-gen)
              (events.compiler-cache-lookup!
                "package-runtime-assembly"
                (& artifact-path)
                true)
              (build-package-run-handoff-store!
                handoff
                verified-gen
                (pg.generations-dir (& output-dir)))
              (compiler_driver_core.compiler-driver-reset-file-state!)
              (when
                (events.enabled?)
                (build_run_core.source-tool-link-plan!
                  target
                  (& link-inputs.facts)
                  ""))
              (build-runtime-artifacts!
                (& identity)
                "executable"
                (& asm-path)
                (& obj-path)
                (& artifact-path)
                (& fingerprint-path)
                false)
              (build-artifact! (& identity) "debug-symbols" (& pdb-path) false)
              (build-package-announce-freshness
                artifact-path
                ""
                false
                false
                announce)]
            [(BinStale)
              (events.compiler-cache-lookup!
                "package-runtime-assembly"
                (& artifact-path)
                false)
              (match (build-package-generation-scratch
                (& output-dir)
                (& asm-path)
                (& obj-path)
                (& artifact-path)
                (& fingerprint-path)
                ""
                "")
                [(Err message)
                  (events.report-error message)
                  1]
                [(Ok stage)
                  (let
                    ;; Defer SIGINT/SIGTERM (or console events) over the link so
                    ;; an interrupted build reaps the linker and its stage.
                    [cancel-mask : i64 (build-package-publication-cancel-enter)]
                    [cancel : build_run_core.SourceToolCancel
                      (if (< cancel-mask 0)
                        (build_run_core.SourceToolCancel.NoCancel)
                        (build_run_core.SourceToolCancel.Cancel
                          cancel-mask
                          build-package-publication-cancelled?))]
                    [runtime-status : build_run_core.SourceToolCommandStatus
                      (match (build-package-write-assembly
                        stage.asm
                        augmented-asm
                        target)
                        [(Err message) (Err message)]
                        [(Ok)
                          (build-package-link-assembly
                            tools
                            (& classified)
                            opt-level
                            debug
                            target
                            (& stage.asm)
                            (& stage.obj)
                            (& stage.artifact)
                            link-inputs
                            (build-package-pdb-name (& artifact-path))
                            (& cancel)
                            (&mut dynamic))])]
                    (when
                      (>= cancel-mask 0)
                      (let
                        [interrupted : bool
                          (build-package-publication-cancelled? cancel-mask)]
                        (when interrupted (build-package-clean-stage (& stage)))
                        ;; A deferred Linux signal is delivered here. Removing
                        ;; the stage first is best-effort: a signal that arrives
                        ;; after the pending check but before unblocking still
                        ;; finds it. Windows reports its console event.
                        (let
                          [status : i64
                            (build-package-publication-cancel-leave cancel-mask)]
                          (when
                            (!= status 0)
                            (unless
                              interrupted
                              (build-package-clean-stage (& stage))))
                          (when
                            (= status 1)
                            (events.report-error
                              "build: failed to restore cancellation delivery"))
                          (when (!= status 0) (return status))
                          (when interrupted (return 1)))))
                    (match runtime-status
                      [(Err message)
                        (build-package-clean-stage (& stage))
                        (events.report-error message)
                        1]
                      [(Ok)
                        (compiler_driver_core.compiler-driver-reset-file-state!)
                        (build-package-commit-generated-artifacts
                          handoff
                          (& identity)
                          stage
                          output-dir
                          asm-path
                          obj-path
                          artifact-path
                          pdb-path
                          retired-pdb
                          fingerprint-path
                          v5.sidecar
                          meta
                          announce)]))])]))])))

;; Observe the runtime child while its derived frontend surfaces are live.
;; The later catalog-finish report belongs to the restored parent, which owns
;; admitted mappings but did not perform this runtime's surface hydration.
(define (build-package-runtime-scope-release!
  [scope : compiler_driver_core.CompilerDriverPackageRuntimeScope])
  (:cold) : unit
  (begin
    (cfg
      dependency-tlci-verification
      (unless
        (array-ref scope.released 0)
        (compiler_dependency_tlci.compiler-dependency-tlci-verification-record!
          (& scope.state.load-session)
          "runtime-finished"
          -1)))
    (compiler_driver_core.compiler-driver-package-runtime-scope-release!
      (&mut scope))))

(cfg
  (any compiler-surface-producer compiler-build-identity embedded-stdlib-tlci)
  (define (build-package-finish-bin-artifacts
    [handoff : (&mut BuildPackageRunHandoff)]
    [debug : bool]
    [paths : (& cli_option.CompilerInvocationPaths)]
    [tools : (& native_tools.SourceToolBindings)]
    [scope : compiler_driver_core.CompilerDriverPackageRuntimeScope]
    [manifest-path : (& str)]
    [manifest-dir : (& str)]
    [manifest : (& manifest load.CompilerPkgManifest)]
    [name : String]
    [kind : load.CompilerPkgKind]
    [target : be_state.CompilerBackendTarget]
    [opt-level : i64]
    [profile : pkg_profile.PackageProfile]
    [mode : be_state.CompilerBackendMode]
    [producer-identity : String]
    [entry-path : String]
    [emit-entry : bool]
    [decls : ast.AstDeclList]
    [owned-paths : ast.AstDeclPathList]
    [output-dir : String]
    [asm-path : String]
    [obj-path : String]
    [artifact-path : String]
    [manifest-link-inputs : (& build_run_core.SourceToolNativeLink)]
    [dep-link-inputs : (& build_run_core.SourceToolNativeLink)]
    [announce : bool]
    [cfgs : sym_i64_env.SymI64Env]
    [stdlib-roots : (& cli_svec.Vec)]
    [logical-stdlib-roots : (& cli_svec.Vec)]
    [session : (&mut BuildPackageLintSession)]
    [lint : (& check_cli_core.SelfhostCheckLint)]
    [check-expanded : bool]
    [reachable-files : (& cli_svec.Vec)]
    [already-preflighted : (& cli_svec.Vec)]
    [expanded-preflight-out : (&mut cli_svec.Vec)])
    (:cold) : i64
    (let
      [cfg-digest : String (build-package-runtime-cfg-digest cfgs)]
      [stdlib-inputs : String
        (build-package-stdlib-transcript (& scope.state.load-session))]
      ;; Owned paths are virtual and the entry `main` has none. Snapshot
      ;; their physical provenance before lowering consumes them.
      [diagnostic-source : test_cli_core.TlTestDiagnosticSource
        (test_cli_core.tltest-diagnostic-source
          (string.copy (& entry-path))
          (& decls)
          (& owned-paths))]
      [observed
        (in-arena
          scope.home
          (__tl_make-array
            (BuildPackageObservedLinks
              scope.home
              paths
              (& name)
              (build_run_core.source-tool-link-inputs-empty)
              (Ok "")
              (cli_svec.new))))]
      [lowered : compiler_driver_core.ResultCompilerDriverLowered
        (events.compiler-phase
          "lower"
          (& entry-path)
          (compiler_driver_core.compiler-driver-package-runtime-lower
            (&mut scope)
            (string.copy (& name))
            target
            mode
            decls
            owned-paths
            (cli_svec.clone-vec stdlib-roots)
            ;; The check's parse state follows its macro origins; digests
            ;; above and below see the plain cfgs.
            (compiler_check_core.compiler-check-observer-cfgs
              (& session.state)
              cfgs)
            opt-level
            (load.compiler-load-dirname (& entry-path))
            (lower.LowerPostExpand.Inspect
              (unsafe
                (cast (ptr->int (__tl_array-data observed)) : i64))
              build-package-observe-links)))]
      [admitted : bool
        (match (replace! (array-ref observed 0).admitted (Ok ""))
          [(Ok _) true]
          [(Err failure)
            (build-package-print-failure failure)
            false])]
      ;; A refused link row, an unpreflighted expanded test, or a denied lint
      ;; result stops the build before any assembly, object, or fingerprint is
      ;; written. Check expanded tests before publishing lint so a preflight
      ;; retry does not print non-denied warnings twice.
      [_gate : unit
        (match (& lowered)
          [(Ok _ _ _ _ _ _ lower-state)
            (unless
              admitted
              (build-package-lint-abandon! session)
              (compiler_driver_core.compiler-driver-release-lower-arenas-after-emit!
                lower-state)
              (build-package-runtime-scope-release! scope)
              (return 1))
            (when
              check-expanded
              (let
                [observed-test-paths : cli_svec.Vec
                  (replace!
                    (array-ref observed 0).expanded-test-paths
                    (cli_svec.new))]
                [expanded-tests : cli_svec.Vec
                  (build-package-filter-unpreflighted-sources
                    (test_cli_core.tltest-match-expanded-test-package-sources
                      (& observed-test-paths)
                      reachable-files
                      manifest-dir
                      (& name)
                      stdlib-roots)
                    already-preflighted)]
                (when
                  (> (cli_svec.len (& expanded-tests)) 0)
                  (set! (deref expanded-preflight-out) expanded-tests)
                  (build-package-lint-abandon! session)
                  (ast.ast-node-pool-reader-clear!)
                  (compiler_driver_core.compiler-driver-release-lower-arenas-after-emit!
                    lower-state)
                  (build-package-runtime-scope-release! scope)
                  (return 0))))
            (when
              (build-package-lint-gate! session lint (& entry-path))
              (compiler_driver_core.compiler-driver-release-lower-arenas-after-emit!
                lower-state)
              (build-package-runtime-scope-release! scope)
              (return 1))]
          [_
            (unless
              admitted
              (build-package-lint-abandon! session)
              (build-package-runtime-scope-release! scope)
              (return 1))])]
      [observed-inputs : build_run_core.SourceToolNativeLink
        (replace!
          (array-ref observed 0).inputs
          (build_run_core.source-tool-link-inputs-empty))]
      [link-inputs : build_run_core.SourceToolNativeLink
        (build-package-effective-link-inputs
          (& name)
          manifest-path
          manifest-link-inputs
          (& observed-inputs)
          dep-link-inputs)]
      [_
        (when
          paths.force-dependency-source
          (set! link-inputs.facts.archives (pa.empty)))]
      ;; Archive members may reference runtime entry points absent from the
      ;; consumer's IR. Preserve the runtime when linking those members.
      [_archive-runtime : unit
        (compiler_driver_core.compiler-driver-lowered-result-set-archive-runtime!
          (& lowered)
          (or
            (and
              emit-entry
              (build_run_core.source-tool-link-inputs-have-archives?
                (& link-inputs)))
            (compiler_driver_core.compiler-driver-last-hydrated-stdlib?)))]
      [prepared : ResultBuildString
        (match (compiler_driver_core.compiler-driver-emit-lowered-result-with-level-mode-entry-and-crt
          (& entry-path)
          lowered
          target
          true
          mode
          opt-level
          emit-entry
          (and
            emit-entry
            (build_run_core.source-tool-linux-crt-entry? target (& link-inputs)))
          false)
          [(Err diag advisories)
            (compiler_driver_core.compiler-driver-print-advisories
              (& advisories))
            (let
              [located : compiler_diagnostic.CompilerDiagnostic
                (build-package-diagnostic-physical
                  (string.copy (& entry-path))
                  (& diagnostic-source)
                  (deref diag))]
              (Err
                (if (events.machine?)
                  (begin
                    (compiler_driver_core.compiler-driver-emit-diagnostic!
                      (& located))
                    "")
                  (test_cli_core.tltest-render-source-diagnostic
                    (& entry-path)
                    diagnostic-source
                    located))))]
          [(Ok asm advisories)
            (compiler_driver_core.compiler-driver-print-advisories
              (& advisories))
            (Ok asm)])]
      ;; Capture hydrated archive paths BEFORE releasing the runtime scope,
      ;; which resets the driver file state.
      [final-link-inputs : build_run_core.SourceToolNativeLink
        (build_run_core.source-tool-link-inputs-with-hydrated-archives
          link-inputs)]
      [_release : unit (build-package-runtime-scope-release! scope)]
      [extra-v5 : String
        (match (package_source_core.package-source-scan-manifest-for
          "build"
          manifest-path
          manifest-dir
          (& manifest.entry))
          [(Err _) ""]
          [(Ok sources)
            (match (build-package-v5-extra-inputs
              paths
              manifest-dir
              manifest
              profile
              target
              (& dep-link-inputs.facts.archives)
              cfg-digest
              logical-stdlib-roots
              (& sources))
              [(Ok text) (str_cat.str-cat text stdlib-inputs)]
              [(Err _) ""])])]
      (match prepared
        [(Err message)
          (events.report-error message)
          1]
        [(Ok asm)
          (build-package-finish-assembly-fresh-artifacts
            handoff
            debug
            tools
            name
            kind
            target
            opt-level
            profile
            mode
            producer-identity
            output-dir
            asm-path
            obj-path
            artifact-path
            final-link-inputs
            asm
            extra-v5
            announce)]))))

(cfg
  (any compiler-surface-producer compiler-build-identity embedded-stdlib-tlci)
  (define (build-package-lib-file-sha256 [path : (& str)])
    (:cold) : (Array u8 32)
    (match (io.try-read-file path)
      [(ErrIoBytes _) (make-array u8 32)]
      [(OkIoBytes contents)
        (let
          [bytes : (__tl_dyn-array u8) (byte_buf.to-array contents)]
          (build-package-bytes-sha256 (& bytes)))])))

(cfg
  (any compiler-surface-producer compiler-build-identity embedded-stdlib-tlci)
  (define (build-package-lib-pre-sources
    [decls : (& ast.AstDeclList)]
    [raw-paths : (& ast.AstDeclPathList)]
    [owned-paths : (& ast.AstDeclPathList)]
    [entry-path : (& str)]
    [package-name : (& str)]
    [manifest-dir : (& str)]
    [stdlib-roots : (& cli_svec.Vec)]
    [sources : (& cli_svec.Vec)])
    (:cold) : (__tl_dyn-array tli_extract.TliSource)
    (let
      [owned-sources : build_string_i64_map.Map
        (build-package-tlci-source-map sources)]
      [seen-owned : build_string_i64_map.Map
        (build_string_i64_map.with-capacity 16)]
      [mod-names : cli_svec.Vec (cli_svec.new)]
      [owned-list : cli_svec.Vec (cli_svec.new)]
      [raw-list : cli_svec.Vec (cli_svec.new)]
      [count : i64 (ast.ast-decl-list-len decls)]
      ;; Per file: its first `(module ...)` switch or `(module m (...))` body,
      ;; whether a switch is in effect, and whether root declarations other
      ;; than imports exist. Only root declarations get the file's dotted
      ;; fallback module; any other module is added from the checked program.
      [first-modules : (__tl_dyn-array String) (__tl_make-array String count)]
      [switched : (__tl_dyn-array bool) (__tl_make-array bool count)]
      [has-root : (__tl_dyn-array bool) (__tl_make-array bool count)]
      (for [index (iterator.range 0 count)]
        (let
          [raw-p : String (ast.ast-decl-path-list-get raw-paths index "")]
          [owned-p : String (ast.ast-decl-path-list-get owned-paths index "")]
          (when
            (and
              (build-package-tlci-source-owned? (& owned-sources) (& raw-p))
              (not (load.compiler-load-stdlib-import? (& owned-p)))
              (> (string.string-length (& owned-p)) 0))
            (let
              [slot : i64
                (match (build_string_i64_map.get
                  (& seen-owned)
                  (string.copy (& owned-p)))
                  [(LookupFound found) found]
                  [(LookupMissing)
                    (let
                      [fresh : i64 (cli_svec.len (& owned-list))]
                      (build_string_i64_map.insert-ref!
                        (&mut seen-owned)
                        (string.copy (& owned-p))
                        fresh)
                      (set! (array-ref first-modules fresh) "")
                      (cli_svec.push-ref!
                        (&mut owned-list)
                        (string.copy (& owned-p)))
                      (cli_svec.push-ref! (&mut raw-list) raw-p)
                      fresh)])]
              (match (ast.ast-decl-list-get decls index (ast.ast-decl-fallback))
                ;; A flat marker naming the root or the file's own dotted module
                ;; (the loader prepends one to moduleless files) selects its
                ;; root declarations.
                [(Module name-id)
                  (let
                    [name : String (ci.intern-str name-id)]
                    [canonical : String
                      (load.compiler-load-canonical-module-id-from-path
                        (& owned-p))]
                    [root? : bool
                      (or
                        (csym.compiler-symbol-root-module-id? name-id)
                        (= (string.string-length (& name)) 0)
                        (string.eq (& name) (& canonical)))]
                    (set! (array-ref switched slot) (not root?))
                    (when
                      (and
                        (not root?)
                        (=
                          (string.string-length
                            (& (array-ref first-modules slot)))
                          0))
                      (set! (array-ref first-modules slot) name)))]
                [(ModuleBody name-id _)
                  (when
                    (=
                      (string.string-length (& (array-ref first-modules slot)))
                      0)
                    (set!
                      (array-ref first-modules slot)
                      (ci.intern-str name-id)))]
                [(Import _ _) unit]
                [_
                  (unless
                    (array-ref switched slot)
                    (set! (array-ref has-root slot) true))])))))
      (for [slot (iterator.range 0 (cli_svec.len (& owned-list)))]
        (let
          [owned-p : String (cli_svec.get (& owned-list) slot "")]
          [explicit : String (string.copy (& (array-ref first-modules slot)))]
          (cli_svec.push-ref!
            (&mut mod-names)
            (if (and
              (> (string.string-length (& explicit)) 0)
              (not (array-ref has-root slot)))
              explicit
              (let
                [canon : String
                  (load.compiler-load-canonical-module-id-from-path (& owned-p))]
                (if (> (string.string-length (& canon)) 0)
                  canon
                  (string.copy package-name)))))))
      (when
        (= (cli_svec.len (& owned-list)) 0)
        (let
          [entry-owned : String
            (load.compiler-load-package-owned-path
              (string.copy package-name)
              manifest-dir
              stdlib-roots
              (string.copy entry-path)
              "")]
          [canon : String
            (load.compiler-load-canonical-module-id-from-path (& entry-owned))]
          [mod-name : String
            (if (> (string.string-length (& canon)) 0)
              canon
              (string.copy package-name))]
          (cli_svec.push-ref! (&mut mod-names) mod-name)
          (cli_svec.push-ref! (&mut owned-list) entry-owned)
          (cli_svec.push-ref! (&mut raw-list) (string.copy entry-path))))
      (let
        [n : i64 (cli_svec.len (& owned-list))]
        [out : (__tl_dyn-array tli_extract.TliSource)
          (__tl_make-array tli_extract.TliSource n)]
        (for [i (iterator.range 0 n)]
          (let
            [raw-p : String (cli_svec.get (& raw-list) i "")]
            (set!
              (array-ref out i)
              (tli_extract.TliSource
                (cli_svec.get (& mod-names) i "")
                (cli_svec.get (& owned-list) i "")
                (build-package-lib-file-sha256 (& raw-p))))))
        out))))

(cfg
  (any compiler-surface-producer compiler-build-identity embedded-stdlib-tlci)
  (define (build-package-lib-snapshot-external-imports!
    [bundle : (&mut tli.TliBundle)]
    [load-state : (& load.CompilerLoadSessionState)])
    (:cold) : unit
    (let
      [mcount : i64 (array-length bundle.modules)]
      (for [m (iterator.range 0 mcount)]
        (let
          [icount : i64 (array-length (array-ref bundle.modules m).imports)]
          (for [i (iterator.range 0 icount)]
            (let
              [imp-name : String
                (string.copy
                  (&
                    (array-ref (array-ref bundle.modules m).imports i).module-name))]
              (match (load.compiler-load-session-state-tli-module-sha256
                load-state
                (& imp-name))
                [(Some ext-digest)
                  (set!
                    (array-ref (array-ref bundle.modules m).imports i).interface-sha256
                    ext-digest)]
                [(None) unit]))))))))

(cfg
  (any compiler-surface-producer compiler-build-identity embedded-stdlib-tlci)
  (define (build-package-lib-stamp-tlci-companion!
    [bundle : (&mut tli.TliBundle)]
    [tlci-sha256 : (Array u8 32)])
    (:cold) : unit
    (set! bundle.flags (bit-or bundle.flags tli.tli-has-tlci-companion))
    (for [m (iterator.range 0 (array-length bundle.modules))]
      (for [k
        (iterator.range 0 (array-length (array-ref bundle.modules m).macros))]
        (when
          (!=
            (bit-and (array-ref (array-ref bundle.modules m).macros k).flags 1)
            0)
          (set!
            (array-ref (array-ref bundle.modules m).macros k).tlci-catalog-sha256
            tlci-sha256))))))

(define (build-package-target-is-host?
  [target : be_state.CompilerBackendTarget])
  (:cold) : bool
  (match target
    [(Linux) (cfg windows false true)]
    [(Windows) (cfg windows true false)]))

;; The expanded program carries owned package paths; the export capture
;; selects declarations by the raw source paths of the package source set.
;; Generated declarations keep the owned path of the file that expanded them.
(cfg
  (any compiler-surface-producer compiler-build-identity embedded-stdlib-tlci)
  (define (build-package-lib-checked-raw-paths
    [checked-paths : (& ast.AstDeclPathList)]
    [raw-paths : (& ast.AstDeclPathList)]
    [raw-by-owned : (& build_string_i64_map.Map)])
    (:cold) : ast.AstDeclPathList
    (let
      [count : i64 (ast.ast-decl-path-list-len checked-paths)]
      [out : ast.AstDeclPathList (ast.ast-decl-path-list-with-capacity count)]
      (for [index (iterator.range 0 count)]
        (let
          [owned : String (ast.ast-decl-path-list-get checked-paths index "")]
          [raw : String
            (match (build_string_i64_map.get
              raw-by-owned
              (string.copy (& owned)))
              [(LookupFound slot)
                (ast.ast-decl-path-list-get raw-paths slot "")]
              [(LookupMissing) owned])]
          (ast.ast-decl-path-list-push-with-owner-and-provenance-id
            (&mut out)
            raw
            (ast.ast-decl-path-list-owner-id
              checked-paths
              index
              cbi.compiler-builtin-id-fix-empty)
            (ast.ast-decl-path-list-provenance-id
              checked-paths
              index
              cbi.compiler-builtin-id-fix-empty))))
      out)))

(cfg
  (any compiler-surface-producer compiler-build-identity embedded-stdlib-tlci)
  (define (build-package-lib-owned-path-slots
    [owned-paths : (& ast.AstDeclPathList)])
    (:cold) : build_string_i64_map.Map
    (let
      [out : build_string_i64_map.Map (build_string_i64_map.with-capacity 16)]
      ;; A stdlib path keeps its spelling, which no package source has.
      (for [index (iterator.range 0 (ast.ast-decl-path-list-len owned-paths))]
        (let
          [owned : String (ast.ast-decl-path-list-get owned-paths index "")]
          (unless
            (load.compiler-load-stdlib-import? (& owned))
            (build_string_i64_map.insert-ref! (&mut out) owned index))))
      out)))

;; Pin in-bundle import digests (external ones were snapshotted from the load
;; session) and encode. The bytes own every string of the bundle.
(cfg
  (any compiler-surface-producer compiler-build-identity embedded-stdlib-tlci)
  (defenum ResultBuildPackageLibInterface
    (Ok (__tl_dyn-array u8))
    (Err String)))

(cfg
  (any compiler-surface-producer compiler-build-identity embedded-stdlib-tlci)
  (define (build-package-lib-encode-interface [bundle : (&mut tli.TliBundle)])
    (:cold) : ResultBuildPackageLibInterface
    (match (tli_extract.tli-extract-pin-imports! bundle)
      [(Ok)
        (ResultBuildPackageLibInterface.Ok (tli_codec.tli-encode-bundle bundle))]
      [(Err message)
        (ResultBuildPackageLibInterface.Err (str_cat.str-cat "build: " message))])))

;; Stamp the companion digest into an encoded interface after the package
;; runtime is gone: decode the owned bytes, stamp, re-pin and re-encode.
(cfg
  (any compiler-surface-producer compiler-build-identity embedded-stdlib-tlci)
  (define (build-package-lib-stamp-interface
    [bytes : (& (__tl_dyn-array u8))]
    [tlci-sha256 : (& (Array u8 32))])
    (:cold) : ResultBuildPackageLibInterface
    (match (tli_codec.tli-decode-bundle bytes)
      [(Err failure)
        (ResultBuildPackageLibInterface.Err
          (str_cat.str-cat
            "build: failed to re-read package tli: "
            (string.copy (& failure.message))))]
      [(Ok decoded)
        (let
          [bundle : tli.TliBundle decoded]
          (build-package-lib-stamp-tlci-companion!
            (&mut bundle)
            (deref tlci-sha256))
          (build-package-lib-encode-interface (&mut bundle)))])))

(cfg
  (any compiler-surface-producer compiler-build-identity embedded-stdlib-tlci)
  (defenum BuildPackageLibCode
    (InterfaceOnly)
    (Emitted tli_extract.TliPartitionedEmitResult)
    (Failed String)))

;; A lib compile owns its instances of source stdlib templates: each takes the
;; path row of the first declaration of SOURCES, so its archive defines it under
;; a package symbol unlike any importer's instance (#12342). An instance module
;; is the library's when its modules import it, also through another instance,
;; whichever stdlib file instantiated it first (#12445). An instance function
;; keeps its template's module, which the interface does not list, so only
;; lowering asks for FUNCTIONS?.
(cfg
  (any compiler-surface-producer compiler-build-identity embedded-stdlib-tlci)
  (define (build-package-lib-instance-paths
    [decls : (& ast.AstDeclList)]
    [paths : ast.AstDeclPathList]
    [sources : (& (__tl_dyn-array tli_extract.TliSource))]
    [functions? : bool])
    (:cold) : ast.AstDeclPathList
    (let
      [len : i64 (ast.ast-decl-path-list-len (& paths))]
      [instances : (__tl_dyn-array bool) (__tl_make-array bool len)]
      [imported : build_string_i64_map.Map
        (build_string_i64_map.with-capacity 16)]
      [grown : bool true]
      [found : bool false]
      [consumer : i64 -1]
      (while grown
        (set! grown false)
        (let
          [own? : bool false]
          (for [index
            (iterator.range
              0
              (if (< len (ast.ast-decl-list-len decls))
                len
                (ast.ast-decl-list-len decls)))]
            (let
              [path : String (ast.ast-decl-path-list-get (& paths) index "")]
              [stdlib? : bool (load.compiler-load-stdlib-import? (& path))]
              (match (ast.ast-decl-unwrapped-ref
                (ast.ast-decl-list-ref-borrowed decls index))
                [(Module id)
                  (let
                    [module : String (ci.intern-str id)]
                    (set!
                      own?
                      (and
                        stdlib?
                        (build_string_i64_map.contains?
                          (& imported)
                          (string.copy (& module)))
                        (not
                          (string.eq
                            (&
                              (load.compiler-load-canonical-module-id-from-path
                                (& path)))
                            (& module))))))]
                [(Import _ (Spec _ name expected _ _))
                  (when
                    (or own? (not stdlib?))
                    (let
                      [module : String
                        (match expected
                          [(Some id) (ci.intern-str id)]
                          [(No) (string.copy name)])]
                      (unless
                        (build_string_i64_map.contains?
                          (& imported)
                          (string.copy (& module)))
                        (build_string_i64_map.insert-ref!
                          (&mut imported)
                          module
                          1)
                        (set! grown true))))]
                [(DefFn _ name _ _ _ _)
                  (when
                    (and
                      functions?
                      stdlib?
                      (spec.spec-specialization-instance-id? name))
                    (set! (array-ref instances index) true))]
                [_ unit])
              (when (and own? stdlib?) (set! (array-ref instances index) true))
              (when (array-ref instances index) (set! found true))))))
      (unless found (return paths))
      (for [index (iterator.range 0 len)]
        (let
          [path : String (ast.ast-decl-path-list-get (& paths) index "")]
          (when
            (and
              (< consumer 0)
              (not (load.compiler-load-stdlib-import? (& path))))
            (when
              (>= (tli_extract.tli-extract-source-for-path sources (& path)) 0)
              (set! consumer index)))))
      (when (< consumer 0) (return paths))
      (let
        [out : ast.AstDeclPathList (ast.ast-decl-path-list-with-capacity len)]
        (for [index (iterator.range 0 len)]
          (let
            [row : i64
              (if (array-ref instances index)
                consumer
                index)]
            (ast.ast-decl-path-list-push-with-owner-and-provenance-id
              (&mut out)
              (ast.ast-decl-path-list-get (& paths) row "")
              (ast.ast-decl-path-list-owner-id
                (& paths)
                row
                cbi.compiler-builtin-id-fix-empty)
              (ast.ast-decl-path-list-provenance-id
                (& paths)
                index
                cbi.compiler-builtin-id-fix-empty))))
        out))))

(cfg
  (any compiler-surface-producer compiler-build-identity embedded-stdlib-tlci)
  (define (build-package-lib-c-abi-owned-paths
    [checked-raw-paths : (& ast.AstDeclPathList)]
    [sources : (& cli_svec.Vec)])
    (:cold) : ast.AstDeclPathList
    (let
      [owned-sources : build_string_i64_map.Map
        (build-package-tlci-source-map sources)]
      [count : i64 (ast.ast-decl-path-list-len checked-raw-paths)]
      [out : ast.AstDeclPathList (ast.ast-decl-path-list-with-capacity count)]
      (for [index (iterator.range 0 count)]
        (let
          [raw : String (ast.ast-decl-path-list-get checked-raw-paths index "")]
          [kept : String
            (if (and
              (> (string.string-length (& raw)) 0)
              (build-package-tlci-source-owned? (& owned-sources) (& raw)))
              raw
              "")]
          (ast.ast-decl-path-list-push-with-owner-and-provenance-id
            (&mut out)
            kept
            (ast.ast-decl-path-list-owner-id
              checked-raw-paths
              index
              cbi.compiler-builtin-id-fix-empty)
            (ast.ast-decl-path-list-provenance-id
              checked-raw-paths
              index
              cbi.compiler-builtin-id-fix-empty))))
      out)))

;; Every member of the archive needs the guard of this package build. Its
;; digest covers the package name and the text of all modules, so the members
;; carry a pending one until the last module is emitted.
(cfg
  (any compiler-surface-producer compiler-build-identity embedded-stdlib-tlci)
  (define (build-package-lib-partition-output
    [asm-path : (& str)]
    [name : (& str)])
    (:cold) : tli_extract.TliPartitionOutput
    (let
      [hash : sha256.Sha256State (sha256.new)]
      [named (str_cat.str-cat name "\n")]
      (match (sha256.update! (&mut hash) (byte_buf.str-as-bytes (& named)))
        [(Sha256UpdateOk) unit]
        [_ (io.panic "build: cannot digest the package name")])
      (tli_extract.TliPartitionOutput
        (string.copy asm-path)
        hash
        (build_run_core.source-tool-package-build-symbol
          name
          (& build_run_core.source-tool-identity-pending))
        true
        (partition_members.new)))))

;; Lower the checked library and emit its module objects. Lowering arenas are
;; released here on every path; a failure is rendered while the package
;; frontend is still live.
(cfg
  (any compiler-surface-producer compiler-build-identity embedded-stdlib-tlci)
  (define (build-package-lib-lower-and-emit
    [ctx : tc_core.TcContext]
    [env : tc_core.TcTypeEnv]
    [checked-paths : ast.AstDeclPathList]
    [job : tc_core.TcJobState]
    [let-facts : tc_core.TcCheckedLetBindingFactState]
    [bundle : (&mut tli.TliBundle)]
    [asm-path : (& str)]
    [target : be_state.CompilerBackendTarget]
    [mode : be_state.CompilerBackendMode]
    [request : (& BuildPackageEmitRequest)]
    [load-session : (& load.CompilerLoadSessionState)]
    [c-abi-table : (& ffi_abi.FfiAbiTable)])
    (:cold) : BuildPackageLibCode
    (let
      [pools : ast.AstNodePoolContext (tc_core.tc-context-pools ctx)]
      [checked-program : ast.AstProgram (tc_core.tc-context-program ctx)]
      [lower-state : lower.CompilerLowerState (lower.compiler-lower-state-new)]
      [lower-mode : lower.CompilerLowerMode
        (compiler_driver_core.compiler-driver-lower-mode-for-target target mode)]
      [need-proof? : bool
        (and
          (> c-abi-table.exports.len 0)
          (ffi_prov.ffi-abi-table-has-pointer-result? c-abi-table))]
      [proof-input : pointer_proof.PointerProofInput
        (if need-proof?
          (pointer_proof.pointer-proof-input-new)
          (pointer_proof.PointerProofInput (cast 0 : u64)))]
      (lower.compiler-lower-state-enable-module-ownership! lower-state true)
      (lower.compiler-lower-state-set-spmd-package!
        lower-state
        (string.copy (& request.manifest.name)))
      (when
        need-proof?
        (lower.compiler-lower-state-set-pointer-proof-request!
          lower-state
          (pointer_proof.PointerProofRequest.Requested proof-input)))
      (unsafe
        (ast.ast-node-pool-context-install! pools))
      (let
        [lower-names : lower.LowerNameEnv
          (match (& checked-program)
            [(ast.AstProgram.Program decls-box)
              (lower.lower-name-env-from-decls-with-state
                lower-state
                (& (deref decls-box))
                (& checked-paths)
                ""
                lower.LowerNameEnv.Nil)])]
        (match (events.compiler-phase
          "lower"
          (& request.entry-path)
          (lower.lower-compiler-program-checked-with-names-mode
            lower-state
            ctx
            (tc_core.tc-env-with-cache env)
            checked-program
            checked-paths
            ""
            lower-names
            lower-mode))
          [(Err diag-box)
            (when
              need-proof?
              (pointer_proof.pointer-proof-input-release! proof-input))
            (tc_core.tc-checked-let-binding-facts-finish! let-facts)
            (lower.compiler-lower-state-release-arenas! lower-state)
            (BuildPackageLibCode.Failed
              (compiler_driver_core.compiler-driver-emit-or-render-source-diagnostic
                (deref diag-box)))]
          [(Ok whole-program whole-spans lower-owner)
            (when
              need-proof?
              (let
                [proof-err : String
                  (pointer_proof.pointer-proof-input-error
                    proof-input
                    (& whole-program)
                    (& whole-spans))]
                [diags : compiler_diagnostic.CompilerDiagnosticList
                  (if (> (string.string-length (& proof-err)) 0)
                    (ffi_prov.ffi-abi-table-unproven-return-provenance
                      c-abi-table
                      proof-err)
                    (ffi_prov.ffi-abi-table-check-return-provenance
                      c-abi-table
                      (& whole-program)
                      proof-input))]
                (pointer_proof.pointer-proof-input-release! proof-input)
                (when
                  (>
                    (compiler_diagnostic.compiler-diagnostic-list-count diags)
                    0)
                  (let
                    [message : String
                      (if (events.machine?)
                        (begin
                          (compiler_driver_core.compiler-driver-emit-diagnostics!
                            (& diags))
                          "")
                        (compiler_driver_core.compiler-driver-render-source-diagnostic
                          (compiler_diagnostic.compiler-diagnostic-list-first
                            (& diags))))]
                    (tc_core.tc-checked-let-binding-facts-finish! let-facts)
                    (lower.compiler-lower-state-release-arenas! lower-owner)
                    (return (BuildPackageLibCode.Failed message))))))
            (tc_core.tc-checked-let-binding-facts-finish! let-facts)
            (let
              ;; Policy 1 keeps the program and only plans which prebuilt
              ;; startup wrappers it needs.
              [planned : compact_ir.TliHydratedCompactProgram
                (compact_ir.tli-hydrate-compact-ir-from-ptrs!
                  (load.compiler-load-session-state-tli-catalog-ptr
                    load-session)
                  (load.compiler-load-session-state-tli-facts-ptr load-session)
                  pools
                  whole-program
                  (if request.embed-providers
                    1
                    0))]
              [prebuilt-inits : (__tl_dyn-array String)
                (compact_ir.tli-filter-startup-init-symbols
                  (& planned.startup-plan)
                  (& planned.program))]
              [part-result : tli_extract.ResultTliPartitionedEmit
                (events.compiler-phase
                  "emit-modules"
                  (& request.entry-path)
                  (tli_extract.tli-emit-partitioned-modules!
                    bundle
                    ""
                    ""
                    ""
                    planned.program
                    whole-spans
                    lower-owner
                    pools
                    job
                    (build-package-lib-partition-output
                      asm-path
                      (& request.manifest.name))
                    target
                    mode
                    (be_facts.compiler-backend-target-windows? target)
                    request.resolved.values.opt-level
                    false
                    request.embed-providers
                    (& prebuilt-inits)))]
              (lower.compiler-lower-state-release-arenas! lower-owner)
              (match part-result
                [(Err message) (BuildPackageLibCode.Failed message)]
                [(Ok emitted) (BuildPackageLibCode.Emitted emitted)]))])))))

(cfg
  (any compiler-surface-producer compiler-build-identity embedded-stdlib-tlci)
  (define (build-package-lib-publish-staged!
    [request : (& BuildPackageEmitRequest)]
    [session : (&mut BuildPackageLintSession)]
    [stage : BuildPackageStagePaths]
    [resolved : String]
    [native : String]
    [host : String]
    [tlci-text : String]
    [has-c-abi : bool])
    (:cold) : i64
    (let
      [lint
        (if (string.eq (& request.lint-stamp) "")
          ""
          (str_cat.str-cat-scoped request.lint-stamp session.rendered))]
      [pub
        (pg.LibraryPublication
          (build-package-generation-component
            "assembly"
            (& stage.asm)
            (& request.asm-path))
          (build-package-generation-component
            "archive"
            (& stage.artifact)
            (& request.artifact-path))
          (build-package-generation-component
            "c-header"
            (& stage.c-header)
            (& request.c-header-path))
          (build-package-generation-component
            "c-abi-manifest"
            (& stage.c-manifest)
            (& request.c-manifest-path))
          (build-package-generation-component
            "interface"
            (& stage.tli)
            (& request.tli-path))
          (build-package-generation-component
            "transcript"
            (& stage.fingerprint)
            (&
              (build-package-runtime-fingerprint-path (& request.artifact-path))))
          (build-package-generation-component
            "tlci"
            (& stage.tlci)
            (& request.tlci-path))
          (build-package-generation-component
            "lint"
            (& stage.lint)
            (& (build-package-lint-stamp-path (& request.artifact-path))))
          (pg.opt-level-token request.resolved.values.opt-level)
          (pg.debug-token request.resolved.values.debug)
          has-c-abi
          (and
            (not request.interface-only)
            (not (string.eq (& session.prior.native) (& native))))
          (not (string.eq (& session.prior.host) (& host)))
          false
          (not (string.eq (& session.prior.lint) (& lint))))]
      (unless
        (string.eq (& tlci-text) "")
        (match (build_run_core.source-tool-write-file
          (& stage.tlci)
          (& tlci-text)
          "build: failed to write package tlci")
          [(Err message)
            (build-package-clean-stage (& stage))
            (events.report-error message)
            (return 1)]
          [(Ok) unit]))
      (set!
        session.prior.request
        (string.copy (& request.lib-input-transcript)))
      (set! session.prior.resolved resolved)
      (set! session.prior.host host)
      (set! session.prior.native native)
      (set! session.prior.lint lint)
      (when request.interface-only (set! session.prior.members (cli_svec.new)))
      (compiler_driver_core.compiler-driver-reset-file-state!)
      (let
        [mask (build-package-publication-cancel-enter)]
        [result
          (if (= mask -1)
            (pg.Committed.CommitFailed "failed to defer cancellation")
            (pg.commit-library!
              (&mut session.prior)
              (&mut pub)
              (& request.lib-coordinate)
              mask
              build-package-publication-cancelled?))]
        [failed
          (match result
            [(CommitFailed why)
              (pg.collect! (& (fs.dirname (& request.artifact-path))))
              (events.report-error
                (str_cat.str-cat "build: cannot publish library: " why))
              true]
            [(ViewsFailed why)
              (events.report-error
                (str_cat.str-cat
                  "build: library committed but cannot update view: "
                  why))
              true]
            [(Committed) false])]
        [cleanup (build-package-clean-stage-checked (& stage))]
        [status
          (if (= mask -1)
            0
            (build-package-publication-cancel-leave mask))]
        (when
          (!= status 0)
          (when
            (= status 1)
            (events.report-error
              "build: failed to restore cancellation delivery"))
          (return status))
        (when (or failed (!= cleanup 0)) (return 1))
        (build-package-library-artifacts!
          request
          (& (pg.archive-digest (& session.prior)))
          (& session.prior.members)
          pub.native-dirty
          true
          pub.interface-dirty
          (pg.has-host? (& session.prior))
          pub.host-dirty
          (pg.has-c-abi? (& session.prior)))
        (if request.interface-only
          0
          (build-package-announce-freshness
            (string.copy (& request.artifact-path))
            (if (pg.has-host? (& session.prior))
              (string.copy (& request.tlci-path))
              "")
            true
            pub.host-dirty
            request.announce))))))

(cfg
  (any compiler-surface-producer compiler-build-identity embedded-stdlib-tlci)
  (define (build-package-lib-finish-archive!
    [request : (& BuildPackageEmitRequest)]
    [input-transcript : String]
    [stage : BuildPackageStagePaths]
    [emitted : tli_extract.TliPartitionedEmitResult]
    [identity-entries : cli_svec.Vec]
    [target : be_state.CompilerBackendTarget]
    [session : (&mut BuildPackageLintSession)]
    [tlci-text : String]
    [host : String]
    [c-abi-digest : String]
    [c-header-text : String]
    [c-abi-canonical : String])
    (:cold) : i64
    (let
      [partitions (text_buf.empty)]
      (for [module (& emitted.members)]
        (set!
          partitions
          (text_buf.append
            partitions
            (str_cat.str-cat
              (pg.field "partition" (string.copy (& module.file)))
              (pg.field "size" (string.int->string module.asm-size))
              (pg.field "sha256" (string.copy (& module.asm-sha256)))))))
      (when
        (= emitted.members.len 0)
        (match (build_run_core.source-tool-write-file
          (& stage.asm)
          "; empty library package\n"
          "build: failed to stage package library assembly")
          [(Ok) unit]
          [(Err message)
            (build-package-clean-stage (& stage))
            (events.report-error message)
            (return 1)]))
      (unless emitted.embedded-providers (set! identity-entries (cli_svec.new)))
      (match (sha256.finalize! (&mut emitted.asm-hash))
        [(Sha256FinalizeOk digest)
          (cli_svec.push-ref!
            (&mut identity-entries)
            (build_run_core.source-tool-identity-entry
              (& request.manifest.name)
              (& (sha256.to-hex (& digest)))))]
        [_
          (build-package-clean-stage (& stage))
          (events.report-error "build: cannot digest package library assembly")
          (return 1)])
      (let
        [empty-name
          (str_cat.str-cat
            "000_"
            (tli_extract.tli-partition-sanitize-module-filename
              (& request.manifest.name))
            ".s")]
        [native
          (str_cat.str-cat
            (pg.field
              "archive-route"
              (string.copy (& build_run_core.source-tool-archive-route)))
            (pg.field
              "archive-profile"
              (build_run_core.source-tool-archive-profile target))
            (pg.field "empty" (string.copy (& empty-name)))
            (pg.field "partitions" (text_buf.render partitions))
            (pg.field
              "identities"
              (if (= emitted.members.len 0)
                ""
                (pg.rows "identity" (& identity-entries))))
            (pg.field
              "providers"
              (pg.rows "source-provider" (& emitted.providers)))
            (pg.field "c-abi" (string.copy (& c-abi-digest))))]
        [has-c-abi : bool (not (string.eq (& c-abi-digest) ""))]
        (unless
          (string.eq (& native) (& session.prior.native))
          (match (build_run_core.source-tool-write-module-archive
            target
            (& emitted.members)
            (& empty-name)
            (& stage.artifact)
            (& identity-entries))
            [(Err message)
              (build-package-clean-stage (& stage))
              (events.report-error message)
              (return 1)]
            [(Ok members) (set! session.prior.members members)])
          (when
            has-c-abi
            (match (io.try-read-file (& stage.artifact))
              [(io.ErrIoBytes err)
                (build-package-clean-stage (& stage))
                (events.report-error
                  (str_cat.str-cat
                    "build: cannot read staged archive for C ABI manifest: "
                    (io.error-message err)))
                (return 1)]
              [(io.OkIoBytes archive-buf)
                (let
                  [archive-art
                    (ffi_header.FfiCAbiArtifact
                      (gen.host-basename (& request.artifact-path))
                      (byte_buf.len (& archive-buf))
                      (gen.bytes-digest (byte_buf.as-bytes (& archive-buf))))]
                  [header-art
                    (ffi_header.FfiCAbiArtifact
                      (gen.host-basename (& request.c-header-path))
                      (string.string-length (& c-header-text))
                      (pg.digest (& c-header-text)))]
                  [target-name : String
                    (if (be_facts.compiler-backend-target-windows? target)
                      "windows-x86_64"
                      "linux-x86_64")]
                  [profile-name : String
                    (pkg_profile.package-profile-name
                      (pkg_profile.clone-package-profile
                        (& request.resolved.values.profile)))]
                  [manifest-text : String
                    (ffi_header.ffi-c-abi-manifest-encode-canonical
                      ffi_header.ffi-c-abi-manifest-schema-version
                      (& request.producer-identity)
                      (& request.manifest.name)
                      (& request.manifest.version)
                      (& target-name)
                      (& profile-name)
                      (& c-abi-digest)
                      (& archive-art)
                      (& header-art)
                      (& c-abi-canonical))]
                  (match (build_run_core.source-tool-write-file
                    (& stage.c-header)
                    (& c-header-text)
                    "build: failed to stage package C header")
                    [(Err message)
                      (build-package-clean-stage (& stage))
                      (events.report-error message)
                      (return 1)]
                    [(Ok) unit])
                  (match (build_run_core.source-tool-write-file
                    (& stage.c-manifest)
                    (& manifest-text)
                    "build: failed to stage package C ABI manifest")
                    [(Err message)
                      (build-package-clean-stage (& stage))
                      (events.report-error message)
                      (return 1)]
                    [(Ok) unit]))])))
        (build-package-lib-publish-staged!
          request
          session
          stage
          input-transcript
          native
          host
          tlci-text
          has-c-abi)))))

(cfg
  (any compiler-surface-producer compiler-build-identity embedded-stdlib-tlci)
  (define (build-package-emit-lib-tli!
    [scope : compiler_driver_core.CompilerDriverPackageRuntimeScope]
    [request : (& BuildPackageEmitRequest)]
    [session : (&mut BuildPackageLintSession)]
    [input-transcript : String]
    [stdlib-ids : cli_svec.Vec]
    [decls : ast.AstDeclList]
    [raw-paths : ast.AstDeclPathList]
    [owned-paths : ast.AstDeclPathList]
    [cfgs : sym_i64_env.SymI64Env]
    [check-expanded : bool]
    [reachable-files : (& cli_svec.Vec)]
    [already-preflighted : (& cli_svec.Vec)]
    [expanded-preflight-out : (&mut cli_svec.Vec)])
    (:cold) : i64
    (let
      [output-dir (fs.dirname (& request.artifact-path))]
      [target : be_state.CompilerBackendTarget
        (be_state.clone-compiler-backend-target (& request.target))]
      [mode : be_state.CompilerBackendMode
        (be_state.clone-compiler-backend-mode (& request.mode))]
      [fingerprint-path : String
        (build-package-runtime-fingerprint-path (& request.artifact-path))]
      [source-digest : i64
        (match (build-package-tlci-source-digest
          (& request.manifest-path)
          (& request.manifest-dir)
          (& request.lib-sources)
          (& request.producer-identity))
          [(Err message)
            (build-package-runtime-scope-release! scope)
            (events.report-error message)
            (return 1)]
          [(Ok digest) digest])]
      (let
        [pre-sources : (__tl_dyn-array tli_extract.TliSource)
          (build-package-lib-pre-sources
            (& decls)
            (& raw-paths)
            (& owned-paths)
            (& request.entry-path)
            (& request.manifest.name)
            (& request.manifest-dir)
            (& request.resolved.stdlib-bindings)
            (& request.lib-sources))]
        [raw-by-owned : build_string_i64_map.Map
          (build-package-lib-owned-path-slots (& owned-paths))]
        [_capture-fe : unit
          (compiler_driver_core.compiler-driver-package-runtime-capture-frontend!
            (&mut scope))]
        [tc-program : ast.AstProgram (ast.AstProgram.Program (box decls))]
        [tc-pools : ast.AstNodePoolContext
          (ast.ast-node-pool-context-capture-active)]
        [tc-interns : ci.InternCompatState
          (ci.intern-compat-state-capture-active)]
        [cfg-digest : (Array u8 32) (tli_extract.tli-extract-cfg-digest cfgs)]
        [records : (__tl_dyn-array tli_extract.TliExtractModule)
          (tli_extract.tli-extract-open-modules-for-program
            (& tc-program)
            (& owned-paths)
            (& tc-pools)
            (& pre-sources))]
        [job : tc_core.TcJobState scope.state.typecheck-state]
        [let-facts : tc_core.TcCheckedLetBindingFactState
          (tc_core.tc-job-state-checked-let-binding-facts job)]
        [target-triple : String
          (tli_cli.tli-sysroot-target-triple
            (build_run_core.source-tool-backend-target-cfg target))]
        [stage : BuildPackageStagePaths
          (match (build-package-generation-scratch
            (& output-dir)
            (& request.asm-path)
            (& request.obj-path)
            (& request.artifact-path)
            (& fingerprint-path)
            (& request.tli-path)
            (& request.tlci-path))
            [(Err message)
              (build-package-runtime-scope-release! scope)
              (events.report-error message)
              (return 1)]
            [(Ok s) s])]
        [templates : tli_extract.TliPackageTemplates (None)]
        (tc_core.tc-checked-let-binding-facts-begin! let-facts false)
        (match (events.compiler-phase
          "typecheck"
          (& request.entry-path)
          (tli_extract.tli-typecheck-for-extract-and-lower-with-templates
            (tc_api.TypecheckBorrowedRequest
              (&mut scope.state.load-session)
              (& scope.state.typecheck-prefix-cache)
              scope.state.typecheck-state
              tc-program
              owned-paths
              (cli_svec.clone-vec (& request.resolved.stdlib-bindings))
              (load.compiler-load-dirname (& request.entry-path))
              (compiler_check_core.compiler-check-observer-cfgs
                (& session.state)
                cfgs)
              (tc_core.tc-prefix-default-cache-scope)
              tc-pools
              tc-interns
              (tc_core.tc-job-state-semantic-observer
                scope.state.typecheck-state)
              true
              true)
            true
            (&mut templates)))
          [(or (Partial diagnostics _ _ _) (Err diagnostics))
            ;; The diagnostic names package-runtime sources: render it first.
            (let
              [message : String
                (if (events.machine?)
                  (begin
                    (compiler_driver_core.compiler-driver-emit-diagnostics!
                      (& (__tl-box-place diagnostics)))
                    "")
                  (compiler_driver_core.compiler-driver-render-source-diagnostic
                    (compiler_diagnostic.compiler-diagnostic-list-first
                      (& (__tl-box-place diagnostics)))))]
              (tc_core.tc-global-call-effects-finish! job)
              (tc_core.tc-checked-let-binding-facts-finish! let-facts)
              (build-package-runtime-scope-release! scope)
              (build-package-clean-stage (& stage))
              (events.report-error message)
              1)]
          [(Ok _ ctx env checked-paths)
            ;; Check expanded tests before publishing lint so a preflight retry
            ;; does not print non-denied warnings twice.
            (when
              check-expanded
              (let
                [expanded-tests : cli_svec.Vec
                  (build-package-filter-unpreflighted-sources
                    (test_cli_core.tltest-job-expanded-test-package-sources
                      job
                      reachable-files
                      (& request.manifest-dir)
                      (& request.manifest.name)
                      (& request.resolved.stdlib-bindings))
                    already-preflighted)]
                (when
                  (> (cli_svec.len (& expanded-tests)) 0)
                  (set! (deref expanded-preflight-out) expanded-tests)
                  (build-package-lint-abandon! session)
                  (tc_core.tc-global-call-effects-finish! job)
                  (tc_core.tc-checked-let-binding-facts-finish! let-facts)
                  (build-package-runtime-scope-release! scope)
                  (build-package-clean-stage (& stage))
                  (return 0))))
            ;; A denied lint result stops the library before extraction,
            ;; lowering, or any staged artifact is committed.
            (when
              (build-package-lint-gate!
                session
                (& request.lint)
                (& request.entry-path))
              (tc_core.tc-global-call-effects-finish! job)
              (tc_core.tc-checked-let-binding-facts-finish! let-facts)
              (build-package-runtime-scope-release! scope)
              (build-package-clean-stage (& stage))
              (return 1))
            ;; The archive commits with the warnings it published, so a
            ;; fresh archive under the same lint replays them.
            (when
              (and
                (not request.interface-only)
                (> (string.string-length (& request.lint-stamp)) 0))
              (match (build_run_core.source-tool-write-file
                (& stage.lint)
                (& (str_cat.str-cat-scoped request.lint-stamp session.rendered))
                "build: failed to stage package lint stamp")
                [(Ok) unit]
                [(Err message)
                  (tc_core.tc-global-call-effects-finish! job)
                  (tc_core.tc-checked-let-binding-facts-finish! let-facts)
                  (build-package-runtime-scope-release! scope)
                  (build-package-clean-stage (& stage))
                  (events.report-error message)
                  (return 1)]))
            (tc_core.tc-checked-let-binding-facts-freeze! let-facts)
            (let
              ;; Capture the expanded program: a `: Decls` or `: Module`
              ;; macro's generated `defmacro` exists only after expansion,
              ;; and the companion catalog must carry it.
              [checked-decls : ast.AstDeclList
                (match (tc_core.tc-context-program ctx)
                  [(ast.AstProgram.Program decls-box) (deref decls-box)])]
              [checked-raw-paths : ast.AstDeclPathList
                (build-package-lib-checked-raw-paths
                  (& checked-paths)
                  (& raw-paths)
                  (& raw-by-owned))]
              [c-abi-owned-paths : ast.AstDeclPathList
                (build-package-lib-c-abi-owned-paths
                  (& checked-raw-paths)
                  (& request.lib-sources))]
              [c-abi-target : compiler_abi.CompilerRegTargetAbi
                (if (be_facts.compiler-backend-target-windows? target)
                  compiler_abi.CompilerRegTargetAbi.Windows
                  compiler_abi.CompilerRegTargetAbi.Linux)]
              [c-abi-table : ffi_abi.FfiAbiTable
                (match (ffi_abi.ffi-abi-table-from-checked-owned
                  ctx
                  (& c-abi-owned-paths)
                  (string.copy (& request.manifest.name))
                  c-abi-target)
                  [(Ok table) table]
                  [(Err diagnostics)
                    (let
                      [message : String
                        (if (events.machine?)
                          (begin
                            (compiler_driver_core.compiler-driver-emit-diagnostics!
                              (& diagnostics))
                            "")
                          (compiler_driver_core.compiler-driver-render-source-diagnostic
                            (compiler_diagnostic.compiler-diagnostic-list-first
                              (& diagnostics))))]
                      (tc_core.tc-global-call-effects-finish! job)
                      (tc_core.tc-checked-let-binding-facts-finish! let-facts)
                      (build-package-runtime-scope-release! scope)
                      (build-package-clean-stage (& stage))
                      (events.report-error message)
                      (return 1))])]
              [native-context
                (compiler_tlci_native_producer.tlci-native-source-context-new
                  (tc_core.tc-context-pools ctx)
                  (ci.intern-compat-state-capture-active))]
              [_
                (set!
                  native-context.call-targets
                  (tc_core.macro-call-targets! ctx))]
              [exports : ResultBuildPackageTlciExports
                (build-package-tlci-capture-exports
                  (& native-context)
                  (& request.manifest)
                  (& request.resolved.stdlib-bindings)
                  mode
                  (& checked-decls)
                  checked-raw-paths
                  (& request.manifest-dir)
                  (& request.lib-sources)
                  (tc_core.tc-job-state-macro-call-sites
                    (tc_core.tc-context-job-state ctx)).address)]
              [macro-names : (__tl_dyn-array String)
                (match (& exports)
                  [(Ok _ names _ _)
                    (let
                      [n : i64 (array-length names)]
                      [dst : (__tl_dyn-array String) (__tl_make-array String n)]
                      (for [i (iterator.range 0 n)]
                        (set!
                          (array-ref dst i)
                          (string.copy (& (array-ref names i)))))
                      dst)]
                  [(Err message)
                    (tc_core.tc-global-call-effects-finish! job)
                    (tc_core.tc-checked-let-binding-facts-finish! let-facts)
                    (build-package-runtime-scope-release! scope)
                    (build-package-clean-stage (& stage))
                    (events.report-error message)
                    (return 1)])]
              [checked-paths : ast.AstDeclPathList
                (build-package-lib-instance-paths
                  (& checked-decls)
                  checked-paths
                  (& pre-sources)
                  false)]
              [all-sources : (__tl_dyn-array tli_extract.TliSource)
                (tli_extract.tli-extract-add-package-template-sources
                  (& templates)
                  (tli_extract.tli-extract-add-generated-sources
                    ctx
                    (& checked-paths)
                    (& pre-sources)
                    false))]
              [all-records : (__tl_dyn-array tli_extract.TliExtractModule)
                (tli_extract.tli-extract-extend-records records (& all-sources))]
              [companion : tli_extract.TliPackageCompanionBinding
                (tli_extract.TliPackageCompanionBinding
                  (string.copy (& request.manifest.name))
                  (> (array-length macro-names) 0)
                  (make-array u8 32)
                  macro-names
                  (tli_extract.tli-extract-template-modules (& templates)))]
              [bundle : tli.TliBundle
                (tli_extract.tli-extract-checked-with-companion
                  ctx
                  env
                  (& checked-paths)
                  (& all-sources)
                  all-records
                  (& cfg-digest)
                  0
                  (string.copy (& request.producer-identity))
                  target-triple
                  true
                  (& companion))]
              (match (tli_extract.tli-extract-package-templates!
                (&mut bundle)
                (& all-sources)
                (& request.manifest.name)
                (& templates)
                (tc_core.tc-context-pools ctx))
                [(Ok) unit]
                [(Err message)
                  (tc_core.tc-global-call-effects-finish! job)
                  (tc_core.tc-checked-let-binding-facts-finish! let-facts)
                  (build-package-runtime-scope-release! scope)
                  (build-package-clean-stage (& stage))
                  (io.print-error message)
                  (return 1)])
              (tc_core.tc-global-call-effects-finish! job)
              (let
                [code : BuildPackageLibCode
                  (if request.interface-only
                    (begin
                      (tc_core.tc-checked-let-binding-facts-finish! let-facts)
                      (BuildPackageLibCode.InterfaceOnly))
                    (build-package-lib-lower-and-emit
                      ctx
                      env
                      (build-package-lib-instance-paths
                        (& checked-decls)
                        checked-paths
                        (& pre-sources)
                        true)
                      job
                      let-facts
                      (&mut bundle)
                      (& stage.asm)
                      target
                      mode
                      request
                      (& scope.state.load-session)
                      (& c-abi-table)))]
                ;; Lowering above emits the full bundle's generated objects into
                ;; the archive; the published interface omits modules an attached
                ;; upstream bundle owns and pins their imports to its digests.
                [_prune : unit
                  (begin
                    (tli_extract.tli-extract-prune-attached-generated-modules!
                      (&mut bundle)
                      (& scope.state.load-session)
                      (array-length pre-sources)
                      (& all-sources))
                    (build-package-lib-snapshot-external-imports!
                      (&mut bundle)
                      (& scope.state.load-session)))]
                ;; The extracted bundle still names package-runtime strings: encode it
                ;; while the runtime is live, so finishing reads only owned bytes.
                [host (build-package-host-capture (& exports) source-digest)]
                [c-abi-canonical : String
                  (if (> c-abi-table.exports.len 0)
                    (ffi_abi.ffi-abi-table-canonical-serialize (& c-abi-table))
                    "")]
                [c-abi-digest : String
                  (if (> c-abi-table.exports.len 0)
                    (ffi_abi.ffi-abi-canonical-semantic-digest
                      (& c-abi-canonical))
                    "")]
                [c-header-text : String
                  (if (> c-abi-table.exports.len 0)
                    (ffi_header.ffi-header-render (& c-abi-table))
                    "")]
                [interface : ResultBuildPackageLibInterface
                  (build-package-lib-encode-interface (&mut bundle))]
                (match (& code)
                  [(Failed message)
                    (build-package-runtime-scope-release! scope)
                    (build-package-clean-stage (& stage))
                    (events.report-error (string.copy message))
                    (return 1)]
                  [_ unit])
                (match (& interface)
                  [(Err message)
                    (build-package-runtime-scope-release! scope)
                    (build-package-clean-stage (& stage))
                    (events.report-error (string.copy message))
                    (return 1)]
                  [_ unit])
                ;; If building another runtime target (e.g. Windows after Linux)
                ;; under the same profile, reuse the sibling target's verified
                ;; host-TLCI generation when its host capture matches.
                (when
                  (and
                    (not (string.eq (& host) ""))
                    (not (pg.has-host? (& session.prior))))
                  (let
                    [_ : bool
                      (pg.seed-sibling-host-tlci!
                        (&mut session.prior)
                        (& request.artifact-path)
                        (& request.manifest.name)
                        (& request.manifest.version)
                        (& request.producer-identity))]
                    unit))
                ;; Finishing reads only owned capture text and interface bytes, so lowering
                ;; (released by the emit) and the package frontend retire first.
                (build-package-runtime-scope-release! scope)
                (let
                  [tlci-emitted : BuildPackageTlciEmitted
                    (build-package-tlci-emit-optional
                      exports
                      (string.copy (& request.producer-identity))
                      source-digest
                      (& host)
                      (& session.prior))]
                  (match tlci-emitted
                    [(Err message)
                      (build-package-clean-stage (& stage))
                      (events.report-error message)
                      1]
                    [_
                      (let
                        [stamped : ResultBuildPackageLibInterface
                          (match (& tlci-emitted)
                            [(SomeTlci _ digest)
                              (match (& interface)
                                [(Ok bytes)
                                  (build-package-lib-stamp-interface
                                    bytes
                                    digest)]
                                [(Err message)
                                  (ResultBuildPackageLibInterface.Err
                                    (string.copy message))])]
                            [_ interface])]
                        [tlci-text : String
                          (match tlci-emitted
                            [(SomeTlci text _) text]
                            [_ ""])]
                        (match stamped
                          [(Err message)
                            (build-package-clean-stage (& stage))
                            (events.report-error message)
                            (return 1)]
                          [(Ok encoded-arr)
                            (let
                              [encoded-buf : byte_buf.ByteBuf
                                (byte_buf.from-array encoded-arr)]
                              (match (io.try-write-file
                                (& stage.tli)
                                (byte_buf.as-bytes (& encoded-buf)))
                                [(OkIoUnit) unit]
                                [(ErrIoUnit err)
                                  (build-package-clean-stage (& stage))
                                  (events.report-error
                                    (str_cat.str-cat
                                      "build: failed to write package tli: "
                                      (io.error-message err)))
                                  (return 1)]))])
                        (match code
                          [(Emitted emitted)
                            (build-package-lib-finish-archive!
                              request
                              input-transcript
                              stage
                              emitted
                              stdlib-ids
                              target
                              session
                              tlci-text
                              host
                              c-abi-digest
                              c-header-text
                              c-abi-canonical)]
                          [_
                            (build-package-lib-publish-staged!
                              request
                              session
                              stage
                              input-transcript
                              ""
                              host
                              tlci-text
                              false)]))]))))])))))

(define (build-package-doctest-paths
  [owner : (& str)]
  [paths : ast.AstDeclPathList])
  (:cold) : ast.AstDeclPathList
  (let
    [out : ast.AstDeclPathList (ast.ast-decl-path-list-new)]
    [index : i64 (ast.ast-decl-path-list-len (& paths))]
    (while (> index 0)
      (-= index 1)
      (let
        [path : String (ast.ast-decl-path-list-get (& paths) index "")]
        [owner-id : i64
          (ast.ast-decl-path-list-owner-id
            (& paths)
            index
            cbi.compiler-builtin-id-fix-empty)]
        [provenance-id : i64
          (ast.ast-decl-path-list-provenance-id
            (& paths)
            index
            cbi.compiler-builtin-id-fix-empty)]
        (unless
          (build-package-tlci-stdlib-path? owner path)
          (set!
            out
            (ast.ast-decl-path-list-prepend-builder-with-owner-and-provenance-id
              path
              owner-id
              provenance-id
              out)))))
    out))

(define (build-package-closure-doctest-status
  [owner : String]
  [entry-path : String]
  [target : be_state.CompilerBackendTarget]
  [profile : pkg_profile.PackageProfile]
  [stdlib-roots : cli_svec.Vec]
  [cfg-names : (& cfg-names cli_svec.Vec)]
  [graph-cfgs : (& cfg_core.CompilerCfgSnapshot)]
  [graph-roots : (& cli_svec.Vec)]
  [manifest-dir : String]
  [deps : load.CompilerPkgDeps]
  [emit-entry : bool]
  [debug? : bool])
  (:cold) : i64
  (load.compiler-load-session-set-package-profile!
    (load.compiler-load-serial-test-session-state)
    profile)
  (match (compiler_driver_core.compiler-driver-load-package-discovery-paths
    entry-path
    target
    cfg-names
    graph-cfgs
    graph-roots
    (& stdlib-roots)
    (& manifest-dir)
    (& deps)
    emit-entry
    true
    debug?)
    [(Err diag)
      (events.report-error
        (compiler_driver_core.compiler-driver-emit-or-render-source-diagnostic
          (deref diag)))
      1]
    [(Ok paths)
      (doc_test.doc-test-report-status
        (doc_test.doc-test-typecheck-package-paths-with-roots-and-cfg
          (build-package-doctest-paths (& owner) paths)
          stdlib-roots
          manifest-dir
          deps
          (compiler_check_core.compiler-check-package-config
            (compiler_driver_core.compiler-driver-target-cfgs-with-debug
              target
              (target_cfg.compiler-target-user-cfgs cfg-names)
              debug?)
            (cfg_core.compiler-cfg-snapshot-to-env graph-cfgs)
            (cli_svec.clone-vec graph-roots))))]))

(cfg
  (any compiler-surface-producer compiler-build-identity embedded-stdlib-tlci)
  (defstruct BuildPackageEmitRequest
    (tools native_tools.SourceToolBindings)
    (manifest-path String)
    (manifest load.CompilerPkgManifest)
    (resolved load.ResolvedCompilerConfig)
    (target be_state.CompilerBackendTarget)
    (mode be_state.CompilerBackendMode)
    (producer-identity String)
    (entry-path String)
    (manifest-dir String)
    (kind load.CompilerPkgKind)
    (asm-path String)
    (obj-path String)
    (artifact-path String)
    (tli-path String)
    (tlci-path String)
    (c-header-path String)
    (c-manifest-path String)
    (admission bool)
    (lib-coordinate String)
    (lib-input-transcript String)
    (lib-sources cli_svec.Vec)
    (manifest-link-inputs build_run_core.SourceToolNativeLink)
    (dep-link-inputs build_run_core.SourceToolNativeLink)
    (emit-entry bool)
    (compile-cfgs cfg_core.CompilerCfgSnapshot)
    (announce bool)
    (graph-cfgs cfg_core.CompilerCfgSnapshot)
    (graph-roots cli_svec.Vec)
    ;; The graph root's debug, which its stdlib providers read (#11970).
    (root-debug bool)
    ;; Whether the archive carries its source stdlib providers (#12395).
    (embed-providers bool)
    (invocation cli_option.CompilerInvocationPaths)
    (interface-only bool)
    (validation-deps load.CompilerPkgDeps)
    (validate-tests bool)
    ;; The configured lint this artifact publishes from its production check.
    (lint check_cli_core.SelfhostCheckLint)
    ;; A library's lint stamp header, or none when its build publishes no
    ;; lint; the stamp beside the archive must start with it to be replayed.
    (lint-stamp String)))

(cfg
  (any compiler-surface-producer compiler-build-identity embedded-stdlib-tlci)
  (define (build-package-library-artifacts!
    [request : (& BuildPackageEmitRequest)]
    [archive-digest : (& str)]
    [members : (& cli_svec.Vec)]
    [runtime-dirty : bool]
    [inputs-dirty : bool]
    [tli-dirty : bool]
    [has-tlci : bool]
    [tlci-dirty : bool]
    [has-c-abi : bool]) : unit
    (when
      (events.enabled?)
      (let
        [identity : BuildArtifactIdentity
          (build-artifact-identity
            (& request.manifest.name)
            (be_state.clone-compiler-backend-target (& request.target))
            (pkg_profile.clone-package-profile
              (& request.resolved.values.profile)))]
        (when
          (not (string.eq archive-digest ""))
          (events.archive-artifact!
            (& identity.name)
            (& identity.target)
            (& identity.profile)
            (& request.artifact-path)
            runtime-dirty
            (& build_run_core.source-tool-archive-route)
            (&
              (build_run_core.source-tool-archive-profile
                (be_state.clone-compiler-backend-target (& request.target))))
            archive-digest
            members)
          (build-artifact!
            (& identity)
            "assembly"
            (& request.asm-path)
            runtime-dirty)
          (build-artifact!
            (& identity)
            "runtime-inputs"
            (&
              (build-package-runtime-fingerprint-path (& request.artifact-path)))
            inputs-dirty)
          (when
            has-c-abi
            (build-artifact!
              (& identity)
              "c-header"
              (& request.c-header-path)
              runtime-dirty)
            (build-artifact!
              (& identity)
              "c-abi-manifest"
              (& request.c-manifest-path)
              runtime-dirty)))
        (build-artifact! (& identity) "tli" (& request.tli-path) tli-dirty)
        (when
          has-tlci
          (build-artifact! (& identity) "tlci" (& request.tlci-path) tlci-dirty))))))

(cfg
  (any compiler-surface-producer compiler-build-identity embedded-stdlib-tlci)
  (defenum ResultBuildPackageEmit
    (Finished i64)
    (StaticPreflight cli_svec.Vec bool)
    (ExpandedPreflight cli_svec.Vec)
    ;; The archive predicted fresh was stale: retry with the lint scanned.
    (Rescan)))

(cfg
  (any compiler-surface-producer compiler-build-identity embedded-stdlib-tlci)
  (defenum BuildPackageObservedEmit
    ;; The observed path released the runtime scope before returning.
    (ObservedReleased ResultBuildPackageEmit)
    ;; The early exit kept the runtime scope live for its caller to release.
    (ObservedLive
      ResultBuildPackageEmit
      compiler_driver_core.CompilerDriverPackageRuntimeScope)))

(cfg
  (any compiler-surface-producer compiler-build-identity embedded-stdlib-tlci)
  (define (clone-result-build-package-emit
    [value : (& value ResultBuildPackageEmit)])
    (:cold) : ResultBuildPackageEmit
    (match value
      [(Finished status) (Finished status)]
      [(StaticPreflight inline-sources doctests)
        (StaticPreflight (cli_svec.clone-vec inline-sources) doctests)]
      [(ExpandedPreflight inline-sources)
        (ExpandedPreflight (cli_svec.clone-vec inline-sources))]
      [(Rescan) (Rescan)])))

(cfg
  (any compiler-surface-producer compiler-build-identity embedded-stdlib-tlci)
  (define (build-package-filter-unpreflighted-sources
    [candidates : cli_svec.Vec]
    [already-preflighted : (& cli_svec.Vec)])
    (:cold) : cli_svec.Vec
    (let
      [already-count : i64 (cli_svec.len already-preflighted)]
      (when (<= already-count 0) (return candidates))
      (let
        [out : cli_svec.Vec (cli_svec.new)]
        (for [index (iterator.range 0 (cli_svec.len (& candidates)))]
          (let
            [candidate : String (cli_svec.get (& candidates) index "")]
            [candidate-norm : String
              (load.compiler-load-normalize-path (& candidate))]
            [seen? : bool false]
            (for [j (iterator.range 0 already-count)]
              (unless
                seen?
                (let
                  [prior : String (cli_svec.get already-preflighted j "")]
                  (when
                    (or
                      (string.eq (& candidate) (& prior))
                      (string.eq
                        (& candidate-norm)
                        (& (load.compiler-load-normalize-path (& prior)))))
                    (set! seen? true)))))
            (unless seen? (cli_svec.push-ref! (&mut out) candidate))))
        out))))

(cfg
  (any compiler-surface-producer compiler-build-identity embedded-stdlib-tlci)
  ;; Lint collector and test-phase findings carried across a package build's
  ;; inline-test preflight and final production attempt so `lint-scan` runs
  ;; once and test-phase findings merge after production findings.
  (defstruct BuildPackageLintHandoff
    (ready bool)
    (collector lint_driver_core.SelfhostLintMustUseCollector)
    (test-findings (__tl_dyn-array lint_core.LintFindings))))

(cfg
  (any compiler-surface-producer compiler-build-identity embedded-stdlib-tlci)
  (define (build-package-lint-handoff-empty [path : (& str)])
    (:cold) : BuildPackageLintHandoff
    (BuildPackageLintHandoff
      false
      (lint_driver_core.selfhost-lint-must-use-collector path)
      (__tl_make-array lint_core.LintFindings 0))))

(cfg
  (any compiler-surface-producer compiler-build-identity embedded-stdlib-tlci)
  (define (build-package-lint-take-test-findings!
    [handoff : (&mut BuildPackageLintHandoff)])
    (:cold) : unit
    (let
      [count : i64 (array-length handoff.collector.batch)]
      (when
        (= (array-length handoff.test-findings) 0)
        (let
          [empty : (__tl_dyn-array lint_core.LintFindings)
            (__tl_make-array lint_core.LintFindings count)]
          (for [i (iterator.range 0 count)]
            (set! (array-ref empty i) (lint_core.lint-findings-empty)))
          (set! handoff.test-findings empty)))
      (for [i (iterator.range 0 count)]
        (let
          [floor : i64 (array-ref handoff.collector.floor i)]
          [all : lint_core.LintFindings
            (replace!
              (array-ref handoff.collector.batch i).findings
              (lint_core.lint-findings-empty))]
          [kept : lint_core.LintFindings (lint_core.lint-findings-empty)]
          [extra : lint_core.LintFindings
            (replace!
              (array-ref handoff.test-findings i)
              (lint_core.lint-findings-empty))]
          (for [at (iterator.range 0 all.len)]
            (let
              [finding : lint_core.LintFinding
                (lint_core.lint-findings-ref (& all) at)]
              (if (< at floor)
                (set! kept (lint_core.lint-findings-add finding kept))
                (set! extra (lint_core.lint-findings-add finding extra)))))
          (set! (array-ref handoff.collector.batch i).findings kept)
          (set! (array-ref handoff.test-findings i) extra))))
    (set! handoff.collector.floor (__tl_make-array i64 0))))

(define (build-lint-merge-test-findings!
  [collector : (&mut lint_driver_core.SelfhostLintMustUseCollector)]
  [test-findings : (&mut (__tl_dyn-array lint_core.LintFindings))])
  (:cold) : unit
  (let
    [count : i64 (array-length (deref test-findings))]
    (when (<= count 0) (return unit))
    (lint_driver_core.selfhost-lint-collector-begin-test-phase! collector)
    (for [i (iterator.range 0 count)]
      (let
        [extra : lint_core.LintFindings
          (replace!
            (array-ref (deref test-findings) i)
            (lint_core.lint-findings-empty))]
        [merged : lint_core.LintFindings
          (replace!
            (array-ref collector.batch i).findings
            (lint_core.lint-findings-empty))]
        (for [at (iterator.range 0 extra.len)]
          (set!
            merged
            (lint_core.lint-findings-add
              (lint_core.lint-findings-ref (& extra) at)
              merged)))
        (set! (array-ref collector.batch i).findings merged)))
    (lint_driver_core.selfhost-lint-collector-finish-test-phase! collector)))

(cfg
  (any compiler-surface-producer compiler-build-identity embedded-stdlib-tlci)
  (define (build-package-emit-attempt-unlocked
    [handoff : (&mut BuildPackageRunHandoff)]
    [lint-handoff : (&mut BuildPackageLintHandoff)]
    [selections : (&mut pa.Selections)]
    [request : (& BuildPackageEmitRequest)]
    [check-static : bool]
    [check-expanded : bool]
    [preflighted-sources : (& cli_svec.Vec)]
    [predict : bool])
    (:cold) : ResultBuildPackageEmit
    (let
      [home : arena.Arena (arena.current)]
      (with-scratch
        (let
          [scope : compiler_driver_core.CompilerDriverPackageRuntimeScope
            (unsafe
              ;; unsafe: installs the global load session; replaced before this arena ends
              (compiler_driver_core.compiler-driver-package-runtime-scope-new-with-paths
                home
                (& request.invocation)))]
          [result : ResultBuildPackageEmit
            (in-arena
              home
              (unsafe
                ;; unsafe: the runtime scope owns the loaded frontend and TLI catalogs
                (build-package-emit-one-in-runtime-scope
                  handoff
                  lint-handoff
                  selections
                  scope
                  request
                  check-static
                  check-expanded
                  preflighted-sources
                  predict)))]
          result)))))

(define (build-package-profile-lock-path [output-dir : (& str)])
  (:cold) : String
  (str_cat.str-cat (string.copy output-dir) ".typelisp-artifact.lock"))

;; Each package profile shares its artifact names across compiler processes.
;; Keep the guard beside the profile directory so clean can remove its outputs.
;; Hold it from freshness through publication, with preflight workers between
;; attempts.
(cfg
  (any compiler-surface-producer compiler-build-identity embedded-stdlib-tlci)
  (define (build-package-emit-attempt-with-handoff
    [handoff : (&mut BuildPackageRunHandoff)]
    [lint-handoff : (&mut BuildPackageLintHandoff)]
    [selections : (&mut pa.Selections)]
    [request : (& BuildPackageEmitRequest)]
    [check-static : bool]
    [check-expanded : bool]
    [preflighted-sources : (& cli_svec.Vec)]
    [predict : bool])
    (:cold) : ResultBuildPackageEmit
    (let
      ;; A dependency's archive has its own directory but shares the interface,
      ;; so both kinds of build take the lock of the directory that holds that.
      [archive-dir : String (fs.dirname (& request.artifact-path))]
      [output-dir : String
        (if (string.eq (& request.tli-path) "")
          (string.copy (& archive-dir))
          (fs.dirname (& request.tli-path)))]
      [guard : String (build-package-profile-lock-path (& output-dir))]
      [_
        (when
          (and request.admission (not (build-package-file-regular? (& guard))))
          (return (Finished 1)))]
      [lock : fs.FsFileLock
        (match (fs.file-lock-acquire (& guard))
          [(OkFsFileLock value) value]
          [(ErrFsFileLock error)
            (events.report-error
              (str_cat.str-cat
                "build: lock package artifact directory: "
                (io.error-message error)))
            (return (Finished 1))])]
      [result : ResultBuildPackageEmit
        (if (or
          request.admission
          (and
            (build-mkdir-ok? (& output-dir))
            (build-mkdir-ok? (& archive-dir))))
          (match (build-package-emit-attempt-unlocked
            handoff
            lint-handoff
            selections
            request
            check-static
            check-expanded
            preflighted-sources
            predict)
            [(Rescan)
              (build-package-emit-attempt-unlocked
                handoff
                lint-handoff
                selections
                request
                check-static
                check-expanded
                preflighted-sources
                false)]
            [(Finished status) (Finished status)]
            [(StaticPreflight inline-sources doctests)
              (StaticPreflight inline-sources doctests)]
            [(ExpandedPreflight inline-sources)
              (ExpandedPreflight inline-sources)])
          (begin
            (events.report-error
              (str_cat.str-cat
                "build: failed to create package output directory "
                output-dir))
            (Finished 1)))]
      (match (fs.file-lock-release lock)
        [(OkIoUnit) result]
        [(ErrIoUnit error)
          (events.report-error
            (str_cat.str-cat
              "build: unlock package artifact directory: "
              (io.error-message error)))
          (Finished 1)]))))

(cfg
  (any compiler-surface-producer compiler-build-identity embedded-stdlib-tlci)
  (define (build-package-emit-attempt
    [selections : (&mut pa.Selections)]
    [request : (& BuildPackageEmitRequest)]
    [check-static : bool]
    [check-expanded : bool]
    [preflighted-sources : (& cli_svec.Vec)]
    [predict : bool])
    (:cold) : ResultBuildPackageEmit
    (with
      ([handoff
          (build-package-run-handoff-new false)
          drop-build-package-run-handoff])
      (let
        [lint-handoff : BuildPackageLintHandoff
          (build-package-lint-handoff-empty (& request.entry-path))]
        (build-package-emit-attempt-with-handoff
          (&mut handoff)
          (&mut lint-handoff)
          selections
          request
          check-static
          check-expanded
          preflighted-sources
          predict)))))

(define (build-package-finish-job!
  [name : (& str)]
  [manifest-path : (& str)]
  [target : (& str)]
  [profile : (& str)]
  [status : i64]) : i64
  (when
    (events.enabled?)
    (with-scratch
      (let
        [out : events.EventRecord (events.begin-record "package-result")]
        (events.string-field (&mut out) "package" name)
        (events.cache-path-field (&mut out) "manifest_path" manifest-path)
        (events.string-field (&mut out) "target" target)
        (events.string-field (&mut out) "profile" profile)
        (events.int-field (&mut out) "exit_code" status)
        (events.finish-record! out))))
  status)

(cfg
  (any compiler-surface-producer compiler-build-identity embedded-stdlib-tlci)
  (define (build-package-run-inline-preflight
    [request : (& BuildPackageEmitRequest)]
    [lint-handoff : (&mut BuildPackageLintHandoff)]
    [inline-sources : cli_svec.Vec])
    (:cold) : i64
    (when (<= (cli_svec.len (& inline-sources)) 0) (return 0))
    (unless
      lint-handoff.ready
      (set! lint-handoff.collector (build-package-lint-collector request))
      (set! lint-handoff.ready true))
    (lint_driver_core.selfhost-lint-collector-begin-test-phase!
      (&mut lint-handoff.collector))
    (let
      [test-facts : arena.Arena (arena.make)]
      [test-observers : test_cli_core.TlTestInlineObserve
        (check_cli_core.selfhost-check-test-phase-observers
          (& request.lint)
          (& lint-handoff.collector)
          (& inline-sources)
          (arena.raw-handle test-facts))]
      [status : i64
        (test_cli_core.tltest-inline-typecheck-package-sources-forced-with-cfg
          inline-sources
          (cli_svec.clone-vec (& request.resolved.stdlib-bindings))
          (string.copy (& request.manifest-dir))
          (string.copy (& request.manifest.name))
          (load.clone-compiler-pkg-deps (& request.validation-deps))
          (cfg_core.compiler-cfg-snapshot-to-env (& request.compile-cfgs))
          (cfg_core.compiler-cfg-snapshot-to-env (& request.graph-cfgs))
          (& request.graph-roots)
          "typecheck-prefix-inline-build-package"
          test-observers
          true
          (& (cli_svec.new)))]
      (arena.destroy-safe! test-facts)
      (build-package-lint-take-test-findings! lint-handoff)
      (when (not (= status 0)) (return status))
      (compiler_driver_core.compiler-driver-reset-file-state!)
      (ci.intern-persistent-arena-reset!)
      0)))

(cfg
  (any compiler-surface-producer compiler-build-identity embedded-stdlib-tlci)
  (define (build-package-emit-one-with-surface
    [handoff : (&mut BuildPackageRunHandoff)]
    [selections : (&mut pa.Selections)]
    [request : (& BuildPackageEmitRequest)])
    (:cold) : i64
    (let
      [empty-preflighted : cli_svec.Vec (cli_svec.new)]
      [lint-handoff : BuildPackageLintHandoff
        (build-package-lint-handoff-empty (& request.entry-path))]
      (match (build-package-emit-attempt-with-handoff
        handoff
        (&mut lint-handoff)
        selections
        request
        request.validate-tests
        request.validate-tests
        (& empty-preflighted)
        true)
        [(Finished status) status]
        [(StaticPreflight inline-sources doctests)
          (let
            [preflighted : cli_svec.Vec (cli_svec.clone-vec (& inline-sources))]
            [inline-status : i64
              (build-package-run-inline-preflight
                request
                (&mut lint-handoff)
                inline-sources)]
            (when (not (= inline-status 0)) (return inline-status))
            (when
              doctests
              (let
                [status : i64
                  (build-package-run-doctest-worker
                    (& request.resolved)
                    (string.copy (& request.manifest-path))
                    ;; The worker receives the exact validation view.
                    (&
                      (build-package-manifest-with-deps
                        (load.clone-compiler-pkg-manifest (& request.manifest))
                        (load.clone-compiler-pkg-deps
                          (& request.validation-deps))))
                    (& request.graph-cfgs)
                    (& request.graph-roots)
                    (& request.invocation))]
                (when (not (= status 0)) (return status))
                (compiler_driver_core.compiler-driver-reset-file-state!)
                (ci.intern-persistent-arena-reset!)))
            (match (build-package-emit-attempt-with-handoff
              handoff
              (&mut lint-handoff)
              selections
              request
              false
              true
              (& preflighted)
              false)
              [(Finished status) status]
              [(ExpandedPreflight expanded-sources)
                (let
                  [expanded-status : i64
                    (build-package-run-inline-preflight
                      request
                      (&mut lint-handoff)
                      expanded-sources)]
                  (when (not (= expanded-status 0)) (return expanded-status))
                  (match (build-package-emit-attempt-with-handoff
                    handoff
                    (&mut lint-handoff)
                    selections
                    request
                    false
                    false
                    (& empty-preflighted)
                    false)
                    [(Finished status) status]
                    [(or (StaticPreflight _ _) (ExpandedPreflight _) (Rescan))
                      (events.report-error
                        "build: package preflight did not complete")
                      1]))]
              [(or (StaticPreflight _ _) (Rescan))
                (events.report-error
                  "build: package preflight did not complete")
                1]))]
        [(ExpandedPreflight expanded-sources)
          (let
            [expanded-status : i64
              (build-package-run-inline-preflight
                request
                (&mut lint-handoff)
                expanded-sources)]
            (when (not (= expanded-status 0)) (return expanded-status))
            (match (build-package-emit-attempt-with-handoff
              handoff
              (&mut lint-handoff)
              selections
              request
              false
              false
              (& empty-preflighted)
              false)
              [(Finished status) status]
              [(or (StaticPreflight _ _) (ExpandedPreflight _) (Rescan))
                (events.report-error
                  "build: package preflight did not complete")
                1]))]
        [(Rescan)
          (events.report-error "build: package lint rescan did not complete")
          1]))))

(cfg
  (any compiler-surface-producer compiler-build-identity embedded-stdlib-tlci)
  ;; One artifact's observed production check: the observer installed on
  ;; its typecheck job and lint's collector.
  (defstruct BuildPackageLintSession
    (state compiler_check_core.CompilerCheckObserverState)
    (collector lint_driver_core.SelfhostLintMustUseCollector)
    (test-findings (__tl_dyn-array lint_core.LintFindings))
    ;; The published findings as the lint stamp stores them, once the gate
    ;; passed.
    (rendered String)
    ;; Whether a configured lint skipped its scan for an archive predicted
    ;; fresh.
    (pending bool)
    (prior pg.Library)))

(cfg
  (any compiler-surface-producer compiler-build-identity embedded-stdlib-tlci)
  ;: Abandon the artifact's observed check without publishing findings.
  (define (build-package-lint-abandon!
    [session : (&mut BuildPackageLintSession)])
    (:cold) : unit
    (compiler_check_core.compiler-check-observer-abandon!
      (replace!
        session.state
        compiler_check_core.CompilerCheckObserverState.Idle))
    (lint_driver_core.selfhost-lint-collector-finish-unsafe!
      (&mut session.collector)
      false)))

(cfg
  (any compiler-surface-producer compiler-build-identity embedded-stdlib-tlci)
  ;: End the artifact's check and publish its configured lint result:
  ;: warnings are printed, and true means the policy denies it, so the
  ;: caller commits nothing.
  (define (build-package-lint-gate!
    [session : (&mut BuildPackageLintSession)]
    [lint : (& check_cli_core.SelfhostCheckLint)]
    [path : (& str)])
    (:cold) : bool
    (compiler_check_core.compiler-check-observer-finish!
      (replace!
        session.state
        compiler_check_core.CompilerCheckObserverState.Idle))
    (lint_driver_core.selfhost-lint-collector-finish-unsafe!
      (&mut session.collector)
      true)
    (build-lint-merge-test-findings!
      (&mut session.collector)
      (&mut session.test-findings))
    (let
      [report : check_cli_core.SelfhostCheckLintReport
        (check_cli_core.selfhost-check-package-lint-report
          lint
          (replace!
            session.collector
            (lint_driver_core.selfhost-lint-must-use-collector path)))]
      (check_cli_core.selfhost-check-print-lint
        (string.copy (& report.rendered)))
      (set! session.rendered (build-package-lint-stamp-findings (& report)))
      report.denied)))

(cfg
  (any compiler-surface-producer compiler-build-identity embedded-stdlib-tlci)
  (define (build-package-emit-one-in-runtime-scope
    [handoff : (&mut BuildPackageRunHandoff)]
    [lint-handoff : (&mut BuildPackageLintHandoff)]
    [selections : (&mut pa.Selections)]
    [scope : compiler_driver_core.CompilerDriverPackageRuntimeScope]
    [request : (& BuildPackageEmitRequest)]
    [check-static : bool]
    [check-expanded : bool]
    [preflighted-sources : (& cli_svec.Vec)]
    [predict : bool])
    (:cold) : ResultBuildPackageEmit
    (let
      ;; As `check` lints its package: a configured lint collects every
      ;; package source the one check reaches. When the library archive
      ;; already answers the build, its scan is skipped; a load that proves
      ;; it stale after all asks for a rescan.
      [prior
        (if (string.eq (& request.lib-coordinate) "")
          (pg.empty-library)
          (pg.open-library (& request.artifact-path) (& request.lib-coordinate)))]
      [pending : bool
        (or
          request.admission
          (and
            predict
            (check_cli_core.selfhost-check-lint-configured? (& request.lint))
            (not (string.eq (& prior.request) ""))
            (string.eq (& prior.request) (& request.lib-input-transcript))
            (match (build-package-lint-stamp
              (& prior.lint)
              (& request.lint-stamp))
              [(Unreplayable) false]
              [_ true])))]
      [collector : lint_driver_core.SelfhostLintMustUseCollector
        (if pending
          (lint_driver_core.selfhost-lint-must-use-collector
            (& request.entry-path))
          (if lint-handoff.ready
            (begin
              (set! lint-handoff.ready false)
              (replace!
                lint-handoff.collector
                (lint_driver_core.selfhost-lint-must-use-collector
                  (& request.entry-path))))
            (build-package-lint-collector request)))]
      [test-findings : (__tl_dyn-array lint_core.LintFindings)
        (if pending
          (__tl_make-array lint_core.LintFindings 0)
          (replace!
            lint-handoff.test-findings
            (__tl_make-array lint_core.LintFindings 0)))]
      [_track : unit
        (lint_driver_core.selfhost-lint-collector-track-unsafe!
          (&mut collector)
          (tc_core.tc-job-state-unused-unsafe scope.state.typecheck-state))]
      [facts-arena : arena.Arena (arena.make)]
      [state : compiler_check_core.CompilerCheckObserverState
        (compiler_check_core.compiler-check-observer-begin!
          scope.state.typecheck-state
          (if pending
            compiler_check_core.CompilerCheckObserver.Unobserved
            (check_cli_core.selfhost-check-must-use-observer
              (& request.lint)
              (& collector)
              (arena.raw-handle facts-arena))))]
      [session : BuildPackageLintSession
        (BuildPackageLintSession state collector test-findings "" pending prior)]
      [released : i64
        (unsafe
          (cast (ptr->int (__tl_array-data scope.released)) : i64))]
      [outcome : BuildPackageObservedEmit
        (build-package-emit-one-observed
          handoff
          scope
          request
          check-static
          check-expanded
          preflighted-sources
          (&mut session))]
      ;; A check that ended before the gate delivers nothing. A failure path
      ;; that released the runtime scope released its job with it; the flag
      ;; outlives the scope, as the release below reads it.
      (unless
        (unsafe
          (ptr-read (int->ptr (cast released : u64) : (Ptr bool))))
        (begin
          (compiler_check_core.compiler-check-observer-abandon! session.state)
          (lint_driver_core.selfhost-lint-collector-finish-unsafe!
            (&mut session.collector)
            false)))
      (when
        (and
          (not session.pending)
          (match (& outcome)
            [(or (ObservedReleased (StaticPreflight _ _))
                 (ObservedLive (StaticPreflight _ _) _)
                 (ObservedReleased (ExpandedPreflight _))
                 (ObservedLive (ExpandedPreflight _) _))
              true]
            [_ false]))
        (set!
          lint-handoff.collector
          (replace!
            session.collector
            (lint_driver_core.selfhost-lint-must-use-collector
              (& request.entry-path))))
        (set! lint-handoff.ready true)
        (set!
          lint-handoff.test-findings
          (replace!
            session.test-findings
            (__tl_make-array lint_core.LintFindings 0))))
      (arena.destroy-safe! facts-arena)
      (let
        [admitted-ok : bool
          (if (match (& outcome)
            [(or (ObservedReleased (Finished status))
                 (ObservedLive (Finished status) _))
              (= status 0)]
            [_ false])
            (if (pg.has-runtime? (& session.prior))
              (let
                [candidate
                  (pg.selected-archive
                    (& request.artifact-path)
                    (&
                      (load.compiler-load-canonical-path
                        (& request.manifest-dir)))
                    (& session.prior))]
                (if (and
                  request.admission
                  (not (pg.verify-selected-archive? (& candidate))))
                  false
                  (begin
                    (pa.add! selections candidate)
                    (string.eq (& selections.conflict) ""))))
              (if request.admission
                (pg.record-matches-head?
                  (& request.artifact-path)
                  (& session.prior.head))
                true))
            true)]
        (match outcome
          [(ObservedReleased result)
            (if admitted-ok
              result
              (Finished 1))]
          [(ObservedLive result live-scope)
            (unsafe
              ;; unsafe: restores the enclosing load session before the scratch arena ends
              (match (& result)
                [(or (StaticPreflight _ _) (ExpandedPreflight _))
                  (compiler_driver_core.compiler-driver-package-runtime-scope-release!
                    (&mut live-scope))]
                [_ (build-package-runtime-scope-release! live-scope)]))
            (if admitted-ok
              result
              (Finished 1))])))))

(cfg
  (any compiler-surface-producer compiler-build-identity embedded-stdlib-tlci)
  ;: The artifact's lint collector, as `check` collects its package's.
  (define (build-package-lint-collector [request : (& BuildPackageEmitRequest)])
    (:cold) : lint_driver_core.SelfhostLintMustUseCollector
    (check_cli_core.selfhost-check-package-lint-collector
      (& request.lint)
      (& request.entry-path)
      (& request.manifest-path)
      (& request.manifest-dir)
      (& request.manifest)
      (& request.resolved.values)
      (&
        (lint_driver_core.selfhost-lint-package-import-roots
          (& request.entry-path)
          (& request.manifest-dir)
          (& request.resolved.stdlib-bindings)))
      (cfg_core.compiler-cfg-snapshot-to-env (& request.compile-cfgs)))))

(cfg
  (any compiler-surface-producer compiler-build-identity embedded-stdlib-tlci)
  (define (build-package-emit-one-observed
    [handoff : (&mut BuildPackageRunHandoff)]
    [scope : compiler_driver_core.CompilerDriverPackageRuntimeScope]
    [request : (& BuildPackageEmitRequest)]
    [check-static : bool]
    [check-expanded : bool]
    [preflighted-sources : (& cli_svec.Vec)]
    [session : (&mut BuildPackageLintSession)])
    (:cold) : BuildPackageObservedEmit
    (let
      [cfgs : sym_i64_env.SymI64Env
        (cfg_core.compiler-cfg-snapshot-to-env (& request.compile-cfgs))]
      [stdlib-cfgs : sym_i64_env.SymI64Env
        (if request.root-debug
          (cfg_core.compiler-cfg-enable cfgs "compiler-backtrace")
          (cfg_core.compiler-cfg-remove-id
            cfgs
            (ci.intern "compiler-backtrace")))]
      [is-lib : bool
        (build-package-kind-lib?
          (load.clone-compiler-pkg-kind (& request.kind)))]
      [req-target : be_state.CompilerBackendTarget
        (be_state.clone-compiler-backend-target (& request.target))]
      (match (compiler_driver_core.compiler-driver-package-runtime-open-tli!
        (& scope)
        (& request.entry-path)
        (& request.manifest-dir)
        (& request.manifest.deps)
        req-target
        (& request.resolved.stdlib-bindings)
        stdlib-cfgs
        cfgs
        (cfg_core.compiler-cfg-snapshot-to-env (& request.graph-cfgs))
        (& request.graph-roots)
        request.resolved.values.opt-level
        (not is-lib))
        [(Err diag)
          (build_run_core.source-tool-report-package-diagnostic (deref diag))
          (return (ObservedLive (Finished 1) scope))]
        [(Ok) unit])
      (let
        [capture-inputs : bool is-lib]
        [_install : unit
          (when
            capture-inputs
            (load.compiler-load-session-state-source-provider-install!
              (&mut scope.state.load-session)
              (source_overlay.compiler-source-overlay-empty
                (string.copy (& request.invocation.cwd)))))]
        [load-cfgs : sym_i64_env.SymI64Env
          (compiler_check_core.compiler-check-observer-cfgs
            (& session.state)
            cfgs)]
        [loaded : load.ResultCompilerLoadWithPaths
          (compiler_driver_core.compiler-driver-package-runtime-load-entry
            (&mut scope)
            (& request.entry-path)
            load.CompilerLoadMaybeString.CompilerLoadNoString
            (& request.resolved.stdlib-bindings)
            (& request.manifest-dir)
            (& request.manifest.deps)
            request.emit-entry
            load-cfgs
            ;; Its stdlib providers read the graph root's debug (#11970).
            (compiler_check_core.compiler-check-observer-cfgs
              (& session.state)
              stdlib-cfgs))]
        [stdlib-ids : cli_svec.Vec (cli_svec.new)]
        [input-transcript : String
          (if capture-inputs
            (let
              [ledger : source_overlay.CompilerSourceLedger
                (load.compiler-load-session-state-source-provider-finish!
                  (&mut scope.state.load-session))]
              (build-package-lib-source-transcript
                (&
                  (build-package-stdlib-transcript (& scope.state.load-session)))
                (& ledger)
                (& scope.state.load-session)
                (& request.invocation.cwd)
                (& request.resolved.stdlib-bindings)
                (&mut stdlib-ids)))
            "")]
        [verify-lib-deps? : bool
          (cfg
            dependency-tlci-verification
            (and
              (>
                (load.compiler-pkg-dep-list-count
                  (& request.manifest.deps.ordered))
                0)
              request.invocation.verify-dependency-tlci)
            false)]
        (match loaded
          [(Err diag)
            (events.report-error
              (compiler_driver_core.compiler-driver-emit-or-render-source-diagnostic
                (deref diag)))
            (ObservedLive (Finished 1) scope)]
          [(Ok decls paths _ seen)
            (events.compiler-cache-lookup!
              "prebuilt-stdlib"
              (& request.entry-path)
              (load.compiler-load-session-state-tli-stdlib-hydrated?
                (& scope.state.load-session)))
            (when
              is-lib
              (when
                (string.eq (& input-transcript) "")
                (events.report-error
                  "build: failed to capture resolved library inputs")
                (return (ObservedLive (Finished 1) scope)))
              (let
                [same
                  (build-package-selected?
                    (& session.prior)
                    (& request.lib-input-transcript)
                    (& input-transcript)
                    request.resolved.values.opt-level
                    request.resolved.values.debug
                    request.interface-only
                    (& request.lint-stamp))]
                (when
                  request.admission
                  (return
                    (ObservedLive
                      (Finished
                        (if same
                          0
                          1))
                      scope)))
                (let
                  [fresh
                    (and
                      same
                      (not verify-lib-deps?)
                      (match (build-package-lint-stamp
                        (& session.prior.lint)
                        (& request.lint-stamp))
                        [(Unreplayable) false]
                        [(Clean) true]
                        [(Warnings rendered)
                          (check_cli_core.selfhost-check-print-lint rendered)
                          true]))]
                  (events.compiler-cache-lookup!
                    "package-library"
                    (& request.artifact-path)
                    fresh)
                  (when
                    fresh
                    (build-package-library-artifacts!
                      request
                      (& (pg.archive-digest (& session.prior)))
                      (& session.prior.members)
                      false
                      false
                      false
                      (pg.has-host? (& session.prior))
                      false
                      (pg.has-c-abi? (& session.prior)))
                    (return
                      (ObservedLive
                        (Finished
                          (if request.interface-only
                            0
                            (build-package-announce-freshness
                              (string.copy (& request.artifact-path))
                              (if (pg.has-host? (& session.prior))
                                (string.copy (& request.tlci-path))
                                "")
                              false
                              false
                              request.announce)))
                        scope))))))
            (let
              [files : cli_svec.Vec
                (if (or check-static check-expanded)
                  (package_source_core.package-source-reachable-owned-files
                    (&
                      (load.compiler-load-package-reachable-paths
                        (& request.entry-path)
                        (& paths)
                        seen))
                    (& request.manifest-dir)
                    (& request.resolved.stdlib-bindings)
                    (& request.invocation))
                  (cli_svec.new))]
              (when
                check-static
                (let
                  [inline-sources : cli_svec.Vec (cli_svec.new)]
                  [doctests : bool false]
                  (for [index (iterator.range 0 (cli_svec.len (& files)))]
                    (let
                      [path : String (cli_svec.get (& files) index "")]
                      (match (test_cli_core.tltest-discover-inline-tests
                        (& path))
                        [(Readable found)
                          (when
                            found
                            (cli_svec.push-ref!
                              (&mut inline-sources)
                              (string.copy (& path))))]
                        [(Unreadable)
                          (events.report-error
                            (compiler_driver_core.compiler-driver-emit-or-render-source-diagnostic
                              (deref
                                (load.compiler-load-source-read-diagnostic
                                  (& path)))))
                          (return (ObservedLive (Finished 1) scope))])
                      (unless
                        doctests
                        (match (doc_test.doc-test-discover-package-file
                          (& path))
                          [(Readable has-examples) (set! doctests has-examples)]
                          [(Unreadable)
                            (events.report-error
                              (compiler_driver_core.compiler-driver-emit-or-render-source-diagnostic
                                (deref
                                  (load.compiler-load-source-read-diagnostic
                                    (& path)))))
                            (return (ObservedLive (Finished 1) scope))]))))
                  (when
                    (or doctests (> (cli_svec.len (& inline-sources)) 0))
                    (return
                      (ObservedLive
                        (StaticPreflight inline-sources doctests)
                        scope)))))
              (when session.pending (return (ObservedLive (Rescan) scope)))
              (let
                [owned-paths : ast.AstDeclPathList
                  (load.compiler-load-package-owned-paths-for-decls
                    (& request.manifest.name)
                    (& request.manifest-dir)
                    (& request.resolved.stdlib-bindings)
                    (& request.entry-path)
                    request.emit-entry
                    (& decls)
                    (& paths))]
                [expanded-preflight : cli_svec.Vec (cli_svec.new)]
                [status : i64
                  (if is-lib
                    (build-package-emit-lib-tli!
                      scope
                      request
                      session
                      input-transcript
                      stdlib-ids
                      decls
                      paths
                      owned-paths
                      cfgs
                      check-expanded
                      (& files)
                      preflighted-sources
                      (&mut expanded-preflight))
                    (build-package-finish-bin-artifacts
                      handoff
                      request.resolved.values.debug
                      (& request.invocation)
                      (& request.tools)
                      scope
                      (& request.manifest-path)
                      (& request.manifest-dir)
                      (& request.manifest)
                      (string.copy (& request.manifest.name))
                      (load.clone-compiler-pkg-kind (& request.kind))
                      (be_state.clone-compiler-backend-target
                        (& request.target))
                      request.resolved.values.opt-level
                      (pkg_profile.clone-package-profile
                        (& request.resolved.values.profile))
                      (be_state.clone-compiler-backend-mode (& request.mode))
                      (string.copy (& request.producer-identity))
                      (string.copy (& request.entry-path))
                      request.emit-entry
                      decls
                      owned-paths
                      (build-package-output-dir-profile
                        (string.copy (& request.manifest-dir))
                        (string.copy (& request.manifest.name))
                        (pkg_profile.clone-package-profile
                          (& request.resolved.values.profile)))
                      (string.copy (& request.asm-path))
                      (string.copy (& request.obj-path))
                      (string.copy (& request.artifact-path))
                      (& request.manifest-link-inputs)
                      (& request.dep-link-inputs)
                      request.announce
                      cfgs
                      (& request.resolved.stdlib-bindings)
                      (& request.resolved.values.stdlib-roots)
                      session
                      (& request.lint)
                      check-expanded
                      (& files)
                      preflighted-sources
                      (&mut expanded-preflight)))]
                (if (and
                  (= status 0)
                  (> (cli_svec.len (& expanded-preflight)) 0))
                  (ObservedReleased (ExpandedPreflight expanded-preflight))
                  (ObservedReleased (Finished status)))))])))))

(cfg
  (any compiler-surface-producer compiler-build-identity embedded-stdlib-tlci)
  (define (build-package-emit-one-mode-with-handoff
    [handoff : (&mut BuildPackageRunHandoff)]
    [selections : (&mut pa.Selections)]
    [tools : (& native_tools.SourceToolBindings)]
    [manifest-path : String]
    [manifest : load.CompilerPkgManifest]
    [node : BuildPackageNodeConfig]
    [graph-options : (& cli_option.CliCompileOptions)]
    [dep-link-inputs : build_run_core.SourceToolNativeLink]
    [catalog-deps : load.CompilerPkgDepList]
    [producer-identity : String]
    [announce : bool]
    [interface-only : bool]
    [validation : BuildPackageValidation])
    (:cold) : i64
    (if (events.enabled?)
      (let
        [name : String (string.copy (& manifest.name))]
        [path : String (string.copy (& manifest-path))]
        [compiler (build-package-node-compiler (& node))]
        [target : String
          (build_run_core.source-tool-target-name
            (build_run_core.source-tool-backend-target
              (target_cfg.clone-compiler-target-cfg (& compiler.values.target))))]
        [profile : String
          (pkg_profile.package-profile-name
            (pkg_profile.clone-package-profile (& compiler.values.profile)))]
        [status : i64
          (build-package-emit-one-job-with-handoff
            handoff
            selections
            tools
            manifest-path
            manifest
            node
            graph-options
            dep-link-inputs
            catalog-deps
            producer-identity
            announce
            interface-only
            validation)]
        (build-package-finish-job!
          (& name)
          (& path)
          (& target)
          (& profile)
          status))
      (build-package-emit-one-job-with-handoff
        handoff
        selections
        tools
        manifest-path
        manifest
        node
        graph-options
        dep-link-inputs
        catalog-deps
        producer-identity
        announce
        interface-only
        validation))))

(cfg
  (any compiler-surface-producer compiler-build-identity embedded-stdlib-tlci)
  (define (build-package-emit-one-mode
    [selections : (&mut pa.Selections)]
    [tools : (& native_tools.SourceToolBindings)]
    [manifest-path : String]
    [manifest : load.CompilerPkgManifest]
    [node : BuildPackageNodeConfig]
    [graph-options : (& cli_option.CliCompileOptions)]
    [dep-link-inputs : build_run_core.SourceToolNativeLink]
    [catalog-deps : load.CompilerPkgDepList]
    [producer-identity : String]
    [announce : bool]
    [interface-only : bool]
    [validation : BuildPackageValidation])
    (:cold) : i64
    (with
      ([handoff
          (build-package-run-handoff-new false)
          drop-build-package-run-handoff])
      (build-package-emit-one-mode-with-handoff
        (&mut handoff)
        selections
        tools
        manifest-path
        manifest
        node
        graph-options
        dep-link-inputs
        catalog-deps
        producer-identity
        announce
        interface-only
        validation))))

(cfg
  (any compiler-surface-producer compiler-build-identity embedded-stdlib-tlci)
  (define (build-package-emit-one-job-with-handoff
    [handoff : (&mut BuildPackageRunHandoff)]
    [selections : (&mut pa.Selections)]
    [tools : (& native_tools.SourceToolBindings)]
    [manifest-path : String]
    [manifest : load.CompilerPkgManifest]
    [node : BuildPackageNodeConfig]
    [graph-options : (& cli_option.CliCompileOptions)]
    [dep-link-inputs : build_run_core.SourceToolNativeLink]
    [catalog-deps : load.CompilerPkgDepList]
    [producer-identity : String]
    [announce : bool]
    [interface-only : bool]
    [validation : BuildPackageValidation])
    (:cold) : i64
    (let
      [lint-storage (__tl_make-array lint_baseline.Run 1)]
      [run : i64
        (match (& node)
          [(Unlinted _) 0]
          [(Linted config)
            (match (check_cli_core.selfhost-check-start-lint
              config
              (& graph-options.paths.cwd)
              (& (load.compiler-load-dirname (& manifest-path)))
              (&mut lint-storage))
              [(Ready value) value]
              [(Failed status) (return status)])])]
      (match (build-package-prepare-request
        selections
        tools
        manifest-path
        manifest
        node
        graph-options
        dep-link-inputs
        catalog-deps
        producer-identity
        announce
        interface-only
        validation
        run
        false)
        [(Err status) status]
        [(Ok request)
          (build-package-emit-one-with-surface handoff selections (& request))]))))

(cfg
  (any compiler-surface-producer compiler-build-identity embedded-stdlib-tlci)
  (define (build-package-emit-one-job
    [selections : (&mut pa.Selections)]
    [tools : (& native_tools.SourceToolBindings)]
    [manifest-path : String]
    [manifest : load.CompilerPkgManifest]
    [node : BuildPackageNodeConfig]
    [graph-options : (& cli_option.CliCompileOptions)]
    [dep-link-inputs : build_run_core.SourceToolNativeLink]
    [catalog-deps : load.CompilerPkgDepList]
    [producer-identity : String]
    [announce : bool]
    [interface-only : bool]
    [validation : BuildPackageValidation])
    (:cold) : i64
    (with
      ([handoff
          (build-package-run-handoff-new false)
          drop-build-package-run-handoff])
      (build-package-emit-one-job-with-handoff
        (&mut handoff)
        selections
        tools
        manifest-path
        manifest
        node
        graph-options
        dep-link-inputs
        catalog-deps
        producer-identity
        announce
        interface-only
        validation))))

(cfg
  (any compiler-surface-producer compiler-build-identity embedded-stdlib-tlci)
  (defenum ResultBuildPackageRequest
    (:must-use)
    (Ok BuildPackageEmitRequest)
    (Err i64)))

(cfg
  (any compiler-surface-producer compiler-build-identity embedded-stdlib-tlci)
  (define (build-package-prepare-request
    [selections : (& pa.Selections)]
    [tools : (& native_tools.SourceToolBindings)]
    [manifest-path : String]
    [manifest : load.CompilerPkgManifest]
    [node : BuildPackageNodeConfig]
    [graph-options : (& cli_option.CliCompileOptions)]
    [dep-link-inputs : build_run_core.SourceToolNativeLink]
    [catalog-deps : load.CompilerPkgDepList]
    [producer-identity : String]
    [announce : bool]
    [interface-only : bool]
    [validation : BuildPackageValidation]
    [run : i64]
    [admission : bool])
    (:cold) : ResultBuildPackageRequest
    (let
      [lint-identity : String (build-package-lint-identity (& node))]
      [parts : BuildPackageNodeParts (build-package-node-parts node run)]
      [resolved : load.ResolvedCompilerConfig parts.resolved]
      [check-lint : check_cli_core.SelfhostCheckLint parts.lint]
      [production-deps : load.CompilerPkgDeps
        (build_run_core.source-tool-package-deps-view
          (& manifest.deps)
          (package_dep_core.PackageDepContext.NormalContext)
          (target_cfg.clone-compiler-target-cfg (& resolved.values.target)))]
      [validate-tests : bool
        (match (& validation)
          [(ValidateRoot _) true]
          [(ValidateAcquired)
            (not (build-package-declares-test-only? (& manifest.deps)))])]
      ;; A library built as the command root is the final artifact: no bin
      ;; re-links its source stdlib providers, so its archive carries them
      ;; (#12395).
      [embed-providers : bool
        (and
          (build-package-kind-lib? manifest.kind)
          (match (& validation)
            [(ValidateRoot _) true]
            [(ValidateAcquired) false]))]
      [validation-deps : load.CompilerPkgDeps
        (match validation
          [(ValidateRoot deps) deps]
          [(ValidateAcquired)
            (load.clone-compiler-pkg-deps (& production-deps))])]
      [catalog-deps : load.CompilerPkgDepList
        (load.compiler-pkg-deps-list
          (build_run_core.source-tool-package-deps-view
            (& (load.compiler-pkg-deps-from-list catalog-deps))
            (package_dep_core.PackageDepContext.NormalContext)
            (target_cfg.clone-compiler-target-cfg (& resolved.values.target))))]
      ;; Emission, archives, public TLCI, link inputs, and freshness see only
      ;; the production view.
      [manifest : load.CompilerPkgManifest
        (build-package-manifest-with-deps manifest production-deps)]
      [target : be_state.CompilerBackendTarget
        (build_run_core.source-tool-backend-target
          (target_cfg.clone-compiler-target-cfg (& resolved.values.target)))]
      [mode : be_state.CompilerBackendMode
        (build_run_core.source-tool-backend-mode
          (cli_option.clone-cli-backend-mode (& resolved.values.backend-mode)))]
      [opt-level : i64 resolved.values.opt-level]
      [profile : pkg_profile.PackageProfile
        (pkg_profile.clone-package-profile (& resolved.values.profile))]
      ;; Windows package DAG nodes are serial same-process compiles; keep only
      ;; persistent cache floors between dependency and root emits.
      [_ : unit
        (cfg
          windows
          (compiler_driver_core.compiler-driver-reset-file-state!)
          unit)]
      [manifest-dir : String (load.compiler-load-dirname manifest-path)]
      [compile-context : BuildPackageCompileContext
        (if admission
          (BuildPackageCompileContext
            (build-package-root-compiler? (& manifest-dir) manifest)
            "")
          (build-package-compile-context (& manifest-dir) manifest))]
      [entry-path : String
        (load.compiler-load-join-root-path
          (& manifest-dir)
          (string.copy (& manifest.entry)))]
      [name : String (string.copy (& manifest.name))]
      [kind : load.CompilerPkgKind manifest.kind]
      [dependency? : bool
        (and (build-package-kind-lib? kind) (not embed-providers))]
      [asm-path : String
        (build-package-asm-path-profile (& manifest-dir) (& name) profile)]
      [obj-path : String
        (build-package-obj-path-profile
          (& manifest-dir)
          (& name)
          profile
          target)]
      [artifact-paths : BuildPackageArtifactPaths
        (build-package-artifact-paths
          (& manifest-dir)
          (& name)
          kind
          profile
          target)]
      [artifact-path : String
        (build-package-runtime-artifact-path (& artifact-paths))]
      [_ : unit
        (when
          dependency?
          (set! asm-path (tli_cli.tli-package-dependency-path (& asm-path)))
          (set!
            artifact-path
            (tli_cli.tli-package-dependency-path (& artifact-path))))]
      [tli-path : String (string.copy (& artifact-paths.tli))]
      [tlci-path : String
        (build-package-host-tlci-artifact-path artifact-paths)]
      [c-header-path : String
        (if (build-package-kind-lib? kind)
          (let
            [base
              (build-package-c-header-path-profile
                (& manifest-dir)
                (& name)
                profile)]
            (if dependency?
              (tli_cli.tli-package-dependency-path (& base))
              base))
          "")]
      [c-manifest-path : String
        (if (build-package-kind-lib? kind)
          (let
            [base
              (build-package-c-manifest-path-profile
                (& manifest-dir)
                (& name)
                profile)]
            (if dependency?
              (tli_cli.tli-package-dependency-path (& base))
              base))
          "")]
      [_reset-file-state : unit
        (compiler_driver_core.compiler-driver-reset-file-state!)]
      [_package-artifact-profile : unit
        (load.compiler-load-session-set-package-profile!
          (load.compiler-load-serial-test-session-state)
          profile)]
      [_dependency-catalogs : unit
        (compiler_dependency_tlci.compiler-dependency-tlci-prepare-deps!
          (&mut (load.compiler-load-serial-test-session-state))
          (string.copy (& manifest-dir))
          (load.compiler-pkg-deps-from-list catalog-deps))]
      (if (or
        (> (string.string-length compile-context.error) 0)
        (not
          (or
            admission
            (build-mkdir-ok?
              (&
                (load.compiler-load-join-root-path
                  (string.copy (& manifest-dir))
                  "target"))))))
        (let
          [message : String
            (if (> (string.string-length compile-context.error) 0)
              compile-context.error
              (str_cat.str-cat
                "build: failed to create package output directory "
                (build-package-output-dir-profile manifest-dir name profile)))]
          (events.report-error message)
          (Err 1))
        (let
          [compile-cfgs : sym_i64_env.SymI64Env
            (build-package-compile-cfgs
              target
              compile-context.root-compiler
              (& resolved.values.cfgs)
              resolved.values.debug)]
          [lib-sources : cli_svec.Vec
            (if (build-package-kind-lib? kind)
              (match (package_source_core.package-source-scan-manifest-for
                "build"
                (& manifest-path)
                (& manifest-dir)
                (& manifest.entry))
                [(Err message)
                  (events.report-error message)
                  (return (Err 1))]
                [(Ok sources) sources])
              (cli_svec.new))]
          [lib-coordinate
            (if (build-package-kind-lib? kind)
              (pg.coordinate
                (& name)
                (& manifest.version)
                (pkg_profile.package-profile-name profile)
                (tli_cli.tli-sysroot-target-triple
                  (build_run_core.source-tool-backend-target-cfg target))
                dependency?
                (& producer-identity))
              "")]
          [lib-input-transcript : String
            (if (build-package-kind-lib? kind)
              (match (build-package-v5-extra-inputs
                (& graph-options.paths)
                (& manifest-dir)
                (& manifest)
                profile
                target
                selections
                (str_cat.str-cat
                  (build-package-runtime-cfg-digest compile-cfgs)
                  (if graph-options.debug
                    " root-debug"
                    ""))
                (& resolved.values.stdlib-roots)
                (& lib-sources))
                [(Err message)
                  (events.report-error message)
                  (return (Err 1))]
                [(Ok extra-v5)
                  (str_cat.str-cat
                    (string.copy (& lib-coordinate))
                    (pg.field
                      "mode"
                      (if interface-only
                        "interface"
                        "archive"))
                    (pg.field
                      "settings"
                      (build-package-runtime-compilation-transcript
                        kind
                        target
                        profile
                        mode
                        opt-level
                        resolved.values.debug
                        (string.copy (& producer-identity))
                        extra-v5)))])
              "")]
          (let
            [manifest-link-inputs : build_run_core.SourceToolNativeLink
              (build_run_core.build-package-manifest-link-inputs
                (& manifest.link)
                (& manifest-dir)
                (& manifest.name)
                (& manifest-path)
                target)]
            [emit-entry : bool (build-package-kind-entry? kind)]
            [invocation : cli_option.CompilerInvocationPaths
              (cli_option.compiler-invocation-paths-with-debug
                (& graph-options.paths)
                resolved.values.debug)]
            (Ok
              (BuildPackageEmitRequest
                (native_tools.clone-source-tool-bindings tools)
                manifest-path
                manifest
                resolved
                target
                mode
                producer-identity
                entry-path
                manifest-dir
                kind
                asm-path
                obj-path
                artifact-path
                tli-path
                tlci-path
                c-header-path
                c-manifest-path
                admission
                lib-coordinate
                lib-input-transcript
                lib-sources
                manifest-link-inputs
                dep-link-inputs
                emit-entry
                (cfg_core.compiler-cfg-snapshot-from-env compile-cfgs)
                announce
                (cfg_core.compiler-cfg-snapshot-from-env
                  (load.compiler-pkg-graph-cfgs
                    (build_run_core.source-tool-backend-target-cfg target)
                    (& graph-options.cfgs)
                    (and graph-options.has-debug graph-options.debug)))
                (cli_svec.clone-vec (& graph-options.stdlib-roots))
                graph-options.debug
                embed-providers
                invocation
                interface-only
                validation-deps
                validate-tests
                check-lint
                (if (string.eq (& lint-identity) "")
                  ""
                  (build-package-transcript-field "lint" lint-identity))))))))))

(cfg
  (not
    (any compiler-surface-producer compiler-build-identity embedded-stdlib-tlci))
  (define (build-package-emit-one-mode-with-handoff
    [_handoff : (&mut BuildPackageRunHandoff)]
    [_selections : (&mut pa.Selections)]
    [_tools : (& native_tools.SourceToolBindings)]
    [_manifest-path : String]
    [_manifest : load.CompilerPkgManifest]
    [_node : BuildPackageNodeConfig]
    [_graph-options : (& cli_option.CliCompileOptions)]
    [_dep-link-inputs : build_run_core.SourceToolNativeLink]
    [_catalog-deps : load.CompilerPkgDepList]
    [_producer-identity : String]
    [_announce : bool]
    [_interface-only : bool]
    [_validation : BuildPackageValidation])
    (:cold) : i64
    (events.report-error
      "build: package emission requires checked frontend surface support")
    1))

(cfg
  (not
    (any compiler-surface-producer compiler-build-identity embedded-stdlib-tlci))
  (define (build-package-emit-one-mode
    [_selections : (&mut pa.Selections)]
    [_tools : (& native_tools.SourceToolBindings)]
    [_manifest-path : String]
    [_manifest : load.CompilerPkgManifest]
    [_node : BuildPackageNodeConfig]
    [_graph-options : (& cli_option.CliCompileOptions)]
    [_dep-link-inputs : build_run_core.SourceToolNativeLink]
    [_catalog-deps : load.CompilerPkgDepList]
    [_producer-identity : String]
    [_announce : bool]
    [_interface-only : bool]
    [_validation : BuildPackageValidation])
    (:cold) : i64
    (events.report-error
      "build: package emission requires checked frontend surface support")
    1))

(define (build-package-dependency-catalog-release [status : i64])
  (:cold) : i64
  (let
    [state : load.CompilerLoadSessionState
      (load.compiler-load-serial-test-session-state)]
    (match (load.compiler-load-session-state-dependency-catalog-release!
      (&mut state))
      [(Ok) status]
      [(Err message)
        (events.report-error
          (str_cat.str-cat
            "build: failed to release dependency catalog mapping: "
            message))
        (if (= status 0)
          1
          status)])))

(define (build-package-dependency-catalog-finish [status : i64])
  (:cold) : i64
  (compiler_dependency_tlci.compiler-dependency-tlci-verification-finish!
    (& (load.compiler-load-serial-test-session-state)))
  (build-package-dependency-catalog-release status))

(define (build-package-worker-args-with-flag
  [paths : (& cli_option.CompilerInvocationPaths)]
  [worker-flag : String]
  [manifest-path : (& str)]
  [config : (& load.ResolvedCompilerConfig)]
  [manifest : (& load.CompilerPkgManifest)])
  (:cold) : process.ProcessStringList
  (match (& config.values)
    [(fields target backend-mode profile)
      (let
        [args0 : process.ProcessStringList
          (if paths.unified-worker
            (process.args-single "build")
            (process.args-empty))]
        [args1 : process.ProcessStringList
          (build_run_core.source-tool-args-append args0 (& worker-flag))]
        [args2 : process.ProcessStringList
          (build_run_core.source-tool-args-append
            (build_run_core.source-tool-args-append args1 "--manifest-path")
            manifest-path)]
        [args3 : process.ProcessStringList
          (build_run_core.source-tool-worker-append-option
            args2
            "--target"
            (cli_option.cli-option-target-name target))]
        [args4 : process.ProcessStringList
          (build_run_core.source-tool-worker-append-option
            args3
            "--backend-mode"
            (cli_option.cli-option-backend-mode-name backend-mode))]
        [args5 : process.ProcessStringList
          (build_run_core.source-tool-worker-append-option
            args4
            "--profile"
            (pkg_profile.package-profile-name profile))]
        [args6 : process.ProcessStringList
          (build_run_core.source-tool-worker-append-option
            args5
            "--opt-level"
            (cli_option.cli-option-opt-level-name config.values.opt-level))]
        [debug-args : process.ProcessStringList
          (if config.values.debug
            (build_run_core.source-tool-args-append args6 "--debug")
            args6)]
        [args7 : process.ProcessStringList debug-args]
        [args8 : process.ProcessStringList
          (build_run_core.source-tool-worker-append-invocation
            (build_run_core.source-tool-worker-append-manifest args7 manifest)
            paths)]
        (build_run_core.source-tool-worker-append-values
          (build_run_core.source-tool-worker-append-values
            (build_run_core.source-tool-worker-append-config-origins
              args8
              config)
            (& config.stdlib-bindings)
            "--stdlib-root")
          (& config.values.cfgs)
          "--cfg"))]))

(define (build-package-worker-append-cache-remote
  [args : process.ProcessStringList]
  [remote : (& events.CacheRemote)]) : process.ProcessStringList
  (if (string.eq (& remote.component) "")
    args
    (build_run_core.source-tool-args-append
      (build_run_core.source-tool-worker-append-option
        args
        "--worker-cache-remote"
        (string.copy (& remote.component)))
      (&
        (if remote.public?
          "1"
          "0")))))

;; A fetched library has no package dependencies. For a leaf that reads
;; only its checkout and embedded or admitted stdlib roots, pass the proof
;; for each of those checkouts once.
(define (build-package-worker-source-scopes
  [paths : (& paths cli_option.CompilerInvocationPaths)]
  [checkout-root : (& str)]
  [roots : (& cli_svec.Vec)]
  [graph-roots : (& cli_svec.Vec)])
  (:cold) : fs.FsStringVector
  (let
    [scopes : fs.FsStringVector (fs.string-vector-new)]
    [count (cli_svec.len roots)]
    (fs.string-vector-push! (&mut scopes) (string.copy checkout-root))
    (for [i (iterator.range 0 (+ count (cli_svec.len graph-roots)))]
      (let
        [root
          (if (< i count)
            (cli_svec.get roots i "")
            (cli_svec.get graph-roots (- i count) ""))]
        (fs.string-vector-push!
          (&mut scopes)
          (source_overlay.compiler-source-canonical-path (& paths.cwd) (& root)))))
    scopes))

(define (build-package-worker-append-proofs
  [args : process.ProcessStringList]
  [paths : (& paths cli_option.CompilerInvocationPaths)]
  [manifest-path : (& str)]
  [leaf : bool]
  [roots : (& cli_svec.Vec)]
  [graph-roots : (& cli_svec.Vec)])
  (:cold) : process.ProcessStringList
  (when (= paths.fetched-sources.indexes.len 0) (return args))
  (let
    [manifest
      (source_overlay.compiler-source-canonical-path
        (& paths.cwd)
        manifest-path)]
    [own (load.compiler-load-fetched-source-index paths (& manifest))]
    (when
      (or (not leaf) (< own 0))
      (return
        (build_run_core.source-tool-worker-append-source-inventories
          args
          (& paths.fetched-sources))))
    (let
      [scopes
        (build-package-worker-source-scopes
          paths
          (& (array-ref paths.fetched-sources.indexes.slots own).root)
          roots
          graph-roots)]
      [count (fs.string-vector-len (& scopes))]
      (for [i (iterator.range 1 count)]
        (when
          (<
            (load.compiler-load-fetched-source-index
              paths
              (& (fs.string-vector-get (& scopes) i "")))
            0)
          (return
            (build_run_core.source-tool-worker-append-source-inventories
              args
              (& paths.fetched-sources)))))
      (for [i (iterator.range 0 paths.fetched-sources.indexes.len)]
        (let
          [index : (& paths package_cache_core.PackageSourceIndex)
            (& (array-ref paths.fetched-sources.indexes.slots i))]
          (for [j (iterator.range 0 count)]
            (let
              [scope (fs.string-vector-get (& scopes) j "")]
              (when
                (or
                  (source_overlay.compiler-source-path-under?
                    (& scope)
                    (& index.root))
                  (source_overlay.compiler-source-path-under?
                    (& index.root)
                    (& scope)))
                (set!
                  args
                  (build_run_core.source-tool-worker-append-source-inventory
                    args
                    index))
                (break))))))
      args)))

(define (build-package-worker-command
  [tools : (& native_tools.SourceToolBindings)]
  [manifest-path : (& str)]
  [manifest : (& load.CompilerPkgManifest)]
  [config : (& load.ResolvedCompilerConfig)]
  [graph-options : (& cli_option.CliCompileOptions)]
  [provenance : (& BuildPackageSourceProvenance)]
  [artifact : (& BuildPackageNodeConfig)])
  (:cold) : process.ProcessCommand
  (let
    [proofs
      (build-package-worker-append-proofs
        (process.args-empty)
        (& graph-options.paths)
        manifest-path
        (= (load.compiler-pkg-deps-count (& manifest.deps)) 0)
        (& config.stdlib-bindings)
        (& graph-options.stdlib-roots))]
    [args : process.ProcessStringList
      (build-package-worker-args-with-flag
        (& graph-options.paths)
        "--package-worker"
        manifest-path
        config
        manifest)]
    (set!
      args
      (process.args-append
        (build_run_core.source-tool-worker-append-tools args tools)
        proofs))
    (match provenance
      [(Fetched _ _ _ remote)
        (set! args (build-package-worker-append-cache-remote args remote))]
      [(Local) unit])
    (set! args (build-package-worker-append-lint args artifact))
    (process.command-with-cwd
      (process.command
        (string.copy (& graph-options.paths.executable))
        (build_run_core.source-tool-worker-append-values
          (build_run_core.source-tool-worker-append-values
            (if graph-options.debug
              (build_run_core.source-tool-args-append args "--graph-debug")
              args)
            (& graph-options.cfgs)
            "--graph-cfg")
          (& graph-options.stdlib-roots)
          "--graph-stdlib-root"))
      (string.copy (& tools.cwd)))))

(define (build-package-doctest-worker-command
  [manifest-path : String]
  [config : (& load.ResolvedCompilerConfig)]
  [manifest : (& load.CompilerPkgManifest)]
  [graph-cfgs : (& cfg_core.CompilerCfgSnapshot)]
  [graph-roots : (& cli_svec.Vec)]
  [paths : (& cli_option.CompilerInvocationPaths)])
  (:cold) : build_run_core.ResultSourceToolWorkerCommand
  (let
    [proofs
      (build-package-worker-append-proofs
        (process.args-empty)
        paths
        (& manifest-path)
        (match (& manifest.kind)
          [(CompilerPkgKindLib) true]
          [_ false])
        (& config.stdlib-bindings)
        graph-roots)]
    [args : process.ProcessStringList
      (process.args-append
        (build-package-worker-args-with-flag
          paths
          "--package-doctest-worker"
          manifest-path
          config
          manifest)
        proofs)]
    (for [index (iterator.range 0 graph-cfgs.len)]
      (set!
        args
        (build_run_core.source-tool-worker-append-option
          args
          "--graph-cfg"
          (string.copy (& (array-ref graph-cfgs.slots index))))))
    (build_run_core.source-tool-command-with-manifest-inputs
      (process.command-with-cwd
        (process.command
          (string.copy (& paths.executable))
          (build_run_core.source-tool-worker-append-values
            (build-package-worker-append-cache-remote
              args
              (& events.cache-remote))
            graph-roots
            "--graph-stdlib-root"))
        (string.copy (& paths.cwd)))
      (& (load.compiler-load-serial-test-session-state))
      1
      (byte_buf.new)
      (events.machine?)
      (& manifest.deps))))

(define (build-package-run-doctest-worker
  [resolved : (& load.ResolvedCompilerConfig)]
  [manifest-path : String]
  [manifest : (& load.CompilerPkgManifest)]
  [graph-cfgs : (& cfg_core.CompilerCfgSnapshot)]
  [graph-roots : (& cli_svec.Vec)]
  [paths : (& cli_option.CompilerInvocationPaths)])
  (:cold) : i64
  (let
    [command : process.ProcessCommand
      (match (build-package-doctest-worker-command
        manifest-path
        resolved
        manifest
        graph-cfgs
        graph-roots
        paths)
        [(Ok command) command]
        [(Err failure)
          (build_run_core.source-tool-report-worker-manifest-failure failure)
          (return 1)])]
    (match (process.output command)
      [(OkProcessOutput output)
        (if (events.machine?)
          (begin
            (events.relay! (& (process.output-stdout (& output))))
            (build_run_core.source-tool-stderr-write
              (process.output-stderr (& output))))
          (build_run_core.source-tool-forward-output (& output)))
        (process.output-status output)]
      [(ErrProcessOutput error)
        (events.report-error
          (str_cat.str-cat
            "build: failed to run package doctest worker: "
            (process.error-message error)))
        1])))

(define (build-package-worker-run-from
  [idx : i64]
  [count : i64]
  [producer-identity : String])
  (:cold) : i64
  (match (build-package-worker-config-from idx count)
    [(Err message)
      (events.report-error message)
      1]
    [(Ok config)
      (if (build-package-kind-lib? config.manifest.kind)
        (let
          [inputs
            (load.compiler-package-manifest-input-array
              (& config.inputs)
              (& config.manifest-path)
              (& config.manifest))]
          [catalog-deps
            (load.clone-compiler-pkg-dep-list (& config.manifest.deps.ordered))]
          [node
            (match (build-package-worker-node
              config.resolved
              (& config.lint-fields)
              (& config.lint-rules))
              [(Ok node) node]
              [(Err message)
                (events.report-error message)
                (return 1)])]
          (load.compiler-command-session-finish
            (load.compiler-command-session-enter-with-manifests
              (& config.graph-options.paths)
              inputs)
            (build-package-dependency-catalog-finish
              (build-package-emit-one-mode
                (&mut (pa.empty))
                (& config.tools)
                config.manifest-path
                config.manifest
                node
                (& config.graph-options)
                (build_run_core.source-tool-link-inputs-empty)
                catalog-deps
                producer-identity
                true
                false
                (ValidateAcquired)))))
        (begin
          (events.report-error
            "build: package worker can only build staticlib packages")
          1))]))

(define (build-package-doctest-worker-run-from [idx : i64] [count : i64])
  (:cold) : i64
  (match (build-package-worker-config-from idx count)
    [(Err message)
      (events.report-error message)
      1]
    [(Ok config)
      (set! config.graph-options.paths.debug-info config.resolved.values.debug)
      (let
        [session : load.CompilerCommandSession
          (load.compiler-command-session-enter-with-manifests
            (& config.graph-options.paths)
            (load.compiler-package-manifest-input-array
              (& config.inputs)
              (& config.manifest-path)
              (& config.manifest)))]
        [manifest-dir : String
          (load.compiler-load-dirname config.manifest-path)]
        [entry-path : String
          (load.compiler-load-join-root-path
            (string.copy (& manifest-dir))
            config.manifest.entry)]
        (load.compiler-command-session-finish
          session
          (build-package-closure-doctest-status
            config.manifest.name
            entry-path
            (build_run_core.source-tool-backend-target
              config.resolved.values.target)
            config.resolved.values.profile
            config.resolved.stdlib-bindings
            (& config.resolved.values.cfgs)
            (&
              (cfg_core.compiler-cfg-snapshot-from-env
                (target_cfg.compiler-target-user-cfgs
                  (& config.graph-options.cfgs))))
            (& config.graph-options.stdlib-roots)
            manifest-dir
            config.manifest.deps
            (build-package-kind-entry? config.manifest.kind)
            config.resolved.values.debug)))]))

(define (build-package-node-ready?
  [node : (& BuildPackageGraphNode)]
  [built : (& build_string_i64_map.Map)]
  [target : (& target_cfg.CompilerTargetCfg)])
  (:cold) : bool
  ;; Only active normal dependencies participate in the consumer's graph.
  (let
    [manifest-dir : String (load.compiler-load-dirname (& node.manifest-path))]
    [deps (& node.manifest.deps.ordered)]
    (for [index (iterator.range 0 (load.compiler-pkg-dep-list-count deps))]
      (let
        [dep (& (array-ref deps.slots index))]
        (unless
          (or
            (not
              (build-package-dep-active?
                dep
                (package_dep_core.PackageDepContext.NormalContext)
                (target_cfg.clone-compiler-target-cfg target)))
            (build_string_i64_map.contains?
              built
              (load.compiler-load-canonical-path
                (& (build-package-dep-manifest-path (& manifest-dir) dep)))))
          (return false))))
    true))

(define (build-package-node-scheduled?
  [scheduled : (& build_string_i64_map.Map)]
  [manifest-path : (& str)])
  (:cold) : bool
  (build_string_i64_map.contains-borrowed? scheduled manifest-path))

(define (build-package-graph-worker-list-empty?
  [items : (& items BuildPackageGraphWorkerList)])
  (:cold) : bool
  (match items
    [(Empty) true]
    [(More _ _) false]))

(define (build-package-graph-worker-list-reverse-with
  [remaining : BuildPackageGraphWorkerList]
  [out : BuildPackageGraphWorkerList])
  (:cold) : BuildPackageGraphWorkerList
  (match remaining
    [(Empty) out]
    [(More worker tail)
      (build-package-graph-worker-list-reverse-with
        (deref tail)
        (More worker (box out)))]))

(define (build-package-selected?
  [lib : (& pg.Library)]
  [request : (& str)]
  [resolved : (& str)]
  [opt-level : i64]
  [debug : bool]
  [interface-only : bool]
  [lint : (& str)]) : bool
  (and
    (not (string.eq request ""))
    (string.eq (& lib.request) request)
    (not (string.eq resolved ""))
    (string.eq (& lib.resolved) resolved)
    (string.eq (& lib.meta.opt) (& (pg.opt-level-token opt-level)))
    (string.eq (& lib.meta.debug) (& (pg.debug-token debug)))
    (= (pg.has-runtime? lib) (not interface-only))
    (or (string.eq lint "") (string.is-string-prefix-at (& lib.lint) lint 0))))

(define (build-package-worker-request [input : (& str)] [policy : (& str)]) : String
  (str_cat.str-cat
    (pg.field "request" (string.copy input))
    (string.copy policy)))

(define (build-package-worker-witness
  [_selections : (&mut pa.Selections)]
  [_node : (& BuildPackageGraphNode)]
  [_options : (& cli_option.CliCompileOptions)]
  [_artifact : BuildPackageNodeConfig]
  [expected : (& str)]) : ResultBuildPackageString
  (cfg
    (any compiler-surface-producer compiler-build-identity embedded-stdlib-tlci)
    (let
      [failure : BuildPackageFailure
        (OperationalFailure
          (str_cat.str-cat
            "build: package dependency `"
            (string.copy (& _node.manifest.name))
            "` has a missing, invalid or superseded library generation"))]
      (match (build-package-prepare-request
        _selections
        (& (native_tools.empty-bindings))
        (string.copy (& _node.manifest-path))
        (load.clone-compiler-pkg-manifest (& _node.manifest))
        _artifact
        _options
        (build_run_core.source-tool-link-inputs-empty)
        (load.clone-compiler-pkg-dep-list (& _node.manifest.deps.ordered))
        (producer.compiler-build-producer-identity)
        false
        false
        (ValidateAcquired)
        0
        true)
        [(Err _) (Err failure)]
        [(Ok request)
          (let
            [current
              (build-package-worker-request
                (& request.lib-input-transcript)
                (& request.lint-stamp))]
            (when (string.eq expected "") (return (Ok current)))
            (unless (string.eq expected (& current)) (return (Err failure)))
            (let
              [previous (events.set-compiler-telemetry! false)]
              [result
                (build-package-emit-attempt
                  _selections
                  (& request)
                  false
                  false
                  (& (cli_svec.new))
                  false)]
              (events.set-compiler-telemetry! previous)
              (match result
                [(Finished status)
                  (if (and (= status 0) (string.eq (& _selections.conflict) ""))
                    (Ok current)
                    (Err failure))]
                [_ (Err failure)])))]))
    (if (string.eq expected "")
      (Ok "unsupported")
      (Err
        (OperationalFailure
          "build: worker verification requires frontend surface support")))))

(define (build-package-worker-dependency
  [node : (& BuildPackageGraphNode)]
  [options : (& cli_option.CliCompileOptions)]
  [artifact-lint : bool]) : BuildPackageNodeConfig
  (build-package-dependency-node
    artifact-lint
    (& node.manifest)
    (& node.manifest-path)
    (load.compiler-pkg-resolve-dependency-config
      (& node.manifest.settings)
      (& (load.compiler-load-dirname (& node.manifest-path)))
      options)
    options
    (& node.provenance)))

(define (build-package-start-worker
  [selections : (&mut pa.Selections)]
  [tools : (& native_tools.SourceToolBindings)]
  [node : BuildPackageGraphNode]
  [options : (& cli_option.CliCompileOptions)]
  [artifact-lint : bool])
  (:cold) : ResultBuildPackageGraphWorker
  (let
    [artifact (build-package-worker-dependency (& node) options artifact-lint)]
    [command : process.ProcessCommand
      (build-package-worker-command
        tools
        (& node.manifest-path)
        (& node.manifest)
        (build-package-node-compiler (& artifact))
        options
        (& node.provenance)
        (& artifact))]
    [_ (try (build-package-validate-graph-node-checkout (& node)))]
    [expected
      (try
        (build-package-worker-witness selections (& node) options artifact ""))]
    [framed
      (match (build_run_core.source-tool-command-with-manifest-inputs
        command
        (& (load.compiler-load-serial-test-session-state))
        1
        (byte_buf.new)
        (events.machine?)
        (& node.manifest.deps))
        [(Ok cmd) cmd]
        [(Err f)
          (build_run_core.source-tool-report-worker-manifest-failure f)
          (return (Err (OperationalFailure "build: failed to frame worker")))])]
    (match (process.start framed)
      [(OkProcessChild child)
        (Ok
          (BuildPackageGraphWorker
            node
            (cli_option.clone-cli-compile-options options)
            artifact-lint
            expected
            child))]
      [(ErrProcessChild error)
        (Err
          (OperationalFailure
            (str_cat.str-cat
              "build: failed to start package dependency `"
              node.manifest.name
              "`: "
              (process.error-message error))))])))

(define (build-package-schedule-pass-with
  [selections : (&mut pa.Selections)]
  [tools : (& native_tools.SourceToolBindings)]
  [nodes : (& BuildPackageGraphNodeVec)]
  [scheduled : build_string_i64_map.Map]
  [built : (& built build_string_i64_map.Map)]
  [options : (& cli_option.CliCompileOptions)]
  [workers : BuildPackageGraphWorkerList]
  [index : i64]
  [count : i64]
  [remaining : i64]
  [artifact-lint : bool])
  (:cold) : ResultBuildPackageSchedulePass
  (if (or (>= index count) (= remaining 0))
    (Ok
      (BuildPackageSchedulePass
        scheduled
        (build-package-graph-worker-list-reverse-with workers (Empty))))
    (let
      [node (& (array-ref nodes.slots index))]
      (if (or
        (build-package-node-scheduled? scheduled (& node.manifest-path))
        (not (build-package-node-ready? node built (& options.target))))
        (build-package-schedule-pass-with
          selections
          tools
          nodes
          scheduled
          built
          options
          workers
          (+ index 1)
          count
          remaining
          artifact-lint)
        (match (build-package-start-worker
          selections
          tools
          (build-package-graph-node-vec-at nodes index)
          options
          artifact-lint)
          [(Err message)
            ;; Reap started children before the caller releases graph guards.
            (cleanup-build-package-graph-worker-list workers)
            (Err message)]
          [(Ok worker)
            (build-string-index-map-put!
              (&mut scheduled)
              (string.copy (& node.manifest-path))
              1)
            (build-package-schedule-pass-with
              selections
              tools
              nodes
              scheduled
              built
              options
              (More worker (box workers))
              (+ index 1)
              count
              (- remaining 1)
              artifact-lint)])))))

(define (build-package-schedule-pass
  [selections : (&mut pa.Selections)]
  [tools : (& native_tools.SourceToolBindings)]
  [nodes : (& BuildPackageGraphNodeVec)]
  [scheduled : build_string_i64_map.Map]
  [built : (& build_string_i64_map.Map)]
  [options : (& cli_option.CliCompileOptions)]
  [artifact-lint : bool])
  (:cold) : ResultBuildPackageSchedulePass
  (let
    [count : i64 (build-package-graph-node-vec-len nodes)]
    (build-package-schedule-pass-with
      selections
      tools
      nodes
      scheduled
      built
      options
      (Empty)
      0
      count
      (if (> (user_config.user-config-jobs) 0)
        (user_config.user-config-jobs)
        -1)
      artifact-lint)))

(define (build-package-all-built?
  [nodes : (& BuildPackageGraphNodeVec)]
  [built : (& built build_string_i64_map.Map)])
  (:cold) : bool
  (all? [index (iterator.range 0 (build-package-graph-node-vec-len nodes))]
    (build_string_i64_map.contains?
      built
      (load.compiler-load-canonical-path
        (& (array-ref nodes.slots index).manifest-path)))))

(define (build-package-failure-status [failed-status : i64] [status : i64])
  (:cold) : i64
  (if (= failed-status 0)
    status
    failed-status))

(define (build-package-wait-worker
  [selections : (&mut pa.Selections)]
  [worker : (&mut worker BuildPackageGraphWorker)]
  [built : (&mut built build_string_i64_map.Map)]
  [announce : bool]
  [failed-status : (&mut failed-status i64)])
  (:cold) : unit
  (let
    [manifest-path : String (string.copy (& worker.node.manifest-path))]
    [name : String (string.copy (& worker.node.manifest.name))]
    [result : process.ResultProcessOutput (process.wait (&mut worker.child))]
    (match result
      [(OkProcessOutput output)
        (if (events.machine?)
          (begin
            (events.relay! (& (process.output-stdout (& output))))
            (when
              (or announce (not (process.success? output)))
              (build_run_core.source-tool-stderr-write
                (process.output-stderr (& output)))))
          (when
            (or announce (not (process.success? output)))
            (build_run_core.source-tool-forward-output output)))
        (if (process.success? output)
          (match (build-package-worker-witness
            selections
            (& worker.node)
            (& worker.options)
            (build-package-worker-dependency
              (& worker.node)
              (& worker.options)
              worker.artifact-lint)
            (& worker.expected))
            [(Ok _)
              (build-string-index-map-put!
                built
                (load.compiler-load-canonical-path (& manifest-path))
                1)]
            [(Err failure)
              (build-package-print-failure failure)
              (set!
                (deref failed-status)
                (build-package-failure-status (deref failed-status) 1))])
          (let
            [status : i64 (process.output-status output)]
            (events.report-error
              (str_cat.str-cat
                "build: package dependency `"
                name
                "` failed with status "
                (string.int->string status)))
            (set!
              (deref failed-status)
              (build-package-failure-status (deref failed-status) status))))]
      [(ErrProcessOutput error)
        (events.report-error
          (str_cat.str-cat
            "build: failed to wait for package dependency `"
            name
            "`: "
            (process.error-message error)))
        (set!
          (deref failed-status)
          (build-package-failure-status (deref failed-status) 1))])))

(define (build-package-wait-workers-with
  [selections : (&mut pa.Selections)]
  [workers : BuildPackageGraphWorkerList]
  [built : build_string_i64_map.Map]
  [announce : bool]
  [failed-status : i64])
  (:cold) : ResultBuildPackageWait
  (match workers
    [(Empty)
      (if (= failed-status 0)
        (Ok built)
        (Err failed-status))]
    [(More worker tail)
      (let
        [next-built : build_string_i64_map.Map built]
        [next-failed-status : i64 failed-status]
        (build-package-wait-worker
          selections
          (&mut worker)
          (&mut next-built)
          announce
          (&mut next-failed-status))
        (cleanup-build-package-graph-worker worker)
        (build-package-wait-workers-with
          selections
          (deref tail)
          next-built
          announce
          next-failed-status))]))

(define (build-package-emit-graph-nodes-parallel-loop
  [selections : (&mut pa.Selections)]
  [tools : (& native_tools.SourceToolBindings)]
  [nodes : (& BuildPackageGraphNodeVec)]
  [options : (& cli_option.CliCompileOptions)]
  [announce : bool]
  [artifact-lint : bool]
  [scheduled : build_string_i64_map.Map]
  [built : build_string_i64_map.Map])
  (:cold) : i64
  (if (build-package-all-built? nodes built)
    0
    (match (build-package-schedule-pass
      selections
      tools
      nodes
      scheduled
      (& built)
      options
      artifact-lint)
      [(Err failure)
        (build-package-print-failure failure)
        1]
      [(Ok pass)
        (if (build-package-graph-worker-list-empty? (& pass.workers))
          (begin
            (cleanup-build-package-schedule-pass pass)
            (build-package-print-failure
              (build-package-failure
                DependencyGraph
                "."
                "build: package dependency scheduler made no progress"))
            1)
          (match (build-package-wait-workers-with
            selections
            pass.workers
            built
            announce
            0)
            [(Err status) status]
            [(Ok next-built)
              (build-package-emit-graph-nodes-parallel-loop
                selections
                tools
                nodes
                options
                announce
                artifact-lint
                pass.scheduled
                next-built)]))])))

(define (build-package-emit-graph-nodes-serial-mode
  [selections : (&mut pa.Selections)]
  [tools : (& native_tools.SourceToolBindings)]
  [nodes : (& BuildPackageGraphNodeVec)]
  [options : (& cli_option.CliCompileOptions)]
  [producer-identity : String]
  [announce : bool]
  [interface-only : bool]
  [artifact-lint : bool])
  (:cold) : i64
  (let
    [index : i64 0]
    [count : i64 (build-package-graph-node-vec-len nodes)]
    [status : i64 0]
    (while (and (= status 0) (< index count))
      (let
        [node : BuildPackageGraphNode
          (build-package-graph-node-vec-at nodes index)]
        [validation : ResultBuildPackageString
          (build-package-validate-graph-node-checkout (& node))]
        [manifest-path : String node.manifest-path]
        [manifest : load.CompilerPkgManifest node.manifest]
        [manifest-name : String (string.copy (& manifest.name))]
        [node-status : i64
          (match validation
            [(Err failure)
              (build-package-print-failure failure)
              1]
            [(Ok _)
              (let
                [resolved : load.ResolvedCompilerConfig
                  (load.compiler-pkg-resolve-dependency-config
                    (& manifest.settings)
                    (& (load.compiler-load-dirname (& manifest-path)))
                    options)]
                (match (& node.provenance)
                  [(Fetched _ _ _ remote)
                    (events.set-cache-remote!
                      (events.CacheRemote
                        (string.copy (& remote.component))
                        remote.public?))]
                  [(Local) unit])
                (let
                  [artifact : BuildPackageNodeConfig
                    (build-package-dependency-node
                      artifact-lint
                      (& manifest)
                      (& manifest-path)
                      resolved
                      options
                      (& node.provenance))]
                  [catalog-deps : load.CompilerPkgDepList
                    (load.clone-compiler-pkg-dep-list (& manifest.deps.ordered))]
                  [result : i64
                    (build-package-dependency-catalog-release
                      (build-package-emit-one-mode
                        selections
                        tools
                        manifest-path
                        manifest
                        artifact
                        options
                        (build_run_core.source-tool-link-inputs-empty)
                        catalog-deps
                        (string.copy (& producer-identity))
                        announce
                        interface-only
                        (ValidateAcquired)))]
                  (events.set-cache-remote! (events.CacheRemote "" false))
                  result))])]
        (if (= node-status 0)
          (+= index 1)
          (begin
            (events.report-error
              (str_cat.str-cat
                "build: package dependency `"
                manifest-name
                "` failed with status "
                (string.int->string node-status)))
            (set! status node-status)))))
    status))

(define (build-package-async-worker-supported? [executable : (& str)])
  (:cold) : bool
  (match (process.start
    (process.command
      (string.copy executable)
      (build_run_core.source-tool-args-append (process.args-empty) "--version")))
    [(OkProcessChild child)
      (let
        [ok : bool
          (match (process.wait (&mut child))
            [(OkProcessOutput output) (= (process.output-status output) 0)]
            [(ErrProcessOutput _) false])]
        (process.cleanup-process-child child)
        ok)]
    [(ErrProcessChild _) false]))

(define (build-package-emit-graph-nodes
  [selections : (&mut pa.Selections)]
  [tools : (& native_tools.SourceToolBindings)]
  [nodes : (& BuildPackageGraphNodeVec)]
  [options : (& cli_option.CliCompileOptions)]
  [producer-identity : String]
  [announce : bool]
  [artifact-lint : bool])
  (:cold) : i64
  (if (and
    (!= (user_config.user-config-jobs) 1)
    (build-package-async-worker-supported? (& options.paths.executable)))
    (build-package-emit-graph-nodes-parallel-loop
      selections
      tools
      nodes
      options
      announce
      artifact-lint
      (build_string_i64_map.with-capacity 32)
      (build_string_i64_map.with-capacity 32))
    (build-package-emit-graph-nodes-serial-mode
      selections
      tools
      nodes
      options
      producer-identity
      announce
      false
      artifact-lint)))

;; What a source build's lint report reads once its production check ends.
(defstruct BuildSourceLint
  (lint check_cli_core.SelfhostCheckLint)
  (collector lint_driver_core.SelfhostLintMustUseCollector)
  (test-findings (__tl_dyn-array lint_core.LintFindings))
  (path String)
  (source String)
  (inline-checked bool)
  (needs-inline-preflight bool))

;: The rendered lint result of the source build whose `BuildSourceLint` is at
;: `address`, as `Err` when the configured policy denies it.
(define (build-source-lint-report
  [address : i64]
  [expanded-source-tests : bool])
  (:cold) : build_run_core.ResultSourceToolString
  (let
    [ptr : (MutPtr BuildSourceLint)
      (unsafe
        (int->ptr (cast address : u64) : (MutPtr BuildSourceLint)))]
    [state : BuildSourceLint
      (unsafe
        (ptr-read (ptr-cast ptr : (Ptr BuildSourceLint))))]
    [_merged : unit
      (build-lint-merge-test-findings!
        (&mut state.collector)
        (&mut state.test-findings))]
    [report : check_cli_core.SelfhostCheckLintReport
      (check_cli_core.selfhost-check-lint-report
        (& state.lint)
        state.collector
        (& state.path)
        (& state.source))]
    (cond
      [report.denied
        (build_run_core.ResultSourceToolString.Err report.rendered)]
      [(and (not state.inline-checked) expanded-source-tests)
        (unsafe
          (set! (deref ptr).needs-inline-preflight true))
        (build_run_core.ResultSourceToolString.Err "")]
      [else (build_run_core.ResultSourceToolString.Ok report.rendered)])))

(define (build-doctest-build-source
  [source : String]
  [output : String]
  [has-output : bool]
  [resolved : load.ResolvedCompilerConfig]
  [paths : (& cli_option.CompilerInvocationPaths)]
  [link-inputs : build_run_core.SourceToolNativeLink])
  (:cold) : i64
  (let
    [target : be_state.CompilerBackendTarget
      (build_run_core.source-tool-backend-target
        (target_cfg.clone-compiler-target-cfg (& resolved.values.target)))]
    [doctest-status : i64
      (doc_test.doc-test-typecheck-file-status
        (& source)
        (& resolved.stdlib-bindings)
        target
        (& resolved.values.cfgs))]
    (if (= doctest-status 0)
      (build-source-linted
        source
        resolved
        paths
        link-inputs
        (BuildSourceAction.Build output has-output))
      doctest-status)))

;; What a source build does with its checked program: write it to `output`,
;; or run it with the program's arguments.
(defenum BuildSourceAction
  (Build String bool)
  (Run process.ProcessStringList))

;: Run a single source's inline-test preflight under `lint`'s observer and
;: collect any test-phase findings into `out`.
(define (build-source-inline-preflight
  [source : (& str)]
  [text : (& str)]
  [lint : (& check_cli_core.SelfhostCheckLint)]
  [compiler : (& load.ResolvedCompilerConfig)]
  [target : be_state.CompilerBackendTarget]
  [action : (& BuildSourceAction)]
  [force : bool]
  [out : (&mut (__tl_dyn-array lint_core.LintFindings))])
  (:cold) : i64
  (let
    [test-collector : lint_driver_core.SelfhostLintMustUseCollector
      (check_cli_core.selfhost-check-must-use-collector lint source text)]
    [test-facts : arena.Arena (arena.make)]
    [inline : test_cli_core.ResultTlTestInlineCheck
      (test_cli_core.tltest-inline-typecheck-file-with-cfg-result-forced
        source
        (& compiler.stdlib-bindings)
        (compiler_driver_core.compiler-driver-fresh-inline-test-cfgs
          target
          (& compiler.values.cfgs))
        (match action
          [(Build _ _) "typecheck-prefix-inline-build"]
          [(Run _) "typecheck-prefix-inline-run"])
        (check_cli_core.selfhost-check-must-use-observer
          lint
          (& test-collector)
          (arena.raw-handle test-facts))
        force)]
    (arena.destroy-safe! test-facts)
    (match inline
      [(test_cli_core.ResultTlTestInlineCheck.Ok)
        (let
          [found : lint_core.LintFindings
            (replace!
              (array-ref test-collector.batch 0).findings
              (lint_core.lint-findings-empty))]
          (set! (deref out) (__tl_make-array found))
          (compiler_driver_core.compiler-driver-reset-file-state!)
          0)]
      [(test_cli_core.ResultTlTestInlineCheck.Err message)
        (events.report-error message)
        1])))

;: Build or run `source`, publishing the lint `typelisp lint` and `typelisp
;: check` resolve for it from the build's own production check.
(define (build-source-linted-attempt
  [source : String]
  [resolved : load.ResolvedCompilerConfig]
  [paths : (& cli_option.CompilerInvocationPaths)]
  [link-inputs : build_run_core.SourceToolNativeLink]
  [action : BuildSourceAction]
  [inline-checked : bool]
  [test-findings : (__tl_dyn-array lint_core.LintFindings)])
  (:cold) : i64
  (let
    [config : lint_config.ResolvedLintConfig
      (lint_config.resolve-lint-config
        (& (load.compiler-pkg-settings-empty))
        resolved
        "sources"
        ""
        (string.copy (& source))
        (& paths.cwd)
        (& paths.debug-path-remap)
        true
        (& (lint_config.lint-compatibility)))]
    [storage (__tl_make-array lint_baseline.Run 1)]
    [run : i64
      (match (check_cli_core.selfhost-check-start-lint
        (& config)
        (& paths.cwd)
        "."
        (&mut storage))
        [(Ready value) value]
        [(Failed status) (return status)])]
    [lint : check_cli_core.SelfhostCheckLint
      (check_cli_core.SelfhostCheckLint.Enabled config.policy run)]
    [compiler : load.ResolvedCompilerConfig config.compiler]
    [target : be_state.CompilerBackendTarget
      (build_run_core.source-tool-backend-target
        (target_cfg.clone-compiler-target-cfg (& compiler.values.target)))]
    [mode : be_state.CompilerBackendMode
      (build_run_core.source-tool-backend-mode compiler.values.backend-mode)]
    [text : String
      (match (load.compiler-load-try-read-file-text (& source))
        [(OkIoString text) text]
        [(ErrIoString _) ""])]
    [_static-inline : unit
      (when
        (and
          (not inline-checked)
          (test_cli_core.tltest-readable-source-has-inline-tests? (& source)))
        (let
          [inline-status : i64
            (build-source-inline-preflight
              (& source)
              (& text)
              (& lint)
              (& compiler)
              (be_state.clone-compiler-backend-target (& target))
              (& action)
              true
              (&mut test-findings))]
          (when (not (= inline-status 0)) (return inline-status))
          (set! inline-checked true)))]
    [collector : lint_driver_core.SelfhostLintMustUseCollector
      (check_cli_core.selfhost-check-must-use-collector
        (& lint)
        (& source)
        (& text))]
    [facts-arena : arena.Arena (arena.make)]
    [observer : compiler_check_core.CompilerCheckObserver
      (check_cli_core.selfhost-check-must-use-observer
        (& lint)
        (& collector)
        (arena.raw-handle facts-arena))]
    [state : (__tl_dyn-array BuildSourceLint)
      (__tl_make-array
        (BuildSourceLint
          lint
          collector
          test-findings
          (string.copy (& source))
          text
          inline-checked
          false))]
    [observed : build_run_core.SourceToolLint
      (build_run_core.SourceToolLint.Observed
        observer
        (unsafe
          (cast (ptr->int (__tl_array-data state)) : i64))
        build-source-lint-report)]
    [status : i64
      (match (& action)
        [(Build output has-output)
          (build_run_core.source-tool-build-source
            (string.copy (& source))
            (string.copy output)
            has-output
            (be_state.clone-compiler-backend-target (& target))
            (cli_svec.clone-vec (& compiler.stdlib-bindings))
            (cli_svec.clone-vec (& compiler.values.cfgs))
            compiler.values.opt-level
            mode
            (build_run_core.clone-source-tool-link-inputs (& link-inputs))
            observed)]
        [(Run runtime-args)
          (build_run_core.source-tool-run-source-linted
            (string.copy (& source))
            (be_state.clone-compiler-backend-target (& target))
            (cli_svec.clone-vec (& compiler.stdlib-bindings))
            (cli_svec.clone-vec (& compiler.values.cfgs))
            (process.clone-process-string-list runtime-args)
            compiler.values.opt-level
            mode
            (build_run_core.clone-source-tool-link-inputs (& link-inputs))
            true
            observed)])]
    [needs-inline-preflight : bool (array-ref state 0).needs-inline-preflight]
    (arena.destroy-safe! facts-arena)
    (if needs-inline-preflight
      (let
        [expanded-findings : (__tl_dyn-array lint_core.LintFindings)
          (__tl_make-array lint_core.LintFindings 0)]
        [retry-text : String
          (match (load.compiler-load-try-read-file-text (& source))
            [(OkIoString retry-src) retry-src]
            [(ErrIoString _) ""])]
        [inline-status : i64
          (build-source-inline-preflight
            (& source)
            (& retry-text)
            (& (array-ref state 0).lint)
            (& compiler)
            target
            (& action)
            true
            (&mut expanded-findings))]
        (if (= inline-status 0)
          (build-source-linted-attempt
            source
            compiler
            paths
            link-inputs
            action
            true
            expanded-findings)
          inline-status))
      status)))

(define (build-source-linted
  [source : String]
  [resolved : load.ResolvedCompilerConfig]
  [paths : (& cli_option.CompilerInvocationPaths)]
  [link-inputs : build_run_core.SourceToolNativeLink]
  [action : BuildSourceAction])
  (:cold) : i64
  (build-source-linted-attempt
    source
    resolved
    paths
    link-inputs
    action
    false
    (__tl_make-array lint_core.LintFindings 0)))

(define (build-package-graph-options
  [manifest : (& load.CompilerPkgManifest)]
  [options : cli_option.CliCompileOptions]) : cli_option.CliCompileOptions
  (set!
    options.target
    (load.compiler-pkg-graph-target (& manifest.settings) (& options)))
  ;; Every node reads the root package's resolved debug (#11970).
  (unless
    options.has-debug
    (set!
      options.debug
      (match options.profile
        [(Dev) manifest.settings.dev.debug]
        [(Release) manifest.settings.release.debug])))
  ;; Seal a selected toolchain profile once for the graph and its workers;
  ;; a rejection stays in the bindings and stops the build before any tool.
  (let
    [_why : String
      (native_tools.resolve!
        (&mut options.paths.native-tools)
        (target_cfg.clone-compiler-target-cfg (& options.target)))]
    options))

(define (build-package-graph-manifest-inputs
  [manifest-path : (& str)]
  [manifest : (& load.CompilerPkgManifest)]
  [nodes : (& BuildPackageGraphNodeVec)]) : (__tl_dyn-array
    load.CompilerPackageManifestInput)
  (let
    [count : i64 (build-package-graph-node-vec-len nodes)]
    [inputs : (__tl_dyn-array load.CompilerPackageManifestInput)
      (__tl_make-array load.CompilerPackageManifestInput (+ count 1))]
    (set!
      (array-ref inputs 0)
      (load.compiler-package-manifest-input manifest-path manifest))
    (for [i (iterator.range 0 count)]
      (let
        [node : BuildPackageGraphNode (build-package-graph-node-vec-at nodes i)]
        (set!
          (array-ref inputs (+ i 1))
          (load.compiler-package-manifest-input
            (& node.manifest-path)
            (& node.manifest)))))
    inputs))

(define (build-package-graph-session
  [options : (&mut cli_option.CliCompileOptions)]
  [manifest-path : (& str)]
  [manifest : (& load.CompilerPkgManifest)]
  [nodes : (& BuildPackageGraphNodeVec)]) : load.CompilerCommandSession
  (build_run_core.source-tool-enter-package-session!
    options
    (build-package-graph-manifest-inputs manifest-path manifest nodes)))

(defstruct BuildPackageGraphGuard
  (identity fs.FsFileIdentity)
  (path String))

(defenum ResultBuildPackageGraphGuard
  (:must-use)
  (Ok BuildPackageGraphGuard)
  (Err io.IoError))

(define (build-package-graph-guard
  [manifest-path : (& str)]
  [profile : (& pkg_profile.PackageProfile)])
  (:cold) : ResultBuildPackageGraphGuard
  (let
    [directory : String
      (fs.path-join (& (load.compiler-load-dirname manifest-path)) "target")]
    (match (fs.try-mkdir-if-missing (& directory))
      [(ErrIoUnit error) (return (Err error))]
      [(OkIoUnit) unit])
    (match (fs.file-identity (& directory))
      [(ErrFsFileIdentity error) (Err error)]
      [(OkFsFileIdentity identity)
        (Ok
          (BuildPackageGraphGuard
            identity
            (fs.path-join
              (& directory)
              (&
                (str_cat.str-cat
                  (pkg_profile.package-profile-name
                    (pkg_profile.clone-package-profile profile))
                  ".g")))))])))

(define (build-package-graph-guard-less?
  [left : (& BuildPackageGraphGuard)]
  [right : (& BuildPackageGraphGuard)])
  (:cold) : bool
  (or
    (< left.identity.device right.identity.device)
    (and
      (= left.identity.device right.identity.device)
      (< left.identity.file right.identity.file))))

(defenum BuildPackageGraphLocks
  (Empty)
  (Held fs.FsFileLock (Box BuildPackageGraphLocks)))

(define (build-package-graph-release-guards
  [locks : BuildPackageGraphLocks]
  [status : i64])
  (:cold) : i64
  (match locks
    [(Empty) status]
    [(Held lock rest)
      (let
        [result : i64
          (match (fs.file-lock-release lock)
            [(OkIoUnit) status]
            [(ErrIoUnit error)
              (events.report-error
                (str_cat.str-cat
                  "build: unlock package graph: "
                  (io.error-message error)))
              1])]
        (build-package-graph-release-guards (deref rest) result))]))

(defenum ResultBuildPackageGraphLocks
  (:must-use)
  (Ok BuildPackageGraphLocks)
  (Err i64 io.IoError))

;; Lock in physical directory order, since two graphs may name the same
;; library through different aliases. Within a graph the workers still emit
;; in parallel and use their per-attempt artifact guards.
(define (build-package-graph-acquire-guards
  [nodes : (& nodes BuildPackageGraphNodeVec)]
  [root-library : (& nodes str)]
  [profile : (& pkg_profile.PackageProfile)])
  (:cold) : ResultBuildPackageGraphLocks
  (let
    [count : i64 (build-package-graph-node-vec-len nodes)]
    [total : i64
      (if (string.eq root-library "")
        count
        (+ count 1))]
    [guards : (__tl_dyn-array BuildPackageGraphGuard)
      (__tl_make-array BuildPackageGraphGuard total)]
    [order : (__tl_dyn-array i64) (__tl_make-array i64 total)]
    [locks : BuildPackageGraphLocks (Empty)]
    (for [index (iterator.range 0 total)]
      (let
        [path : (& nodes str)
          (if (= index count)
            root-library
            (& (array-ref nodes.slots index).manifest-path))]
        [guard
          (match (build-package-graph-guard path profile)
            [(Ok value) value]
            [(Err error) (return (Err index error))])]
        [slot : i64 index]
        (while (and
          (> slot 0)
          (build-package-graph-guard-less?
            (& guard)
            (& (array-ref guards (array-ref order (- slot 1))))))
          (set! (array-ref order slot) (array-ref order (- slot 1)))
          (-= slot 1))
        (set! (array-ref order slot) index)
        (set! (array-ref guards index) guard)))
    (for [index (iterator.range 0 total)]
      (let
        [guard : (& guards BuildPackageGraphGuard)
          (& (array-ref guards (array-ref order index)))]
        (when
          (or
            (= index 0)
            (build-package-graph-guard-less?
              (& (array-ref guards (array-ref order (- index 1))))
              guard))
          (match (fs.file-lock-acquire (& guard.path))
            [(ErrFsFileLock error)
              (build-package-graph-release-guards locks 1)
              (return (Err (array-ref order index) error))]
            [(OkFsFileLock lock) (set! locks (Held lock (box locks)))]))))
    (Ok locks)))

(define (build-package-graph-locks-error
  [index : i64]
  [error : io.IoError]
  [nodes : (& nodes BuildPackageGraphNodeVec)]
  [root-path : (& nodes str)]
  [root-name : (& nodes str)]
  [profile : (& pkg_profile.PackageProfile)]
  [target : be_state.CompilerBackendTarget])
  (:cold) : i64
  (let
    [root? : bool (= index (build-package-graph-node-vec-len nodes))]
    [path : (& nodes str)
      (if root?
        root-path
        (& (array-ref nodes.slots index).manifest-path))]
    [name : (& nodes str)
      (if root?
        root-name
        (& (array-ref nodes.slots index).manifest.name))]
    [output : String
      (build-package-output-dir-profile
        (load.compiler-load-dirname path)
        name
        (pkg_profile.clone-package-profile profile))]
    (events.report-error
      (if (=
        (fs.file-kind-status (& (fs.dirname (& output))))
        fs.fs-file-kind-directory-code)
        (str_cat.str-cat "build: lock package graph: " (io.error-message error))
        (str_cat.str-cat
          "build: failed to create package output directory "
          output)))
    (build-package-finish-job!
      name
      path
      (& (build_run_core.source-tool-target-name target))
      (&
        (pkg_profile.package-profile-name
          (pkg_profile.clone-package-profile profile)))
      1)))

(define (build-package-emit-with-handoff
  [handoff : (&mut BuildPackageRunHandoff)]
  [manifest-path : String]
  [manifest : load.CompilerPkgManifest]
  [graph-options : cli_option.CliCompileOptions]
  [resolved : load.ResolvedCompilerConfig]
  [producer-identity : String]
  [announce : bool])
  (:cold) : i64
  (let
    [normalized-path : String
      (build-package-normalize-manifest-path manifest-path)]
    [target : be_state.CompilerBackendTarget
      (build_run_core.source-tool-backend-target resolved.values.target)]
    [tools : native_tools.SourceToolBindings
      (native_tools.bindings
        (& graph-options.paths.native-tools)
        resolved.values.target)]
    [sysroot-error : String
      (tli_cli.tli-build-sysroot-error
        (& graph-options.paths.sysroot)
        resolved.values.target)]
    (unless
      (build_run_core.source-tool-validate-package-target-cfg
        (& normalized-path)
        (& resolved.values))
      (return 1))
    (unless
      (string.eq sysroot-error "")
      (events.report-error sysroot-error)
      (return 1))
    (let
      [why : String (native_tools.selection-problem (& tools))]
      (unless (string.eq (& why) "") (events.report-error why) (return 1)))
    (unless
      (build-package-kind-lib? (load.clone-compiler-pkg-kind (& manifest.kind)))
      (tli_cli.tli-sysroot-settle-archive!
        (&mut graph-options.paths.sysroot)
        (& resolved.values)))
    ;; The graph holds the root's test-validation view. Production emission,
    ;; catalogs, and link inputs later narrow it to the normal view.
    (match (build-package-resolve-graph
      (&mut graph-options.paths)
      (string.copy (& normalized-path))
      (& manifest)
      (package_dep_core.PackageDepContext.TestContext)
      (target_cfg.clone-compiler-target-cfg (& resolved.values.target))
      true)
      [(Err failure)
        (build-package-print-failure failure)
        1]
      [(Ok rman graph)
        (load.compiler-command-session-finish
          (build-package-graph-session
            (&mut graph-options)
            (& normalized-path)
            (& rman)
            (& graph.order))
          (build-package-emit-resolved-graph
            handoff
            (& tools)
            normalized-path
            rman
            graph.order
            (& graph-options)
            resolved
            target
            producer-identity
            announce))])))

(define (build-package-emit
  [manifest-path : String]
  [manifest : load.CompilerPkgManifest]
  [graph-options : cli_option.CliCompileOptions]
  [resolved : load.ResolvedCompilerConfig]
  [producer-identity : String]
  [announce : bool])
  (:cold) : i64
  (with
    ([handoff
        (build-package-run-handoff-new false)
        drop-build-package-run-handoff])
    (build-package-emit-with-handoff
      (&mut handoff)
      manifest-path
      manifest
      graph-options
      resolved
      producer-identity
      announce)))

;: Build a root executable package and hand off the exact move-only selected
;: `#7616` `VerifiedSupportGeneration` to `run` (never via conventional views).
(define (build-package-emit-for-run
  [manifest-path : String]
  [manifest : load.CompilerPkgManifest]
  [graph-options : cli_option.CliCompileOptions]
  [resolved : load.ResolvedCompilerConfig]
  [producer-identity : String]
  [announce : bool])
  (:cold) : BuildPackageRunResult
  (with
    ([handoff
        (build-package-run-handoff-new true)
        drop-build-package-run-handoff])
    (let
      [status : i64
        (build-package-emit-with-handoff
          (&mut handoff)
          manifest-path
          manifest
          graph-options
          resolved
          producer-identity
          announce)]
      (build-package-run-handoff-take! (&mut handoff) status))))

(define (build-package-emit-resolved-graph
  [handoff : (&mut BuildPackageRunHandoff)]
  [tools : (& native_tools.SourceToolBindings)]
  [normalized-path : String]
  [resolved-manifest : load.CompilerPkgManifest]
  [nodes : BuildPackageGraphNodeVec]
  [graph-options : (& cli_option.CliCompileOptions)]
  [resolved : load.ResolvedCompilerConfig]
  [target : be_state.CompilerBackendTarget]
  [producer-identity : String]
  [announce : bool]) : i64
  (match (build-package-graph-acquire-guards
    (& nodes)
    (&
      (if (build-package-kind-lib? resolved-manifest.kind)
        (string.copy (& normalized-path))
        ""))
    (& resolved.values.profile))
    [(Err index error)
      (build-package-graph-locks-error
        index
        error
        (& nodes)
        (& normalized-path)
        (& resolved-manifest.name)
        (& resolved.values.profile)
        target)]
    [(Ok locks)
      (let
        [status : i64
          (build-package-dependency-catalog-finish
            (build-package-emit-guarded-graph
              handoff
              tools
              normalized-path
              resolved-manifest
              nodes
              graph-options
              resolved
              target
              producer-identity
              announce))]
        (build-package-graph-release-guards locks status))]))

(define (build-package-emit-guarded-graph
  [handoff : (&mut BuildPackageRunHandoff)]
  [tools : (& native_tools.SourceToolBindings)]
  [normalized-path : String]
  [resolved-manifest : load.CompilerPkgManifest]
  [nodes : BuildPackageGraphNodeVec]
  [graph-options : (& cli_option.CliCompileOptions)]
  [resolved : load.ResolvedCompilerConfig]
  [target : be_state.CompilerBackendTarget]
  [producer-identity : String]
  [announce : bool]) : i64
  (let
    [selected (pa.empty)]
    [dep-status : i64
      (build-package-emit-graph-nodes
        (&mut selected)
        tools
        (& nodes)
        graph-options
        (string.copy (& producer-identity))
        announce
        true)]
    (unless (= dep-status 0) (return dep-status))
    (match (build-package-validate-graph-checkouts-from (& nodes))
      [(Err failure)
        (build-package-print-failure failure)
        1]
      [(Ok _)
        (match (build-package-graph-link-inputs
          graph-options.paths.force-dependency-source
          (& (Selected (& selected)))
          (& nodes)
          (pkg_profile.clone-package-profile (& resolved.values.profile))
          target)
          [(Err failure)
            (build-package-print-failure failure)
            1]
          [(Ok dep-link-inputs)
            (let
              [manifest-dir : String
                (load.compiler-load-dirname (& normalized-path))]
              [production-deps : load.CompilerPkgDeps
                (build_run_core.source-tool-package-deps-view
                  (& resolved-manifest.deps)
                  (package_dep_core.PackageDepContext.NormalContext)
                  (target_cfg.clone-compiler-target-cfg
                    (& resolved.values.target)))]
              ;; The root artifact publishes the root package's configured
              ;; lint, with the root-only CLI controls.
              [artifact : BuildPackageNodeConfig
                (build-package-lint-config
                  (& resolved-manifest)
                  (& normalized-path)
                  resolved
                  (& graph-options.paths)
                  true)]
              [validation : BuildPackageValidation
                (ValidateRoot
                  (load.clone-compiler-pkg-deps (& resolved-manifest.deps)))]
              (build-package-emit-one-mode-with-handoff
                handoff
                (&mut selected)
                tools
                normalized-path
                resolved-manifest
                artifact
                graph-options
                dep-link-inputs
                (build-package-graph-catalog-deps
                  (& nodes)
                  manifest-dir
                  (load.compiler-pkg-deps-list production-deps))
                producer-identity
                announce
                false
                validation))])])))

(define (build-main-from [idx : i64] [producer-identity : String])
  (:cold) : i64
  (match (build-config-from idx (cli_option.cli-argv-count))
    [(Ok (Source)) (build-source-direct-from idx (cli_option.cli-argv-count))]
    [(Ok (Package manifest-path has-manifest options))
      (match (load.compiler-load-select-manifest-path
        manifest-path
        has-manifest)
        [(CompilerLoadNoPath)
          (build_run_core.source-tool-report-package-diagnostic
            (load.compiler-load-missing-package-manifest-diagnostic
              "could not find typelisp.pkg from '.' or any parent directory"))
          1]
        [(CompilerLoadSomePath path)
          (match (build-load-manifest (string.copy (& path)))
            [(Err failure)
              (build-package-print-failure failure)
              1]
            [(Ok manifest)
              (let
                [resolved : load.ResolvedCompilerConfig
                  (load.compiler-pkg-resolve-root-config
                    (& manifest.settings)
                    (& (load.compiler-load-dirname (& path)))
                    (& options))]
                [graph-options : cli_option.CliCompileOptions
                  (build-package-graph-options (& manifest) options)]
                (build-package-emit
                  path
                  manifest
                  graph-options
                  resolved
                  producer-identity
                  true))])])]
    [(Err message)
      (events.report-error message)
      1]))

(define (build-args-contain-manifest? [idx : i64] [count : i64])
  (:cold) : bool
  (if (>= idx count)
    false
    (if (string.eq (cli_option.cli-argv idx) "--manifest-path")
      true
      (build-args-contain-manifest? (+ idx 1) count))))

(define (build-message-cli-options)
  (:cold) : String
  (str_cat.str-cat
    (build_run_core.build-package-cli-options)
    " "
    (build_run_core.build-link-cli-options)
    " --direct --deps-only"))

;; Whether the arguments name a source file: the first argument that is neither
;; a build option, an option value, nor another flag.
(define (build-args-have-source? [idx : i64] [count : i64])
  (:cold) : bool
  (let
    [specs : String
      (str_cat.str-cat
        (build_run_core.build-package-cli-options)
        " "
        (build_run_core.build-link-cli-options)
        " --link-explain <file>")]
    [i : i64 idx]
    [found : bool false]
    (while (and (not found) (< i count))
      (let
        [current : String (cli_option.cli-argv i)]
        (match (cli_option.cli-option-lookup (& specs) (& current))
          [(Found _ arity) (+= i (+ arity 1))]
          [(None)
            (if (cli_option.cli-flag? (& current))
              (+= i 1)
              (set! found true))])))
    found))

(define (build-cli-config-from [idx : i64] [count : i64])
  (:cold) : ResultBuildCliConfig
  (let
    [args : cli_option.CliArgs
      (cli_option.cli-args
        "build"
        (str_cat.str-cat
          "--cfg <name> --stdlib-root <dir> --max-errors <n> --comptime-fuel <n> --target <target> --opt-level <0|1|2|s> -Os
           --debug|-g|--backtrace -o <exe> --backend-mode <mode>
           --manifest-path <file> --profile --release --locked --update-lock "
          (tli_cli.tli-sysroot-cli-options)
          " "
          (build_run_core.build-link-cli-options)
          " --link-explain <file>")
        idx
        count)]
    [source : String ""]
    [has-source : bool false]
    [output : String ""]
    [has-output : bool false]
    [link-inputs : build_run_core.SourceToolNativeLink
      (build_run_core.source-tool-link-inputs-empty)]
    [options : cli_option.CliCompileOptions (cli_option.cli-compile-options)]
    (while (cli_option.cli-args-next! (&mut args))
      (cond
        [(tli_cli.tli-sysroot-option! (&mut options.paths.sysroot) (&mut args))
          unit]
        [(cli_option.cli-compile-option! (&mut options) (&mut args)) unit]
        [(cli_option.cli-toolchain-profile-option! (&mut options) (&mut args))
          unit]
        [(string.eq args.name "-o")
          (if has-output
            (cli_option.cli-args-fail!
              (&mut args)
              "build: -o was provided more than once")
            (begin
              (set! output (cli_option.cli-args-value (& args)))
              (set! has-output true)))]
        [(build_run_core.build-link-option! (&mut link-inputs) (& args)) unit]
        [(string.eq args.name "--manifest-path")
          (cli_option.cli-args-fail!
            (&mut args)
            "build: cannot combine a source file with --manifest-path")]
        ;; Package-only options.
        [(> (string.string-length args.name) 0)
          (let
            [message : String
              (string.concat3-borrowed
                "build: "
                (& args.name)
                " is only valid for package builds")]
            (cli_option.cli-args-fail! (&mut args) message))]
        [(cli_option.cli-flag? args.arg)
          (cli_option.cli-args-fail-arg! (&mut args) "build: unknown flag ")]
        [has-source
          (cli_option.cli-args-fail!
            (&mut args)
            "build: accepts only one source file")]
        [else
          (set! source (string.copy (& args.arg)))
          (set! has-source true)]))
    (cli_option.cli-option-validate-target-cfg! (&mut args) (& options) true)
    (compiler_driver_core.compiler-driver-use-error-limit!
      options.paths.max-errors)
    (compiler_driver_core.compiler-driver-use-comptime-fuel!
      options.paths.comptime-fuel)
    (cond
      [args.failed (Err args.error)]
      [has-source
        (let
          [resolved : load.ResolvedCompilerConfig
            (load.compiler-resolve-source-config (& options))]
          [why : String
            (native_tools.resolve!
              (&mut options.paths.native-tools)
              (target_cfg.clone-compiler-target-cfg (& resolved.values.target)))]
          (set! options.paths.debug-info resolved.values.debug)
          (if (string.eq (& why) "")
            (Ok
              (Config
                source
                resolved
                output
                has-output
                link-inputs
                options.paths))
            (Err why)))]
      [has-output (Err "build: -o requires a source file argument")]
      [else (Err "build: expected source path")])))

;; Build a source file directly. Manifest builds go through the package parser
;; (`build-main-from`) so `typelisp build` discovers `typelisp.pkg` from the
;; working tree.
(define (build-source-direct-from [idx : i64] [count : i64])
  (:cold) : i64
  (match (build-cli-config-from idx count)
    [(Ok config)
      (match config
        [(Config source resolved output has-output link-inputs paths)
          (load.compiler-command-session-finish
            (load.compiler-command-session-enter (& paths))
            (build-doctest-build-source
              source
              output
              has-output
              resolved
              (& paths)
              link-inputs))])]
    [(Err message)
      (events.report-error message)
      1]))

(define (build-direct-from
  [start : i64]
  [count : i64]
  [producer-identity : String])
  (:cold) : i64
  (if (or
    (build-args-contain-manifest? start count)
    (not (build-args-have-source? start count)))
    (build-main-from start producer-identity)
    (build-source-direct-from start count)))

(define (build-package-deps-only-emit
  [manifest-path : String]
  [options : cli_option.CliCompileOptions]
  [producer-identity : String])
  (:cold) : i64
  (match (build-load-manifest (string.copy (& manifest-path)))
    [(Err failure)
      (build-package-print-failure failure)
      1]
    [(Ok manifest)
      (let
        [resolved : load.ResolvedCompilerConfig
          (load.compiler-pkg-resolve-root-config
            (& manifest.settings)
            (& (load.compiler-load-dirname (& manifest-path)))
            (& options))]
        [_validated : unit
          (unless
            (build_run_core.source-tool-validate-package-target-cfg
              (& manifest-path)
              (& resolved.values))
            (return 1))]
        [graph-options : cli_option.CliCompileOptions
          (build-package-graph-options (& manifest) options)]
        [tools : native_tools.SourceToolBindings
          (native_tools.bindings
            (& graph-options.paths.native-tools)
            (target_cfg.clone-compiler-target-cfg (& graph-options.target)))]
        (build-package-deps-only-emit-resolved
          manifest-path
          manifest
          graph-options
          (& tools)
          (package_dep_core.PackageDepContext.NormalContext)
          producer-identity))]))

(define (build-package-deps-only-emit-resolved
  [manifest-path : String]
  [manifest : load.CompilerPkgManifest]
  [graph-options : cli_option.CliCompileOptions]
  [tools : (& native_tools.SourceToolBindings)]
  [context : package_dep_core.PackageDepContext]
  [producer-identity : String]) : i64
  (let
    [sysroot-error : String
      (tli_cli.tli-build-sysroot-error
        (& graph-options.paths.sysroot)
        graph-options.target)]
    [target : be_state.CompilerBackendTarget
      (build_run_core.source-tool-backend-target graph-options.target)]
    [normalized-path : String
      (build-package-normalize-manifest-path manifest-path)]
    (unless
      (string.eq sysroot-error "")
      (events.report-error sysroot-error)
      (return 1))
    (match (& tools.selection)
      [(native_tools.ProfileRejected _ why)
        (events.report-error (string.copy why))
        (return 1)]
      [_ unit])
    (match (build-package-resolve-graph
      (&mut graph-options.paths)
      (string.copy (& normalized-path))
      (& manifest)
      context
      (target_cfg.clone-compiler-target-cfg (& graph-options.target))
      true)
      [(Err failure)
        (build-package-print-failure failure)
        1]
      [(Ok rman graph)
        (load.compiler-command-session-finish
          (build-package-graph-session
            (&mut graph-options)
            (& normalized-path)
            (& rman)
            (& graph.order))
          (build-package-deps-only-emit-guarded
            tools
            graph.order
            graph-options
            target
            producer-identity))])))

(define (build-package-deps-only-emit-guarded
  [tools : (& native_tools.SourceToolBindings)]
  [nodes : BuildPackageGraphNodeVec]
  [graph-options : (& cli_option.CliCompileOptions)]
  [target : be_state.CompilerBackendTarget]
  [producer-identity : String])
  (:cold) : i64
  (match (build-package-graph-acquire-guards
    (& nodes)
    ""
    (& graph-options.profile))
    [(Err index error)
      (build-package-graph-locks-error
        index
        error
        (& nodes)
        ""
        ""
        (& graph-options.profile)
        target)]
    [(Ok locks)
      (let
        [status : i64
          (if (build-package-target-is-host? target)
            ;; Dependency builds for `lint`, `check`, `test` and `run`
            ;; publish no artifact lint.
            (build-package-emit-graph-nodes
              (&mut (pa.empty))
              tools
              (& nodes)
              graph-options
              producer-identity
              false
              false)
            (build-package-emit-graph-nodes-serial-mode
              (&mut (pa.empty))
              tools
              (& nodes)
              graph-options
              producer-identity
              false
              true
              false))]
        (build-package-graph-release-guards locks status))]))

(define (build-package-deps-worker-run-from
  [idx : i64]
  [count : i64]
  [producer : String]) : i64
  (match (build-package-worker-config-from idx count)
    [(Err message)
      (events.report-error message)
      1]
    [(Ok config)
      (load.compiler-command-session-finish
        (load.compiler-command-session-enter-with-manifests
          (& config.graph-options.paths)
          (load.compiler-package-manifest-input-array
            (& config.inputs)
            (& config.manifest-path)
            (& config.manifest)))
        (build-package-deps-only-emit-resolved
          config.manifest-path
          config.manifest
          config.graph-options
          (& config.tools)
          config.dependency-context
          producer))]))

(define (build-package-deps-only-run-from
  [idx : i64]
  [count : i64]
  [producer-identity : String])
  (:cold) : i64
  (match (build-config-from idx count)
    [(Err message)
      (events.report-error message)
      1]
    [(Ok config)
      (match config
        [(Package manifest-path has-manifest options)
          (match (load.compiler-load-select-manifest-path
            manifest-path
            has-manifest)
            [(CompilerLoadNoPath)
              (build_run_core.source-tool-report-package-diagnostic
                (load.compiler-load-missing-package-manifest-diagnostic
                  "could not find typelisp.pkg from '.' or any parent directory"))
              1]
            [(CompilerLoadSomePath path)
              (build-package-deps-only-emit path options producer-identity)])]
        [(Source)
          (events.report-error "build: --deps-only requires a package manifest")
          1])]))

;; Run the `build` command over arguments starting at `start` (the index of the
;; first argument after any subcommand name). `--direct` remains accepted as a
;; compatibility no-op; the bare form also builds in-process.
(define (build-run-from
  [start : i64]
  [count : i64]
  [producer-identity : String])
  (:cold) : i64
  (cond
    [(and
        (> count start)
        (string.eq (cli_option.cli-argv start) "--package-worker"))
      (build-package-worker-run-from (+ start 1) count producer-identity)]
    [(and
        (> count start)
        (string.eq (cli_option.cli-argv start) "--package-doctest-worker"))
      (build-package-doctest-worker-run-from (+ start 1) count)]
    [(and
        (> count start)
        (string.eq (cli_option.cli-argv start) "--package-deps-worker"))
      (build-package-deps-worker-run-from (+ start 1) count producer-identity)]
    [(and (> count start) (string.eq (cli_option.cli-argv start) "--deps-only"))
      (build-package-deps-only-run-from (+ start 1) count producer-identity)]
    [(and (> count start) (string.eq (cli_option.cli-argv start) "--direct"))
      (build-direct-from (+ start 1) count producer-identity)]
    [else (build-direct-from start count producer-identity)]))