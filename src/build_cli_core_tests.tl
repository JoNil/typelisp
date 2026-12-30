(import native_tool_config_core as native_tools)
(import cli_option_core as cli_option)
(import compiler_target_cfg_core as target_cfg)
(import compiler_assemble_linux_x64 as linux_asm)
(import package_profile_core as pkg_profile)

;; build_cli_core_tests.tl - White-box tests for package builds: paths and
;; artifact status, assembly, preflight, the package graph and
;; scheduler, TLCI callables, rollback and commit, and worker arguments.
(import compiler_backend_state as be_state)
(import stdlib.iterator)
(cfg test (import stdlib.fs))
(cfg test (import git_checkout_inventory_core as inventory))
(cfg test (import git_checkout_inventory_tests as inventory_tests))
(cfg test (import git_object_core as git))
(cfg test (import package_cache_core as cache))
(cfg test (import doc_test))
(cfg
  test
  (import (vector.vector doc_test.DocTestExample core) as doc_example_vec))
(cfg test (import (vector.vector doc_test.DocTestError core) as doc_error_vec))
(cfg test (import test_cli_core))
(cfg test (import stdlib.byte_buf))
(import stdlib.io)
(import stdlib.process)
(cfg test (import stdlib.process_runtime))
(import stdlib.string)
(cfg test (import stdlib.str_cat_runtime as str_cat))
(import stdlib.hashmap)
(import stdlib.vector)
(cfg test (import compiler_builtin_ids as cbi))
(import (hashmap.hashmap String i64) as build_string_i64_map)
(import (vector.vector String) as cli_svec)
(import build_run_core)
(import native_link_facts as nlf)
(import build_run_core_tests as build_run_tests)
(cfg test (import cli_event_core as events))
(cfg test (import compiler_ast_types as ast))
(import compiler_load as load)
(cfg test (import compiler_intern as ci))
(cfg test (import compiler_lower as lower))
(import compiler_diagnostic)
(import package_lock_core)
(import package_dep_core)
(import (vector.vector package_lock_core.PackageLockEntry core) as package_lock_entry_vec)
(cfg test (import compiler_parse_core))
(cfg test (import sym_i64_env))
(cfg test (import tlci_core as tlci))
(cfg test (import compiler_tlci_native_producer))
(import build_cli_core as build)
(cfg test (import package_archive as pa))
(cfg test (import linker_input_file as link_file))
(cfg test (import build_package_generation as pg))
(cfg test (import build_package_generation_tests as pgt))
(cfg test (import build_artifact_generation as gen))
(cfg test (import native_link_classify as link_classify))
(cfg test (import native_link_manifest_types as native_types))
(cfg test (import external_link_plan_windows as win_plan))
(cfg test (import compiler_build_identity as producer))
(cfg test (import stdlib.test))

(cfg
  test
  ;; Serial fixture/tool boundary: freeze the parsed source owners before the
  ;; pure producer call. Production package builds pass their driver owners.
  (define (build-package-test-source-context) : compiler_tlci_native_producer.TlciNativeSourceContext
    (compiler_tlci_native_producer.tlci-native-source-context-new
      (ast.ast-node-pool-context-capture-active)
      (ci.intern-compat-state-capture-active))))

(test
  build-package-profile-opt-level-smoke
  (unless
    (and
      (= (pkg_profile.package-profile-opt-level (& (Release))) 2)
      (= (pkg_profile.package-profile-opt-level (& (Dev))) 0)
      (=
        (pkg_profile.package-profile-opt-level
          (& (pkg_profile.package-default-profile)))
        0))
    (io.panic "build package profile opt-level smoke failed")))

(test
  build-package-path-layout-smoke
  (unless
    (and
      (string.eq
        (build.build-package-output-dir-profile "root/app" "pkg" (Release))
        "root/app/target/release")
      (string.eq
        (build.build-package-asm-path-profile "root/app" "pkg" (Dev))
        "root/app/target/dev/pkg.s")
      (string.eq
        (build.build-package-bin-path-profile
          "root/app"
          "pkg"
          (Release)
          (Windows))
        "root/app/target/release/pkg.exe")
      (string.eq
        (build.build-package-lib-path-profile
          "root/app"
          "pkg"
          (Release)
          (Linux))
        "root/app/target/release/libpkg.a")
      (string.eq
        (build.build-package-tlci-path-profile "root/app" "pkg" (Dev))
        "root/app/target/dev/pkg.tlci")
      (string.eq
        (build.build-package-host-tlci-artifact-path
          (build.build-package-artifact-paths
            "root/app"
            "pkg"
            (CompilerPkgKindBin)
            (Dev)
            (Windows)))
        ""))
    (io.panic "build package path layout smoke failed")))

(test
  build-package-worker-request-equality
  (let
    [request (pg.field "source" "a.tl")]
    [resolved (pg.field "path" "one/a.tl")]
    [policy (pg.field "lint" "deny")]
    [expected (build.build-package-worker-request (& request) (& policy))]
    [changed (pg.field "source" "b.tl")]
    [lib (pg.empty-library)]
    (set! lib.meta.opt "0")
    (set! lib.meta.debug "0")
    (set! lib.request (string.copy (& request)))
    (set! lib.resolved (string.copy (& resolved)))
    (set!
      lib.lint
      (str_cat.str-cat (string.copy (& policy)) (pg.field "outcome" "clean")))
    (unless
      (and
        (string.eq
          (& expected)
          (& (build.build-package-worker-request (& lib.request) (& policy))))
        (not
          (string.eq
            (& expected)
            (& (build.build-package-worker-request (& changed) (& policy)))))
        (not
          (string.eq
            (& expected)
            (& (build.build-package-worker-request (& request) ""))))
        (not
          (build.build-package-selected?
            (& (pg.empty-library))
            (& request)
            (& resolved)
            0
            false
            true
            ""))
        (build.build-package-selected?
          (& lib)
          (& request)
          (& resolved)
          0
          false
          true
          (& policy))
        (not
          (build.build-package-selected?
            (& lib)
            (& request)
            (& resolved)
            2
            false
            true
            (& policy)))
        (not
          (build.build-package-selected?
            (& lib)
            (& request)
            (& resolved)
            0
            true
            true
            (& policy)))
        (not
          (build.build-package-selected?
            (& lib)
            (& changed)
            (& resolved)
            0
            false
            true
            (& policy)))
        (not
          (build.build-package-selected?
            (& lib)
            (& request)
            (& (pg.field "path" "two/a.tl"))
            0
            false
            true
            (& policy)))
        (not
          (build.build-package-selected?
            (& lib)
            (& request)
            (& resolved)
            0
            false
            false
            (& policy)))
        (not
          (build.build-package-selected?
            (& lib)
            (& request)
            (& resolved)
            0
            false
            true
            (& (pg.field "lint" "warn")))))
      (io.panic "worker request or selected inputs differ"))
    (set! lib.lint "")
    (when
      (build.build-package-selected?
        (& lib)
        (& request)
        (& resolved)
        0
        false
        true
        (& policy))
      (io.panic "worker accepted an unlinted selection"))))

(test
  build-package-final-assembly-invalid-fixups
  (let
    [fixtures
      (array
        ".text\n.rva target\n"
        ".text\n.long missing_a-missing_b\n"
        ".text\n.p2align -1\n")]
    (for [text (& fixtures)]
      (match (linux_asm.assemble-linux-x64 text)
        [(Err _) unit]
        [(Ok _) (io.panic "invalid package assembly was serialized")]))))

(cfg
  test
  (test
    build-package-runtime-source-identity
    (let
      [first
        (build.build-package-runtime-compilation-transcript
          (CompilerPkgKindBin)
          Linux
          (Dev)
          Avx2
          2
          true
          "producer"
          "source 1:a\n")]
      [second
        (build.build-package-runtime-compilation-transcript
          (CompilerPkgKindBin)
          Linux
          (Dev)
          Avx2
          2
          true
          "producer"
          "source 1:b\n")]
      (unless
        (and
          (string.is-string-prefix-at
            (& first)
            "typelisp-package-runtime-inputs-v5\n"
            0)
          (string.contains (& first) "source 1:a\n")
          (string.contains (& second) "source 1:b\n")
          (not (string.eq (& first) (& second))))
        (io.panic
          "package source identity did not distinguish the runtime inputs")))))

(cfg
  test
  (test
    build-package-runtime-assembly-identity
    (let
      [elf
        (build.build-package-runtime-compilation-transcript
          (CompilerPkgKindBin)
          Linux
          (Dev)
          Scalar
          0
          false
          "producer"
          "")]
      [coff
        (build.build-package-runtime-compilation-transcript
          (CompilerPkgKindLib)
          Windows
          (Release)
          Avx512
          2
          true
          "producer"
          "")]
      (unless
        (and
          (string.contains (& elf) "assembler 21:typelisp-linux-x86_64\n")
          (string.contains (& coff) "assembler 23:typelisp-windows-x86_64\n"))
        (io.panic "package runtime inputs lost the assembler identity")))))

(cfg
  test
  (test
    build-package-runtime-compilation-identity-table
    (for [index (iterator.range 0 64)]
      (let
        [windows? : bool (= (% index 2) 1)]
        [lib? : bool (= (% (/ index 2) 2) 1)]
        [debug? : bool (= (% (/ index 4) 2) 1)]
        [mode-index : i64 (% (/ index 8) 4)]
        [release? : bool (= (% (/ index 32) 2) 1)]
        [mode : be_state.CompilerBackendMode
          (cond
            [(= mode-index 0) Scalar]
            [(= mode-index 1) Sse2]
            [(= mode-index 2) Avx2]
            [else Avx512])]
        [transcript
          (build.build-package-runtime-compilation-transcript
            (if lib?
              (CompilerPkgKindLib)
              (CompilerPkgKindBin))
            (if windows?
              Windows
              Linux)
            (if release?
              (Release)
              (Dev))
            mode
            2
            debug?
            "producer"
            "")]
        (unless
          (and
            (string.contains
              (& transcript)
              (if windows?
                "target 14:windows-x86_64"
                "target 12:linux-x86_64"))
            (string.contains
              (& transcript)
              (if lib?
                "kind 3:lib"
                "kind 3:bin"))
            (string.contains
              (& transcript)
              (if debug?
                "debug 4:true"
                "debug 5:false"))
            (string.contains
              (& transcript)
              (if release?
                "profile 7:release"
                "profile 3:dev"))
            (string.contains
              (& transcript)
              (cond
                [(= mode-index 0) "backend 6:scalar"]
                [(= mode-index 1) "backend 4:sse2"]
                [(= mode-index 2) "backend 4:avx2"]
                [else "backend 6:avx512"])))
          (io.panic "package runtime inputs lost compilation settings"))))))

(define (build-package-graph-node-tlci-path
  [node : build.BuildPackageGraphNode]
  [profile : pkg_profile.PackageProfile]) : String
  (let
    [manifest-path : String node.manifest-path]
    [manifest : load.CompilerPkgManifest node.manifest]
    [manifest-dir : String (load.compiler-load-dirname manifest-path)]
    (build.build-package-tlci-path-profile manifest-dir manifest.name profile)))

(define (build-package-graph-tlci-paths
  [nodes : (& build.BuildPackageGraphNodeVec)]
  [profile : pkg_profile.PackageProfile]) : process.ProcessStringList
  (let
    [count : i64 (build.build-package-graph-node-vec-len nodes)]
    [paths : process.ProcessStringList (process.args-empty)]
    (for [index (iterator.range 0 count)]
      (set!
        paths
        (process.args-append
          paths
          (process.args-single
            (build-package-graph-node-tlci-path
              (build.build-package-graph-node-vec-at nodes index)
              profile)))))
    paths))

(define (build-package-graph-test-manifest [name : String]) : load.CompilerPkgManifest
  (load.CompilerPkgManifest
    name
    "0.1.0"
    (CompilerPkgKindLib)
    "src/lib.tl"
    (load.compiler-pkg-deps-empty)
    (load.compiler-pkg-link-empty)
    (load.compiler-pkg-settings-empty)
    ""
    ""
    ""
    (load.compiler-pkg-unread-lock)))

(define (build-package-graph-test-manifest-with-deps
  [name : String]
  [deps : load.CompilerPkgDepList]) : load.CompilerPkgManifest
  (load.CompilerPkgManifest
    name
    "0.1.0"
    (CompilerPkgKindLib)
    "src/lib.tl"
    (load.compiler-pkg-deps-from-list deps)
    (load.compiler-pkg-link-empty)
    (load.compiler-pkg-settings-empty)
    ""
    ""
    ""
    (load.compiler-pkg-unread-lock)))

(define (build-package-graph-test-node [manifest-path : String] [name : String]) : build.BuildPackageGraphNode
  (build.BuildPackageGraphNode
    manifest-path
    (build-package-graph-test-manifest name)
    (Local)
    true))

(define (build-package-graph-test-link-arg-target
  [node : (& build.BuildPackageGraphNode)]
  [target : be_state.CompilerBackendTarget]) : process.ProcessStringList
  (process.args-single
    (build.build-package-runtime-artifact-path
      (& (build.build-package-graph-node-artifact-paths node (Release) target)))))

;; The dependency archives of `nodes`' link inputs for `target`.
(define (build-package-graph-test-archives
  [nodes : (& build.BuildPackageGraphNodeVec)]
  [target : be_state.CompilerBackendTarget]) : process.ProcessStringList
  (match (build.build-package-graph-link-inputs
    false
    (& (build.Report))
    nodes
    (Release)
    target)
    [(Ok inputs)
      (build_run_tests.source-tool-link-test-values
        (Linux)
        (& inputs)
        (nlf.NativeLinkKind.Archive))]
    [(Err _) (process.args-single "error")]))

(cfg
  test
  (define (build-package-graph-artifact-paths-smoke-ok?) : bool
    (let
      [bin-manifest : load.CompilerPkgManifest
        (load.CompilerPkgManifest
          "app"
          "0.1.0"
          (CompilerPkgKindBin)
          "src/main.tl"
          (load.compiler-pkg-deps-empty)
          (load.compiler-pkg-link-empty)
          (load.compiler-pkg-settings-empty)
          ""
          ""
          ""
          (load.compiler-pkg-unread-lock))]
      [bin-node : build.BuildPackageGraphNode
        (build.BuildPackageGraphNode
          "root/app/typelisp.pkg"
          bin-manifest
          (Local)
          true)]
      [dep-node : build.BuildPackageGraphNode
        (build-package-graph-test-node "root/dep/typelisp.pkg" "dep")]
      [bin-artifacts : build.BuildPackageArtifactPaths
        (build.build-package-graph-node-artifact-paths
          (& bin-node)
          (Dev)
          (Windows))]
      [dep-artifacts : build.BuildPackageArtifactPaths
        (build.build-package-graph-node-artifact-paths
          (& dep-node)
          (Release)
          (Linux))]
      (and
        (string.eq
          (build.build-package-runtime-artifact-path (& bin-artifacts))
          "root/app/target/dev/app.exe")
        (string.eq
          (build.build-package-host-tlci-artifact-path bin-artifacts)
          "")
        (string.eq
          (build.build-package-runtime-artifact-path (& dep-artifacts))
          "root/dep/target/release/deps/libdep.a")
        (string.eq
          (build.build-package-host-tlci-artifact-path dep-artifacts)
          "root/dep/target/release/dep.tlci")))))

(test
  build-package-graph-vector-smoke
  (unless
    (and
      (let
        [first : build.BuildPackageGraphNode
          (build-package-graph-test-node "root/first/typelisp.pkg" "first")]
        [second : build.BuildPackageGraphNode
          (build-package-graph-test-node "root/second/typelisp.pkg" "second")]
        [third : build.BuildPackageGraphNode
          (build-package-graph-test-node "root/third/typelisp.pkg" "third")]
        [expected : process.ProcessStringList
          (process.args-append
            (process.args-append
              (build-package-graph-test-link-arg-target third (Linux))
              (build-package-graph-test-link-arg-target second (Linux)))
            (build-package-graph-test-link-arg-target first (Linux)))]
        [expected-tlcis : process.ProcessStringList
          (process.args-cons
            "root/first/target/release/first.tlci"
            (process.args-cons
              "root/second/target/release/second.tlci"
              (process.args-single "root/third/target/release/third.tlci")))]
        [expected-windows : process.ProcessStringList
          (process.args-append
            (process.args-append
              (build-package-graph-test-link-arg-target third (Windows))
              (build-package-graph-test-link-arg-target second (Windows)))
            (build-package-graph-test-link-arg-target first (Windows)))]
        [nodes : build.BuildPackageGraphNodeVec
          (build.build-package-graph-node-vec-push
            (build.build-package-graph-node-vec-push
              (build.build-package-graph-node-vec-push
                (build.build-package-graph-node-vec-with-capacity 1)
                first)
              second)
            third)]
        [libs : process.ProcessStringList
          (build-package-graph-test-archives (& nodes) (Linux))]
        [windows-libs : process.ProcessStringList
          (build-package-graph-test-archives (& nodes) (Windows))]
        [tlcis : process.ProcessStringList
          (build-package-graph-tlci-paths (& nodes) (Release))]
        [catalog-deps : load.CompilerPkgDepList
          (build.build-package-graph-catalog-deps
            (& nodes)
            "root"
            (load.compiler-pkg-dep-list-empty))]
        [direct-catalog-deps : load.CompilerPkgDepList
          (load.compiler-pkg-dep-list-push
            (&
              (load.compiler-pkg-dep-list-push
                (& (load.compiler-pkg-dep-list-empty))
                (load.CompilerPkgDep
                  "first-a"
                  "first"
                  ""
                  false
                  (package_dep_core.package-dep-activation-default))))
            (load.CompilerPkgDep
              "first-b"
              "first/."
              ""
              false
              (package_dep_core.package-dep-activation-default)))]
        [merged-catalog-deps : load.CompilerPkgDepList
          (build.build-package-graph-catalog-deps
            (& nodes)
            "root"
            direct-catalog-deps)]
        (and
          (= (build.build-package-graph-node-vec-len nodes) 3)
          (string.eq
            (__tl-project-field
              (build.build-package-graph-node-vec-at nodes 0)
              manifest-path)
            "root/first/typelisp.pkg")
          (build_run_tests.source-tool-string-list-eq? libs expected)
          (build_run_tests.source-tool-string-list-eq?
            windows-libs
            expected-windows)
          (build_run_tests.source-tool-string-list-eq? tlcis expected-tlcis)
          (= (load.compiler-pkg-dep-list-count catalog-deps) 3)
          (string.eq
            (load.compiler-pkg-dep-list-at catalog-deps 0).alias
            "first")
          (load.compiler-load-absolute-path?
            (load.compiler-pkg-dep-list-at catalog-deps 0).path)
          (= (load.compiler-pkg-dep-list-count merged-catalog-deps) 4)
          (string.eq
            (load.compiler-pkg-dep-list-at merged-catalog-deps 0).alias
            "first-a")
          (string.eq
            (load.compiler-pkg-dep-list-at merged-catalog-deps 1).alias
            "first-b")
          (string.eq
            (load.compiler-pkg-dep-list-at merged-catalog-deps 2).alias
            "second")))
      (let
        [dep : load.CompilerPkgDep
          (load.CompilerPkgDep
            "dep"
            "../dep"
            ""
            false
            (package_dep_core.package-dep-activation-default))]
        [deps : load.CompilerPkgDepList
          (load.compiler-pkg-dep-list-push
            (& (load.compiler-pkg-dep-list-empty))
            dep)]
        [node : build.BuildPackageGraphNode
          (build.BuildPackageGraphNode
            "root/app/typelisp.pkg"
            (build-package-graph-test-manifest-with-deps "app" deps)
            (Local)
            true)]
        [nodes : build.BuildPackageGraphNodeVec
          (build.build-package-graph-node-vec-push
            (build.build-package-graph-node-vec-with-capacity 4)
            node)]
        [options : cli_option.CliCompileOptions
          (cli_option.cli-compile-options)]
        (set! options.target (target_cfg.CompilerTargetCfg.Linux))
        (set! options.opt-level 0)
        (match (build.build-package-schedule-pass
          (&mut (pa.empty))
          (& (native_tools.bindings (& (native_tools.capture ".")) Linux))
          (& nodes)
          (build_string_i64_map.with-capacity 4)
          (& (build_string_i64_map.with-capacity 4))
          (& options)
          false)
          [(Err _) false]
          [(Ok pass)
            (let
              [ok : bool
                (and
                  (build.build-package-graph-worker-list-empty?
                    (& pass.workers))
                  (not
                    (build.build-package-node-scheduled?
                      pass.scheduled
                      "root/app/typelisp.pkg")))]
              (build.cleanup-build-package-schedule-pass pass)
              ok)]))
      (let
        [dep : load.CompilerPkgDep
          (load.CompilerPkgDep
            "runtime"
            "../runtime"
            ""
            false
            (package_dep_core.package-dep-activation-default))]
        [deps : load.CompilerPkgDepList
          (load.compiler-pkg-dep-list-push
            (& (load.compiler-pkg-dep-list-empty))
            dep)]
        [graph-node : build.BuildPackageGraphNode
          (build.BuildPackageGraphNode
            "acquired/layer/typelisp.pkg"
            (build-package-graph-test-manifest-with-deps
              "layer"
              (load.clone-compiler-pkg-dep-list (& deps)))
            (Local)
            true)]
        [dup-node : build.BuildPackageGraphNode
          (build.BuildPackageGraphNode
            "other/layer/typelisp.pkg"
            (build-package-graph-test-manifest-with-deps "layer" deps)
            (Local)
            true)]
        [state : build.BuildPackageGraphState
          (build.build-package-graph-initial-state "root/typelisp.pkg")]
        (match (build.build-package-graph-add-node graph-node state)
          [(Err _) false]
          [(Ok next)
            (and
              (= (build.build-package-graph-node-vec-len (& next.order)) 1)
              (match (build.build-package-graph-add-node dup-node next)
                [(Err (PackageFailure diag))
                  (let
                    [msg
                      (compiler_diagnostic.compiler-diagnostic-message
                        (& (deref diag)))]
                    (and
                      (string.contains
                        (& msg)
                        "package `layer` is reached at two different sources")
                      (string.contains (& msg) "acquired/layer/typelisp.pkg")
                      (string.contains (& msg) "other/layer/typelisp.pkg")))]
                [_ false]))])))
    (io.panic "build package graph vector smoke failed")))

(cfg
  test
  (test
    build-package-graph-artifact-paths-smoke
    (unless
      (build-package-graph-artifact-paths-smoke-ok?)
      (io.panic "build package graph artifact paths smoke failed"))))

(cfg
  test
  (define (build-package-tlci-callable-smoke-ok?) : bool
    (let
      [first-classes : ast.AstSpmdParamClassList
        (ast.ast-spmd-param-class-list-new)]
      [second-classes : ast.AstSpmdParamClassList
        (ast.ast-spmd-param-class-list-new)]
      [specializations : ast.AstSpmdSpecializationList
        (ast.ast-spmd-specialization-list-new)]
      [helper-id : i64 (ci.intern-generated-canonical-name "helper")]
      [x-id : i64 (ci.intern-generated-canonical-name "x")]
      [scale-id : i64 (ci.intern-generated-canonical-name "scale")]
      (ast.ast-spmd-param-class-list-push (&mut first-classes) Varying)
      (ast.ast-spmd-param-class-list-push (&mut first-classes) Uniform)
      (ast.ast-spmd-param-class-list-push (&mut second-classes) Uniform)
      (ast.ast-spmd-param-class-list-push (&mut second-classes) Varying)
      (ast.ast-spmd-specialization-list-push
        (&mut specializations)
        (ast.AstSpmdSpecialization 8 (box first-classes) Varying 0))
      (ast.ast-spmd-specialization-list-push
        (&mut specializations)
        (ast.AstSpmdSpecialization 8 (box second-classes) Varying 1))
      (let
        [callable : tlci.TlciSpmdCallable
          (build.build-package-tlci-callable
            "pkg"
            "pkg"
            helper-id
            (&
              (ast.ast-param-cons
                (& (ast.ast-param-id x-id (I64) false))
                (&
                  (ast.ast-param-cons
                    (& (ast.ast-param-id scale-id (I64) false))
                    (& (ast.ast-param-list-new))))))
            (& (I64))
            specializations
            (Scalar))]
        [ordinary-metadata : tlci.TlciMetadata
          (build.build-package-tlci-metadata
            (& (build-package-graph-test-manifest "pkg"))
            (tlci.tlci-spmd-callables-empty))]
        [emitted : tlci.TlciSpmdSpecializations callable.specializations]
        (and
          (string.eq ordinary-metadata.version "v1")
          (= (tlci.tlci-spmd-callables-len ordinary-metadata.spmd-callables) 0)
          (string.eq callable.name "pkg/helper")
          (string.eq callable.signature "(-> i64 i64 i64)")
          (= (tlci.tlci-spmd-specializations-len emitted) 2)
          (let
            [item : tlci.TlciSpmdSpecialization
              (tlci.tlci-spmd-specializations-ref emitted 0)]
            [next : tlci.TlciSpmdSpecialization
              (tlci.tlci-spmd-specializations-ref emitted 1)]
            (and
              (string.eq item.abi "spmd-call-v2")
              (string.eq item.backend "scalar")
              (= item.lanes 1)
              (string.eq item.args "uv")
              (string.eq item.result "v")
              (= item.index-param 1)
              (string.eq
                item.symbol
                (be_state.compiler-backend-user-symbol-uncached
                  (ci.intern-str
                    (ci.intern-generated-canonical-name
                      (lower.lower-spmd-package-symbol
                        "pkg"
                        "pkg/helper"
                        "(-> i64 i64 i64)"
                        (I64)
                        Scalar
                        1
                        "uv"
                        "v"
                        1)))))
              (string.eq next.args "vu")
              (= next.index-param 0))))))))

(cfg
  test
  (define (build-package-tlci-scalar-collapse-smoke-ok?) : bool
    (let
      [first-classes : ast.AstSpmdParamClassList
        (ast.ast-spmd-param-class-list-new)]
      [second-classes : ast.AstSpmdParamClassList
        (ast.ast-spmd-param-class-list-new)]
      [specializations : ast.AstSpmdSpecializationList
        (ast.ast-spmd-specialization-list-new)]
      [helper-id : i64 (ci.intern-generated-canonical-name "helper")]
      [x-id : i64 (ci.intern-generated-canonical-name "x")]
      (ast.ast-spmd-param-class-list-push (&mut first-classes) Uniform)
      (ast.ast-spmd-param-class-list-push (&mut second-classes) Uniform)
      (ast.ast-spmd-specialization-list-push
        (&mut specializations)
        (ast.AstSpmdSpecialization 8 (box first-classes) Uniform -1))
      (ast.ast-spmd-specialization-list-push
        (&mut specializations)
        (ast.AstSpmdSpecialization 16 (box second-classes) Uniform -1))
      (let
        [callable : tlci.TlciSpmdCallable
          (build.build-package-tlci-callable
            "pkg"
            "pkg"
            helper-id
            (&
              (ast.ast-param-cons
                (& (ast.ast-param-id x-id (I64) false))
                (& (ast.ast-param-list-new))))
            (& (I64))
            specializations
            (Scalar))]
        [emitted : tlci.TlciSpmdSpecializations callable.specializations]
        (and
          (= (tlci.tlci-spmd-specializations-len emitted) 1)
          (let
            [item : tlci.TlciSpmdSpecialization
              (tlci.tlci-spmd-specializations-ref emitted 0)]
            (and
              (= item.lanes 1)
              (string.eq item.args "u")
              (string.eq item.result "u")
              (= item.index-param -1))))))))

(cfg
  test
  (test
    build-package-tlci-callable-smoke
    (unless
      (and
        (build-package-tlci-callable-smoke-ok?)
        (build-package-tlci-scalar-collapse-smoke-ok?))
      (io.panic "build package TLCI callable smoke failed"))))

(cfg
  test
  (define (build-package-tlci-macro-capture-smoke-ok?) : bool
    (let
      [source : String
        "(module z.macros)\n(defmacro (wrap [value : Expr]) : Expr `(identity ,value))\n(module dep.macros)\n(defmacro (foreign [value : Expr]) : Expr `(foreign ,value))\n(module a.macros)\n(defmacro (fold [items : Expr ...]) : bool (comptime.expr-list-fold-if items (comptime.expr-bool true) (comptime.expr-bool false) true))\n"]
      (match (compiler_parse_core.parse-ast-source (& source))
        [(Err _) false]
        [(Ok program)
          (match program
            [(Program decls-box)
              (let
                [decls : ast.AstDeclList (deref decls-box)]
                [paths : ast.AstDeclPathList (ast.ast-decl-path-list-new)]
                [sources : cli_svec.Vec (cli_svec.new)]
                [_add-source : unit
                  (cli_svec.push-ref! (&mut sources) "pkg/src/macros.tl")]
                ;; A bundled stdlib path is the stdlib's even if listed.
                [_add-stdlib : unit
                  (cli_svec.push-ref!
                    (&mut sources)
                    "<embedded-stdlib>:stdlib/macros.tl")]
                [owned-sources : build_string_i64_map.Map
                  (build.build-package-tlci-source-map (& sources))]
                [names : cli_svec.Vec (cli_svec.new)]
                [captures : compiler_tlci_native_producer.TlciNativeMacroCaptures
                  (compiler_tlci_native_producer.tlci-native-macro-captures-new)]
                (ast.ast-decl-path-list-push-with-owner-id
                  (&mut paths)
                  "pkg/src/macros.tl"
                  cbi.compiler-builtin-id-fix-empty)
                (ast.ast-decl-path-list-push-with-owner-id
                  (&mut paths)
                  "pkg/src/macros.tl"
                  cbi.compiler-builtin-id-fix-empty)
                (ast.ast-decl-path-list-push-with-owner-id
                  (&mut paths)
                  "dep/src/lib.tl"
                  cbi.compiler-builtin-id-fix-empty)
                (ast.ast-decl-path-list-push-with-owner-id
                  (&mut paths)
                  "dep/src/lib.tl"
                  cbi.compiler-builtin-id-fix-empty)
                (ast.ast-decl-path-list-push-with-owner-id
                  (&mut paths)
                  "pkg/src/macros.tl"
                  cbi.compiler-builtin-id-fix-empty)
                (ast.ast-decl-path-list-push-with-owner-id
                  (&mut paths)
                  "pkg/src/macros.tl"
                  cbi.compiler-builtin-id-fix-empty)
                (build.build-package-tlci-collect-macros-into!
                  (& (build-package-test-source-context))
                  (& decls)
                  (& paths)
                  -1
                  ""
                  "pkg"
                  ""
                  (& (cli_svec.new))
                  owned-sources
                  0
                  (&mut names)
                  (&mut captures))
                (let
                  [collector : build.BuildPackageTlciMacroCollector
                    (build.build-package-tlci-finish-macro-collector
                      (&mut names)
                      captures)]
                  [catalog : (__tl_dyn-array String) collector.names]
                  [_source : String
                    (compiler_tlci_native_producer.embedded-native-source
                      (& (build-package-test-source-context))
                      (& catalog)
                      (& collector.captures))]
                  (and
                    (build.build-package-tlci-source-owned?
                      (& owned-sources)
                      "pkg/./src/macros.tl")
                    (not
                      (build.build-package-tlci-source-owned?
                        (& owned-sources)
                        "<embedded-stdlib>:stdlib/macros.tl"))
                    (= (array-length catalog) 2)
                    (string.eq (array-ref catalog 0) "a.macros/fold")
                    (string.eq (array-ref catalog 1) "z.macros/wrap")
                    (= collector.captures.len 2)
                    (>=
                      (compiler_tlci_native_producer.tlci-native-macro-capture-slot
                        (& collector.captures)
                        "a.macros/fold")
                      0)
                    (>=
                      (compiler_tlci_native_producer.tlci-native-macro-capture-slot
                        (& collector.captures)
                        "z.macros/wrap")
                      0)
                    (<
                      (compiler_tlci_native_producer.tlci-native-macro-capture-slot
                        (& collector.captures)
                        "dep.macros/foreign")
                      0)
                    (=
                      (array-ref
                        compiler_tlci_native_producer.embedded-stdlib-tlci-native-report-count
                        0)
                      2))))])]))))

(cfg
  test
  (test
    build-package-tlci-macro-capture
    (unless
      (build-package-tlci-macro-capture-smoke-ok?)
      (io.panic "build package tlci macro capture smoke failed"))))

(cfg
  test
  (define (build-package-test-expect-ok
    [result : io.ResultIoUnit]
    [context : String]) : unit
    (match result
      [(OkIoUnit) unit]
      [(ErrIoUnit error)
        (io.panic (str_cat.str-cat context ": " (io.error-message error)))])))

(test
  build-package-worker-resolved-deps-args-smoke
  (unless
    (let
      [remote : load.CompilerPkgDep
        (load.CompilerPkgDep
          "remote"
          "target/typelisp/git-deps/remote"
          ""
          false
          (package_dep_core.package-dep-activation-default))]
      [local : load.CompilerPkgDep
        (load.CompilerPkgDep
          "local"
          "../local"
          ""
          false
          (package_dep_core.package-dep-activation-default))]
      [deps : load.CompilerPkgDepList
        (load.compiler-pkg-dep-list-push
          (&
            (load.compiler-pkg-dep-list-push
              (& (load.compiler-pkg-dep-list-empty))
              remote))
          local)]
      [actual : process.ProcessStringList
        (build_run_core.source-tool-worker-append-resolved-deps
          (process.args-empty)
          (& deps)
          0)]
      [expected0 : process.ProcessStringList
        (build_run_core.source-tool-args-append
          (process.args-empty)
          "--resolved-dep")]
      [expected1 : process.ProcessStringList
        (build_run_core.source-tool-args-append expected0 "remote")]
      [expected2 : process.ProcessStringList
        (build_run_core.source-tool-args-append
          (build_run_core.source-tool-args-append
            (build_run_core.source-tool-args-append
              (build_run_core.source-tool-args-append
                (build_run_core.source-tool-args-append
                  expected1
                  "target/typelisp/git-deps/remote")
                "normal")
              "all")
            "0")
          "")]
      [expected3 : process.ProcessStringList
        (build_run_core.source-tool-args-append expected2 "--resolved-dep")]
      [expected4 : process.ProcessStringList
        (build_run_core.source-tool-args-append expected3 "local")]
      [expected : process.ProcessStringList
        (build_run_core.source-tool-args-append
          (build_run_core.source-tool-args-append
            (build_run_core.source-tool-args-append
              (build_run_core.source-tool-args-append
                (build_run_core.source-tool-args-append expected4 "../local")
                "normal")
              "all")
            "0")
          "")]
      (build_run_tests.source-tool-string-list-eq? actual expected))
    (io.panic "build package worker resolved deps args smoke failed")))

(cfg
  test
  (define (build-package-worker-test-node [dir : (& str)]) : build.BuildPackageGraphNode
    (let
      [path (fs.path-join dir "typelisp.pkg")]
      [src (fs.path-join dir "src")]
      (build-package-test-expect-ok
        (fs.try-mkdir (& src))
        "create worker source directory")
      (pgt.write-text
        (& path)
        "(package (name \"second\") (version \"1\") (kind lib))")
      (pgt.write-text
        (& (fs.path-join (& src) "lib.tl"))
        "(define (answer) : i64 42)")
      (match (build.build-load-manifest (string.copy (& path)))
        [(Ok manifest) (build.BuildPackageGraphNode path manifest (Local) true)]
        [(Err failure) (io.panic (build.build-package-render-failure failure))]))))

(cfg
  (any compiler-surface-producer compiler-build-identity embedded-stdlib-tlci)
  (define (build-package-check-selected-archive [selected : (& pa.Selections)]) : unit
    (test.assert-i64-eq
      selected.items.len
      1
      "one archive across repeated admissions")
    (let
      [item (& (array-ref selected.items.slots 0))]
      [record (pg.record-path (& item.path))]
      [inputs
        (build_run_core.source-tool-link-inputs-add
          (build_run_core.source-tool-link-inputs-empty)
          (nlf.Archive)
          (& item.path)
          (nlf.DependencyArchive "second" "typelisp.pkg"))]
      (test.assert-true
        (io.file-exists? (string.copy (& item.path)))
        "conventional archive exists")
      (match (build_run_core.source-tool-check-archives (& inputs))
        [(Ok) (io.panic "accepted an unselected dependency archive")]
        [(Err _) unit])
      (pa.extend! (&mut inputs.facts.archives) selected)
      (match (build_run_core.source-tool-check-archives (& inputs))
        [(Ok) unit]
        [(Err message) (io.panic message)])
      ;; Materialize #7664 ordered archive snapshot, verify snapshot file lives
      ;; in a private .tl-snap-* dir while original inputs stay clean, and clean up.
      (let
        [snap-obj (fs.path-join (& (fs.dirname (& item.path))) "snap-test.o")]
        [orig-file (string.copy (& item.file))]
        (match (build_run_core.source-tool-materialize-archive-snapshot!
          (& (native_tools.empty-bindings))
          (Linux)
          (& snap-obj)
          (& inputs))
          [(Err why) (io.panic why)]
          [(Ok archive-snapshot exec-inputs)
            (let
              [snap-file
                (string.copy
                  (& (array-ref exec-inputs.facts.archives.items.slots 0).file))]
              [snap-dir (fs.dirname (& snap-file))]
              (test.assert-true
                (string.contains (& snap-file) ".tl-snap-")
                "external linker snapshot uses #7664 private scratch dir")
              (test.assert-true
                (io.file-exists? (string.copy (& snap-file)))
                "materialized snapshot archive exists while live")
              (test.assert-string-eq
                (& (array-ref inputs.facts.archives.items.slots 0).file)
                (& orig-file)
                "caller link inputs remain free of scratch snapshot paths")
              (test.assert-true
                (build_run_core.source-tool-close-archive-snapshot!
                  archive-snapshot)
                "external linker snapshot closes cleanly")
              (test.assert-false
                (io.file-exists? snap-dir)
                "external linker snapshot scratch dir removed on close"))]))
      (pgt.write-text (& record) "superseded")
      (match (build_run_core.source-tool-check-archives (& inputs))
        [(Ok) (io.panic "accepted a superseded generation")]
        [(Err _) unit])
      (pgt.write-text (& record) (& item.head))
      (let
        [other (pa.clone-archive item)]
        (set! other.head "another generation")
        (pa.add! (&mut inputs.facts.archives) other))
      (match (build_run_core.source-tool-check-archives (& inputs))
        [(Ok) (io.panic "accepted two different selections")]
        [(Err _) unit])
      (match (link_file.read-archive selected (& item.path) (- item.size 1))
        [(Limit) unit]
        [_ (io.panic "ignored remaining archive budget")])
      (match (link_file.read-archive selected (& item.path) item.size)
        [(Ok bytes)
          (byte_buf.bytes-set!
            (byte_buf.as-mut-bytes (&mut bytes))
            0
            (cast 0 : u8))
          (test.assert-true
            (io.result-unit-ok?
              (io.try-write-file (& item.file) (byte_buf.as-bytes (& bytes))))
            "replace archive with same-size bytes")]
        [_ (io.panic "could not read selected archive")])
      (match (link_file.read-archive selected (& item.path) item.size)
        [(Failure _) unit]
        [_ (io.panic "accepted changed archive bytes")])
      (test.assert-false
        (pg.verify-selected-archive? item)
        "same-size poisoned authoritative archive fails #7616 verification")
      (build-package-test-expect-ok
        (fs.try-remove-file (& item.file))
        "remove selected archive")
      (test.assert-false
        (pg.verify-selected-archive? item)
        "missing selected archive")
      (match (link_file.read-archive selected (& item.path) item.size)
        [(Failure _) unit]
        [_ (io.panic "fell back to conventional archive")]))))

(cfg
  (any compiler-surface-producer compiler-build-identity embedded-stdlib-tlci)
  (test
    build-package-worker-checks-scheduled-inputs
    (let
      [dir (pgt.temp-dir)]
      [node (build-package-worker-test-node (& dir))]
      [selected (pa.empty)]
      [options (cli_option.cli-compile-options)]
      (set! options.paths.sysroot.disabled true)
      (let
        [session (load.compiler-command-session-enter (& options.paths))]
        [expected
          (match (build.build-package-worker-witness
            (&mut selected)
            (& node)
            (& options)
            (build.build-package-worker-dependency (& node) (& options) false)
            "")
            [(Ok text) text]
            [(Err failure)
              (io.panic (build.build-package-render-failure failure))])]
        (test.assert-false
          (io.file-exists? (fs.path-join (& dir) "target"))
          "scheduling only reads")
        (test.assert-i64-eq
          (build.build-package-emit-one-job
            (&mut selected)
            (& (native_tools.empty-bindings))
            (string.copy (& node.manifest-path))
            (load.clone-compiler-pkg-manifest (& node.manifest))
            (build.build-package-worker-dependency (& node) (& options) false)
            (& options)
            (build_run_core.source-tool-link-inputs-empty)
            (load.compiler-pkg-dep-list-empty)
            (producer.compiler-build-producer-identity)
            false
            false
            (ValidateAcquired))
          0
          "build worker outputs")
        (let
          [view (fs.path-join (& dir) "target/dev/second.tli")]
          (build-package-test-expect-ok
            (fs.try-remove-file (& view))
            "remove conventional interface")
          (for [_ (iterator.range 0 2)]
            (match (build.build-package-worker-witness
              (&mut selected)
              (& node)
              (& options)
              (build.build-package-worker-dependency (& node) (& options) false)
              (& expected))
              [(Ok actual)
                (test.assert-string-eq
                  (& actual)
                  (& expected)
                  "same worker request")]
              [(Err failure)
                (io.panic (build.build-package-render-failure failure))])
            (test.assert-false
              (io.file-exists? (string.copy (& view)))
              "parent did not rebuild"))
          (pgt.write-text
            (& (fs.path-join (& dir) "src/lib.tl"))
            "(define (answer) : i64 43)")
          (let
            [swapped-selected (pa.empty)]
            (for [_ (iterator.range 0 2)]
              (match (build.build-package-worker-witness
                (&mut swapped-selected)
                (& node)
                (& options)
                (build.build-package-worker-dependency
                  (& node)
                  (& options)
                  false)
                (& expected))
                [(Ok _) (io.panic "accepted superseded worker request")]
                [(Err _) unit])
              (test.assert-i64-eq
                swapped-selected.items.len
                0
                "superseded witness must not admit stale archive")
              (test.assert-false
                (io.file-exists? (string.copy (& view)))
                "no parent publication")))
          ;; Restore original source and verify record-swap supersession
          ;; between worker exit and admission is rejected without admitting.
          (pgt.write-text
            (& (fs.path-join (& dir) "src/lib.tl"))
            "(define (answer) : i64 42)")
          (let
            [item (& (array-ref selected.items.slots 0))]
            [record (pg.record-path (& item.path))]
            [saved-head (string.copy (& item.head))]
            [swap-selected (pa.empty)]
            (pgt.write-text
              (& record)
              "typelisp package generation v2\nsuperseded\n")
            (match (build.build-package-worker-witness
              (&mut swap-selected)
              (& node)
              (& options)
              (build.build-package-worker-dependency (& node) (& options) false)
              (& expected))
              [(Ok _)
                (io.panic
                  "accepted record swapped between worker exit and admission")]
              [(Err _) unit])
            (test.assert-i64-eq
              swap-selected.items.len
              0
              "record-swap supersession must not admit stale archive")
            (pgt.write-text (& record) (& saved-head))))
        (build-package-check-selected-archive (& selected))
        (test.assert-i64-eq
          (load.compiler-command-session-finish session 0)
          0
          "finish worker session"))
      (pgt.remove-tree (& dir)))))

(cfg
  test
  (define (build-package-schedule-test-child-slot-state [slot : i64]) : i64
    ;; The registry retains an exited child until it is reaped. Inspect its
    ;; slot in this single-threaded test so a fast child cannot mask a leak.
    (unsafe
      (process_runtime.process-runtime-child-registry-ref
        process_runtime.process-runtime-child-registry-states
        slot))))

(cfg
  test
  (test
    build-package-worker-start-error-drains-started-child
    (build-package-test-expect-ok
      (fs.try-mkdir-if-missing "target")
      "create target directory")
    (build-package-test-expect-ok
      (fs.try-mkdir-if-missing "target/exp")
      "create experiment directory")
    (let
      [root : String
        (match (fs.try-create-temp-dir-in "target/exp" "package-worker-start")
          [(OkIoString path) path]
          [(ErrIoString error) (io.panic (io.error-message error))])]
      [artifact : String (fs.path-join (& root) "worker.done")]
      [command : process.ProcessCommand
        (cfg
          windows
          (process.command
            "C:\\Windows\\System32\\cmd.exe"
            (process.args-cons
              "/D"
              (process.args-cons
                "/C"
                (process.args-single "echo finished>worker.done"))))
          (process.command
            "/bin/sh"
            (process.args-cons
              "-c"
              (process.args-single "printf finished > worker.done"))))]
      [options : cli_option.CliCompileOptions (cli_option.cli-compile-options)]
      [nodes : build.BuildPackageGraphNodeVec
        (build.build-package-graph-node-vec-push
          (build.build-package-graph-node-vec-with-capacity 1)
          (build-package-worker-test-node (& root)))]
      ;; Reject worker two before spawning, independently of the host tools.
      (set! options.paths.executable "")
      (match (process.start
        (process.command-with-cwd command (string.copy (& root))))
        [(ErrProcessChild error) (io.panic (process.error-message error))]
        [(OkProcessChild child)
          (let
            [slot : i64
              (%
                (deref child.authority)
                process_runtime.process-runtime-child-registry-capacity)]
            [worker : build.BuildPackageGraphWorker
              (build.BuildPackageGraphWorker
                (build-package-graph-test-node "first/typelisp.pkg" "first")
                (cli_option.clone-cli-compile-options (& options))
                false
                "first"
                child)]
            (unless
              (= (build-package-schedule-test-child-slot-state slot) 1)
              (io.panic "package scheduler test expected an issued child"))
            (match (build.build-package-schedule-pass-with
              (&mut (pa.empty))
              (& (native_tools.empty-bindings))
              (& nodes)
              (build_string_i64_map.new)
              (& (build_string_i64_map.new))
              (& options)
              (More worker (box (Empty)))
              0
              1
              1
              false)
              [(Ok _)
                (io.panic "package scheduler accepted the invalid worker")]
              [(Err failure)
                (let
                  [message : String
                    (build.build-package-render-failure failure)]
                  (unless
                    (string.eq
                      message
                      "build: failed to start package dependency `second`: process: executable path is empty")
                    (io.panic message)))])
            (unless
              (= (build-package-schedule-test-child-slot-state slot) 0)
              (io.panic "package scheduler returned with an unreaped worker"))
            (match (io.try-read-file (& artifact))
              [(ErrIoBytes _)
                (io.panic
                  "package scheduler returned before the worker wrote its artifact")]
              [(OkIoBytes data)
                (unless
                  (string.eq
                    (string.trim
                      (&
                        (byte_buf.bytes-to-string (byte_buf.as-bytes (& data)))))
                    "finished")
                  (io.panic "package worker artifact was incomplete"))])
            (build-package-test-expect-ok
              (fs.try-remove-file (& artifact))
              "remove worker artifact")
            (pgt.remove-tree (& root))
            (test.assert-false
              (io.file-exists? (string.copy (& root)))
              "remove worker directory"))]))))

;; A `(link ...)` scope with at most one value per field ("" omits it).
(cfg
  test
  (define (build-package-graph-test-link-set
    [library : String]
    [search-path : String]
    [arg : String]) : load.CompilerPkgLinkSet
    (let
      [libraries : fs.FsStringVector (fs.string-vector-new)]
      [search-paths : fs.FsStringVector (fs.string-vector-new)]
      [args : fs.FsStringVector (fs.string-vector-new)]
      (if (> (string.string-length library) 0)
        (fs.string-vector-push! (&mut libraries) library)
        unit)
      (if (> (string.string-length search-path) 0)
        (fs.string-vector-push! (&mut search-paths) search-path)
        unit)
      (if (> (string.string-length arg) 0)
        (fs.string-vector-push! (&mut args) arg)
        unit)
      (load.CompilerPkgLinkSet libraries search-paths args))))

(cfg
  test
  (define (build-package-graph-test-link-node
    [manifest-path : String]
    [name : String]
    [link : load.CompilerPkgLink]
    [provenance : build.BuildPackageSourceProvenance]) : build.BuildPackageGraphNode
    (build.BuildPackageGraphNode
      manifest-path
      (load.CompilerPkgManifest
        name
        "0.1.0"
        (CompilerPkgKindLib)
        "src/lib.tl"
        (load.compiler-pkg-deps-empty)
        link
        (load.compiler-pkg-settings-empty)
        ""
        ""
        ""
        (load.compiler-pkg-unread-lock))
      provenance
      true)))

;; wa and wb each export `m` for every target, their own vendored library and
;; search path, and one raw argument.
(cfg
  test
  (define (build-package-graph-test-wrapper
    [dir : String]
    [name : String]
    [linux-library : String]
    [windows-library : String]) : build.BuildPackageGraphNode
    (build-package-graph-test-link-node
      (str_cat.str-cat dir "/typelisp.pkg")
      name
      (load.CompilerPkgLink
        (build-package-graph-test-link-set "m" "vendor" "-Wl,--as-needed")
        (build-package-graph-test-link-set linux-library "" "")
        (build-package-graph-test-link-set windows-library "" "")
        (fs.string-vector-new)
        (load.compiler-pkg-windows-manifest-unset))
      (Local))))

(cfg
  test
  (define (build-package-graph-test-link-inputs
    [nodes : (& build.BuildPackageGraphNodeVec)]
    [target : be_state.CompilerBackendTarget]) : build_run_core.SourceToolNativeLink
    (match (build.build-package-graph-link-inputs
      false
      (& (build.Report))
      nodes
      (Release)
      target)
      [(Ok inputs) inputs]
      [(Err _)
        (build_run_core.source-tool-link-inputs-add
          (build_run_core.source-tool-link-inputs-empty)
          (nlf.NativeLinkKind.Library)
          "error"
          (nlf.NativeLinkOrigin.Undeclared))])))

(cfg
  test
  (define (build-package-graph-test-link-error
    [node : build.BuildPackageGraphNode]) : String
    (match (build.build-package-graph-link-inputs
      false
      (& (build.Report))
      (&
        (build.build-package-graph-node-vec-push
          (build.build-package-graph-node-vec-with-capacity 1)
          node))
      (Release)
      (Linux))
      [(Ok _) ""]
      [(Err failure) (build.build-package-render-failure failure)])))

(cfg
  test
  (define (build-package-graph-test-fetched-wrapper
    [linux-search-path : String]) : build.BuildPackageGraphNode
    (build-package-graph-test-link-node
      (str_cat.str-cat (fs.current-dir) "/typelisp.pkg")
      "fetched"
      (load.CompilerPkgLink
        (build-package-graph-test-link-set "" "" "")
        (build-package-graph-test-link-set "" linux-search-path "")
        (build-package-graph-test-link-set "" "" "")
        (fs.string-vector-new)
        (load.compiler-pkg-windows-manifest-unset))
      (Fetched "fetched" (fs.current-dir) "" (events.CacheRemote "" false)))))

;; A direct dependency's `(link ...)` section reaches the binary's link (#6982):
;; archives, then libraries and search paths merged once across wrappers, raw
;; arguments kept per wrapper, the target's scope only, relative search paths
;; anchored at the declaring manifest, and every declaration's origin.
(test
  build-package-graph-link-propagation
  (let
    [nodes : build.BuildPackageGraphNodeVec
      (build.build-package-graph-node-vec-push
        (build.build-package-graph-node-vec-push
          (build.build-package-graph-node-vec-with-capacity 2)
          (build-package-graph-test-wrapper "root/wa" "wa" "a1" "a1win"))
        (build-package-graph-test-wrapper "root/wb" "wb" "b1" ""))]
    [linux : build_run_core.SourceToolNativeLink
      (build-package-graph-test-link-inputs (& nodes) (Linux))]
    [windows : build_run_core.SourceToolNativeLink
      (build-package-graph-test-link-inputs (& nodes) (Windows))]
    [origins : nlf.NativeLinkFacts (nlf.native-link-declared (& linux.facts))]
    [expected-libs : process.ProcessStringList
      (process.args-cons
        "m"
        (process.args-cons "b1" (process.args-single "a1")))]
    (unless
      (and
        (build_run_tests.source-tool-string-list-eq?
          (build_run_tests.source-tool-link-test-values
            (Linux)
            (& linux)
            (nlf.NativeLinkKind.Library))
          expected-libs)
        (build_run_tests.source-tool-string-list-eq?
          (build_run_tests.source-tool-link-test-values
            (Linux)
            (& linux)
            (nlf.NativeLinkKind.SearchPath))
          (process.args-cons
            "root/wb/vendor"
            (process.args-single "root/wa/vendor")))
        (build_run_tests.source-tool-string-list-eq?
          (build_run_tests.source-tool-link-test-values
            (Linux)
            (& linux)
            (nlf.NativeLinkKind.RawArg))
          (process.args-cons
            "-Wl,--as-needed"
            (process.args-single "-Wl,--as-needed")))
        (build_run_tests.source-tool-string-list-eq?
          (build_run_tests.source-tool-link-test-values
            (Linux)
            (& linux)
            (nlf.NativeLinkKind.Archive))
          (process.args-cons
            "root/wb/target/release/deps/libwb.a"
            (process.args-single "root/wa/target/release/deps/libwa.a")))
        (build_run_tests.source-tool-string-list-eq?
          (build_run_tests.source-tool-link-test-values
            (Windows)
            (& windows)
            (nlf.NativeLinkKind.Library))
          (process.args-cons "m" (process.args-single "a1win")))
        (= (nlf.native-link-facts-len (& origins)) 10)
        (string.eq
          (&
            (nlf.native-link-kind-name
              (& (deref (nlf.native-link-facts-ref (& origins) 0)).kind)))
          "archive")
        (string.eq
          (&
            (nlf.native-link-declared-by
              (nlf.native-link-facts-ref (& origins) 0)))
          "package `wb` (root/wb/typelisp.pkg)")
        (string.eq
          (& (deref (nlf.native-link-facts-ref (& origins) 4)).value)
          "b1")
        (string.eq
          (&
            (nlf.native-link-declared-by
              (nlf.native-link-facts-ref (& origins) 4)))
          "package `wb` (root/wb/typelisp.pkg) field `linux-libraries`")
        (string.eq
          (& (deref (nlf.native-link-facts-ref (& origins) 2)).value)
          "root/wb/vendor"))
      (io.panic "build: dependency link propagation smoke failed"))))

(cfg
  test
  (define (build-package-source-membership-test?
    [fixture : (& str)]
    [empty-blob : (& str)]) : bool
    (let
      [paths (cli_option.compiler-invocation-paths)]
      [root (fs.path-join (& paths.cwd) "source-fixture")]
      [id (inventory_tests.git-inventory-test-from-hex empty-blob)]
      [records
        (match (inventory.git-inventory-decode
          (& (inventory_tests.git-inventory-test-from-hex fixture)))
          [(Ok value) value]
          [(Err _) (return false)])]
      (cache.package-source-inputs-add!
        (&mut paths.fetched-sources)
        (& root)
        "unit"
        (& records))
      (let
        [state (load.compiler-load-session-state-new-with-paths true (& paths))]
        (and
          (match (load.compiler-load-session-state-fetched-source
            (& state)
            "source-fixture/dir/plain")
            [(Tracked blob)
              (string.eq (& blob) (& (array-ref records.entries 1).object-id))]
            [_ false])
          (match (load.compiler-load-session-state-fetched-source
            (& state)
            "source-fixture/run")
            [(Tracked blob)
              (string.eq (& blob) (& (array-ref records.entries 2).object-id))]
            [_ false])
          (match (load.compiler-load-session-state-fetched-source
            (& state)
            "source-fixture/dir")
            [(Untracked) true]
            [_ false])
          (match (load.compiler-load-session-state-fetched-source
            (& state)
            "source-fixture/Dir/plain")
            [(Untracked) true]
            [_ false])
          (match (load.compiler-load-session-state-fetched-source
            (& state)
            "source-fixture/target/example.tl")
            [(Untracked) true]
            [_ false])
          (match (load.compiler-load-session-state-fetched-source
            (& state)
            "source-fixture-other/src/lib.tl")
            [(OutsideCheckout) true]
            [_ false])
          (match (load.compiler-load-check-source-blob (& id) "unit" "")
            [(OkIoString _) true]
            [_ false])
          (match (load.compiler-load-check-source-blob (& id) "unit" "abc")
            [(ErrIoString _) true]
            [_ false]))))))

(test
  build-package-graph-fetched-source-membership
  (unless
    (and
      (build-package-source-membership-test?
        (& inventory_tests.git-inventory-sha1-mixed)
        "e69de29bb2d1d6434b8b29ae775ad8c2e48c5391")
      (build-package-source-membership-test?
        (& inventory_tests.git-inventory-sha256-mixed)
        "473a0f4c3be8a93681a267e3b1e9a7dcda1185436fe141f7749120a303721813"))
    (io.panic "fetched source membership mismatch")))

(test
  build-package-graph-authenticated-manifest
  (let
    [path "tests/spmd/package_callable/typelisp.pkg"]
    [id
      (inventory_tests.git-inventory-test-from-hex
        "5e9cfd53094a18bbaac268a12c8389a1a1e6c262")]
    (match (build.build-package-read-fetched-manifest (& path) (& id) "library")
      [(Ok manifest)
        (unless
          (and
            (string.eq (& manifest.name) "spmd_fixture")
            (cache.package-source-blob-matches? (& id) (& manifest.source-text)))
          (io.panic "graph did not retain the admitted manifest"))]
      [(Err _) (io.panic "committed fixture manifest was not admitted")])))

(cfg
  test
  (define (build-package-load-include-snapshot
    [importer : (& str)]
    [form : (& str)]) : load.ResultCompilerLoadWithPaths
    (load.compiler-load-source-with-paths
      importer
      form
      (sym_i64_env.sym-i64-empty))))

(cfg
  test
  (define (build-package-source-snapshot-check
    [path : (& str)]
    [importer : (& str)]
    [history-importer : (& str)]
    [dictionary : (& str)]) : i64
    (let
      [include-form
        "(define earlier : i64 1)\n  (include-str contents \"nested/../lib.tl\")\n"]
      [lzss-form "  (include-str-lzss contents \"lib.tl\")\n"]
      [admitted
        (match (load.compiler-load-try-read-optional-file-text path)
          [(OkIoString text) text]
          [(ErrIoString _) (return 1)])]
      (unless
        (and
          (match (doc_test.doc-test-discover-package-file path)
            [(Readable found) found]
            [(Unreadable) false])
          (match (doc_test.doc-test-extract-package-file-text
            (string.copy path))
            [(Extraction examples errors)
              (and
                (= (doc_example_vec.len (& examples)) 1)
                (= (doc_error_vec.len (& errors)) 0))]))
        (return 2))
      (match (build-package-load-include-snapshot importer (& include-form))
        [(Ok _ _ _ _) unit]
        [(Err _) (return 4)])
      (unless
        (match (test_cli_core.tltest-discover-inline-tests path)
          [(Readable found) found]
          [(Unreadable) false])
        (return 6))
      (unless
        (match (build-package-load-include-snapshot importer (& lzss-form))
          [(Ok _ _ _ _) true]
          [(Err _) false])
        (return 8))
      (unless
        (match (build-package-load-include-snapshot
          history-importer
          (& lzss-form))
          [(Ok _ _ _ _) false]
          [(Err boxed)
            (let
              [diag (& (__tl-box-place boxed))]
              (and
                (string.eq
                  (compiler_diagnostic.compiler-diagnostic-code-or-empty diag)
                  "E0302")
                (string.eq
                  (compiler_diagnostic.compiler-diagnostic-path diag)
                  history-importer)
                (= (compiler_diagnostic.compiler-diagnostic-col diag) 3)
                (string.contains (& diag.message) dictionary)))])
        (return 10))
      (io.write-file (string.copy dictionary) (byte_buf.str-as-bytes "abc"))
      (unless
        (match (build-package-load-include-snapshot
          history-importer
          (& lzss-form))
          [(Ok _ _ _ _) true]
          [(Err _) false])
        (return 7))
      (io.write-file
        (string.copy path)
        (byte_buf.str-as-bytes "(define (answer) : i64 43)\n"))
      (unless
        (and
          (match (test_cli_core.tltest-discover-inline-tests path)
            [(Unreadable) true]
            [_ false])
          (match (doc_test.doc-test-discover-package-file path)
            [(Unreadable) true]
            [_ false])
          (match (doc_test.doc-test-extract-package-file-text
            (string.copy path))
            [(Extraction examples errors)
              (and
                (= (doc_example_vec.len (& examples)) 0)
                (= (doc_error_vec.len (& errors)) 1))])
          (match (doc_test.doc-test-extract-source admitted)
            [(Extraction examples errors)
              (and
                (= (doc_example_vec.len (& examples)) 1)
                (= (doc_error_vec.len (& errors)) 0))]))
        (return 3))
      (match (build-package-load-include-snapshot importer (& include-form))
        [(Err boxed)
          (let
            [diag (& (__tl-box-place boxed))]
            (if (and
              (string.eq
                (compiler_diagnostic.compiler-diagnostic-code-or-empty diag)
                "E0302")
              (string.eq
                (compiler_diagnostic.compiler-diagnostic-path diag)
                importer)
              (= (compiler_diagnostic.compiler-diagnostic-line diag) 2)
              (= (compiler_diagnostic.compiler-diagnostic-col diag) 3)
              (string.eq
                (& diag.message)
                (str_cat.str-cat
                  "compiler-load: cannot read include-str nested/../lib.tl from "
                  (string.copy importer)
                  " (resolved "
                  (string.copy path)
                  ")")))
              0
              5))]
        [_ 5]))))

(test
  build-package-source-snapshot
  (let
    [paths (cli_option.compiler-invocation-paths)]
    [relative-root "target/exp/c91-6973-doctest-snapshot"]
    [root (fs.path-join (& paths.cwd) relative-root)]
    [path (fs.path-normalize (& (fs.path-join (& root) "lib.tl")))]
    [importer
      (fs.path-normalize (& (fs.path-join (& root) "include-entry.tl")))]
    [history-importer
      (fs.path-normalize (& (fs.path-join (& root) "with-history.tl")))]
    [dictionary
      (fs.path-normalize (& (fs.path-join (& root) "with-history.tlsd")))]
    [source
      ";# ```typelisp\n;# (define (main) : i64 42)\n;# ```\n(define (answer) : i64 42)\n(test snapshot-probe unit)\n"]
    [records
      (inventory.GitCheckoutInventory
        (git.GitObjectFormat.Sha1)
        ""
        ""
        (__tl_make-array
          (inventory.GitInventoryEntry
            (Regular)
            "lib.tl"
            (inventory_tests.git-inventory-test-from-hex
              "a520ca9bc74aca3ec850f7128f27ca3e449a362a")
            (string.string-length (& source)))
          (inventory.GitInventoryEntry
            (Regular)
            "with-history.tlsd"
            (inventory_tests.git-inventory-test-from-hex
              "f2ba8f84ab5c1bce84a7b441cb1959cfc7093b7f")
            3)))]
    (load.compiler-load-test-mkdir "target")
    (load.compiler-load-test-mkdir "target/exp")
    (load.compiler-load-test-mkdir relative-root)
    (match (fs.try-remove-file-if-exists (& dictionary))
      [(OkIoUnit) unit]
      [(ErrIoUnit _) (io.panic "could not clear the history fixture")])
    (io.write-file (string.copy (& path)) (byte_buf.str-as-bytes (& source)))
    (cache.package-source-inputs-add!
      (&mut paths.fetched-sources)
      (& root)
      "unit"
      (& records))
    (match (load.compiler-command-session-finish
      (load.compiler-command-session-enter (& paths))
      (build-package-source-snapshot-check
        (& path)
        (& importer)
        (& history-importer)
        (& dictionary)))
      [0 unit]
      [4 (io.panic "include could not load the admitted bytes")]
      [5 (io.panic "changed include lost its importer diagnostic")]
      [6 (io.panic "inline preflight did not find the admitted test marker")]
      [8 (io.panic "an untracked optional history should be empty")]
      [10 (io.panic "missing tracked history lost its include diagnostic")]
      [7 (io.panic "admitted history was not read")]
      [_
        (io.panic
          "fetched doctest discovery or extraction lost its source snapshot")])))

(cfg
  test
  (define (build-package-worker-proof-scale [count : i64]) : unit
    (let
      [paths (cli_option.compiler-invocation-paths)]
      [roots : cli_svec.Vec (cli_svec.new)]
      [graph-roots : cli_svec.Vec (cli_svec.new)]
      [total : i64 0]
      [records
        (match (inventory.git-inventory-decode
          (&
            (inventory_tests.git-inventory-test-from-hex
              (& inventory_tests.git-inventory-sha1-mixed))))
          [(Ok value) value]
          [(Err message) (io.panic message)])]
      (set!
        paths.cwd
        (fs.path-normalize
          (& (fs.path-join (& paths.cwd) "target/exp/c91-6973-worker-proofs"))))
      (for [i (iterator.range 0 count)]
        (let
          [root (fs.path-join (& paths.cwd) (& (string.int->string i)))]
          (cache.package-source-inputs-add!
            (&mut paths.fetched-sources)
            (& root)
            (& (string.int->string i))
            (& records))))
      (for [i (iterator.range 0 count)]
        (let
          [digest (string.int->string i)]
          [root (fs.path-join (& paths.cwd) (& digest))]
          [canonical-root
            (string.concat3-borrowed (& paths.cwd) "/" (& digest))]
          [manifest (fs.path-join (& root) "typelisp.pkg")]
          [args
            (build.build-package-worker-append-proofs
              (process.args-empty)
              (& paths)
              (& manifest)
              true
              (& roots)
              (& graph-roots))]
          (unless
            (and
              (= (process.args-count (& args)) 3)
              (string.eq
                (process.args-ref (& args) 0)
                "--worker-source-inventory")
              (string.eq (process.args-ref (& args) 1) canonical-root)
              (string.eq (process.args-ref (& args) 2) digest))
            (io.panic
              "independent worker did not carry its own proof exactly once"))
          (+= total (/ (process.args-count (& args)) 3))))
      (unless
        (= total count)
        (io.panic
          "independent worker proof count did not scale with the leaf count"))
      (cli_svec.push-ref! (&mut roots) "0/stdlib")
      (cli_svec.push-ref! (&mut graph-roots) "0/stdlib")
      (let
        [args
          (build.build-package-worker-append-proofs
            (process.args-empty)
            (& paths)
            "1/typelisp.pkg"
            true
            (& roots)
            (& graph-roots))]
        (unless
          (and
            (= (process.args-count (& args)) 6)
            (string.eq (process.args-ref (& args) 2) "0")
            (string.eq (process.args-ref (& args) 5) "1"))
          (io.panic "worker proof selection lost another admitted source root")))
      (let
        [args
          (build.build-package-worker-append-proofs
            (process.args-empty)
            (& paths)
            "1/typelisp.pkg"
            false
            (& roots)
            (& graph-roots))]
        (unless
          (= (process.args-count (& args)) (* count 3))
          (io.panic "graph worker did not carry the full admitted graph")))
      (let
        [checkout (fs.path-join (& paths.cwd) "0")]
        [other-manifest (fs.path-join (& paths.cwd) "1/typelisp.pkg")]
        [unnamed (fs.path-join (& checkout) "stdlib")]
        [local (fs.path-join (& paths.cwd) "local-stdlib")]
        [empty : cli_svec.Vec (cli_svec.new)]
        [local-roots : cli_svec.Vec (cli_svec.new)]
        (load.compiler-load-test-mkdir "target")
        (load.compiler-load-test-mkdir "target/exp")
        (load.compiler-load-test-mkdir (& paths.cwd))
        (load.compiler-load-test-mkdir (& checkout))
        (load.compiler-load-test-mkdir (& unnamed))
        (load.compiler-load-test-mkdir (& local))
        (set! paths.cwd checkout)
        (let
          [args
            (build.build-package-worker-append-proofs
              (process.args-empty)
              (& paths)
              (& other-manifest)
              true
              (& empty)
              (& empty))]
          (unless
            (and
              (= (process.args-count (& args)) 3)
              (string.eq (process.args-ref (& args) 2) "1"))
            (io.panic
              "worker carried a proof for the cwd's unnamed stdlib directory")))
        (cli_svec.push-ref! (&mut local-roots) "../local-stdlib")
        (let
          [args
            (build.build-package-worker-append-proofs
              (process.args-empty)
              (& paths)
              (& other-manifest)
              true
              (& empty)
              (& local-roots))]
          (unless
            (= (process.args-count (& args)) (* count 3))
            (io.panic "local stdlib scope did not retain the admitted graph")))))))

(test
  build-package-worker-source-proofs
  (build-package-worker-proof-scale 4)
  (build-package-worker-proof-scale 8)
  (build-package-worker-proof-scale 16))

(test
  build-package-graph-fetched-library-names
  (unless
    (and
      (build.build-package-native-library-name? "X11")
      (build.build-package-native-library-name? "kernel32")
      (build.build-package-native-library-name? "vendor_2-1.0")
      (build.build-package-native-library-name? "stdc++")
      (not (build.build-package-native-library-name? ""))
      (not (build.build-package-native-library-name? "vendor/sample"))
      (not (build.build-package-native-library-name? "vendor\\sample"))
      (not (build.build-package-native-library-name? ":sample"))
      (not (build.build-package-native-library-name? "-sample"))
      (not (build.build-package-native-library-name? "@sample")))
    (io.panic "fetched structured libraries require plain names")))

;; Fetched search paths must name committed checkout directories.
(test
  build-package-graph-link-fetched-confinement
  (let
    [escaping : String
      (build-package-graph-test-link-error
        (build-package-graph-test-fetched-wrapper "../outside"))]
    [missing : String
      (build-package-graph-test-link-error
        (build-package-graph-test-fetched-wrapper "no-such-vendor-dir"))]
    [absolute : String
      (build-package-graph-test-link-error
        (build-package-graph-test-fetched-wrapper "/usr/lib"))]
    [derived : String
      (build-package-graph-test-link-error
        (build-package-graph-test-fetched-wrapper "target/dev"))]
    (unless
      (and
        (string.contains
          (& escaping)
          "field `linux-search-paths` path `../outside` is not confined to locked checkout")
        (string.contains
          (& missing)
          "path `no-such-vendor-dir` is not confined")
        (string.contains (& absolute) "path `/usr/lib` is not confined")
        (string.contains
          (& derived)
          "path `target/dev` is outside the committed checkout inventory"))
      (io.panic "build: fetched dependency link confinement smoke failed"))))

(test
  build-package-fetched-subdir-link-confinement
  (let
    [root : String (fs.current-dir)]
    [escape-self-target : fs.FsStringVector (fs.string-vector-new)]
    [escape-other-target : fs.FsStringVector (fs.string-vector-new)]
    [subdir-target : fs.FsStringVector (fs.string-vector-new)]
    (fs.string-vector-push! (&mut escape-self-target) "../sublib/target")
    (fs.string-vector-push! (&mut escape-other-target) "../other/target")
    (fs.string-vector-push! (&mut subdir-target) "target/dev")
    (unless
      (and
        (match (build.build-package-fetched-search-paths
          (& root)
          "packages/sublib"
          "sublib"
          "search-paths"
          (& escape-self-target))
          [(Err failure)
            (string.contains
              (& (build.build-package-render-failure failure))
              "is not confined to locked checkout")]
          [(Ok _) false])
        (match (build.build-package-fetched-search-paths
          (& root)
          "packages/sublib"
          "sublib"
          "search-paths"
          (& escape-other-target))
          [(Err failure)
            (string.contains
              (& (build.build-package-render-failure failure))
              "is not confined to locked checkout")]
          [(Ok _) false])
        (match (build.build-package-fetched-search-paths
          (& root)
          "packages/sublib"
          "sublib"
          "search-paths"
          (& subdir-target))
          [(Err failure)
            (string.contains
              (& (build.build-package-render-failure failure))
              "is outside the committed checkout inventory")]
          [(Ok _) false]))
      (io.panic "build: fetched subdir link confinement test failed"))))

(test
  build-package-fetched-subdir-edge-cases
  ;; 1. Extern `(:link-search ...)` from a tracked checkout file outside `subdir`
  ;; (empty `member-local`) must be rejected even if the path would otherwise
  ;; normalize under `subdir`.
  (let
    [root : String (fs.current-dir)]
    [inputs : cache.PackageSourceInputs (cache.package-source-inputs-empty)]
    [empty-inv : inventory.GitCheckoutInventory
      (inventory.GitCheckoutInventory
        (Sha1)
        "0123456789abcdef0123456789abcdef01234567"
        "0123456789abcdef0123456789abcdef01234567"
        (__tl_make-array inventory.GitInventoryEntry 0))]
    [_
      (cache.package-source-inputs-add! (&mut inputs) (& root) "" (& empty-inv))]
    [items-arr : (__tl_dyn-array ast.AstExternLinkInput)
      (__tl_make-array ast.AstExternLinkInput 1)]
    [_
      (set!
        (array-ref items-arr 0)
        (ast.AstExternLinkInput
          (Search)
          "sublib/target"
          (ast.ast-source-span 1 1 1 1)
          true))]
    [items : ast.AstExternLinkInputList
      (ast.AstExternLinkInputList items-arr 1)]
    [extern-err : String
      (match (build.build-package-fetched-extern-links
        (& (array-ref inputs.indexes.slots 0))
        "packages/sublib"
        (& root)
        "sublib"
        "packages/helper.tl"
        "packages/helper.tl"
        "ext_sym"
        (& items))
        [(Err failure) (build.build-package-render-failure failure)]
        [(Ok _) ""])]
    ;; 2. `build-package-validate-fetched-checkout` must reject escaping or
    ;; absolute `manifest.entry` paths before joining with `subdir`.
    [prov : build.BuildPackageSourceProvenance
      (Fetched
        "other"
        (string.copy (& root))
        "packages/other"
        (events.CacheRemote "" false))]
    [escaping-manifest : load.CompilerPkgManifest
      (load.CompilerPkgManifest
        "other"
        "0.1.0"
        (CompilerPkgKindLib)
        "../mid/src/lib.tl"
        (load.compiler-pkg-deps-empty)
        (load.compiler-pkg-link-empty)
        (load.compiler-pkg-settings-empty)
        ""
        ""
        ""
        (load.compiler-pkg-unread-lock))]
    [abs-manifest : load.CompilerPkgManifest
      (load.CompilerPkgManifest
        "other"
        "0.1.0"
        (CompilerPkgKindLib)
        "/src/lib.tl"
        (load.compiler-pkg-deps-empty)
        (load.compiler-pkg-link-empty)
        (load.compiler-pkg-settings-empty)
        ""
        ""
        ""
        (load.compiler-pkg-unread-lock))]
    [escaping-err : String
      (match (build.build-package-validate-fetched-checkout
        (& prov)
        (& root)
        (& escaping-manifest)
        false)
        [(Err failure) (build.build-package-render-failure failure)]
        [(Ok _) ""])]
    [abs-err : String
      (match (build.build-package-validate-fetched-checkout
        (& prov)
        (& root)
        (& abs-manifest)
        false)
        [(Err failure) (build.build-package-render-failure failure)]
        [(Ok _) ""])]
    (unless
      (and
        (string.contains (& extern-err) "is not confined to locked checkout")
        (string.contains (& escaping-err) "is not confined to locked checkout")
        (string.contains (& abs-err) "is not confined to locked checkout"))
      (io.panic "build: fetched subdir edge-case confinement test failed"))))

;; Fetched dependencies may not pass raw linker arguments in any scope; local
;; ones still may (#11198).
(cfg
  test
  (define (build-package-graph-test-args-error
    [scope : i64]
    [provenance : build.BuildPackageSourceProvenance]) : String
    (build-package-graph-test-link-error
      (build-package-graph-test-link-node
        (str_cat.str-cat (fs.current-dir) "/typelisp.pkg")
        "fetched"
        (load.CompilerPkgLink
          (build-package-graph-test-link-set
            ""
            ""
            (if (= scope 0)
              "-o"
              ""))
          (build-package-graph-test-link-set
            ""
            ""
            (if (= scope 1)
              "-o"
              ""))
          (build-package-graph-test-link-set
            ""
            ""
            (if (= scope 2)
              "-o"
              ""))
          (fs.string-vector-new)
          (load.compiler-pkg-windows-manifest-unset))
        provenance))))

(test
  build-package-graph-link-fetched-args-rejected
  (let
    [all : String
      (build-package-graph-test-args-error
        0
        (Fetched "fetched" (fs.current-dir) "" (events.CacheRemote "" false)))]
    [linux : String
      (build-package-graph-test-args-error
        1
        (Fetched "fetched" (fs.current-dir) "" (events.CacheRemote "" false)))]
    [windows : String
      (build-package-graph-test-args-error
        2
        (Fetched "fetched" (fs.current-dir) "" (events.CacheRemote "" false)))]
    [local : String (build-package-graph-test-args-error 0 (Local))]
    [policy : String
      "; only the root package and local path dependencies may pass raw linker arguments"]
    (unless
      (and
        (string.contains (& all) "error[E0404]:")
        (string.contains
          (& all)
          (&
            (str_cat.str-cat
              "build: fetched dependency `fetched` declares raw linker arguments in `(link (args ...))`"
              (string.copy (& policy)))))
        (string.contains
          (& linux)
          "declares raw linker arguments in `(link (linux-args ...))`")
        (string.contains
          (& windows)
          "declares raw linker arguments in `(link (windows-args ...))`")
        (string.eq (& local) ""))
      (io.panic "build: fetched dependency raw link args were not rejected"))))

(cfg
  test
  (define (build-v5-test-sealed-tools
    [cwd : (& str)]
    [profile-id : (& str)]
    [gen-hex : (& str)]
    [linker-byte : u8]
    [flavor : win_plan.WindowsToolFlavor]
    [mode : native_tools.LinkMode]
    [dynamic? : bool]) : native_tools.SourceToolBindings
    (let
      [sha : (Array u8 32) (make-array u8 32)]
      (set! (array-ref sha 0) linker-byte)
      (native_tools.SourceToolBindings
        (process.command "" (process.args-empty))
        (process.command "" (process.args-empty))
        (string.copy cwd)
        (native_tools.SourceToolOrigins "" "" "")
        (native_tools.ProfileSealed
          (native_tools.SealedSelection
            (native_tools.SelectionSource
              (string.copy profile-id)
              "--toolchain-profile"
              (string.copy gen-hex)
              "")
            (__tl_make-array native_types.NativeRootBinding 0)
            (__tl_make-array native_types.ProfileFile 0)
            flavor
            (native_types.ExactContent
              (native_types.ContentIdentity (cast 1 : u32) sha))
            dynamic?
            true))
        mode))))

(cfg
  test
  (define (build-v5-test-link-with-archives
    [root-dir : (& str)]
    [a-path : (& str)]
    [b-path : (& str)]
    [extra-arg : (& str)]) : build_run_core.SourceToolNativeLink
    (let
      [inputs : build_run_core.SourceToolNativeLink
        (build_run_core.source-tool-link-inputs-empty)]
      [norm-root : String (fs.path-normalize root-dir)]
      [norm-a : String (fs.path-normalize a-path)]
      [norm-b : String
        (if (string.eq b-path "")
          ""
          (fs.path-normalize b-path))]
      [manifest : String
        (load.compiler-load-join-root-path (& norm-root) "typelisp.pkg")]
      (set! inputs.facts.root-package "v5_pkg")
      (set! inputs.facts.root-path (string.copy (& manifest)))
      (nlf.native-link-facts-add!
        (&mut inputs.facts)
        (nlf.NativeLinkKind.Archive)
        (& norm-a)
        (nlf.NativeLinkOrigin.DependencyArchive
          "dep_a"
          (load.compiler-load-join-root-path (& norm-root) "dep_a/typelisp.pkg")))
      (when
        (not (string.eq (& norm-b) ""))
        (nlf.native-link-facts-add!
          (&mut inputs.facts)
          (nlf.NativeLinkKind.Archive)
          (& norm-b)
          (nlf.NativeLinkOrigin.DependencyArchive
            "dep_b"
            (load.compiler-load-join-root-path
              (& norm-root)
              "dep_b/typelisp.pkg"))))
      (when
        (not (string.eq extra-arg ""))
        (nlf.native-link-facts-add!
          (&mut inputs.facts)
          (nlf.NativeLinkKind.RawArg)
          extra-arg
          (nlf.NativeLinkOrigin.Package
            "v5_pkg"
            manifest
            (nlf.NativeLinkPlatform.LinuxOnly)
            0)))
      inputs)))

(cfg
  test
  (define (build-v5-test-identity
    [tools : (& native_tools.SourceToolBindings)]
    [target : be_state.CompilerBackendTarget]
    [inputs : (& build_run_core.SourceToolNativeLink)]
    [debug? : bool]) : build.BuildPackageRuntimeV5Inputs
    (let
      [job : link_classify.ClassifiedLinkJob
        (build_run_core.source-tool-classify-link
          tools
          target
          inputs
          debug?
          true)]
      [base : String
        (build.build-package-runtime-compilation-transcript
          (CompilerPkgKindBin)
          (be_state.clone-compiler-backend-target (& target))
          (Dev)
          Sse2
          0
          debug?
          "producer-v5"
          "")]
      (match (build.build-package-v5-link-identity
        tools
        (& job)
        base
        (CompilerPkgKindBin)
        target
        inputs
        debug?
        (& (build_run_core.SourceToolDynamicLink.Other)))
        [(Ok value) value]
        [(Err message)
          (io.panic
            (str_cat.str-cat "v5 identity failed unexpectedly: " message))]))))

(test
  build-package-v5-relocation-and-cwd-invariant
  (let
    [root-a (pgt.temp-dir)]
    [root-b (pgt.temp-dir)]
    [dep-a1 (fs.path-join (& root-a) "dep_a")]
    [dep-b1 (fs.path-join (& root-b) "dep_a")]
    [arch-a (fs.path-join (& dep-a1) "libdep_a.a")]
    [arch-b (fs.path-join (& dep-b1) "libdep_a.a")]
    (test.assert-true (io.result-unit-ok? (fs.try-mkdir (& dep-a1))) "mkdir a")
    (test.assert-true (io.result-unit-ok? (fs.try-mkdir (& dep-b1))) "mkdir b")
    (pgt.write-text (& arch-a) "!<arch>\nsame-bytes-1234")
    (pgt.write-text (& arch-b) "!<arch>\nsame-bytes-1234")
    (let
      [tools-a (native_tools.empty-bindings)]
      [tools-b (native_tools.empty-bindings)]
      (set! tools-a.cwd (str_cat.str-cat (string.copy (& root-a)) "/cwd-one"))
      (set! tools-b.cwd (str_cat.str-cat (string.copy (& root-b)) "/cwd-two"))
      (let
        [in-a (build-v5-test-link-with-archives (& root-a) (& arch-a) "" "")]
        [in-b (build-v5-test-link-with-archives (& root-b) (& arch-b) "" "")]
        [v5-a (build-v5-test-identity (& tools-a) Linux (& in-a) false)]
        [v5-b (build-v5-test-identity (& tools-b) Linux (& in-b) false)]
        (test.assert-true
          (string.is-string-prefix-at
            (& v5-a.canonical)
            "typelisp-package-runtime-inputs-v5\n"
            0)
          "v5 magic header required")
        (test.assert-true
          (string.eq (& v5-a.canonical) (& v5-b.canonical))
          "relocation and cwd changes must keep canonical v5 identity identical")
        (test.assert-true
          (string.eq
            (& (gen.bytes-digest (byte_buf.str-as-bytes (& v5-a.canonical))))
            (& (gen.bytes-digest (byte_buf.str-as-bytes (& v5-b.canonical)))))
          "canonical v5 digest must be relocation invariant")
        (test.assert-true
          (and
            (not (string.contains (& v5-a.canonical) (& root-a)))
            (not
              (string.contains
                (& v5-a.canonical)
                (& (fs.path-normalize (& root-a)))))
            (not (string.contains (& v5-a.canonical) "cwd-one"))
            (not (string.contains (& v5-a.canonical) "working-directory"))
            (not (string.contains (& v5-a.canonical) "tool-path"))
            (not (string.contains (& v5-a.canonical) "tool-digest"))
            (not (string.contains (& v5-a.canonical) "command-env-sha256"))
            (not (string.contains (& v5-a.canonical) "link-file-path"))
            (not
              (string.contains
                (& v5-a.canonical)
                "typelisp-package-runtime-inputs-v4")))
          "v5 canonical identity must exclude host paths, cwd, argv/env, sampled digests, and v4")
        (test.assert-true
          (and
            (string.contains
              (& v5-a.canonical)
              "link-route 22:typelisp-static-elf-v1\n")
            (string.contains (& v5-a.canonical) "link-manifest-sha256 64:")
            (string.contains (& v5-a.canonical) "content-child ")
            (string.contains (& v5-a.canonical) "archive 23 ")
            (string.contains (& v5-a.canonical) " libdep_a.a\n"))
          "v5 canonical identity must contain route, manifest digest, and typed content child")
        (test.assert-true
          (and
            (string.contains (& v5-a.sidecar) "native-link 7:archive\n")
            (string.contains (& v5-a.sidecar) "native-link-declared-by "))
          "v5 sidecar must preserve native-link* declaration origins")
        (test.assert-true
          (string.eq
            (&
              (build.build-package-relative-source-path
                (& root-a)
                (& (fs.path-join (& root-a) "src/main.tl"))))
            "src/main.tl")
          "relative source path strips host root")))
    (pgt.remove-tree (& root-a))
    (pgt.remove-tree (& root-b))))

(test
  build-package-v5-invalidation-matrix
  (let
    [root (pgt.temp-dir)]
    [arch-a (fs.path-join (& root) "liba.a")]
    [arch-b (fs.path-join (& root) "libb.a")]
    [gen1 "1111111111111111111111111111111111111111111111111111111111111111"]
    [gen2 "2222222222222222222222222222222222222222222222222222222222222222"]
    (pgt.write-text (& arch-a) "!<arch>\narchive-AAAA")
    (pgt.write-text (& arch-b) "!<arch>\narchive-BBBB")
    (let
      [tools (native_tools.empty-bindings)]
      [in-ab
        (build-v5-test-link-with-archives (& root) (& arch-a) (& arch-b) "")]
      [in-ba
        (build-v5-test-link-with-archives (& root) (& arch-b) (& arch-a) "")]
      [in-free (build_run_core.source-tool-link-inputs-empty)]
      [v5-ab (build-v5-test-identity (& tools) Linux (& in-ab) false)]
      [v5-ba (build-v5-test-identity (& tools) Linux (& in-ba) false)]
      [v5-free (build-v5-test-identity (& tools) Linux (& in-free) false)]
      [v5-dbg (build-v5-test-identity (& tools) Linux (& in-free) true)]
      (test.assert-false
        (string.eq (& v5-ab.canonical) (& v5-ba.canonical))
        "event order swap must invalidate v5 identity")
      (test.assert-false
        (string.eq (& v5-free.canonical) (& v5-dbg.canonical))
        "debug toggle must invalidate v5 identity")
      (test.assert-true
        (string.contains
          (& v5-dbg.canonical)
          "typelisp-freestanding-linux-x86_64-dwarf-v1")
        "debug link must bind dwarf profile id")
      ;; Same-size mutation of an admitted archive must invalidate.
      (pgt.write-text (& arch-a) "!<arch>\narchive-AAAX")
      (let
        [v5-mut (build-v5-test-identity (& tools) Linux (& in-ab) false)]
        (test.assert-false
          (string.eq (& v5-ab.canonical) (& v5-mut.canonical))
          "same-size archive content mutation must invalidate v5 identity"))
      ;; Build-ID and hardening raw args must invalidate.
      (let
        [dyn-tools
          (build-v5-test-sealed-tools
            (& root)
            "host-gcc.dyn-nonpie"
            gen1
            (cast 1 : u8)
            (win_plan.MsvcLink)
            (native_tools.LinkModeAuto)
            true)]
        [in-bid1
          (build-v5-test-link-with-archives
            (& root)
            (& arch-a)
            ""
            "-Wl,--build-id=sha1")]
        [in-bid2
          (build-v5-test-link-with-archives
            (& root)
            (& arch-a)
            ""
            "-Wl,--build-id=sha256")]
        [in-relro
          (build-v5-test-link-with-archives
            (& root)
            (& arch-a)
            ""
            "-Wl,-z,relro")]
        [in-norelro
          (build-v5-test-link-with-archives
            (& root)
            (& arch-a)
            ""
            "-Wl,-z,norelro")]
        [v5-bid1 (build-v5-test-identity (& dyn-tools) Linux (& in-bid1) false)]
        [v5-bid2 (build-v5-test-identity (& dyn-tools) Linux (& in-bid2) false)]
        [v5-relro
          (build-v5-test-identity (& dyn-tools) Linux (& in-relro) false)]
        [v5-norelro
          (build-v5-test-identity (& dyn-tools) Linux (& in-norelro) false)]
        (test.assert-false
          (string.eq (& v5-bid1.canonical) (& v5-bid2.canonical))
          "build-ID change must invalidate v5 identity")
        (test.assert-false
          (string.eq (& v5-relro.canonical) (& v5-norelro.canonical))
          "hardening change must invalidate v5 identity"))
      ;; Sealed profile generation, linker SHA-256, and Windows flavor changes must invalidate.
      (let
        [ext-a
          (build-v5-test-sealed-tools
            (& root)
            "xwin.md.console"
            gen1
            (cast 10 : u8)
            (win_plan.MsvcLink)
            (native_tools.LinkModeExternal)
            false)]
        [ext-gen
          (build-v5-test-sealed-tools
            (& root)
            "xwin.md.console"
            gen2
            (cast 10 : u8)
            (win_plan.MsvcLink)
            (native_tools.LinkModeExternal)
            false)]
        [ext-tool
          (build-v5-test-sealed-tools
            (& root)
            "xwin.md.console"
            gen1
            (cast 11 : u8)
            (win_plan.MsvcLink)
            (native_tools.LinkModeExternal)
            false)]
        [ext-flavor
          (build-v5-test-sealed-tools
            (& root)
            "xwin.md.console"
            gen1
            (cast 10 : u8)
            (win_plan.LldLink)
            (native_tools.LinkModeExternal)
            false)]
        [win-in (build-v5-test-link-with-archives (& root) (& arch-a) "" "")]
        [v5-a (build-v5-test-identity (& ext-a) Windows (& win-in) false)]
        [v5-gen (build-v5-test-identity (& ext-gen) Windows (& win-in) false)]
        [v5-tool (build-v5-test-identity (& ext-tool) Windows (& win-in) false)]
        [v5-flavor
          (build-v5-test-identity (& ext-flavor) Windows (& win-in) false)]
        (test.assert-false
          (string.eq (& v5-a.canonical) (& v5-gen.canonical))
          "sealed profile generation change must invalidate v5 identity")
        (test.assert-false
          (string.eq (& v5-a.canonical) (& v5-tool.canonical))
          "sealed linker SHA-256 change must invalidate v5 identity")
        (test.assert-false
          (string.eq (& v5-a.canonical) (& v5-flavor.canonical))
          "sealed Windows tool flavor change must invalidate v5 identity")
        (test.assert-true
          (and
            (string.contains
              (& v5-a.canonical)
              "link-route 26:external-windows-sealed-v1\n")
            (string.contains (& v5-a.canonical) "link-tool-sha256 64:")
            (string.contains
              (& v5-a.canonical)
              "link-tool-flavor 9:msvc-link\n")
            (string.contains
              (& v5-flavor.canonical)
              "link-tool-flavor 8:lld-link\n"))
          "external sealed Windows route must record typed tool digest and flavor")))
    (pgt.remove-tree (& root))))

(cfg
  test
  (define (build-v5-test-remove-file [path : String]) : unit
    (match (fs.try-remove-file-if-exists (& path))
      [_ unit])))

(cfg
  test
  (define (build-v5-test-link-with-win-lib
    [root-dir : (& str)]
    [search-dir : (& str)]
    [lib-name : (& str)]) : build_run_core.SourceToolNativeLink
    (let
      [inputs : build_run_core.SourceToolNativeLink
        (build_run_core.source-tool-link-inputs-empty)]
      [norm-root : String (fs.path-normalize root-dir)]
      [manifest : String
        (load.compiler-load-join-root-path (& norm-root) "typelisp.pkg")]
      (set! inputs.facts.root-package "v5_pkg")
      (set! inputs.facts.root-path (string.copy (& manifest)))
      (when
        (not (string.eq search-dir ""))
        (let
          [norm-search : String (fs.path-normalize search-dir)]
          (nlf.native-link-facts-add!
            (&mut inputs.facts)
            (nlf.NativeLinkKind.SearchPath)
            (& norm-search)
            (nlf.NativeLinkOrigin.Package
              "v5_pkg"
              (string.copy (& manifest))
              (nlf.NativeLinkPlatform.WindowsOnly)
              0))))
      (nlf.native-link-facts-add!
        (&mut inputs.facts)
        (nlf.NativeLinkKind.Library)
        lib-name
        (nlf.NativeLinkOrigin.Package
          "v5_pkg"
          manifest
          (nlf.NativeLinkPlatform.WindowsOnly)
          0))
      inputs)))

(test
  build-package-v5-windows-pe-library-resolution
  (let
    [root-a (pgt.temp-dir)]
    [root-b (pgt.temp-dir)]
    [vendor-a (fs.path-join (& root-a) "vendor")]
    [vendor-b (fs.path-join (& root-b) "vendor")]
    [lib-name
      (str_cat.str-cat "v5_pe_cwd_test_" (string.int->string (fs.process-id)))]
    [lib-file (str_cat.str-cat (string.copy (& lib-name)) ".lib")]
    [vendor-lib-a (fs.path-join (& vendor-a) (& lib-file))]
    [vendor-lib-b (fs.path-join (& vendor-b) (& lib-file))]
    [cwd-lib (fs.path-join (& (fs.current-dir)) (& lib-file))]
    [gen1 "1111111111111111111111111111111111111111111111111111111111111111"]
    (test.assert-true
      (io.result-unit-ok? (fs.try-mkdir (& vendor-a)))
      "mkdir vendor a")
    (test.assert-true
      (io.result-unit-ok? (fs.try-mkdir (& vendor-b)))
      "mkdir vendor b")
    (pgt.write-text (& vendor-lib-a) "!<arch>\nvendor-lib-AAAA")
    (pgt.write-text (& vendor-lib-b) "!<arch>\nvendor-lib-AAAA")
    (with
      ([cwd-guard (string.copy (& cwd-lib)) build-v5-test-remove-file])
      (match (fs.try-remove-file-if-exists (& cwd-guard))
        [_ unit])
      (let
        [tools-a (native_tools.empty-bindings)]
        [tools-b (native_tools.empty-bindings)]
        (set! tools-a.cwd (str_cat.str-cat (string.copy (& root-a)) "/cwd-one"))
        (set! tools-b.cwd (str_cat.str-cat (string.copy (& root-b)) "/cwd-two"))
        (let
          [in-a
            (build-v5-test-link-with-win-lib
              (& root-a)
              (& vendor-a)
              (& lib-name))]
          [in-b
            (build-v5-test-link-with-win-lib
              (& root-b)
              (& vendor-b)
              (& lib-name))]
          [in-cwd-only
            (build-v5-test-link-with-win-lib (& root-a) "" (& lib-name))]
          [v5-vendor-a
            (build-v5-test-identity (& tools-a) Windows (& in-a) false)]
          [v5-vendor-b
            (build-v5-test-identity (& tools-b) Windows (& in-b) false)]
          ;; (b) Without a cwd `.lib`, InternalStaticPe resolves search-dir `.lib`
          ;; and keeps `v5.canonical` cwd- and relocation-invariant.
          (test.assert-true
            (and
              (string.contains
                (& v5-vendor-a.canonical)
                "link-route 21:typelisp-static-pe-v1\n")
              (string.contains (& v5-vendor-a.canonical) "content-child ")
              (string.contains (& v5-vendor-a.canonical) "library 23 ")
              (string.contains (& v5-vendor-a.canonical) (& lib-file)))
            "InternalStaticPe search-dir library must enter v5 canonical identity")
          (test.assert-true
            (string.eq (& v5-vendor-a.canonical) (& v5-vendor-b.canonical))
            "without cwd .lib, InternalStaticPe v5 identity must stay cwd- and relocation-invariant")
          (test.assert-true
            (and
              (not (string.contains (& v5-vendor-a.canonical) (& root-a)))
              (not (string.contains (& v5-vendor-a.canonical) "cwd-one")))
            "InternalStaticPe v5 identity must exclude host paths and cwd")
          ;; (a) Cwd `.lib` with empty search-paths enters v5.canonical and invalidates on mutation.
          (pgt.write-text (& cwd-guard) "!<arch>\ncwd-lib-1111111")
          (let
            [v5-cwd1
              (build-v5-test-identity (& tools-a) Windows (& in-cwd-only) false)]
            (test.assert-true
              (and
                (string.contains
                  (& v5-cwd1.canonical)
                  "link-route 21:typelisp-static-pe-v1\n")
                (string.contains (& v5-cwd1.canonical) "content-child ")
                (string.contains (& v5-cwd1.canonical) "library 23 ")
                (string.contains (& v5-cwd1.canonical) (& lib-file)))
              "cwd .lib with empty search-paths must enter InternalStaticPe v5 identity")
            (pgt.write-text (& cwd-guard) "!<arch>\ncwd-lib-2222222")
            (let
              [v5-cwd2
                (build-v5-test-identity
                  (& tools-a)
                  Windows
                  (& in-cwd-only)
                  false)]
              (test.assert-false
                (string.eq (& v5-cwd1.canonical) (& v5-cwd2.canonical))
                "same-size mutation of cwd .lib must invalidate InternalStaticPe v5 identity")))
          ;; (a) Cwd `.lib` shadowing search-dir `.lib` enters v5.canonical and invalidates on mutation.
          (let
            [v5-shadow1
              (build-v5-test-identity (& tools-a) Windows (& in-a) false)]
            (test.assert-false
              (string.eq (& v5-shadow1.canonical) (& v5-vendor-a.canonical))
              "shadowing cwd .lib must change InternalStaticPe v5 identity")
            (pgt.write-text (& cwd-guard) "!<arch>\ncwd-lib-3333333")
            (let
              [v5-shadow2
                (build-v5-test-identity (& tools-a) Windows (& in-a) false)]
              (test.assert-false
                (string.eq (& v5-shadow1.canonical) (& v5-shadow2.canonical))
                "same-size mutation of shadowing cwd .lib must invalidate InternalStaticPe v5 identity")))
          ;; ExternalWindowsSealed never reads caller cwd, only declared search dirs.
          (let
            [ext-tools
              (build-v5-test-sealed-tools
                (& root-a)
                "xwin.md.console"
                gen1
                (cast 10 : u8)
                (win_plan.MsvcLink)
                (native_tools.LinkModeExternal)
                false)]
            [v5-ext-empty
              (build-v5-test-identity
                (& ext-tools)
                Windows
                (& in-cwd-only)
                false)]
            [v5-ext-vendor1
              (build-v5-test-identity (& ext-tools) Windows (& in-a) false)]
            (test.assert-true
              (and
                (string.contains
                  (& v5-ext-empty.canonical)
                  "link-route 26:external-windows-sealed-v1\n")
                (not
                  (string.contains (& v5-ext-empty.canonical) "content-child ")))
              "ExternalWindowsSealed with empty search-paths must ignore caller cwd .lib")
            (pgt.write-text (& cwd-guard) "!<arch>\ncwd-lib-4444444")
            (let
              [v5-ext-vendor2
                (build-v5-test-identity (& ext-tools) Windows (& in-a) false)]
              (test.assert-true
                (string.eq
                  (& v5-ext-vendor1.canonical)
                  (& v5-ext-vendor2.canonical))
                "ExternalWindowsSealed must stay unaffected by caller cwd .lib mutations"))
            (pgt.write-text (& vendor-lib-a) "!<arch>\nvendor-lib-BBBB")
            (let
              [v5-ext-vendor3
                (build-v5-test-identity (& ext-tools) Windows (& in-a) false)]
              (test.assert-false
                (string.eq
                  (& v5-ext-vendor1.canonical)
                  (& v5-ext-vendor3.canonical))
                "ExternalWindowsSealed must invalidate when search-dir .lib mutates"))))))
    (pgt.remove-tree (& root-a))
    (pgt.remove-tree (& root-b))))

(cfg
  test
  (define (build-package-dep-contexts-parse [kind : (& str)] [deps : (& str)]) : load.ResultCompilerPkgManifestDiagnostic
    (load.compiler-load-parse-manifest-diagnostic
      ""
      (&
        (str_cat.str-cat
          "(package (name \"app\") (version \"0.1.0\") (kind \""
          (string.copy kind)
          "\") (dependencies "
          (string.copy deps)
          "))")))))

(cfg
  test
  (define (build-package-dep-contexts-error [kind : (& str)] [deps : (& str)]) : String
    (match (build-package-dep-contexts-parse kind deps)
      [(Ok _) ""]
      [(Err diag)
        (compiler_diagnostic.compiler-diagnostic-message (& (deref diag)))])))

(cfg
  test
  (define (build-package-dep-contexts-aliases
    [deps : (& load.CompilerPkgDeps)]
    [context : package_dep_core.PackageDepContext]
    [target : target_cfg.CompilerTargetCfg]) : String
    (let
      [view : load.CompilerPkgDeps
        (build_run_core.source-tool-package-deps-view deps context target)]
      [out : String ""]
      (for [index
        (iterator.range 0 (load.compiler-pkg-dep-list-count (& view.ordered)))]
        (let
          [dep : load.CompilerPkgDep
            (load.compiler-pkg-dep-list-at (& view.ordered) index)]
          (set! out (str_cat.str-cat out (string.copy (& dep.alias)) ";"))))
      out)))

(test
  build-package-dependency-activation-selects-views
  (match (build-package-dep-contexts-parse
    "bin"
    "(core \"../core\") (kit \"../kit\" (context test)) (lio \"../lio\" (targets linux-x86_64)) (wt \"../wt\" (targets windows-x86_64) (context test))")
    [(Err _) (io.panic "dependency activation manifest failed to parse")]
    [(Ok manifest)
      (unless
        (and
          (string.eq
            (build-package-dep-contexts-aliases
              (& manifest.deps)
              (package_dep_core.PackageDepContext.NormalContext)
              (target_cfg.CompilerTargetCfg.Linux))
            "core;lio;")
          (string.eq
            (build-package-dep-contexts-aliases
              (& manifest.deps)
              (package_dep_core.PackageDepContext.TestContext)
              (target_cfg.CompilerTargetCfg.Linux))
            "core;kit;lio;")
          (string.eq
            (build-package-dep-contexts-aliases
              (& manifest.deps)
              (package_dep_core.PackageDepContext.NormalContext)
              (target_cfg.CompilerTargetCfg.Windows))
            "core;")
          (string.eq
            (build-package-dep-contexts-aliases
              (& manifest.deps)
              (package_dep_core.PackageDepContext.TestContext)
              (target_cfg.CompilerTargetCfg.Windows))
            "core;kit;wt;"))
        (io.panic "dependency activation views differ"))]))

(test
  build-package-dependency-activation-rejects-noncanonical
  (unless
    (and
      (string.eq
        (build-package-dep-contexts-error
          "staticlib"
          "(kit \"../kit\" (context test))")
        "")
      (string.eq
        (build-package-dep-contexts-error "staticlib" "(core \"../core\")")
        "")
      (string.eq
        (build-package-dep-contexts-error
          "bin"
          "(kit \"../kit\" (context normal))")
        "manifest dependency `kit` spells the default `(context normal)`; omit the qualifier")
      (string.eq
        (build-package-dep-contexts-error
          "bin"
          "(kit \"../kit\" (context dev))")
        "manifest dependency `kit` has unknown context `dev`; the only qualifier context is `test`")
      (string.eq
        (build-package-dep-contexts-error
          "bin"
          "(kit \"../kit\" (context test) (context test))")
        "manifest dependency `kit` repeats qualifier `context`")
      (string.eq
        (build-package-dep-contexts-error
          "bin"
          "(kit \"../kit\" (targets linux-x86_64) (targets linux-x86_64))")
        "manifest dependency `kit` repeats qualifier `targets`")
      (string.eq
        (build-package-dep-contexts-error "bin" "(kit \"../kit\" (targets))")
        "manifest dependency `kit` qualifier `targets` must name at least one target")
      (string.eq
        (build-package-dep-contexts-error
          "bin"
          "(kit \"../kit\" (targets linux-x86_64 windows-x86_64))")
        "manifest dependency `kit` lists every target; omit `targets` to select all targets")
      (string.eq
        (build-package-dep-contexts-error
          "bin"
          "(kit \"../kit\" (targets linux-x86_64 linux-x86_64))")
        "manifest dependency `kit` repeats target `linux-x86_64`")
      (string.eq
        (build-package-dep-contexts-error
          "bin"
          "(kit \"../kit\" (targets macos))")
        "manifest dependency `kit` has unknown target `macos`; expected linux-x86_64 or windows-x86_64")
      (string.eq
        (build-package-dep-contexts-error
          "bin"
          "(kit \"../kit\" (profile dev))")
        "manifest dependency `kit` has unknown qualifier `profile`; expected `(context test)` or `(targets ...)`")
      (string.eq
        (build-package-dep-contexts-error "bin" "(kit \"../kit\" \"../other\")")
        "manifest dependency `kit` qualifiers after the source must be `(context test)` or `(targets ...)`")
      (string.eq
        (build-package-dep-contexts-error
          "bin"
          "(kit \"../kit\" (context test)) (kit \"../kit2\" (targets linux-x86_64))")
        "duplicate dependency alias `kit`"))
    (io.panic "dependency activation diagnostics differ")))

(test
  build-package-dependency-source-and-handoff-round-trip
  (unless
    (and
      (match (package_dep_core.package-dep-source-from-location
        "https://github.com/owner/kit.git#rev=0123")
        [(Ok (PackageDepGit git))
          (and
            (string.eq git.remote "https://github.com/owner/kit.git")
            (string.eq git.pin-kind "rev")
            (string.eq git.pin-value "0123"))]
        [_ false])
      (match (package_dep_core.package-dep-source-from-location
        "https://Git.Example.Test:8443/team/kit/#tag=v1.0")
        [(Ok (PackageDepGit git))
          (and
            (string.eq git.remote "https://git.example.test:8443/team/kit.git")
            (string.eq git.pin-kind "tag")
            (string.eq git.pin-value "v1.0"))]
        [_ false])
      (match (package_dep_core.package-dep-source-from-location
        "https://Git.Example.Test:8443/team/kit?q=1#tag=v1.0")
        [(Err _) true]
        [(Ok _) false])
      (match (package_dep_core.package-dep-source-from-location
        "http://127.0.0.1:8080/team/kit#branch=main")
        [(Err _) true]
        [(Ok _) false])
      (match (package_dep_core.package-dep-source-from-location
        "http://localhost:8080/team/kit#branch=main")
        [(Err _) true]
        [(Ok _) false])
      (match (package_dep_core.package-dep-source-from-location
        "http://git.example.test/team/kit.git#rev=0123")
        [(Err _) true]
        [(Ok _) false])
      (match (package_dep_core.package-dep-source-from-location
        "https://user:pass@git.example.test/team/kit.git#rev=0123")
        [(Err _) true]
        [(Ok _) false])
      (match (package_dep_core.package-dep-source-from-location "../kit")
        [(Ok (PackageDepPath path)) (string.eq path "../kit")]
        [_ false])
      (match (package_dep_core.package-dep-activation-from-names
        "test"
        "windows-x86_64")
        [(Ok activation)
          (and
            activation.test-only
            (string.eq
              (package_dep_core.package-dep-targets-name (& activation.targets))
              "windows-x86_64"))]
        [(Err _) false])
      (match (package_dep_core.package-dep-activation-from-names "dev" "all")
        [(Ok _) false]
        [(Err _) true]))
    (io.panic "dependency source or handoff round trip failed")))

(cfg
  test
  (define (build-package-locked-preflight-deps) : load.CompilerPkgDepList
    (load.compiler-pkg-dep-list-push
      (&
        (load.compiler-pkg-dep-list-push
          (&
            (load.compiler-pkg-dep-list-push
              (& (load.compiler-pkg-dep-list-empty))
              (load.CompilerPkgDep
                "core"
                "https://github.com/o/core.git#rev=1111111111111111111111111111111111111111"
                ""
                true
                (package_dep_core.package-dep-activation-default))))
          (load.CompilerPkgDep
            "kit"
            "https://github.com/o/kit.git#tag=v1"
            ""
            true
            (package_dep_core.PackageDepActivation
              true
              (package_dep_core.PackageDepTargets.AllTargets)))))
      (load.CompilerPkgDep
        "winx"
        "https://github.com/o/winx.git#branch=main"
        ""
        true
        (package_dep_core.PackageDepActivation
          true
          (package_dep_core.PackageDepTargets.WindowsTarget))))))

(cfg
  test
  (define (build-package-locked-preflight-message [rows : String]) : String
    (match (package_lock_core.package-lock-parse
      (&
        (str_cat.str-cat
          "(typelisp-lock (version \"v2\") (dependencies "
          rows
          "))")))
      [(Err message) message]
      [(Ok lock)
        ;; The manifest directory does not exist: the check never touches it.
        (match (build.build-package-locked-preflight
          "missing/preflight-root"
          (&
            (build.BuildPackageLockState
              "missing/preflight-root/typelisp.lock"
              lock.entries
              true
              (package_lock_core.PackageEditSnapshot
                (package_lock_core.PackageLockSnapshot "" "" true)
                (package_lock_core.PackageLockSnapshot "" "" true))))
          (& (build-package-locked-preflight-deps)))
          [(Ok _) "ok"]
          [(Err (PackageFailure diag))
            (compiler_diagnostic.compiler-diagnostic-message (& (deref diag)))]
          [(Err _) "unexpected failure kind"])])))

(cfg
  test
  (define (build-package-locked-preflight-row
    [alias : String]
    [pin : String]
    [activation : String]
    [commit : String]) : String
    (str_cat.str-cat
      "(dependency (alias \""
      (string.copy (& alias))
      "\") (url \"https://github.com/o/"
      alias
      ".git\") (pin "
      pin
      ") "
      activation
      " (commit \""
      commit
      "\")) ")))

(cfg
  test
  (define (build-package-locked-preflight-rows [winx : String] [extra : String]) : String
    (str_cat.str-cat
      (build-package-locked-preflight-row
        "core"
        "(rev \"1111111111111111111111111111111111111111\")"
        "(context normal) (targets all)"
        "1111111111111111111111111111111111111111")
      (build-package-locked-preflight-row
        "kit"
        "(tag \"v1\")"
        "(context test) (targets all)"
        "2222222222222222222222222222222222222222")
      winx
      extra)))

(cfg
  test
  (test
    build-package-locked-preflight-full-contract
    (let
      [winx : String
        (build-package-locked-preflight-row
          "winx"
          "(branch \"main\")"
          "(context test) (targets windows-x86_64)"
          "3333333333333333333333333333333333333333")]
      (unless
        (and
          (string.eq
            (build-package-locked-preflight-message
              (build-package-locked-preflight-rows (string.copy (& winx)) ""))
            "ok")
          ;; An inactive declaration (test-only, Windows-only) still needs its row.
          (string.eq
            (build-package-locked-preflight-message
              (build-package-locked-preflight-rows "" ""))
            "build: --locked requires typelisp.lock entry for remote dependency `winx`; run with --update-lock to refresh typelisp.lock")
          (string.eq
            (build-package-locked-preflight-message
              (build-package-locked-preflight-rows
                (build-package-locked-preflight-row
                  "winx"
                  "(branch \"main\")"
                  "(context normal) (targets windows-x86_64)"
                  "3333333333333333333333333333333333333333")
                ""))
            "build: package lock entry for remote dependency `winx` is stale; run with --update-lock to refresh typelisp.lock")
          (string.eq
            (build-package-locked-preflight-message
              (build-package-locked-preflight-rows
                (string.copy (& winx))
                (build-package-locked-preflight-row
                  "gone"
                  "(tag \"v1\")"
                  "(context normal) (targets all)"
                  "4444444444444444444444444444444444444444")))
            "build: package lock is stale; run with --update-lock to refresh typelisp.lock")
          ;; A `rev` row must record the pinned commit itself.
          (string.eq
            (build-package-locked-preflight-message
              (str_cat.str-cat
                (build-package-locked-preflight-row
                  "core"
                  "(rev \"1111111111111111111111111111111111111111\")"
                  "(context normal) (targets all)"
                  "5555555555555555555555555555555555555555")
                (build-package-locked-preflight-row
                  "kit"
                  "(tag \"v1\")"
                  "(context test) (targets all)"
                  "2222222222222222222222222222222222222222")
                winx))
            "build: package lock entry for remote dependency `core` is stale; run with --update-lock to refresh typelisp.lock"))
        (io.panic "build package locked preflight full-contract test failed")))))

;; #8836: a pathless primary names the entry file, and a label in an imported
;; file reports that file's physical path, not its owned package path.
(cfg
  test
  (test
    build-package-diagnostic-physical-label-paths
    (let
      [owned : String "diag-probe/src/helper.tl"]
      [source : test_cli_core.TlTestDiagnosticSource
        (test_cli_core.TlTestDiagnosticSource
          "src/main.tl"
          (sym_i64_env.sym-i64-bind-id
            (sym_i64_env.sym-i64-empty)
            (ci.intern (string.copy (& owned)))
            (ci.intern "src/helper.tl")))]
      [diag : compiler_diagnostic.CompilerDiagnostic
        (compiler_diagnostic.compiler-diagnostic-with-secondary
          (&
            (compiler_diagnostic.compiler-diagnostic-with-secondary
              (&
                (compiler_diagnostic.compiler-diagnostic-at-start
                  ""
                  "typecheck: probe"))
              (compiler_diagnostic.CompilerDiagnosticSpan owned 4 26 4 26)
              (compiler_diagnostic.CompilerDiagnosticSomeString "imported")))
          (compiler_diagnostic.CompilerDiagnosticSpan "" 2 1 2 1)
          (compiler_diagnostic.CompilerDiagnosticNoString))]
      [mapped : compiler_diagnostic.CompilerDiagnostic
        (build.build-package-diagnostic-physical "src/main.tl" (& source) diag)]
      [labels : compiler_diagnostic.CompilerDiagnosticLabelList
        (compiler_diagnostic.compiler-diagnostic-secondary-spans (& mapped))]
      [local : compiler_diagnostic.CompilerDiagnosticLabel
        (compiler_diagnostic.compiler-diagnostic-label-list-get (& labels) 0)]
      [imported : compiler_diagnostic.CompilerDiagnosticLabel
        (compiler_diagnostic.compiler-diagnostic-label-list-get (& labels) 1)]
      (unless
        (and
          (string.eq
            (& (compiler_diagnostic.compiler-diagnostic-path (& mapped)))
            "src/main.tl")
          (=
            (compiler_diagnostic.compiler-diagnostic-label-list-count
              (& labels))
            2)
          (string.eq
            (&
              (compiler_diagnostic.compiler-diagnostic-span-path (& local.span)))
            "")
          (string.eq
            (&
              (compiler_diagnostic.compiler-diagnostic-span-path
                (& imported.span)))
            "src/helper.tl")
          (= imported.span.start-line 4)
          (= imported.span.start-col 26))
        (io.panic "package diagnostic paths were not made physical")))))

(test
  build-package-windows-resources-and-manifest-policy
  (let
    [dep-res : fs.FsStringVector (fs.string-vector-new)]
    (fs.string-vector-push! (&mut dep-res) "res/dep.res")
    (let
      [dep-ok : build.BuildPackageGraphNode
        (build-package-graph-test-link-node
          "dep/typelisp.pkg"
          "dep"
          (load.CompilerPkgLink
            (build-package-graph-test-link-set "" "" "")
            (build-package-graph-test-link-set "" "" "")
            (build-package-graph-test-link-set "" "" "")
            dep-res
            (load.compiler-pkg-windows-manifest-default))
          (Local))]
      [dep-non-default : build.BuildPackageGraphNode
        (build-package-graph-test-link-node
          "bad/typelisp.pkg"
          "bad"
          (load.CompilerPkgLink
            (build-package-graph-test-link-set "" "" "")
            (build-package-graph-test-link-set "" "" "")
            (build-package-graph-test-link-set "" "" "")
            (fs.string-vector-new)
            (load.compiler-pkg-windows-manifest-none))
          (Local))]
      [dep-ok-nodes : build.BuildPackageGraphNodeVec
        (build.build-package-graph-node-vec-push
          (build.build-package-graph-node-vec-with-capacity 1)
          dep-ok)]
      [merged : build_run_core.SourceToolNativeLink
        (match (build.build-package-graph-link-inputs
          false
          (& (build.Report))
          (& dep-ok-nodes)
          (Release)
          (Windows))
          [(Ok inputs) inputs]
          [(Err failure)
            (io.panic (build.build-package-render-failure failure))])]
      [res-list : process.ProcessStringList
        (build_run_tests.source-tool-link-test-values
          (Windows)
          (& merged)
          (nlf.NativeLinkKind.WindowsResource))]
      [origins : nlf.NativeLinkFacts
        (nlf.native-link-declared (& merged.facts))]
      [has-res-origin? : bool false]
      (for [i (iterator.range 0 (nlf.native-link-facts-len (& origins)))]
        (let
          [fact (nlf.native-link-facts-ref (& origins) i)]
          (when
            (and
              (nlf.native-link-kind?
                fact
                (& (nlf.NativeLinkKind.WindowsResource)))
              (string.contains
                (& (nlf.native-link-declared-by fact))
                "windows-resources"))
            (set! has-res-origin? true))))
      (unless
        (and
          (= (process.args-count res-list) 1)
          (string.contains (& (process.args-ref res-list 0)) "dep.res")
          has-res-origin?)
        (io.panic "dependency windows-resources did not merge with provenance"))
      (let
        [bad-nodes : build.BuildPackageGraphNodeVec
          (build.build-package-graph-node-vec-push
            (build.build-package-graph-node-vec-with-capacity 1)
            dep-non-default)]
        (match (build.build-package-graph-link-inputs
          false
          (& (build.Report))
          (& bad-nodes)
          (Release)
          (Windows))
          [(Ok _)
            (io.panic "non-default dependency windows-manifest was accepted")]
          [(Err failure)
            (unless
              (string.contains
                (& (build.build-package-render-failure failure))
                "only the root package may own the application manifest")
              (io.panic "unexpected non-default dependency manifest diagnostic"))])))))