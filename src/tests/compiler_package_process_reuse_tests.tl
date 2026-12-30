;; One compiler process checks and builds package Alpha, then package Beta in
;; one of its forms (failing while loading, expanding or checking, or valid),
;; then Alpha again. The two packages share the package name, dependency alias,
;; module paths, macro, nominal and function names, and differ in manifest,
;; dependency catalog and configuration.
;;
;; The harness gives each test its own process, so the first job of a test is a
;; fresh run. Every later run of the same job must render the same text.
;;
;; Kept across jobs on purpose, and so outside the retained-storage bounds: the
;; registry slot arrays, which recycle their slots, and whatever the warm-up
;; cycles fill (the embedded stdlib, builtin names, the first pool chunks).
(import build_package_generation as pg)
(import build_package_generation_tests as pgt)
(import cli_option_core as cli)
(import compiler_ast_types as ast)
(import compiler_cfg_core as cfg_core)
(import compiler_check_core as check_core)
(import compiler_dependency_tlci as dep_tlci)
(import compiler_diagnostic as cdiag)
(import compiler_driver_core as driver)
(import compiler_load as load)
(import compiler_load_tests as load_tests)
(import compiler_lower)
(import compiler_source_overlay as source_overlay)
(import compiler_source_overlay_tests as overlay_tests)
(import compiler_typecheck_core as tc_core)
(import stdlib.arena)
(import stdlib.fs)
(import stdlib.iterator)
(import stdlib.profile)
(import stdlib.str_cat)
(import stdlib.string)
(import stdlib.test)
(import stdlib.text_buf)
(import stdlib.vector)
(import test_cli_core)
(import (vector.vector String) as svec)
(import sym_i64_env)

(defenum ReusePackage
  (Alpha)
  (Beta))

(defenum ReuseJob
  (Alpha)
  ;; Alpha with an unsaved entry; only the check route reads overlays.
  (AlphaOverlay)
  ;; Alpha importing a module only Beta's dependency has.
  (AlphaProbe)
  ;; Alpha's sources and configuration with Beta's dependency catalog.
  (AlphaWrongCatalog)
  (BetaLoadFails)
  (BetaExpandFails)
  (BetaCheckFails)
  (Beta))

(define reuse-root : String
  (str_cat.str-cat
    "target/package_process_reuse-"
    (string.int->string (fs.process-id))))
(define reuse-started? : bool
  false)
(define reuse-alpha-main : String
  "(import shared.src.item)
(defmacro (scale [value : Expr]) : Expr `(* ,value 3))
(cfg reuse-alpha (define (bonus) : i64 5))
(define (main) : i64
  (+ (bonus) (item.weight (item.make (scale 4)))))
")
(define reuse-beta-main : String
  "(import shared.src.item)
(import shared.src.beta_only)
(defmacro (scale [value : Expr]) : Expr `(+ ,value 100))
(cfg reuse-beta (define (bonus) : i64 (beta_only.extra)))
(define (main) : i64
  (- (bonus) (item.weight (item.make \"beta\" (scale 4)))))
")

(define (reuse-roots) : svec.Vec
  (let
    [roots : svec.Vec (svec.new)]
    (svec.push-ref! (&mut roots) "stdlib")
    roots))

(define (reuse-package-dir [package : (& ReusePackage)]) : String
  (str_cat.str-cat
    (& reuse-root)
    (match package
      [(Alpha) "/alpha"]
      [(Beta) "/beta"])))

(define (reuse-package-path [package : (& ReusePackage)] [suffix : (& str)]) : String
  (str_cat.str-cat (reuse-package-dir package) suffix))

(define (reuse-mkdir! [package : (& ReusePackage)] [suffix : (& str)]) : unit
  (test.assert-true
    (load.compiler-load-test-mkdir (& (reuse-package-path package suffix)))
    "fixture directory"))

;; Opening a dependency needs a library selection. Its interface lists no
;; module, so the modules come from source, while each package still opens and
;; records a catalog entry of its own.
(define (reuse-publish-interface! [package : (& ReusePackage)]) : unit
  (reuse-mkdir! package "/shared/target")
  (reuse-mkdir! package "/shared/target/dev")
  (reuse-mkdir! package "/shared/target/dev/deps")
  (pgt.expect
    (&
      (pgt.commit-text
        (&
          (pgt.commit-interface-for
            (& (reuse-package-path package "/shared/target/dev/deps"))
            "shared"
            (cfg windows "x86_64-pc-windows-msvc" "x86_64-unknown-linux-gnu")
            (cfg windows "shared.lib" "libshared.a")
            (reuse-package-dir package)
            (& (pg.no-publish-faults))
            0))))
    "committed"
    "dependency interface"))

(define (reuse-write-package!
  [package : (& ReusePackage)]
  [version : (& str)]
  [item : (& str)]) : unit
  (reuse-mkdir! package "")
  (reuse-mkdir! package "/app")
  (reuse-mkdir! package "/app/src")
  (reuse-mkdir! package "/shared")
  (reuse-mkdir! package "/shared/src")
  (load_tests.compiler-load-write-file-text
    (reuse-package-path package "/app/typelisp.pkg")
    (str_cat.str-cat
      "(package (name \"app\") (version \""
      version
      "\") (kind bin) (entry \"src/main.tl\") (dependencies (shared \"../shared\")))"))
  (load_tests.compiler-load-write-file-text
    (reuse-package-path package "/shared/typelisp.pkg")
    (str_cat.str-cat
      "(package (name \"shared\") (version \"1\") (kind staticlib)"
      " (entry \"src/item.tl\"))"))
  (load_tests.compiler-load-write-file-text
    (reuse-package-path package "/shared/src/item.tl")
    (string.copy item))
  (reuse-publish-interface! package))

(define (reuse-write-packages!) : unit
  (load.compiler-load-test-mkdir (& reuse-root))
  (reuse-write-package!
    (& (Alpha))
    "1"
    "(defstruct Item (value i64))
(define (make [value : i64]) : Item (Item value))
(define (weight [item : Item]) : i64 item.value)
")
  (reuse-write-package!
    (& (Beta))
    "2"
    "(import stdlib.string)
(defstruct Item (label String) (value i64))
(define (make [label : String] [value : i64]) : Item (Item label value))
(define (weight [item : Item]) : i64 (+ item.value (string.string-length item.label)))
")
  (load_tests.compiler-load-write-file-text
    (reuse-package-path (& (Beta)) "/shared/src/beta_only.tl")
    "(define (extra) : i64 9)
"))

(define (reuse-job-package [job : (& ReuseJob)]) : ReusePackage
  (match job
    [(or (Alpha) (AlphaOverlay) (AlphaProbe) (AlphaWrongCatalog)) (Alpha)]
    [_ (Beta)]))

(define (reuse-job-main [job : (& ReuseJob)]) : String
  (match job
    [(or (Alpha) (AlphaOverlay) (AlphaWrongCatalog))
      (string.copy (& reuse-alpha-main))]
    [(AlphaProbe)
      (str_cat.str-cat "(import shared.src.beta_only)\n" (& reuse-alpha-main))]
    [(BetaLoadFails)
      (str_cat.str-cat "(import shared.src.absent)\n" (& reuse-beta-main))]
    ;; The transformer calls the macro it defines, so expansion never ends.
    [(BetaExpandFails)
      (str_cat.str-cat
        (& reuse-beta-main)
        "(defmacro (spin [value : Expr]) : Expr `(spin ,value))
(define (spun) : i64 (spin 1))
")]
    [(BetaCheckFails)
      (str_cat.str-cat
        (& reuse-beta-main)
        "(define (wrong) : i64 (item.make \"beta\" 1))
")]
    [(Beta) (string.copy (& reuse-beta-main))]))

(define (reuse-job-cfgs [job : (& ReuseJob)]) : sym_i64_env.SymI64Env
  (cfg_core.compiler-cfg-enable
    (check_core.compiler-check-language-cfgs)
    (match (reuse-job-package job)
      [(Alpha) "reuse-alpha"]
      [(Beta) "reuse-beta"])))

(define (reuse-job-entry [job : (& ReuseJob)]) : String
  (reuse-package-path (& (reuse-job-package job)) "/app/src/main.tl"))

(define (reuse-job-manifest-dir [job : (& ReuseJob)]) : String
  (reuse-package-path (& (reuse-job-package job)) "/app"))

(define (reuse-job-deps [job : (& ReuseJob)]) : load.CompilerPkgDeps
  (load.compiler-pkg-deps-cons
    "shared"
    (match job
      [(AlphaWrongCatalog) "../../beta/shared"]
      [_ "../shared"])
    (& (load.compiler-pkg-deps-empty))))

(define (reuse-render-diagnostics
  [diagnostics : (& cdiag.CompilerDiagnosticList)]) : String
  (let
    [out : text_buf.TextBuf (text_buf.empty)]
    (for [index
      (iterator.range 0 (cdiag.compiler-diagnostic-list-count diagnostics))]
      (text_buf.append!
        out
        (cdiag.compiler-diagnostic-render
          (& (cdiag.compiler-diagnostic-list-get diagnostics index))))
      (text_buf.append! out "\n"))
    (text_buf.render out)))

(define (reuse-render-check [checked : check_core.ResultCompilerCheckWithPaths]) : String
  (match checked
    [(Ok _ _ _) "checked\n"]
    [(Err diagnostics _) (reuse-render-diagnostics (& (deref diagnostics)))]))

(define (reuse-job-overlay [job : (& ReuseJob)]) : source_overlay.ResultCompilerSourceOverlay
  (let
    [cwd : String (overlay_tests.overlay-test-cwd)]
    [inputs (source_overlay.compiler-source-overlay-inputs)]
    (match job
      [(AlphaOverlay)
        (source_overlay.compiler-source-overlay-inputs-push!
          (&mut inputs)
          (overlay_tests.overlay-test-canonical (reuse-job-entry job))
          (str_cat.str-cat
            (reuse-job-main job)
            "(define (unsaved) : i64 missing_overlay_name)\n")
          (Any))]
      [_ unit])
    (source_overlay.compiler-source-overlay-admit
      1
      (overlay_tests.overlay-test-canonical (string.copy (& reuse-root)))
      cwd
      inputs
      (source_overlay.compiler-source-overlay-default-limits))))

;; A check through a source provider also opens the dependency's catalog. Only
;; the overlay job gives the provider an unsaved source.
(define (reuse-check-provider [job : (& ReuseJob)]) : String
  (check_core.compiler-check-reset-interns!)
  (match (reuse-job-overlay job)
    [(Err _) "overlay not admitted"]
    [(Ok overlay)
      (match (overlay_tests.compiler-check-package-entry-file-with-overlay
        (reuse-job-entry job)
        (reuse-roots)
        (reuse-job-manifest-dir job)
        (reuse-job-deps job)
        true
        (reuse-job-cfgs job)
        overlay)
        [(Rejected _) "overlay check rejected"]
        [(Checked result) (reuse-render-check result.check)])]))

(define (reuse-check [job : (& ReuseJob)]) : String
  (check_core.compiler-check-reset-interns!)
  (let
    [cfgs : sym_i64_env.SymI64Env (reuse-job-cfgs job)]
    (reuse-render-check
      (check_core.compiler-check-package-entry-file-with-roots-and-cfg
        (& (reuse-job-entry job))
        (reuse-roots)
        (reuse-job-manifest-dir job)
        (reuse-job-deps job)
        true
        cfgs
        cfgs
        (& (reuse-roots))
        (tc_core.tc-serial-job-state)))))

(define (reuse-build-in-scope
  [scope : (&mut driver.CompilerDriverPackageRuntimeScope)]
  [job : (& ReuseJob)]) : String
  (let
    [entry : String (reuse-job-entry job)]
    [manifest-dir : String (reuse-job-manifest-dir job)]
    [deps : load.CompilerPkgDeps (reuse-job-deps job)]
    [cfgs : sym_i64_env.SymI64Env (reuse-job-cfgs job)]
    (dep_tlci.compiler-dependency-tlci-prepare-deps!
      (&mut scope.state.load-session)
      (string.copy (& manifest-dir))
      (load.clone-compiler-pkg-deps (& deps)))
    (match (driver.compiler-driver-package-runtime-open-tli!
      scope
      (& entry)
      (& manifest-dir)
      (& deps)
      Linux
      (& (reuse-roots))
      cfgs
      cfgs
      cfgs
      (& (reuse-roots))
      0
      false)
      [(Err diag)
        (return (driver.compiler-driver-render-source-diagnostic (deref diag)))]
      [(Ok) unit])
    (match (driver.compiler-driver-package-runtime-load-entry
      scope
      (& entry)
      load.CompilerLoadMaybeString.CompilerLoadNoString
      (& (reuse-roots))
      (& manifest-dir)
      (& deps)
      true
      cfgs
      cfgs)
      [(Err diag)
        (driver.compiler-driver-render-source-diagnostic (deref diag))]
      [(Ok decls paths _ _)
        (let
          [owned-paths : ast.AstDeclPathList
            (load.compiler-load-package-owned-paths-for-decls
              "app"
              (& manifest-dir)
              (& (reuse-roots))
              (& entry)
              true
              (& decls)
              (& paths))]
          (match (driver.compiler-driver-emit-lowered-result-with-level-mode-entry-and-crt
            (& entry)
            (driver.compiler-driver-package-runtime-lower
              scope
              "app"
              Linux
              (Scalar)
              decls
              owned-paths
              (reuse-roots)
              cfgs
              0
              (load.compiler-load-dirname (& entry))
              compiler_lower.LowerPostExpand.Keep)
            Linux
            true
            (Scalar)
            0
            true
            false
            false)
            [(Ok asm _) (string.copy asm)]
            [(Err diag _)
              (driver.compiler-driver-render-source-diagnostic (deref diag))]))])))

(define (reuse-build [job : (& ReuseJob)]) : String
  (let
    [home : arena.Arena (arena.current)]
    (with-scratch
      (let
        [scope : driver.CompilerDriverPackageRuntimeScope
          (unsafe
            ;; unsafe: installs the global load session; replaced before this arena ends
            (driver.compiler-driver-package-runtime-scope-new home))]
        [result : String
          (in-arena
            home
            (unsafe
              ;; unsafe: the scope owns frontend state and is released below
              (reuse-build-in-scope (&mut scope) job)))]
        (unsafe
          ;; unsafe: restores the enclosing load session before this arena ends
          (driver.compiler-driver-package-runtime-scope-release! (&mut scope)))
        result))))

;; Write the job's entry, then render what each route reports for it.
(define (reuse-run [job : ReuseJob]) : String
  (load_tests.compiler-load-write-file-text
    (reuse-job-entry (& job))
    (reuse-job-main (& job)))
  (match (& job)
    [(AlphaOverlay) (reuse-check-provider (& job))]
    [_
      (str_cat.str-cat
        (reuse-check (& job))
        (reuse-check-provider (& job))
        (reuse-build (& job)))]))

;; One command session serves every job of a test. It reads dependency modules
;; from source, so the fixture needs no prebuilt interface for them.
(define (reuse-start!) : load.CompilerCommandSession
  (test.assert-false
    reuse-started?
    "the first job of a test runs in a process that compiled nothing")
  (set! reuse-started? true)
  (reuse-write-packages!)
  (let
    [paths : cli.CompilerInvocationPaths (cli.compiler-invocation-paths)]
    (set! paths.force-dependency-source true)
    (load.compiler-command-session-enter (& paths))))

(define (reuse-finish! [previous : load.CompilerCommandSession]) : unit
  (test.assert-i64-eq
    (load.compiler-command-session-finish previous 0)
    0
    "the command session releases its catalog")
  (pgt.remove-tree (& reuse-root)))

(define (reuse-assert-same [fresh : (& str)] [again : String] [label : String]) : unit
  (test.assert-true (string.eq (& again) fresh) label))

(define (reuse-assert-contains
  [text : (& str)]
  [part : (& str)]
  [label : (& str)]) : unit
  (test.assert-true
    (string.contains text part)
    (str_cat.str-cat label ": " text)))

(test
  package-reuse-alpha-survives-every-beta
  (let
    [previous : load.CompilerCommandSession (reuse-start!)]
    [fresh : String (reuse-run (Alpha))]
    (reuse-assert-contains (& fresh) "checked\n" "Alpha checks")
    (reuse-assert-contains (& fresh) "main:" "Alpha builds")
    (reuse-run (BetaLoadFails))
    (reuse-assert-same (& fresh) (reuse-run (Alpha)) "after a load failure")
    (reuse-run (BetaExpandFails))
    (reuse-assert-same
      (& fresh)
      (reuse-run (Alpha))
      "after an expansion failure")
    (reuse-run (BetaCheckFails))
    (reuse-assert-same (& fresh) (reuse-run (Alpha)) "after a check failure")
    (reuse-run (Beta))
    (reuse-assert-same (& fresh) (reuse-run (Alpha)) "after a valid Beta")
    (reuse-run (AlphaOverlay))
    (reuse-assert-same (& fresh) (reuse-run (Alpha)) "after an overlay")
    (reuse-finish! previous)))

(test
  package-reuse-beta-load-failure-matches-fresh
  (let
    [previous : load.CompilerCommandSession (reuse-start!)]
    [fresh : String (reuse-run (BetaLoadFails))]
    (reuse-assert-contains (& fresh) "absent" "Beta fails while loading")
    (reuse-run (Alpha))
    (reuse-assert-same (& fresh) (reuse-run (BetaLoadFails)) "after Alpha")
    (reuse-finish! previous)))

(test
  package-reuse-beta-expansion-failure-matches-fresh
  (let
    [previous : load.CompilerCommandSession (reuse-start!)]
    [fresh : String (reuse-run (BetaExpandFails))]
    (reuse-assert-contains (& fresh) "expansion" "Beta fails while expanding")
    (reuse-run (Alpha))
    (reuse-assert-same (& fresh) (reuse-run (BetaExpandFails)) "after Alpha")
    (reuse-finish! previous)))

(test
  package-reuse-beta-check-failure-matches-fresh
  (let
    [previous : load.CompilerCommandSession (reuse-start!)]
    [fresh : String (reuse-run (BetaCheckFails))]
    (reuse-assert-contains (& fresh) "Item" "Beta fails while checking")
    (reuse-run (Alpha))
    (reuse-assert-same (& fresh) (reuse-run (BetaCheckFails)) "after Alpha")
    (reuse-finish! previous)))

(test
  package-reuse-valid-beta-matches-fresh
  (let
    [previous : load.CompilerCommandSession (reuse-start!)]
    [fresh : String (reuse-run (Beta))]
    (reuse-assert-contains (& fresh) "checked\n" "Beta checks")
    (reuse-assert-contains (& fresh) "main:" "Beta builds")
    (reuse-run (Alpha))
    (reuse-run (BetaCheckFails))
    (reuse-assert-same (& fresh) (reuse-run (Beta)) "after Alpha and a failure")
    (reuse-finish! previous)))

(test
  package-reuse-overlay-matches-fresh
  (let
    [previous : load.CompilerCommandSession (reuse-start!)]
    [fresh : String (reuse-run (AlphaOverlay))]
    (reuse-assert-contains
      (& fresh)
      "missing_overlay_name"
      "the overlay entry is the one checked")
    (reuse-run (BetaExpandFails))
    (reuse-run (Alpha))
    (reuse-assert-same
      (& fresh)
      (reuse-run (AlphaOverlay))
      "after Beta and Alpha")
    (reuse-finish! previous)))

(test
  package-reuse-beta-modules-stay-unreachable
  (let
    [previous : load.CompilerCommandSession (reuse-start!)]
    [fresh : String (reuse-run (AlphaProbe))]
    (reuse-assert-contains (& fresh) "beta_only" "Alpha has no such module")
    (reuse-run (Beta))
    (reuse-assert-same (& fresh) (reuse-run (AlphaProbe)) "after Beta")
    (reuse-finish! previous)))

;; The comparison must be able to fail: Alpha against Beta's catalog differs.
(test
  package-reuse-detects-a-wrong-catalog
  (let
    [previous : load.CompilerCommandSession (reuse-start!)]
    [fresh : String (reuse-run (Alpha))]
    [wrong : String (reuse-run (AlphaWrongCatalog))]
    (test.assert-false
      (string.eq (& fresh) (& wrong))
      "the catalog is compared")
    (reuse-assert-same (& fresh) (reuse-run (Alpha)) "after the wrong catalog")
    (reuse-finish! previous)))

;; One job under the owner `check --batch` and the package test runner give each
;; of their entries. A bare session keeps what its jobs allocate.
(define (reuse-run-entry! [job : ReuseJob] [part : (& str)]) : unit
  (let
    [entry : test_cli_core.TlTestEntry (test_cli_core.tltest-entry-new)]
    (in-arena
      entry.owner
      (reuse-assert-contains (& (reuse-run job)) part "retention cycle"))
    (test.assert-i64-eq (test_cli_core.tltest-entry-finish entry 0) 0 "entry")))

(define (reuse-cycle!) : unit
  (reuse-run-entry! (Alpha) "main:")
  (reuse-run-entry! (BetaLoadFails) "absent")
  (reuse-run-entry! (BetaExpandFails) "expansion")
  (reuse-run-entry! (BetaCheckFails) "Item")
  (reuse-run-entry! (AlphaOverlay) "missing_overlay_name"))

(test
  package-reuse-cycles-retain-no-catalogs-or-pools
  (let
    [previous : load.CompilerCommandSession (reuse-start!)]
    [_warm : unit
      (for [_ (iterator.range 0 2)]
        (reuse-cycle!))]
    [live : i64 (profile.alloc-live)]
    [catalogs : i64 load.compiler-load-slot-registry.catalog-slot-count]
    [sessions : i64 load.compiler-load-slot-registry.session-slot-count]
    (for [_ (iterator.range 0 4)]
      (reuse-cycle!))
    (test.assert-i64-eq
      load.compiler-load-slot-registry.catalog-slot-count
      catalogs
      "catalog slots are recycled")
    (test.assert-i64-eq
      load.compiler-load-slot-registry.session-slot-count
      sessions
      "session slots are recycled")
    (let
      [grown : i64 (- (profile.alloc-live) live)]
      (test.assert-true
        (< grown 1048576)
        (str_cat.str-cat
          "four cycles retained "
          (string.int->string grown)
          " bytes")))
    (reuse-finish! previous)))