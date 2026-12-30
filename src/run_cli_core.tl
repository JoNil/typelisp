;; run_cli_core.tl - Selfhost run command logic.
;;
;; Source-file runs build and execute in-process through stdlib fs/process
;; helpers. Package runs reuse the package build path, hand off the exact
;; move-only verified `#7616` runtime generation, and execute through `#7664`
;; `materialize-run-snapshot!` + `run-executable-snapshot!` (never launching
;; conventional `target/<profile>` view copies). `--direct` remains accepted as
;; a compatibility no-op.
(import compiler_backend_state as be_state)
(import build_artifact_transaction as txn)
(import build_consumer_snapshot as snap)
(import stdlib.byte_buf)
(import stdlib.fs_rooted as rooted)
(import stdlib.io)
(import stdlib.process)
(import cli_event_core as events)
(import stdlib.vector)
(import (vector.vector String) as cli_svec)
(import cli_option_core as cli_option)
(import compiler_target_cfg_core as target_cfg)
(import native_tool_config_core as native_tools)
(import build_run_core)
(import compiler_driver_core as driver)
(import tli_cli_core as tli_cli)
(import compiler_load as load)
(import build_cli_core)
(import doc_test)
(import test_cli_core)
(import stdlib.string)
(import source_text_core as source_text)
(import stdlib.str_cat_runtime as str_cat)

(defenum RunCliConfig
  (Config
    String
    load.ResolvedCompilerConfig
    process.ProcessStringList
    build_run_core.SourceToolNativeLink
    cli_option.CompilerInvocationPaths)
  (Package build_cli_core.BuildConfig process.ProcessStringList))

(defenum ResultRunCliConfig
  (:must-use)
  (Ok RunCliConfig)
  (Err String))

(define (run-cli-rewrite-build-error [message : String])
  (:cold) : String
  (let
    [prefix : String "build: "]
    [prefix-len : i64 (string.string-length prefix)]
    (if (source_text.starts-with? message prefix)
      (str_cat.str-cat
        "run: "
        (string.substring
          message
          prefix-len
          (- (string.string-length message) prefix-len)))
      message)))

(define (run-cli-source-options)
  (:cold) : String
  (str_cat.str-cat
    "--stdlib-root <dir> --max-errors <n> --comptime-fuel <n> --cfg <name> --target <target> --opt-level <0|1|2|s> -Os
     --debug|-g|--backtrace --backend-mode <mode> "
    (build_run_core.build-link-cli-options)
    " "
    (tli_cli.tli-sysroot-cli-options)))

(define (run-cli-package-options-end
  [arg-at : (-> i64 String)]
  [idx : i64]
  [count : i64])
  (:cold) : i64
  (while (and (< idx count) (not (string.eq (arg-at idx) "--")))
    (+= idx 1))
  (if (< idx count)
    idx
    count))

;; For a source run, the first unmatched token starts program argv.
(define (run-cli-source-options-end [idx : i64] [count : i64])
  (:cold) : i64
  (let
    [specs : String
      (str_cat.str-cat
        (run-cli-source-options)
        " --message-format <human|json>")]
    (while (< idx count)
      (match (cli_option.cli-option-lookup (& specs) (& (io.arg idx)))
        [(Found _ arity) (+= idx (+ arity 1))]
        [(None) (return idx)]))
    count))

(define (run-cli-message-arguments! [start : i64] [count : i64])
  (:cold) : bool
  (let
    [idx : i64 start]
    [direct? : bool false]
    ;; Leading format pairs disappear before the parser decides whether the
    ;; first argument is a source path. Allow the legacy leading --direct too.
    (while (< idx count)
      (let
        [arg : String (io.arg idx)]
        (cond
          [(string.eq arg "--message-format") (+= idx 2)]
          [(and (not direct?) (string.eq arg "--direct"))
            (set! direct? true)
            (+= idx 1)]
          [else (break)])))
    (if (and (< idx count) (not (cli_option.cli-flag? (& (io.arg idx)))))
      (cli_option.cli-message-arguments!
        run-cli-source-options
        start
        (run-cli-source-options-end (+ idx 1) count)
        false)
      (cli_option.cli-message-arguments!
        build_run_core.build-package-cli-options
        start
        (run-cli-package-options-end io.arg idx count)
        false))))

(define (run-cli-package-config-from [idx : i64] [count : i64])
  (:cold) : ResultRunCliConfig
  (let
    [separator : i64
      (run-cli-package-options-end cli_option.cli-argv idx count)]
    [runtime-args : process.ProcessStringList
      (if (< separator count)
        (build_run_core.source-tool-args-from-argv
          (+ separator 1)
          count
          (process.args-empty))
        (process.args-empty))]
    (match (build_cli_core.build-config-from idx separator)
      [(Err message) (Err (run-cli-rewrite-build-error message))]
      [(Ok config)
        (match config
          [(Package _ _ _) (Ok (Package config runtime-args))]
          [(Source)
            (Err
              "run: source file arguments must appear before run options; use -- before package runtime args")])])))

(define (run-cli-config-from [idx : i64] [count : i64])
  (:cold) : ResultRunCliConfig
  (if (or (<= count idx) (cli_option.cli-flag? (cli_option.cli-argv idx)))
    (run-cli-package-config-from idx count)
    (let
      [source : String (cli_option.cli-argv idx)]
      [args : cli_option.CliArgs
        (cli_option.cli-args "run" (run-cli-source-options) (+ idx 1) count)]
      [runtime-args : process.ProcessStringList (process.args-empty)]
      [link-inputs : build_run_core.SourceToolNativeLink
        (build_run_core.source-tool-link-inputs-empty)]
      [options : cli_option.CliCompileOptions (cli_option.cli-compile-options)]
      (while (cli_option.cli-args-next! (&mut args))
        (cond
          [(tli_cli.tli-sysroot-option!
              (&mut options.paths.sysroot)
              (&mut args))
            unit]
          [(cli_option.cli-compile-option! (&mut options) (&mut args)) unit]
          [(cli_option.cli-toolchain-profile-option! (&mut options) (&mut args))
            unit]
          [(build_run_core.build-link-option! (&mut link-inputs) (& args)) unit]
          ;; `--`, or the first argument that is no run option, starts the
          ;; program's own arguments.
          [else
            (set!
              runtime-args
              (build_run_core.source-tool-args-from-argv
                (if (string.eq args.arg "--")
                  args.next
                  args.index)
                count
                runtime-args))
            (cli_option.cli-args-stop! (&mut args))]))
      (cli_option.cli-option-validate-target-cfg! (&mut args) (& options) true)
      (driver.compiler-driver-use-error-limit! options.paths.max-errors)
      (driver.compiler-driver-use-comptime-fuel! options.paths.comptime-fuel)
      (if args.failed
        (Err args.error)
        (let
          [resolved : load.ResolvedCompilerConfig
            (load.compiler-resolve-source-config (& options))]
          [why : String
            (native_tools.resolve!
              (&mut options.paths.native-tools)
              (target_cfg.clone-compiler-target-cfg (& resolved.values.target)))]
          (set! options.paths.debug-info resolved.values.debug)
          (if (string.eq (& why) "")
            (Ok (Config source resolved runtime-args link-inputs options.paths))
            (Err why)))))))

(define (run-cli-run-source-with-doctests
  [source : String]
  [resolved : load.ResolvedCompilerConfig]
  [paths : (& cli_option.CompilerInvocationPaths)]
  [runtime-args : process.ProcessStringList]
  [link-inputs : build_run_core.SourceToolNativeLink])
  (:cold) : i64
  (let
    [target : be_state.CompilerBackendTarget
      (build_run_core.source-tool-backend-target
        (target_cfg.clone-compiler-target-cfg (& resolved.values.target)))]
    [doctest-status : i64
      (doc_test.doc-test-typecheck-file-status
        (& source)
        (& (cli_svec.from-slice (cli_svec.view (& resolved.stdlib-bindings))))
        target
        (& resolved.values.cfgs))]
    (if (= doctest-status 0)
      (let
        [inline-test-status : i64
          (test_cli_core.tltest-inline-typecheck-file-with-cfg
            (& source)
            (&
              (cli_svec.from-slice (cli_svec.view (& resolved.stdlib-bindings))))
            target
            (& resolved.values.cfgs)
            "typecheck-prefix-inline-run")]
        (if (= inline-test-status 0)
          (begin
            (driver.compiler-driver-reset-file-state!)
            ;; The run publishes its configured lint as `build` does.
            (build_cli_core.build-source-linted
              source
              resolved
              paths
              link-inputs
              (build_cli_core.BuildSourceAction.Run runtime-args)))
          inline-test-status))
      doctest-status)))

(define (run-cli-never-cancel) : bool
  false)

(define (run-cli-forward-output [stdout : (& str)] [stderr : (& str)])
  (:cold) : unit
  (when
    (> (string.string-length stdout) 0)
    (if (events.machine?)
      (io.stderr-write (byte_buf.str-as-bytes stdout))
      (io.stdout-write (byte_buf.str-as-bytes stdout))))
  (when
    (> (string.string-length stderr) 0)
    (io.stderr-write (byte_buf.str-as-bytes stderr))))

(define (run-cli-run-verified-generation
  [gen : txn.VerifiedSupportGeneration]
  [scratch-parent : (& str)]
  [package-name : (& str)]
  [target : be_state.CompilerBackendTarget]
  [runtime-args : process.ProcessStringList])
  (:cold) : i64
  (let
    [mut-gen : txn.VerifiedSupportGeneration gen]
    [dest-name : String
      (match target
        [(Windows) "r.exe"]
        [(Linux) "r"])]
    [cfg : snap.SnapshotConfig (snap.default-snapshot-config)]
    [materialized : snap.SnapshotResult
      (snap.materialize-run-snapshot!
        scratch-parent
        (& cfg)
        (&mut mut-gen)
        "executable"
        "runtime"
        (& dest-name)
        run-cli-never-cancel)]
    [_closed : rooted.Outcome (txn.close-verified-generation! mut-gen)]
    (match materialized
      [(SnapshotErr _)
        (events.report-error
          (str_cat.str-cat
            "Error: failed to materialize verified executable for package '"
            (string.copy package-name)
            "' for target "
            (build_run_core.source-tool-target-name target)))
        1]
      [(SnapshotOkResult snapshot)
        (let
          [report : snap.SnapshotProcessReport
            (snap.run-executable-snapshot!
              snapshot
              runtime-args
              (process.ProcessNoString)
              (process.env-empty)
              run-cli-never-cancel)]
          (run-cli-forward-output (& report.stdout) (& report.stderr))
          (match report.status
            [(ProcessSucceeded)
              (if (snap.cleanup-ok? (& report.cleanup))
                0
                (begin
                  (events.report-error
                    (str_cat.str-cat
                      "Error: failed to clean run snapshot for package '"
                      (string.copy package-name)
                      "'"))
                  1))]
            [(ProcessNonZeroExit code) code]
            [(ProcessCancelled)
              (events.report-error
                (str_cat.str-cat
                  "Error: execution cancelled for package '"
                  (string.copy package-name)
                  "'"))
              1]
            [(or (ProcessStartFailed) (ProcessWaitFailed)
                 (ProcessSnapshotClosed) (ProcessInvalidSnapshot))
              (events.report-error
                (str_cat.str-cat
                  "Error: failed to run package '"
                  (string.copy package-name)
                  "' for target "
                  (build_run_core.source-tool-target-name target)
                  (if report.has-process-error
                    (str_cat.str-cat
                      ": "
                      (process.error-message report.process-error))
                    "")))
              1]))])))

(define (run-cli-run-package-from-path
  [manifest-path : String]
  [options : cli_option.CliCompileOptions]
  [producer-identity : String]
  [runtime-args : process.ProcessStringList])
  (:cold) : i64
  (match (build_cli_core.build-load-manifest (string.copy (& manifest-path)))
    [(Err failure)
      (build_cli_core.build-package-print-failure failure)
      1]
    [(Ok manifest)
      (unless
        (build_cli_core.build-package-kind-entry? manifest.kind)
        (events.report-error
          "run: package manifest kind must be bin to execute")
        (return 1))
      (let
        [package-name : String (string.copy (& manifest.name))]
        [graph-options : cli_option.CliCompileOptions
          (build_cli_core.build-package-graph-options
            (& manifest)
            (cli_option.clone-cli-compile-options (& options)))]
        [resolved : load.ResolvedCompilerConfig
          (load.compiler-pkg-resolve-root-config
            (& manifest.settings)
            (& (load.compiler-load-dirname (& manifest-path)))
            (& options))]
        [target : be_state.CompilerBackendTarget
          (build_run_core.source-tool-backend-target
            (target_cfg.clone-compiler-target-cfg (& resolved.values.target)))]
        (match (build_cli_core.build-package-emit-for-run
          (string.copy (& manifest-path))
          manifest
          graph-options
          resolved
          producer-identity
          false)
          [(BuildRunErr build-status) build-status]
          [(BuildRunOk verified-gen scratch-parent)
            (run-cli-run-verified-generation
              verified-gen
              (& scratch-parent)
              (& package-name)
              target
              runtime-args)]))]))

(define (run-cli-run-package
  [config : build_cli_core.BuildConfig]
  [producer-identity : String]
  [runtime-args : process.ProcessStringList])
  (:cold) : i64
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
          (run-cli-run-package-from-path
            path
            options
            producer-identity
            runtime-args)])]
    [_ 1]))

(define (run-direct-from [idx : i64] [count : i64] [producer-identity : String])
  (:cold) : i64
  (match (run-cli-config-from idx count)
    [(Ok config)
      (match config
        [(Config source resolved runtime-args link-inputs paths)
          (load.compiler-command-session-finish
            (load.compiler-command-session-enter (& paths))
            (run-cli-run-source-with-doctests
              source
              resolved
              (& paths)
              runtime-args
              link-inputs))]
        [(Package package-config runtime-args)
          (run-cli-run-package package-config producer-identity runtime-args)])]
    [(Err message)
      (events.report-error message)
      1]))

;; Run the `run` command over arguments starting at `start` (the index of the
;; first argument after any subcommand name). The bare form builds and executes
;; in-process.
(define (run-run-from [start : i64] [count : i64] [producer-identity : String])
  (:cold) : i64
  (if (and (> count start) (string.eq (cli_option.cli-argv start) "--direct"))
    (run-direct-from (+ start 1) count producer-identity)
    (run-direct-from start count producer-identity)))