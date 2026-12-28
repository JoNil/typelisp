(import package_profile_core as pkg_profile)

;; clean_cli_core.tl - Selfhost clean command logic.
;;
;; Removes deterministic TypeLisp build artifacts. Source-file cleanup targets
;; default source-adjacent outputs; package cleanup targets the manifest's
;; package output directory.
(import stdlib.iterator)
(import stdlib.io)
(import stdlib.fs)
(import build_cli_core)
(import build_package_generation as pg)
(import build_artifact_generation as gen)
(import build_run_core as build_run)
(import tli_cli_core as tli_cli)
(import cli_event_core as events)
(import cli_option_core as cli_option)
(import compiler_load as load)
(import stdlib.string)
(import compiler_diagnostic as diagnostic)
(import source_text_core as source_text)
(import stdlib.str_cat_runtime as str_cat)

(defenum CleanConfig
  (Source String bool)
  (Package String bool bool))

(defenum ResultCleanConfig
  (:must-use)
  (Ok CleanConfig)
  (Err String))

(define (clean-vcs-metadata-path? [path : (& path str)])
  (:cold) : bool
  (or
    (string.eq path ".git")
    (source_text.starts-with? path ".git/")
    (source_text.starts-with? path ".git\\")
    (string.contains path "/.git/")
    (string.contains path "\\.git\\")
    (source_text.ends-with? path "/.git")
    (source_text.ends-with? path "\\.git")))

(define (clean-dangerous-path? [path : (& path str)])
  (:cold) : bool
  (or
    (= (string.string-length path) 0)
    (string.eq path ".")
    (string.eq path "..")
    (string.eq path "/")
    (string.eq path "\\")
    (clean-vcs-metadata-path? path)))

(define (clean-report [dry-run : bool] [path : String])
  (:cold) : unit
  (events.write-report
    (&
      (str_cat.str-cat
        (if dry-run
          "Would remove: "
          "Removed: ")
        path
        "\n"))))

(define (clean-report-error
  [prefix : (& str)]
  [path : (& str)]
  [error : io.IoError])
  (:cold) : i64
  (events.report-error
    (str_cat.str-cat
      (string.copy prefix)
      (string.copy path)
      ": "
      (io.error-message error)))
  1)

(define (clean-remove [path : (& str)] [directory? : bool] [announce? : bool])
  (:cold) : i64
  (match (if directory?
    (fs.try-remove-dir path)
    (fs.try-remove-file path))
    [(OkIoUnit)
      (when
        (events.enabled?)
        (with-scratch
          (let
            [out : events.EventRecord (events.begin-record "artifact-removed")]
            (events.string-field (&mut out) "path" path)
            (events.finish-record! out))))
      (when announce? (clean-report false (string.copy path)))
      0]
    [(ErrIoUnit (IoNotFound _)) 0]
    [(ErrIoUnit error)
      (clean-report-error
        (if directory?
          "clean: failed to remove directory "
          "clean: failed to remove file ")
        path
        error)]))

(define (clean-remove-output
  [dry-run : bool]
  [path : String]
  [directory? : bool])
  (:cold) : i64
  (match (io.try-file-exists? (& path))
    [(ErrIoBool error)
      (clean-report-error "clean: failed to inspect " (& path) error)]
    [(OkIoBool exists)
      (cond
        [(not exists) 0]
        [dry-run
          (clean-report true path)
          0]
        [else (clean-remove path directory? true)])]))

(define (clean-merge-status [left : i64] [right : i64])
  (:cold) : i64
  (if (= left 0)
    right
    left))

(define (clean-source-artifact-safe?
  [source : (& source str)]
  [path : (& path str)])
  (:cold) : bool
  (and
    (not (clean-dangerous-path? path))
    (not (string.eq source path))
    (not (source_text.ends-with? path ".tl"))))

(define (clean-remove-source-artifact
  [source : (& source str)]
  [dry-run : bool]
  [path : String])
  (:cold) : i64
  (if (clean-source-artifact-safe? source path)
    (clean-remove-output dry-run path false)
    0))

(define (clean-source [source : String] [dry-run : bool])
  (:cold) : i64
  (let
    [status : i64 0]
    (set!
      status
      (clean-merge-status
        status
        (clean-remove-source-artifact
          (& source)
          dry-run
          (build_run.source-tool-replace-extension
            (string.copy (& source))
            ".s"))))
    (set!
      status
      (clean-merge-status
        status
        (clean-remove-source-artifact
          (& source)
          dry-run
          (build_run.source-tool-replace-extension
            (string.copy (& source))
            ".ir"))))
    (set!
      status
      (clean-merge-status
        status
        (clean-remove-source-artifact
          (& source)
          dry-run
          (build_run.source-tool-replace-extension
            (string.copy (& source))
            ".o"))))
    (set!
      status
      (clean-merge-status
        status
        (clean-remove-source-artifact
          (& source)
          dry-run
          (build_run.source-tool-replace-extension
            (string.copy (& source))
            ".obj"))))
    (set!
      status
      (clean-merge-status
        status
        (clean-remove-source-artifact
          (& source)
          dry-run
          (build_run.source-tool-replace-extension (string.copy (& source)) ""))))
    (set!
      status
      (clean-merge-status
        status
        (clean-remove-source-artifact
          (& source)
          dry-run
          (build_run.source-tool-replace-extension
            (string.copy (& source))
            ".exe"))))
    status))

(define (clean-package-name-safe? [name : (& name str)])
  (:cold) : bool
  (and
    (load.compiler-load-package-token-valid? name)
    (not (string.contains name "/"))
    (not (string.contains name "\\"))))

(define (clean-package-artifact-safe?
  [manifest-dir : String]
  [name : (& name str)]
  [path : (& path str)])
  (:cold) : bool
  (let
    [release-dir : String
      (build_cli_core.build-package-output-dir-profile
        (string.copy (& manifest-dir))
        name
        (pkg_profile.PackageProfile.Release))]
    [release-prefix : String
      (str_cat.str-cat (string.copy (& release-dir)) "/")]
    [dev-dir : String
      (build_cli_core.build-package-output-dir-profile
        manifest-dir
        name
        (pkg_profile.PackageProfile.Dev))]
    [dev-prefix : String (str_cat.str-cat (string.copy (& dev-dir)) "/")]
    (and
      (not (clean-dangerous-path? path))
      (or
        (string.eq path release-dir)
        (source_text.starts-with? path release-prefix)
        (string.eq path dev-dir)
        (source_text.starts-with? path dev-prefix)))))

(define (clean-remove-package-file
  [manifest-dir : String]
  [name : (& name str)]
  [dry-run : bool]
  [path : String])
  (:cold) : i64
  (if (clean-package-artifact-safe? manifest-dir name path)
    (clean-remove-output dry-run path false)
    (begin
      (events.report-error
        (str_cat.str-cat "clean: refusing unsafe artifact path " path ""))
      1)))

(define (clean-remove-package-runtime-artifact
  [manifest-dir : String]
  [name : (& name str)]
  [dry-run : bool]
  [path : String]
  [pdb? : bool])
  (:cold) : i64
  (let
    [runtime-status
      (clean-remove-package-file
        (string.copy (& manifest-dir))
        name
        dry-run
        (string.copy (& path)))]
    [symbols-status
      (if (and pdb? (= runtime-status 0))
        (clean-remove-package-file
          (string.copy (& manifest-dir))
          name
          dry-run
          (build_cli_core.build-package-pdb-path (& path)))
        0)]
    [fingerprint-status
      (clean-remove-package-file
        (string.copy (& manifest-dir))
        name
        dry-run
        (build_cli_core.build-package-runtime-fingerprint-path (& path)))]
    [record-status
      (clean-remove-package-file
        (string.copy (& manifest-dir))
        name
        dry-run
        (pg.record-path (& path)))]
    (clean-merge-status
      (clean-merge-status runtime-status symbols-status)
      (clean-merge-status
        (clean-merge-status fingerprint-status record-status)
        (clean-remove-package-file
          manifest-dir
          name
          dry-run
          (build_cli_core.build-package-lint-stamp-path path))))))

(define (clean-remove-package-dir
  [manifest-dir : String]
  [name : (& name str)]
  [dry-run : bool]
  [path : String])
  (:cold) : i64
  (if (clean-package-artifact-safe? manifest-dir name path)
    (clean-remove-output dry-run path true)
    (begin
      (events.report-error
        (str_cat.str-cat "clean: refusing unsafe artifact path " path ""))
      1)))

(define (clean-package-directory? [path : (& str)]) : bool
  (match (fs.try-file-kind-no-follow path)
    [(OkFsFileKind kind) (fs.file-kind-directory? kind)]
    [(ErrFsFileKind error) (io.error-not-found? error)]))

(define (clean-package-generations [dir : (& str)] [dry-run : bool]) : i64
  (let
    [parent (pg.generations-dir dir)]
    (when (gen.absent? (& parent)) (return 0))
    (unless
      (clean-package-directory? (& parent))
      (events.report-error
        (str_cat.str-cat "clean: refusing unsafe generations path " parent))
      (return 1))
    (when dry-run (clean-report true parent) (return 0))
    (if (pg.clean-generations! dir)
      0
      (begin
        (events.report-error
          (str_cat.str-cat "clean: failed to clean generations " parent))
        1))))

(define (clean-package-profile-outputs
  [manifest-dir : String]
  [name : String]
  [dry-run : bool]
  [profile : pkg_profile.PackageProfile])
  (:cold) : i64
  (let
    [output-dir
      (build_cli_core.build-package-output-dir-profile
        (string.copy (& manifest-dir))
        (& name)
        profile)]
    [dep-dir
      (load.compiler-load-join-root-path (string.copy (& output-dir)) "deps")]
    [status : i64 0]
    (unless
      (and
        (clean-package-directory? (& (fs.dirname (& output-dir))))
        (clean-package-directory? (& output-dir))
        (clean-package-directory? (& dep-dir)))
      (events.report-error "clean: refusing unsafe package output directory")
      (return 1))
    (set!
      status
      (clean-merge-status
        status
        (clean-remove-package-file
          (string.copy (& manifest-dir))
          (string.copy (& name))
          dry-run
          (build_cli_core.build-package-asm-path-profile
            (& manifest-dir)
            (& name)
            profile))))
    (set!
      status
      (clean-merge-status
        status
        (clean-remove-package-file
          (string.copy (& manifest-dir))
          (string.copy (& name))
          dry-run
          (build_cli_core.build-package-obj-path-profile
            (& manifest-dir)
            (& name)
            profile
            (Linux)))))
    (set!
      status
      (clean-merge-status
        status
        (clean-remove-package-file
          (string.copy (& manifest-dir))
          (string.copy (& name))
          dry-run
          (build_cli_core.build-package-obj-path-profile
            (& manifest-dir)
            (& name)
            profile
            (Windows)))))
    (set!
      status
      (clean-merge-status
        status
        (clean-remove-package-runtime-artifact
          (string.copy (& manifest-dir))
          (string.copy (& name))
          dry-run
          (build_cli_core.build-package-bin-path-profile
            (string.copy (& manifest-dir))
            (string.copy (& name))
            profile
            (Linux))
          false)))
    (set!
      status
      (clean-merge-status
        status
        (clean-remove-package-runtime-artifact
          (string.copy (& manifest-dir))
          (string.copy (& name))
          dry-run
          (build_cli_core.build-package-bin-path-profile
            (string.copy (& manifest-dir))
            (string.copy (& name))
            profile
            (Windows))
          true)))
    ;; A build of this library as a dependency writes its own archive.
    (for [index (iterator.range 0 4)]
      (let
        [archive : String
          (build_cli_core.build-package-lib-path-profile
            (string.copy (& manifest-dir))
            (string.copy (& name))
            profile
            (if (< index 2)
              (Linux)
              (Windows)))]
        (set!
          status
          (clean-merge-status
            status
            (clean-remove-package-runtime-artifact
              (string.copy (& manifest-dir))
              (& name)
              dry-run
              (if (= (% index 2) 0)
                archive
                (tli_cli.tli-package-dependency-path (& archive)))
              false)))))
    (set!
      status
      (clean-merge-status
        status
        (clean-remove-package-file
          (string.copy (& manifest-dir))
          (string.copy (& name))
          dry-run
          (build_cli_core.build-package-tlci-path-profile
            (string.copy (& manifest-dir))
            (string.copy (& name))
            profile))))
    (set!
      status
      (clean-merge-status
        status
        (clean-remove-package-file
          (string.copy (& manifest-dir))
          (string.copy (& name))
          dry-run
          (build_cli_core.build-package-tli-path-profile
            (& manifest-dir)
            (& name)
            profile))))
    (set!
      status
      (clean-merge-status
        status
        (clean-remove-package-file
          (string.copy (& manifest-dir))
          (& name)
          dry-run
          (tli_cli.tli-package-dependency-path
            (&
              (build_cli_core.build-package-asm-path-profile
                (& manifest-dir)
                (& name)
                profile))))))
    (for [c-path
      (array
        (build_cli_core.build-package-c-header-path-profile
          (& manifest-dir)
          (& name)
          profile)
        (build_cli_core.build-package-c-manifest-path-profile
          (& manifest-dir)
          (& name)
          profile))]
      (set!
        status
        (clean-merge-status
          status
          (clean-remove-package-file
            (string.copy (& manifest-dir))
            (& name)
            dry-run
            (string.copy (& c-path)))))
      (set!
        status
        (clean-merge-status
          status
          (clean-remove-package-file
            (string.copy (& manifest-dir))
            (& name)
            dry-run
            (tli_cli.tli-package-dependency-path (& c-path))))))
    (let
      [dirs (__tl_make-array String 2)]
      (set! (array-ref dirs 0) dep-dir)
      (set! (array-ref dirs 1) output-dir)
      (for [dir (& dirs)]
        (set!
          status
          (clean-merge-status status (clean-package-generations dir dry-run)))
        (when
          (or dry-run (pg.dir-empty? dir))
          (set!
            status
            (clean-merge-status
              status
              (clean-remove-package-dir
                (string.copy (& manifest-dir))
                (& name)
                dry-run
                (string.copy dir)))))))
    status))

(define (clean-package-profile
  [manifest-dir : String]
  [name : String]
  [dry-run : bool]
  [profile : pkg_profile.PackageProfile])
  (:cold) : i64
  (when
    dry-run
    (return (clean-package-profile-outputs manifest-dir name true profile)))
  (let
    [output-dir : String
      (build_cli_core.build-package-output-dir-profile
        (string.copy (& manifest-dir))
        (& name)
        (pkg_profile.clone-package-profile (& profile)))]
    [target-dir : String (fs.dirname (& output-dir))]
    ;; A missing target has no outputs. Avoid creating a lock file there.
    (unless
      (clean-package-directory? (& target-dir))
      (events.report-error "clean: refusing unsafe package target directory")
      (return 1))
    (match (io.try-file-exists? (& target-dir))
      [(ErrIoBool error)
        (return
          (clean-report-error "clean: failed to inspect " (& target-dir) error))]
      [(OkIoBool exists) (unless exists (return 0))])
    (let
      [guard : String
        (build_cli_core.build-package-profile-lock-path (& output-dir))]
      [lock : fs.FsFileLock
        (match (fs.file-lock-acquire (& guard))
          [(OkFsFileLock value) value]
          [(ErrFsFileLock error)
            (return
              (clean-report-error
                "clean: failed to lock package outputs "
                (& output-dir)
                error))])]
      [status : i64
        (clean-package-profile-outputs manifest-dir name false profile)]
      (match (fs.file-lock-release lock)
        [(OkIoUnit) status]
        [(ErrIoUnit error)
          (clean-report-error
            "clean: failed to unlock package outputs "
            (& output-dir)
            error)]))))

(define (clean-package-from-path [manifest-path : String] [dry-run : bool])
  (:cold) : i64
  (let
    [manifest-dir : String (load.compiler-load-dirname (& manifest-path))]
    (match (build_cli_core.build-load-manifest manifest-path)
      [(Err failure)
        (build_cli_core.build-package-print-failure failure)
        1]
      [(Ok manifest)
        (let
          [name : String manifest.name]
          (if (not (clean-package-name-safe? (& name)))
            (begin
              (events.report-error
                (str_cat.str-cat "clean: refusing unsafe package name " name ""))
              1)
            (clean-merge-status
              (clean-package-profile
                (string.copy (& manifest-dir))
                (string.copy (& name))
                dry-run
                (pkg_profile.PackageProfile.Dev))
              (clean-package-profile
                manifest-dir
                name
                dry-run
                (pkg_profile.PackageProfile.Release)))))])))

(define (clean-missing-manifest)
  (:cold) : i64
  (let
    [diag : diagnostic.CompilerDiagnostic
      (load.compiler-load-missing-package-manifest-diagnostic
        "clean: could not find typelisp.pkg from '.' or any parent directory")]
    (if (events.machine?)
      (diagnostic.compiler-diagnostic-emit! (& diag) "")
      (io.print-error (load.compiler-load-render-package-diagnostic diag)))
    1))

(define (clean-package
  [manifest-path : String]
  [has-manifest : bool]
  [dry-run : bool])
  (:cold) : i64
  (let
    [resolved-manifest : load.CompilerLoadMaybePath
      (load.compiler-load-select-manifest-path manifest-path has-manifest)]
    (match resolved-manifest
      [(CompilerLoadNoPath) (clean-missing-manifest)]
      [(CompilerLoadSomePath path) (clean-package-from-path path dry-run)])))

(define (clean-cli-options) : String
  "--dry-run --manifest-path <file>")

(define (clean-config-from [idx : i64] [count : i64])
  (:cold) : ResultCleanConfig
  (let
    [args : cli_option.CliArgs
      (cli_option.cli-args "clean" (clean-cli-options) idx count)]
    [source : String ""]
    [has-source : bool false]
    [manifest : String ""]
    [has-manifest : bool false]
    [dry-run : bool false]
    (while (cli_option.cli-args-next! (&mut args))
      (cond
        [(string.eq args.name "--dry-run") (set! dry-run true)]
        [(string.eq args.name "--manifest-path")
          (if has-manifest
            (cli_option.cli-args-fail!
              (&mut args)
              "clean: --manifest-path was provided more than once")
            (begin
              (set! manifest (cli_option.cli-args-value (& args)))
              (set! has-manifest true)))]
        [(cli_option.cli-flag? args.arg)
          (cli_option.cli-args-fail-arg! (&mut args) "clean: unknown flag ")]
        [has-source
          (cli_option.cli-args-fail!
            (&mut args)
            "clean: accepts only one source file")]
        [else
          (set! source (string.copy (& args.arg)))
          (set! has-source true)]))
    (cond
      [args.failed (Err args.error)]
      [(and has-source has-manifest)
        (Err "clean: cannot combine a source file with --manifest-path")]
      [has-source (Ok (Source source dry-run))]
      [else (Ok (Package manifest has-manifest dry-run))])))

(define (clean-run-from [idx : i64] [count : i64])
  (:cold) : i64
  (match (clean-config-from idx count)
    [(Ok config)
      (match config
        [(Source source dry-run) (clean-source source dry-run)]
        [(Package manifest has-manifest dry-run)
          (clean-package manifest has-manifest dry-run)])]
    [(Err message)
      (events.report-error message)
      1]))