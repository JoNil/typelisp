;; clean_cli_core.tl - Selfhost clean command logic.
;;
;; Removes deterministic TypeLisp build artifacts. Source-file cleanup targets
;; default source-adjacent outputs; package cleanup enumerates all profile
;; directories under `target/` through rooted handles without following
;; symlinks or reparse points, removes only exact package-owned `.generation`
;; records, conventional views, and non-active private stages, and reclaims
;; `.generations/<64-hex>` only when proved unreachable from every surviving
;; `.generation` record (failing closed on malformed/unreadable surviving
;; records and preserving sibling packages and active consumer snapshots).
(import stdlib.iterator)
(import stdlib.io)
(import stdlib.fs)
(import stdlib.fs_rooted as rooted)
(import stdlib.vector)
(import (vector.vector String) as svec)
(import build_cli_core)
(import build_package_generation as pg)
(import build_artifact_generation as gen)
(import build_run_core as build_run)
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

(define (clean-emit-removed [path : (& str)])
  (:cold) : unit
  (when
    (events.enabled?)
    (with-scratch
      (let
        [out : events.EventRecord (events.begin-record "artifact-removed")]
        (events.string-field (&mut out) "path" path)
        (events.finish-record! out))))
  (clean-report false (string.copy path)))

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

(define (clean-add-runtime-names!
  [files : (&mut svec.Vec)]
  [records : (&mut svec.Vec)]
  [base : String]
  [pdb? : bool])
  (:cold) : unit
  (let
    [rec : String (pg.record-path (& base))]
    (svec.push-ref! files (string.copy (& base)))
    (when
      pdb?
      (svec.push-ref! files (build_cli_core.build-package-pdb-path (& base))))
    (svec.push-ref!
      files
      (build_cli_core.build-package-runtime-fingerprint-path (& base)))
    (svec.push-ref! files (string.copy (& rec)))
    (svec.push-ref! records rec)
    (svec.push-ref! files (build_cli_core.build-package-lint-stamp-path base))))

(define (clean-owned-names [name : (& str)] [deps? : bool])
  (:cold) : (Tuple svec.Vec svec.Vec)
  (let
    [files : svec.Vec (svec.new)]
    [records : svec.Vec (svec.new)]
    (svec.push-ref! (&mut files) (str_cat.str-cat (string.copy name) ".s"))
    (svec.push-ref! (&mut files) (str_cat.str-cat (string.copy name) ".o"))
    (svec.push-ref! (&mut files) (str_cat.str-cat (string.copy name) ".obj"))
    (unless
      deps?
      (clean-add-runtime-names!
        (&mut files)
        (&mut records)
        (string.copy name)
        false)
      (clean-add-runtime-names!
        (&mut files)
        (&mut records)
        (str_cat.str-cat (string.copy name) ".exe")
        true))
    (clean-add-runtime-names!
      (&mut files)
      (&mut records)
      (str_cat.str-cat "lib" (string.copy name) ".a")
      false)
    (clean-add-runtime-names!
      (&mut files)
      (&mut records)
      (str_cat.str-cat (string.copy name) ".lib")
      false)
    (unless
      deps?
      (svec.push-ref! (&mut files) (str_cat.str-cat (string.copy name) ".tlci"))
      (svec.push-ref! (&mut files) (str_cat.str-cat (string.copy name) ".tli")))
    (svec.push-ref! (&mut files) (str_cat.str-cat (string.copy name) ".h"))
    (svec.push-ref!
      (&mut files)
      (str_cat.str-cat (string.copy name) ".c-abi-manifest"))
    (tuple files records)))

(define (clean-names-contain?
  [entries : (& (__tl_dyn-array String))]
  [target : (& str)])
  (:cold) : bool
  (any? [entry entries]
    (string.eq entry target)))

(define (clean-deps-has-package-work?
  [dir : (& rooted.Directory)]
  [name : (& str)])
  (:cold) : bool
  (with
    ([deps-root
        (rooted.reopen-directory dir "deps" rooted.never-cancelled)
        rooted.drop-directory])
    (match (gen.dir-outcome (& deps-root))
      [(NotFound) false]
      [(Ok)
        (let
          [work? : bool
            (match (gen.list-names (& deps-root))
              [(Unlisted) true]
              [(Listed entries)
                (let
                  [owned (clean-owned-names name true)]
                  [files (tuple-ref owned 0)]
                  (any? [entry (& entries)]
                    (or
                      (string.eq entry ".generations")
                      (svec.contains? (& files) entry)
                      (pg.is-non-active-root-stage-name? entry))))])]
          (gen.close-dir! (&mut deps-root))
          work?)]
      [_ true])))

(define (clean-dir-has-package-work?
  [dir : (& rooted.Directory)]
  [name : (& str)])
  (:cold) : bool
  (match (gen.list-names dir)
    [(Unlisted) true]
    [(Listed entries)
      (let
        [owned (clean-owned-names name false)]
        [files (tuple-ref owned 0)]
        (any? [entry (& entries)]
          (or
            (string.eq entry ".generations")
            (and
              (string.eq entry "deps")
              (clean-deps-has-package-work? dir name))
            (svec.contains? (& files) entry)
            (pg.is-non-active-root-stage-name? entry))))]))

(define (clean-lock-path-safe? [path : (& str)])
  (:cold) : bool
  (match (fs.try-file-kind-no-follow path)
    [(ErrFsFileKind error) (io.error-not-found? error)]
    [(OkFsFileKind kind) (fs.file-kind-regular? kind)]))

(define (clean-report-gen-entry
  [path : String]
  [dry-run : bool]
  [_is-dir : bool])
  (:cold) : unit
  (if dry-run
    (clean-report true path)
    (clean-emit-removed (& path))))

(defstruct CleanDirResult
  (status i64)
  (touched bool)
  (empty-after bool))

(define (clean-one-package-dir!
  [dir-root : (& rooted.Directory)]
  [dir-display : (& str)]
  [name : (& str)]
  [deps? : bool]
  [dry-run : bool]
  [deps-removed? : bool])
  (:cold) : CleanDirResult
  (let
    [entries : (__tl_dyn-array String)
      (match (gen.list-names dir-root)
        [(Listed es) es]
        [(Unlisted)
          (events.report-error
            (str_cat.str-cat
              "clean: failed to list directory "
              (string.copy dir-display)))
          (return (CleanDirResult 1 false false))])]
    [owned (clean-owned-names name deps?)]
    [owned-files : svec.Vec (tuple-ref owned 0)]
    [owned-records : svec.Vec (tuple-ref owned 1)]
    [status : i64 0]
    [touched : bool false]
    [gens-existed : bool (clean-names-contain? (& entries) ".generations")]
    (pg.sort-names! (&mut entries))
    ;; 1. Delete ONLY exact package-owned records and conventional views.
    (for [i (iterator.range 0 (svec.len (& owned-files)))]
      (let
        [fname : String (svec.get (& owned-files) i "")]
        (when
          (clean-names-contain? (& entries) (& fname))
          (let
            [display : String
              (load.compiler-load-join-root-path
                (string.copy dir-display)
                (string.copy (& fname)))]
            (if dry-run
              (begin
                (clean-report true display)
                (set! touched true))
              (match (gen.checked-outcome
                (rooted.unlink-entry! dir-root (& fname) rooted.never-cancelled))
                [(Ok)
                  (clean-emit-removed (& display))
                  (set! touched true)]
                [(NotFound) unit]
                [_
                  (events.report-error
                    (str_cat.str-cat "clean: failed to remove file " display))
                  (set! status 1)]))))))
    ;; 2. Sweep non-active private stages directly in this directory.
    (for [entry (& entries)]
      (when
        (pg.is-non-active-root-stage-name? entry)
        (let
          [display : String
            (load.compiler-load-join-root-path
              (string.copy dir-display)
              (string.copy entry))]
          (if dry-run
            (begin
              (clean-report true display)
              (set! touched true))
            (let
              [ok : bool
                (if (gen.record-stage? entry ".generation")
                  (gen.remove-file-in! dir-root entry)
                  (pg.remove-stage-in! dir-root entry))]
              (if ok
                (begin
                  (clean-emit-removed (& display))
                  (set! touched true))
                (begin
                  (events.report-error
                    (str_cat.str-cat "clean: failed to remove stage " display))
                  (set! status 1))))))))
    ;; 3. Reclaim unreachable `.generations/<64-hex>` and non-active stages
    ;;    only after proving unreachability from every surviving `.generation`
    ;;    record (fail-closed on malformed surviving records; never touch
    ;;    active `.tl-snap-*` consumer snapshots or follow symlinks).
    (let
      [gens-removed? : bool
        (match (pg.clean-generations-in!
          dir-root
          dir-display
          (& owned-records)
          dry-run
          clean-report-gen-entry)
          [(CleanGenOk removed-or-absent)
            (when gens-existed (set! touched true))
            removed-or-absent]
          [(CleanGenUnsafe bad-path)
            (events.report-error
              (str_cat.str-cat
                "clean: refusing unsafe generations path "
                bad-path))
            (set! status 1)
            false]
          [(CleanGenFailed bad-path)
            (events.report-error
              (str_cat.str-cat "clean: failed to clean generations " bad-path))
            (set! status 1)
            false])]
      [empty-after? : bool
        (if dry-run
          (all? [entry (& entries)]
            (or
              (svec.contains? (& owned-files) entry)
              (pg.is-non-active-root-stage-name? entry)
              (and (string.eq entry ".generations") gens-removed?)
              (and (not deps?) (string.eq entry "deps") deps-removed?)))
          (pg.empty-dir? dir-root))]
      (CleanDirResult status touched empty-after?))))

(define (clean-profile-dir-unlocked
  [target-root : (& rooted.Directory)]
  [profile-display : (& str)]
  [profile-name : (& str)]
  [name : (& str)]
  [dry-run : bool]
  [known-profile? : bool])
  (:cold) : i64
  (let
    [status : i64 0]
    [remove-profile? : bool false]
    (with
      ([profile-root
          (rooted.reopen-directory
            target-root
            profile-name
            rooted.never-cancelled)
          rooted.drop-directory])
      (match (gen.dir-outcome (& profile-root))
        [(NotFound) (return 0)]
        [(or (UnsafeResolution) (WrongKind))
          (events.report-error
            "clean: refusing unsafe package output directory")
          (return 1)]
        [(Ok)
          (let
            [deps-display : String
              (load.compiler-load-join-root-path
                (string.copy profile-display)
                "deps")]
            [deps-removed? : bool true]
            [deps-touched? : bool false]
            [remove-deps? : bool false]
            ;; Clean `<profile>/deps` first so empty `deps` is removed before
            ;; checking whether `<profile>` itself is empty.
            (with
              ([deps-root
                  (rooted.reopen-directory
                    (& profile-root)
                    "deps"
                    rooted.never-cancelled)
                  rooted.drop-directory])
              (match (gen.dir-outcome (& deps-root))
                [(NotFound) unit]
                [(or (UnsafeResolution) (WrongKind))
                  (events.report-error
                    "clean: refusing unsafe package output directory")
                  (set! status 1)
                  (set! deps-removed? false)]
                [(Ok)
                  (let
                    [dres : CleanDirResult
                      (clean-one-package-dir!
                        (& deps-root)
                        (& deps-display)
                        name
                        true
                        dry-run
                        true)]
                    (set! status (clean-merge-status status dres.status))
                    (set! deps-touched? dres.touched)
                    (if (and
                      (= dres.status 0)
                      dres.empty-after
                      (or known-profile? dres.touched))
                      (set! remove-deps? true)
                      (set! deps-removed? false))
                    (gen.close-dir! (&mut deps-root)))]
                [_
                  (events.report-error
                    (str_cat.str-cat
                      "clean: failed to inspect directory "
                      (string.copy (& deps-display))))
                  (set! status 1)
                  (set! deps-removed? false)]))
            (when
              remove-deps?
              (if dry-run
                (begin
                  (clean-report true (string.copy (& deps-display)))
                  (set! deps-touched? true))
                (match (gen.checked-outcome
                  (rooted.remove-empty-directory!
                    (& profile-root)
                    "deps"
                    rooted.never-cancelled))
                  [(Ok)
                    (clean-emit-removed (& deps-display))
                    (set! deps-touched? true)]
                  [(NotFound) unit]
                  [_ (set! deps-removed? false)])))
            (let
              [pres : CleanDirResult
                (clean-one-package-dir!
                  (& profile-root)
                  profile-display
                  name
                  false
                  dry-run
                  deps-removed?)]
              (set! status (clean-merge-status status pres.status))
              (when
                (and
                  (= status 0)
                  pres.empty-after
                  (or known-profile? pres.touched deps-touched?))
                (set! remove-profile? true)))
            (gen.close-dir! (&mut profile-root)))]
        [_
          (events.report-error
            (str_cat.str-cat
              "clean: failed to inspect directory "
              (string.copy profile-display)))
          (return 1)]))
    (when
      remove-profile?
      (if dry-run
        (clean-report true (string.copy profile-display))
        (match (gen.checked-outcome
          (rooted.remove-empty-directory!
            target-root
            profile-name
            rooted.never-cancelled))
          [(Ok) (clean-emit-removed profile-display)]
          [_ unit])))
    status))

(define (clean-profile-dir
  [target-root : (& rooted.Directory)]
  [target-display : (& str)]
  [profile-name : (& str)]
  [name : (& str)]
  [dry-run : bool])
  (:cold) : i64
  (when
    (or
      (not (gen.safe-component? profile-name))
      (string.eq profile-name "typelisp")
      (string.eq profile-name "doc")
      (string.is-string-prefix-at profile-name "." 0)
      (gen.has-suffix? profile-name ".typelisp-artifact.lock"))
    (return 0))
  (let
    [known-profile? : bool
      (or (string.eq profile-name "dev") (string.eq profile-name "release"))]
    [profile-display : String
      (load.compiler-load-join-root-path
        (string.copy target-display)
        (string.copy profile-name))]
    [has-work? : bool false]
    (with
      ([probe
          (rooted.reopen-directory
            target-root
            profile-name
            rooted.never-cancelled)
          rooted.drop-directory])
      (match (gen.dir-outcome (& probe))
        [(NotFound) (return 0)]
        [(WrongKind)
          (if (and
            (not known-profile?)
            (match (fs.try-file-kind-no-follow (& profile-display))
              [(OkFsFileKind kind) (fs.file-kind-regular? kind)]
              [(ErrFsFileKind error) (io.error-not-found? error)]))
            (return 0)
            (begin
              (events.report-error
                "clean: refusing unsafe package output directory")
              (return 1)))]
        [(UnsafeResolution)
          (events.report-error
            "clean: refusing unsafe package output directory")
          (return 1)]
        [(Ok)
          (set!
            has-work?
            (or known-profile? (clean-dir-has-package-work? (& probe) name)))
          (gen.close-dir! (&mut probe))]
        [_
          (events.report-error
            "clean: failed to inspect package output directory")
          (return 1)]))
    (unless has-work? (return 0))
    (begin
      (when
        dry-run
        (return
          (clean-profile-dir-unlocked
            target-root
            (& profile-display)
            profile-name
            name
            true
            known-profile?)))
      (let
        [guard : String
          (build_cli_core.build-package-profile-lock-path (& profile-display))]
        (unless
          (clean-lock-path-safe? (& guard))
          (events.report-error
            "clean: refusing unsafe package artifact lock path")
          (return 1))
        (let
          [lock : fs.FsFileLock
            (match (fs.file-lock-acquire (& guard))
              [(OkFsFileLock value) value]
              [(ErrFsFileLock error)
                (return
                  (clean-report-error
                    "clean: failed to lock package outputs "
                    (& profile-display)
                    error))])]
          [status : i64
            (clean-profile-dir-unlocked
              target-root
              (& profile-display)
              profile-name
              name
              false
              known-profile?)]
          (match (fs.file-lock-release lock)
            [(OkIoUnit) status]
            [(ErrIoUnit error)
              (clean-report-error
                "clean: failed to unlock package outputs "
                (& profile-display)
                error)]))))))

(define (clean-package-all-profiles
  [manifest-dir : String]
  [name : String]
  [dry-run : bool])
  (:cold) : i64
  (let
    [target-display : String
      (load.compiler-load-join-root-path manifest-dir "target")]
    [status : i64 0]
    (with
      ([target-root (gen.inspect-root (& target-display)) rooted.drop-directory])
      (match (gen.dir-outcome (& target-root))
        [(NotFound) (return 0)]
        [(Ok)
          (let
            [entries : (__tl_dyn-array String)
              (match (gen.list-names (& target-root))
                [(Listed es) es]
                [(Unlisted)
                  (gen.close-dir! (&mut target-root))
                  (events.report-error
                    (str_cat.str-cat
                      "clean: failed to list package target directory "
                      target-display))
                  (return 1)])]
            (pg.sort-names! (&mut entries))
            (for [entry (& entries)]
              (set!
                status
                (clean-merge-status
                  status
                  (clean-profile-dir
                    (& target-root)
                    (& target-display)
                    entry
                    (& name)
                    dry-run))))
            (gen.close-dir! (&mut target-root)))]
        [_
          (events.report-error
            "clean: refusing unsafe package target directory")
          (return 1)]))
    status))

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
            (clean-package-all-profiles manifest-dir name dry-run)))])))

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