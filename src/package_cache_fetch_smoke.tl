;; The real fetch transaction with a local, Git-free checkout transport.
(import build_cli_core as build)
(import cli_event_core as events)
(import compiler_diagnostic as diagnostic)
(import git_acquire_core as acquire)
(import git_acquire_tests as suite)
(import git_checkout_inventory_core as git_inventory)
(import git_checkout_materialize_core as materialize)
(import git_checkout_plan_core as plan)
(import git_object_core as git)
(import package_cache_core as cache)
(import package_cache_inventory as inventory)
(import package_cache_transaction as tx)
(import package_git_events as git_events)
(import package_policy_core as policy)
(import git_checkout_materialize_race_tests as races)
(import stdlib.byte_buf as bytes)
(cfg linux (import stdlib.process))
(import stdlib.fs)
(cfg
  (all linux fs-rooted-linux-test-hooks)
  (import stdlib.fs_rooted_linux as native))
(cfg
  (all windows rooted-windows-test)
  (import stdlib.fs_rooted_windows as native))
(import stdlib.io)
(import stdlib.iterator)
(import stdlib.string)

(define fixture-remote : String
  "https://github.com/example/cache-fixture.git")
(define fixture-commit : String
  "5b2da24ef67b07db1e254f7893041e715bdd496f")

;; Self-contained pack of fixture-commit (src/lib.tl, target/leaf,
;; typelisp.pkg), fed through the scripted protocol v2 peer.
(define fixture-pack : String
  "5041434b0000000200000007900a789c958b410ac2301045f739c5ec0599d1c63620e2aaf7489a3f1868ac84a9f4f816f402bed55bbc670da090943b4ed27915e91588fd45ce3924e0245396e0d50f43828bab3d964663d96c6da0ab7ee58e2dd6d78c6379bee35cf28d84990ebce3a6a5d66286ff2ef76bdc0741123411a706789c3331000285e2a26486ea3e490bbbcb575abca7889c886ad0bce911f193d7042c5b9258949e5ac270485a3b658af5a1d4ef6ef9f783650582cb44b92f191a1898999828945416a4e6641617e81564a733dc29cff02c9cb46fb1e486e7b38fb63cd0dbd622af0b0093ee27e9b404789cd328484cce4e4c4f55d0c84bcc4d5550cacc2b4bcd2bc92faa8c4fcbac28292d4a55d254d0284b2d2acecccf53503204f1b233f352148a4b124b32937332933435b90032ca16f4a002789c33343030333151c8494d4c63d8f6c727893bfd66fc54ab1819218355ab63b72edc0000acaf0c3335789ccb48cdc9c90700062c0215a202789c33343030333151c8c94cd22bc961387bf6c085473be7f31cafb8c2f8e7577216d3fdc56c00eb260f66bb01789cd348494dcbcc4b55d048cc2b2e4f2dd254b052c83433513031d2e402007931079b3a3d3f3f0fc3d8e25fdc5277baaf64eabd075623")

;; Real packs for component rejections (`.git` on all hosts, Windows device
;; name on Windows) and for a tree with 16 + 256 + 4096 directories.
(define (fixture-input [mode : (& str)]) : (Tuple String String)
  (cond
    [(string.eq mode "dotgit")
      (tuple
        "eb80e5c32fec691cf90a21e0a1cfa7425c016fe7"
        "5041434b0000000200000003900a789c958b410ac2301045f739c5ec05999ab17540a4abde234d7f30d0580953e9f12be805fa566ff19e5580545b517fedd4433b014b9a4689cc22ed4dbc88471a232e8d0bab3d974a43de6cada07bfa498f2d94f78c737e7dc29ca70735cc74e22f2e2ea564331cbbdcbf713bab863300a002789c33343030333151d04bcf2c6170b996d47327b39d7d45e942d6f905f235c9335cd70200abe40bf733789c4b4a4c0100024f012867e4d1d8dd4e091f297bf5a3cefcf55e21116def")]
    [(string.eq mode "device")
      (tuple
        "82011dfe3fed349723e1e119f284a79e4bd459a9"
        "5041434b0000000200000003900a789c958b410a83301000ef79c5de0b25d934d640114ffd477077316054c22a3e5fa1fd80739ac38c5666a0d6599218300a898f6fe79bc111354884884190fd8b432b266d3a2e15bef9d0ad327ce4273d1fa9ac133ff3bca7295307ce5a78d80b332ca56455be77997f634e178833bba302789c33343030333151f00bf5d12ba9286170b996d47327b39d7d45e942d6f905f235c9335cd70200cb9c0d0233789c4b4a4c0100024f0128733b24befacb27ab17583a05d77f8d06094bc787")]
    [(string.eq mode "limit")
      (tuple
        "3a83e3d36c9af8883d5fca7f7097a8fcae1338a3"
        "5041434b0000000200000005900a789c958b310ac3300c0077bf427ba15851b163082553ffa1381231c44d304ac9f35b683fd09b6eb8b32602dca59c8862e8bb9848312385094545f84653ea3daa86acd1f161cbd6e0514e3b9ac0a05f19e5e4baaf722dcf17af65be037a0f17ffc1e5add66226ff5deed7b8370ea833bda01e789c33310002854403030641b6f72fae1ebbfb3c54f489e9a359151c5151a5a526505943bcb24678658df1ca9ae09535c52b6b8657d61cafac055e594b7cb28678c3ca106f5819e20d2b43bc61658837ac0cb1871500b71ac433a01e789c333100028544030306dbb6759b2d53ce9a99c4b296dd3cf3964529e0cd1c13a8ac215e5923bcb2c678654df0ca9ae29535c32b6b8e57d602afac253e5943bc61658837ac0cf1869521deb032c41b5686d8c30a00c0cab393a01e789c333100028544030306efa6d8634ea7f3762e4878eafde3daa48edfef3c594ca0b28678658df0ca1ae39535c12b6b8a57d60cafac395e590bbcb296f8640df1869521deb032c41b568678c3ca106f5819620f2b003e4bd4b320789c030000000001a031b655717aa02b3e2af2a48499059a227d47d1")]
    [else
      (tuple (string.copy (& fixture-commit)) (string.copy (& fixture-pack)))]))

(defstruct Mutation
  (stage String)
  (mode String))

(define fixture-mutation : Mutation
  (Mutation "" ""))
(define fixture-abrupt-exit-status : i64
  47)
(define fixture-sentinel-name : String
  "abrupt-exit.sentinel")
(define fixture-sentinel-content : String
  "benign abrupt exit sentinel\n")

(define (require [ok : bool] [message : (& str)]) : unit
  (unless ok (io.panic message)))

(define (expect-io [result : io.ResultIoUnit]) : unit
  (match result
    [(OkIoUnit) unit]
    [(ErrIoUnit error) (io.panic (& (io.error-message error)))]))

(define (fixture-acquire
  [directory : (materialize.Target live)]
  [attempt : (&mut git_events.Attempt)]
  [mode : (& str)]) : build.ResultBuildPackageCheckout
  (set! attempt.step (Checkout))
  (let
    [input (fixture-input mode)]
    [id (tuple-ref input 0)]
    [body (tuple-ref input 1)]
    [interrupt (string.eq mode "observer-cancel")]
    [observe
      (lambda ([event : acquire.Event]) : unit
        (suite.record event)
        (git_events.observe! "fixture" (Branch) event))]
    (suite.v2
      false
      (& id)
      "refs/heads/main"
      (suite.ref-line (string.copy (& id)) "refs/heads/main")
      (& id)
      (& body))
    (suite.clear-events)
    (let
      [report (acquire.new-report)]
      [fetched
        (acquire.acquire
          (acquire.Request
            (git.Branch "refs/heads/main")
            (acquire.Any)
            (acquire.default-limits))
          (& suite.script)
          (&mut report)
          observe)]
      (match (acquire.fetch-checkout!
        fetched
        report
        (plan.v1-limits)
        (materialize.Options false)
        directory
        (lambda ([_at : materialize.Poll]) : bool
          (and interrupt (>= suite.event-count 6)))
        observe)
        [(Ok acquired)
          (when interrupt (io.panic "observer cancellation staged a checkout"))
          (set! attempt.report acquired.report)
          (let
            [encoded
              (match (git_inventory.git-inventory-encode (& acquired.inventory))
                [(Ok value) value]
                [(Err message) (io.panic (& message))])]
            (Ok
              (build.BuildPackageCheckout
                acquired.commit.hex
                acquired.raw
                acquired.inventory
                encoded)))]
        [(Err failure)
          (when
            (string.eq mode "dotgit")
            (require
              (match failure.error
                [(Plan (fields class))
                  (match class
                    [(Component (GitControlName) _) true]
                    [_ false])]
                [_ false])
              "git control name reached checkout")
            (return (Err (OperationalFailure "dotgit rejected"))))
          (when
            (string.eq mode "device")
            (require
              (match failure.error
                [(Plan (fields class))
                  (match class
                    [(Component (DeviceName) _) true]
                    [_ false])]
                [_ false])
              "device name reached checkout")
            (return (Err (OperationalFailure "device rejected"))))
          (when
            (string.eq mode "limit")
            (require
              (match failure.error
                [(Materialize (PinLimit)) true]
                [_ false])
              "pin limit missed")
            (require
              (> failure.report.entries materialize.max-pins)
              "wrong identity budget")
            (return (Err (OperationalFailure "identity budget"))))
          (require
            (and
              interrupt
              (match failure.error
                [(Cancelled) true]
                [_ false]))
            "fixture checkout failed")
          (suite.require-events 123456 6 "observer cancellation events")
          (set! attempt.report failure.report)
          (set! attempt.step (Stopped (Cancelled)))
          (Err (OperationalFailure "fixture checkout interrupted"))]))))

;; Move only the parent, returning its *original* child. A file-only
;; comparison would accept this directory substitution.
(define (replace-parent [stage : (& str)] [junction : bool]) : unit
  (let
    [dir (fs.path-join stage "src")]
    [saved (fs.path-join (& (fs.dirname (& (fs.dirname stage)))) "saved")]
    [child (fs.path-join stage "src/lib.tl")]
    [held (fs.path-join stage "held")]
    (expect-io (fs.try-rename (& child) (& held)))
    (expect-io (fs.try-rename (& dir) (& saved)))
    (if junction
      (begin
        (expect-io
          (fs.try-rename (& held) (& (fs.path-join (& saved) "lib.tl"))))
        (races.make-link (& dir) (& saved)))
      (begin
        (expect-io (fs.try-mkdir (& dir)))
        (expect-io (fs.try-rename (& held) (& child)))))))

(define (replace-file [stage : (& str)] [name : (& str)]) : unit
  (let
    [path (fs.path-join stage name)]
    [copy (fs.path-join stage "copy")]
    [data (io.read-file (string.copy (& path)))]
    (expect-io (io.try-write-file (& copy) (bytes.as-bytes (& data))))
    (expect-io (fs.try-atomic-replace (& copy) (& path)))))

(cfg
  linux
  (define (change-linux-entry [stage : (& str)] [mode : (& str)]) : unit
    (let
      [path (fs.path-join stage "target/leaf")]
      (cond
        [(string.eq mode "mode")
          (require
            (process.result-success?
              (process.output
                (process.command
                  "/bin/chmod"
                  (process.args-cons
                    "+x"
                    (process.args-cons path (process.args-empty))))))
            "change mode")]
        [(string.eq mode "fifo")
          (expect-io (fs.try-remove-file (& path)))
          (require
            (process.result-success?
              (process.output
                (process.command
                  "/usr/bin/mkfifo"
                  (process.args-cons path (process.args-empty)))))
            "create FIFO")]
        [(string.eq mode "device-link")
          (expect-io (fs.try-remove-file (& path)))
          (races.make-link (& path) "/dev/null")]
        [else unit]))))

;; Corrupt completed proofs before the admission callback, or change
;; physical identity alone after that callback, at the first rename poll.
(define (change-completed
  [phase : tx.Checkpoint]
  [stage : (& str)]
  [mode : (& str)]) : unit
  (match phase
    [(ValidateStage)
      (cond
        [(string.eq mode "metadata-mismatch")
          (expect-io
            (cache.package-cache-write-file
              stage
              (& inventory.package-cache-metadata-name)
              "url=https://github.com/x/y.git\n"))]
        [(string.eq mode "commit-mismatch")
          (expect-io
            (cache.package-cache-write-file
              stage
              (& inventory.package-cache-commit-proof-name)
              "wrong commit"))]
        [(string.eq mode "inventory-mismatch")
          (expect-io
            (cache.package-cache-write-file
              stage
              (& inventory.package-cache-inventory-name)
              "wrong inventory"))]
        [(string.eq mode "marker-mismatch")
          (expect-io
            (cache.package-cache-write-file
              stage
              (& inventory.package-cache-complete-marker-name)
              "wrong marker"))]
        [else unit])]
    [(Rename)
      (cond
        [(string.eq mode "late-file") (replace-file stage "target/leaf")]
        [(string.eq mode "late-dir") (replace-parent stage false)]
        [(string.eq mode "late-proof")
          (replace-file stage (& inventory.package-cache-inventory-name))]
        [else unit])]
    [_ unit]))

(define (fixture-populate
  [_alias : String]
  [dep : (& dependency build.BuildGitDependency)]
  [directory : (materialize.Target stage)]
  [stage : String]
  [cancel : (-> tx.Checkpoint bool)]
  [attempt : (&mut attempt git_events.Attempt)]) : build.ResultBuildPackageCheckout
  (let
    [mode (& dep.pin-kind)]
    (when
      (string.eq (& dep.pin-kind) "abrupt-exit")
      ;; The transaction has claimed `stage` before calling the populator. Exit
      ;; the whole process without unwinding so that the claimed stage and its
      ;; sentinel survive exactly as they would after a crash.
      (expect-io
        (cache.package-cache-write-file
          (& stage)
          (& fixture-sentinel-name)
          (& fixture-sentinel-content)))
      (io.platform-exit fixture-abrupt-exit-status))
    (try
      (build.build-package-cache-checkpoint
        cancel
        tx.Checkout
        "fixture"
        (& stage)))
    (let
      [checkout (try (fixture-acquire directory attempt mode))]
      (try
        (build.build-package-cache-checkpoint
          cancel
          tx.ReadRevision
          "fixture"
          (& stage)))
      (when
        (string.eq mode "population-error")
        (return (Err (OperationalFailure "fixture population error"))))
      (when
        (string.eq mode "validation-error")
        (expect-io
          (cache.package-cache-write-file
            (& stage)
            "typelisp.pkg"
            "invalid fixture checkout")))
      (cond
        [(string.eq mode "same-file") (replace-file (& stage) "src/lib.tl")]
        [(string.eq mode "same-dir") (replace-parent (& stage) false)]
        [(string.eq mode "link-dir") (replace-parent (& stage) true)]
        [else (cfg linux (change-linux-entry (& stage) mode) unit)])
      (when
        (inventory.package-cache-inventory-bookkeeping? (& dep.pin-kind))
        (expect-io
          (cache.package-cache-write-file
            (& stage)
            (& dep.pin-kind)
            "preexisting")))
      (when
        (string.eq (& dep.pin-kind) "unexpected-target")
        (expect-io
          (cache.package-cache-write-file (& stage) "target/out" "generated")))
      (when
        (string.eq (& dep.pin-kind) "metadata-error")
        (expect-io
          (fs.try-mkdir
            (&
              (fs.path-join (& stage) (& inventory.package-cache-metadata-name))))))
      (when
        (string.eq (& dep.pin-kind) "marker-error")
        (expect-io
          (fs.try-mkdir
            (&
              (fs.path-join
                (& stage)
                (& inventory.package-cache-complete-marker-name))))))
      (Ok checkout))))

(define (fixture-fetch-with
  [root : (& str)]
  [mode : String]
  [cancel : (-> tx.Checkpoint bool)]
  [flag : (& str)]) : build.ResultBuildCachedGitCheckout
  (let
    [sources : cache.PackageSourceInputs (cache.package-source-inputs-empty)]
    [dep : build.BuildGitDependency
      (build.BuildGitDependency
        (string.copy (& fixture-remote))
        mode
        (string.copy (& fixture-commit)))]
    [fetch-policy : policy.PackagePolicy (policy.package-policy-default)]
    [_applied : String
      (if (string.eq flag "")
        ""
        (policy.package-policy-option! (&mut fetch-policy) flag))]
    (build.build-fetch-github-dependency-cached
      (&mut sources)
      root
      "fixture"
      (& dep)
      (& fixture-commit)
      (& fetch-policy)
      (build.BuildPackageCacheSource cancel fixture-populate))))

(define (fixture-fetch
  [root : (& str)]
  [mode : String]
  [cancel : (-> tx.Checkpoint bool)]) : build.ResultBuildCachedGitCheckout
  (fixture-fetch-with root mode cancel ""))

(define (fixture-abrupt-exit [root : (& str)]) : i64
  (match (fixture-fetch root "abrupt-exit" tx.never-cancelled)
    [(Err failure) (io.panic (& (build.build-package-render-failure failure)))]
    [(Ok _) (io.panic "cache fetch fixture: abrupt exit did not run")]))

(define (fixture-fetch-once [root : (& str)]) : i64
  (match (fixture-fetch root "rev" tx.never-cancelled)
    [(Err failure) (io.panic (& (build.build-package-render-failure failure)))]
    [(Ok checkout)
      (unless
        (string.eq (& checkout.commit) (& fixture-commit))
        (io.panic "cache fetch fixture: fetch observed the wrong commit"))
      0]))

(define (occurrences [text : (& str)] [needle : (& str)]) : i64
  (/
    (-
      (string.string-length text)
      (string.string-length
        (& (string.replace (string.copy text) (string.copy needle) ""))))
    (string.string-length needle)))

;; Fail the next `kind` syscall with `errno-code`, and optionally also the next
;; close after it.
(cfg
  (all linux fs-rooted-linux-test-hooks)
  (define (fixture-fail-next! [kind : i64] [errno-code : i64] [close : bool]) : unit
    (native.linux-rooted-test-fail-on!
      kind
      (+ (native.linux-rooted-test-call-count kind) 1)
      errno-code)
    (when
      close
      (let
        [closing native.fs-linux-rooted-syscall-kind-close]
        (native.linux-rooted-test-also-fail-on!
          closing
          (+ (native.linux-rooted-test-call-count closing) 1)
          5)))))

;; `claim` fails the reopen after mkdir, and `rollback` substitutes a symlink
;; that also prevents removing the claimed directory by name. `parent` fails
;; the mode of a newly created staging parent and the close that discards it,
;; `parent-closed` only its mode.
(cfg
  (all linux fs-rooted-linux-test-hooks)
  (define (fixture-claim [root : (& str)] [mode : (& str)]) : i64
    (events.enable! false)
    (let
      [race (string.eq mode "rollback")]
      [close (string.eq mode "parent")]
      [parent (or close (string.eq mode "parent-closed"))]
      (match (fixture-fetch
        root
        "rev"
        (lambda ([phase : tx.Checkpoint]) : bool
          (match phase
            [(StagingParent)
              (when
                parent
                (fixture-fail-next!
                  native.fs-linux-rooted-syscall-kind-fchmod
                  1
                  close))]
            [(Begin)
              (cond
                [race (native.linux-rooted-test-enable-mkdir-race!)]
                [parent unit]
                [else
                  (fixture-fail-next!
                    native.fs-linux-rooted-syscall-kind-openat2
                    5
                    false)])]
            [_ unit])
          false))
        [(Ok _) (io.panic "unexpected stage claim")]
        [(Err failure)
          (let
            [message (build.build-package-render-failure failure)]
            (if parent
              (begin
                (require
                  (=
                    (occurrences
                      (& message)
                      "open cache parent: mode change failed")
                    1)
                  "missing staging parent failure")
                (require
                  (=
                    (occurrences (& message) "close failed")
                    (if close
                      1
                      0))
                  "wrong staging parent close diagnostic")
                (require
                  (or
                    (not close)
                    (string.contains
                      (& message)
                      "cache parent close: close failed"))
                  "missing staging parent close failure"))
              (begin
                (require
                  (string.contains (& message) "claim cache stage:")
                  "missing claim failure")
                (require
                  (=
                    race
                    (string.contains (& message) "roll back cache stage claim:"))
                  "wrong rollback diagnostic")))
            0)]))))

(cfg
  (any (all linux fs-rooted-linux-test-hooks) (all windows rooted-windows-test))
  (define (interrupt-and-fail-close [phase : tx.Checkpoint]) : bool
    ;; The first close on this exit drains a recorded checkout file.
    (match phase
      [(ValidateInventory)
        (cfg
          windows
          (native.inject! native.FlushAndClose)
          (fixture-fail-next! native.fs-linux-rooted-syscall-kind-close 5 false))
        true]
      [_ false])))

(define (fixture-observer-cancel [root : (& str)]) : i64
  (events.enable! false)
  (match (fixture-fetch root "observer-cancel" tx.never-cancelled)
    [(Ok _) (io.panic "observer cancellation published")]
    [(Err failure)
      (require
        (string.contains
          (& (build.build-package-render-failure failure))
          "fixture checkout interrupted")
        "observer cancellation diagnostic")
      0]))

(define (print-stage-error
  [result : build.ResultBuildPackageString]
  [stage : (& str)]) : unit
  (match (build.build-package-cache-public-result result stage)
    [(Err failure) (build.build-package-print-failure failure)]
    [(Ok _) (io.panic "wanted a stage error")]))

;; Exercise loader normalization and multiple occurrences in one error
;; on both hosts. Policy errors have a display path but no source bytes.
(define (fixture-diagnostics [root : (& str)] [json : bool]) : i64
  (when json (events.enable! false))
  (let
    [stage "project\\target\\.\\_staging\\dep-1234-1"]
    [paths (fs.string-vector-new)]
    [_ (fs.string-vector-push! (&mut paths) "missing")]
    (print-stage-error
      (build.build-package-fetched-search-paths
        (& stage)
        "pkg"
        "search-paths"
        (& paths))
      (& stage))
    (let
      [mixed "project/target\\_staging/dep-1234-1"]
      [raw
        (diagnostic.compiler-diagnostic-package-at-start
          DependencyPolicy
          "project/target/_staging/dep-1234-1/typelisp.pkg"
          "project\\target\\.\\_staging\\dep-1234-1 and project/target\\_staging/dep-1234-1")]
      [labelled
        (diagnostic.compiler-diagnostic-with-secondary
          (& raw)
          (diagnostic.CompilerDiagnosticSpan (string.copy (& mixed)) 1 1 1 1)
          (CompilerDiagnosticSomeString (string.copy (& stage))))]
      [fix
        (diagnostic.compiler-diagnostic-fix-new
          (string.copy (& mixed))
          CompilerDiagnosticUnspecified
          (diagnostic.compiler-diagnostic-text-edit-single
            (diagnostic.compiler-diagnostic-text-edit-new
              (diagnostic.CompilerDiagnosticSpan
                (string.copy (& stage))
                1
                1
                1
                1)
              (string.copy (& mixed)))))]
      [diag
        (diagnostic.compiler-diagnostic-with-fix
          (diagnostic.compiler-diagnostic-with-note
            (diagnostic.compiler-diagnostic-with-help
              (& labelled)
              (string.copy (& stage)))
            mixed)
          (& fix))]
      (print-stage-error (Err (build.PackageFailure (box diag))) (& stage))))
  (match (fixture-fetch root "metadata-error" tx.never-cancelled)
    [(Err failure) (build.build-package-print-failure failure)]
    [(Ok _) (io.panic "wanted a proof failure")])
  0)

(define (fixture-subprocess [mode : String] [root : String]) : i64
  (cfg
    (all linux fs-rooted-linux-test-hooks)
    (when
      (or
        (string.eq (& mode) "claim")
        (string.eq (& mode) "rollback")
        (string.eq (& mode) "parent")
        (string.eq (& mode) "parent-closed"))
      (return (fixture-claim (& root) (& mode))))
    unit)
  (when
    (or (string.eq (& mode) "diagnostics") (string.eq (& mode) "human"))
    (return (fixture-diagnostics (& root) (string.eq (& mode) "diagnostics"))))
  (when
    (string.eq (& mode) "observer-cancel")
    (return (fixture-observer-cancel (& root))))
  (if (string.eq (& mode) "abrupt-exit")
    (fixture-abrupt-exit (& root))
    (if (string.eq (& mode) "fetch")
      (fixture-fetch-once (& root))
      (io.panic "cache fetch fixture: unknown mode\n"))))

(define (expect-empty-stage [path : (& str)]) : unit
  (match (fs.try-read-dir path)
    [(OkIoStringVector names)
      (require
        (= (fs.string-vector-len (& names)) 0)
        "fetch left a stage behind")]
    [(ErrIoStringVector (IoNotFound _)) unit]
    [(ErrIoStringVector error) (io.panic (& (io.error-message error)))]))

(define (expect-fetch-failure
  [base : (& str)]
  [label : (& str)]
  [mode : String]
  [cancel : (-> tx.Checkpoint bool)]
  [expected : (& str)]) : unit
  (let
    [root : String (fs.path-join base label)]
    [cache-root : String (cache.package-cache-default-root (& root))]
    [key : cache.PackageCacheKey
      (cache.PackageCacheKey
        (string.copy (& fixture-remote))
        (string.copy (& fixture-commit)))]
    [entry : String (cache.package-cache-entry-path (& cache-root) (& key))]
    (expect-io (fs.try-mkdir (& root)))
    (let
      [stage
        (fs.path-join
          (& (cache.package-cache-staging-root (& cache-root)))
          (& (tx.stage-component 1)))]
      (set! fixture-mutation (Mutation stage (string.copy (& mode))))
      (match (fixture-fetch
        (& root)
        (string.copy (& mode))
        (lambda ([phase : tx.Checkpoint]) : bool
          (change-completed
            phase
            (& fixture-mutation.stage)
            (& fixture-mutation.mode))
          (cancel phase)))
        [(Err failure)
          (let
            [message : String (build.build-package-render-failure failure)]
            (cfg
              (all windows rooted-windows-test)
              (when
                (string.eq label "close-entry")
                ;; This Win32 hook fails every close, including the first
                ;; child removed during rollback. Check the independent error
                ;; and recover only this attempt's unpublished directory.
                (native.inject! native.Normal)
                (require
                  (string.contains
                    (& message)
                    "cache stage cleanup close: close failed")
                  "cleanup close failure missing")
                (expect-io
                  (fs.try-rename
                    (& fixture-mutation.stage)
                    (& (fs.path-join (& root) "abandoned"))))))
            (when
              (string.eq label "close-entry")
              (require
                (string.contains (& message) "cancelled")
                "close masked cancellation"))
            (require
              (not (string.contains (& message) "_staging"))
              "disclosed staging path")
            (unless
              (string.contains (& message) expected)
              (io.panic (& message))))]
        [(Ok _)
          (io.panic
            (&
              (string.concat3-borrowed
                "interrupted "
                label
                " fetch returned success")))]))
    (when
      (string.eq (& mode) "link-dir")
      (require
        (fs.regular-file-matches?
          (& (fs.path-join (& cache-root) "saved/lib.tl"))
          27
          false)
        "cleanup followed a link"))
    (require
      (not (io.file-exists? (fs.path-join (& root) "typelisp.lock")))
      "failed fetch published a lock")
    (expect-empty-stage (& (cache.package-cache-staging-root (& cache-root))))
    (require
      (not (io.file-exists? (string.copy (& entry))))
      "interrupted fetch exposed a cache entry")
    (match (fixture-fetch (& root) "rev" tx.never-cancelled)
      [(Err failure)
        (io.panic (& (build.build-package-render-failure failure)))]
      [(Ok checkout)
        (require
          (string.eq (& checkout.commit) (& fixture-commit))
          "wrong retry commit")])
    (match (cache.package-cache-entry-state (& entry) (& key))
      [(CompleteHit _) unit]
      [_ (io.panic "retry failed to publish a reusable entry")])
    (expect-empty-stage (& (cache.package-cache-staging-root (& cache-root))))))

(define (expect-policy-failure
  [root : (& str)]
  [flag : (& str)]
  [expected : (& str)]) : unit
  (match (fixture-fetch-with root "rev" tx.never-cancelled flag)
    [(Err failure)
      (let
        [message : String (build.build-package-render-failure failure)]
        (unless
          (and
            (string.contains (& message) expected)
            (string.contains (& message) (& fixture-commit))
            (string.contains (& message) "`fixture`")
            (not (string.contains (& message) (& fixture-remote))))
          (io.panic (& message))))]
    [(Ok _) (io.panic "policy fetch fixture: fetch succeeded")]))

;; `--offline` neither fetches a missing entry nor repairs a corrupt one, and
;; names alias, commit, and entry without the remote. `--frozen` creates no
;; cache root or entry, and replays a complete entry with its existing guard
;; and lease without changing the listing.
(define (fixture-policy-suite [base : (& str)]) : unit
  (let
    [root : String (fs.path-join base "policy")]
    [cache-root : String (cache.package-cache-default-root (& root))]
    [key : cache.PackageCacheKey
      (cache.PackageCacheKey
        (string.copy (& fixture-remote))
        (string.copy (& fixture-commit)))]
    [entry : String (cache.package-cache-entry-path (& cache-root) (& key))]
    (expect-io (fs.try-mkdir (& root)))
    (expect-policy-failure (& root) "--frozen" "is missing; --frozen")
    (require
      (not (io.file-exists? (string.copy (& cache-root))))
      "frozen fetch created the cache root")
    (expect-policy-failure (& root) "--offline" "is missing; --offline")
    (require
      (not (io.file-exists? (string.copy (& entry))))
      "offline fetch populated the cache")
    (match (fixture-fetch (& root) "rev" tx.never-cancelled)
      [(Err failure)
        (io.panic (& (build.build-package-render-failure failure)))]
      [(Ok _) unit])
    (expect-io
      (cache.package-cache-write-file (& entry) "target/out" "generated"))
    (let
      [parent : String (fs.dirname (& entry))]
      [before : String (fixture-listing (& parent))]
      (match (fixture-fetch-with (& root) "rev" tx.never-cancelled "--frozen")
        [(Err failure)
          (io.panic (& (build.build-package-render-failure failure)))]
        [(Ok checkout)
          (require
            (string.eq (& checkout.commit) (& fixture-commit))
            "frozen fetch observed the wrong commit")])
      (require
        (string.eq (& before) (& (fixture-listing (& parent))))
        "frozen fetch changed the cache listing"))
    (expect-io (cache.package-cache-write-file (& entry) "target/leaf" "world"))
    (expect-policy-failure (& root) "--offline" "is corrupt")
    (expect-io (cache.package-cache-write-file (& entry) "target/leaf" "hello"))
    (expect-io (fs.try-remove-file (& (fs.path-join (& entry) "src/lib.tl"))))
    (expect-policy-failure (& root) "--offline" "is corrupt")
    (require
      (io.file-exists? (string.copy (& entry)))
      "offline fetch moved a corrupt entry")))

(define (fixture-listing [path : (& str)]) : String
  (match (fs.try-read-dir path)
    [(OkIoStringVector names)
      (let
        [out : String ""]
        (for [index (iterator.range 0 (fs.string-vector-len (& names)))]
          (set!
            out
            (string.concat3-borrowed
              (& out)
              (& (fs.string-vector-get (& names) index ""))
              "\n")))
        out)]
    [(ErrIoStringVector error) (io.panic (& (io.error-message error)))]))

(define (remove-temp-tree [path : (& str)]) : unit
  (match (fs.try-file-kind-no-follow path)
    [(ErrFsFileKind error)
      (if (io.error-not-found? error)
        unit
        (expect-io (fs.try-remove-dir-if-exists path)))]
    [(OkFsFileKind kind)
      (match kind
        [(FsFileDirectory)
          (match (fs.try-read-dir path)
            [(OkIoStringVector entries)
              (for [index (iterator.range 0 (fs.string-vector-len (& entries)))]
                (let
                  [name : String (fs.string-vector-get (& entries) index "")]
                  (unless
                    (or
                      (string.eq (& name) "")
                      (string.eq (& name) ".")
                      (string.eq (& name) ".."))
                    (let
                      [child : String (fs.path-join path (& name))]
                      (remove-temp-tree (& child))))))]
            [(ErrIoStringVector error) (io.panic (& (io.error-message error)))])
          (expect-io (fs.try-remove-dir-if-exists path))]
        [(FsFileOther)
          (match (fs.try-remove-file-if-exists path)
            [(OkIoUnit) unit]
            [(ErrIoUnit _) (expect-io (fs.try-remove-dir-if-exists path))])]
        [(FsFileRegular) (expect-io (fs.try-remove-file-if-exists path))])]))

(define (fixture-suite) : i64
  (let
    [root : String
      (match (fs.try-create-temp-dir "typelisp-cache-fetch")
        [(OkIoString path) path]
        [(ErrIoString error) (io.panic (& (io.error-message error)))])]
    [phases : (Array tx.Checkpoint 15)
      (array
        tx.Root
        tx.DestinationParent
        tx.StagingParent
        tx.Begin
        tx.Populate
        tx.Checkout
        tx.ReadRevision
        tx.ReadProof
        tx.ValidateCheckout
        tx.ValidateInventory
        tx.Metadata
        tx.Marker
        tx.ValidateStage
        tx.LockSlot
        tx.Rename)]
    (for [i (iterator.range 0 (array-length phases))]
      (let
        [phase : tx.Checkpoint (array-ref phases i)]
        [label : String (tx.cancel-message phase)]
        (expect-fetch-failure
          (& root)
          (& label)
          "rev"
          (lambda ([at : tx.Checkpoint]) : bool
            (string.eq (& (tx.cancel-message at)) (& (tx.cancel-message phase))))
          (match phase
            [(or (Metadata) (Marker)) "interrupted"]
            [_ "cancelled"]))))
    (expect-fetch-failure
      (& root)
      "population-error"
      "population-error"
      tx.never-cancelled
      "fixture population error")
    (expect-fetch-failure
      (& root)
      "validation-error"
      "validation-error"
      tx.never-cancelled
      "checkout inventory:")
    (expect-fetch-failure
      (& root)
      "metadata-error"
      "metadata-error"
      tx.never-cancelled
      "write cache proof")
    (expect-fetch-failure
      (& root)
      "marker-error"
      "marker-error"
      tx.never-cancelled
      "write cache proof")
    (let
      [proofs
        (array
          (string.copy (& inventory.package-cache-commit-proof-name))
          (string.copy (& inventory.package-cache-inventory-name))
          (string.copy (& inventory.package-cache-metadata-name))
          (string.copy (& inventory.package-cache-complete-marker-name)))]
      (for [name (& proofs)]
        (expect-fetch-failure
          (& root)
          name
          (string.copy name)
          tx.never-cancelled
          "already exists")))
    (expect-fetch-failure
      (& root)
      "unexpected-target"
      "unexpected-target"
      tx.never-cancelled
      "unexpected checkout entries")
    (for [name
      (array "same-file" "same-dir" "late-file" "late-dir" "late-proof")]
      (expect-fetch-failure
        (& root)
        (& name)
        (string.copy (& name))
        tx.never-cancelled
        "identity"))
    (expect-fetch-failure
      (& root)
      "link-dir"
      "link-dir"
      tx.never-cancelled
      "checkout directory")
    (cfg
      linux
      (for [name (array "mode" "fifo" "device-link")]
        (expect-fetch-failure
          (& root)
          (& name)
          (string.copy (& name))
          tx.never-cancelled
          "changed file")))
    (for [name
      (array "metadata-mismatch" "inventory-mismatch" "marker-mismatch")]
      (expect-fetch-failure
        (& root)
        (& name)
        (string.copy (& name))
        tx.never-cancelled
        "mismatch"))
    (expect-fetch-failure
      (& root)
      "commit-mismatch"
      "commit-mismatch"
      tx.never-cancelled
      "commit proof")
    (expect-fetch-failure
      (& root)
      "dotgit"
      "dotgit"
      tx.never-cancelled
      "dotgit rejected")
    (cfg
      windows
      (expect-fetch-failure
        (& root)
        "device"
        "device"
        tx.never-cancelled
        "device rejected"))
    (expect-fetch-failure
      (& root)
      "limit"
      "limit"
      tx.never-cancelled
      "identity budget")
    (cfg
      (any
        (all linux fs-rooted-linux-test-hooks)
        (all windows rooted-windows-test))
      (expect-fetch-failure
        (& root)
        "close-entry"
        "rev"
        interrupt-and-fail-close
        "checkout identity close: close failed"))
    (fixture-policy-suite (& root))
    (remove-temp-tree (& root))
    42))

(define (main) : i64
  (let
    [argc : i64 (io.arg-count)]
    (if (= argc 1)
      (fixture-suite)
      (if (= argc 3)
        (fixture-subprocess (io.arg 1) (io.arg 2))
        (io.panic "cache fetch fixture: expected <mode> <root>\n")))))