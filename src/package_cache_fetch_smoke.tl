;; The real fetch transaction with a local, Git-free checkout transport.
(import build_cli_core as build)
(import cli_event_core as events)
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
(import stdlib.fs)
(import stdlib.fs_rooted as rooted)
(cfg
  (all linux fs-rooted-linux-test-hooks)
  (import stdlib.fs_rooted_linux as native))
(import stdlib.io)
(import stdlib.iterator)
(import stdlib.string)

(define fixture-remote : String
  "https://github.com/example/cache-fixture.git")
(define fixture-commit : String
  "5b2da24ef67b07db1e254f7893041e715bdd496f")
(define fixture-manifest : String
  "(package (name \"inventory_fixture\") (version \"1\") (kind staticlib))\n")
(define fixture-stop : tx.Checkpoint
  tx.Root)
(define fixture-abrupt-exit-status : i64
  47)
(define fixture-sentinel-name : String
  "abrupt-exit.sentinel")
(define fixture-sentinel-content : String
  "benign abrupt exit sentinel\n")

(define (fixture-cancel [checkpoint : tx.Checkpoint]) : bool
  (let
    [actual : String (tx.cancel-message checkpoint)]
    [wanted : String (tx.cancel-message fixture-stop)]
    (string.eq (& actual) (& wanted))))

(define (require [ok : bool] [message : (& str)]) : unit
  (unless ok (io.panic message)))

(define (expect-io [result : io.ResultIoUnit]) : unit
  (match result
    [(OkIoUnit) unit]
    [(ErrIoUnit error) (io.panic (& (io.error-message error)))]))

;; Acquire the scripted pin into the claimed stage as the native populator
;; does. The observer's checkout-staged event cancels the next poll.
(define (fixture-observer-populate
  [directory : (& rooted.Directory)]
  [attempt : (&mut git_events.Attempt)]) : build.ResultBuildPackageCheckout
  (set! attempt.step (Checkout))
  (let
    [id (suite.commit-id false)]
    [body (suite.full-pack false)]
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
          (>= suite.event-count 6))
        observe)
        [(Ok _) (io.panic "observer cancellation staged a checkout")]
        [(Err failure)
          (require
            (match failure.error
              [(Cancelled) true]
              [_ false])
            "observer cancellation error")
          (suite.require-events 123456 6 "observer cancellation events")
          (set! attempt.report failure.report)
          (set! attempt.step (Stopped (Cancelled)))
          (Err (OperationalFailure "fixture checkout interrupted"))]))))

(define (fixture-populate
  [_alias : String]
  [dep : (& dependency build.BuildGitDependency)]
  [directory : (& stage rooted.Directory)]
  [stage : String]
  [cancel : (-> tx.Checkpoint bool)]
  [attempt : (&mut attempt git_events.Attempt)]) : build.ResultBuildPackageCheckout
  (when
    (string.eq (& dep.pin-kind) "observer-cancel")
    (return (fixture-observer-populate directory attempt)))
  (let
    [source : String (fs.path-join (& stage) "src")]
    [manifest : String
      (if (string.eq (& dep.pin-kind) "validation-error")
        "invalid fixture checkout"
        (string.copy (& fixture-manifest)))]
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
    (expect-io (fs.try-mkdir (& source)))
    (try
      (build.build-package-cache-checkpoint
        cancel
        tx.Checkout
        "fixture"
        (& stage)))
    (expect-io
      (cache.package-cache-write-file
        (& source)
        "lib.tl"
        "(define (answer) : i64 42)\n"))
    (try
      (build.build-package-cache-checkpoint
        cancel
        tx.ReadRevision
        "fixture"
        (& stage)))
    (when
      (string.eq (& dep.pin-kind) "population-error")
      (return
        (build.ResultBuildPackageCheckout.Err
          (OperationalFailure "fixture population error"))))
    (expect-io
      (cache.package-cache-write-file (& stage) "typelisp.pkg" (& manifest)))
    (when
      (inventory.package-cache-inventory-bookkeeping? (& dep.pin-kind))
      (expect-io
        (cache.package-cache-write-file
          (& stage)
          (& dep.pin-kind)
          "preexisting")))
    ;; This commit tracks target/leaf. Only a hit may have target/out too.
    (expect-io (fs.try-mkdir (& (fs.path-join (& stage) "target"))))
    (expect-io (cache.package-cache-write-file (& stage) "target/leaf" "hello"))
    (when
      (string.eq (& dep.pin-kind) "unexpected-target")
      (expect-io
        (cache.package-cache-write-file (& stage) "target/out" "generated")))
    (when
      (string.eq (& dep.pin-kind) "metadata-error")
      (expect-io
        (fs.try-mkdir
          (& (fs.path-join (& stage) (& inventory.package-cache-metadata-name))))))
    (when
      (string.eq (& dep.pin-kind) "marker-error")
      (expect-io
        (fs.try-mkdir
          (&
            (fs.path-join
              (& stage)
              (& inventory.package-cache-complete-marker-name))))))
    (Ok (fixture-checkout))))

;; The commit tracks src/lib.tl, target/leaf and typelisp.pkg.
(define (fixture-entry
  [kind : git_inventory.GitInventoryKind]
  [path : String]
  [hex : (& str)]
  [size : i64]) : git_inventory.GitInventoryEntry
  (match (git.git-object-id-from-hex (Sha1) hex)
    [(Ok id) (git_inventory.GitInventoryEntry kind path id.binary size)]
    [(Err message) (io.panic (& message))]))

(define (fixture-checkout) : build.BuildPackageCheckout
  (let
    [entries : (__tl_dyn-array git_inventory.GitInventoryEntry)
      (__tl_make-array git_inventory.GitInventoryEntry 0)]
    (__tl_array-push!
      entries
      (fixture-entry
        (Directory)
        "src"
        "7b8e19383ed3d4844b9414c85a8029d94858f90d"
        0))
    (__tl_array-push!
      entries
      (fixture-entry
        (Regular)
        "src/lib.tl"
        "cdcdc0d0e2b99f0cc778d401fcfa636a02dfa306"
        27))
    (__tl_array-push!
      entries
      (fixture-entry
        (Directory)
        "target"
        "c21b2b64943bc265f7466fdf531d105376150bd2"
        0))
    (__tl_array-push!
      entries
      (fixture-entry
        (Regular)
        "target/leaf"
        "b6fc4c620b67d95f953a5c1c1230aaab5db5a1b0"
        5))
    (__tl_array-push!
      entries
      (fixture-entry
        (Regular)
        "typelisp.pkg"
        "dc7768497192bea319b0e79bc584e02eb6841f2d"
        68))
    (let
      [commit (fixture-entry (Directory) "" (& fixture-commit) 0)]
      [tree
        (fixture-entry
          (Directory)
          ""
          "9bf040b145f117feea7613d9bee21cd195f588be"
          0)]
      [checkout-inventory
        (git_inventory.GitCheckoutInventory
          (Sha1)
          commit.object-id
          tree.object-id
          entries)]
      [encoded
        (match (git_inventory.git-inventory-encode (& checkout-inventory))
          [(Ok value) value]
          [(Err message) (io.panic (& message))])]
      (build.BuildPackageCheckout
        (string.copy (& fixture-commit))
        "tree 9bf040b145f117feea7613d9bee21cd195f588be\nauthor Fixture <fixture@example.invalid> 100 +0000\ncommitter Fixture <fixture@example.invalid> 100 +0000\n\nfixture\n"
        checkout-inventory
        encoded))))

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
    (match (fixture-fetch (& root) mode cancel)
      [(Err failure)
        (let
          [message : String (build.build-package-render-failure failure)]
          (unless (string.contains (& message) expected) (io.panic (& message))))]
      [(Ok _) (io.panic "interrupted fetch returned success")])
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
        (set! fixture-stop phase)
        (expect-fetch-failure
          (& root)
          (& label)
          "rev"
          fixture-cancel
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
    (fixture-policy-suite (& root))
    42))

(define (main) : i64
  (let
    [argc : i64 (io.arg-count)]
    (if (= argc 1)
      (fixture-suite)
      (if (= argc 3)
        (fixture-subprocess (io.arg 1) (io.arg 2))
        (io.panic "cache fetch fixture: expected <mode> <root>\n")))))