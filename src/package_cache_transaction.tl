;; The configured cache root and its ancestors are caller-trusted. The cache
;; owns the staging namespace. Cooperating writers never mutate another
;; attempt and serialize every destination mutation through the same guard.
(import package_cache_core as cache)
(import package_cache_inventory as inventory)
(import stdlib.byte_buf)
(import stdlib.fs)
(import stdlib.fs_rooted as rooted)
(import stdlib.io)
(import stdlib.iterator)
(import stdlib.string)
(import stdlib.str_cat_runtime as str_cat)
(import stdlib.time)

(defenum Checkpoint
  (Root)
  (DestinationParent)
  (StagingParent)
  (Begin)
  (Populate)
  (Checkout)
  (ReadRevision)
  (ReadProof)
  (ValidateCheckout)
  (ValidateInventory)
  (Metadata)
  (Marker)
  (ValidateStage)
  (LockSlot)
  (Rename)
  (ValidateWinner)
  (ReuseWinner)
  (Quarantine))

(define (never-cancelled [_phase : Checkpoint]) : bool
  false)

(define (cancel-message [phase : Checkpoint]) : String
  (str_cat.str-cat-scoped
    "cache transaction cancelled before "
    (match phase
      [(Root) "cache root"]
      [(DestinationParent) "destination parent"]
      [(StagingParent) "staging parent"]
      [(Begin) "stage claim"]
      [(Populate) "population"]
      [(Checkout) "checkout"]
      [(ReadRevision) "revision lookup"]
      [(ReadProof) "proof acquisition"]
      [(ValidateCheckout) "checkout validation"]
      [(ValidateInventory) "inventory validation"]
      [(Metadata) "metadata"]
      [(Marker) "completion marker"]
      [(ValidateStage) "stage validation"]
      [(LockSlot) "slot lock"]
      [(Rename) "publication rename"]
      [(ValidateWinner) "winner validation"]
      [(ReuseWinner) "winner reuse"]
      [(Quarantine) "quarantine"])))

(defenum StageState
  (Active)
  (Committed)
  (Finished))

(defstruct Stage
  (:cleanup drop-stage)
  (directory rooted.Directory (:opaque) (:owned))
  (commit rooted.FileIdentity (:opaque) (:owned))
  (inventory rooted.FileIdentity (:opaque) (:owned))
  (metadata rooted.FileIdentity (:opaque) (:owned))
  (marker rooted.FileIdentity (:opaque) (:owned))
  (name String (:opaque))
  (path String (:opaque))
  (state StageState (:opaque)))

(defenum ResultStage
  (:cleanup drop-result-stage)
  (:must-use)
  (Ok Stage (:owned))
  (Err String)
  (CleanupFailed String))

(defenum Admission
  (:must-use)
  (Admitted cache.PackageVerifiedInventory)
  (Invalid String)
  (Unavailable String))

(defenum Publication
  (Published)
  (ReusedWinner))

(defstruct PublishedEntry
  (outcome Publication)
  (proof cache.PackageVerifiedInventory))

(defenum ResultPublication
  (:must-use)
  (Ok PublishedEntry)
  (Err String))

(define (outcome-text [status : rooted.Outcome]) : String
  (match status
    [(Ok) "ok"]
    [(InvalidComponent) "invalid component"]
    [(InvalidUtf8 _) "invalid UTF-8"]
    [(NameTooLong) "name too long"]
    [(NotFound) "not found"]
    [(AlreadyExists) "already exists"]
    [(UnsafeResolution) "unsafe resolution"]
    [(WrongKind) "wrong kind"]
    [(PermissionDenied) "permission denied"]
    [(Unsupported) "operation unsupported"]
    [(IoFailure) "I/O failure"]
    [(Cancelled) "cancelled"]
    [(LengthMismatch) "tree or data limit exceeded"]
    [(WriteFailure) "write failed"]
    [(ModeFailure) "mode change failed"]
    [(FlushFailure) "flush failed"]
    [(CloseFailure) "close failed"]
    [(Closed) "closed"]
    [(SharingViolation) "sharing violation"]
    [(ReadOnly) "read only"]))

;; An empty diagnostic denotes success. Report any close independently of
;; the operation that triggered it.
(define (status-error [action : (& str)] [status : rooted.Status]) : String
  (let
    [operation : String
      (if (rooted.ok? status.operation)
        ""
        (str_cat.str-cat-scoped
          (string.copy action)
          ": "
          (outcome-text status.operation)))]
    (match status.close
      [(or (Ok) (Closed)) operation]
      [_
        (join-errors
          (& operation)
          (&
            (str_cat.str-cat-scoped
              (string.copy action)
              " close: "
              (outcome-text status.close))))])))

(define (join-errors [first : (& str)] [second : (& str)]) : String
  (cond
    [(string.eq first "") (string.copy second)]
    [(string.eq second "") (string.copy first)]
    [else (string.concat3-borrowed first "; " second)]))

(define (mutation-error [action : (& str)] [result : rooted.Mutation]) : String
  (let
    [operation : String
      (status-error action (rooted.Status result.operation result.close))]
    (match result.flush
      [(or (Ok) (Closed)) operation]
      [_
        (join-errors
          (& operation)
          (&
            (str_cat.str-cat-scoped
              (string.copy action)
              " flush: "
              (outcome-text result.flush))))])))

(define (stage-component [attempt : i64]) : String
  (str_cat.str-cat-scoped
    "dep-"
    (string.int->string (fs.process-id))
    "-"
    (string.int->string attempt)))

(define (begin-attempt
  [parent : (& rooted.Directory)]
  [parent-path : (& str)]
  [cancel : (-> Checkpoint bool)]
  [attempt : i64]) : ResultStage
  (when (cancel Begin) (return (Err (cancel-message Begin))))
  (when (> attempt 64) (return (Err "cache stage collision limit reached")))
  (let
    [name : String (stage-component attempt)]
    ;; Defer cancellation between exclusive creation and handle acquisition.
    ;; Linux mkdirat can succeed before a handle is available.
    [rollback : rooted.Outcome rooted.Closed]
    [dir : rooted.Directory
      (rooted.create-population-directory
        parent
        (& name)
        (&mut rollback)
        rooted.never-cancelled)]
    [status : rooted.Status (rooted.directory-status (& dir))]
    (match status.operation
      [(Ok)
        (let
          [path : String (fs.path-join parent-path (& name))]
          (Ok
            (Stage
              dir
              (rooted.empty-file-identity)
              (rooted.empty-file-identity)
              (rooted.empty-file-identity)
              (rooted.empty-file-identity)
              name
              path
              Active)))]
      [_
        (rooted.drop-directory dir)
        (let
          [failure (status-error "claim cache stage" status)]
          (match rollback
            [(or (Closed) (Ok)) unit]
            [_
              (return
                (CleanupFailed
                  (join-errors
                    (& failure)
                    (&
                      (status-error
                        "roll back cache stage claim"
                        (rooted.Status rollback rooted.Closed))))))])
          (match status.close
            [(or (Ok) (Closed)) unit]
            [_ (return (CleanupFailed failure))])
          (match status.operation
            [(AlreadyExists)
              (begin-attempt parent parent-path cancel (+ attempt 1))]
            [_ (Err failure)]))])))

(define (begin-stage
  [parent : (& rooted.Directory)]
  [parent-path : (& str)]
  [cancel : (-> Checkpoint bool)]) : ResultStage
  (begin-attempt parent parent-path cancel 1))

(define (open-parent [root : (& rooted.Directory)] [name : (& str)]) : rooted.Directory
  (let
    [dir : rooted.Directory
      (rooted.create-directory root name rooted.never-cancelled)]
    (match (rooted.directory-status (& dir)).operation
      [(AlreadyExists)
        (rooted.drop-directory dir)
        (rooted.reopen-directory root name)]
      [_ dir])))

(define (stage-path [stage : (& stage Stage)]) : (& stage str)
  (& stage.path))

(define (stage-directory [stage : (& owner Stage)]) : (& owner rooted.Directory)
  (& stage.directory))

(define (committed? [stage : (& Stage)]) : bool
  (match stage.state
    [(Committed) true]
    [_ false]))

(define (stage-checkout
  [stage : (& owner Stage)]
  [cancel : (-> Checkpoint bool)]
  [phase : Checkpoint]) : (inventory.Checkout owner)
  (inventory.Checkout
    (& stage.directory)
    inventory.Initial
    (lambda ([_step : fs.RootedReadStep]) : bool
      (cancel phase))))

(define (write-proof!
  [dir : (& rooted.Directory)]
  [name : (& str)]
  [identity : (&mut rooted.FileIdentity)]
  [contents : (& str)]
  [phase : Checkpoint]
  [cancel : (-> Checkpoint bool)]) : String
  (let
    [stop : (-> bool)
      (lambda () : bool
        (cancel phase))]
    [action : String
      (str_cat.str-cat-scoped "write cache proof " (string.copy name))]
    (when (stop) (return (str_cat.str-cat-scoped action ": interrupted")))
    (with
      ([file (rooted.create-file dir name stop) rooted.drop-file])
      (let
        [opened (rooted.file-status (& file))]
        (unless
          (rooted.ok? opened.operation)
          (return (status-error (& action) opened)))
        (let
          [recorded (rooted.record-file! identity dir name (& file))]
          (unless
            (rooted.ok? recorded.operation)
            (return
              (join-errors
                (& (status-error (& action) recorded))
                (&
                  (status-error
                    (& action)
                    (rooted.Status rooted.Ok (rooted.close-file! (&mut file))))))))
          (let
            [result
              (rooted.finish!
                (&mut file)
                (byte_buf.str-as-bytes contents)
                (string.string-length contents)
                rooted.PrivateFile
                true
                stop)]
            (status-error (& action) result.status)))))))

;; The marker is always last. Each identity belongs to this attempt until
;; finish!, including on a failed write or a second rename after quarantine.
(define (write-proofs!
  [stage : (&mut Stage)]
  [key : (& cache.PackageCacheKey)]
  [raw : (& str)]
  [encoded : (& str)]
  [cancel : (-> Checkpoint bool)])
  (:cold) : String
  (let
    [commit
      (write-proof!
        (& stage.directory)
        (& inventory.package-cache-commit-proof-name)
        (&mut stage.commit)
        raw
        Metadata
        cancel)]
    (unless (string.eq (& commit) "") (return commit))
    (let
      [records
        (write-proof!
          (& stage.directory)
          (& inventory.package-cache-inventory-name)
          (&mut stage.inventory)
          encoded
          Metadata
          cancel)]
      (unless (string.eq (& records) "") (return records))
      (let
        [digest (inventory.package-inventory-digest encoded)]
        [metadata (cache.package-cache-metadata-content key (& digest))]
        [problem
          (write-proof!
            (& stage.directory)
            (& inventory.package-cache-metadata-name)
            (&mut stage.metadata)
            (& metadata)
            Metadata
            cancel)]
        (unless (string.eq (& problem) "") (return problem))
        (write-proof!
          (& stage.directory)
          (& inventory.package-cache-complete-marker-name)
          (&mut stage.marker)
          (& (cache.package-cache-complete-marker-content))
          Marker
          cancel)))))

(define (close-proof! [identity : (&mut rooted.FileIdentity)]) : String
  (status-error
    "cache proof"
    (rooted.Status rooted.Ok (rooted.close-file-identity! identity))))

(define (finish! [stage : (&mut Stage)] [parent : (& rooted.Directory)]) : String
  (let
    [proofs
      (join-errors
        (&
          (join-errors
            (& (close-proof! (&mut stage.commit)))
            (& (close-proof! (&mut stage.inventory)))))
        (&
          (join-errors
            (& (close-proof! (&mut stage.metadata)))
            (& (close-proof! (&mut stage.marker))))))]
    [cleanup : String
      (match stage.state
        [(Active)
          (status-error
            "cache stage cleanup"
            (rooted.remove-owned-tree!
              parent
              (& stage.name)
              (&mut stage.directory)))]
        [(Committed) ""]
        [(Finished) (return "")])]
    (set! stage.state Finished)
    (join-errors
      (& (join-errors (& proofs) (& cleanup)))
      (&
        (status-error
          "cache stage"
          (rooted.Status
            rooted.Ok
            (rooted.close-directory! (&mut stage.directory))))))))

(define (quarantine
  [parent : (& rooted.Directory)]
  [component : (& str)]
  [cancel : (-> Checkpoint bool)]) : String
  (for [attempt (iterator.range 1 65)]
    (when (cancel Quarantine) (return (cancel-message Quarantine)))
    (let
      [backup : String
        (str_cat.str-cat-scoped
          (string.copy component)
          ".corrupt."
          (string.int->string attempt))]
      [result : rooted.Mutation
        (rooted.quarantine-entry parent component (& backup))]
      (match result.operation
        [(AlreadyExists)
          (match result.close
            [(or (Ok) (Closed)) unit]
            [_
              (return (mutation-error "quarantine invalid cache winner" result))])]
        [_ (return (mutation-error "quarantine invalid cache winner" result))])))
  "cache quarantine collision limit reached")

(defenum PublishAttempt
  (:must-use)
  (Occupied)
  (Done ResultPublication))

(define (check-proof
  [dir : (& rooted.Directory)]
  [name : (& str)]
  [identity : (& rooted.FileIdentity)]) : String
  (let
    [status (rooted.file-at dir name identity)]
    (if (and (rooted.ok? status.operation) (rooted.ok? status.close))
      ""
      (status-error
        (& (str_cat.str-cat-scoped "cache proof identity " (string.copy name)))
        status))))

;; The checkout writer binds each tracked child to its created handle through
;; the claimed stage directory; only the proofs are rechecked here.
(define (proof-identity-error [stage : (& Stage)]) : String
  (let
    [dir (& stage.directory)]
    [commit
      (check-proof
        dir
        (& inventory.package-cache-commit-proof-name)
        (& stage.commit))]
    [_ (unless (string.eq (& commit) "") (return commit))]
    [records
      (check-proof
        dir
        (& inventory.package-cache-inventory-name)
        (& stage.inventory))]
    [_ (unless (string.eq (& records) "") (return records))]
    [metadata
      (check-proof
        dir
        (& inventory.package-cache-metadata-name)
        (& stage.metadata))]
    [_ (unless (string.eq (& metadata) "") (return metadata))]
    (check-proof
      dir
      (& inventory.package-cache-complete-marker-name)
      (& stage.marker))))

;; The inventory borrows the claimed directory. Manifest reads still use
;; stage.path, so check both names against that claim.
(define (stage-identity-error
  [stage : (& Stage)]
  [staging : (& rooted.Directory)]) : String
  (let
    [named
      (status-error
        "cache stage identity"
        (rooted.directory-at staging (& stage.name) (& stage.directory)))]
    (unless (string.eq (& named) "") (return named)))
  (with
    ([parent
        (rooted.open-root
          (& (fs.dirname (& stage.path)))
          rooted.never-cancelled)
        rooted.drop-directory])
    (let
      [opened (rooted.directory-status (& parent))]
      (unless
        (rooted.ok? opened.operation)
        (return (status-error "open cache staging parent" opened)))
      (let
        [observed
          (rooted.directory-at (& parent) (& stage.name) (& stage.directory))]
        [closed (rooted.close-directory! (&mut parent))]
        (join-errors
          (& (status-error "cache staging parent: stage identity" observed))
          (&
            (status-error
              "cache staging parent"
              (rooted.Status rooted.Ok closed))))))))

;; Admit the current stage under the slot lock on each rename attempt.
;; The caller owns the stage exclusively through the rooted rename.
(define (try-publish!
  [stage : (&mut Stage)]
  [staging : (& rooted.Directory)]
  [destination : (& rooted.Directory)]
  [component : (& str)]
  [key : (& identity cache.PackageCacheKey)]
  [cancel : (-> Checkpoint bool)]
  [admit
    : (->
      (& candidate str)
      (& identity cache.PackageCacheKey)
      (inventory.Checkout dir)
      Admission)]) : PublishAttempt
  (when
    (cancel ValidateStage)
    (return (Done (Err (cancel-message ValidateStage)))))
  (let
    [before (stage-identity-error stage staging)]
    [_ (unless (string.eq (& before) "") (return (Done (Err before))))]
    [proof : cache.PackageVerifiedInventory
      (match (admit
        (& stage.path)
        key
        (stage-checkout stage cancel ValidateStage))
        [(Admitted proof) proof]
        [(or (Invalid reason) (Unavailable reason))
          (return
            (Done
              (Err (str_cat.str-cat-scoped "validate cache stage: " reason))))])]
    [_ (when (cancel Rename) (return (Done (Err (cancel-message Rename)))))]
    [after (stage-identity-error stage staging)]
    [_ (unless (string.eq (& after) "") (return (Done (Err after))))]
    [changed (proof-identity-error stage)]
    [_ (unless (string.eq (& changed) "") (return (Done (Err changed))))]
    [result : rooted.Mutation
      (rooted.publish-directory!
        staging
        (& stage.name)
        (&mut stage.directory)
        destination
        component
        ;; Keep the native last cancellation poll, including when a signal
        ;; arrived during the identity checks. This poll must be read-only.
        (lambda () : bool
          (cancel Rename)))]
    (when (rooted.ok? result.operation) (set! stage.state Committed))
    (match result.operation
      [(AlreadyExists)
        (let
          [failure : String
            (mutation-error
              "cache publish race"
              (rooted.Mutation rooted.Ok result.flush result.close))]
          (if (string.eq (& failure) "")
            Occupied
            (Done (Err failure))))]
      [_
        (let
          [failure : String (mutation-error "publish cache stage" result)]
          (Done
            (if (string.eq (& failure) "")
              (Ok (PublishedEntry Published proof))
              (Err failure))))])))

(define (resolve-winner!
  [stage : (&mut Stage)]
  [staging : (& rooted.Directory)]
  [destination : (& rooted.Directory)]
  [component : (& str)]
  [admission : cache.PackageCacheEntryState]
  [key : (& identity cache.PackageCacheKey)]
  [cancel : (-> Checkpoint bool)]
  [admit
    : (->
      (& candidate str)
      (& identity cache.PackageCacheKey)
      (inventory.Checkout dir)
      Admission)]) : ResultPublication
  (match admission
    [(Miss _) (Err "cache publish race: winner disappeared")]
    [(CompleteHit proof)
      (if (cancel ReuseWinner)
        (Err (cancel-message ReuseWinner))
        (Ok (PublishedEntry ReusedWinner proof)))]
    [(Unavailable reason)
      (Err
        (str_cat.str-cat-scoped
          "cache publish race: could not validate winner: "
          reason))]
    [(PartialOrCorrupt path reason)
      ;; A live lease means another process may still be reading the entry,
      ;; so it is never moved from under that reader.
      (let
        [lease : fs.FsFileLock
          (match (fs.file-lock-try-acquire
            (& (cache.package-cache-lease-path (& path))))
            [(LockedFsFileTryLock lock) lock]
            [(BusyFsFileTryLock)
              (return
                (Err
                  (str_cat.str-cat-scoped
                    "cache entry is corrupt and in use by another process: "
                    reason)))]
            [(ErrFsFileTryLock error)
              (return
                (Err
                  (str_cat.str-cat-scoped
                    "lease cache entry: "
                    (io.error-message error))))])]
        [moved : String (quarantine destination component cancel)]
        [quarantined : String
          (match (fs.file-lock-release lease)
            [(OkIoUnit) moved]
            [(ErrIoUnit error)
              (join-errors
                (& moved)
                (&
                  (str_cat.str-cat-scoped
                    "release cache lease: "
                    (io.error-message error))))])]
        (unless
          (string.eq (& quarantined) "")
          (return
            (Err
              (join-errors
                (& (str_cat.str-cat-scoped "invalid cache winner: " reason))
                (& quarantined)))))
        (match (try-publish!
          stage
          staging
          destination
          component
          key
          cancel
          admit)
          [(Done result) result]
          [(Occupied) (Err "publish repaired cache entry: already exists")]))]))

(define (observe
  [destination : (& rooted.Directory)]
  [component : (& str)]
  [path : (& str)]
  [key : (& identity cache.PackageCacheKey)]
  [cancel : (-> Checkpoint bool)]
  [validate
    : (->
      (& candidate str)
      (& identity cache.PackageCacheKey)
      (inventory.Checkout dir)
      Admission)]) : cache.PackageCacheEntryState
  (with
    ([observed
        (rooted.reopen-directory destination component)
        rooted.drop-directory])
    (let
      [status : rooted.Status (rooted.directory-status (& observed))]
      (match status.close
        [(or (Ok) (Closed)) unit]
        [_ (return (Unavailable (status-error "open cache winner" status)))])
      (match status.operation
        [(Ok)
          (let
            [admission : Admission
              (validate
                path
                key
                (inventory.Checkout
                  (& observed)
                  inventory.Cached
                  (lambda ([_step : fs.RootedReadStep]) : bool
                    (cancel ValidateWinner))))]
            [closed : rooted.Outcome (rooted.close-directory! (&mut observed))]
            (if (rooted.ok? closed)
              (match admission
                [(Admitted proof) (CompleteHit proof)]
                [(Invalid reason) (PartialOrCorrupt (string.copy path) reason)]
                [(Unavailable reason) (Unavailable reason)])
              (let
                [failure : String
                  (status-error "cache winner" (rooted.Status rooted.Ok closed))]
                (match admission
                  [(Admitted _) (Unavailable failure)]
                  [(or (Invalid reason) (Unavailable reason))
                    (Unavailable (join-errors (& reason) (& failure)))]))))]
        [(or (WrongKind) (UnsafeResolution))
          ;; A link or file is corrupt, but a directory rejected by the
          ;; rooted opener (for example a mount) must remain untouched.
          (match (fs.try-file-kind-no-follow path)
            [(OkFsFileKind kind)
              (if (fs.file-kind-directory? kind)
                (Unavailable (status-error "open cache winner" status))
                (PartialOrCorrupt
                  (string.copy path)
                  "checkout inventory: cache root is not a physical directory"))]
            [_ (Unavailable (status-error "open cache winner" status))])]
        [(NotFound) (Miss (string.copy path))]
        [_ (Unavailable (status-error "open cache winner" status))]))))

;; Caller holds the slot lock. Pin first: a prune that already moved the
;; entry leaves a clean miss. Only a complete hit keeps its pin for the rest
;; of the process, so a transient look never blocks a repair. An entry this
;; process already pinned reuses that lease.
(define (lookup-held
  [destination : (& rooted.Directory)]
  [component : (& str)]
  [path : (& str)]
  [key : (& identity cache.PackageCacheKey)]
  [cancel : (-> Checkpoint bool)]
  [validate
    : (->
      (& candidate str)
      (& identity cache.PackageCacheKey)
      (inventory.Checkout dir)
      Admission)]) : cache.PackageCacheEntryState
  (when
    (cache.package-cache-entry-pinned? path)
    (return (observe destination component path key cancel validate)))
  (let
    [lease-path : String (cache.package-cache-lease-path path)]
    [problem : String (cache.package-cache-guard-path-error (& lease-path))]
    (unless
      (string.eq (& problem) "")
      (return
        (Unavailable (str_cat.str-cat-scoped "pin cache entry: " problem))))
    (let
      [lease : fs.FsFileLock
        (match (fs.file-lock-acquire-shared (& lease-path))
          [(OkFsFileLock lock) lock]
          [(ErrFsFileLock error)
            (return
              (Unavailable
                (str_cat.str-cat-scoped
                  "pin cache entry: "
                  (io.error-message error))))])]
      [state : cache.PackageCacheEntryState
        (observe destination component path key cancel validate)]
      [hit : bool
        (match (& state)
          [(CompleteHit _) true]
          [_ false])]
      (if hit
        (let
          ;; Dropping the handle keeps the lease until the process exits.
          [_ (cache.package-cache-entry-pinned! path)]
          state)
        (match (fs.file-lock-release lease)
          [(OkIoUnit) state]
          [(ErrIoUnit error)
            (Unavailable
              (str_cat.str-cat-scoped
                "unpin cache entry: "
                (io.error-message error)))])))))

;; A blocking flock or LockFileEx cannot observe a deferred interrupt.
;; Bound temporary path storage even if a different writer holds the slot
;; indefinitely. The shared lease is acquired under this same slot guard.
(defenum ResultSlot
  (:must-use)
  (Ok fs.FsFileLock)
  (Err String))

(define (lock-slot
  [guard : (& str)]
  [cancel : (-> Checkpoint bool)]
  [phase : Checkpoint]) : ResultSlot
  (while (not (cancel phase))
    (match (fs.file-lock-try-acquire guard)
      [(LockedFsFileTryLock lock) (return (Ok lock))]
      [(ErrFsFileTryLock error)
        (return
          (Err
            (str_cat.str-cat-scoped
              "lock cache entry: "
              (io.error-message error))))]
      [(BusyFsFileTryLock)
        (unless
          (with-arena
            scratch
            (match (time.sleep-ms 10)
              [(OkTimeUnit) true]
              [(ErrTimeUnit _) false]))
          (return (Err "lock cache entry: could not wait for slot")))]))
  (Err (cancel-message phase)))

(define (lookup
  [destination : (& rooted.Directory)]
  [component : (& str)]
  [path : (& str)]
  [key : (& identity cache.PackageCacheKey)]
  [cancel : (-> Checkpoint bool)]
  [validate
    : (->
      (& candidate str)
      (& identity cache.PackageCacheKey)
      (inventory.Checkout dir)
      Admission)]) : cache.PackageCacheEntryState
  (let
    [guard : String (str_cat.str-cat-scoped (string.copy path) ".lock")]
    [guard-error : String (cache.package-cache-guard-path-error (& guard))]
    (unless
      (string.eq (& guard-error) "")
      (return
        (Unavailable (str_cat.str-cat-scoped "lock cache entry: " guard-error))))
    (let
      [lock : fs.FsFileLock
        (match (lock-slot (& guard) cancel ValidateWinner)
          [(Ok lock) lock]
          [(Err reason) (return (Unavailable reason))])]
      [state : cache.PackageCacheEntryState
        (lookup-held destination component path key cancel validate)]
      (match (fs.file-lock-release lock)
        [(OkIoUnit) state]
        [(ErrIoUnit error)
          (Unavailable
            (str_cat.str-cat-scoped
              "unlock cache entry: "
              (io.error-message error)))]))))

(define (slot-component? [component : (& str)]) : bool
  (let
    [length : i64 (string.string-length component)]
    (unless (and (> length 0) (<= length 64)) (return false))
    (for [i (iterator.range 0 length)]
      (let
        [letter : char (string.char-at component i)]
        (unless
          (or
            (and (>= letter 'a') (<= letter 'z'))
            (and (>= letter '0') (<= letter '9'))
            (= letter '-'))
          (return false))))
    true))

;; The caller populated the stage and wrote completion data. The same
;; admission check must pass for the stage and for a concurrent winner.
(define (publish!
  [stage : (&mut Stage)]
  [staging : (& rooted.Directory)]
  [destination : (& rooted.Directory)]
  [destination-path : (& str)]
  [component : (& str)]
  [key : (& identity cache.PackageCacheKey)]
  [cancel : (-> Checkpoint bool)]
  [admit
    : (->
      (& candidate str)
      (& identity cache.PackageCacheKey)
      (inventory.Checkout dir)
      Admission)]) : ResultPublication
  (match stage.state
    [(Active) unit]
    [_ (return (Err "cache stage is no longer active"))])
  (unless
    (slot-component? component)
    (return (Err "invalid package cache slot")))
  (let
    [entry : String (fs.path-join destination-path component)]
    [guard : String (str_cat.str-cat-scoped (string.copy (& entry)) ".lock")]
    [guard-error : String (cache.package-cache-guard-path-error (& guard))]
    (unless
      (string.eq (& guard-error) "")
      (return (Err (str_cat.str-cat-scoped "lock cache entry: " guard-error))))
    (let
      [lock : fs.FsFileLock
        (match (lock-slot (& guard) cancel LockSlot)
          [(Ok lock) lock]
          [(Err reason) (return (Err reason))])]
      [published : ResultPublication
        (match (try-publish!
          stage
          staging
          destination
          component
          key
          cancel
          admit)
          [(Done result) result]
          [(Occupied)
            (resolve-winner!
              stage
              staging
              destination
              component
              (if (cancel ValidateWinner)
                (Unavailable (cancel-message ValidateWinner))
                (lookup-held destination component (& entry) key cancel admit))
              key
              cancel
              admit)])]
      ;; Pin before the slot lock is released so prune cannot move the
      ;; published or reused winner from under this process.
      [result : ResultPublication
        (match published
          [(Ok publication)
            (let
              [pinned : String (cache.package-cache-pin-entry! (& entry))]
              (if (string.eq (& pinned) "")
                (Ok publication)
                (Err pinned)))]
          [(Err reason) (Err reason)])]
      (match (fs.file-lock-release lock)
        [(OkIoUnit) result]
        [(ErrIoUnit error)
          (let
            [close : String
              (str_cat.str-cat-scoped
                "unlock cache entry: "
                (io.error-message error))]
            (match result
              [(Err reason) (Err (join-errors (& reason) (& close)))]
              [(Ok _) (Err close)]))]))))