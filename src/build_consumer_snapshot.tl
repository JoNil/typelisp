;# Reusable operation-owned, move-only consumer snapshot materializing verified
;# `#7616` immutable generation components into an exclusively owned private
;# scratch directory for pathname-only external tools and process launchers
;# (#7664).
;#
;# Every component is admitted strictly from a resolved `#7616`
;# `VerifiedSupportGeneration`, streamed through one reusable 64 KiB buffer
;# directly from its retained `rooted.Reader`, sealed with its declared portable
;# role intent (`ReadOnlyInput` or `ExecutableCandidate`), closed, and
;# independently reopened and verified (kind, link count, length, SHA-256, mode,
;# identity) before any operational scratch pathname is exposed.
;#
;# Scratch paths are operational bindings only: they never enter semantic cache
;# keys, freshness records, provenance, or committed-generation identities.
;# `ConsumerSnapshot` is move-only and cleanup-owning, auto-removing exact owned
;# entries on drop and exposing explicit `close-snapshot!` plus scoped child
;# process execution preserving primary and secondary outcomes.
(import build_artifact_transaction as txn)
(import stdlib.byte_buf)
(import stdlib.crypto_random as crand)
(import stdlib.crypto_sha256 as sha)
(import stdlib.fs)
(import stdlib.fs_rooted as rooted)
(import stdlib.iterator)
(import stdlib.process)
(import stdlib.string)
(import stdlib.string_utf8)
(import stdlib.str_cat_runtime as cat)

;: Reusable fixed streaming buffer size (64 KiB). Memory usage is strictly one
;: buffer plus O(component count), never scaling with artifact byte length.
(define snapshot-stream-buffer-bytes : i64
  65536)

;: Upper bound on components materialized into one consumer snapshot.
(define snapshot-max-components : i64
  256)

;: Upper bound on exclusive scratch-directory creation retries on collision.
(define snapshot-max-create-retries : i64
  64)

;: Largest single component byte length supported by SHA-256 and i64 indexing.
(define snapshot-default-max-component-bytes : i64
  0x1fffffffffffffff)

;: Cooperative cancellation poll slice in milliseconds while awaiting a child.
(define snapshot-process-cancel-poll-ms : i64
  10)

;: Portable operational intent for one materialized pathname-only component.
;: `ReadOnlyInput` admits verified non-executable bindings and seals as owner-
;: private non-executable (`0600` on Linux); `ExecutableCandidate` admits only
;: verified `ExecutableFile` bindings and seals as executable (`0755` on Linux).
(defenum SnapshotIntent
  (ReadOnlyInput)
  (ExecutableCandidate))

;: Scratch directory naming policy. Production uses OS cryptographic entropy.
(defenum SnapshotNameSource
  (RandomScratchNames)
  (ScriptedScratchNames (__tl_dyn-array String)))

;: Deterministic boundary fault-injection selector. Production always passes
;: `SnapshotFaultNone`.
(defenum SnapshotFault
  (SnapshotFaultNone)
  (SnapshotFaultEntropy)
  (SnapshotFaultShortRead)
  (SnapshotFaultEarlyEof)
  (SnapshotFaultExtraBytes)
  (SnapshotFaultZeroProgress)
  (SnapshotFaultOverflow)
  (SnapshotFaultReadFailure)
  (SnapshotFaultWriteFailure)
  (SnapshotFaultModeFailure)
  (SnapshotFaultFlushFailure)
  (SnapshotFaultCloseFailure)
  (SnapshotFaultFlushAndCloseFailure)
  (SnapshotFaultRewindFailure)
  (SnapshotFaultSourceIdentityBefore)
  (SnapshotFaultSourceIdentityAfter)
  (SnapshotFaultDigestMismatch)
  (SnapshotFaultVerifyReopenFailure)
  (SnapshotFaultVerifyReadFailure)
  (SnapshotFaultVerifyDigestMismatch)
  (SnapshotFaultVerifyModeMismatch)
  (SnapshotFaultVerifyCloseFailure)
  (SnapshotFaultCleanupUnlinkFailure)
  (SnapshotFaultCleanupRmdirFailure)
  (SnapshotFaultCleanupCloseFailure)
  (SnapshotFaultProcessStartFailure)
  (SnapshotFaultProcessWaitFailure))

;: Distinct stable machine-readable failure classification (no OS/tool prose).
(defenum SnapshotFailureKind
  (SnapshotOk)
  (EmptySnapshot)
  (TooManyComponents)
  (InvalidScratchParent)
  (InvalidSnapshotConfig)
  (InvalidLogicalRole)
  (DuplicateLogicalRole)
  (InvalidSourceRole)
  (InvalidDestName)
  (InvalidDestUtf8 i64)
  (DestNameTooLong)
  (DuplicateDestName)
  (CaseInsensitiveDestCollision)
  (UnsupportedMode)
  (UnadmittedComponent)
  (SourceOwnerClosed)
  (SessionClosed)
  (SessionFailed)
  (SnapshotClosed)
  (ScratchEntropyFailure)
  (ScratchNameCollisionExhausted)
  (Cancelled)
  (EarlyEof)
  (ExtraBytes)
  (ZeroProgress)
  (SizeOverflow)
  (SourceIdentityChanged)
  (SourceRewindFailure rooted.Outcome)
  (ReadFailure rooted.Outcome)
  (WriteFailure rooted.Outcome)
  (ModeFailure rooted.Outcome)
  (FlushFailure rooted.Outcome)
  (CloseFailure rooted.Outcome)
  (DigestMismatch)
  (DigestError)
  (VerifyReopenFailure rooted.Outcome)
  (VerifyReadFailure rooted.Outcome)
  (VerifyLengthMismatch)
  (VerifyLinkCountMismatch)
  (VerifyModeMismatch)
  (VerifyDigestMismatch)
  (VerifyIdentityChanged)
  (VerifyCloseFailure rooted.Outcome)
  (RootedError rooted.Outcome))

;: Configuration for private scratch directory acquisition and bounded streaming.
(defstruct SnapshotConfig
  (scratch-prefix String)
  (max-create-retries i64)
  (max-component-bytes i64)
  (flush-files bool)
  (name-source SnapshotNameSource)
  (fault SnapshotFault))

;: Caller declaration requesting materialization of one verified component from
;: a resolved `VerifiedSupportGeneration` under a declared logical role and
;: portable one-component destination filename.
(defstruct SnapshotComponentRequest
  (logical-role String)
  (source-role String)
  (dest-name String)
  (intent SnapshotIntent))

;: Independent status of every exact private cleanup sub-step.
;: `Closed` means that sub-step did not need to run or no handle was live.
(defstruct SnapshotCleanupReport
  (attempted bool)
  (dir-identity rooted.Outcome)
  (dir-identity-close rooted.Outcome)
  (unlink-files rooted.Outcome)
  (unlink-files-close rooted.Outcome)
  (remove-dir rooted.Outcome)
  (remove-dir-close rooted.Outcome)
  (scratch-dir-close rooted.Outcome)
  (parent-dir-close rooted.Outcome))

;: Structured report preserving primary operation, flush, close, and cleanup
;: outcomes independently.
(defstruct SnapshotReport
  (primary SnapshotFailureKind)
  (component-index i64)
  (flush rooted.Outcome)
  (close rooted.Outcome)
  (cleanup SnapshotCleanupReport))

;: One verified logical-role -> operational scratch-path binding in original
;: logical order.
(defstruct SnapshotEntry
  (logical-role String)
  (dest-name String)
  (scratch-path String)
  (intent SnapshotIntent)
  (binding txn.ComponentBinding))

;: High-level disposition of scoped child-process execution against a snapshot.
(defenum SnapshotProcessStatus
  (ProcessSucceeded)
  (ProcessNonZeroExit i64)
  (ProcessStartFailed)
  (ProcessWaitFailed)
  (ProcessCancelled)
  (ProcessSnapshotClosed)
  (ProcessInvalidSnapshot))

;: Combined primary (child process) and secondary (snapshot cleanup) outcome.
(defstruct SnapshotProcessReport
  (status SnapshotProcessStatus)
  (started bool)
  (exit-status i64)
  (stdout String)
  (stderr String)
  (process-error process.ProcessError)
  (has-process-error bool)
  (cleanup SnapshotCleanupReport))

;: Result of combined `materialize-and-run!`: a failed materialization never
;: starts a child process.
(defenum SnapshotRunResult
  (:must-use)
  (MaterializeFailed SnapshotReport)
  (MaterializedAndRan SnapshotProcessReport))

;; ============================================================================
;; Opaque Move-Only Ownership Structures
;; ============================================================================
(defstruct SnapshotDirTable
  (slots (__tl_dyn-array rooted.Directory) (:opaque))
  (live (__tl_dyn-array bool) (:opaque)))

(define (empty-dir-table) : SnapshotDirTable
  (SnapshotDirTable (__tl_make-array) (__tl_make-array bool 0)))

(define (close-dir-slot! [dirs : (&mut SnapshotDirTable)] [slot : i64]) : rooted.Outcome
  (when
    (or (< slot 0) (>= slot (array-length dirs.live)))
    (return rooted.Closed))
  (let
    [taken : (Tuple bool rooted.Directory)
      (__tl_array-take! dirs.slots dirs.live slot)]
    (if (tuple-ref taken 0)
      (let
        [d : rooted.Directory (tuple-ref taken 1)]
        [closed : rooted.Outcome (rooted.close-directory! (&mut d))]
        (rooted.drop-directory d)
        closed)
      rooted.Closed)))

(defstruct SnapshotOwnerState
  (closed bool (:opaque))
  (failed bool (:opaque))
  (scratch-created bool (:opaque))
  (max-component-bytes i64 (:opaque))
  (flush-files bool (:opaque))
  (fault SnapshotFault (:opaque))
  (empty-str String (:opaque))
  (scratch-parent-path String (:opaque))
  (scratch-dir-name String (:opaque))
  (scratch-dir-path String (:opaque))
  (dirs SnapshotDirTable (:opaque))
  (created-names (__tl_dyn-array String) (:opaque))
  (entries (__tl_dyn-array SnapshotEntry) (:opaque))
  (buffer byte_buf.ByteBuf (:opaque)))

(define (cleanup-snapshot-owner-state [state : SnapshotOwnerState]) : unit
  (let
    [mut-state : SnapshotOwnerState state]
    [_ : SnapshotCleanupReport (cleanup-owner-state! (&mut mut-state))]
    unit))

(defstruct SnapshotSessionInner
  (:cleanup drop-snapshot-session-inner)
  (state SnapshotOwnerState (:opaque) (:cleanup cleanup-snapshot-owner-state)))

;: Move-only, cleanup-owning materialization session accumulating verified
;: components from one or more `#7616` resolved `VerifiedSupportGeneration`s
;: into one private scratch directory using one reusable 64 KiB buffer.
;: No scratch pathnames are exposed until `finalize-snapshot!` succeeds.
(defstruct SnapshotSession
  (:cleanup drop-snapshot-session)
  (inner SnapshotSessionInner (:opaque) (:owned)))

;: Result of `begin-snapshot-session`.
(defenum SnapshotSessionResult
  (:must-use)
  (:cleanup drop-snapshot-session-result)
  (SnapshotSessionOk SnapshotSession (:owned))
  (SnapshotSessionErr SnapshotReport))

(defstruct ConsumerSnapshotInner
  (:cleanup drop-consumer-snapshot-inner)
  (state SnapshotOwnerState (:opaque) (:cleanup cleanup-snapshot-owner-state)))

;: Move-only, cleanup-owning verified consumer snapshot holding exact retained
;: scratch directory authority and stable `logical-role -> scratch-path`
;: bindings in original logical link order. Auto-removed on drop; call
;: `close-snapshot!` or `run-with-snapshot!` for explicit typed cleanup reports.
(defstruct ConsumerSnapshot
  (:cleanup drop-consumer-snapshot)
  (inner ConsumerSnapshotInner (:opaque) (:owned)))

;: Result of `finalize-snapshot!` or `materialize-*`.
(defenum SnapshotResult
  (:must-use)
  (:cleanup drop-snapshot-result)
  (SnapshotOkResult ConsumerSnapshot (:owned))
  (SnapshotErr SnapshotReport))

;; ============================================================================
;; Helpers & Predicates
;; ============================================================================
;: Default production configuration (`.tl-snap`, 16 retries, crypto entropy).
(define (default-snapshot-config) : SnapshotConfig
  (SnapshotConfig
    (string.copy ".tl-snap")
    16
    snapshot-default-max-component-bytes
    false
    (RandomScratchNames)
    (SnapshotFaultNone)))

(define (copy-outcome [o : (& rooted.Outcome)]) : rooted.Outcome
  (match o
    [(Ok) rooted.Ok]
    [(InvalidComponent) rooted.InvalidComponent]
    [(InvalidUtf8 off) (rooted.InvalidUtf8 off)]
    [(NameTooLong) rooted.NameTooLong]
    [(NotFound) rooted.NotFound]
    [(AlreadyExists) rooted.AlreadyExists]
    [(UnsafeResolution) rooted.UnsafeResolution]
    [(WrongKind) rooted.WrongKind]
    [(PermissionDenied) rooted.PermissionDenied]
    [(Unsupported) rooted.Unsupported]
    [(IoFailure) rooted.IoFailure]
    [(Cancelled) rooted.Cancelled]
    [(LengthMismatch) rooted.LengthMismatch]
    [(WriteFailure) rooted.WriteFailure]
    [(ModeFailure) rooted.ModeFailure]
    [(FlushFailure) rooted.FlushFailure]
    [(CloseFailure) rooted.CloseFailure]
    [(Closed) rooted.Closed]
    [(SharingViolation) rooted.SharingViolation]
    [(ReadOnly) rooted.ReadOnly]
    [(CrossDevice) rooted.CrossDevice]))

(define (outcome-ok-or-closed? [o : rooted.Outcome]) : bool
  (match o
    [(Ok) true]
    [(Closed) true]
    [_ false]))

(define (outcome-ref-ok-or-closed? [o : (& rooted.Outcome)]) : bool
  (outcome-ok-or-closed? (copy-outcome o)))

(define (copy-intent [intent : (& SnapshotIntent)]) : SnapshotIntent
  (match intent
    [(ReadOnlyInput) (ReadOnlyInput)]
    [(ExecutableCandidate) (ExecutableCandidate)]))

(define (copy-fault [fault : (& SnapshotFault)]) : SnapshotFault
  (match fault
    [(SnapshotFaultNone) (SnapshotFaultNone)]
    [(SnapshotFaultEntropy) (SnapshotFaultEntropy)]
    [(SnapshotFaultShortRead) (SnapshotFaultShortRead)]
    [(SnapshotFaultEarlyEof) (SnapshotFaultEarlyEof)]
    [(SnapshotFaultExtraBytes) (SnapshotFaultExtraBytes)]
    [(SnapshotFaultZeroProgress) (SnapshotFaultZeroProgress)]
    [(SnapshotFaultOverflow) (SnapshotFaultOverflow)]
    [(SnapshotFaultReadFailure) (SnapshotFaultReadFailure)]
    [(SnapshotFaultWriteFailure) (SnapshotFaultWriteFailure)]
    [(SnapshotFaultModeFailure) (SnapshotFaultModeFailure)]
    [(SnapshotFaultFlushFailure) (SnapshotFaultFlushFailure)]
    [(SnapshotFaultCloseFailure) (SnapshotFaultCloseFailure)]
    [(SnapshotFaultFlushAndCloseFailure) (SnapshotFaultFlushAndCloseFailure)]
    [(SnapshotFaultRewindFailure) (SnapshotFaultRewindFailure)]
    [(SnapshotFaultSourceIdentityBefore) (SnapshotFaultSourceIdentityBefore)]
    [(SnapshotFaultSourceIdentityAfter) (SnapshotFaultSourceIdentityAfter)]
    [(SnapshotFaultDigestMismatch) (SnapshotFaultDigestMismatch)]
    [(SnapshotFaultVerifyReopenFailure) (SnapshotFaultVerifyReopenFailure)]
    [(SnapshotFaultVerifyReadFailure) (SnapshotFaultVerifyReadFailure)]
    [(SnapshotFaultVerifyDigestMismatch) (SnapshotFaultVerifyDigestMismatch)]
    [(SnapshotFaultVerifyModeMismatch) (SnapshotFaultVerifyModeMismatch)]
    [(SnapshotFaultVerifyCloseFailure) (SnapshotFaultVerifyCloseFailure)]
    [(SnapshotFaultCleanupUnlinkFailure) (SnapshotFaultCleanupUnlinkFailure)]
    [(SnapshotFaultCleanupRmdirFailure) (SnapshotFaultCleanupRmdirFailure)]
    [(SnapshotFaultCleanupCloseFailure) (SnapshotFaultCleanupCloseFailure)]
    [(SnapshotFaultProcessStartFailure) (SnapshotFaultProcessStartFailure)]
    [(SnapshotFaultProcessWaitFailure) (SnapshotFaultProcessWaitFailure)]))

(define (copy-mode [mode : (& rooted.FileMode)]) : rooted.FileMode
  (match mode
    [(RegularFile) rooted.RegularFile]
    [(ExecutableFile) rooted.ExecutableFile]
    [(PrivateFile) rooted.PrivateFile]))

(define (copy-binding [b : (& txn.ComponentBinding)]) : txn.ComponentBinding
  (txn.ComponentBinding
    (string.copy (& b.role))
    (string.copy (& b.name))
    b.length
    (sha.Sha256Digest (sha.digest-bytes (& b.digest)))
    (copy-mode (& b.mode))
    b.verifier-tag))

(define (no-cleanup-report) : SnapshotCleanupReport
  (SnapshotCleanupReport
    false
    rooted.Closed
    rooted.Closed
    rooted.Closed
    rooted.Closed
    rooted.Closed
    rooted.Closed
    rooted.Closed
    rooted.Closed))

;: True when every exact private cleanup sub-step succeeded or did not need to run.
(define (cleanup-ok? [report : (& SnapshotCleanupReport)]) : bool
  (and
    (outcome-ref-ok-or-closed? (& report.dir-identity))
    (outcome-ref-ok-or-closed? (& report.dir-identity-close))
    (outcome-ref-ok-or-closed? (& report.unlink-files))
    (outcome-ref-ok-or-closed? (& report.unlink-files-close))
    (outcome-ref-ok-or-closed? (& report.remove-dir))
    (outcome-ref-ok-or-closed? (& report.remove-dir-close))
    (outcome-ref-ok-or-closed? (& report.scratch-dir-close))
    (outcome-ref-ok-or-closed? (& report.parent-dir-close))))

;: True when `kind` is `SnapshotOk`.
(define (failure-ok? [kind : (& SnapshotFailureKind)]) : bool
  (match kind
    [(SnapshotOk) true]
    [_ false]))

;: True when `report` succeeded cleanly (primary, flush, close, and cleanup).
(define (report-ok? [report : (& SnapshotReport)]) : bool
  (and
    (failure-ok? (& report.primary))
    (outcome-ref-ok-or-closed? (& report.flush))
    (outcome-ref-ok-or-closed? (& report.close))
    (cleanup-ok? (& report.cleanup))))

(define (ok-report [index : i64]) : SnapshotReport
  (SnapshotReport
    (SnapshotOk)
    index
    rooted.Closed
    rooted.Closed
    (no-cleanup-report)))

(define (err-report
  [primary : SnapshotFailureKind]
  [index : i64]
  [flush : rooted.Outcome]
  [close : rooted.Outcome]
  [cleanup : SnapshotCleanupReport]) : SnapshotReport
  (SnapshotReport primary index flush close cleanup))

;: True when scoped child execution exited 0 AND snapshot cleanup succeeded.
(define (process-report-fully-clean? [report : (& SnapshotProcessReport)]) : bool
  (and
    (match report.status
      [(ProcessSucceeded) true]
      [_ false])
    report.started
    (= report.exit-status 0)
    (not report.has-process-error)
    (cleanup-ok? (& report.cleanup))))

;; ============================================================================
;; Strict Portable Validation (Roles, Names, Windows Collisions, Modes)
;; ============================================================================
(define (ascii-upper [b : i64]) : i64
  (if (and (>= b 97) (<= b 122))
    (- b 32)
    b))

(define (fold-case-scalar [v : i64]) : i64
  (cond
    [(and (>= v 65) (<= v 90)) (+ v 32)]
    [(and (>= v 192) (<= v 214)) (+ v 32)]
    [(and (>= v 216) (<= v 222)) (+ v 32)]
    [else v]))

;: Case-insensitive Unicode-aware name comparison matching Windows NTFS semantics.
(define (names-case-insensitive-eq? [left : (& str)] [right : (& str)]) : bool
  (let
    [left-len : i64 (string.string-length left)]
    [right-len : i64 (string.string-length right)]
    [lo : i64 0]
    [ro : i64 0]
    (while (and (< lo left-len) (< ro right-len))
      (match (string_utf8.decode-at left lo)
        [(Scalar ls lnext)
          (match (string_utf8.decode-at right ro)
            [(Scalar rs rnext)
              (when
                (!=
                  (fold-case-scalar (cast ls.value : i64))
                  (fold-case-scalar (cast rs.value : i64)))
                (return false))
              (set! lo lnext)
              (set! ro rnext)]
            [_ (return false)])]
        [_ (return false)]))
    (and (= lo left-len) (= ro right-len))))

(define (forbidden-tool-or-path-scalar? [v : i64]) : bool
  (or
    (<= v 32)
    (= v 127)
    (= v 34)
    (= v 36)
    (= v 38)
    (= v 39)
    (= v 40)
    (= v 41)
    (= v 42)
    (= v 47)
    (= v 58)
    (= v 59)
    (= v 60)
    (= v 61)
    (= v 62)
    (= v 63)
    (= v 92)
    (= v 96)
    (= v 124)))

(define (windows-reserved-device-name? [name : (& str)]) : bool
  (let
    [len : i64 (string.string-length name)]
    [stem-len : i64 0]
    (while (and (< stem-len len) (!= (string.char-at name stem-len) '.'))
      (+= stem-len 1))
    (cond
      [(= stem-len 3)
        (let
          [c0 : i64 (ascii-upper (cast (string.char-at name 0) : i64))]
          [c1 : i64 (ascii-upper (cast (string.char-at name 1) : i64))]
          [c2 : i64 (ascii-upper (cast (string.char-at name 2) : i64))]
          (or
            (and (= c0 67) (= c1 79) (= c2 78))
            (and (= c0 80) (= c1 82) (= c2 78))
            (and (= c0 65) (= c1 85) (= c2 88))
            (and (= c0 78) (= c1 85) (= c2 76))))]
      [(= stem-len 4)
        (let
          [c0 : i64 (ascii-upper (cast (string.char-at name 0) : i64))]
          [c1 : i64 (ascii-upper (cast (string.char-at name 1) : i64))]
          [c2 : i64 (ascii-upper (cast (string.char-at name 2) : i64))]
          [c3 : i64 (cast (string.char-at name 3) : i64)]
          (and
            (>= c3 49)
            (<= c3 57)
            (or
              (and (= c0 67) (= c1 79) (= c2 77))
              (and (= c0 76) (= c1 80) (= c2 84)))))]
      [else false])))

;: Validate a portable one-component destination filename.
;: Rejects empty, `.`, `..`, leading `-` (option injection), trailing `.`/space,
;: path separators, NUL, control/whitespace/shell/tool characters, Windows
;: reserved device names, invalid UTF-8, >255 bytes, and >255 UTF-16 code units.
(define (validate-dest-name [name : (& str)]) : SnapshotFailureKind
  (let
    [len : i64 (string.string-length name)]
    [offset : i64 0]
    [utf16-units : i64 0]
    (when
      (or (= len 0) (string.eq name ".") (string.eq name ".."))
      (return (InvalidDestName)))
    (when (> len 255) (return (DestNameTooLong)))
    (let
      [first : i64 (cast (string.char-at name 0) : i64)]
      [last : i64 (cast (string.char-at name (- len 1)) : i64)]
      (when
        (or (= first 45) (= last 46) (= last 32))
        (return (InvalidDestName))))
    (while (< offset len)
      (match (string_utf8.decode-at name offset)
        [(Scalar scalar next)
          (let
            [v : i64 (cast scalar.value : i64)]
            (when (forbidden-tool-or-path-scalar? v) (return (InvalidDestName)))
            (+=
              utf16-units
              (if (> v 0xffff)
                2
                1))
            (when (> utf16-units 255) (return (DestNameTooLong)))
            (set! offset next))]
        [(Error err) (return (InvalidDestUtf8 err.failure-offset))]
        [(End) (return (InvalidDestName))]))
    (when (windows-reserved-device-name? name) (return (InvalidDestName)))
    (SnapshotOk)))

;: Validate a declared logical role or source role identifier.
;: Rejects empty, `.`, `..`, leading `-`, path separators, whitespace, control
;: characters, tool metacharacters, invalid UTF-8, and >255 bytes.
(define (validate-role-id [role : (& str)] [is-logical? : bool]) : SnapshotFailureKind
  (let
    [bad : SnapshotFailureKind
      (if is-logical?
        (InvalidLogicalRole)
        (InvalidSourceRole))]
    [len : i64 (string.string-length role)]
    [offset : i64 0]
    (when
      (or
        (= len 0)
        (> len 255)
        (string.eq role ".")
        (string.eq role "..")
        (= (cast (string.char-at role 0) : i64) 45))
      (return bad))
    (while (< offset len)
      (match (string_utf8.decode-at role offset)
        [(Scalar scalar next)
          (let
            [v : i64 (cast scalar.value : i64)]
            (when (forbidden-tool-or-path-scalar? v) (return bad))
            (set! offset next))]
        [(Error _) (return bad)]
        [(End) (return bad)]))
    (SnapshotOk)))

(define (validate-scratch-parent-path [path : (& str)]) : SnapshotFailureKind
  (let
    [len : i64 (string.string-length path)]
    (when
      (or (= len 0) (>= (string.index-of-byte path 0 (cast 0 : u8)) 0))
      (return (InvalidScratchParent)))
    (match (string_utf8.validate path)
      [(Valid) (SnapshotOk)]
      [(Invalid _) (InvalidScratchParent)])))

(define (validate-snapshot-config [config : (& SnapshotConfig)]) : SnapshotFailureKind
  (let
    [prefix-len : i64 (string.string-length (& config.scratch-prefix))]
    (cond
      [(or (< prefix-len 1) (> prefix-len 64)) (InvalidSnapshotConfig)]
      [(not (failure-ok? (& (validate-dest-name (& config.scratch-prefix)))))
        (InvalidSnapshotConfig)]
      [(or
          (< config.max-create-retries 1)
          (> config.max-create-retries snapshot-max-create-retries))
        (InvalidSnapshotConfig)]
      [(or
          (< config.max-component-bytes 0)
          (> config.max-component-bytes snapshot-default-max-component-bytes))
        (InvalidSnapshotConfig)]
      [else (SnapshotOk)])))

(define (effective-max-bytes [config : (& SnapshotConfig)]) : i64
  (if (= config.max-component-bytes 0)
    snapshot-default-max-component-bytes
    config.max-component-bytes))

(define (intent-admits-source-mode?
  [intent : (& SnapshotIntent)]
  [source-mode : (& rooted.FileMode)]) : bool
  (match intent
    [(ReadOnlyInput)
      (match source-mode
        [(RegularFile) true]
        [(PrivateFile) true]
        [(ExecutableFile) false])]
    [(ExecutableCandidate)
      (match source-mode
        [(ExecutableFile) true]
        [_ false])]))

(define (intent-target-file-mode [intent : (& SnapshotIntent)]) : rooted.FileMode
  (match intent
    [(ReadOnlyInput) rooted.PrivateFile]
    [(ExecutableCandidate) rooted.ExecutableFile]))

(define (expected-linux-permissions [mode : rooted.FileMode]) : i64
  (match mode
    [(RegularFile) 420]
    [(ExecutableFile) 493]
    [(PrivateFile) 384]))

(define (check-source-snapshot
  [snap : (& rooted.ReaderSnapshot)]
  [expected-snap : (& rooted.ReaderSnapshot)]
  [binding : (& txn.ComponentBinding)]) : SnapshotFailureKind
  (let
    [res : rooted.Outcome (copy-outcome (& snap.result))]
    (cond
      [(not (rooted.ok? res))
        (match res
          [(Cancelled) (Cancelled)]
          [(Unsupported) (UnsupportedMode)]
          [_ (RootedError res)])]
      [(not (rooted.same-file-identity? expected-snap snap))
        (SourceIdentityChanged)]
      [(!= snap.length binding.length) (SourceIdentityChanged)]
      [(!= snap.links (cast 1 : u64)) (SourceIdentityChanged)]
      [else
        (cfg
          windows
          (SnapshotOk)
          (let
            [want-perm : i64
              (expected-linux-permissions (copy-mode (& binding.mode)))]
            [want-exec : bool
              (match (& binding.mode)
                [(ExecutableFile) true]
                [_ false])]
            (if (and
              (= snap.permissions want-perm)
              (= snap.executable want-exec))
              (SnapshotOk)
              (SourceIdentityChanged))))])))

(define (check-scratch-snapshot
  [snap : (& rooted.ReaderSnapshot)]
  [expected-length : i64]
  [_target-mode : rooted.FileMode]) : SnapshotFailureKind
  (let
    [res : rooted.Outcome (copy-outcome (& snap.result))]
    (cond
      [(not (rooted.ok? res))
        (match res
          [(Cancelled) (Cancelled)]
          [(Unsupported) (VerifyModeMismatch)]
          [_ (RootedError res)])]
      [(!= snap.length expected-length) (VerifyLengthMismatch)]
      [(!= snap.links (cast 1 : u64)) (VerifyLinkCountMismatch)]
      [else
        (cfg
          windows
          (SnapshotOk)
          (let
            [want-perm : i64 (expected-linux-permissions _target-mode)]
            [want-exec : bool
              (match _target-mode
                [(ExecutableFile) true]
                [_ false])]
            (if (and
              (= snap.permissions want-perm)
              (= snap.executable want-exec))
              (SnapshotOk)
              (VerifyModeMismatch))))])))

;; ============================================================================
;; Scratch Path Formatting & Candidate Directory Naming
;; ============================================================================
(define (join-scratch-path [dir : (& str)] [child : (& str)]) : String
  (cfg
    windows
    (fs.path-join dir child)
    (if (string.eq dir "/")
      (cat.str-cat "/" (string.copy child))
      (cat.str-cat (string.copy dir) "/" (string.copy child)))))

(define (hex-nibble [n : i64]) : u8
  (cast
    (if (< n 10)
      (+ 48 n)
      (+ 87 n))
    : u8))

(define (bytes-to-hex [data : (& bytes)]) : String
  (let
    [n : i64 (byte_buf.bytes-length data)]
    [out : byte_buf.ByteBuf (byte_buf.with-capacity (* n 2))]
    (for [i (iterator.range 0 n)]
      (let
        [b : i64 (cast (byte_buf.bytes-ref data i) : i64)]
        (set! out (byte_buf.push out (hex-nibble (/ b 16))))
        (set! out (byte_buf.push out (hex-nibble (% b 16))))))
    (byte_buf.to-string out)))

(defenum ScratchCandidateResult
  (ScratchCandidateOk String)
  (ScratchCandidateErr SnapshotFailureKind))

(define (next-scratch-dir-name [config : (& SnapshotConfig)] [attempt : i64]) : ScratchCandidateResult
  (match (& config.name-source)
    [(ScriptedScratchNames names)
      (if (< attempt (array-length names))
        (let
          [candidate : String (string.copy (& (array-ref names attempt)))]
          [check : SnapshotFailureKind (validate-dest-name (& candidate))]
          (if (failure-ok? (& check))
            (ScratchCandidateOk candidate)
            (ScratchCandidateErr check)))
        (ScratchCandidateErr (ScratchNameCollisionExhausted)))]
    [(RandomScratchNames)
      (match config.fault
        [(SnapshotFaultEntropy)
          (return (ScratchCandidateErr (ScratchEntropyFailure)))]
        [_ unit])
      (let
        [entropy : byte_buf.ByteBuf
          (byte_buf.from-array (__tl_make-array u8 8))]
        (match (crand.fill-random! (byte_buf.as-mut-bytes (&mut entropy)))
          [(OkFillRandom)
            (let
              [hex : String (bytes-to-hex (byte_buf.as-bytes (& entropy)))]
              [candidate : String
                (cat.str-cat
                  (string.copy (& config.scratch-prefix))
                  "-"
                  (string.int->string (fs.process-id))
                  "-"
                  hex
                  "-"
                  (string.int->string attempt))]
              [check : SnapshotFailureKind (validate-dest-name (& candidate))]
              (if (failure-ok? (& check))
                (ScratchCandidateOk candidate)
                (ScratchCandidateErr check)))]
          [(ErrFillRandom _) (ScratchCandidateErr (ScratchEntropyFailure))]))]))

;; ============================================================================
;; Exact Private Cleanup (Never Deletes Outside Sentinels)
;; ============================================================================
(define (cleanup-owner-with-scratch-dir!
  [state : (&mut SnapshotOwnerState)]
  [has-scratch : bool]
  [scratch-dir : rooted.Directory]) : SnapshotCleanupReport
  (when
    state.closed
    (let
      [_ : rooted.Outcome
        (if has-scratch
          (rooted.close-directory! (&mut scratch-dir))
          rooted.Closed)]
      (rooted.drop-directory scratch-dir))
    (return (no-cleanup-report)))
  (set! state.closed true)
  (let
    [dir-identity : rooted.Outcome rooted.Closed]
    [dir-identity-close : rooted.Outcome rooted.Closed]
    [unlink-op : rooted.Outcome rooted.Closed]
    [unlink-close : rooted.Outcome rooted.Closed]
    [remove-op : rooted.Outcome rooted.Closed]
    [remove-close : rooted.Outcome rooted.Closed]
    [scratch-close : rooted.Outcome rooted.Closed]
    [parent-close : rooted.Outcome rooted.Closed]
    (when
      (and
        state.scratch-created
        has-scratch
        (> (array-length state.dirs.live) 0)
        (array-ref state.dirs.live 0))
      (let
        [id-status : rooted.Status
          (rooted.directory-at
            (& (array-ref state.dirs.slots 0))
            (& state.scratch-dir-name)
            (& scratch-dir))]
        (set! dir-identity id-status.operation)
        (set! dir-identity-close id-status.close))
      ;; Always unlink ONLY our exact owned child names through our retained
      ;; `scratch-dir` handle so cleanup follows the retained owner even if a
      ;; concurrent actor replaced `scratch-dir-name` in the parent directory.
      (let
        [identity-ok : bool
          (and
            (rooted.ok? dir-identity)
            (outcome-ok-or-closed? dir-identity-close))]
        [n : i64 (array-length state.created-names)]
        [unlinked-any : bool false]
        [all-unlinks-clean : bool true]
        (for [i (iterator.range 0 n)]
          (let
            [name : String (string.copy (& (array-ref state.created-names i)))]
            (unless
              (string.eq (& name) "")
              (set! unlinked-any true)
              (let
                [u : rooted.Status
                  (rooted.unlink-entry!
                    (& scratch-dir)
                    (& name)
                    rooted.never-cancelled)]
                (if (rooted.ok? u.operation)
                  (set! (array-ref state.created-names i) "")
                  (begin
                    (when
                      (outcome-ok-or-closed? unlink-op)
                      (set! unlink-op u.operation))
                    (unless
                      (match u.operation
                        [(NotFound) true]
                        [_ false])
                      (set! all-unlinks-clean false))))
                (when
                  (and
                    (not (outcome-ok-or-closed? u.close))
                    (outcome-ok-or-closed? unlink-close))
                  (set! unlink-close u.close))))))
        (match state.fault
          [(SnapshotFaultCleanupUnlinkFailure)
            (when
              (outcome-ok-or-closed? unlink-op)
              (set! unlink-op rooted.IoFailure))]
          [_ unit])
        (when
          (and unlinked-any (outcome-ok-or-closed? unlink-op))
          (set! unlink-op rooted.Ok))
        ;; On Windows NTFS, close our retained scratch directory handle before
        ;; removing the empty directory, strictly after `directory-at` verified
        ;; identity and all children were unlinked through `scratch-dir`.
        (cfg
          windows
          (set! scratch-close (rooted.close-directory! (&mut scratch-dir)))
          unit)
        ;; Remove `scratch-dir-name` under `parent` ONLY when `directory-at`
        ;; proved it still names our retained scratch dir and all unlinks
        ;; finished cleanly — NEVER removing a replaced outside sentinel!
        (when
          (and identity-ok all-unlinks-clean)
          (let
            [rm : rooted.Status
              (rooted.remove-empty-directory!
                (& (array-ref state.dirs.slots 0))
                (& state.scratch-dir-name)
                rooted.never-cancelled)]
            (set! remove-op rm.operation)
            (set! remove-close rm.close))
          (match state.fault
            [(SnapshotFaultCleanupRmdirFailure)
              (when (rooted.ok? remove-op) (set! remove-op rooted.IoFailure))]
            [_ unit]))))
    (set! state.scratch-created false)
    (when
      has-scratch
      (cfg
        windows
        (when
          (outcome-ok-or-closed? scratch-close)
          (let
            [sc : rooted.Outcome (rooted.close-directory! (&mut scratch-dir))]
            (unless (outcome-ok-or-closed? sc) (set! scratch-close sc))))
        (set! scratch-close (rooted.close-directory! (&mut scratch-dir)))))
    (rooted.drop-directory scratch-dir)
    (set! parent-close (close-dir-slot! (&mut state.dirs) 0))
    (match state.fault
      [(SnapshotFaultCleanupCloseFailure)
        (when
          (outcome-ok-or-closed? scratch-close)
          (set! scratch-close rooted.CloseFailure))]
      [_ unit])
    (SnapshotCleanupReport
      true
      dir-identity
      dir-identity-close
      unlink-op
      unlink-close
      remove-op
      remove-close
      scratch-close
      parent-close)))

(define (cleanup-owner-state! [state : (&mut SnapshotOwnerState)]) : SnapshotCleanupReport
  (when state.closed (return (no-cleanup-report)))
  (let
    [has-scratch : bool
      (and (> (array-length state.dirs.live) 1) (array-ref state.dirs.live 1))]
    (if has-scratch
      (let
        [taken : (Tuple bool rooted.Directory)
          (__tl_array-take! state.dirs.slots state.dirs.live 1)]
        (cleanup-owner-with-scratch-dir!
          state
          (tuple-ref taken 0)
          (tuple-ref taken 1)))
      (let
        [dummy : rooted.Directory (rooted.open-root "" rooted.never-cancelled)]
        (cleanup-owner-with-scratch-dir! state false dummy)))))

;; ============================================================================
;; Session Acquisition, Bounded Streaming Materialization, and Verification
;; ============================================================================
(define (flip-first-digest-byte [digest : (& sha.Sha256Digest)]) : sha.Sha256Digest
  (let
    [raw : (Array u8 32) (sha.digest-bytes digest)]
    (set! (array-ref raw 0) (bit-xor (array-ref raw 0) (cast 255 : u8)))
    (sha.Sha256Digest raw)))

(define (zero-digest) : sha.Sha256Digest
  (sha.Sha256Digest
    (array
      (cast 0 : u8)
      (cast 0 : u8)
      (cast 0 : u8)
      (cast 0 : u8)
      (cast 0 : u8)
      (cast 0 : u8)
      (cast 0 : u8)
      (cast 0 : u8)
      (cast 0 : u8)
      (cast 0 : u8)
      (cast 0 : u8)
      (cast 0 : u8)
      (cast 0 : u8)
      (cast 0 : u8)
      (cast 0 : u8)
      (cast 0 : u8)
      (cast 0 : u8)
      (cast 0 : u8)
      (cast 0 : u8)
      (cast 0 : u8)
      (cast 0 : u8)
      (cast 0 : u8)
      (cast 0 : u8)
      (cast 0 : u8)
      (cast 0 : u8)
      (cast 0 : u8)
      (cast 0 : u8)
      (cast 0 : u8)
      (cast 0 : u8)
      (cast 0 : u8)
      (cast 0 : u8)
      (cast 0 : u8))))

;: Begin an operation-owned snapshot materialization session.
;: Opens `scratch-parent-path` once, validates directory control, acquires one
;: process-unique private scratch directory via exclusive `create-directory`
;: retries (pre-poll cancel, `never-cancelled` into `create-directory`, post-poll
;: cancel after owning handle), and allocates one reusable 64 KiB buffer.
(define (begin-snapshot-session
  [scratch-parent-path : (& str)]
  [config : (& SnapshotConfig)]
  [cancel : (-> bool)]) : SnapshotSessionResult
  (let
    [pcheck : SnapshotFailureKind
      (validate-scratch-parent-path scratch-parent-path)]
    (unless
      (failure-ok? (& pcheck))
      (return
        (SnapshotSessionErr
          (err-report pcheck -1 rooted.Closed rooted.Closed (no-cleanup-report))))))
  (let
    [ccheck : SnapshotFailureKind (validate-snapshot-config config)]
    (unless
      (failure-ok? (& ccheck))
      (return
        (SnapshotSessionErr
          (err-report ccheck -1 rooted.Closed rooted.Closed (no-cleanup-report))))))
  (when
    (cancel)
    (return
      (SnapshotSessionErr
        (err-report
          (Cancelled)
          -1
          rooted.Closed
          rooted.Closed
          (no-cleanup-report)))))
  (let
    [parent : rooted.Directory (rooted.open-root scratch-parent-path cancel)]
    [pstatus : rooted.Status (rooted.directory-status (& parent))]
    (unless
      (rooted.ok? pstatus.operation)
      (let
        [pclose : rooted.Outcome
          (match pstatus.close
            [(Closed) (rooted.close-directory! (&mut parent))]
            [_ pstatus.close])]
        [why : SnapshotFailureKind
          (match pstatus.operation
            [(Cancelled) (Cancelled)]
            [_ (RootedError pstatus.operation)])]
        (rooted.drop-directory parent)
        (return
          (SnapshotSessionErr
            (err-report
              why
              -1
              rooted.Closed
              pclose
              (SnapshotCleanupReport
                true
                rooted.Closed
                rooted.Closed
                rooted.Closed
                rooted.Closed
                rooted.Closed
                rooted.Closed
                rooted.Closed
                pclose))))))
    (let
      [ctrl : rooted.Outcome (rooted.directory-control (& parent))]
      (unless
        (rooted.ok? ctrl)
        (let
          [pclose : rooted.Outcome (rooted.close-directory! (&mut parent))]
          (rooted.drop-directory parent)
          (return
            (SnapshotSessionErr
              (err-report
                (RootedError ctrl)
                -1
                rooted.Closed
                pclose
                (SnapshotCleanupReport
                  true
                  rooted.Closed
                  rooted.Closed
                  rooted.Closed
                  rooted.Closed
                  rooted.Closed
                  rooted.Closed
                  rooted.Closed
                  pclose)))))))
    (let
      [attempt : i64 0]
      (while (< attempt config.max-create-retries)
        ;; Pre-poll cancellation before exclusive create.
        (when
          (cancel)
          (let
            [pclose : rooted.Outcome (rooted.close-directory! (&mut parent))]
            (rooted.drop-directory parent)
            (return
              (SnapshotSessionErr
                (err-report
                  (Cancelled)
                  -1
                  rooted.Closed
                  pclose
                  (SnapshotCleanupReport
                    true
                    rooted.Closed
                    rooted.Closed
                    rooted.Closed
                    rooted.Closed
                    rooted.Closed
                    rooted.Closed
                    rooted.Closed
                    pclose))))))
        (match (next-scratch-dir-name config attempt)
          [(ScratchCandidateErr why)
            (let
              [pclose : rooted.Outcome (rooted.close-directory! (&mut parent))]
              (rooted.drop-directory parent)
              (return
                (SnapshotSessionErr
                  (err-report
                    why
                    -1
                    rooted.Closed
                    pclose
                    (SnapshotCleanupReport
                      true
                      rooted.Closed
                      rooted.Closed
                      rooted.Closed
                      rooted.Closed
                      rooted.Closed
                      rooted.Closed
                      rooted.Closed
                      pclose)))))]
          [(ScratchCandidateOk candidate)
            ;; Pass `never-cancelled` into `create-directory` so we never
            ;; orphan a created directory on cancel; poll immediately after
            ;; owning the handle and clean up through the retained owner.
            (let
              [scratch : rooted.Directory
                (rooted.create-directory
                  (& parent)
                  (& candidate)
                  rooted.never-cancelled)]
              [sstatus : rooted.Status (rooted.directory-status (& scratch))]
              (cond
                [(rooted.ok? sstatus.operation)
                  (let
                    [inner : SnapshotSessionInner
                      (SnapshotSessionInner
                        (SnapshotOwnerState
                          false
                          false
                          true
                          (effective-max-bytes config)
                          config.flush-files
                          (copy-fault (& config.fault))
                          ""
                          (string.copy scratch-parent-path)
                          candidate
                          ""
                          (empty-dir-table)
                          (__tl_make-array)
                          (__tl_make-array)
                          (byte_buf.from-array
                            (__tl_make-array u8 snapshot-stream-buffer-bytes))))]
                    (__tl_array-push! inner.state.dirs.slots parent)
                    (__tl_array-push! inner.state.dirs.live true)
                    (__tl_array-push! inner.state.dirs.slots scratch)
                    (__tl_array-push! inner.state.dirs.live true)
                    ;; Post-poll cancellation now that we own the handle.
                    (when
                      (cancel)
                      (let
                        [clean : SnapshotCleanupReport
                          (cleanup-owner-state! (&mut inner.state))]
                        (drop-snapshot-session-inner inner)
                        (return
                          (SnapshotSessionErr
                            (err-report
                              (Cancelled)
                              -1
                              rooted.Closed
                              rooted.Closed
                              clean)))))
                    (return (SnapshotSessionOk (SnapshotSession inner))))]
                [(match sstatus.operation
                    [(AlreadyExists) true]
                    [_ false])
                  (let
                    [_ : rooted.Outcome
                      (rooted.close-directory! (&mut scratch))]
                    (rooted.drop-directory scratch)
                    (+= attempt 1))]
                [else
                  (let
                    [sclose : rooted.Outcome
                      (rooted.close-directory! (&mut scratch))]
                    [pclose : rooted.Outcome
                      (rooted.close-directory! (&mut parent))]
                    (rooted.drop-directory scratch)
                    (rooted.drop-directory parent)
                    (return
                      (SnapshotSessionErr
                        (err-report
                          (RootedError sstatus.operation)
                          -1
                          rooted.Closed
                          sclose
                          (SnapshotCleanupReport
                            true
                            rooted.Closed
                            rooted.Closed
                            rooted.Closed
                            rooted.Closed
                            rooted.Closed
                            rooted.Closed
                            sclose
                            pclose)))))]))]))
      (let
        [pclose : rooted.Outcome (rooted.close-directory! (&mut parent))]
        (rooted.drop-directory parent)
        (SnapshotSessionErr
          (err-report
            (ScratchNameCollisionExhausted)
            -1
            rooted.Closed
            pclose
            (SnapshotCleanupReport
              true
              rooted.Closed
              rooted.Closed
              rooted.Closed
              rooted.Closed
              rooted.Closed
              rooted.Closed
              rooted.Closed
              pclose)))))))

(define (rehash-scratch-reader!
  [reader : (&mut rooted.Reader)]
  [buffer : (&mut byte_buf.ByteBuf)]
  [expected-len : i64]
  [cancel : (-> bool)]
  [fault-read : bool]) : (Tuple SnapshotFailureKind sha.Sha256Digest)
  (when
    fault-read
    (return (tuple (VerifyReadFailure rooted.IoFailure) (zero-digest))))
  (let
    [buf-cap : i64 (byte_buf.len buffer)]
    [read-cancel
      (lambda ([_step : fs.RootedReadStep]) : bool
        (cancel))]
    [hasher : sha.Sha256State (sha.new)]
    [seen : i64 0]
    (while (< seen expected-len)
      (when (cancel) (return (tuple (Cancelled) (zero-digest))))
      (let
        [rem : i64 (- expected-len seen)]
        [req : i64
          (if (< rem buf-cap)
            rem
            buf-cap)]
        (match (rooted.read-into!
          reader
          (byte_buf.as-mut-bytes buffer)
          req
          read-cancel)
          [(Err outcome)
            (return
              (tuple
                (match outcome
                  [(Cancelled) (Cancelled)]
                  [_ (VerifyReadFailure outcome)])
                (zero-digest)))]
          [(Ok 0) (return (tuple (VerifyLengthMismatch) (zero-digest)))]
          [(Ok count)
            (when
              (or (< count 0) (> count req))
              (return (tuple (VerifyLengthMismatch) (zero-digest))))
            (let
              [slice
                (byte_buf.bytes-slice-view (byte_buf.as-bytes buffer) 0 count)]
              (match (sha.update! (&mut hasher) slice)
                [(Sha256UpdateOk) (+= seen count)]
                [(Sha256UpdateErr _)
                  (return (tuple (DigestError) (zero-digest)))]))])))
    ;; Prove exact EOF with a positive 1-byte probe read.
    (when (cancel) (return (tuple (Cancelled) (zero-digest))))
    (match (rooted.read-into!
      reader
      (byte_buf.as-mut-bytes buffer)
      1
      read-cancel)
      [(Err outcome)
        (return
          (tuple
            (match outcome
              [(Cancelled) (Cancelled)]
              [_ (VerifyReadFailure outcome)])
            (zero-digest)))]
      [(Ok 0) unit]
      [(Ok _) (return (tuple (VerifyLengthMismatch) (zero-digest)))])
    (match (sha.finalize! (&mut hasher))
      [(Sha256FinalizeOk digest) (tuple (SnapshotOk) digest)]
      [(Sha256FinalizeErr _) (tuple (DigestError) (zero-digest))])))

;: Admit and materialize one verified component from `gen` into `session`.
;: Preserves original insertion / logical link order, rejects duplicate logical
;: roles, duplicate or Windows case-insensitive colliding destination names,
;: unsafe names/tool text, unsupported modes, closed owners, and unadmitted
;: roles. Streams through the session's single 64 KiB buffer, seals/closes with
;: role portable intent, and independently reopens and verifies the scratch file
;: (kind, links, length, SHA-256, mode, identity) before returning.
(define (add-generation-component!
  [session : (&mut SnapshotSession)]
  [gen : (&mut txn.VerifiedSupportGeneration)]
  [req : (& SnapshotComponentRequest)]
  [cancel : (-> bool)]) : SnapshotReport
  (let
    [entry-idx : i64 (array-length session.inner.state.entries)]
    (when
      session.inner.state.closed
      (return
        (err-report
          (SessionClosed)
          entry-idx
          rooted.Closed
          rooted.Closed
          (no-cleanup-report))))
    (when
      session.inner.state.failed
      (return
        (err-report
          (SessionFailed)
          entry-idx
          rooted.Closed
          rooted.Closed
          (no-cleanup-report))))
    (when
      (>= entry-idx snapshot-max-components)
      (set! session.inner.state.failed true)
      (return
        (err-report
          (TooManyComponents)
          entry-idx
          rooted.Closed
          rooted.Closed
          (no-cleanup-report))))
    (when
      (txn.generation-closed? gen)
      (set! session.inner.state.failed true)
      (return
        (err-report
          (SourceOwnerClosed)
          entry-idx
          rooted.Closed
          rooted.Closed
          (no-cleanup-report))))
    (let
      [lcheck : SnapshotFailureKind
        (validate-role-id (& req.logical-role) true)]
      (unless
        (failure-ok? (& lcheck))
        (set! session.inner.state.failed true)
        (return
          (err-report
            lcheck
            entry-idx
            rooted.Closed
            rooted.Closed
            (no-cleanup-report)))))
    (let
      [scheck : SnapshotFailureKind
        (validate-role-id (& req.source-role) false)]
      (unless
        (failure-ok? (& scheck))
        (set! session.inner.state.failed true)
        (return
          (err-report
            scheck
            entry-idx
            rooted.Closed
            rooted.Closed
            (no-cleanup-report)))))
    (let
      [dcheck : SnapshotFailureKind (validate-dest-name (& req.dest-name))]
      (unless
        (failure-ok? (& dcheck))
        (set! session.inner.state.failed true)
        (return
          (err-report
            dcheck
            entry-idx
            rooted.Closed
            rooted.Closed
            (no-cleanup-report)))))
    ;; Reject duplicate logical roles, exact duplicate destination names, and
    ;; Windows case-insensitive destination collisions across the session.
    (for [i (iterator.range 0 entry-idx)]
      (let
        [prev (& (array-ref session.inner.state.entries i))]
        (when
          (string.eq (& prev.logical-role) (& req.logical-role))
          (set! session.inner.state.failed true)
          (return
            (err-report
              (DuplicateLogicalRole)
              entry-idx
              rooted.Closed
              rooted.Closed
              (no-cleanup-report))))
        (when
          (string.eq (& prev.dest-name) (& req.dest-name))
          (set! session.inner.state.failed true)
          (return
            (err-report
              (DuplicateDestName)
              entry-idx
              rooted.Closed
              rooted.Closed
              (no-cleanup-report))))
        (when
          (names-case-insensitive-eq? (& prev.dest-name) (& req.dest-name))
          (set! session.inner.state.failed true)
          (return
            (err-report
              (CaseInsensitiveDestCollision)
              entry-idx
              rooted.Closed
              rooted.Closed
              (no-cleanup-report))))))
    ;; Admit strictly from the resolved `#7616` generation.
    (let
      [src-idx : i64 (txn.generation-find-role gen (& req.source-role))]
      (when
        (< src-idx 0)
        (set! session.inner.state.failed true)
        (return
          (err-report
            (UnadmittedComponent)
            entry-idx
            rooted.Closed
            rooted.Closed
            (no-cleanup-report))))
      (let
        [binding : txn.ComponentBinding
          (copy-binding (txn.generation-binding-at gen src-idx))]
        [expected-len : i64 binding.length]
        (unless
          (intent-admits-source-mode? (& req.intent) (& binding.mode))
          (set! session.inner.state.failed true)
          (return
            (err-report
              (UnsupportedMode)
              entry-idx
              rooted.Closed
              rooted.Closed
              (no-cleanup-report))))
        (when
          (or
            (< expected-len 0)
            (> expected-len session.inner.state.max-component-bytes))
          (set! session.inner.state.failed true)
          (return
            (err-report
              (SizeOverflow)
              entry-idx
              rooted.Closed
              rooted.Closed
              (no-cleanup-report))))
        (when
          (cancel)
          (set! session.inner.state.failed true)
          (return
            (err-report
              (Cancelled)
              entry-idx
              rooted.Closed
              rooted.Closed
              (no-cleanup-report))))
        (let
          [read-cancel
            (lambda ([_step : fs.RootedReadStep]) : bool
              (cancel))]
          ;; Pre-check retained source reader identity before copying.
          (when
            (match session.inner.state.fault
              [(SnapshotFaultSourceIdentityBefore) true]
              [_ false])
            (set! session.inner.state.failed true)
            (return
              (err-report
                (SourceIdentityChanged)
                entry-idx
                rooted.Closed
                rooted.Closed
                (no-cleanup-report))))
          (match (txn.generation-current-snapshot gen src-idx read-cancel)
            [(GenerationSnapshotErr outcome)
              (set! session.inner.state.failed true)
              (return
                (err-report
                  (match outcome
                    [(Closed) (SourceOwnerClosed)]
                    [(Cancelled) (Cancelled)]
                    [_ (RootedError outcome)])
                  entry-idx
                  rooted.Closed
                  rooted.Closed
                  (no-cleanup-report)))]
            [(GenerationSnapshotOk snap-before)
              (let
                [id-err : SnapshotFailureKind
                  (check-source-snapshot
                    (& snap-before)
                    (txn.generation-snapshot-at gen src-idx)
                    (& binding))]
                (unless
                  (failure-ok? (& id-err))
                  (set! session.inner.state.failed true)
                  (return
                    (err-report
                      id-err
                      entry-idx
                      rooted.Closed
                      rooted.Closed
                      (no-cleanup-report)))))])
          ;; Rewind source reader to byte offset zero.
          (let
            [rw : rooted.Outcome
              (match session.inner.state.fault
                [(SnapshotFaultRewindFailure) rooted.IoFailure]
                [_ (txn.generation-rewind-reader! gen src-idx read-cancel)])]
            (unless
              (rooted.ok? rw)
              (set! session.inner.state.failed true)
              (return
                (err-report
                  (match rw
                    [(Cancelled) (Cancelled)]
                    [(Closed) (SourceOwnerClosed)]
                    [_ (SourceRewindFailure rw)])
                  entry-idx
                  rooted.Closed
                  rooted.Closed
                  (no-cleanup-report)))))
          ;; Exclusively create scratch child file relative to retained scratch dir.
          (when
            (cancel)
            (set! session.inner.state.failed true)
            (return
              (err-report
                (Cancelled)
                entry-idx
                rooted.Closed
                rooted.Closed
                (no-cleanup-report))))
          (let
            [file : rooted.File
              (rooted.create-file
                (& (array-ref session.inner.state.dirs.slots 1))
                (& req.dest-name)
                rooted.never-cancelled)]
            [fstatus : rooted.Status (rooted.file-status (& file))]
            (unless
              (rooted.ok? fstatus.operation)
              (let
                [fclose : rooted.Outcome
                  (match fstatus.close
                    [(Closed) (rooted.close-file! (&mut file))]
                    [_ fstatus.close])]
                (rooted.drop-file file)
                (set! session.inner.state.failed true)
                (return
                  (err-report
                    (RootedError fstatus.operation)
                    entry-idx
                    rooted.Closed
                    fclose
                    (no-cleanup-report)))))
            ;; Record created child immediately so exact cleanup removes it on any failure.
            (__tl_array-push!
              session.inner.state.created-names
              (string.copy (& req.dest-name)))
            ;; Post-poll cancellation after owning the created file.
            (when
              (cancel)
              (let
                [fclose : rooted.Outcome (rooted.close-file! (&mut file))]
                (rooted.drop-file file)
                (set! session.inner.state.failed true)
                (return
                  (err-report
                    (Cancelled)
                    entry-idx
                    rooted.Closed
                    fclose
                    (no-cleanup-report)))))
            ;; Stream bytes from retained source reader to exclusive scratch writer
            ;; using ONE reusable 64 KiB buffer, computing exact length + SHA-256.
            (let
              [buf-cap : i64 (byte_buf.len (& session.inner.state.buffer))]
              [chunk-limit : i64
                (match session.inner.state.fault
                  [(SnapshotFaultShortRead)
                    (if (< 13 buf-cap)
                      13
                      buf-cap)]
                  [_ buf-cap])]
              [hasher : sha.Sha256State (sha.new)]
              [copied : i64 0]
              [stream-err : SnapshotFailureKind (SnapshotOk)]
              (while (< copied expected-len)
                (when (cancel) (set! stream-err (Cancelled)) (break))
                (when
                  (match session.inner.state.fault
                    [(SnapshotFaultReadFailure) true]
                    [_ false])
                  (set! stream-err (ReadFailure rooted.IoFailure))
                  (break))
                (when
                  (match session.inner.state.fault
                    [(SnapshotFaultZeroProgress) true]
                    [_ false])
                  (set! stream-err (ZeroProgress))
                  (break))
                (when
                  (match session.inner.state.fault
                    [(SnapshotFaultEarlyEof) true]
                    [_ false])
                  (set! stream-err (EarlyEof))
                  (break))
                (when
                  (match session.inner.state.fault
                    [(SnapshotFaultOverflow) true]
                    [_ false])
                  (set! stream-err (SizeOverflow))
                  (break))
                (let
                  [rem : i64 (- expected-len copied)]
                  [want : i64
                    (if (< rem chunk-limit)
                      rem
                      chunk-limit)]
                  (match (txn.generation-read-into!
                    gen
                    src-idx
                    (byte_buf.as-mut-bytes (&mut session.inner.state.buffer))
                    want
                    read-cancel)
                    [(Err outcome)
                      (set!
                        stream-err
                        (match outcome
                          [(Cancelled) (Cancelled)]
                          [(Closed) (SourceOwnerClosed)]
                          [_ (ReadFailure outcome)]))
                      (break)]
                    [(Ok 0)
                      (set! stream-err (EarlyEof))
                      (break)]
                    [(Ok count)
                      (when
                        (< count 0)
                        (set! stream-err (ZeroProgress))
                        (break))
                      (when
                        (>
                          count
                          (- session.inner.state.max-component-bytes copied))
                        (set! stream-err (SizeOverflow))
                        (break))
                      (when
                        (> count want)
                        (set! stream-err (ExtraBytes))
                        (break))
                      (let
                        [slice
                          (byte_buf.bytes-slice-view
                            (byte_buf.as-bytes (& session.inner.state.buffer))
                            0
                            count)]
                        (match (sha.update! (&mut hasher) slice)
                          [(Sha256UpdateOk) unit]
                          [(Sha256UpdateErr _)
                            (set! stream-err (DigestError))
                            (break)])
                        (let
                          [wout : rooted.Outcome
                            (match session.inner.state.fault
                              [(SnapshotFaultWriteFailure) rooted.WriteFailure]
                              [_
                                (rooted.write-chunk!
                                  (&mut file)
                                  slice
                                  count
                                  cancel)])]
                          (unless
                            (rooted.ok? wout)
                            (set!
                              stream-err
                              (match wout
                                [(Cancelled) (Cancelled)]
                                [_ (WriteFailure wout)]))
                            (break)))
                        (+= copied count))])))
              ;; Probe 1 extra byte after reaching `expected-len` to detect extra bytes.
              (when
                (failure-ok? (& stream-err))
                (when (cancel) (set! stream-err (Cancelled)))
                (when
                  (and
                    (failure-ok? (& stream-err))
                    (match session.inner.state.fault
                      [(SnapshotFaultExtraBytes) true]
                      [_ false]))
                  (set! stream-err (ExtraBytes)))
                (when
                  (failure-ok? (& stream-err))
                  (match (txn.generation-read-into!
                    gen
                    src-idx
                    (byte_buf.as-mut-bytes (&mut session.inner.state.buffer))
                    1
                    read-cancel)
                    [(Err outcome)
                      (set!
                        stream-err
                        (match outcome
                          [(Cancelled) (Cancelled)]
                          [(Closed) (SourceOwnerClosed)]
                          [_ (ReadFailure outcome)]))]
                    [(Ok 0) unit]
                    [(Ok _) (set! stream-err (ExtraBytes))])))
              (unless
                (failure-ok? (& stream-err))
                (let
                  [fclose : rooted.Outcome (rooted.close-file! (&mut file))]
                  (rooted.drop-file file)
                  (set! session.inner.state.failed true)
                  (return
                    (err-report
                      stream-err
                      entry-idx
                      rooted.Closed
                      fclose
                      (no-cleanup-report)))))
              ;; Finalize SHA-256 and compare against the verified `#7616` binding.
              (match (sha.finalize! (&mut hasher))
                [(Sha256FinalizeErr _)
                  (let
                    [fclose : rooted.Outcome (rooted.close-file! (&mut file))]
                    (rooted.drop-file file)
                    (set! session.inner.state.failed true)
                    (return
                      (err-report
                        (DigestError)
                        entry-idx
                        rooted.Closed
                        fclose
                        (no-cleanup-report))))]
                [(Sha256FinalizeOk computed)
                  (let
                    [checked-digest : sha.Sha256Digest
                      (match session.inner.state.fault
                        [(SnapshotFaultDigestMismatch)
                          (flip-first-digest-byte (& computed))]
                        [_ computed])]
                    (unless
                      (sha.digest-eq? (& checked-digest) (& binding.digest))
                      (let
                        [fclose : rooted.Outcome
                          (rooted.close-file! (&mut file))]
                        (rooted.drop-file file)
                        (set! session.inner.state.failed true)
                        (return
                          (err-report
                            (DigestMismatch)
                            entry-idx
                            rooted.Closed
                            fclose
                            (no-cleanup-report))))))])
              ;; Seal with portable role intent, optional flush, and close once.
              (let
                [target-mode : rooted.FileMode
                  (intent-target-file-mode (& req.intent))]
                [finished : rooted.Finished
                  (rooted.seal!
                    (&mut file)
                    target-mode
                    session.inner.state.flush-files
                    cancel)]
                [op-raw : rooted.Outcome finished.status.operation]
                [close-raw : rooted.Outcome finished.status.close]
                [op-out : rooted.Outcome
                  (match session.inner.state.fault
                    [(SnapshotFaultModeFailure) rooted.ModeFailure]
                    [(SnapshotFaultFlushFailure) rooted.FlushFailure]
                    [(SnapshotFaultFlushAndCloseFailure) rooted.FlushFailure]
                    [_ op-raw])]
                [flush-out : rooted.Outcome
                  (cond
                    [(match op-out
                        [(FlushFailure) true]
                        [_ false])
                      rooted.FlushFailure]
                    [session.inner.state.flush-files
                      (if (rooted.ok? op-out)
                        rooted.Ok
                        rooted.Closed)]
                    [else rooted.Closed])]
                [close-out : rooted.Outcome
                  (match session.inner.state.fault
                    [(SnapshotFaultCloseFailure) rooted.CloseFailure]
                    [(SnapshotFaultFlushAndCloseFailure) rooted.CloseFailure]
                    [_ close-raw])]
                (rooted.drop-file file)
                (unless
                  (rooted.ok? op-out)
                  (let
                    [why : SnapshotFailureKind
                      (match op-out
                        [(Cancelled) (Cancelled)]
                        [(ModeFailure) (ModeFailure op-out)]
                        [(FlushFailure) (FlushFailure op-out)]
                        [(WriteFailure) (WriteFailure op-out)]
                        [(CloseFailure) (CloseFailure op-out)]
                        [_ (RootedError op-out)])]
                    (set! session.inner.state.failed true)
                    (return
                      (err-report
                        why
                        entry-idx
                        flush-out
                        close-out
                        (no-cleanup-report)))))
                (unless
                  (rooted.ok? close-out)
                  (set! session.inner.state.failed true)
                  (return
                    (err-report
                      (CloseFailure close-out)
                      entry-idx
                      flush-out
                      close-out
                      (no-cleanup-report))))
                ;; Post-check source identity after streaming and rewind source
                ;; reader to 0 so `gen` stays reusable.
                (when
                  (match session.inner.state.fault
                    [(SnapshotFaultSourceIdentityAfter) true]
                    [_ false])
                  (set! session.inner.state.failed true)
                  (return
                    (err-report
                      (SourceIdentityChanged)
                      entry-idx
                      flush-out
                      close-out
                      (no-cleanup-report))))
                (match (txn.generation-current-snapshot gen src-idx read-cancel)
                  [(GenerationSnapshotErr outcome)
                    (set! session.inner.state.failed true)
                    (return
                      (err-report
                        (match outcome
                          [(Closed) (SourceOwnerClosed)]
                          [(Cancelled) (Cancelled)]
                          [_ (RootedError outcome)])
                        entry-idx
                        flush-out
                        close-out
                        (no-cleanup-report)))]
                  [(GenerationSnapshotOk snap-after)
                    (let
                      [id-err : SnapshotFailureKind
                        (check-source-snapshot
                          (& snap-after)
                          (txn.generation-snapshot-at gen src-idx)
                          (& binding))]
                      (unless
                        (failure-ok? (& id-err))
                        (set! session.inner.state.failed true)
                        (return
                          (err-report
                            id-err
                            entry-idx
                            flush-out
                            close-out
                            (no-cleanup-report)))))])
                (let
                  [rw-after : rooted.Outcome
                    (txn.generation-rewind-reader! gen src-idx read-cancel)]
                  (unless
                    (rooted.ok? rw-after)
                    (set! session.inner.state.failed true)
                    (return
                      (err-report
                        (match rw-after
                          [(Cancelled) (Cancelled)]
                          [(Closed) (SourceOwnerClosed)]
                          [_ (SourceRewindFailure rw-after)])
                        entry-idx
                        flush-out
                        close-out
                        (no-cleanup-report)))))
                ;; Independently reopen and verify the sealed scratch file
                ;; (kind, link count, length, SHA-256, mode, identity) and close
                ;; the verification reader before admitting the entry.
                (when
                  (cancel)
                  (set! session.inner.state.failed true)
                  (return
                    (err-report
                      (Cancelled)
                      entry-idx
                      flush-out
                      close-out
                      (no-cleanup-report))))
                (when
                  (match session.inner.state.fault
                    [(SnapshotFaultVerifyReopenFailure) true]
                    [_ false])
                  (set! session.inner.state.failed true)
                  (return
                    (err-report
                      (VerifyReopenFailure rooted.IoFailure)
                      entry-idx
                      flush-out
                      close-out
                      (no-cleanup-report))))
                (with
                  ([vreader
                      (rooted.open-reader
                        (& (array-ref session.inner.state.dirs.slots 1))
                        (& req.dest-name)
                        read-cancel)
                      rooted.drop-reader])
                  (let
                    [vrstatus : rooted.Status
                      (rooted.reader-status (& vreader))]
                    (unless
                      (rooted.ok? vrstatus.operation)
                      (let
                        [vclose : rooted.Outcome
                          (match vrstatus.close
                            [(Closed) (rooted.close-reader! (&mut vreader))]
                            [_ vrstatus.close])]
                        [why : SnapshotFailureKind
                          (match vrstatus.operation
                            [(Cancelled) (Cancelled)]
                            [_ (VerifyReopenFailure vrstatus.operation)])]
                        (set! session.inner.state.failed true)
                        (return
                          (err-report
                            why
                            entry-idx
                            flush-out
                            vclose
                            (no-cleanup-report)))))
                    (let
                      [vsnap1 : rooted.ReaderSnapshot
                        (rooted.reader-snapshot (& vreader) read-cancel)]
                      [vsnap1-err : SnapshotFailureKind
                        (match session.inner.state.fault
                          [(SnapshotFaultVerifyModeMismatch)
                            (VerifyModeMismatch)]
                          [_
                            (check-scratch-snapshot
                              (& vsnap1)
                              expected-len
                              target-mode)])]
                      (unless
                        (failure-ok? (& vsnap1-err))
                        (let
                          [vclose : rooted.Outcome
                            (rooted.close-reader! (&mut vreader))]
                          (set! session.inner.state.failed true)
                          (return
                            (err-report
                              vsnap1-err
                              entry-idx
                              flush-out
                              vclose
                              (no-cleanup-report)))))
                      (let
                        [rehashed : (Tuple SnapshotFailureKind sha.Sha256Digest)
                          (rehash-scratch-reader!
                            (&mut vreader)
                            (&mut session.inner.state.buffer)
                            expected-len
                            cancel
                            (match session.inner.state.fault
                              [(SnapshotFaultVerifyReadFailure) true]
                              [_ false]))]
                        [rh-err : SnapshotFailureKind (tuple-ref rehashed 0)]
                        [rh-digest : sha.Sha256Digest
                          (match session.inner.state.fault
                            [(SnapshotFaultVerifyDigestMismatch)
                              (flip-first-digest-byte (& binding.digest))]
                            [_ (tuple-ref rehashed 1)])]
                        (unless
                          (failure-ok? (& rh-err))
                          (let
                            [vclose : rooted.Outcome
                              (rooted.close-reader! (&mut vreader))]
                            (set! session.inner.state.failed true)
                            (return
                              (err-report
                                rh-err
                                entry-idx
                                flush-out
                                vclose
                                (no-cleanup-report)))))
                        (unless
                          (sha.digest-eq? (& rh-digest) (& binding.digest))
                          (let
                            [vclose : rooted.Outcome
                              (rooted.close-reader! (&mut vreader))]
                            (set! session.inner.state.failed true)
                            (return
                              (err-report
                                (VerifyDigestMismatch)
                                entry-idx
                                flush-out
                                vclose
                                (no-cleanup-report)))))
                        (let
                          [vsnap2 : rooted.ReaderSnapshot
                            (rooted.reader-snapshot (& vreader) read-cancel)]
                          [vsnap2-err : SnapshotFailureKind
                            (check-scratch-snapshot
                              (& vsnap2)
                              expected-len
                              target-mode)]
                          [vclose-raw : rooted.Outcome
                            (rooted.close-reader! (&mut vreader))]
                          [vclose : rooted.Outcome
                            (match session.inner.state.fault
                              [(SnapshotFaultVerifyCloseFailure)
                                (if (outcome-ok-or-closed? vclose-raw)
                                  rooted.CloseFailure
                                  vclose-raw)]
                              [_ vclose-raw])]
                          (unless
                            (and
                              (failure-ok? (& vsnap2-err))
                              (rooted.same-file-identity? (& vsnap1) (& vsnap2)))
                            (set! session.inner.state.failed true)
                            (return
                              (err-report
                                (if (failure-ok? (& vsnap2-err))
                                  (VerifyIdentityChanged)
                                  vsnap2-err)
                                entry-idx
                                flush-out
                                vclose
                                (no-cleanup-report))))
                          (unless
                            (rooted.ok? vclose)
                            (set! session.inner.state.failed true)
                            (return
                              (err-report
                                (VerifyCloseFailure vclose)
                                entry-idx
                                flush-out
                                vclose
                                (no-cleanup-report))))
                          (__tl_array-push!
                            session.inner.state.entries
                            (SnapshotEntry
                              (string.copy (& req.logical-role))
                              (string.copy (& req.dest-name))
                              ""
                              (copy-intent (& req.intent))
                              binding))
                          (SnapshotReport
                            (SnapshotOk)
                            entry-idx
                            flush-out
                            vclose
                            (no-cleanup-report)))))))))))))))

;: Materialize an ordered list of components from one resolved generation.
(define (add-generation-components!
  [session : (&mut SnapshotSession)]
  [gen : (&mut txn.VerifiedSupportGeneration)]
  [requests : (& (__tl_dyn-array SnapshotComponentRequest))]
  [cancel : (-> bool)]) : SnapshotReport
  (let
    [n : i64 (array-length (deref requests))]
    (when
      (<= n 0)
      (set! session.inner.state.failed true)
      (return
        (err-report
          (EmptySnapshot)
          -1
          rooted.Closed
          rooted.Closed
          (no-cleanup-report))))
    (for [i (iterator.range 0 n)]
      (let
        [rep : SnapshotReport
          (add-generation-component!
            session
            gen
            (& (array-ref (deref requests) i))
            cancel)]
        (unless (failure-ok? (& rep.primary)) (return rep))))
    (ok-report (- n 1))))

;: Abort a `SnapshotSession`, removing all owned private scratch files and
;: directory cleanly.
(define (abort-snapshot-session! [session : SnapshotSession]) : SnapshotCleanupReport
  (let
    [inner : SnapshotSessionInner session.inner]
    [clean : SnapshotCleanupReport (cleanup-owner-state! (&mut inner.state))]
    (drop-snapshot-session-inner inner)
    clean))

;: Finalize a verified `SnapshotSession` into a move-only `ConsumerSnapshot`.
;: Re-checks retained scratch directory identity via `directory-at` before
;: constructing any operational scratch pathname, drops the streaming buffer,
;: and preserves exact logical order. On any error, cleans up privately and
;: returns `SnapshotErr` without ever returning a partial snapshot.
(define (finalize-snapshot! [session : SnapshotSession] [cancel : (-> bool)]) : SnapshotResult
  (let
    [inner : SnapshotSessionInner session.inner]
    (when
      (or inner.state.closed inner.state.failed)
      (let
        [why : SnapshotFailureKind
          (if inner.state.closed
            (SessionClosed)
            (SessionFailed))]
        [clean : SnapshotCleanupReport
          (cleanup-owner-state! (&mut inner.state))]
        (drop-snapshot-session-inner inner)
        (return
          (SnapshotErr (err-report why -1 rooted.Closed rooted.Closed clean)))))
    (let
      [n : i64 (array-length inner.state.entries)]
      (when
        (<= n 0)
        (let
          [clean : SnapshotCleanupReport
            (cleanup-owner-state! (&mut inner.state))]
          (drop-snapshot-session-inner inner)
          (return
            (SnapshotErr
              (err-report (EmptySnapshot) -1 rooted.Closed rooted.Closed clean)))))
      (when
        (cancel)
        (let
          [clean : SnapshotCleanupReport
            (cleanup-owner-state! (&mut inner.state))]
          (drop-snapshot-session-inner inner)
          (return
            (SnapshotErr
              (err-report (Cancelled) -1 rooted.Closed rooted.Closed clean)))))
      ;; Confirm retained private scratch directory identity before exposing paths.
      (let
        [id : rooted.Status
          (rooted.directory-at
            (& (array-ref inner.state.dirs.slots 0))
            (& inner.state.scratch-dir-name)
            (& (array-ref inner.state.dirs.slots 1)))]
        (unless
          (and (rooted.ok? id.operation) (outcome-ok-or-closed? id.close))
          (let
            [why : SnapshotFailureKind
              (if (rooted.ok? id.operation)
                (RootedError id.close)
                (RootedError id.operation))]
            [clean : SnapshotCleanupReport
              (cleanup-owner-state! (&mut inner.state))]
            (drop-snapshot-session-inner inner)
            (return
              (SnapshotErr (err-report why -1 rooted.Closed id.close clean))))))
      ;; Construct operational scratch pathnames ONLY after full verification.
      (let
        [scratch-dir-path : String
          (join-scratch-path
            (& inner.state.scratch-parent-path)
            (& inner.state.scratch-dir-name))]
        [final-entries : (__tl_dyn-array SnapshotEntry)
          (__tl_make-array SnapshotEntry n)]
        (for [i (iterator.range 0 n)]
          (let
            [e (& (array-ref inner.state.entries i))]
            (set!
              (array-ref final-entries i)
              (SnapshotEntry
                (string.copy (& e.logical-role))
                (string.copy (& e.dest-name))
                (join-scratch-path (& scratch-dir-path) (& e.dest-name))
                (copy-intent (& e.intent))
                (copy-binding (& e.binding))))))
        ;; Move retained directory handles & exact created-names list into
        ;; `ConsumerSnapshot`, disarming the session shell and releasing the
        ;; 64 KiB streaming buffer.
        (let
          [cn-len : i64 (array-length inner.state.created-names)]
          [moved-names : (__tl_dyn-array String)
            (__tl_make-array String cn-len)]
          [snap-inner : ConsumerSnapshotInner
            (ConsumerSnapshotInner
              (SnapshotOwnerState
                false
                false
                inner.state.scratch-created
                inner.state.max-component-bytes
                inner.state.flush-files
                (copy-fault (& inner.state.fault))
                ""
                (string.copy (& inner.state.scratch-parent-path))
                (string.copy (& inner.state.scratch-dir-name))
                scratch-dir-path
                (empty-dir-table)
                (__tl_make-array String 0)
                final-entries
                (byte_buf.new)))]
          [parent-taken : (Tuple bool rooted.Directory)
            (__tl_array-take! inner.state.dirs.slots inner.state.dirs.live 0)]
          [scratch-taken : (Tuple bool rooted.Directory)
            (__tl_array-take! inner.state.dirs.slots inner.state.dirs.live 1)]
          (__tl_array-push!
            snap-inner.state.dirs.slots
            (tuple-ref parent-taken 1))
          (__tl_array-push!
            snap-inner.state.dirs.live
            (tuple-ref parent-taken 0))
          (__tl_array-push!
            snap-inner.state.dirs.slots
            (tuple-ref scratch-taken 1))
          (__tl_array-push!
            snap-inner.state.dirs.live
            (tuple-ref scratch-taken 0))
          (for [i (iterator.range 0 cn-len)]
            (set!
              (array-ref moved-names i)
              (string.copy (& (array-ref inner.state.created-names i)))))
          (set! snap-inner.state.created-names moved-names)
          (set! inner.state.closed true)
          (set! inner.state.scratch-created false)
          (drop-snapshot-session-inner inner)
          (SnapshotOkResult (ConsumerSnapshot snap-inner)))))))

;: One-shot materialization of an ordered component set from a single resolved
;: `#7616` `VerifiedSupportGeneration`.
(define (materialize-from-generation!
  [scratch-parent-path : (& str)]
  [config : (& SnapshotConfig)]
  [gen : (&mut txn.VerifiedSupportGeneration)]
  [requests : (& (__tl_dyn-array SnapshotComponentRequest))]
  [cancel : (-> bool)]) : SnapshotResult
  (when
    (<= (array-length (deref requests)) 0)
    (return
      (SnapshotErr
        (err-report
          (EmptySnapshot)
          -1
          rooted.Closed
          rooted.Closed
          (no-cleanup-report)))))
  (match (begin-snapshot-session scratch-parent-path config cancel)
    [(SnapshotSessionErr rep) (SnapshotErr rep)]
    [(SnapshotSessionOk session0)
      (let
        [session : SnapshotSession session0]
        [step : SnapshotReport
          (add-generation-components! (&mut session) gen requests cancel)]
        (if (failure-ok? (& step.primary))
          (finalize-snapshot! session cancel)
          (let
            [clean : SnapshotCleanupReport (abort-snapshot-session! session)]
            (SnapshotErr
              (err-report
                step.primary
                step.component-index
                step.flush
                step.close
                clean)))))]))

;: One-shot materialization of a single-executable run snapshot containing
;: exactly the selected verified executable launch candidate.
(define (materialize-run-snapshot!
  [scratch-parent-path : (& str)]
  [config : (& SnapshotConfig)]
  [gen : (&mut txn.VerifiedSupportGeneration)]
  [logical-role : (& str)]
  [source-role : (& str)]
  [dest-name : (& str)]
  [cancel : (-> bool)]) : SnapshotResult
  (let
    [reqs : (__tl_dyn-array SnapshotComponentRequest)
      (__tl_make-array SnapshotComponentRequest 1)]
    (set!
      (array-ref reqs 0)
      (SnapshotComponentRequest
        (string.copy logical-role)
        (string.copy source-role)
        (string.copy dest-name)
        (ExecutableCandidate)))
    (materialize-from-generation!
      scratch-parent-path
      config
      gen
      (& reqs)
      cancel)))

;; ============================================================================
;; ConsumerSnapshot Read-Only Accessors & Explicit Cleanup
;; ============================================================================
;: True when `snapshot` has already been closed.
(define (snapshot-closed? [snapshot : (& ConsumerSnapshot)]) : bool
  snapshot.inner.state.closed)

;: Number of verified materialized entries in `snapshot` (0 when closed).
(define (snapshot-entry-count [snapshot : (& ConsumerSnapshot)]) : i64
  (if snapshot.inner.state.closed
    0
    (array-length snapshot.inner.state.entries)))

;: Borrow the `index`th logical role in original logical order.
(define (snapshot-logical-role-at
  [snapshot : (& s ConsumerSnapshot)]
  [index : i64]) : (& s str)
  (& (array-ref snapshot.inner.state.entries index).logical-role))

;: Borrow the `index`th destination filename in original logical order.
(define (snapshot-dest-name-at
  [snapshot : (& s ConsumerSnapshot)]
  [index : i64]) : (& s str)
  (& (array-ref snapshot.inner.state.entries index).dest-name))

;: Operational scratch pathname for the `index`th entry, or `""` when closed or
;: out of bounds. Valid only while `snapshot` remains live.
(define (snapshot-path-at [snapshot : (& s ConsumerSnapshot)] [index : i64]) : (&
    s
    str)
  (when
    (or
      snapshot.inner.state.closed
      (< index 0)
      (>= index (array-length snapshot.inner.state.entries)))
    (return (& snapshot.inner.state.empty-str)))
  (& (array-ref snapshot.inner.state.entries index).scratch-path))

;: Portable intent of the `index`th entry.
(define (snapshot-intent-at [snapshot : (& ConsumerSnapshot)] [index : i64]) : SnapshotIntent
  (copy-intent (& (array-ref snapshot.inner.state.entries index).intent)))

;: Borrow the verified `#7616` `ComponentBinding` of the `index`th entry.
(define (snapshot-binding-at [snapshot : (& s ConsumerSnapshot)] [index : i64]) : (&
    s
    txn.ComponentBinding)
  (& (array-ref snapshot.inner.state.entries index).binding))

;: Find the preserved logical-order index of `logical-role`, or -1 if absent/closed.
(define (snapshot-find-role
  [snapshot : (& ConsumerSnapshot)]
  [logical-role : (& str)]) : i64
  (when snapshot.inner.state.closed (return -1))
  (let
    [n : i64 (array-length snapshot.inner.state.entries)]
    (for [i (iterator.range 0 n)]
      (when
        (string.eq
          (& (array-ref snapshot.inner.state.entries i).logical-role)
          logical-role)
        (return i)))
    -1))

;: Operational scratch pathname for `logical-role`, or `""` when absent or closed.
(define (snapshot-path-for-role
  [snapshot : (& s ConsumerSnapshot)]
  [logical-role : (& str)]) : (& s str)
  (let
    [idx : i64 (snapshot-find-role snapshot logical-role)]
    (when (< idx 0) (return (& snapshot.inner.state.empty-str)))
    (& (array-ref snapshot.inner.state.entries idx).scratch-path)))

;: Operational scratch directory pathname, or `""` when closed.
(define (snapshot-scratch-dir-path [snapshot : (& s ConsumerSnapshot)]) : (&
    s
    str)
  (when snapshot.inner.state.closed (return (& snapshot.inner.state.empty-str)))
  (& snapshot.inner.state.scratch-dir-path))

;: Return operational scratch paths in exact preserved logical link order.
;: Returns an empty array when `snapshot` is closed.
(define (snapshot-ordered-paths [snapshot : (& ConsumerSnapshot)]) : (__tl_dyn-array
    String)
  (when snapshot.inner.state.closed (return (__tl_make-array String 0)))
  (let
    [n : i64 (array-length snapshot.inner.state.entries)]
    [out : (__tl_dyn-array String) (__tl_make-array String n)]
    (for [i (iterator.range 0 n)]
      (set!
        (array-ref out i)
        (string.copy
          (& (array-ref snapshot.inner.state.entries i).scratch-path))))
    out))

;: Close `snapshot` in place, deleting exact owned scratch entries once.
;: Subsequent calls are idempotent no-ops returning `attempted = false`.
(define (close-snapshot-in-place! [snapshot : (&mut ConsumerSnapshot)]) : SnapshotCleanupReport
  (cleanup-owner-state! (&mut snapshot.inner.state)))

;: Explicitly consume `snapshot`, remove exact owned scratch entries once, and
;: return the typed `SnapshotCleanupReport`.
(define (close-snapshot! [snapshot : ConsumerSnapshot]) : SnapshotCleanupReport
  (let
    [inner : ConsumerSnapshotInner snapshot.inner]
    [clean : SnapshotCleanupReport (cleanup-owner-state! (&mut inner.state))]
    (drop-consumer-snapshot-inner inner)
    clean))

;; ============================================================================
;; Scoped Child-Process Execution Keeping Snapshot Alive Through Start + Wait
;; ============================================================================
(defenum AwaitOutcome
  (AwaitFinished process.ProcessOutput)
  (AwaitWaitErr process.ProcessError)
  (AwaitCancelled))

(define (await-child-cancellable
  [started : process.ProcessChild]
  [cancel : (-> bool)]) : AwaitOutcome
  (with
    ([child started process.cleanup-process-child])
    (while true
      (when
        (cancel)
        (match (process.terminate-and-wait (&mut child))
          [(OkProcessOutput _) (return (AwaitCancelled))]
          [(ErrProcessOutput err) (return (AwaitWaitErr err))]))
      (match (process.wait-for (&mut child) snapshot-process-cancel-poll-ms)
        [(ProcessWaitReady out) (return (AwaitFinished out))]
        [(ProcessWaitErr err) (return (AwaitWaitErr err))]
        [(ProcessWaitTimeout running)
          (process.cleanup-process-child child)
          (set! child running)]))
    (AwaitCancelled)))

(define (exec-command-with-live-snapshot
  [snapshot : (& ConsumerSnapshot)]
  [cmd : process.ProcessCommand]
  [cancel : (-> bool)]) : SnapshotProcessReport
  (when
    snapshot.inner.state.closed
    (return
      (SnapshotProcessReport
        (ProcessSnapshotClosed)
        false
        -1
        ""
        ""
        (process.ProcessInvalidCommand "snapshot closed")
        false
        (no-cleanup-report))))
  (when
    (cancel)
    (return
      (SnapshotProcessReport
        (ProcessCancelled)
        false
        -1
        ""
        ""
        (process.ProcessInvalidCommand "")
        false
        (no-cleanup-report))))
  (when
    (match snapshot.inner.state.fault
      [(SnapshotFaultProcessStartFailure) true]
      [_ false])
    (return
      (SnapshotProcessReport
        (ProcessStartFailed)
        false
        -1
        ""
        ""
        (process.ProcessSpawnFailed "injected process start failure")
        true
        (no-cleanup-report))))
  (match (process.start cmd)
    [(ErrProcessChild err)
      (SnapshotProcessReport
        (ProcessStartFailed)
        false
        -1
        ""
        ""
        err
        true
        (no-cleanup-report))]
    [(OkProcessChild started)
      (if (match snapshot.inner.state.fault
        [(SnapshotFaultProcessWaitFailure) true]
        [_ false])
        (with
          ([child started process.cleanup-process-child])
          (let
            [_reaped : process.ResultProcessOutput
              (process.terminate-and-wait (&mut child))]
            (SnapshotProcessReport
              (ProcessWaitFailed)
              true
              -1
              ""
              ""
              (process.ProcessWaitFailed "injected process wait failure")
              true
              (no-cleanup-report))))
        (match (await-child-cancellable started cancel)
          [(AwaitFinished out)
            (SnapshotProcessReport
              (if (= out.status 0)
                (ProcessSucceeded)
                (ProcessNonZeroExit out.status))
              true
              out.status
              out.stdout
              out.stderr
              (process.ProcessInvalidCommand "")
              false
              (no-cleanup-report))]
          [(AwaitWaitErr err)
            (SnapshotProcessReport
              (ProcessWaitFailed)
              true
              -1
              ""
              ""
              err
              true
              (no-cleanup-report))]
          [(AwaitCancelled)
            (SnapshotProcessReport
              (ProcessCancelled)
              true
              -1
              ""
              ""
              (process.ProcessInvalidCommand "")
              false
              (no-cleanup-report))]))]))

;: Execute one child process while `snapshot` remains live through `start` +
;: `wait` (without consuming `snapshot`). Cleanup report is `no-cleanup-report`;
;: callers must still discharge `snapshot` via `close-snapshot!` or drop.
(define (exec-with-live-snapshot
  [snapshot : (& ConsumerSnapshot)]
  [build-command : (-> (& ConsumerSnapshot) process.ProcessCommand)]
  [cancel : (-> bool)]) : SnapshotProcessReport
  (when
    snapshot.inner.state.closed
    (return
      (SnapshotProcessReport
        (ProcessSnapshotClosed)
        false
        -1
        ""
        ""
        (process.ProcessInvalidCommand "snapshot closed")
        false
        (no-cleanup-report))))
  (when
    (cancel)
    (return
      (SnapshotProcessReport
        (ProcessCancelled)
        false
        -1
        ""
        ""
        (process.ProcessInvalidCommand "")
        false
        (no-cleanup-report))))
  (let
    [cmd : process.ProcessCommand (build-command snapshot)]
    (exec-command-with-live-snapshot snapshot cmd cancel)))

;: Scoped child-process execution consuming `snapshot`: keeps all verified
;: scratch files alive through `process.start` + `process.wait`, then removes
;: exact owned scratch entries via `close-snapshot!`, preserving BOTH primary
;: (start/nonzero/wait/cancel) and secondary (cleanup) outcomes independently.
(define (run-with-snapshot!
  [snapshot : ConsumerSnapshot]
  [build-command : (-> (& ConsumerSnapshot) process.ProcessCommand)]
  [cancel : (-> bool)]) : SnapshotProcessReport
  (let
    [run-rep : SnapshotProcessReport
      (exec-with-live-snapshot (& snapshot) build-command cancel)]
    [clean : SnapshotCleanupReport (close-snapshot! snapshot)]
    (SnapshotProcessReport
      run-rep.status
      run-rep.started
      run-rep.exit-status
      run-rep.stdout
      run-rep.stderr
      run-rep.process-error
      run-rep.has-process-error
      clean)))

;: Scoped single-executable launch consuming a run `ConsumerSnapshot`.
;: Verifies the snapshot is live and holds exactly one `ExecutableCandidate`
;: entry before starting the child; always cleans up afterward.
(define (run-executable-snapshot!
  [snapshot : ConsumerSnapshot]
  [argv : process.ProcessStringList]
  [cwd : process.ProcessMaybeString]
  [env : process.ProcessEnvList]
  [cancel : (-> bool)]) : SnapshotProcessReport
  (when
    (snapshot-closed? (& snapshot))
    (let
      [clean : SnapshotCleanupReport (close-snapshot! snapshot)]
      (return
        (SnapshotProcessReport
          (ProcessSnapshotClosed)
          false
          -1
          ""
          ""
          (process.ProcessInvalidCommand "snapshot closed")
          false
          clean))))
  (let
    [valid-run : bool
      (and
        (= (snapshot-entry-count (& snapshot)) 1)
        (match (snapshot-intent-at (& snapshot) 0)
          [(ExecutableCandidate) true]
          [_ false]))]
    (unless
      valid-run
      (let
        [clean : SnapshotCleanupReport (close-snapshot! snapshot)]
        (return
          (SnapshotProcessReport
            (ProcessInvalidSnapshot)
            false
            -1
            ""
            ""
            (process.ProcessInvalidCommand "not a single-executable snapshot")
            false
            clean))))
    (when
      (cancel)
      (let
        [clean : SnapshotCleanupReport (close-snapshot! snapshot)]
        (return
          (SnapshotProcessReport
            (ProcessCancelled)
            false
            -1
            ""
            ""
            (process.ProcessInvalidCommand "")
            false
            clean))))
    (let
      [exe : String (string.copy (snapshot-path-at (& snapshot) 0))]
      [cmd0 : process.ProcessCommand (process.command exe argv)]
      [cmd1 : process.ProcessCommand
        (match cwd
          [(ProcessSomeString dir) (process.command-with-cwd cmd0 dir)]
          [(ProcessNoString) cmd0])]
      [cmd : process.ProcessCommand (process.command-with-env-list cmd1 env)]
      [run-rep : SnapshotProcessReport
        (exec-command-with-live-snapshot (& snapshot) cmd cancel)]
      [clean : SnapshotCleanupReport (close-snapshot! snapshot)]
      (SnapshotProcessReport
        run-rep.status
        run-rep.started
        run-rep.exit-status
        run-rep.stdout
        run-rep.stderr
        run-rep.process-error
        run-rep.has-process-error
        clean))))

;: Scoped single-executable inherit launch consuming a run `ConsumerSnapshot`.
;: Verifies the snapshot is live and holds exactly one `ExecutableCandidate`
;: entry before executing with inherited caller stdin/stdout/stderr (optionally
;: redirecting child stdout to stderr and binding kill-on-parent-exit); always
;: removes exact owned scratch entries via `close-snapshot!`, preserving both
;: primary process and secondary cleanup outcomes independently.
(define (run-executable-snapshot-inherit!
  [snapshot : ConsumerSnapshot]
  [argv : process.ProcessStringList]
  [cwd : process.ProcessMaybeString]
  [env : process.ProcessEnvList]
  [stdout-to-stderr : bool]
  [kill-on-parent-exit : bool]) : SnapshotProcessReport
  (when
    (snapshot-closed? (& snapshot))
    (let
      [clean : SnapshotCleanupReport (close-snapshot! snapshot)]
      (return
        (SnapshotProcessReport
          (ProcessSnapshotClosed)
          false
          -1
          ""
          ""
          (process.ProcessInvalidCommand "snapshot closed")
          false
          clean))))
  (let
    [valid-run : bool
      (and
        (= (snapshot-entry-count (& snapshot)) 1)
        (match (snapshot-intent-at (& snapshot) 0)
          [(ExecutableCandidate) true]
          [_ false]))]
    (unless
      valid-run
      (let
        [clean : SnapshotCleanupReport (close-snapshot! snapshot)]
        (return
          (SnapshotProcessReport
            (ProcessInvalidSnapshot)
            false
            -1
            ""
            ""
            (process.ProcessInvalidCommand "not a single-executable snapshot")
            false
            clean))))
    (when
      (match snapshot.inner.state.fault
        [(SnapshotFaultProcessStartFailure) true]
        [_ false])
      (let
        [clean : SnapshotCleanupReport (close-snapshot! snapshot)]
        (return
          (SnapshotProcessReport
            (ProcessStartFailed)
            false
            -1
            ""
            ""
            (process.ProcessSpawnFailed "injected process start failure")
            true
            clean))))
    (let
      [exe : String (string.copy (snapshot-path-at (& snapshot) 0))]
      [cmd0 : process.ProcessCommand (process.command exe argv)]
      [cmd1 : process.ProcessCommand
        (match cwd
          [(ProcessSomeString dir) (process.command-with-cwd cmd0 dir)]
          [(ProcessNoString) cmd0])]
      [cmd2 : process.ProcessCommand (process.command-with-env-list cmd1 env)]
      [cmd3 : process.ProcessCommand
        (if kill-on-parent-exit
          (process.command-with-kill-on-parent-exit cmd2)
          cmd2)]
      [cmd : process.ProcessCommand
        (if stdout-to-stderr
          (process.command-with-stdout-to-stderr cmd3)
          cmd3)]
      [res : process.ResultProcessOutput (process.inherit cmd)]
      [clean : SnapshotCleanupReport (close-snapshot! snapshot)]
      (match res
        [(OkProcessOutput out)
          (SnapshotProcessReport
            (if (= out.status 0)
              (ProcessSucceeded)
              (ProcessNonZeroExit out.status))
            true
            out.status
            ""
            ""
            (process.ProcessInvalidCommand "")
            false
            clean)]
        [(ErrProcessOutput err)
          (let
            [wait-failed? : bool
              (match (& err)
                [(ProcessWaitFailed _) true]
                [_ false])]
            (SnapshotProcessReport
              (if wait-failed?
                (ProcessWaitFailed)
                (ProcessStartFailed))
              wait-failed?
              -1
              ""
              ""
              err
              true
              clean))]))))

;: Materialize from one resolved generation and run a child process ONLY if the
;: entire snapshot succeeds and verifies. Never starts a child on a partial
;: snapshot.
(define (materialize-and-run!
  [scratch-parent-path : (& str)]
  [config : (& SnapshotConfig)]
  [gen : (&mut txn.VerifiedSupportGeneration)]
  [requests : (& (__tl_dyn-array SnapshotComponentRequest))]
  [build-command : (-> (& ConsumerSnapshot) process.ProcessCommand)]
  [cancel : (-> bool)]) : SnapshotRunResult
  (match (materialize-from-generation!
    scratch-parent-path
    config
    gen
    requests
    cancel)
    [(SnapshotErr rep) (MaterializeFailed rep)]
    [(SnapshotOkResult snap)
      (MaterializedAndRan (run-with-snapshot! snap build-command cancel))]))