;# Reusable pre-commit half of verified artifact transactions (#7614):
;# stage acquisition, bounded streaming population & scratch import, sealing,
;# independent reopen/metadata/hash/structural verification, canonical binding,
;# and exact private cleanup.
;#
;# Lifecycle phases are move-only, cleanup-owning consuming types:
;#   BegunStage -> PopulatingStage -> SealedStage -> VerifiedStage
;#
;# Every internal directory, writer, and reader handle is opaque. Invalid phase
;# transitions and reuse of consumed owners are rejected statically by the type
;# and ownership checker, backed by explicit runtime closed/failed guards.
(import stdlib.byte_buf)
(import stdlib.crypto_random as crand)
(import stdlib.crypto_sha256 as sha)
(import stdlib.fs)
(import stdlib.fs_rooted as rooted)
(import stdlib.iterator)
(import stdlib.string)
(import stdlib.string_utf8)
(import stdlib.str_cat_runtime as cat)
(import stdlib.time)

;: Reusable fixed streaming buffer size (64 KiB) for scratch imports and
;: independent verification re-hashing. Artifacts are never buffered whole.
(define stream-buffer-bytes : i64
  65536)

;: Upper bound on components in one canonical transaction plan.
(define max-plan-components : i64
  256)

;: Upper bound on exclusive stage-directory creation retries on collision.
(define max-stage-create-retries : i64
  64)

;: Largest single component byte length supported by SHA-256 and i64 indexing.
(define default-max-component-bytes : i64
  0x1fffffffffffffff)

;: Runtime lifecycle phase tag backing the static phase types.
(defenum StagePhase
  (PhaseBegun)
  (PhasePopulating)
  (PhaseSealed)
  (PhaseVerified)
  (PhaseClosed))

;: Durability policy for staged component files and single-primary cutover.
;: `Visible` requires atomic visibility only, `FileData` flushes file data
;: before cutover, and `Namespace` additionally requires a post-cutover parent
;: directory flush (failing pre-cutover on platforms/volumes without support).
(defenum Durability
  (Visible)
  (FileData)
  (Namespace))

;: Stage directory naming policy. Production uses OS cryptographic entropy.
(defenum StageNameSource
  (RandomStageNames)
  (ScriptedStageNames (__tl_dyn-array String)))

;: Deterministic boundary fault-injection selector. Production uses FaultNone.
(defenum StageFault
  (FaultNone)
  (FaultStageEntropy)
  (FaultWriteFailure)
  (FaultModeFailure)
  (FaultFlushFailure)
  (FaultCloseFailure)
  (FaultFlushAndCloseFailure)
  (FaultReopenFailure)
  (FaultRewindFailure)
  (FaultCleanupUnlinkFailure)
  (FaultCleanupRmdirFailure)
  (FaultCleanupCloseFailure))

;: Structured machine-readable failure classification (no OS/tool prose).
(defenum StageFailureKind
  (Ok)
  (EmptyPlan)
  (TooManyComponents)
  (InvalidParentPath)
  (InvalidStageConfig)
  (InvalidRole)
  (DuplicateRole)
  (InvalidComponentName)
  (InvalidComponentUtf8 i64)
  (ComponentNameTooLong)
  (DuplicateComponentName)
  (CaseInsensitiveNameCollision)
  (UndeclaredRole)
  (ComponentAlreadyStarted)
  (ComponentAlreadyPopulated)
  (ActiveWriterOpen)
  (NoActiveWriter)
  (MissingComponent)
  (InvalidScratchName)
  (StageEntropyFailure)
  (StageNameCollisionExhausted)
  (WrongPhase)
  (StageClosed)
  (StageFailed)
  (Cancelled)
  (SizeOverflow)
  (ZeroProgress)
  (ShortInput)
  (InputChanged)
  (ModeMismatch)
  (LinkCountMismatch)
  (LengthMismatch)
  (DigestMismatch)
  (DigestError)
  (VerifierRejected i64)
  (NotSinglePrimary)
  (PrimaryRoleMismatch)
  (FinalNameCollidesWithStage)
  (MissingVerifiedReader)
  (DurabilityNotSatisfied)
  (UnsupportedDurability)
  (SelectedIdentityMismatch)
  (SupportNameCollidesWithStage)
  (SupportDuplicateTargetName)
  (SupportCaseInsensitiveTargetCollision)
  (SupportTargetRoleMismatch)
  (SupportMissingChild)
  (SupportExtraChild)
  (SupportChildKindMismatch)
  (SupportVerifierTagMismatch)
  (CrossVerifierRejected i64)
  (SupportNotPublished)
  (InvalidRecordSchema)
  (InvalidRecordVersion)
  (InvalidRecordBytes)
  (RecordContainsForbiddenPath)
  (RecordContainsStagePath)
  (RecordUndeclaredRole)
  (RecordDuplicateBinding)
  (RecordUnsortedBindings)
  (RecordIncompleteBindings)
  (RecordBindingMismatch)
  (RecordCollidesWithSupport)
  (RootedError rooted.Outcome))

;: Independent status of every exact private cleanup sub-step.
;: `Closed` means that sub-step did not need to run or no handle was live.
(defstruct CleanupReport
  (attempted bool)
  (writer-close rooted.Outcome)
  (readers-close rooted.Outcome)
  (stage-identity rooted.Outcome)
  (stage-identity-close rooted.Outcome)
  (unlink-components rooted.Outcome)
  (unlink-components-close rooted.Outcome)
  (remove-stage rooted.Outcome)
  (remove-stage-close rooted.Outcome)
  (stage-close rooted.Outcome)
  (parent-close rooted.Outcome))

;: Structured operation report preserving primary operation, flush, close,
;: verification, and cleanup outcomes independently.
(defstruct StageReport
  (primary StageFailureKind)
  (component-index i64)
  (flush rooted.Outcome)
  (close rooted.Outcome)
  (verification StageFailureKind)
  (verifier-code i64)
  (cleanup CleanupReport))

;: Caller-supplied specification for one planned output component.
(defstruct ComponentSpec
  (role String)
  (name String)
  (mode rooted.FileMode)
  (durability Durability)
  (verifier-context i64))

;: Validated canonical component plan sorted deterministically by role.
(defstruct ComponentPlan
  (specs (__tl_dyn-array ComponentSpec) (:opaque)))

;: Result of validating and canonicalizing a component plan.
(defenum PlanResult
  (:must-use)
  (PlanOk ComponentPlan)
  (PlanErr StageFailureKind i64))

;: Configuration for stage acquisition and bounded streaming limits.
(defstruct StageConfig
  (stage-prefix String)
  (max-create-retries i64)
  (max-component-bytes i64)
  (name-source StageNameSource)
  (fault StageFault))

;: Read-only binding context passed to the caller's structural verifier.
;: Contains no absolute, stage, or scratch paths.
(defstruct VerifierInput
  (role String)
  (name String)
  (length i64)
  (digest sha.Sha256Digest)
  (mode rooted.FileMode)
  (context i64))

;: Machine-readable decision returned by a caller structural verifier.
(defenum VerifierDecision
  (VerifierAccept i64)
  (VerifierReject i64))

;: Canonical verified binding for one staged component.
;: Physical file identity is kept separately in `ReaderSnapshot`; no absolute,
;: stage, or scratch paths appear here.
(defstruct ComponentBinding
  (role String)
  (name String)
  (length i64)
  (digest sha.Sha256Digest)
  (mode rooted.FileMode)
  (verifier-tag i64))

;: One bounded chunk step for callback-driven streaming population.
(defenum StreamReadStep
  (StreamBytes i64)
  (StreamEof)
  (StreamZeroProgress)
  (StreamError StageFailureKind))

(defenum EntryState
  (EntryPending)
  (EntryWriting)
  (EntrySealed)
  (EntryFailed))

(defstruct StagedEntry
  (state EntryState)
  (created bool)
  (length i64)
  (digest sha.Sha256Digest)
  (has-digest bool))

(defstruct ActiveWriterTable
  (slots (__tl_dyn-array rooted.File) (:opaque))
  (live (__tl_dyn-array bool) (:opaque)))

(define (empty-writer-table) : ActiveWriterTable
  (ActiveWriterTable (__tl_make-array) (__tl_make-array bool 0)))

(define (close-writer-table! [table : (&mut ActiveWriterTable)]) : rooted.Outcome
  (let
    [n : i64 (array-length table.live)]
    [first-err : rooted.Outcome rooted.Closed]
    [closed-any : bool false]
    (for [i (iterator.range 0 n)]
      (let
        [taken : (Tuple bool rooted.File)
          (__tl_array-take! table.slots table.live i)]
        (when
          (tuple-ref taken 0)
          (let
            [f : rooted.File (tuple-ref taken 1)]
            [closed : rooted.Outcome (rooted.close-file! (&mut f))]
            (set! closed-any true)
            (when
              (and (not (rooted.ok? closed)) (outcome-ok-or-closed? first-err))
              (set! first-err closed))
            (rooted.drop-file f)))))
    (if (outcome-ok-or-closed? first-err)
      (if closed-any
        rooted.Ok
        rooted.Closed)
      first-err)))

(defstruct VerifiedReaderTable
  (slots (__tl_dyn-array rooted.Reader) (:opaque))
  (live (__tl_dyn-array bool) (:opaque)))

(define (empty-reader-table) : VerifiedReaderTable
  (VerifiedReaderTable (__tl_make-array) (__tl_make-array bool 0)))

(define (close-reader-table! [table : (&mut VerifiedReaderTable)]) : rooted.Outcome
  (let
    [n : i64 (array-length table.live)]
    [first-err : rooted.Outcome rooted.Closed]
    [closed-any : bool false]
    (for [i (iterator.range 0 n)]
      (let
        [taken : (Tuple bool rooted.Reader)
          (__tl_array-take! table.slots table.live i)]
        (when
          (tuple-ref taken 0)
          (let
            [r : rooted.Reader (tuple-ref taken 1)]
            [closed : rooted.Outcome (rooted.close-reader! (&mut r))]
            (set! closed-any true)
            (when
              (and (not (rooted.ok? closed)) (outcome-ok-or-closed? first-err))
              (set! first-err closed))
            (rooted.drop-reader r)))))
    (if (outcome-ok-or-closed? first-err)
      (if closed-any
        rooted.Ok
        rooted.Closed)
      first-err)))

(defstruct StageDirTable
  (slots (__tl_dyn-array rooted.Directory) (:opaque))
  (live (__tl_dyn-array bool) (:opaque)))

(define (empty-dir-table) : StageDirTable
  (StageDirTable (__tl_make-array) (__tl_make-array bool 0)))

(define (close-dir-slot! [dirs : (&mut StageDirTable)] [slot : i64]) : rooted.Outcome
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

(defstruct StageState
  (phase StagePhase (:opaque))
  (closed bool (:opaque))
  (failed bool (:opaque))
  (stage-created bool (:opaque))
  (max-component-bytes i64 (:opaque))
  (fault StageFault (:opaque))
  (stage-name String (:opaque))
  (dirs StageDirTable (:opaque))
  (writers ActiveWriterTable (:opaque))
  (active-open bool (:opaque))
  (active-slot i64 (:opaque))
  (active-index i64 (:opaque))
  (active-hasher sha.Sha256State (:opaque))
  (active-written i64 (:opaque))
  (readers VerifiedReaderTable (:opaque))
  (plan ComponentPlan (:opaque))
  (entries (__tl_dyn-array StagedEntry) (:opaque))
  (snapshots (__tl_dyn-array rooted.ReaderSnapshot) (:opaque))
  (bindings (__tl_dyn-array ComponentBinding) (:opaque))
  (buffer byte_buf.ByteBuf (:opaque)))

(define (cleanup-stage-state [state : StageState]) : unit
  (let
    [mut-state : StageState state]
    [_ : CleanupReport (cleanup-state! (&mut mut-state))]
    unit))

(defstruct StageInner
  (:cleanup drop-stage-inner)
  (state StageState (:opaque) (:cleanup cleanup-stage-state)))

;: Phase 1: acquired output parent and exclusive empty private sibling stage.
(defstruct BegunStage
  (:cleanup drop-begun-stage)
  (inner StageInner (:opaque) (:owned)))

;: Phase 2: populating planned components via streaming chunks or scratch import.
(defstruct PopulatingStage
  (:cleanup drop-populating-stage)
  (inner StageInner (:opaque) (:owned)))

;: Phase 3: all planned components written, mode-applied, optionally flushed, and sealed.
(defstruct SealedStage
  (:cleanup drop-sealed-stage)
  (inner StageInner (:opaque) (:owned)))

;: Phase 4: independently reopened, metadata/hash/structurally verified, and rewound.
;: Retains verified readers, snapshots, canonical bindings, and parent/stage handles.
(defstruct VerifiedStage
  (:cleanup drop-verified-stage)
  (inner StageInner (:opaque) (:owned)))

;: Result of `begin-stage`.
(defenum BeginStageResult
  (:must-use)
  (:cleanup drop-begin-stage-result)
  (BeginStageOk BegunStage (:owned))
  (BeginStageErr StageReport))

;: Result of `begin-populating`.
(defenum PopulatingResult
  (:must-use)
  (:cleanup drop-populating-result)
  (PopulatingOk PopulatingStage (:owned))
  (PopulatingErr StageReport))

;: Result of `seal-stage`.
(defenum SealStageResult
  (:must-use)
  (:cleanup drop-seal-stage-result)
  (SealStageOk SealedStage (:owned))
  (SealStageErr StageReport))

;: Result of `verify-stage`.
(defenum VerifyStageResult
  (:must-use)
  (:cleanup drop-verify-stage-result)
  (VerifyStageOk VerifiedStage (:owned))
  (VerifyStageErr StageReport))

;: Default production stage configuration (`.tl-stage`, 16 retries, crypto entropy).
(define (default-stage-config) : StageConfig
  (StageConfig
    (string.copy ".tl-stage")
    16
    default-max-component-bytes
    (RandomStageNames)
    (FaultNone)))

;: Default structural verifier that accepts every hash-verified component with tag 0.
(define (accept-all-verifier
  [_input : (& VerifierInput)]
  [_reader : (&mut rooted.Reader)]) : VerifierDecision
  (VerifierAccept 0))

;: True when a `StageFailureKind` is `Ok`.
(define (failure-ok? [kind : StageFailureKind]) : bool
  (match kind
    [(Ok) true]
    [_ false]))

(define (failure-ref-ok? [kind : (& StageFailureKind)]) : bool
  (match kind
    [(Ok) true]
    [_ false]))

;: True when an `Outcome` is `Ok` or `Closed` (not attempted).
(define (outcome-ok-or-closed? [outcome : rooted.Outcome]) : bool
  (match outcome
    [(Ok) true]
    [(Closed) true]
    [_ false]))

(define (outcome-ref-ok-or-closed? [outcome : (& rooted.Outcome)]) : bool
  (match outcome
    [(Ok) true]
    [(Closed) true]
    [_ false]))

(define (copy-outcome [outcome : (& rooted.Outcome)]) : rooted.Outcome
  (match outcome
    [(Ok) rooted.Ok]
    [(InvalidComponent) rooted.InvalidComponent]
    [(InvalidUtf8 offset) (rooted.InvalidUtf8 offset)]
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

;: Empty cleanup report for operations that did not need cleanup.
(define (no-cleanup-report) : CleanupReport
  (CleanupReport
    false
    rooted.Closed
    rooted.Closed
    rooted.Closed
    rooted.Closed
    rooted.Closed
    rooted.Closed
    rooted.Closed
    rooted.Closed
    rooted.Closed
    rooted.Closed))

;: True when cleanup either was not needed or succeeded in every sub-step.
(define (cleanup-ok? [report : (& CleanupReport)]) : bool
  (if (not report.attempted)
    true
    (and
      (outcome-ref-ok-or-closed? (& report.writer-close))
      (outcome-ref-ok-or-closed? (& report.readers-close))
      (outcome-ref-ok-or-closed? (& report.stage-identity))
      (outcome-ref-ok-or-closed? (& report.stage-identity-close))
      (outcome-ref-ok-or-closed? (& report.unlink-components))
      (outcome-ref-ok-or-closed? (& report.unlink-components-close))
      (outcome-ref-ok-or-closed? (& report.remove-stage))
      (outcome-ref-ok-or-closed? (& report.remove-stage-close))
      (outcome-ref-ok-or-closed? (& report.stage-close))
      (outcome-ref-ok-or-closed? (& report.parent-close)))))

;: True only when primary operation, flush, close, verification, and cleanup all succeeded.
(define (report-ok? [report : (& StageReport)]) : bool
  (and
    (failure-ref-ok? (& report.primary))
    (outcome-ref-ok-or-closed? (& report.flush))
    (outcome-ref-ok-or-closed? (& report.close))
    (failure-ref-ok? (& report.verification))
    (cleanup-ok? (& report.cleanup))))

(define (ok-report
  [component-index : i64]
  [flush : rooted.Outcome]
  [close : rooted.Outcome]) : StageReport
  (StageReport (Ok) component-index flush close (Ok) 0 (no-cleanup-report)))

(define (error-report
  [primary : StageFailureKind]
  [component-index : i64]
  [flush : rooted.Outcome]
  [close : rooted.Outcome]
  [verification : StageFailureKind]
  [verifier-code : i64]
  [cleanup : CleanupReport]) : StageReport
  (StageReport
    primary
    component-index
    flush
    close
    verification
    verifier-code
    cleanup))

(define (zero-digest) : sha.Sha256Digest
  (sha.Sha256Digest (make-array u8 32)))

;: Equality on portable file-mode intent.
(define (file-mode-eq? [left : rooted.FileMode] [right : rooted.FileMode]) : bool
  (match left
    [(RegularFile)
      (match right
        [(RegularFile) true]
        [_ false])]
    [(ExecutableFile)
      (match right
        [(ExecutableFile) true]
        [_ false])]
    [(PrivateFile)
      (match right
        [(PrivateFile) true]
        [_ false])]))

;: Equality on canonical verified bindings.
(define (binding-eq?
  [left : (& ComponentBinding)]
  [right : (& ComponentBinding)]) : bool
  (and
    (string.eq (& left.role) (& right.role))
    (string.eq (& left.name) (& right.name))
    (= left.length right.length)
    (sha.digest-eq? (& left.digest) (& right.digest))
    (file-mode-eq? (copy-mode (& left.mode)) (copy-mode (& right.mode)))
    (= left.verifier-tag right.verifier-tag)))

(define (copy-mode [mode : (& rooted.FileMode)]) : rooted.FileMode
  (match mode
    [(RegularFile) rooted.RegularFile]
    [(ExecutableFile) rooted.ExecutableFile]
    [(PrivateFile) rooted.PrivateFile]))

(define (copy-durability [durability : (& Durability)]) : Durability
  (match durability
    [(Visible) (Visible)]
    [(FileData) (FileData)]
    [(Namespace) (Namespace)]))

(define (copy-fault [fault : (& StageFault)]) : StageFault
  (match fault
    [(FaultNone) (FaultNone)]
    [(FaultStageEntropy) (FaultStageEntropy)]
    [(FaultWriteFailure) (FaultWriteFailure)]
    [(FaultModeFailure) (FaultModeFailure)]
    [(FaultFlushFailure) (FaultFlushFailure)]
    [(FaultCloseFailure) (FaultCloseFailure)]
    [(FaultFlushAndCloseFailure) (FaultFlushAndCloseFailure)]
    [(FaultReopenFailure) (FaultReopenFailure)]
    [(FaultRewindFailure) (FaultRewindFailure)]
    [(FaultCleanupUnlinkFailure) (FaultCleanupUnlinkFailure)]
    [(FaultCleanupRmdirFailure) (FaultCleanupRmdirFailure)]
    [(FaultCleanupCloseFailure) (FaultCleanupCloseFailure)]))

(define (copy-spec [spec : (& ComponentSpec)]) : ComponentSpec
  (ComponentSpec
    (string.copy (& spec.role))
    (string.copy (& spec.name))
    (copy-mode (& spec.mode))
    (copy-durability (& spec.durability))
    spec.verifier-context))

(define (copy-plan [plan : (& ComponentPlan)]) : ComponentPlan
  (let
    [n : i64 (array-length plan.specs)]
    [out : (__tl_dyn-array ComponentSpec) (__tl_make-array ComponentSpec n)]
    (for [i (iterator.range 0 n)]
      (set! (array-ref out i) (copy-spec (& (array-ref plan.specs i)))))
    (ComponentPlan out)))

;: Validate a portable one-component file or directory name.
;: Rejects empty, `.`, `..`, `/`, `\`, `:`, NUL, invalid UTF-8, >255 bytes, and
;: >255 UTF-16 code units.
(define (validate-component-name [name : (& str)]) : StageFailureKind
  (let
    [len : i64 (string.string-length name)]
    [offset : i64 0]
    [utf16-units : i64 0]
    (when
      (or (= len 0) (string.eq name ".") (string.eq name ".."))
      (return (InvalidComponentName)))
    (when (> len 255) (return (ComponentNameTooLong)))
    (while (< offset len)
      (match (string_utf8.decode-at name offset)
        [(Scalar scalar next)
          (let
            [v : i64 (cast scalar.value : i64)]
            (when
              (or (= v 0) (= v 47) (= v 92) (= v 58))
              (return (InvalidComponentName)))
            (+=
              utf16-units
              (if (> v 0xffff)
                2
                1))
            (when (> utf16-units 255) (return (ComponentNameTooLong)))
            (set! offset next))]
        [(Error err) (return (InvalidComponentUtf8 err.failure-offset))]
        [(End) (return (InvalidComponentName))]))
    (Ok)))

;: Validate a canonical component role identifier.
;: Rejects empty, `.`, `..`, path separators, `:`, whitespace, control chars,
;: invalid UTF-8, and >255 bytes so absolute/scratch paths cannot enter roles.
(define (validate-role [role : (& str)]) : StageFailureKind
  (let
    [len : i64 (string.string-length role)]
    [offset : i64 0]
    (when
      (or (= len 0) (> len 255) (string.eq role ".") (string.eq role ".."))
      (return (InvalidRole)))
    (while (< offset len)
      (match (string_utf8.decode-at role offset)
        [(Scalar scalar next)
          (let
            [v : i64 (cast scalar.value : i64)]
            (when
              (or (<= v 32) (= v 127) (= v 47) (= v 92) (= v 58))
              (return (InvalidRole)))
            (set! offset next))]
        [(Error _) (return (InvalidRole))]
        [(End) (return (InvalidRole))]))
    (Ok)))

(define (validate-parent-path [path : (& str)]) : StageFailureKind
  (let
    [len : i64 (string.string-length path)]
    (if (or (= len 0) (>= (string.index-of-byte path 0 (cast 0 : u8)) 0))
      (InvalidParentPath)
      (Ok))))

(define (validate-stage-config [config : (& StageConfig)]) : StageFailureKind
  (let
    [prefix-len : i64 (string.string-length (& config.stage-prefix))]
    (cond
      [(or (< prefix-len 1) (> prefix-len 64)) (InvalidStageConfig)]
      [(not (failure-ok? (validate-component-name (& config.stage-prefix))))
        (InvalidStageConfig)]
      [(or
          (< config.max-create-retries 1)
          (> config.max-create-retries max-stage-create-retries))
        (InvalidStageConfig)]
      [(or
          (< config.max-component-bytes 0)
          (> config.max-component-bytes default-max-component-bytes))
        (InvalidStageConfig)]
      [else (Ok)])))

(define (fold-case-scalar [v : i64]) : i64
  (cond
    [(and (>= v 65) (<= v 90)) (+ v 32)]
    [(and (>= v 192) (<= v 214)) (+ v 32)]
    [(and (>= v 216) (<= v 222)) (+ v 32)]
    [else v]))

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

(define (str-byte-less? [left : (& str)] [right : (& str)]) : bool
  (let
    [ln : i64 (string.string-length left)]
    [rn : i64 (string.string-length right)]
    [limit : i64
      (if (< ln rn)
        ln
        rn)]
    [i : i64 0]
    (while (< i limit)
      (let
        [lb : i64 (cast (string.char-at left i) : i64)]
        [rb : i64 (cast (string.char-at right i) : i64)]
        (when (!= lb rb) (return (< lb rb))))
      (+= i 1))
    (< ln rn)))

;: Validate and canonicalize a component plan before any filesystem mutation.
;: Rejects empty/oversized plans, invalid roles/names, duplicate roles, exact
;: duplicate names, and case-insensitive name collisions across components.
(define (make-plan [specs : (& (__tl_dyn-array ComponentSpec))]) : PlanResult
  (let
    [n : i64 (array-length (deref specs))]
    (when (<= n 0) (return (PlanErr (EmptyPlan) -1)))
    (when (> n max-plan-components) (return (PlanErr (TooManyComponents) -1)))
    (for [i (iterator.range 0 n)]
      (let
        [spec (& (array-ref (deref specs) i))]
        [role-check : StageFailureKind (validate-role (& spec.role))]
        (unless (failure-ok? role-check) (return (PlanErr role-check i)))
        (let
          [name-check : StageFailureKind
            (validate-component-name (& spec.name))]
          (unless (failure-ok? name-check) (return (PlanErr name-check i))))))
    (for [i (iterator.range 0 n)]
      (let
        [left (& (array-ref (deref specs) i))]
        (for [j (iterator.range (+ i 1) n)]
          (let
            [right (& (array-ref (deref specs) j))]
            (when
              (string.eq (& left.role) (& right.role))
              (return (PlanErr (DuplicateRole) j)))
            (when
              (string.eq (& left.name) (& right.name))
              (return (PlanErr (DuplicateComponentName) j)))
            (when
              (names-case-insensitive-eq? (& left.name) (& right.name))
              (return (PlanErr (CaseInsensitiveNameCollision) j)))))))
    ;; Canonicalize into deterministic byte-lexicographic role order.
    (let
      [sorted : (__tl_dyn-array ComponentSpec)
        (__tl_make-array ComponentSpec n)]
      (for [i (iterator.range 0 n)]
        (set! (array-ref sorted i) (copy-spec (& (array-ref (deref specs) i)))))
      (for [i (iterator.range 1 n)]
        (let
          [key : ComponentSpec (copy-spec (& (array-ref sorted i)))]
          [j : i64 (- i 1)]
          (while (and
            (>= j 0)
            (str-byte-less? (& key.role) (& (array-ref sorted j).role)))
            (set!
              (array-ref sorted (+ j 1))
              (copy-spec (& (array-ref sorted j))))
            (-= j 1))
          (set! (array-ref sorted (+ j 1)) key)))
      (PlanOk (ComponentPlan sorted)))))

;: Number of components in a canonical plan.
(define (plan-component-count [plan : (& ComponentPlan)]) : i64
  (array-length plan.specs))

;: Borrow the `index`th canonical component spec.
(define (plan-component-at [plan : (& p ComponentPlan)] [index : i64]) : (&
    p
    ComponentSpec)
  (& (array-ref plan.specs index)))

(define (plan-find-role [plan : (& ComponentPlan)] [role : (& str)]) : i64
  (let
    [n : i64 (array-length plan.specs)]
    (for [i (iterator.range 0 n)]
      (when (string.eq (& (array-ref plan.specs i).role) role) (return i)))
    -1))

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

(defenum CandidateNameResult
  (CandidateNameOk String)
  (CandidateNameErr StageFailureKind))

(define (next-stage-name [config : (& StageConfig)] [attempt : i64]) : CandidateNameResult
  (match (& config.name-source)
    [(ScriptedStageNames names)
      (if (< attempt (array-length names))
        (let
          [candidate : String (string.copy (& (array-ref names attempt)))]
          [check : StageFailureKind (validate-component-name (& candidate))]
          (if (failure-ok? check)
            (CandidateNameOk candidate)
            (CandidateNameErr check)))
        (CandidateNameErr (StageNameCollisionExhausted)))]
    [(RandomStageNames)
      (match config.fault
        [(FaultStageEntropy) (return (CandidateNameErr (StageEntropyFailure)))]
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
                  (string.copy (& config.stage-prefix))
                  "-"
                  (string.int->string (fs.process-id))
                  "-"
                  hex
                  "-"
                  (string.int->string attempt))]
              [check : StageFailureKind (validate-component-name (& candidate))]
              (if (failure-ok? check)
                (CandidateNameOk candidate)
                (CandidateNameErr check)))]
          [(ErrFillRandom _) (CandidateNameErr (StageEntropyFailure))]))]))

(define (effective-max-bytes [config : (& StageConfig)]) : i64
  (if (= config.max-component-bytes 0)
    default-max-component-bytes
    config.max-component-bytes))

(define (make-initial-entries [count : i64]) : (__tl_dyn-array StagedEntry)
  (let
    [out : (__tl_dyn-array StagedEntry) (__tl_make-array StagedEntry count)]
    (for [i (iterator.range 0 count)]
      (set!
        (array-ref out i)
        (StagedEntry (EntryPending) false 0 (zero-digest) false)))
    out))

(define (state-parent [state : (& s StageState)]) : (& s rooted.Directory)
  (& (array-ref state.dirs.slots 0)))

(define (state-stage [state : (& s StageState)]) : (& s rooted.Directory)
  (& (array-ref state.dirs.slots 1)))

(define (close-active-writer! [state : (&mut StageState)]) : rooted.Outcome
  (set! state.active-open false)
  (set! state.active-slot -1)
  (set! state.active-index -1)
  (close-writer-table! (&mut state.writers)))

;: Perform exact private cleanup on `state`:
;: 1. Close any active writer and any retained verified readers.
;: 2. If a private stage was created, verify `directory-at` identity before
;:    removing the stage directory, unlink ONLY known `created` component names
;:    relative to the retained private stage handle, and remove the empty stage
;:    directory only when identity matched and unlinks finished.
;: 3. Close the retained stage and parent directory handles once and record
;:    every sub-step outcome independently.
(define (cleanup-with-stage-dir!
  [state : (&mut StageState)]
  [has-stage : bool]
  [stage-dir : rooted.Directory]
  [close-parent? : bool]
  [require-identity-for-unlink? : bool]) : CleanupReport
  (when
    state.closed
    (let
      [_ : rooted.Outcome
        (if has-stage
          (rooted.close-directory! (&mut stage-dir))
          rooted.Closed)]
      (rooted.drop-directory stage-dir))
    (return (no-cleanup-report)))
  (when close-parent? (set! state.closed true) (set! state.phase (PhaseClosed)))
  (let
    [writer-close : rooted.Outcome (close-active-writer! state)]
    [readers-close : rooted.Outcome (close-reader-table! (&mut state.readers))]
    [stage-identity : rooted.Outcome rooted.Closed]
    [stage-identity-close : rooted.Outcome rooted.Closed]
    [unlink-op : rooted.Outcome rooted.Closed]
    [unlink-close : rooted.Outcome rooted.Closed]
    [remove-op : rooted.Outcome rooted.Closed]
    [remove-close : rooted.Outcome rooted.Closed]
    [stage-close : rooted.Outcome rooted.Closed]
    [parent-close : rooted.Outcome rooted.Closed]
    (when
      (and state.stage-created has-stage)
      (let
        [id-status : rooted.Status
          (rooted.directory-at
            (state-parent state)
            (& state.stage-name)
            (& stage-dir))]
        (set! stage-identity id-status.operation)
        (set! stage-identity-close id-status.close))
      ;; Unlink ONLY known still-private component names created by this stage
      ;; through our retained private `stage-dir` handle (never recursive walk).
      ;; When `require-identity-for-unlink?` is true (support-directory publish
      ;; paths), require `directory-at` identity before unlinking so a directory
      ;; already moved to another name can never lose published files.
      (let
        [identity-ok : bool
          (and
            (rooted.ok? stage-identity)
            (outcome-ok-or-closed? stage-identity-close))]
        [allow-unlink : bool
          (or (not require-identity-for-unlink?) identity-ok)]
        [n : i64 (array-length state.entries)]
        [unlinked-any : bool false]
        [all-unlinks-clean : bool true]
        (when
          allow-unlink
          (for [i (iterator.range 0 n)]
            (when
              (array-ref state.entries i).created
              (set! unlinked-any true)
              (let
                [name : String
                  (string.copy (& (array-ref state.plan.specs i).name))]
                [u : rooted.Status
                  (rooted.unlink-entry!
                    (& stage-dir)
                    (& name)
                    rooted.never-cancelled)]
                (if (rooted.ok? u.operation)
                  (let
                    [prev : StagedEntry (array-ref state.entries i)]
                    (set!
                      (array-ref state.entries i)
                      (StagedEntry
                        prev.state
                        false
                        prev.length
                        prev.digest
                        prev.has-digest)))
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
                  (set! unlink-close u.close))
                unit))))
        (match state.fault
          [(FaultCleanupUnlinkFailure)
            (when
              (outcome-ok-or-closed? unlink-op)
              (set! unlink-op rooted.IoFailure))]
          [_ unit])
        (when
          (and unlinked-any (outcome-ok-or-closed? unlink-op))
          (set! unlink-op rooted.Ok))
        ;; On Windows, release our create-directory DELETE handle before calling
        ;; `remove-empty-directory!`, after verifying `directory-at` above.
        (cfg
          windows
          (set! stage-close (rooted.close-directory! (&mut stage-dir)))
          unit)
        ;; Remove the empty stage directory ONLY when `directory-at` proved
        ;; `stage-name` still names our private stage and unlinks finished.
        (when
          (and identity-ok all-unlinks-clean)
          (let
            [rm : rooted.Status
              (rooted.remove-empty-directory!
                (state-parent state)
                (& state.stage-name)
                rooted.never-cancelled)]
            (set! remove-op rm.operation)
            (set! remove-close rm.close))
          (match state.fault
            [(FaultCleanupRmdirFailure)
              (when (rooted.ok? remove-op) (set! remove-op rooted.IoFailure))]
            [_ unit]))))
    (set! state.stage-created false)
    (when
      has-stage
      (cfg
        windows
        (when
          (outcome-ok-or-closed? stage-close)
          (let
            [sc : rooted.Outcome (rooted.close-directory! (&mut stage-dir))]
            (unless (outcome-ok-or-closed? sc) (set! stage-close sc))))
        (set! stage-close (rooted.close-directory! (&mut stage-dir)))))
    (rooted.drop-directory stage-dir)
    (when
      close-parent?
      (set! parent-close (close-dir-slot! (&mut state.dirs) 0)))
    (match state.fault
      [(FaultCleanupCloseFailure)
        (when
          (outcome-ok-or-closed? stage-close)
          (set! stage-close rooted.CloseFailure))]
      [_ unit])
    (CleanupReport
      true
      writer-close
      readers-close
      stage-identity
      stage-identity-close
      unlink-op
      unlink-close
      remove-op
      remove-close
      stage-close
      parent-close)))

;: Close and drop a stage directory handle whose directory has already been
;: published into the shared namespace. Never checks `stage-name`, never
;: unlinks entries, and never removes any directory.
(define (close-published-stage-dir!
  [state : (&mut StageState)]
  [stage-dir : rooted.Directory]) : CleanupReport
  (let
    [writer-close : rooted.Outcome (close-active-writer! state)]
    [readers-close : rooted.Outcome (close-reader-table! (&mut state.readers))]
    [stage-close : rooted.Outcome (rooted.close-directory! (&mut stage-dir))]
    (rooted.drop-directory stage-dir)
    (set! state.stage-created false)
    (match state.fault
      [(FaultCleanupCloseFailure)
        (when
          (outcome-ok-or-closed? stage-close)
          (set! stage-close rooted.CloseFailure))]
      [_ unit])
    (CleanupReport
      true
      writer-close
      readers-close
      rooted.Closed
      rooted.Closed
      rooted.Closed
      rooted.Closed
      rooted.Closed
      rooted.Closed
      stage-close
      rooted.Closed)))

(define (cleanup-state-impl!
  [state : (&mut StageState)]
  [close-parent? : bool]
  [require-identity-for-unlink? : bool]) : CleanupReport
  (when state.closed (return (no-cleanup-report)))
  (let
    [has-slot1 : bool (< 1 (array-length state.dirs.live))]
    (if has-slot1
      (let
        [taken : (Tuple bool rooted.Directory)
          (__tl_array-take! state.dirs.slots state.dirs.live 1)]
        (if (tuple-ref taken 0)
          (cleanup-with-stage-dir!
            state
            true
            (tuple-ref taken 1)
            close-parent?
            require-identity-for-unlink?)
          (let
            [dummy : rooted.Directory
              (rooted.open-root
                ""
                (lambda () : bool
                  true))]
            (cleanup-with-stage-dir!
              state
              false
              dummy
              close-parent?
              require-identity-for-unlink?))))
      (let
        [dummy : rooted.Directory
          (rooted.open-root
            ""
            (lambda () : bool
              true))]
        (cleanup-with-stage-dir!
          state
          false
          dummy
          close-parent?
          require-identity-for-unlink?)))))

(define (cleanup-state! [state : (&mut StageState)]) : CleanupReport
  (cleanup-state-impl! state true false))

(define (cleanup-stage-keep-parent! [state : (&mut StageState)]) : CleanupReport
  (cleanup-state-impl! state false false))

(define (cleanup-inner! [inner : (&mut StageInner)]) : CleanupReport
  (cleanup-state! (&mut inner.state)))

(define (cleanup-inner-requiring-stage-identity! [inner : (&mut StageInner)]) : CleanupReport
  (cleanup-state-impl! (&mut inner.state) true true))

(define (begin-stage-with-parent!
  [parent : rooted.Directory]
  [config : (& StageConfig)]
  [plan : (& ComponentPlan)]
  [cancel : (-> bool)]) : BeginStageResult
  (let
    [cfg-check : StageFailureKind (validate-stage-config config)]
    (unless
      (failure-ok? cfg-check)
      (let
        [pclose : rooted.Outcome (rooted.close-directory! (&mut parent))]
        (rooted.drop-directory parent)
        (return
          (BeginStageErr
            (error-report
              cfg-check
              -1
              rooted.Closed
              pclose
              (Ok)
              0
              (CleanupReport
                true
                rooted.Closed
                rooted.Closed
                rooted.Closed
                rooted.Closed
                rooted.Closed
                rooted.Closed
                rooted.Closed
                rooted.Closed
                rooted.Closed
                pclose)))))))
  (when
    (<= (plan-component-count plan) 0)
    (let
      [pclose : rooted.Outcome (rooted.close-directory! (&mut parent))]
      (rooted.drop-directory parent)
      (return
        (BeginStageErr
          (error-report
            (EmptyPlan)
            -1
            rooted.Closed
            pclose
            (Ok)
            0
            (CleanupReport
              true
              rooted.Closed
              rooted.Closed
              rooted.Closed
              rooted.Closed
              rooted.Closed
              rooted.Closed
              rooted.Closed
              rooted.Closed
              rooted.Closed
              pclose))))))
  (let
    [attempt : i64 0]
    [retries : i64 config.max-create-retries]
    (while (< attempt retries)
      (when
        (cancel)
        (let
          [pclose : rooted.Outcome (rooted.close-directory! (&mut parent))]
          (rooted.drop-directory parent)
          (return
            (BeginStageErr
              (error-report
                (Cancelled)
                -1
                rooted.Closed
                pclose
                (Ok)
                0
                (CleanupReport
                  true
                  rooted.Closed
                  rooted.Closed
                  rooted.Closed
                  rooted.Closed
                  rooted.Closed
                  rooted.Closed
                  rooted.Closed
                  rooted.Closed
                  rooted.Closed
                  pclose))))))
      (match (next-stage-name config attempt)
        [(CandidateNameErr why)
          (let
            [pclose : rooted.Outcome (rooted.close-directory! (&mut parent))]
            (rooted.drop-directory parent)
            (return
              (BeginStageErr
                (error-report
                  why
                  -1
                  rooted.Closed
                  pclose
                  (Ok)
                  0
                  (CleanupReport
                    true
                    rooted.Closed
                    rooted.Closed
                    rooted.Closed
                    rooted.Closed
                    rooted.Closed
                    rooted.Closed
                    rooted.Closed
                    rooted.Closed
                    rooted.Closed
                    pclose)))))]
        [(CandidateNameOk candidate)
          ;; Defer cancellation between exclusive creation and handle
          ;; acquisition (matching package_cache_transaction.tl), then poll
          ;; immediately once parent and stage are owned in `inner.state.dirs`.
          (let
            [stage : rooted.Directory
              (rooted.create-directory
                (& parent)
                (& candidate)
                rooted.never-cancelled)]
            [sstatus : rooted.Status (rooted.directory-status (& stage))]
            (cond
              [(rooted.ok? sstatus.operation)
                (let
                  [plan-copy : ComponentPlan (copy-plan plan)]
                  [count : i64 (plan-component-count (& plan-copy))]
                  [inner : StageInner
                    (StageInner
                      (StageState
                        (PhaseBegun)
                        false
                        false
                        true
                        (effective-max-bytes config)
                        (copy-fault (& config.fault))
                        candidate
                        (empty-dir-table)
                        (empty-writer-table)
                        false
                        -1
                        -1
                        (sha.new)
                        0
                        (empty-reader-table)
                        plan-copy
                        (make-initial-entries count)
                        (__tl_make-array)
                        (__tl_make-array)
                        (byte_buf.new)))]
                  (__tl_array-push! inner.state.dirs.slots parent)
                  (__tl_array-push! inner.state.dirs.live true)
                  (__tl_array-push! inner.state.dirs.slots stage)
                  (__tl_array-push! inner.state.dirs.live true)
                  (when
                    (cancel)
                    (let
                      [clean : CleanupReport (cleanup-inner! (&mut inner))]
                      (drop-stage-inner inner)
                      (return
                        (BeginStageErr
                          (error-report
                            (Cancelled)
                            -1
                            rooted.Closed
                            rooted.Closed
                            (Ok)
                            0
                            clean)))))
                  (return (BeginStageOk (BegunStage inner))))]
              [(match sstatus.operation
                [(AlreadyExists) true]
                [_ false])
                (rooted.drop-directory stage)
                (+= attempt 1)]
              [else
                (let
                  [sclose : rooted.Outcome
                    (match sstatus.close
                      [(Closed) (rooted.close-directory! (&mut stage))]
                      [_ sstatus.close])]
                  [pclose : rooted.Outcome
                    (rooted.close-directory! (&mut parent))]
                  (rooted.drop-directory stage)
                  (rooted.drop-directory parent)
                  (return
                    (BeginStageErr
                      (error-report
                        (match sstatus.operation
                          [(Cancelled) (Cancelled)]
                          [_ (RootedError sstatus.operation)])
                        -1
                        rooted.Closed
                        sclose
                        (Ok)
                        0
                        (CleanupReport
                          true
                          rooted.Closed
                          rooted.Closed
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
      (BeginStageErr
        (error-report
          (StageNameCollisionExhausted)
          -1
          rooted.Closed
          pclose
          (Ok)
          0
          (CleanupReport
            true
            rooted.Closed
            rooted.Closed
            rooted.Closed
            rooted.Closed
            rooted.Closed
            rooted.Closed
            rooted.Closed
            rooted.Closed
            rooted.Closed
            pclose))))))

;: Phase 1: open caller-selected output parent once and exclusively create a
;: unique private sibling stage directory with bounded collision retries.
(define (begin-stage
  [parent-path : (& str)]
  [config : (& StageConfig)]
  [plan : (& ComponentPlan)]
  [cancel : (-> bool)]) : BeginStageResult
  (let
    [path-check : StageFailureKind (validate-parent-path parent-path)]
    (unless
      (failure-ok? path-check)
      (return
        (BeginStageErr
          (error-report
            path-check
            -1
            rooted.Closed
            rooted.Closed
            (Ok)
            0
            (no-cleanup-report))))))
  (let
    [cfg-check : StageFailureKind (validate-stage-config config)]
    (unless
      (failure-ok? cfg-check)
      (return
        (BeginStageErr
          (error-report
            cfg-check
            -1
            rooted.Closed
            rooted.Closed
            (Ok)
            0
            (no-cleanup-report))))))
  (when
    (<= (plan-component-count plan) 0)
    (return
      (BeginStageErr
        (error-report
          (EmptyPlan)
          -1
          rooted.Closed
          rooted.Closed
          (Ok)
          0
          (no-cleanup-report)))))
  (when
    (cancel)
    (return
      (BeginStageErr
        (error-report
          (Cancelled)
          -1
          rooted.Closed
          rooted.Closed
          (Ok)
          0
          (no-cleanup-report)))))
  (let
    [parent : rooted.Directory (rooted.open-root parent-path cancel)]
    [pstatus : rooted.Status (rooted.directory-status (& parent))]
    (unless
      (rooted.ok? pstatus.operation)
      (let
        [pclose : rooted.Outcome
          (match pstatus.close
            [(Closed) (rooted.close-directory! (&mut parent))]
            [_ pstatus.close])]
        (rooted.drop-directory parent)
        (return
          (BeginStageErr
            (error-report
              (match pstatus.operation
                [(Cancelled) (Cancelled)]
                [_ (RootedError pstatus.operation)])
              -1
              rooted.Closed
              pclose
              (Ok)
              0
              (no-cleanup-report))))))
    (begin-stage-with-parent! parent config plan cancel)))

;: Borrow the unique one-component stage directory name of a begun stage.
(define (begun-stage-name [stage : (& s BegunStage)]) : (& s str)
  (& stage.inner.state.stage-name))

;: Explicitly abort a begun stage and return the exact private cleanup report.
(define (abort-begun! [stage : BegunStage]) : CleanupReport
  (let
    [inner : StageInner stage.inner]
    [report : CleanupReport (cleanup-inner! (&mut inner))]
    (drop-stage-inner inner)
    report))

;: Phase 1 -> Phase 2: consume `BegunStage`, verify stage identity, allocate
;: the single reusable 64 KiB streaming buffer, and return `PopulatingStage`.
(define (begin-populating [stage : BegunStage] [cancel : (-> bool)]) : PopulatingResult
  (let
    [inner : StageInner stage.inner]
    (when
      (or
        inner.state.closed
        inner.state.failed
        (match inner.state.phase
          [(PhaseBegun) false]
          [_ true]))
      (let
        [why : StageFailureKind
          (cond
            [inner.state.closed (StageClosed)]
            [inner.state.failed (StageFailed)]
            [else (WrongPhase)])]
        [clean : CleanupReport (cleanup-inner! (&mut inner))]
        (drop-stage-inner inner)
        (return
          (PopulatingErr
            (error-report why -1 rooted.Closed rooted.Closed (Ok) 0 clean)))))
    (when
      (cancel)
      (let
        [clean : CleanupReport (cleanup-inner! (&mut inner))]
        (drop-stage-inner inner)
        (return
          (PopulatingErr
            (error-report
              (Cancelled)
              -1
              rooted.Closed
              rooted.Closed
              (Ok)
              0
              clean)))))
    (let
      [id-status : rooted.Status
        (rooted.directory-at
          (state-parent (& inner.state))
          (& inner.state.stage-name)
          (state-stage (& inner.state)))]
      (unless
        (and (rooted.ok? id-status.operation) (rooted.ok? id-status.close))
        (let
          [primary : StageFailureKind
            (if (rooted.ok? id-status.operation)
              (RootedError id-status.close)
              (RootedError id-status.operation))]
          [clean : CleanupReport (cleanup-inner! (&mut inner))]
          (drop-stage-inner inner)
          (return
            (PopulatingErr
              (error-report
                primary
                -1
                rooted.Closed
                id-status.close
                (Ok)
                0
                clean))))))
    (set!
      inner.state.buffer
      (byte_buf.from-array (__tl_make-array u8 stream-buffer-bytes)))
    (set! inner.state.phase (PhasePopulating))
    (PopulatingOk (PopulatingStage inner))))

;: Borrow the unique one-component stage name of a populating stage.
(define (populating-stage-name [stage : (& s PopulatingStage)]) : (& s str)
  (& stage.inner.state.stage-name))

(define (populating-guard [state : (& StageState)]) : StageFailureKind
  (cond
    [state.closed (StageClosed)]
    [state.failed (StageFailed)]
    [(match state.phase
        [(PhasePopulating) false]
        [_ true])
      (WrongPhase)]
    [else (Ok)]))

(define (active-writer-open? [state : (& StageState)]) : bool
  state.active-open)

(define (durability-flush? [durability : Durability]) : bool
  (match durability
    [(FileData) true]
    [(Namespace) true]
    [(Visible) false]))

;: Begin direct streaming writes for one declared component `role`.
(define (open-component-writer!
  [stage : (&mut PopulatingStage)]
  [role : (& str)]
  [cancel : (-> bool)]) : StageReport
  (let
    [guard : StageFailureKind (populating-guard (& stage.inner.state))]
    (unless
      (failure-ok? guard)
      (return
        (error-report
          guard
          -1
          rooted.Closed
          rooted.Closed
          (Ok)
          0
          (no-cleanup-report)))))
  (when
    (active-writer-open? (& stage.inner.state))
    (return
      (error-report
        (ActiveWriterOpen)
        -1
        rooted.Closed
        rooted.Closed
        (Ok)
        0
        (no-cleanup-report))))
  (let
    [idx : i64 (plan-find-role (& stage.inner.state.plan) role)]
    (when
      (< idx 0)
      (return
        (error-report
          (UndeclaredRole)
          -1
          rooted.Closed
          rooted.Closed
          (Ok)
          0
          (no-cleanup-report))))
    (match (array-ref stage.inner.state.entries idx).state
      [(EntryPending) unit]
      [(EntryWriting)
        (return
          (error-report
            (ComponentAlreadyStarted)
            idx
            rooted.Closed
            rooted.Closed
            (Ok)
            0
            (no-cleanup-report)))]
      [(EntrySealed)
        (return
          (error-report
            (ComponentAlreadyPopulated)
            idx
            rooted.Closed
            rooted.Closed
            (Ok)
            0
            (no-cleanup-report)))]
      [(EntryFailed)
        (return
          (error-report
            (StageFailed)
            idx
            rooted.Closed
            rooted.Closed
            (Ok)
            0
            (no-cleanup-report)))])
    (when
      (cancel)
      (set! stage.inner.state.failed true)
      (return
        (error-report
          (Cancelled)
          idx
          rooted.Closed
          rooted.Closed
          (Ok)
          0
          (no-cleanup-report))))
    (let
      [spec (& (array-ref stage.inner.state.plan.specs idx))]
      [file : rooted.File
        (rooted.create-file
          (state-stage (& stage.inner.state))
          (& spec.name)
          cancel)]
      [fstatus : rooted.Status (rooted.file-status (& file))]
      (unless
        (rooted.ok? fstatus.operation)
        (let
          [created-on-disk : bool
            (match fstatus.close
              [(Closed) false]
              [_ true])]
          [fclose : rooted.Outcome
            (match fstatus.close
              [(Closed) (rooted.close-file! (&mut file))]
              [_ fstatus.close])]
          (rooted.drop-file file)
          (set! stage.inner.state.failed true)
          (when
            created-on-disk
            (set!
              (array-ref stage.inner.state.entries idx)
              (StagedEntry (EntryFailed) true 0 (zero-digest) false)))
          (return
            (error-report
              (match fstatus.operation
                [(Cancelled) (Cancelled)]
                [_ (RootedError fstatus.operation)])
              idx
              rooted.Closed
              fclose
              (Ok)
              0
              (no-cleanup-report)))))
      (set!
        (array-ref stage.inner.state.entries idx)
        (StagedEntry (EntryWriting) true 0 (zero-digest) false))
      (__tl_array-push! stage.inner.state.writers.slots file)
      (__tl_array-push! stage.inner.state.writers.live true)
      (set!
        stage.inner.state.active-slot
        (- (array-length stage.inner.state.writers.live) 1))
      (set! stage.inner.state.active-open true)
      (set! stage.inner.state.active-index idx)
      (set! stage.inner.state.active-hasher (sha.new))
      (set! stage.inner.state.active-written 0)
      (ok-report idx rooted.Closed rooted.Closed))))

(define (write-active-bytes!
  [state : (&mut StageState)]
  [data : (& bytes)]
  [cancel : (-> bool)]) : StageFailureKind
  (when
    (or
      (not state.active-open)
      (< state.active-slot 0)
      (>= state.active-slot (array-length state.writers.live))
      (not (array-ref state.writers.live state.active-slot)))
    (return (NoActiveWriter)))
  (let
    [n : i64 (byte_buf.bytes-length data)]
    (when
      (or (< n 0) (< (- state.max-component-bytes state.active-written) n))
      (return (SizeOverflow)))
    (when (cancel) (return (Cancelled)))
    (let
      [write-res : rooted.Outcome
        (match state.fault
          [(FaultWriteFailure) rooted.WriteFailure]
          [_
            (rooted.write-chunk!
              (&mut (array-ref state.writers.slots state.active-slot))
              data
              n
              cancel)])]
      (unless
        (rooted.ok? write-res)
        (return
          (match write-res
            [(Cancelled) (Cancelled)]
            [_ (RootedError write-res)])))
      (match (sha.update! (&mut state.active-hasher) data)
        [(Sha256UpdateOk)
          (+= state.active-written n)
          (Ok)]
        [(Sha256UpdateErr _) (DigestError)]))))

;: Stream one chunk directly into the currently open component writer while
;: updating its incremental SHA-256 state. Never buffers the full artifact.
(define (write-component-chunk!
  [stage : (&mut PopulatingStage)]
  [data : (& bytes)]
  [cancel : (-> bool)]) : StageReport
  (let
    [guard : StageFailureKind (populating-guard (& stage.inner.state))]
    (unless
      (failure-ok? guard)
      (return
        (error-report
          guard
          -1
          rooted.Closed
          rooted.Closed
          (Ok)
          0
          (no-cleanup-report)))))
  (unless
    stage.inner.state.active-open
    (return
      (error-report
        (NoActiveWriter)
        -1
        rooted.Closed
        rooted.Closed
        (Ok)
        0
        (no-cleanup-report))))
  (let
    [idx : i64 stage.inner.state.active-index]
    [step : StageFailureKind
      (write-active-bytes! (&mut stage.inner.state) data cancel)]
    (if (failure-ok? step)
      (ok-report idx rooted.Closed rooted.Closed)
      (begin
        (set! stage.inner.state.failed true)
        (error-report
          step
          idx
          rooted.Closed
          rooted.Closed
          (Ok)
          0
          (no-cleanup-report))))))

(define (seal-file-with-fault!
  [file : (&mut rooted.File)]
  [mode : rooted.FileMode]
  [flush : bool]
  [fault : StageFault]
  [cancel : (-> bool)]) : (Tuple rooted.Outcome rooted.Outcome rooted.Outcome)
  (let
    [sealed : rooted.Finished (rooted.seal! file mode flush cancel)]
    [op : rooted.Outcome sealed.status.operation]
    [fl : rooted.Outcome
      (cond
        [(not flush) rooted.Closed]
        [(rooted.ok? op) rooted.Ok]
        [(match op
            [(FlushFailure) true]
            [_ false])
          rooted.FlushFailure]
        [else rooted.Closed])]
    [cl : rooted.Outcome sealed.status.close]
    (match fault
      [(FaultModeFailure)
        (when (rooted.ok? op) (set! op rooted.ModeFailure))
        (set! fl rooted.Closed)]
      [(FaultFlushFailure)
        (when
          flush
          (when (rooted.ok? op) (set! op rooted.FlushFailure))
          (set! fl rooted.FlushFailure))]
      [(FaultCloseFailure) (when (rooted.ok? cl) (set! cl rooted.CloseFailure))]
      [(FaultFlushAndCloseFailure)
        (when
          flush
          (when (rooted.ok? op) (set! op rooted.FlushFailure))
          (set! fl rooted.FlushFailure))
        (when (rooted.ok? cl) (set! cl rooted.CloseFailure))]
      [_ unit])
    (tuple op fl cl)))

(define (seal-active-writer! [state : (&mut StageState)] [cancel : (-> bool)]) : StageReport
  (when
    (or
      (not state.active-open)
      (< state.active-slot 0)
      (>= state.active-slot (array-length state.writers.live)))
    (return
      (error-report
        (NoActiveWriter)
        -1
        rooted.Closed
        rooted.Closed
        (Ok)
        0
        (no-cleanup-report))))
  (let
    [slot : i64 state.active-slot]
    [idx : i64 state.active-index]
    [written : i64 state.active-written]
    [taken : (Tuple bool rooted.File)
      (__tl_array-take! state.writers.slots state.writers.live slot)]
    (set! state.active-open false)
    (set! state.active-slot -1)
    (set! state.active-index -1)
    (set! state.active-written 0)
    (unless
      (tuple-ref taken 0)
      (return
        (error-report
          (NoActiveWriter)
          idx
          rooted.Closed
          rooted.Closed
          (Ok)
          0
          (no-cleanup-report))))
    (let
      [file : rooted.File (tuple-ref taken 1)]
      [spec : ComponentSpec (copy-spec (& (array-ref state.plan.specs idx)))]
      [flush? : bool (durability-flush? spec.durability)]
      [res : (Tuple rooted.Outcome rooted.Outcome rooted.Outcome)
        (seal-file-with-fault!
          (&mut file)
          spec.mode
          flush?
          (copy-fault (& state.fault))
          cancel)]
      [op : rooted.Outcome (tuple-ref res 0)]
      [fl : rooted.Outcome (tuple-ref res 1)]
      [cl : rooted.Outcome (tuple-ref res 2)]
      [digest-res : sha.Sha256FinalizeResult
        (sha.finalize! (&mut state.active-hasher))]
      (rooted.drop-file file)
      (cond
        [(not (rooted.ok? op))
          (set! state.failed true)
          (set!
            (array-ref state.entries idx)
            (StagedEntry (EntryFailed) true written (zero-digest) false))
          (error-report
            (match op
              [(Cancelled) (Cancelled)]
              [_ (RootedError op)])
            idx
            fl
            cl
            (Ok)
            0
            (no-cleanup-report))]
        [(not (rooted.ok? cl))
          (set! state.failed true)
          (set!
            (array-ref state.entries idx)
            (StagedEntry (EntryFailed) true written (zero-digest) false))
          (error-report (RootedError cl) idx fl cl (Ok) 0 (no-cleanup-report))]
        [else
          (match digest-res
            [(Sha256FinalizeOk digest)
              (set!
                (array-ref state.entries idx)
                (StagedEntry (EntrySealed) true written digest true))
              (ok-report idx fl cl)]
            [(Sha256FinalizeErr _)
              (set! state.failed true)
              (set!
                (array-ref state.entries idx)
                (StagedEntry (EntryFailed) true written (zero-digest) false))
              (error-report (DigestError) idx fl cl (Ok) 0 (no-cleanup-report))])]))))

;: Seal the currently open component writer (applying mode, optional flush,
;: exact-once close, and finalizing its SHA-256 digest).
(define (finish-component-write!
  [stage : (&mut PopulatingStage)]
  [cancel : (-> bool)]) : StageReport
  (let
    [guard : StageFailureKind (populating-guard (& stage.inner.state))]
    (unless
      (failure-ok? guard)
      (return
        (error-report
          guard
          -1
          rooted.Closed
          rooted.Closed
          (Ok)
          0
          (no-cleanup-report)))))
  (seal-active-writer! (&mut stage.inner.state) cancel))

;: Populate a declared component by streaming from a bounded callback source
;: through the stage's reusable 64 KiB buffer. Pass `expected-length = -1` when
;: the source length is not known upfront.
(define (import-component-from-stream!
  [stage : (&mut PopulatingStage)]
  [role : (& str)]
  [expected-length : i64]
  [read-chunk : (-> (&mut bytes) i64 StreamReadStep)]
  [cancel : (-> bool)]) : StageReport
  (let
    [guard : StageFailureKind (populating-guard (& stage.inner.state))]
    (unless
      (failure-ok? guard)
      (return
        (error-report
          guard
          -1
          rooted.Closed
          rooted.Closed
          (Ok)
          0
          (no-cleanup-report)))))
  (when
    (active-writer-open? (& stage.inner.state))
    (return
      (error-report
        (ActiveWriterOpen)
        -1
        rooted.Closed
        rooted.Closed
        (Ok)
        0
        (no-cleanup-report))))
  (let
    [idx : i64 (plan-find-role (& stage.inner.state.plan) role)]
    (when
      (< idx 0)
      (return
        (error-report
          (UndeclaredRole)
          -1
          rooted.Closed
          rooted.Closed
          (Ok)
          0
          (no-cleanup-report))))
    (when
      (> expected-length stage.inner.state.max-component-bytes)
      (set! stage.inner.state.failed true)
      (return
        (error-report
          (SizeOverflow)
          idx
          rooted.Closed
          rooted.Closed
          (Ok)
          0
          (no-cleanup-report))))
    (let
      [opened : StageReport (open-component-writer! stage role cancel)]
      (unless (report-ok? (& opened)) (return opened)))
    (let
      [buf-cap : i64 (byte_buf.len (& stage.inner.state.buffer))]
      [total : i64 0]
      (while true
        (when
          (cancel)
          (set! stage.inner.state.failed true)
          (let
            [wclose : rooted.Outcome
              (close-active-writer! (&mut stage.inner.state))]
            (return
              (error-report
                (Cancelled)
                idx
                rooted.Closed
                wclose
                (Ok)
                0
                (no-cleanup-report)))))
        (let
          [step : StreamReadStep
            (read-chunk
              (byte_buf.as-mut-bytes (&mut stage.inner.state.buffer))
              buf-cap)]
          (match step
            [(StreamEof) (break)]
            [(StreamZeroProgress)
              (set! stage.inner.state.failed true)
              (let
                [wclose : rooted.Outcome
                  (close-active-writer! (&mut stage.inner.state))]
                (return
                  (error-report
                    (ZeroProgress)
                    idx
                    rooted.Closed
                    wclose
                    (Ok)
                    0
                    (no-cleanup-report))))]
            [(StreamError why)
              (set! stage.inner.state.failed true)
              (let
                [wclose : rooted.Outcome
                  (close-active-writer! (&mut stage.inner.state))]
                (return
                  (error-report
                    why
                    idx
                    rooted.Closed
                    wclose
                    (Ok)
                    0
                    (no-cleanup-report))))]
            [(StreamBytes n)
              (when
                (or (<= n 0) (> n buf-cap))
                (set! stage.inner.state.failed true)
                (let
                  [wclose : rooted.Outcome
                    (close-active-writer! (&mut stage.inner.state))]
                  (return
                    (error-report
                      (ZeroProgress)
                      idx
                      rooted.Closed
                      wclose
                      (Ok)
                      0
                      (no-cleanup-report)))))
              (when
                (< (- stage.inner.state.max-component-bytes total) n)
                (set! stage.inner.state.failed true)
                (let
                  [wclose : rooted.Outcome
                    (close-active-writer! (&mut stage.inner.state))]
                  (return
                    (error-report
                      (SizeOverflow)
                      idx
                      rooted.Closed
                      wclose
                      (Ok)
                      0
                      (no-cleanup-report)))))
              (when
                (and (>= expected-length 0) (> (+ total n) expected-length))
                (set! stage.inner.state.failed true)
                (let
                  [wclose : rooted.Outcome
                    (close-active-writer! (&mut stage.inner.state))]
                  (return
                    (error-report
                      (InputChanged)
                      idx
                      rooted.Closed
                      wclose
                      (Ok)
                      0
                      (no-cleanup-report)))))
              (let
                [slice
                  (byte_buf.bytes-slice-view
                    (byte_buf.as-bytes (& stage.inner.state.buffer))
                    0
                    n)]
                [step-err : StageFailureKind
                  (let
                    [wres : rooted.Outcome
                      (match stage.inner.state.fault
                        [(FaultWriteFailure) rooted.WriteFailure]
                        [_
                          (rooted.write-chunk!
                            (&mut
                              (array-ref
                                stage.inner.state.writers.slots
                                stage.inner.state.active-slot))
                            slice
                            n
                            cancel)])]
                    (if (not (rooted.ok? wres))
                      (match wres
                        [(Cancelled) (Cancelled)]
                        [_ (RootedError wres)])
                      (match (sha.update!
                        (&mut stage.inner.state.active-hasher)
                        slice)
                        [(Sha256UpdateOk)
                          (+= stage.inner.state.active-written n)
                          (Ok)]
                        [(Sha256UpdateErr _) (DigestError)])))]
                (unless
                  (failure-ok? step-err)
                  (set! stage.inner.state.failed true)
                  (let
                    [wclose : rooted.Outcome
                      (close-active-writer! (&mut stage.inner.state))]
                    (return
                      (error-report
                        step-err
                        idx
                        rooted.Closed
                        wclose
                        (Ok)
                        0
                        (no-cleanup-report))))))
              (+= total n)])))
      (when
        (and (>= expected-length 0) (< total expected-length))
        (set! stage.inner.state.failed true)
        (let
          [wclose : rooted.Outcome
            (close-active-writer! (&mut stage.inner.state))]
          (return
            (error-report
              (ShortInput)
              idx
              rooted.Closed
              wclose
              (Ok)
              0
              (no-cleanup-report)))))
      (seal-active-writer! (&mut stage.inner.state) cancel))))

;: Populate a declared component by streaming from a private scratch directory
;: and one-component file name through the reusable 64 KiB buffer while hashing.
;: Detects cancellation, short/truncated or grown/replaced scratch input, size
;: overflow, and read/write/mode/flush/close failures without buffering whole files.
(define (import-component-from-scratch!
  [stage : (&mut PopulatingStage)]
  [role : (& str)]
  [scratch : (& rooted.Directory)]
  [scratch-name : (& str)]
  [cancel : (-> bool)]) : StageReport
  (let
    [guard : StageFailureKind (populating-guard (& stage.inner.state))]
    (unless
      (failure-ok? guard)
      (return
        (error-report
          guard
          -1
          rooted.Closed
          rooted.Closed
          (Ok)
          0
          (no-cleanup-report)))))
  (when
    (active-writer-open? (& stage.inner.state))
    (return
      (error-report
        (ActiveWriterOpen)
        -1
        rooted.Closed
        rooted.Closed
        (Ok)
        0
        (no-cleanup-report))))
  (let
    [idx : i64 (plan-find-role (& stage.inner.state.plan) role)]
    (when
      (< idx 0)
      (return
        (error-report
          (UndeclaredRole)
          -1
          rooted.Closed
          rooted.Closed
          (Ok)
          0
          (no-cleanup-report))))
    (let
      [name-check : StageFailureKind (validate-component-name scratch-name)]
      (unless
        (failure-ok? name-check)
        (return
          (error-report
            (match name-check
              [(InvalidComponentUtf8 off) (InvalidComponentUtf8 off)]
              [(ComponentNameTooLong) (ComponentNameTooLong)]
              [_ (InvalidScratchName)])
            idx
            rooted.Closed
            rooted.Closed
            (Ok)
            0
            (no-cleanup-report)))))
    (match (array-ref stage.inner.state.entries idx).state
      [(EntryPending) unit]
      [(EntryWriting)
        (return
          (error-report
            (ComponentAlreadyStarted)
            idx
            rooted.Closed
            rooted.Closed
            (Ok)
            0
            (no-cleanup-report)))]
      [(EntrySealed)
        (return
          (error-report
            (ComponentAlreadyPopulated)
            idx
            rooted.Closed
            rooted.Closed
            (Ok)
            0
            (no-cleanup-report)))]
      [(EntryFailed)
        (return
          (error-report
            (StageFailed)
            idx
            rooted.Closed
            rooted.Closed
            (Ok)
            0
            (no-cleanup-report)))])
    (let
      [read-cancel
        (lambda ([_step : fs.RootedReadStep]) : bool
          (cancel))]
      (with
        ([reader
            (rooted.open-reader scratch scratch-name read-cancel)
            rooted.drop-reader])
        (let
          [rstatus : rooted.Status (rooted.reader-status (& reader))]
          (unless
            (rooted.ok? rstatus.operation)
            (set! stage.inner.state.failed true)
            (return
              (error-report
                (match rstatus.operation
                  [(Cancelled) (Cancelled)]
                  [_ (RootedError rstatus.operation)])
                idx
                rooted.Closed
                rstatus.close
                (Ok)
                0
                (no-cleanup-report)))))
        (let
          [snap-before : rooted.ReaderSnapshot
            (rooted.reader-snapshot (& reader) read-cancel)]
          (unless
            (rooted.ok? snap-before.result)
            (set! stage.inner.state.failed true)
            (let
              [rclose : rooted.Outcome (rooted.close-reader! (&mut reader))]
              (return
                (error-report
                  (match snap-before.result
                    [(Cancelled) (Cancelled)]
                    [_ (RootedError snap-before.result)])
                  idx
                  rooted.Closed
                  rclose
                  (Ok)
                  0
                  (no-cleanup-report)))))
          (let
            [expected-len : i64 snap-before.length]
            (when
              (or
                (< expected-len 0)
                (> expected-len stage.inner.state.max-component-bytes))
              (set! stage.inner.state.failed true)
              (let
                [rclose : rooted.Outcome (rooted.close-reader! (&mut reader))]
                (return
                  (error-report
                    (SizeOverflow)
                    idx
                    rooted.Closed
                    rclose
                    (Ok)
                    0
                    (no-cleanup-report)))))
            (let
              [opened : StageReport (open-component-writer! stage role cancel)]
              (unless
                (report-ok? (& opened))
                (let
                  [rclose : rooted.Outcome (rooted.close-reader! (&mut reader))]
                  (return
                    (error-report
                      opened.primary
                      idx
                      opened.flush
                      (if (outcome-ok-or-closed? opened.close)
                        rclose
                        opened.close)
                      (Ok)
                      0
                      (no-cleanup-report))))))
            (let
              [buf-cap : i64 (byte_buf.len (& stage.inner.state.buffer))]
              [total : i64 0]
              [loop-err : StageFailureKind (Ok)]
              (while true
                (when (cancel) (set! loop-err (Cancelled)) (break))
                (match (rooted.read-into!
                  (&mut reader)
                  (byte_buf.as-mut-bytes (&mut stage.inner.state.buffer))
                  buf-cap
                  read-cancel)
                  [(Err outcome)
                    (set!
                      loop-err
                      (match outcome
                        [(Cancelled) (Cancelled)]
                        [_ (RootedError outcome)]))
                    (break)]
                  [(Ok 0) (break)]
                  [(Ok n)
                    (when
                      (or (< n 0) (> n buf-cap))
                      (set! loop-err (ZeroProgress))
                      (break))
                    (when
                      (< (- stage.inner.state.max-component-bytes total) n)
                      (set! loop-err (SizeOverflow))
                      (break))
                    (when
                      (> (+ total n) expected-len)
                      (set! loop-err (InputChanged))
                      (break))
                    (let
                      [slice
                        (byte_buf.bytes-slice-view
                          (byte_buf.as-bytes (& stage.inner.state.buffer))
                          0
                          n)]
                      [step-err : StageFailureKind
                        (let
                          [wres : rooted.Outcome
                            (match stage.inner.state.fault
                              [(FaultWriteFailure) rooted.WriteFailure]
                              [_
                                (rooted.write-chunk!
                                  (&mut
                                    (array-ref
                                      stage.inner.state.writers.slots
                                      stage.inner.state.active-slot))
                                  slice
                                  n
                                  cancel)])]
                          (if (not (rooted.ok? wres))
                            (match wres
                              [(Cancelled) (Cancelled)]
                              [_ (RootedError wres)])
                            (match (sha.update!
                              (&mut stage.inner.state.active-hasher)
                              slice)
                              [(Sha256UpdateOk)
                                (+= stage.inner.state.active-written n)
                                (Ok)]
                              [(Sha256UpdateErr _) (DigestError)])))]
                      (unless
                        (failure-ok? step-err)
                        (set! loop-err step-err)
                        (break)))
                    (+= total n)]))
              (when
                (and (failure-ok? loop-err) (< total expected-len))
                (set! loop-err (ShortInput)))
              ;; Verify the scratch handle and scratch entry did not change mid-import.
              (when
                (failure-ok? loop-err)
                (let
                  [snap-after : rooted.ReaderSnapshot
                    (rooted.reader-snapshot (& reader) read-cancel)]
                  (cond
                    [(not (rooted.ok? snap-after.result))
                      (set!
                        loop-err
                        (match snap-after.result
                          [(Cancelled) (Cancelled)]
                          [_ (RootedError snap-after.result)]))]
                    [(or
                        (not
                          (rooted.same-file-identity?
                            (& snap-before)
                            (& snap-after)))
                        (!= snap-after.length expected-len)
                        (!= snap-after.links snap-before.links))
                      (set! loop-err (InputChanged))]
                    [else unit])))
              (let
                [obs-close : rooted.Outcome rooted.Closed]
                (when
                  (failure-ok? loop-err)
                  (with
                    ([obs
                        (rooted.open-reader scratch scratch-name read-cancel)
                        rooted.drop-reader])
                    (let
                      [ostatus : rooted.Status (rooted.reader-status (& obs))]
                      (if (not (rooted.ok? ostatus.operation))
                        (begin
                          (set!
                            loop-err
                            (match ostatus.operation
                              [(Cancelled) (Cancelled)]
                              [_ (InputChanged)]))
                          (set! obs-close ostatus.close))
                        (let
                          [snap-obs : rooted.ReaderSnapshot
                            (rooted.reader-snapshot (& obs) read-cancel)]
                          (set! obs-close (rooted.close-reader! (&mut obs)))
                          (cond
                            [(not (rooted.ok? snap-obs.result))
                              (set!
                                loop-err
                                (match snap-obs.result
                                  [(Cancelled) (Cancelled)]
                                  [_ (InputChanged)]))]
                            [(or
                                (not
                                  (rooted.same-file-identity?
                                    (& snap-before)
                                    (& snap-obs)))
                                (!= snap-obs.length expected-len))
                              (set! loop-err (InputChanged))]
                            [else unit]))))))
                (let
                  [rclose : rooted.Outcome (rooted.close-reader! (&mut reader))]
                  (if (and
                    (failure-ok? loop-err)
                    (rooted.ok? rclose)
                    (outcome-ok-or-closed? obs-close))
                    (seal-active-writer! (&mut stage.inner.state) cancel)
                    (begin
                      (set! stage.inner.state.failed true)
                      (let
                        [wclose : rooted.Outcome
                          (close-active-writer! (&mut stage.inner.state))]
                        [first-close : rooted.Outcome
                          (cond
                            [(not (rooted.ok? wclose)) wclose]
                            [(not (rooted.ok? rclose)) rclose]
                            [(not (outcome-ok-or-closed? obs-close)) obs-close]
                            [else rooted.Ok])]
                        [primary : StageFailureKind
                          (if (failure-ok? loop-err)
                            (RootedError first-close)
                            loop-err)]
                        (error-report
                          primary
                          idx
                          rooted.Closed
                          first-close
                          (Ok)
                          0
                          (no-cleanup-report))))))))))))))

;: Explicitly abort a populating stage and return the exact private cleanup report.
(define (abort-populating! [stage : PopulatingStage]) : CleanupReport
  (let
    [inner : StageInner stage.inner]
    [report : CleanupReport (cleanup-inner! (&mut inner))]
    (drop-stage-inner inner)
    report))

;: Phase 2 -> Phase 3: consume `PopulatingStage`, seal any still-open active
;: component writer, confirm all planned components are sealed and stage
;: identity holds, and return `SealedStage`.
(define (seal-stage [stage : PopulatingStage] [cancel : (-> bool)]) : SealStageResult
  (let
    [inner : StageInner stage.inner]
    [guard : StageFailureKind (populating-guard (& inner.state))]
    (unless
      (failure-ok? guard)
      (let
        [clean : CleanupReport (cleanup-inner! (&mut inner))]
        (drop-stage-inner inner)
        (return
          (SealStageErr
            (error-report guard -1 rooted.Closed rooted.Closed (Ok) 0 clean)))))
    (when
      (cancel)
      (let
        [clean : CleanupReport (cleanup-inner! (&mut inner))]
        (drop-stage-inner inner)
        (return
          (SealStageErr
            (error-report
              (Cancelled)
              -1
              rooted.Closed
              rooted.Closed
              (Ok)
              0
              clean)))))
    (when
      (active-writer-open? (& inner.state))
      (let
        [sealed : StageReport (seal-active-writer! (&mut inner.state) cancel)]
        (unless
          (report-ok? (& sealed))
          (let
            [clean : CleanupReport (cleanup-inner! (&mut inner))]
            (drop-stage-inner inner)
            (return
              (SealStageErr
                (error-report
                  sealed.primary
                  sealed.component-index
                  sealed.flush
                  sealed.close
                  (Ok)
                  0
                  clean)))))))
    (let
      [n : i64 (array-length inner.state.entries)]
      (for [i (iterator.range 0 n)]
        (let
          [entry (& (array-ref inner.state.entries i))]
          (unless
            (and
              entry.has-digest
              (match entry.state
                [(EntrySealed) true]
                [_ false]))
            (let
              [clean : CleanupReport (cleanup-inner! (&mut inner))]
              (drop-stage-inner inner)
              (return
                (SealStageErr
                  (error-report
                    (MissingComponent)
                    i
                    rooted.Closed
                    rooted.Closed
                    (Ok)
                    0
                    clean))))))))
    (let
      [id-status : rooted.Status
        (rooted.directory-at
          (state-parent (& inner.state))
          (& inner.state.stage-name)
          (state-stage (& inner.state)))]
      (unless
        (and (rooted.ok? id-status.operation) (rooted.ok? id-status.close))
        (let
          [primary : StageFailureKind
            (if (rooted.ok? id-status.operation)
              (RootedError id-status.close)
              (RootedError id-status.operation))]
          [clean : CleanupReport (cleanup-inner! (&mut inner))]
          (drop-stage-inner inner)
          (return
            (SealStageErr
              (error-report
                primary
                -1
                rooted.Closed
                id-status.close
                (Ok)
                0
                clean))))))
    (set! inner.state.phase (PhaseSealed))
    (SealStageOk (SealedStage inner))))

;: Borrow the unique one-component stage name of a sealed stage.
(define (sealed-stage-name [stage : (& s SealedStage)]) : (& s str)
  (& stage.inner.state.stage-name))

;: Explicitly abort a sealed stage and return the exact private cleanup report.
(define (abort-sealed! [stage : SealedStage]) : CleanupReport
  (let
    [inner : StageInner stage.inner]
    [report : CleanupReport (cleanup-inner! (&mut inner))]
    (drop-stage-inner inner)
    report))

(define (expected-linux-permissions [mode : rooted.FileMode]) : i64
  (match mode
    [(RegularFile) 420]
    [(ExecutableFile) 493]
    [(PrivateFile) 384]))

(define (snapshot-matches-spec?
  [snap : (& rooted.ReaderSnapshot)]
  [expected-length : i64]
  [_mode : rooted.FileMode]) : StageFailureKind
  (let
    [res : rooted.Outcome (copy-outcome (& snap.result))]
    (cond
      [(not (rooted.ok? res))
        (match res
          [(Cancelled) (Cancelled)]
          [_ (RootedError res)])]
      [(!= snap.length expected-length) (LengthMismatch)]
      [(!= snap.links (cast 1 : u64)) (LinkCountMismatch)]
      [else
        (cfg
          windows
          (Ok)
          (let
            [want-perm : i64 (expected-linux-permissions _mode)]
            [want-exec : bool
              (match _mode
                [(ExecutableFile) true]
                [_ false])]
            (if (and
              (= snap.permissions want-perm)
              (= snap.executable want-exec))
              (Ok)
              (ModeMismatch))))])))

;: Phase 3 -> Phase 4: consume `SealedStage`, independently reopen every
;: component via `rooted.open-reader`, verify `ReaderSnapshot` metadata,
;: stream-rehash through the reusable 64 KiB buffer proving exact length + EOF
;: with positive read, compare the 32-byte `Sha256Digest`, rewind to 0, invoke
;: the caller structural verifier with exact role/context binding, rewind again,
;: re-check snapshot identity, and retain verified readers + snapshots +
;: canonical bindings + parent/stage directories in `VerifiedStage`.
(define (verify-stage
  [stage : SealedStage]
  [verify : (-> (& vi VerifierInput) (&mut rd rooted.Reader) VerifierDecision)]
  [cancel : (-> bool)]) : VerifyStageResult
  (let
    [inner : StageInner stage.inner]
    (when
      (or
        inner.state.closed
        inner.state.failed
        (match inner.state.phase
          [(PhaseSealed) false]
          [_ true]))
      (let
        [why : StageFailureKind
          (cond
            [inner.state.closed (StageClosed)]
            [inner.state.failed (StageFailed)]
            [else (WrongPhase)])]
        [clean : CleanupReport (cleanup-inner! (&mut inner))]
        (drop-stage-inner inner)
        (return
          (VerifyStageErr
            (error-report why -1 rooted.Closed rooted.Closed why 0 clean)))))
    (when
      (cancel)
      (let
        [clean : CleanupReport (cleanup-inner! (&mut inner))]
        (drop-stage-inner inner)
        (return
          (VerifyStageErr
            (error-report
              (Cancelled)
              -1
              rooted.Closed
              rooted.Closed
              (Cancelled)
              0
              clean)))))
    (let
      [id-status : rooted.Status
        (rooted.directory-at
          (state-parent (& inner.state))
          (& inner.state.stage-name)
          (state-stage (& inner.state)))]
      (unless
        (and (rooted.ok? id-status.operation) (rooted.ok? id-status.close))
        (let
          [primary : StageFailureKind
            (if (rooted.ok? id-status.operation)
              (RootedError id-status.close)
              (RootedError id-status.operation))]
          [clean : CleanupReport (cleanup-inner! (&mut inner))]
          (drop-stage-inner inner)
          (return
            (VerifyStageErr
              (error-report
                primary
                -1
                rooted.Closed
                id-status.close
                primary
                0
                clean))))))
    (let
      [n : i64 (array-length inner.state.plan.specs)]
      [buf-cap : i64 (byte_buf.len (& inner.state.buffer))]
      [read-cancel
        (lambda ([_step : fs.RootedReadStep]) : bool
          (cancel))]
      (for [i (iterator.range 0 n)]
        (when
          (cancel)
          (let
            [clean : CleanupReport (cleanup-inner! (&mut inner))]
            (drop-stage-inner inner)
            (return
              (VerifyStageErr
                (error-report
                  (Cancelled)
                  i
                  rooted.Closed
                  rooted.Closed
                  (Cancelled)
                  0
                  clean)))))
        (let
          [spec : ComponentSpec
            (copy-spec (& (array-ref inner.state.plan.specs i)))]
          [expected-len : i64 (array-ref inner.state.entries i).length]
          [expected-digest : sha.Sha256Digest
            (sha.Sha256Digest
              (sha.digest-bytes (& (array-ref inner.state.entries i).digest)))]
          [reader : rooted.Reader
            (rooted.open-reader
              (state-stage (& inner.state))
              (& spec.name)
              read-cancel)]
          [rstatus : rooted.Status (rooted.reader-status (& reader))]
          (when
            (match inner.state.fault
              [(FaultReopenFailure) true]
              [_ false])
            (let
              [rclose : rooted.Outcome (rooted.close-reader! (&mut reader))]
              [clean : CleanupReport (cleanup-inner! (&mut inner))]
              (rooted.drop-reader reader)
              (drop-stage-inner inner)
              (return
                (VerifyStageErr
                  (error-report
                    (RootedError rooted.IoFailure)
                    i
                    rooted.Closed
                    rclose
                    (RootedError rooted.IoFailure)
                    0
                    clean)))))
          (unless
            (rooted.ok? rstatus.operation)
            (let
              [rclose : rooted.Outcome
                (match rstatus.close
                  [(Closed) (rooted.close-reader! (&mut reader))]
                  [_ rstatus.close])]
              [why : StageFailureKind
                (match rstatus.operation
                  [(Cancelled) (Cancelled)]
                  [_ (RootedError rstatus.operation)])]
              [clean : CleanupReport (cleanup-inner! (&mut inner))]
              (rooted.drop-reader reader)
              (drop-stage-inner inner)
              (return
                (VerifyStageErr
                  (error-report why i rooted.Closed rclose why 0 clean)))))
          (let
            [snap1 : rooted.ReaderSnapshot
              (rooted.reader-snapshot (& reader) read-cancel)]
            [snap1-err : StageFailureKind
              (snapshot-matches-spec? (& snap1) expected-len spec.mode)]
            (unless
              (failure-ok? snap1-err)
              (let
                [rclose : rooted.Outcome (rooted.close-reader! (&mut reader))]
                [clean : CleanupReport (cleanup-inner! (&mut inner))]
                (rooted.drop-reader reader)
                (drop-stage-inner inner)
                (return
                  (VerifyStageErr
                    (error-report
                      snap1-err
                      i
                      rooted.Closed
                      rclose
                      snap1-err
                      0
                      clean)))))
            ;; Stream-rehash through the reusable 64 KiB buffer proving exact
            ;; byte count and EOF with positive read requests.
            (let
              [rehash : sha.Sha256State (sha.new)]
              [seen : i64 0]
              [v-err : StageFailureKind (Ok)]
              (while true
                (when (cancel) (set! v-err (Cancelled)) (break))
                (match (rooted.read-into!
                  (&mut reader)
                  (byte_buf.as-mut-bytes (&mut inner.state.buffer))
                  buf-cap
                  read-cancel)
                  [(Err outcome)
                    (set!
                      v-err
                      (match outcome
                        [(Cancelled) (Cancelled)]
                        [_ (RootedError outcome)]))
                    (break)]
                  [(Ok 0) (break)]
                  [(Ok count)
                    (when
                      (or (< count 0) (> count buf-cap))
                      (set! v-err (ZeroProgress))
                      (break))
                    (when
                      (or
                        (< (- expected-len seen) count)
                        (> (+ seen count) expected-len))
                      (set! v-err (LengthMismatch))
                      (break))
                    (let
                      [slice
                        (byte_buf.bytes-slice-view
                          (byte_buf.as-bytes (& inner.state.buffer))
                          0
                          count)]
                      (match (sha.update! (&mut rehash) slice)
                        [(Sha256UpdateOk) (+= seen count)]
                        [(Sha256UpdateErr _)
                          (set! v-err (DigestError))
                          (break)]))]))
              (when
                (and (failure-ok? v-err) (!= seen expected-len))
                (set! v-err (LengthMismatch)))
              (when
                (failure-ok? v-err)
                (match (sha.finalize! (&mut rehash))
                  [(Sha256FinalizeOk actual)
                    (unless
                      (sha.digest-eq? (& actual) (& expected-digest))
                      (set! v-err (DigestMismatch)))]
                  [(Sha256FinalizeErr _) (set! v-err (DigestError))]))
              (unless
                (failure-ok? v-err)
                (let
                  [rclose : rooted.Outcome (rooted.close-reader! (&mut reader))]
                  [clean : CleanupReport (cleanup-inner! (&mut inner))]
                  (rooted.drop-reader reader)
                  (drop-stage-inner inner)
                  (return
                    (VerifyStageErr
                      (error-report v-err i rooted.Closed rclose v-err 0 clean)))))
              ;; Rewind to offset 0 before invoking caller structural verifier.
              (let
                [rw1 : rooted.Outcome
                  (match inner.state.fault
                    [(FaultRewindFailure) rooted.IoFailure]
                    [_ (rooted.rewind-reader! (&mut reader) read-cancel)])]
                (unless
                  (rooted.ok? rw1)
                  (let
                    [why : StageFailureKind
                      (match rw1
                        [(Cancelled) (Cancelled)]
                        [_ (RootedError rw1)])]
                    [rclose : rooted.Outcome
                      (rooted.close-reader! (&mut reader))]
                    [clean : CleanupReport (cleanup-inner! (&mut inner))]
                    (rooted.drop-reader reader)
                    (drop-stage-inner inner)
                    (return
                      (VerifyStageErr
                        (error-report why i rooted.Closed rclose why 0 clean))))))
              (let
                [vinput : VerifierInput
                  (VerifierInput
                    (string.copy (& spec.role))
                    (string.copy (& spec.name))
                    expected-len
                    expected-digest
                    spec.mode
                    spec.verifier-context)]
                [decision : VerifierDecision (verify (& vinput) (&mut reader))]
                (match decision
                  [(VerifierReject code)
                    (let
                      [rclose : rooted.Outcome
                        (rooted.close-reader! (&mut reader))]
                      [clean : CleanupReport (cleanup-inner! (&mut inner))]
                      (rooted.drop-reader reader)
                      (drop-stage-inner inner)
                      (return
                        (VerifyStageErr
                          (error-report
                            (VerifierRejected code)
                            i
                            rooted.Closed
                            rclose
                            (VerifierRejected code)
                            code
                            clean))))]
                  [(VerifierAccept tag)
                    ;; Rewind again so the retained verified reader starts at 0.
                    (let
                      [rw2 : rooted.Outcome
                        (rooted.rewind-reader! (&mut reader) read-cancel)]
                      (unless
                        (rooted.ok? rw2)
                        (let
                          [why : StageFailureKind
                            (match rw2
                              [(Cancelled) (Cancelled)]
                              [_ (RootedError rw2)])]
                          [rclose : rooted.Outcome
                            (rooted.close-reader! (&mut reader))]
                          [clean : CleanupReport (cleanup-inner! (&mut inner))]
                          (rooted.drop-reader reader)
                          (drop-stage-inner inner)
                          (return
                            (VerifyStageErr
                              (error-report
                                why
                                i
                                rooted.Closed
                                rclose
                                why
                                0
                                clean))))))
                    (let
                      [snap2 : rooted.ReaderSnapshot
                        (rooted.reader-snapshot (& reader) read-cancel)]
                      [snap2-err : StageFailureKind
                        (snapshot-matches-spec?
                          (& snap2)
                          expected-len
                          spec.mode)]
                      (unless
                        (and
                          (failure-ok? snap2-err)
                          (rooted.same-file-identity? (& snap1) (& snap2)))
                        (let
                          [why : StageFailureKind
                            (if (failure-ok? snap2-err)
                              (InputChanged)
                              snap2-err)]
                          [rclose : rooted.Outcome
                            (rooted.close-reader! (&mut reader))]
                          [clean : CleanupReport (cleanup-inner! (&mut inner))]
                          (rooted.drop-reader reader)
                          (drop-stage-inner inner)
                          (return
                            (VerifyStageErr
                              (error-report
                                why
                                i
                                rooted.Closed
                                rclose
                                why
                                0
                                clean)))))
                      (__tl_array-push! inner.state.readers.slots reader)
                      (__tl_array-push! inner.state.readers.live true)
                      (__tl_array-push! inner.state.snapshots snap2)
                      (__tl_array-push!
                        inner.state.bindings
                        (ComponentBinding
                          (string.copy (& spec.role))
                          (string.copy (& spec.name))
                          expected-len
                          expected-digest
                          spec.mode
                          tag)))])))))))
    (let
      [id-after : rooted.Status
        (rooted.directory-at
          (state-parent (& inner.state))
          (& inner.state.stage-name)
          (state-stage (& inner.state)))]
      (unless
        (and (rooted.ok? id-after.operation) (rooted.ok? id-after.close))
        (let
          [primary : StageFailureKind
            (if (rooted.ok? id-after.operation)
              (RootedError id-after.close)
              (RootedError id-after.operation))]
          [clean : CleanupReport (cleanup-inner! (&mut inner))]
          (drop-stage-inner inner)
          (return
            (VerifyStageErr
              (error-report
                primary
                -1
                rooted.Closed
                id-after.close
                primary
                0
                clean))))))
    (set! inner.state.phase (PhaseVerified))
    (VerifyStageOk (VerifiedStage inner))))

;: Number of verified components retained in `VerifiedStage`.
(define (verified-component-count [verified : (& VerifiedStage)]) : i64
  (array-length verified.inner.state.bindings))

;: Borrow the `index`th canonical `ComponentBinding` (no paths or OS identities).
(define (verified-binding-at [verified : (& v VerifiedStage)] [index : i64]) : (&
    v
    ComponentBinding)
  (& (array-ref verified.inner.state.bindings index)))

;: Borrow the `index`th `ReaderSnapshot` (kept separate from canonical bindings).
(define (verified-snapshot-at [verified : (& v VerifiedStage)] [index : i64]) : (&
    v
    rooted.ReaderSnapshot)
  (& (array-ref verified.inner.state.snapshots index)))

;: Borrow the unique one-component private stage directory name.
(define (verified-stage-name [verified : (& v VerifiedStage)]) : (& v str)
  (& verified.inner.state.stage-name))

;: Borrow the retained output parent directory handle (for cutover in #7615).
(define (verified-parent-directory [verified : (& v VerifiedStage)]) : (&
    v
    rooted.Directory)
  (state-parent (& verified.inner.state)))

;: Borrow the retained private stage directory handle (for cutover in #7615).
(define (verified-stage-directory [verified : (& v VerifiedStage)]) : (&
    v
    rooted.Directory)
  (state-stage (& verified.inner.state)))

;: Check whether `stage-name` under the retained parent still names `stage`.
(define (verified-stage-identity [verified : (& VerifiedStage)]) : rooted.Status
  (if verified.inner.state.closed
    (rooted.Status rooted.Closed rooted.Closed)
    (rooted.directory-at
      (state-parent (& verified.inner.state))
      (& verified.inner.state.stage-name)
      (state-stage (& verified.inner.state)))))

;: Read directly from the `index`th retained verified reader.
(define (verified-read-into!
  [verified : (&mut VerifiedStage)]
  [index : i64]
  [storage : (&mut bytes)]
  [count : i64]
  [cancel : (-> fs.RootedReadStep bool)]) : rooted.ReadResult
  (when
    (or
      verified.inner.state.closed
      (< index 0)
      (>= index (array-length verified.inner.state.readers.live))
      (not (array-ref verified.inner.state.readers.live index)))
    (return (Err rooted.Closed)))
  (rooted.read-into!
    (&mut (array-ref verified.inner.state.readers.slots index))
    storage
    count
    cancel))

;: Rewind the `index`th retained verified reader back to byte offset zero.
(define (verified-rewind-reader!
  [verified : (&mut VerifiedStage)]
  [index : i64]
  [cancel : (-> fs.RootedReadStep bool)]) : rooted.Outcome
  (when
    (or
      verified.inner.state.closed
      (< index 0)
      (>= index (array-length verified.inner.state.readers.live))
      (not (array-ref verified.inner.state.readers.live index)))
    (return rooted.Closed))
  (rooted.rewind-reader!
    (&mut (array-ref verified.inner.state.readers.slots index))
    cancel))

(define (mode-code [mode : rooted.FileMode]) : String
  (match mode
    [(RegularFile) "0644"]
    [(ExecutableFile) "0755"]
    [(PrivateFile) "0600"]))

;: Compute a deterministic, unambiguously framed SHA-256 over the canonical
;: bindings alone (component count, length-prefixed role and one-component
;: name, exact length, 32-byte digest, mode intent, verifier tag).
;: Independent of parent directory path, stage name, and OS device/inode IDs.
(define (canonical-bindings-digest [verified : (& VerifiedStage)]) : sha.Sha256FinalizeResult
  (let
    [state : sha.Sha256State (sha.new)]
    [n : i64 (array-length verified.inner.state.bindings)]
    [header : String (cat.str-cat (string.int->string n) "\n")]
    (match (sha.update! (&mut state) (byte_buf.str-as-bytes (& header)))
      [(Sha256UpdateOk) unit]
      [(Sha256UpdateErr err) (return (Sha256FinalizeErr err))])
    (for [i (iterator.range 0 n)]
      (let
        [b (& (array-ref verified.inner.state.bindings i))]
        [line : String
          (cat.str-cat
            (string.int->string (string.string-length (& b.role)))
            ":"
            (string.copy (& b.role))
            "\n"
            (string.int->string (string.string-length (& b.name)))
            ":"
            (string.copy (& b.name))
            "\n"
            (string.int->string b.length)
            "\n"
            (sha.to-hex (& b.digest))
            "\n"
            (mode-code (copy-mode (& b.mode)))
            "\n"
            (string.int->string b.verifier-tag)
            "\n")]
        (match (sha.update! (&mut state) (byte_buf.str-as-bytes (& line)))
          [(Sha256UpdateOk) unit]
          [(Sha256UpdateErr err) (return (Sha256FinalizeErr err))])))
    (sha.finalize! (&mut state))))

;: Explicitly abort a verified stage, closing every retained reader and
;: performing exact private cleanup.
(define (abort-verified! [verified : VerifiedStage]) : CleanupReport
  (let
    [inner : StageInner verified.inner]
    [report : CleanupReport (cleanup-inner! (&mut inner))]
    (drop-stage-inner inner)
    report))

;: Deterministic boundary fault-injection selector for single-primary cutover.
;: Production callers always use `CommitFaultNone`.
(defenum CommitFault
  (CommitFaultNone)
  (CommitFaultUnsupportedVolume)
  (CommitFaultUnsupportedNamespace)
  (CommitFaultRenameCrossDevice)
  (CommitFaultRenamePermissionDenied)
  (CommitFaultRenameSharingViolation)
  (CommitFaultRenameIoFailure)
  (CommitFaultRenameCloseFailure)
  (CommitFaultSelectedSnapshotFailure)
  (CommitFaultSelectedRewindFailure)
  (CommitFaultSelectedReadFailure)
  (CommitFaultSelectedDigestMismatch)
  (CommitFaultCurrentReopenFailure)
  (CommitFaultCurrentSnapshotFailure)
  (CommitFaultCurrentReadFailure)
  (CommitFaultCurrentDigestMismatch)
  (CommitFaultCurrentVerifierReject)
  (CommitFaultCurrentCloseFailure)
  (CommitFaultParentFlushFailure)
  (CommitFaultParentFlushUnsupported)
  (CommitFaultCleanupRmdirFailure)
  (CommitFaultCleanupCloseFailure))

;: High-level disposition of one single-primary atomic cutover.
;: Every `Committed*` variant means the native replace succeeded and the
;: destination was never rolled back or deleted afterward.
;: Last-completed-cutover wins across concurrent writers: equal writers
;: converge to `CommittedCurrent`, while a different complete verified later
;: winner classifies as `CommittedThenSuperseded`.
(defenum CommitStatus
  (CommitInvalidStage)
  (CommitPreFailure)
  (CommittedCurrent)
  (CommittedThenSuperseded)
  (CommittedDurabilityFailed)
  (CommittedSelectedVerifyFailed)
  (CommittedCurrentVerifyFailed))

;: Single-primary cutover request.
(defstruct CommitRequest
  (primary-role String)
  (final-name String)
  (durability Durability)
  (fault CommitFault))

;: Observed state of the current destination name after cutover.
(defstruct ObservedArtifact
  (present bool)
  (same-physical-identity bool)
  (equal-binding bool)
  (length i64)
  (digest sha.Sha256Digest)
  (mode rooted.FileMode)
  (verifier-tag i64))

;: Stable machine-readable report for one single-primary cutover.
;: Preserves cutover, rename close, selected-handle verification, current-name
;: verification, durability flush, and private cleanup outcomes independently.
(defstruct CommitReport
  (status CommitStatus)
  (committed bool)
  (superseded bool)
  (primary StageFailureKind)
  (rename-operation rooted.Outcome)
  (rename-close rooted.Outcome)
  (selected-verify StageFailureKind)
  (current-verify StageFailureKind)
  (current-close rooted.Outcome)
  (current-verifier-code i64)
  (durability-requested Durability)
  (durability-outcome rooted.Outcome)
  (committed-binding ComponentBinding)
  (observed-current ObservedArtifact)
  (cleanup CleanupReport))

;: Production single-primary cutover request with no injected fault.
(define (default-commit-request
  [primary-role : (& str)]
  [final-name : (& str)]
  [durability : Durability]) : CommitRequest
  (CommitRequest
    (string.copy primary-role)
    (string.copy final-name)
    durability
    (CommitFaultNone)))

;: True whenever the native replace linearization point succeeded.
(define (commit-committed? [report : (& CommitReport)]) : bool
  report.committed)

;: True when the cutover succeeded and the current destination matches the
;: committed artifact (same physical object or equal-binding convergence).
(define (commit-current? [report : (& CommitReport)]) : bool
  (match report.status
    [(CommittedCurrent) true]
    [_ false]))

;: True when the cutover succeeded and a different complete verified writer
;: superseded the final destination afterward.
(define (commit-superseded? [report : (& CommitReport)]) : bool
  (match report.status
    [(CommittedThenSuperseded) true]
    [_ false]))

;: True when cutover committed cleanly as current or superseded with requested
;: durability satisfied and no secondary close or cleanup failures.
(define (commit-fully-clean? [report : (& CommitReport)]) : bool
  (and
    report.committed
    (or (commit-current? report) (commit-superseded? report))
    (outcome-ref-ok-or-closed? (& report.rename-close))
    (outcome-ref-ok-or-closed? (& report.current-close))
    (outcome-ref-ok-or-closed? (& report.durability-outcome))
    (cleanup-ok? (& report.cleanup))))

(define (namespace-durability? [durability : (& Durability)]) : bool
  (match durability
    [(Namespace) true]
    [_ false]))

(define (copy-binding [binding : (& ComponentBinding)]) : ComponentBinding
  (ComponentBinding
    (string.copy (& binding.role))
    (string.copy (& binding.name))
    binding.length
    (sha.Sha256Digest (sha.digest-bytes (& binding.digest)))
    (copy-mode (& binding.mode))
    binding.verifier-tag))

(define (empty-binding) : ComponentBinding
  (ComponentBinding "" "" 0 (zero-digest) rooted.RegularFile 0))

(define (empty-observed-artifact) : ObservedArtifact
  (ObservedArtifact false false false 0 (zero-digest) rooted.RegularFile 0))

(define (mode-from-linux-permissions [perms : i64] [fallback : rooted.FileMode]) : rooted.FileMode
  (cond
    [(= perms 493) rooted.ExecutableFile]
    [(= perms 420) rooted.RegularFile]
    [(= perms 384) rooted.PrivateFile]
    [else fallback]))

(define (merge-cleanup-readers-close
  [clean : CleanupReport]
  [reader-close : rooted.Outcome]) : CleanupReport
  (let
    [merged : rooted.Outcome
      (cond
        [(not (outcome-ok-or-closed? clean.readers-close)) clean.readers-close]
        [(not (outcome-ok-or-closed? reader-close)) reader-close]
        [(rooted.ok? reader-close) rooted.Ok]
        [else clean.readers-close])]
    (CleanupReport
      clean.attempted
      clean.writer-close
      merged
      clean.stage-identity
      clean.stage-identity-close
      clean.unlink-components
      clean.unlink-components-close
      clean.remove-stage
      clean.remove-stage-close
      clean.stage-close
      clean.parent-close)))

(define (pre-cutover-report
  [status : CommitStatus]
  [primary : StageFailureKind]
  [rename-op : rooted.Outcome]
  [rename-close : rooted.Outcome]
  [durability : Durability]
  [binding : ComponentBinding]
  [clean : CleanupReport]) : CommitReport
  (CommitReport
    status
    false
    false
    primary
    rename-op
    rename-close
    (Ok)
    (Ok)
    rooted.Closed
    0
    durability
    rooted.Closed
    binding
    (empty-observed-artifact)
    clean))

(define (stream-rehash-reader!
  [reader : (&mut rooted.Reader)]
  [buffer : (&mut byte_buf.ByteBuf)]
  [expected-len : i64]
  [max-len : i64]
  [cancel : (-> bool)]
  [fault-read : bool]) : (Tuple StageFailureKind i64 sha.Sha256Digest)
  (let
    [buf-cap : i64 (byte_buf.len buffer)]
    [read-cancel
      (lambda ([_step : fs.RootedReadStep]) : bool
        (cancel))]
    [hasher : sha.Sha256State (sha.new)]
    [seen : i64 0]
    [err : StageFailureKind (Ok)]
    (when
      fault-read
      (return (tuple (RootedError rooted.IoFailure) 0 (zero-digest))))
    (while true
      (when (cancel) (set! err (Cancelled)) (break))
      (match (rooted.read-into!
        reader
        (byte_buf.as-mut-bytes buffer)
        buf-cap
        read-cancel)
        [(Err outcome)
          (set!
            err
            (match outcome
              [(Cancelled) (Cancelled)]
              [_ (RootedError outcome)]))
          (break)]
        [(Ok 0) (break)]
        [(Ok count)
          (when
            (or (< count 0) (> count buf-cap))
            (set! err (ZeroProgress))
            (break))
          (when (< (- max-len seen) count) (set! err (SizeOverflow)) (break))
          (when
            (and
              (>= expected-len 0)
              (or
                (< (- expected-len seen) count)
                (> (+ seen count) expected-len)))
            (set! err (LengthMismatch))
            (break))
          (let
            [slice
              (byte_buf.bytes-slice-view (byte_buf.as-bytes buffer) 0 count)]
            (match (sha.update! (&mut hasher) slice)
              [(Sha256UpdateOk) (+= seen count)]
              [(Sha256UpdateErr _)
                (set! err (DigestError))
                (break)]))]))
    (when
      (and (failure-ok? err) (>= expected-len 0) (!= seen expected-len))
      (set! err (LengthMismatch)))
    (unless (failure-ok? err) (return (tuple err seen (zero-digest))))
    (match (sha.finalize! (&mut hasher))
      [(Sha256FinalizeOk digest) (tuple (Ok) seen digest)]
      [(Sha256FinalizeErr _) (tuple (DigestError) seen (zero-digest))])))

(define (flip-first-digest-byte [digest : (& sha.Sha256Digest)]) : sha.Sha256Digest
  (let
    [raw : (Array u8 32) (sha.digest-bytes digest)]
    (set! (array-ref raw 0) (bit-xor (array-ref raw 0) (cast 255 : u8)))
    (sha.Sha256Digest raw)))

(define (selected-snapshot-matches?
  [snap-pre : (& rooted.ReaderSnapshot)]
  [snap-post : (& rooted.ReaderSnapshot)]
  [expected-length : i64]
  [_mode : rooted.FileMode]) : StageFailureKind
  (let
    [res : rooted.Outcome (copy-outcome (& snap-post.result))]
    (cond
      [(not (rooted.ok? res))
        (match res
          [(Cancelled) (Cancelled)]
          [_ (RootedError res)])]
      [(not (rooted.same-file-identity? snap-pre snap-post))
        (SelectedIdentityMismatch)]
      [(!= snap-post.length expected-length) (LengthMismatch)]
      [else
        (cfg
          windows
          (Ok)
          (let
            [want-perm : i64 (expected-linux-permissions _mode)]
            [want-exec : bool
              (match _mode
                [(ExecutableFile) true]
                [_ false])]
            (if (and
              (= snap-post.permissions want-perm)
              (= snap-post.executable want-exec))
              (Ok)
              (ModeMismatch))))])))

;: Consume one verified single-primary stage and atomically replace `final-name`
;: under the retained output parent directory.
;:
;: Policy: last completed atomic cutover wins across concurrent writers.
;: - Every pre-cutover failure leaves the prior destination authoritative and
;:   runs exact private cleanup.
;: - The native `rooted.replace-entry!` call is the cutover linearization point.
;:   Cancellation observed before it is pre-commit; once `replace-entry!`
;:   returns `operation == Ok`, the artifact is committed and no subsequent
;:   verification, durability flush, close, cleanup, or cancellation failure
;:   ever rolls back or deletes the destination.
(define (commit-single-primary!
  [stage : VerifiedStage]
  [request : (& req CommitRequest)]
  [verify : (-> (& vi VerifierInput) (&mut rd rooted.Reader) VerifierDecision)]
  [cancel : (-> bool)]) : CommitReport
  (let
    [inner : StageInner stage.inner]
    [req-durability : Durability (copy-durability (& request.durability))]
    (when
      (or
        inner.state.closed
        inner.state.failed
        (match inner.state.phase
          [(PhaseVerified) false]
          [_ true]))
      (let
        [why : StageFailureKind
          (cond
            [inner.state.closed (StageClosed)]
            [inner.state.failed (StageFailed)]
            [else (WrongPhase)])]
        [clean : CleanupReport (cleanup-inner! (&mut inner))]
        (drop-stage-inner inner)
        (return
          (pre-cutover-report
            (CommitInvalidStage)
            why
            rooted.Closed
            rooted.Closed
            req-durability
            (empty-binding)
            clean))))
    (when
      (or
        (!= (array-length inner.state.bindings) 1)
        (!= (array-length inner.state.plan.specs) 1)
        (!= (array-length inner.state.snapshots) 1)
        (!= (array-length inner.state.entries) 1))
      (let
        [clean : CleanupReport (cleanup-inner! (&mut inner))]
        (drop-stage-inner inner)
        (return
          (pre-cutover-report
            (CommitInvalidStage)
            (NotSinglePrimary)
            rooted.Closed
            rooted.Closed
            req-durability
            (empty-binding)
            clean))))
    (when
      (or
        (< (array-length inner.state.readers.live) 1)
        (not (array-ref inner.state.readers.live 0)))
      (let
        [binding : ComponentBinding
          (copy-binding (& (array-ref inner.state.bindings 0)))]
        [clean : CleanupReport (cleanup-inner! (&mut inner))]
        (drop-stage-inner inner)
        (return
          (pre-cutover-report
            (CommitInvalidStage)
            (MissingVerifiedReader)
            rooted.Closed
            rooted.Closed
            req-durability
            binding
            clean))))
    (let
      [binding : ComponentBinding
        (copy-binding (& (array-ref inner.state.bindings 0)))]
      [spec : ComponentSpec
        (copy-spec (& (array-ref inner.state.plan.specs 0)))]
      [role-check : StageFailureKind (validate-role (& request.primary-role))]
      (unless
        (failure-ok? role-check)
        (let
          [clean : CleanupReport (cleanup-inner! (&mut inner))]
          (drop-stage-inner inner)
          (return
            (pre-cutover-report
              (CommitInvalidStage)
              role-check
              rooted.Closed
              rooted.Closed
              req-durability
              binding
              clean))))
      (unless
        (string.eq (& request.primary-role) (& binding.role))
        (let
          [clean : CleanupReport (cleanup-inner! (&mut inner))]
          (drop-stage-inner inner)
          (return
            (pre-cutover-report
              (CommitInvalidStage)
              (PrimaryRoleMismatch)
              rooted.Closed
              rooted.Closed
              req-durability
              binding
              clean))))
      (let
        [name-check : StageFailureKind
          (validate-component-name (& request.final-name))]
        (unless
          (failure-ok? name-check)
          (let
            [clean : CleanupReport (cleanup-inner! (&mut inner))]
            (drop-stage-inner inner)
            (return
              (pre-cutover-report
                (CommitInvalidStage)
                name-check
                rooted.Closed
                rooted.Closed
                req-durability
                binding
                clean)))))
      (when
        (string.eq (& request.final-name) (& inner.state.stage-name))
        (let
          [clean : CleanupReport (cleanup-inner! (&mut inner))]
          (drop-stage-inner inner)
          (return
            (pre-cutover-report
              (CommitInvalidStage)
              (FinalNameCollidesWithStage)
              rooted.Closed
              rooted.Closed
              req-durability
              binding
              clean))))
      ;; Pre-cutover durability tier checks:
      ;; 1. FileData/Namespace requires the staged component to have flushed data.
      ;; 2. Namespace fails pre-cutover where unsupported (e.g. Windows) without
      ;;    issuing a wasted pre-rename fsync on Linux.
      (when
        (and
          (durability-flush? (copy-durability (& req-durability)))
          (not (durability-flush? (copy-durability (& spec.durability)))))
        (let
          [clean : CleanupReport (cleanup-inner! (&mut inner))]
          (drop-stage-inner inner)
          (return
            (pre-cutover-report
              (CommitInvalidStage)
              (DurabilityNotSatisfied)
              rooted.Closed
              rooted.Closed
              req-durability
              binding
              clean))))
      (when
        (namespace-durability? (& req-durability))
        (when
          (match request.fault
            [(CommitFaultUnsupportedNamespace) true]
            [_ false])
          (let
            [clean : CleanupReport (cleanup-inner! (&mut inner))]
            (drop-stage-inner inner)
            (return
              (pre-cutover-report
                (CommitInvalidStage)
                (UnsupportedDurability)
                rooted.Closed
                rooted.Closed
                req-durability
                binding
                clean))))
        (cfg
          windows
          (let
            [probe : rooted.Outcome
              (rooted.directory-flush!
                (state-parent (& inner.state))
                rooted.never-cancelled)]
            (unless
              (rooted.ok? probe)
              (let
                [status : CommitStatus
                  (match probe
                    [(Unsupported) (CommitInvalidStage)]
                    [_ (CommitPreFailure)])]
                [why : StageFailureKind
                  (match probe
                    [(Unsupported) (UnsupportedDurability)]
                    [_ (RootedError probe)])]
                [clean : CleanupReport (cleanup-inner! (&mut inner))]
                (drop-stage-inner inner)
                (return
                  (pre-cutover-report
                    status
                    why
                    rooted.Closed
                    rooted.Closed
                    req-durability
                    binding
                    clean)))))
          unit))
      (when
        (cancel)
        (let
          [clean : CleanupReport (cleanup-inner! (&mut inner))]
          (drop-stage-inner inner)
          (return
            (pre-cutover-report
              (CommitPreFailure)
              (Cancelled)
              rooted.Closed
              rooted.Closed
              req-durability
              binding
              clean))))
      ;; Revalidate stage identity (guards against ancestor/stage replacement).
      (let
        [id-status : rooted.Status
          (rooted.directory-at
            (state-parent (& inner.state))
            (& inner.state.stage-name)
            (state-stage (& inner.state)))]
        (unless
          (and (rooted.ok? id-status.operation) (rooted.ok? id-status.close))
          (let
            [why : StageFailureKind
              (if (rooted.ok? id-status.operation)
                (RootedError id-status.close)
                (RootedError id-status.operation))]
            [clean : CleanupReport (cleanup-inner! (&mut inner))]
            (drop-stage-inner inner)
            (return
              (pre-cutover-report
                (CommitPreFailure)
                why
                rooted.Closed
                rooted.Closed
                req-durability
                binding
                clean)))))
      ;; Verify both retained directories admit rooted publication.
      (let
        [parent-vol : rooted.Outcome
          (match request.fault
            [(CommitFaultUnsupportedVolume) rooted.Unsupported]
            [_ (rooted.publication-volume (state-parent (& inner.state)))])]
        [stage-vol : rooted.Outcome
          (if (rooted.ok? parent-vol)
            (rooted.publication-volume (state-stage (& inner.state)))
            parent-vol)]
        (unless
          (and (rooted.ok? parent-vol) (rooted.ok? stage-vol))
          (let
            [why : StageFailureKind
              (RootedError
                (if (rooted.ok? parent-vol)
                  stage-vol
                  parent-vol))]
            [clean : CleanupReport (cleanup-inner! (&mut inner))]
            (drop-stage-inner inner)
            (return
              (pre-cutover-report
                (CommitPreFailure)
                why
                rooted.Closed
                rooted.Closed
                req-durability
                binding
                clean)))))
      ;; Retain the verified Reader across cutover and selected-handle recheck.
      (let
        [taken : (Tuple bool rooted.Reader)
          (__tl_array-take!
            inner.state.readers.slots
            inner.state.readers.live
            0)]
        (unless
          (tuple-ref taken 0)
          (let
            [clean : CleanupReport (cleanup-inner! (&mut inner))]
            (drop-stage-inner inner)
            (return
              (pre-cutover-report
                (CommitInvalidStage)
                (MissingVerifiedReader)
                rooted.Closed
                rooted.Closed
                req-durability
                binding
                clean))))
        (with
          ([selected-reader (tuple-ref taken 1) rooted.drop-reader])
          (when
            (cancel)
            (let
              [sclose : rooted.Outcome
                (rooted.close-reader! (&mut selected-reader))]
              [clean : CleanupReport
                (merge-cleanup-readers-close
                  (cleanup-inner! (&mut inner))
                  sclose)]
              (drop-stage-inner inner)
              (return
                (pre-cutover-report
                  (CommitPreFailure)
                  (Cancelled)
                  rooted.Closed
                  rooted.Closed
                  req-durability
                  binding
                  clean))))
          ;; Linearization point: single handle-relative replace-existing rename.
          (let
            [cut : rooted.Mutation
              (match request.fault
                [(CommitFaultRenameCrossDevice)
                  (rooted.Mutation
                    rooted.CrossDevice
                    rooted.Closed
                    rooted.Closed)]
                [(CommitFaultRenamePermissionDenied)
                  (rooted.Mutation
                    rooted.PermissionDenied
                    rooted.Closed
                    rooted.Closed)]
                [(CommitFaultRenameSharingViolation)
                  (rooted.Mutation
                    rooted.SharingViolation
                    rooted.Closed
                    rooted.Closed)]
                [(CommitFaultRenameIoFailure)
                  (rooted.Mutation rooted.IoFailure rooted.Closed rooted.Closed)]
                [_
                  (cfg
                    windows
                    (let
                      [cut-attempt : i64 0]
                      [max-cut-attempts : i64 16]
                      [result : rooted.Mutation
                        (rooted.Mutation
                          rooted.Closed
                          rooted.Closed
                          rooted.Closed)]
                      (while (< cut-attempt max-cut-attempts)
                        (set!
                          result
                          (rooted.replace-entry!
                            (state-stage (& inner.state))
                            (& spec.name)
                            (state-parent (& inner.state))
                            (& request.final-name)
                            cancel))
                        ;; Bounded Windows retry only on transient sharing /
                        ;; delete-pending contention (never masks persistent
                        ;; sharing conflicts or non-transient failures).
                        (if (and
                          (match result.operation
                            [(SharingViolation) true]
                            [_ false])
                          (outcome-ok-or-closed? result.close)
                          (< (+ cut-attempt 1) max-cut-attempts)
                          (not (cancel)))
                          (begin
                            (when
                              (>= cut-attempt 1)
                              (let
                                [_ (time.sleep-ms (+ cut-attempt 1))]
                                unit))
                            (+= cut-attempt 1))
                          (break)))
                      result)
                    (rooted.replace-entry!
                      (state-stage (& inner.state))
                      (& spec.name)
                      (state-parent (& inner.state))
                      (& request.final-name)
                      cancel))])]
            (unless
              (rooted.ok? cut.operation)
              (let
                [why : StageFailureKind
                  (match cut.operation
                    [(Cancelled) (Cancelled)]
                    [_ (RootedError cut.operation)])]
                [sclose : rooted.Outcome
                  (rooted.close-reader! (&mut selected-reader))]
                [clean : CleanupReport
                  (merge-cleanup-readers-close
                    (cleanup-inner! (&mut inner))
                    sclose)]
                (drop-stage-inner inner)
                (return
                  (pre-cutover-report
                    (CommitPreFailure)
                    why
                    cut.operation
                    cut.close
                    req-durability
                    binding
                    clean))))
            ;; COMMITTED! Immediately clear `created` so private cleanup can
            ;; never unlink or roll back the committed destination.
            (let
              [prev : StagedEntry (array-ref inner.state.entries 0)]
              (set!
                (array-ref inner.state.entries 0)
                (StagedEntry
                  prev.state
                  false
                  prev.length
                  prev.digest
                  prev.has-digest)))
            (let
              [rename-close : rooted.Outcome
                (match request.fault
                  [(CommitFaultRenameCloseFailure)
                    (if (outcome-ok-or-closed? cut.close)
                      rooted.CloseFailure
                      cut.close)]
                  [_ cut.close])]
              [read-cancel
                (lambda ([_step : fs.RootedReadStep]) : bool
                  (cancel))]
              [selected-verify : StageFailureKind (Ok)]
              [current-verify : StageFailureKind (Ok)]
              [current-close : rooted.Outcome rooted.Closed]
              [current-verifier-code : i64 0]
              [observed : ObservedArtifact (empty-observed-artifact)]
              [durability-outcome : rooted.Outcome rooted.Closed]
              ;; Post-commit step 1: verify retained selected handle against
              ;; its role/name-independent binding.
              (if (cancel)
                (set! selected-verify (Cancelled))
                (let
                  [snap-post : rooted.ReaderSnapshot
                    (rooted.reader-snapshot (& selected-reader) read-cancel)]
                  [snap-fault : bool
                    (match request.fault
                      [(CommitFaultSelectedSnapshotFailure) true]
                      [_ false])]
                  (cond
                    [snap-fault
                      (set! selected-verify (RootedError rooted.IoFailure))]
                    [(match snap-post.result
                        [(NotFound) true]
                        [_ false])
                      ;; Unlinked by a concurrent superseding rename while held
                      ;; open; continue to rewind and stream-rehash our handle.
                      unit]
                    [else
                      (set!
                        selected-verify
                        (selected-snapshot-matches?
                          (& (array-ref inner.state.snapshots 0))
                          (& snap-post)
                          binding.length
                          (copy-mode (& binding.mode))))])
                  (when
                    (failure-ok? selected-verify)
                    (let
                      [rw : rooted.Outcome
                        (match request.fault
                          [(CommitFaultSelectedRewindFailure) rooted.IoFailure]
                          [_
                            (rooted.rewind-reader!
                              (&mut selected-reader)
                              read-cancel)])]
                      (if (not (rooted.ok? rw))
                        (set!
                          selected-verify
                          (match rw
                            [(Cancelled) (Cancelled)]
                            [_ (RootedError rw)]))
                        (let
                          [rehashed : (Tuple
                            StageFailureKind
                            i64
                            sha.Sha256Digest)
                            (stream-rehash-reader!
                              (&mut selected-reader)
                              (&mut inner.state.buffer)
                              binding.length
                              inner.state.max-component-bytes
                              cancel
                              (match request.fault
                                [(CommitFaultSelectedReadFailure) true]
                                [_ false]))]
                          [rh-err : StageFailureKind (tuple-ref rehashed 0)]
                          [rh-digest : sha.Sha256Digest
                            (match request.fault
                              [(CommitFaultSelectedDigestMismatch)
                                (flip-first-digest-byte (& binding.digest))]
                              [_ (tuple-ref rehashed 2)])]
                          (cond
                            [(not (failure-ok? rh-err))
                              (set! selected-verify rh-err)]
                            [(not
                                (sha.digest-eq?
                                  (& rh-digest)
                                  (& binding.digest)))
                              (set! selected-verify (DigestMismatch))]
                            [else unit])))))))
              ;; Release our verified Reader before cleanup / directory removal.
              (let
                [selected-close : rooted.Outcome
                  (rooted.close-reader! (&mut selected-reader))]
                ;; Post-commit step 2: reopen current final name (no link
                ;; traversal), stream-rehash, verify, and classify.
                (let
                  [attempt : i64 0]
                  [max-reopen-attempts : i64 64]
                  (while (< attempt max-reopen-attempts)
                    (when (cancel) (set! current-verify (Cancelled)) (break))
                    (when
                      (match request.fault
                        [(CommitFaultCurrentReopenFailure) true]
                        [_ false])
                      (set! current-verify (RootedError rooted.IoFailure))
                      (break))
                    (let
                      [retry : bool false]
                      (with
                        ([cur-reader
                            (rooted.open-reader
                              (state-parent (& inner.state))
                              (& request.final-name)
                              read-cancel)
                            rooted.drop-reader])
                        (let
                          [cstatus : rooted.Status
                            (rooted.reader-status (& cur-reader))]
                          (if (not (rooted.ok? cstatus.operation))
                            (let
                              [transient-reopen : bool
                                (cfg
                                  windows
                                  (match cstatus.operation
                                    [(SharingViolation) true]
                                    [_ false])
                                  false)]
                              [rc : rooted.Outcome
                                (match cstatus.close
                                  [(Closed)
                                    (rooted.close-reader! (&mut cur-reader))]
                                  [_ cstatus.close])]
                              (if (and
                                transient-reopen
                                (< (+ attempt 1) max-reopen-attempts)
                                (not (cancel)))
                                (begin
                                  (when
                                    (and
                                      (not (outcome-ok-or-closed? rc))
                                      (outcome-ok-or-closed? current-close))
                                    (set! current-close rc))
                                  (when
                                    (>= attempt 2)
                                    (let
                                      [_ (time.sleep-ms 1)]
                                      unit))
                                  (set! retry true))
                                (begin
                                  (set!
                                    current-verify
                                    (match cstatus.operation
                                      [(Cancelled) (Cancelled)]
                                      [_ (RootedError cstatus.operation)]))
                                  (set! current-close rc))))
                            (let
                              [cur-snap : rooted.ReaderSnapshot
                                (rooted.reader-snapshot
                                  (& cur-reader)
                                  read-cancel)]
                              [cur-snap-fault : bool
                                (match request.fault
                                  [(CommitFaultCurrentSnapshotFailure) true]
                                  [_ false])]
                              (cond
                                [cur-snap-fault
                                  (set!
                                    current-verify
                                    (RootedError rooted.IoFailure))
                                  (set!
                                    current-close
                                    (rooted.close-reader! (&mut cur-reader)))]
                                [(and
                                  (match cur-snap.result
                                    [(NotFound) true]
                                    [_ false])
                                  (< (+ attempt 1) max-reopen-attempts)
                                  (not (cancel)))
                                  ;; Entry was replaced mid-lookup between open-reader
                                  ;; and snapshot (e.g. concurrent rename in flight);
                                  ;; close and observe the newly linked winner.
                                  (let
                                    [rc : rooted.Outcome
                                      (rooted.close-reader! (&mut cur-reader))]
                                    (when
                                      (and
                                        (not (outcome-ok-or-closed? rc))
                                        (outcome-ok-or-closed? current-close))
                                      (set! current-close rc)))
                                  (when
                                    (>= attempt 2)
                                    (let
                                      [_ (time.sleep-ms 1)]
                                      unit))
                                  (set! retry true)]
                                [(not (rooted.ok? cur-snap.result))
                                  (set!
                                    current-verify
                                    (match cur-snap.result
                                      [(Cancelled) (Cancelled)]
                                      [_ (RootedError cur-snap.result)]))
                                  (set!
                                    current-close
                                    (rooted.close-reader! (&mut cur-reader)))]
                                [(or
                                  (< cur-snap.length 0)
                                  (>
                                    cur-snap.length
                                    inner.state.max-component-bytes))
                                  (set! current-verify (SizeOverflow))
                                  (set!
                                    current-close
                                    (rooted.close-reader! (&mut cur-reader)))]
                                [else
                                  (let
                                    [same-phys : bool
                                      (rooted.same-file-identity?
                                        (& (array-ref inner.state.snapshots 0))
                                        (& cur-snap))]
                                    [rehashed : (Tuple
                                      StageFailureKind
                                      i64
                                      sha.Sha256Digest)
                                      (stream-rehash-reader!
                                        (&mut cur-reader)
                                        (&mut inner.state.buffer)
                                        cur-snap.length
                                        inner.state.max-component-bytes
                                        cancel
                                        (match request.fault
                                          [(CommitFaultCurrentReadFailure) true]
                                          [_ false]))]
                                    [rh-err : StageFailureKind
                                      (tuple-ref rehashed 0)]
                                    [cur-digest : sha.Sha256Digest
                                      (match request.fault
                                        [(CommitFaultCurrentDigestMismatch)
                                          (flip-first-digest-byte
                                            (& (tuple-ref rehashed 2)))]
                                        [_ (tuple-ref rehashed 2)])]
                                    (if (not (failure-ok? rh-err))
                                      (set! current-verify rh-err)
                                      (let
                                        [rw : rooted.Outcome
                                          (rooted.rewind-reader!
                                            (&mut cur-reader)
                                            read-cancel)]
                                        (if (not (rooted.ok? rw))
                                          (set!
                                            current-verify
                                            (match rw
                                              [(Cancelled) (Cancelled)]
                                              [_ (RootedError rw)]))
                                          (let
                                            [cur-mode : rooted.FileMode
                                              (cfg
                                                windows
                                                (copy-mode (& binding.mode))
                                                (mode-from-linux-permissions
                                                  cur-snap.permissions
                                                  (copy-mode (& binding.mode))))]
                                            [vinput : VerifierInput
                                              (VerifierInput
                                                (string.copy (& binding.role))
                                                (string.copy
                                                  (& request.final-name))
                                                cur-snap.length
                                                (sha.Sha256Digest
                                                  (sha.digest-bytes
                                                    (& cur-digest)))
                                                (copy-mode (& cur-mode))
                                                spec.verifier-context)]
                                            [decision : VerifierDecision
                                              (match request.fault
                                                [(CommitFaultCurrentVerifierReject)
                                                  (VerifierReject -7615)]
                                                [_
                                                  (verify
                                                    (& vinput)
                                                    (&mut cur-reader))])]
                                            (match decision
                                              [(VerifierReject code)
                                                (set!
                                                  current-verify
                                                  (VerifierRejected code))
                                                (set!
                                                  current-verifier-code
                                                  code)]
                                              [(VerifierAccept cur-tag)
                                                (let
                                                  [mode-matches : bool
                                                    (cfg
                                                      windows
                                                      true
                                                      (let
                                                        [want-perm : i64
                                                          (expected-linux-permissions
                                                            (copy-mode
                                                              (& binding.mode)))]
                                                        [want-exec : bool
                                                          (match binding.mode
                                                            [(ExecutableFile)
                                                              true]
                                                            [_ false])]
                                                        (and
                                                          (=
                                                            cur-snap.permissions
                                                            want-perm)
                                                          (=
                                                            cur-snap.executable
                                                            want-exec))))]
                                                  [len-matches : bool
                                                    (=
                                                      cur-snap.length
                                                      binding.length)]
                                                  [digest-matches : bool
                                                    (sha.digest-eq?
                                                      (& cur-digest)
                                                      (& binding.digest))]
                                                  [tag-matches : bool
                                                    (=
                                                      cur-tag
                                                      binding.verifier-tag)]
                                                  [equal-bind : bool
                                                    (and
                                                      len-matches
                                                      digest-matches
                                                      mode-matches
                                                      tag-matches)]
                                                  (if (and
                                                    same-phys
                                                    (not equal-bind))
                                                    (set!
                                                      current-verify
                                                      (cond
                                                        [(not len-matches)
                                                          (LengthMismatch)]
                                                        [(not mode-matches)
                                                          (ModeMismatch)]
                                                        [(not digest-matches)
                                                          (DigestMismatch)]
                                                        [else
                                                          (VerifierRejected
                                                            cur-tag)]))
                                                    (set!
                                                      observed
                                                      (ObservedArtifact
                                                        true
                                                        same-phys
                                                        equal-bind
                                                        cur-snap.length
                                                        cur-digest
                                                        cur-mode
                                                        cur-tag))))])))))
                                    (let
                                      [rc : rooted.Outcome
                                        (rooted.close-reader! (&mut cur-reader))]
                                      [rc-final : rooted.Outcome
                                        (match request.fault
                                          [(CommitFaultCurrentCloseFailure)
                                            (if (outcome-ok-or-closed? rc)
                                              rooted.CloseFailure
                                              rc)]
                                          [_ rc])]
                                      (when
                                        (or
                                          (not (outcome-ok-or-closed? rc-final))
                                          (outcome-ok-or-closed? current-close))
                                        (set! current-close rc-final))))]))))
                        (if retry
                          (+= attempt 1)
                          (break)))))
                  ;; Post-commit step 3: parent directory flush for Namespace tier.
                  (when
                    (namespace-durability? (& req-durability))
                    (set!
                      durability-outcome
                      (match request.fault
                        [(CommitFaultParentFlushFailure) rooted.FlushFailure]
                        [(CommitFaultParentFlushUnsupported) rooted.Unsupported]
                        [_
                          (rooted.directory-flush!
                            (state-parent (& inner.state))
                            cancel)])))
                  ;; Post-commit step 4: exact private cleanup of empty stage dir.
                  ;; Never touches the destination because `entries[0].created` is false.
                  (match request.fault
                    [(CommitFaultCleanupRmdirFailure)
                      (set! inner.state.fault (FaultCleanupRmdirFailure))]
                    [(CommitFaultCleanupCloseFailure)
                      (set! inner.state.fault (FaultCleanupCloseFailure))]
                    [_ unit])
                  (let
                    [clean : CleanupReport
                      (merge-cleanup-readers-close
                        (cleanup-inner! (&mut inner))
                        selected-close)]
                    [superseded : bool
                      (and
                        observed.present
                        (not observed.equal-binding)
                        (failure-ok? current-verify))]
                    [durability-failed : bool
                      (and
                        (namespace-durability? (& req-durability))
                        (not (rooted.ok? durability-outcome)))]
                    [status : CommitStatus
                      (cond
                        [(not (failure-ok? selected-verify))
                          (CommittedSelectedVerifyFailed)]
                        [(not (failure-ok? current-verify))
                          (CommittedCurrentVerifyFailed)]
                        [durability-failed (CommittedDurabilityFailed)]
                        [observed.equal-binding (CommittedCurrent)]
                        [else (CommittedThenSuperseded)])]
                    [primary : StageFailureKind
                      (cond
                        [(not (failure-ok? selected-verify)) selected-verify]
                        [(not (failure-ok? current-verify)) current-verify]
                        [durability-failed
                          (match durability-outcome
                            [(Cancelled) (Cancelled)]
                            [_ (RootedError durability-outcome)])]
                        [else (Ok)])]
                    (drop-stage-inner inner)
                    (CommitReport
                      status
                      true
                      superseded
                      primary
                      cut.operation
                      rename-close
                      selected-verify
                      current-verify
                      current-close
                      current-verifier-code
                      req-durability
                      durability-outcome
                      binding
                      observed
                      clean)))))))))))

;; ============================================================================
;; #7616: Immutable Support-Generation Publication & Canonical Commit Record
;; ============================================================================
;: Target mapping for publishing one verified support component as a declared
;: immutable file directly under the retained output parent.
(defstruct SupportFileTarget
  (role String)
  (name String))

;: How a verified support generation is published into the output parent.
;: Both forms use rooted no-replace publication on the same filesystem.
(defenum SupportRepresentation
  (SupportDirectory String)
  (SupportFiles (__tl_dyn-array SupportFileTarget)))

;: Explicit ownership disposition of immutable support content.
;: Once support leaves `OwnershipPrivate`, no subsequent failure, cancellation,
;: or cleanup pass may unlink or remove the published support.
(defenum SupportOwnership
  (OwnershipPrivate)
  (OwnershipSharedPublished)
  (OwnershipSharedReused)
  (OwnershipSharedMixed)
  (OwnershipSharedPartial))

;: Per-component publication disposition in deterministic canonical role order.
(defenum SupportItemDisposition
  (ItemPrivate)
  (ItemPublished)
  (ItemReused)
  (ItemConflict)
  (ItemFailed))

;: High-level disposition of immutable support publication.
(defenum SupportPublishStatus
  (SupportInvalidStage)
  (SupportPreFailure)
  (SupportPublishedFresh)
  (SupportReusedExisting)
  (SupportPublishedMixed)
  (SupportConflictCorruptWinner)
  (SupportDurabilityFailed))

;: Deterministic fault-injection selector for immutable support publication.
;: Production callers always use `SupportFaultNone`.
(defenum SupportPublishFault
  (SupportFaultNone)
  (SupportFaultUnsupportedVolume)
  (SupportFaultUnsupportedNamespace)
  (SupportFaultReadersCloseFailure)
  (SupportFaultCrossVerifyReject)
  (SupportFaultSupportDirFlushFailure)
  (SupportFaultSupportDirFlushUnsupported)
  (SupportFaultPublishAlreadyExists)
  (SupportFaultPublishUnsupported)
  (SupportFaultPublishCrossDevice)
  (SupportFaultPublishPermissionDenied)
  (SupportFaultPublishIoFailure)
  (SupportFaultPublishCloseFailure)
  (SupportFaultCollisionReopenFailure)
  (SupportFaultCollisionListFailure)
  (SupportFaultCollisionChildReopenFailure)
  (SupportFaultCollisionChildReadFailure)
  (SupportFaultCollisionChildDigestMismatch)
  (SupportFaultCollisionChildModeMismatch)
  (SupportFaultCollisionChildVerifierReject)
  (SupportFaultCollisionCrossVerifyReject)
  (SupportFaultCollisionCloseFailure)
  (SupportFaultParentFlushFailure)
  (SupportFaultParentFlushUnsupported)
  (SupportFaultCleanupUnlinkFailure)
  (SupportFaultCleanupRmdirFailure)
  (SupportFaultCleanupCloseFailure))

;: Request to publish a `VerifiedStage` as immutable supporting content.
(defstruct SupportPublishRequest
  (representation SupportRepresentation)
  (durability Durability)
  (fault SupportPublishFault))

;: Read-only canonical context passed to the caller's cross-artifact verifier.
;: Contains no absolute or scratch paths; `names[i]` is the exact one-component
;: file name inside the borrowed `dir` corresponding to `bindings[i]`.
(defstruct CrossVerifyInput
  (is-directory bool)
  (support-dir-name String)
  (names (__tl_dyn-array String))
  (bindings (__tl_dyn-array ComponentBinding)))

;: Stable machine-readable report for immutable support publication.
(defstruct SupportPublishReport
  (status SupportPublishStatus)
  (ownership SupportOwnership)
  (primary StageFailureKind)
  (component-index i64)
  (readers-close rooted.Outcome)
  (support-dir-flush rooted.Outcome)
  (publish-operation rooted.Outcome)
  (publish-close rooted.Outcome)
  (collision-detail StageFailureKind)
  (collision-close rooted.Outcome)
  (verifier-code i64)
  (parent-flush rooted.Outcome)
  (durability-requested Durability)
  (cross-verifier-tag i64)
  (dispositions (__tl_dyn-array SupportItemDisposition))
  (cleanup CleanupReport))

;: Machine-readable report for rooted verification of an existing published
;: support directory or declared support files.
(defstruct SupportVerifyReport
  (ok bool)
  (failure StageFailureKind)
  (component-index i64)
  (verifier-code i64)
  (close rooted.Outcome)
  (cross-verifier-tag i64))

;: Encoding hygiene mode for consumer-supplied canonical commit record bytes.
(defenum RecordEncoding
  (RecordUtf8Canonical)
  (RecordBinaryCanonical))

;: One canonical support reference declared by a consumer commit record.
(defstruct RecordSupportRef
  (role String)
  (support-dir String)
  (name String)
  (length i64)
  (digest sha.Sha256Digest)
  (mode rooted.FileMode)
  (verifier-tag i64))

;: Consumer-supplied canonical versioned commit record payload.
(defstruct CommitRecordPayload
  (schema-id String)
  (schema-version i64)
  (encoding RecordEncoding)
  (refs (__tl_dyn-array RecordSupportRef))
  (bytes byte_buf.ByteBuf))

;: Request to stage, verify, and atomically commit one canonical record
;: referencing an already-published `PublishedSupport`.
(defstruct RecordCommitRequest
  (record-role String)
  (record-stage-name String)
  (record-final-name String)
  (record-mode rooted.FileMode)
  (durability Durability)
  (record-verifier-context i64)
  (record-stage-config StageConfig)
  (commit-fault CommitFault))

;: High-level disposition of canonical commit-record staging and cutover.
(defenum RecordCommitStatus
  (RecordInvalidInput)
  (RecordStageFailed)
  (RecordPreCutoverFailed)
  (RecordCommittedCurrent)
  (RecordCommittedThenSuperseded)
  (RecordCommittedDurabilityFailed)
  (RecordCommittedSelectedVerifyFailed)
  (RecordCommittedCurrentVerifyFailed))

;: Stable machine-readable report for commit-record cutover.
;: Always preserves the immutable support's shared ownership disposition.
(defstruct RecordCommitReport
  (status RecordCommitStatus)
  (committed bool)
  (superseded bool)
  (support-ownership SupportOwnership)
  (primary StageFailureKind)
  (stage-report StageReport)
  (commit-report CommitReport)
  (parent-close rooted.Outcome)
  (cleanup CleanupReport))

(defstruct PublishedSupportState
  (closed bool (:opaque))
  (is-directory bool (:opaque))
  (support-dir-name String (:opaque))
  (support-stage-name String (:opaque))
  (ownership SupportOwnership (:opaque))
  (durability Durability (:opaque))
  (cross-verifier-tag i64 (:opaque))
  (dirs StageDirTable (:opaque))
  (bindings (__tl_dyn-array ComponentBinding) (:opaque))
  (final-names (__tl_dyn-array String) (:opaque))
  (dispositions (__tl_dyn-array SupportItemDisposition) (:opaque))
  (report SupportPublishReport (:opaque)))

(define (close-published-support-state! [state : (&mut PublishedSupportState)]) : rooted.Outcome
  (when state.closed (return rooted.Closed))
  (set! state.closed true)
  ;; Only close our retained parent directory handle. Published immutable
  ;; support content is in the shared namespace and is NEVER unlinked here.
  (close-dir-slot! (&mut state.dirs) 0))

(define (cleanup-published-support-state [state : PublishedSupportState]) : unit
  (let
    [mut-state : PublishedSupportState state]
    [_ : rooted.Outcome (close-published-support-state! (&mut mut-state))]
    unit))

(defstruct PublishedSupportInner
  (:cleanup drop-published-support-inner)
  (state
    PublishedSupportState
    (:opaque)
    (:cleanup cleanup-published-support-state)))

;: Phase 5: globally complete, verified immutable support generation in the
;: shared namespace. Move-only and cleanup-owning; holds ONLY the retained
;: output parent directory handle and canonical metadata, with NO delete
;: authority over published support.
(defstruct PublishedSupport
  (:cleanup drop-published-support)
  (inner PublishedSupportInner (:opaque) (:owned)))

;: Result of `publish-support!`.
(defenum PublishSupportResult
  (:must-use)
  (:cleanup drop-publish-support-result)
  (PublishSupportOk PublishedSupport (:owned))
  (PublishSupportErr SupportPublishReport))

;: Default cross-artifact verifier that accepts every verified support set.
(define (accept-all-cross-verifier
  [_input : (& CrossVerifyInput)]
  [_dir : (& rooted.Directory)]) : VerifierDecision
  (VerifierAccept 0))

;: Production request to publish a verified stage as an immutable directory.
(define (default-support-dir-request
  [dir-name : (& str)]
  [durability : Durability]) : SupportPublishRequest
  (SupportPublishRequest
    (SupportDirectory (string.copy dir-name))
    durability
    (SupportFaultNone)))

;: Production request to publish a verified stage as declared immutable files.
(define (default-support-files-request
  [targets : (__tl_dyn-array SupportFileTarget)]
  [durability : Durability]) : SupportPublishRequest
  (SupportPublishRequest (SupportFiles targets) durability (SupportFaultNone)))

;: Production request to stage, verify, and atomically replace one commit record.
(define (default-record-commit-request
  [record-final-name : (& str)]
  [durability : Durability]) : RecordCommitRequest
  (RecordCommitRequest
    (string.copy "commit-record")
    (string.copy "record.tmp")
    (string.copy record-final-name)
    rooted.RegularFile
    durability
    0
    (default-stage-config)
    (CommitFaultNone)))

;: True when `ownership` represents complete shared immutable support (fresh,
;: reused, or mixed) eligible to be referenced by a canonical commit record.
(define (support-ownership-shared? [ownership : (& SupportOwnership)]) : bool
  (match ownership
    [(OwnershipSharedPublished) true]
    [(OwnershipSharedReused) true]
    [(OwnershipSharedMixed) true]
    [_ false]))

;: True when support publication succeeded (fresh, reused, or mixed) with
;: clean close and cleanup outcomes.
(define (support-publish-ok? [report : (& SupportPublishReport)]) : bool
  (and
    (match report.status
      [(SupportPublishedFresh) true]
      [(SupportReusedExisting) true]
      [(SupportPublishedMixed) true]
      [_ false])
    (support-ownership-shared? (& report.ownership))
    (failure-ref-ok? (& report.primary))))

;: True when support publication succeeded AND every secondary close, flush,
;: and private stage cleanup outcome was clean.
(define (support-publish-fully-clean? [report : (& SupportPublishReport)]) : bool
  (and
    (support-publish-ok? report)
    (outcome-ref-ok-or-closed? (& report.readers-close))
    (outcome-ref-ok-or-closed? (& report.support-dir-flush))
    (outcome-ref-ok-or-closed? (& report.publish-close))
    (outcome-ref-ok-or-closed? (& report.collision-close))
    (outcome-ref-ok-or-closed? (& report.parent-flush))
    (cleanup-ok? (& report.cleanup))))

;: True whenever the commit record's atomic replace linearization point succeeded.
(define (record-committed? [report : (& RecordCommitReport)]) : bool
  report.committed)

;: True when the commit record committed as current destination.
(define (record-current? [report : (& RecordCommitReport)]) : bool
  (match report.status
    [(RecordCommittedCurrent) true]
    [_ false]))

;: True when the commit record committed and was later superseded by a different
;: complete verified writer.
(define (record-superseded? [report : (& RecordCommitReport)]) : bool
  (match report.status
    [(RecordCommittedThenSuperseded) true]
    [_ false]))

;: True when the commit record committed cleanly as current or superseded with
;: requested durability satisfied and clean close/cleanup outcomes.
(define (record-fully-clean? [report : (& RecordCommitReport)]) : bool
  (and
    report.committed
    (or (record-current? report) (record-superseded? report))
    (commit-fully-clean? (& report.commit-report))))

(define (durability-rank [d : (& Durability)]) : i64
  (match d
    [(Visible) 0]
    [(FileData) 1]
    [(Namespace) 2]))

(define (durability-satisfies?
  [achieved : (& Durability)]
  [requested : (& Durability)]) : bool
  (>= (durability-rank achieved) (durability-rank requested)))

(define (copy-ownership [o : (& SupportOwnership)]) : SupportOwnership
  (match o
    [(OwnershipPrivate) (OwnershipPrivate)]
    [(OwnershipSharedPublished) (OwnershipSharedPublished)]
    [(OwnershipSharedReused) (OwnershipSharedReused)]
    [(OwnershipSharedMixed) (OwnershipSharedMixed)]
    [(OwnershipSharedPartial) (OwnershipSharedPartial)]))

(define (copy-disposition [d : (& SupportItemDisposition)]) : SupportItemDisposition
  (match d
    [(ItemPrivate) (ItemPrivate)]
    [(ItemPublished) (ItemPublished)]
    [(ItemReused) (ItemReused)]
    [(ItemConflict) (ItemConflict)]
    [(ItemFailed) (ItemFailed)]))

(define (copy-dispositions [arr : (& (__tl_dyn-array SupportItemDisposition))]) : (__tl_dyn-array
    SupportItemDisposition)
  (let
    [n : i64 (array-length (deref arr))]
    [out : (__tl_dyn-array SupportItemDisposition)
      (__tl_make-array SupportItemDisposition n)]
    (for [i (iterator.range 0 n)]
      (set! (array-ref out i) (copy-disposition (& (array-ref (deref arr) i)))))
    out))

(define (make-initial-dispositions [n : i64]) : (__tl_dyn-array
    SupportItemDisposition)
  (let
    [out : (__tl_dyn-array SupportItemDisposition)
      (__tl_make-array SupportItemDisposition n)]
    (for [i (iterator.range 0 n)]
      (set! (array-ref out i) (ItemPrivate)))
    out))

(define (copy-bindings [arr : (& (__tl_dyn-array ComponentBinding))]) : (__tl_dyn-array
    ComponentBinding)
  (let
    [n : i64 (array-length (deref arr))]
    [out : (__tl_dyn-array ComponentBinding)
      (__tl_make-array ComponentBinding n)]
    (for [i (iterator.range 0 n)]
      (set! (array-ref out i) (copy-binding (& (array-ref (deref arr) i)))))
    out))

(define (copy-strings [arr : (& (__tl_dyn-array String))]) : (__tl_dyn-array
    String)
  (let
    [n : i64 (array-length (deref arr))]
    [out : (__tl_dyn-array String) (__tl_make-array String n)]
    (for [i (iterator.range 0 n)]
      (set! (array-ref out i) (string.copy (& (array-ref (deref arr) i)))))
    out))

(define (copy-failure-kind [k : (& StageFailureKind)]) : StageFailureKind
  (match k
    [(Ok) (Ok)]
    [(EmptyPlan) (EmptyPlan)]
    [(TooManyComponents) (TooManyComponents)]
    [(InvalidParentPath) (InvalidParentPath)]
    [(InvalidStageConfig) (InvalidStageConfig)]
    [(InvalidRole) (InvalidRole)]
    [(DuplicateRole) (DuplicateRole)]
    [(InvalidComponentName) (InvalidComponentName)]
    [(InvalidComponentUtf8 off) (InvalidComponentUtf8 off)]
    [(ComponentNameTooLong) (ComponentNameTooLong)]
    [(DuplicateComponentName) (DuplicateComponentName)]
    [(CaseInsensitiveNameCollision) (CaseInsensitiveNameCollision)]
    [(UndeclaredRole) (UndeclaredRole)]
    [(ComponentAlreadyStarted) (ComponentAlreadyStarted)]
    [(ComponentAlreadyPopulated) (ComponentAlreadyPopulated)]
    [(ActiveWriterOpen) (ActiveWriterOpen)]
    [(NoActiveWriter) (NoActiveWriter)]
    [(MissingComponent) (MissingComponent)]
    [(InvalidScratchName) (InvalidScratchName)]
    [(StageEntropyFailure) (StageEntropyFailure)]
    [(StageNameCollisionExhausted) (StageNameCollisionExhausted)]
    [(WrongPhase) (WrongPhase)]
    [(StageClosed) (StageClosed)]
    [(StageFailed) (StageFailed)]
    [(Cancelled) (Cancelled)]
    [(SizeOverflow) (SizeOverflow)]
    [(ZeroProgress) (ZeroProgress)]
    [(ShortInput) (ShortInput)]
    [(InputChanged) (InputChanged)]
    [(ModeMismatch) (ModeMismatch)]
    [(LinkCountMismatch) (LinkCountMismatch)]
    [(LengthMismatch) (LengthMismatch)]
    [(DigestMismatch) (DigestMismatch)]
    [(DigestError) (DigestError)]
    [(VerifierRejected code) (VerifierRejected code)]
    [(NotSinglePrimary) (NotSinglePrimary)]
    [(PrimaryRoleMismatch) (PrimaryRoleMismatch)]
    [(FinalNameCollidesWithStage) (FinalNameCollidesWithStage)]
    [(MissingVerifiedReader) (MissingVerifiedReader)]
    [(DurabilityNotSatisfied) (DurabilityNotSatisfied)]
    [(UnsupportedDurability) (UnsupportedDurability)]
    [(SelectedIdentityMismatch) (SelectedIdentityMismatch)]
    [(SupportNameCollidesWithStage) (SupportNameCollidesWithStage)]
    [(SupportDuplicateTargetName) (SupportDuplicateTargetName)]
    [(SupportCaseInsensitiveTargetCollision)
      (SupportCaseInsensitiveTargetCollision)]
    [(SupportTargetRoleMismatch) (SupportTargetRoleMismatch)]
    [(SupportMissingChild) (SupportMissingChild)]
    [(SupportExtraChild) (SupportExtraChild)]
    [(SupportChildKindMismatch) (SupportChildKindMismatch)]
    [(SupportVerifierTagMismatch) (SupportVerifierTagMismatch)]
    [(CrossVerifierRejected code) (CrossVerifierRejected code)]
    [(SupportNotPublished) (SupportNotPublished)]
    [(InvalidRecordSchema) (InvalidRecordSchema)]
    [(InvalidRecordVersion) (InvalidRecordVersion)]
    [(InvalidRecordBytes) (InvalidRecordBytes)]
    [(RecordContainsForbiddenPath) (RecordContainsForbiddenPath)]
    [(RecordContainsStagePath) (RecordContainsStagePath)]
    [(RecordUndeclaredRole) (RecordUndeclaredRole)]
    [(RecordDuplicateBinding) (RecordDuplicateBinding)]
    [(RecordUnsortedBindings) (RecordUnsortedBindings)]
    [(RecordIncompleteBindings) (RecordIncompleteBindings)]
    [(RecordBindingMismatch) (RecordBindingMismatch)]
    [(RecordCollidesWithSupport) (RecordCollidesWithSupport)]
    [(RootedError out) (RootedError (copy-outcome (& out)))]))

(define (merge-close-outcome [first : rooted.Outcome] [next : rooted.Outcome]) : rooted.Outcome
  (cond
    [(not (outcome-ok-or-closed? first)) first]
    [(not (outcome-ok-or-closed? next)) next]
    [(rooted.ok? next) rooted.Ok]
    [else first]))

(define (empty-commit-report [durability : Durability]) : CommitReport
  (pre-cutover-report
    (CommitInvalidStage)
    (Ok)
    rooted.Closed
    rooted.Closed
    durability
    (empty-binding)
    (no-cleanup-report)))

;: Compute a deterministic content-addressed immutable support directory name
;: `<prefix>-<64-hex-canonical-bindings-digest>` validated as a portable single
;: path component.
(define (canonical-support-dir-name
  [verified : (& VerifiedStage)]
  [prefix : (& str)]) : CandidateNameResult
  (let
    [pcheck : StageFailureKind (validate-component-name prefix)]
    (unless (failure-ok? pcheck) (return (CandidateNameErr pcheck))))
  (match (canonical-bindings-digest verified)
    [(Sha256FinalizeErr _) (CandidateNameErr (DigestError))]
    [(Sha256FinalizeOk digest)
      (let
        [candidate : String
          (cat.str-cat (string.copy prefix) "-" (sha.to-hex (& digest)))]
        [check : StageFailureKind (validate-component-name (& candidate))]
        (if (failure-ok? check)
          (CandidateNameOk candidate)
          (CandidateNameErr check)))]))

(define (collision-failure-is-conflict? [kind : (& StageFailureKind)]) : bool
  (match kind
    [(SupportMissingChild) true]
    [(SupportExtraChild) true]
    [(SupportChildKindMismatch) true]
    [(SupportVerifierTagMismatch) true]
    [(CrossVerifierRejected _) true]
    [(VerifierRejected _) true]
    [(LengthMismatch) true]
    [(LinkCountMismatch) true]
    [(ModeMismatch) true]
    [(DigestMismatch) true]
    [(InputChanged) true]
    [(SizeOverflow) true]
    [(RootedError (UnsafeResolution)) true]
    [(RootedError (WrongKind)) true]
    [_ false]))

(defstruct FileVerifyOutcome
  (ok bool)
  (failure StageFailureKind)
  (verifier-code i64)
  (close rooted.Outcome))

(define (verify-support-file-with-buf!
  [dir : (& rooted.Directory)]
  [file-name : (& str)]
  [binding : (& ComponentBinding)]
  [verifier-context : i64]
  [buffer : (&mut byte_buf.ByteBuf)]
  [component-verify
    : (-> (& vi VerifierInput) (&mut rd rooted.Reader) VerifierDecision)]
  [cancel : (-> bool)]
  [fault-reopen : bool]
  [fault-read : bool]
  [fault-digest : bool]
  [fault-mode : bool]
  [fault-verifier : bool]
  [fault-close : bool]) : FileVerifyOutcome
  (when (cancel) (return (FileVerifyOutcome false (Cancelled) 0 rooted.Closed)))
  (when
    fault-reopen
    (return
      (FileVerifyOutcome false (RootedError rooted.IoFailure) 0 rooted.Closed)))
  (let
    [read-cancel
      (lambda ([_step : fs.RootedReadStep]) : bool
        (cancel))]
    (with
      ([reader
          (rooted.open-reader dir file-name read-cancel)
          rooted.drop-reader])
      (let
        [rstatus : rooted.Status (rooted.reader-status (& reader))]
        (unless
          (rooted.ok? rstatus.operation)
          (let
            [rclose : rooted.Outcome
              (match rstatus.close
                [(Closed) (rooted.close-reader! (&mut reader))]
                [_ rstatus.close])]
            [why : StageFailureKind
              (match rstatus.operation
                [(Cancelled) (Cancelled)]
                [(WrongKind) (SupportChildKindMismatch)]
                [_ (RootedError rstatus.operation)])]
            (return (FileVerifyOutcome false why 0 rclose))))
        (let
          [snap1 : rooted.ReaderSnapshot
            (rooted.reader-snapshot (& reader) read-cancel)]
          [snap1-err : StageFailureKind
            (if fault-mode
              (ModeMismatch)
              (snapshot-matches-spec?
                (& snap1)
                binding.length
                (copy-mode (& binding.mode))))]
          (unless
            (failure-ok? snap1-err)
            (let
              [rclose : rooted.Outcome (rooted.close-reader! (&mut reader))]
              (return (FileVerifyOutcome false snap1-err 0 rclose))))
          (let
            [rehashed : (Tuple StageFailureKind i64 sha.Sha256Digest)
              (stream-rehash-reader!
                (&mut reader)
                buffer
                binding.length
                binding.length
                cancel
                fault-read)]
            [rh-err : StageFailureKind (tuple-ref rehashed 0)]
            [actual-digest : sha.Sha256Digest
              (if fault-digest
                (flip-first-digest-byte (& binding.digest))
                (tuple-ref rehashed 2))]
            (unless
              (failure-ok? rh-err)
              (let
                [rclose : rooted.Outcome (rooted.close-reader! (&mut reader))]
                (return (FileVerifyOutcome false rh-err 0 rclose))))
            (unless
              (sha.digest-eq? (& actual-digest) (& binding.digest))
              (let
                [rclose : rooted.Outcome (rooted.close-reader! (&mut reader))]
                (return (FileVerifyOutcome false (DigestMismatch) 0 rclose))))
            (let
              [rw : rooted.Outcome
                (rooted.rewind-reader! (&mut reader) read-cancel)]
              (unless
                (rooted.ok? rw)
                (let
                  [why : StageFailureKind
                    (match rw
                      [(Cancelled) (Cancelled)]
                      [_ (RootedError rw)])]
                  [rclose : rooted.Outcome (rooted.close-reader! (&mut reader))]
                  (return (FileVerifyOutcome false why 0 rclose)))))
            (let
              [vinput : VerifierInput
                (VerifierInput
                  (string.copy (& binding.role))
                  (string.copy file-name)
                  binding.length
                  (sha.Sha256Digest (sha.digest-bytes (& binding.digest)))
                  (copy-mode (& binding.mode))
                  verifier-context)]
              [decision : VerifierDecision
                (if fault-verifier
                  (VerifierReject -7616)
                  (component-verify (& vinput) (&mut reader)))]
              (match decision
                [(VerifierReject code)
                  (let
                    [rclose : rooted.Outcome
                      (rooted.close-reader! (&mut reader))]
                    (return
                      (FileVerifyOutcome
                        false
                        (VerifierRejected code)
                        code
                        rclose)))]
                [(VerifierAccept tag)
                  (unless
                    (= tag binding.verifier-tag)
                    (let
                      [rclose : rooted.Outcome
                        (rooted.close-reader! (&mut reader))]
                      (return
                        (FileVerifyOutcome
                          false
                          (SupportVerifierTagMismatch)
                          tag
                          rclose))))
                  (let
                    [snap2 : rooted.ReaderSnapshot
                      (rooted.reader-snapshot (& reader) read-cancel)]
                    [snap2-err : StageFailureKind
                      (snapshot-matches-spec?
                        (& snap2)
                        binding.length
                        (copy-mode (& binding.mode)))]
                    [rclose-raw : rooted.Outcome
                      (rooted.close-reader! (&mut reader))]
                    [rclose : rooted.Outcome
                      (if (and fault-close (outcome-ok-or-closed? rclose-raw))
                        rooted.CloseFailure
                        rclose-raw)]
                    (if (and
                      (failure-ok? snap2-err)
                      (rooted.same-file-identity? (& snap1) (& snap2)))
                      (FileVerifyOutcome true (Ok) 0 rclose)
                      (FileVerifyOutcome
                        false
                        (if (failure-ok? snap2-err)
                          (InputChanged)
                          snap2-err)
                        0
                        rclose)))]))))))))

(define (find-binding-by-name
  [bindings : (& (__tl_dyn-array ComponentBinding))]
  [name : (& str)]) : i64
  (let
    [n : i64 (array-length (deref bindings))]
    (for [i (iterator.range 0 n)]
      (when (string.eq (& (array-ref (deref bindings) i).name) name) (return i)))
    -1))

(define (find-binding-by-role
  [bindings : (& (__tl_dyn-array ComponentBinding))]
  [role : (& str)]) : i64
  (let
    [n : i64 (array-length (deref bindings))]
    (for [i (iterator.range 0 n)]
      (when (string.eq (& (array-ref (deref bindings) i).role) role) (return i)))
    -1))

(define (verify-support-dir-with-buf!
  [parent : (& rooted.Directory)]
  [dir-name : (& str)]
  [expected-bindings : (& (__tl_dyn-array ComponentBinding))]
  [verifier-contexts : (& (__tl_dyn-array i64))]
  [check-cross-tag? : bool]
  [expected-cross-tag : i64]
  [flush-dir? : bool]
  [buffer : (&mut byte_buf.ByteBuf)]
  [component-verify
    : (-> (& vi VerifierInput) (&mut rd rooted.Reader) VerifierDecision)]
  [cross-verify
    : (-> (& ci CrossVerifyInput) (& dir rooted.Directory) VerifierDecision)]
  [cancel : (-> bool)]
  [fault : (& SupportPublishFault)]) : SupportVerifyReport
  (let
    [n : i64 (array-length (deref expected-bindings))]
    (when
      (<= n 0)
      (return (SupportVerifyReport false (EmptyPlan) -1 0 rooted.Closed 0)))
    (let
      [name-check : StageFailureKind (validate-component-name dir-name)]
      (unless
        (failure-ok? name-check)
        (return (SupportVerifyReport false name-check -1 0 rooted.Closed 0))))
    (when
      (cancel)
      (return (SupportVerifyReport false (Cancelled) -1 0 rooted.Closed 0)))
    (when
      (match fault
        [(SupportFaultCollisionReopenFailure) true]
        [_ false])
      (return
        (SupportVerifyReport
          false
          (RootedError rooted.IoFailure)
          -1
          0
          rooted.Closed
          0)))
    (with
      ([reopened
          (rooted.reopen-directory parent dir-name cancel)
          rooted.drop-directory])
      (let
        [dstatus : rooted.Status (rooted.directory-status (& reopened))]
        (unless
          (rooted.ok? dstatus.operation)
          (let
            [dclose : rooted.Outcome
              (match dstatus.close
                [(Closed) (rooted.close-directory! (&mut reopened))]
                [_ dstatus.close])]
            [why : StageFailureKind
              (match dstatus.operation
                [(Cancelled) (Cancelled)]
                [_ (RootedError dstatus.operation)])]
            (return (SupportVerifyReport false why -1 0 dclose 0))))
        (when
          (cancel)
          (let
            [dclose : rooted.Outcome (rooted.close-directory! (&mut reopened))]
            (return (SupportVerifyReport false (Cancelled) -1 0 dclose 0))))
        (let
          [list-fault : bool
            (match fault
              [(SupportFaultCollisionListFailure) true]
              [_ false])]
          [byte-limit : i64 (* (+ n 1) 256)]
          ;; `list-directory` runs inside a scratch arena on both Linux and
          ;; Windows; pre/post-poll `cancel` around the tightly bounded scan
          ;; and pass `rooted.continue-read` so arbitrary caller cancel hooks
          ;; cannot violate arena-escape checks in combined builds.
          [listing : rooted.Listing
            (if list-fault
              (rooted.Listing
                (rooted.Status rooted.IoFailure rooted.Closed)
                ""
                0)
              (rooted.list-directory
                (& reopened)
                byte-limit
                n
                rooted.continue-read))]
          [agg-close : rooted.Outcome listing.status.close]
          (when
            (cancel)
            (let
              [dclose : rooted.Outcome
                (rooted.close-directory! (&mut reopened))]
              (return
                (SupportVerifyReport
                  false
                  (Cancelled)
                  -1
                  0
                  (merge-close-outcome agg-close dclose)
                  0))))
          (unless
            (rooted.ok? listing.status.operation)
            (let
              [why : StageFailureKind
                (match listing.status.operation
                  [(Cancelled) (Cancelled)]
                  [(LengthMismatch) (SupportExtraChild)]
                  [_ (RootedError listing.status.operation)])]
              [dclose : rooted.Outcome
                (rooted.close-directory! (&mut reopened))]
              (return
                (SupportVerifyReport
                  false
                  why
                  -1
                  0
                  (merge-close-outcome agg-close dclose)
                  0))))
          (when
            (> listing.count n)
            (let
              [dclose : rooted.Outcome
                (rooted.close-directory! (&mut reopened))]
              (return
                (SupportVerifyReport
                  false
                  (SupportExtraChild)
                  -1
                  0
                  (merge-close-outcome agg-close dclose)
                  0))))
          ;; Verify exact complete child set: no extra, duplicate, or missing
          ;; entries in the reopened support directory.
          (let
            [seen : (__tl_dyn-array bool) (__tl_make-array bool n)]
            [names-len : i64 (string.string-length (& listing.names))]
            [pos : i64 0]
            [parsed : i64 0]
            (for [i (iterator.range 0 n)]
              (set! (array-ref seen i) false))
            (while (< pos names-len)
              (let
                [end : i64 pos]
                (while (and
                  (< end names-len)
                  (!= (string.char-at (& listing.names) end) (cast 0 : char)))
                  (+= end 1))
                (let
                  [child : String
                    (string.substring (& listing.names) pos (- end pos))]
                  [idx : i64 (find-binding-by-name expected-bindings (& child))]
                  (when
                    (or (< idx 0) (array-ref seen idx))
                    (let
                      [dclose : rooted.Outcome
                        (rooted.close-directory! (&mut reopened))]
                      (return
                        (SupportVerifyReport
                          false
                          (SupportExtraChild)
                          idx
                          0
                          (merge-close-outcome agg-close dclose)
                          0))))
                  (set! (array-ref seen idx) true)
                  (+= parsed 1))
                (set! pos (+ end 1))))
            (when
              (!= parsed listing.count)
              (let
                [dclose : rooted.Outcome
                  (rooted.close-directory! (&mut reopened))]
                (return
                  (SupportVerifyReport
                    false
                    (if (< parsed n)
                      (SupportMissingChild)
                      (SupportExtraChild))
                    -1
                    0
                    (merge-close-outcome agg-close dclose)
                    0))))
            (for [i (iterator.range 0 n)]
              (unless
                (array-ref seen i)
                (let
                  [dclose : rooted.Outcome
                    (rooted.close-directory! (&mut reopened))]
                  (return
                    (SupportVerifyReport
                      false
                      (SupportMissingChild)
                      i
                      0
                      (merge-close-outcome agg-close dclose)
                      0))))))
          ;; Independently verify every declared child file in canonical order.
          (let
            [child-names : (__tl_dyn-array String) (__tl_make-array String n)]
            (for [i (iterator.range 0 n)]
              (let
                [b (& (array-ref (deref expected-bindings) i))]
                [ctx : i64
                  (if (< i (array-length (deref verifier-contexts)))
                    (array-ref (deref verifier-contexts) i)
                    0)]
                [fv : FileVerifyOutcome
                  (verify-support-file-with-buf!
                    (& reopened)
                    (& b.name)
                    b
                    ctx
                    buffer
                    component-verify
                    cancel
                    (and
                      (= i 0)
                      (match fault
                        [(SupportFaultCollisionChildReopenFailure) true]
                        [_ false]))
                    (and
                      (= i 0)
                      (match fault
                        [(SupportFaultCollisionChildReadFailure) true]
                        [_ false]))
                    (and
                      (= i 0)
                      (match fault
                        [(SupportFaultCollisionChildDigestMismatch) true]
                        [_ false]))
                    (and
                      (= i 0)
                      (match fault
                        [(SupportFaultCollisionChildModeMismatch) true]
                        [_ false]))
                    (and
                      (= i 0)
                      (match fault
                        [(SupportFaultCollisionChildVerifierReject) true]
                        [_ false]))
                    (and
                      (= i 0)
                      (match fault
                        [(SupportFaultCollisionCloseFailure) true]
                        [_ false])))]
                (set! agg-close (merge-close-outcome agg-close fv.close))
                (unless
                  fv.ok
                  (let
                    [dclose : rooted.Outcome
                      (rooted.close-directory! (&mut reopened))]
                    (return
                      (SupportVerifyReport
                        false
                        fv.failure
                        i
                        fv.verifier-code
                        (merge-close-outcome agg-close dclose)
                        0))))
                (set! (array-ref child-names i) (string.copy (& b.name)))))
            ;; Caller cross-artifact check on the reopened support directory.
            (let
              [cinput : CrossVerifyInput
                (CrossVerifyInput
                  true
                  (string.copy dir-name)
                  child-names
                  (copy-bindings expected-bindings))]
              [cdec : VerifierDecision
                (match fault
                  [(SupportFaultCollisionCrossVerifyReject)
                    (VerifierReject -7617)]
                  [_ (cross-verify (& cinput) (& reopened))])]
              (match cdec
                [(VerifierReject code)
                  (let
                    [dclose : rooted.Outcome
                      (rooted.close-directory! (&mut reopened))]
                    (return
                      (SupportVerifyReport
                        false
                        (CrossVerifierRejected code)
                        -1
                        code
                        (merge-close-outcome agg-close dclose)
                        0)))]
                [(VerifierAccept ctag)
                  (when
                    (and check-cross-tag? (!= ctag expected-cross-tag))
                    (let
                      [dclose : rooted.Outcome
                        (rooted.close-directory! (&mut reopened))]
                      (return
                        (SupportVerifyReport
                          false
                          (SupportVerifierTagMismatch)
                          -1
                          ctag
                          (merge-close-outcome agg-close dclose)
                          0))))
                  ;; Re-confirm `dir-name` under `parent` still names `reopened`.
                  (let
                    [id-check : rooted.Status
                      (rooted.directory-at parent dir-name (& reopened))]
                    (set!
                      agg-close
                      (merge-close-outcome agg-close id-check.close))
                    (unless
                      (rooted.ok? id-check.operation)
                      (let
                        [dclose : rooted.Outcome
                          (rooted.close-directory! (&mut reopened))]
                        (return
                          (SupportVerifyReport
                            false
                            (RootedError id-check.operation)
                            -1
                            0
                            (merge-close-outcome agg-close dclose)
                            0)))))
                  ;; When Namespace durability is requested on collision reuse,
                  ;; flush the reopened support directory before returning.
                  (when
                    flush-dir?
                    (let
                      [fl : rooted.Outcome
                        (match fault
                          [(SupportFaultSupportDirFlushFailure)
                            rooted.FlushFailure]
                          [(SupportFaultSupportDirFlushUnsupported)
                            rooted.Unsupported]
                          [_ (rooted.directory-flush! (& reopened) cancel)])]
                      (unless
                        (rooted.ok? fl)
                        (let
                          [why : StageFailureKind
                            (match fl
                              [(Cancelled) (Cancelled)]
                              [(Unsupported) (UnsupportedDurability)]
                              [_ (RootedError fl)])]
                          [dclose : rooted.Outcome
                            (rooted.close-directory! (&mut reopened))]
                          (return
                            (SupportVerifyReport
                              false
                              why
                              -1
                              0
                              (merge-close-outcome agg-close dclose)
                              0))))))
                  (let
                    [dclose-raw : rooted.Outcome
                      (rooted.close-directory! (&mut reopened))]
                    [dclose : rooted.Outcome
                      (match fault
                        [(SupportFaultCollisionCloseFailure)
                          (if (outcome-ok-or-closed? dclose-raw)
                            rooted.CloseFailure
                            dclose-raw)]
                        [_ dclose-raw])]
                    (SupportVerifyReport
                      true
                      (Ok)
                      -1
                      0
                      (merge-close-outcome agg-close dclose)
                      ctag))]))))))))

;: Independently reopen and verify an already-published immutable support
;: directory relative to a retained output root `parent` via #7530 without
;: reconstructing ambient paths.
(define (verify-published-support-directory!
  [parent : (& rooted.Directory)]
  [dir-name : (& str)]
  [expected-bindings : (& (__tl_dyn-array ComponentBinding))]
  [expected-cross-tag : i64]
  [component-verify
    : (-> (& vi VerifierInput) (&mut rd rooted.Reader) VerifierDecision)]
  [cross-verify
    : (-> (& ci CrossVerifyInput) (& dir rooted.Directory) VerifierDecision)]
  [cancel : (-> bool)]) : SupportVerifyReport
  (let
    [buf : byte_buf.ByteBuf
      (byte_buf.from-array (__tl_make-array u8 stream-buffer-bytes))]
    [ctxs : (__tl_dyn-array i64) (__tl_make-array i64 0)]
    [no-fault : SupportPublishFault (SupportFaultNone)]
    (verify-support-dir-with-buf!
      parent
      dir-name
      expected-bindings
      (& ctxs)
      true
      expected-cross-tag
      false
      (&mut buf)
      component-verify
      cross-verify
      cancel
      (& no-fault))))

;: Independently reopen and verify declared published immutable support files
;: relative to a retained output root `parent`.
(define (verify-published-support-files!
  [parent : (& rooted.Directory)]
  [targets : (& (__tl_dyn-array SupportFileTarget))]
  [expected-bindings : (& (__tl_dyn-array ComponentBinding))]
  [expected-cross-tag : i64]
  [component-verify
    : (-> (& vi VerifierInput) (&mut rd rooted.Reader) VerifierDecision)]
  [cross-verify
    : (-> (& ci CrossVerifyInput) (& dir rooted.Directory) VerifierDecision)]
  [cancel : (-> bool)]) : SupportVerifyReport
  (let
    [n : i64 (array-length (deref expected-bindings))]
    (when
      (or (<= n 0) (!= (array-length (deref targets)) n))
      (return
        (SupportVerifyReport
          false
          (SupportTargetRoleMismatch)
          -1
          0
          rooted.Closed
          0)))
    (let
      [ordered-names : (__tl_dyn-array String) (__tl_make-array String n)]
      [filled : (__tl_dyn-array bool) (__tl_make-array bool n)]
      (for [i (iterator.range 0 n)]
        (set! (array-ref filled i) false))
      (for [i (iterator.range 0 n)]
        (let
          [t (& (array-ref (deref targets) i))]
          [idx : i64 (find-binding-by-role expected-bindings (& t.role))]
          (when
            (or (< idx 0) (array-ref filled idx))
            (return
              (SupportVerifyReport
                false
                (SupportTargetRoleMismatch)
                i
                0
                rooted.Closed
                0)))
          (let
            [nc : StageFailureKind (validate-component-name (& t.name))]
            (unless
              (failure-ok? nc)
              (return (SupportVerifyReport false nc idx 0 rooted.Closed 0))))
          (set! (array-ref filled idx) true)
          (set! (array-ref ordered-names idx) (string.copy (& t.name)))))
      (let
        [buf : byte_buf.ByteBuf
          (byte_buf.from-array (__tl_make-array u8 stream-buffer-bytes))]
        [agg-close : rooted.Outcome rooted.Closed]
        (for [i (iterator.range 0 n)]
          (let
            [b (& (array-ref (deref expected-bindings) i))]
            [fv : FileVerifyOutcome
              (verify-support-file-with-buf!
                parent
                (& (array-ref ordered-names i))
                b
                0
                (&mut buf)
                component-verify
                cancel
                false
                false
                false
                false
                false
                false)]
            (set! agg-close (merge-close-outcome agg-close fv.close))
            (unless
              fv.ok
              (return
                (SupportVerifyReport
                  false
                  fv.failure
                  i
                  fv.verifier-code
                  agg-close
                  0)))))
        (let
          [cinput : CrossVerifyInput
            (CrossVerifyInput
              false
              ""
              ordered-names
              (copy-bindings expected-bindings))]
          (match (cross-verify (& cinput) parent)
            [(VerifierReject code)
              (SupportVerifyReport
                false
                (CrossVerifierRejected code)
                -1
                code
                agg-close
                0)]
            [(VerifierAccept ctag)
              (if (= ctag expected-cross-tag)
                (SupportVerifyReport true (Ok) -1 0 agg-close ctag)
                (SupportVerifyReport
                  false
                  (SupportVerifierTagMismatch)
                  -1
                  ctag
                  agg-close
                  0))]))))))

(define (make-support-report
  [status : SupportPublishStatus]
  [ownership : SupportOwnership]
  [primary : StageFailureKind]
  [component-index : i64]
  [readers-close : rooted.Outcome]
  [support-dir-flush : rooted.Outcome]
  [publish-op : rooted.Outcome]
  [publish-close : rooted.Outcome]
  [collision-detail : StageFailureKind]
  [collision-close : rooted.Outcome]
  [verifier-code : i64]
  [parent-flush : rooted.Outcome]
  [durability : Durability]
  [cross-tag : i64]
  [dispositions : (__tl_dyn-array SupportItemDisposition)]
  [cleanup : CleanupReport]) : SupportPublishReport
  (SupportPublishReport
    status
    ownership
    primary
    component-index
    readers-close
    support-dir-flush
    publish-op
    publish-close
    collision-detail
    collision-close
    verifier-code
    parent-flush
    durability
    cross-tag
    dispositions
    cleanup))

(define (copy-support-report [r : (& SupportPublishReport)]) : SupportPublishReport
  (SupportPublishReport
    (match r.status
      [(SupportInvalidStage) (SupportInvalidStage)]
      [(SupportPreFailure) (SupportPreFailure)]
      [(SupportPublishedFresh) (SupportPublishedFresh)]
      [(SupportReusedExisting) (SupportReusedExisting)]
      [(SupportPublishedMixed) (SupportPublishedMixed)]
      [(SupportConflictCorruptWinner) (SupportConflictCorruptWinner)]
      [(SupportDurabilityFailed) (SupportDurabilityFailed)])
    (copy-ownership (& r.ownership))
    (copy-failure-kind (& r.primary))
    r.component-index
    (copy-outcome (& r.readers-close))
    (copy-outcome (& r.support-dir-flush))
    (copy-outcome (& r.publish-operation))
    (copy-outcome (& r.publish-close))
    (copy-failure-kind (& r.collision-detail))
    (copy-outcome (& r.collision-close))
    r.verifier-code
    (copy-outcome (& r.parent-flush))
    (copy-durability (& r.durability-requested))
    r.cross-verifier-tag
    (copy-dispositions (& r.dispositions))
    (CleanupReport
      r.cleanup.attempted
      (copy-outcome (& r.cleanup.writer-close))
      (copy-outcome (& r.cleanup.readers-close))
      (copy-outcome (& r.cleanup.stage-identity))
      (copy-outcome (& r.cleanup.stage-identity-close))
      (copy-outcome (& r.cleanup.unlink-components))
      (copy-outcome (& r.cleanup.unlink-components-close))
      (copy-outcome (& r.cleanup.remove-stage))
      (copy-outcome (& r.cleanup.remove-stage-close))
      (copy-outcome (& r.cleanup.stage-close))
      (copy-outcome (& r.cleanup.parent-close)))))

(define (apply-support-cleanup-fault!
  [state : (&mut StageState)]
  [fault : (& SupportPublishFault)]) : unit
  (match fault
    [(SupportFaultCleanupUnlinkFailure)
      (set! state.fault (FaultCleanupUnlinkFailure))]
    [(SupportFaultCleanupRmdirFailure)
      (set! state.fault (FaultCleanupRmdirFailure))]
    [(SupportFaultCleanupCloseFailure)
      (set! state.fault (FaultCleanupCloseFailure))]
    [_ unit]))

;: Phase 4 -> Phase 5: consume a `VerifiedStage` and publish its immutable
;: supporting content (either one complete support directory or declared
;: immutable support files) using rooted no-replace operations.
;:
;: - Transfers ownership immediately upon no-replace success: no subsequent
;:   durability, cancellation, record, or cleanup failure may ever unlink the
;:   published support.
;: - On no-replace collision (`AlreadyExists`), reopens via #7530 / rooted
;:   reader, independently verifies kind, exact child set, lengths, digests,
;:   mode intents, component verifiers, and cross-artifact checks before reuse.
;: - Enforces durability ordering: support files (from #7614) -> support dir
;:   flush (when directory mode + Namespace) -> no-replace publish -> parent
;:   directory flush (when Namespace).
(define (publish-support!
  [stage : VerifiedStage]
  [request : (& req SupportPublishRequest)]
  [component-verify
    : (-> (& vi VerifierInput) (&mut rd rooted.Reader) VerifierDecision)]
  [cross-verify
    : (-> (& ci CrossVerifyInput) (& dir rooted.Directory) VerifierDecision)]
  [cancel : (-> bool)]) : PublishSupportResult
  (let
    [inner : StageInner stage.inner]
    [req-durability : Durability (copy-durability (& request.durability))]
    (when
      (or
        inner.state.closed
        inner.state.failed
        (match inner.state.phase
          [(PhaseVerified) false]
          [_ true]))
      (let
        [why : StageFailureKind
          (cond
            [inner.state.closed (StageClosed)]
            [inner.state.failed (StageFailed)]
            [else (WrongPhase)])]
        [clean : CleanupReport (cleanup-inner! (&mut inner))]
        (drop-stage-inner inner)
        (return
          (PublishSupportErr
            (make-support-report
              (SupportInvalidStage)
              (OwnershipPrivate)
              why
              -1
              rooted.Closed
              rooted.Closed
              rooted.Closed
              rooted.Closed
              (Ok)
              rooted.Closed
              0
              rooted.Closed
              req-durability
              0
              (__tl_make-array SupportItemDisposition 0)
              clean)))))
    (let
      [n : i64 (array-length inner.state.bindings)]
      (when
        (or
          (<= n 0)
          (!= (array-length inner.state.plan.specs) n)
          (!= (array-length inner.state.entries) n))
        (let
          [clean : CleanupReport (cleanup-inner! (&mut inner))]
          (drop-stage-inner inner)
          (return
            (PublishSupportErr
              (make-support-report
                (SupportInvalidStage)
                (OwnershipPrivate)
                (EmptyPlan)
                -1
                rooted.Closed
                rooted.Closed
                rooted.Closed
                rooted.Closed
                (Ok)
                rooted.Closed
                0
                rooted.Closed
                req-durability
                0
                (__tl_make-array SupportItemDisposition 0)
                clean)))))
      (let
        [disps : (__tl_dyn-array SupportItemDisposition)
          (make-initial-dispositions n)]
        [is-dir : bool false]
        [dir-name : String ""]
        [final-names : (__tl_dyn-array String) (__tl_make-array String n)]
        [ctxs : (__tl_dyn-array i64) (__tl_make-array i64 n)]
        [stage-child-names : (__tl_dyn-array String) (__tl_make-array String n)]
        (for [i (iterator.range 0 n)]
          (set!
            (array-ref ctxs i)
            (array-ref inner.state.plan.specs i).verifier-context)
          (set!
            (array-ref stage-child-names i)
            (string.copy (& (array-ref inner.state.bindings i).name))))
        ;; Validate target representation & canonical target names pre-publish.
        (match (& request.representation)
          [(SupportDirectory dname)
            (set! is-dir true)
            (set! dir-name (string.copy dname))
            (let
              [nc : StageFailureKind (validate-component-name (& dir-name))]
              (unless
                (failure-ok? nc)
                (let
                  [clean : CleanupReport (cleanup-inner! (&mut inner))]
                  (drop-stage-inner inner)
                  (return
                    (PublishSupportErr
                      (make-support-report
                        (SupportInvalidStage)
                        (OwnershipPrivate)
                        nc
                        -1
                        rooted.Closed
                        rooted.Closed
                        rooted.Closed
                        rooted.Closed
                        (Ok)
                        rooted.Closed
                        0
                        rooted.Closed
                        req-durability
                        0
                        disps
                        clean))))))
            (when
              (or
                (string.eq (& dir-name) (& inner.state.stage-name))
                (names-case-insensitive-eq?
                  (& dir-name)
                  (& inner.state.stage-name)))
              (let
                [clean : CleanupReport (cleanup-inner! (&mut inner))]
                (drop-stage-inner inner)
                (return
                  (PublishSupportErr
                    (make-support-report
                      (SupportInvalidStage)
                      (OwnershipPrivate)
                      (SupportNameCollidesWithStage)
                      -1
                      rooted.Closed
                      rooted.Closed
                      rooted.Closed
                      rooted.Closed
                      (Ok)
                      rooted.Closed
                      0
                      rooted.Closed
                      req-durability
                      0
                      disps
                      clean)))))
            (for [i (iterator.range 0 n)]
              (set!
                (array-ref final-names i)
                (string.copy (& (array-ref inner.state.bindings i).name))))]
          [(SupportFiles targets)
            (set! is-dir false)
            (when
              (!= (array-length targets) n)
              (let
                [clean : CleanupReport (cleanup-inner! (&mut inner))]
                (drop-stage-inner inner)
                (return
                  (PublishSupportErr
                    (make-support-report
                      (SupportInvalidStage)
                      (OwnershipPrivate)
                      (SupportTargetRoleMismatch)
                      -1
                      rooted.Closed
                      rooted.Closed
                      rooted.Closed
                      rooted.Closed
                      (Ok)
                      rooted.Closed
                      0
                      rooted.Closed
                      req-durability
                      0
                      disps
                      clean)))))
            (let
              [filled : (__tl_dyn-array bool) (__tl_make-array bool n)]
              (for [i (iterator.range 0 n)]
                (set! (array-ref filled i) false))
              (for [i (iterator.range 0 n)]
                (let
                  [t (& (array-ref targets i))]
                  [idx : i64
                    (find-binding-by-role (& inner.state.bindings) (& t.role))]
                  (when
                    (or (< idx 0) (array-ref filled idx))
                    (let
                      [clean : CleanupReport (cleanup-inner! (&mut inner))]
                      (drop-stage-inner inner)
                      (return
                        (PublishSupportErr
                          (make-support-report
                            (SupportInvalidStage)
                            (OwnershipPrivate)
                            (SupportTargetRoleMismatch)
                            i
                            rooted.Closed
                            rooted.Closed
                            rooted.Closed
                            rooted.Closed
                            (Ok)
                            rooted.Closed
                            0
                            rooted.Closed
                            req-durability
                            0
                            disps
                            clean)))))
                  (let
                    [nc : StageFailureKind (validate-component-name (& t.name))]
                    (unless
                      (failure-ok? nc)
                      (let
                        [clean : CleanupReport (cleanup-inner! (&mut inner))]
                        (drop-stage-inner inner)
                        (return
                          (PublishSupportErr
                            (make-support-report
                              (SupportInvalidStage)
                              (OwnershipPrivate)
                              nc
                              idx
                              rooted.Closed
                              rooted.Closed
                              rooted.Closed
                              rooted.Closed
                              (Ok)
                              rooted.Closed
                              0
                              rooted.Closed
                              req-durability
                              0
                              disps
                              clean))))))
                  (when
                    (or
                      (string.eq (& t.name) (& inner.state.stage-name))
                      (names-case-insensitive-eq?
                        (& t.name)
                        (& inner.state.stage-name)))
                    (let
                      [clean : CleanupReport (cleanup-inner! (&mut inner))]
                      (drop-stage-inner inner)
                      (return
                        (PublishSupportErr
                          (make-support-report
                            (SupportInvalidStage)
                            (OwnershipPrivate)
                            (SupportNameCollidesWithStage)
                            idx
                            rooted.Closed
                            rooted.Closed
                            rooted.Closed
                            rooted.Closed
                            (Ok)
                            rooted.Closed
                            0
                            rooted.Closed
                            req-durability
                            0
                            disps
                            clean)))))
                  (set! (array-ref filled idx) true)
                  (set! (array-ref final-names idx) (string.copy (& t.name)))))
              (for [i (iterator.range 0 n)]
                (for [j (iterator.range (+ i 1) n)]
                  (let
                    [ln (& (array-ref final-names i))]
                    [rn (& (array-ref final-names j))]
                    (when
                      (string.eq ln rn)
                      (let
                        [clean : CleanupReport (cleanup-inner! (&mut inner))]
                        (drop-stage-inner inner)
                        (return
                          (PublishSupportErr
                            (make-support-report
                              (SupportInvalidStage)
                              (OwnershipPrivate)
                              (SupportDuplicateTargetName)
                              j
                              rooted.Closed
                              rooted.Closed
                              rooted.Closed
                              rooted.Closed
                              (Ok)
                              rooted.Closed
                              0
                              rooted.Closed
                              req-durability
                              0
                              disps
                              clean)))))
                    (when
                      (names-case-insensitive-eq? ln rn)
                      (let
                        [clean : CleanupReport (cleanup-inner! (&mut inner))]
                        (drop-stage-inner inner)
                        (return
                          (PublishSupportErr
                            (make-support-report
                              (SupportInvalidStage)
                              (OwnershipPrivate)
                              (SupportCaseInsensitiveTargetCollision)
                              j
                              rooted.Closed
                              rooted.Closed
                              rooted.Closed
                              rooted.Closed
                              (Ok)
                              rooted.Closed
                              0
                              rooted.Closed
                              req-durability
                              0
                              disps
                              clean)))))))))])
        ;; Pre-publish durability checks (prevent silent downgrade):
        ;; 1. FileData/Namespace requires every staged support file to have
        ;;    flushed its data during #7614 sealing.
        ;; 2. Namespace fails pre-publish where unsupported (e.g. Windows).
        (when
          (durability-flush? (copy-durability (& req-durability)))
          (for [i (iterator.range 0 n)]
            (unless
              (durability-flush?
                (copy-durability
                  (& (array-ref inner.state.plan.specs i).durability)))
              (let
                [clean : CleanupReport (cleanup-inner! (&mut inner))]
                (drop-stage-inner inner)
                (return
                  (PublishSupportErr
                    (make-support-report
                      (SupportInvalidStage)
                      (OwnershipPrivate)
                      (DurabilityNotSatisfied)
                      i
                      rooted.Closed
                      rooted.Closed
                      rooted.Closed
                      rooted.Closed
                      (Ok)
                      rooted.Closed
                      0
                      rooted.Closed
                      req-durability
                      0
                      disps
                      clean)))))))
        (when
          (namespace-durability? (& req-durability))
          (when
            (match request.fault
              [(SupportFaultUnsupportedNamespace) true]
              [_ false])
            (let
              [clean : CleanupReport (cleanup-inner! (&mut inner))]
              (drop-stage-inner inner)
              (return
                (PublishSupportErr
                  (make-support-report
                    (SupportInvalidStage)
                    (OwnershipPrivate)
                    (UnsupportedDurability)
                    -1
                    rooted.Closed
                    rooted.Closed
                    rooted.Closed
                    rooted.Closed
                    (Ok)
                    rooted.Closed
                    0
                    rooted.Closed
                    req-durability
                    0
                    disps
                    clean)))))
          (cfg
            windows
            (let
              [probe : rooted.Outcome
                (rooted.directory-flush!
                  (state-parent (& inner.state))
                  rooted.never-cancelled)]
              (unless
                (rooted.ok? probe)
                (let
                  [status : SupportPublishStatus
                    (match probe
                      [(Unsupported) (SupportInvalidStage)]
                      [_ (SupportPreFailure)])]
                  [why : StageFailureKind
                    (match probe
                      [(Unsupported) (UnsupportedDurability)]
                      [_ (RootedError probe)])]
                  [clean : CleanupReport (cleanup-inner! (&mut inner))]
                  (drop-stage-inner inner)
                  (return
                    (PublishSupportErr
                      (make-support-report
                        status
                        (OwnershipPrivate)
                        why
                        -1
                        rooted.Closed
                        rooted.Closed
                        rooted.Closed
                        rooted.Closed
                        (Ok)
                        rooted.Closed
                        0
                        rooted.Closed
                        req-durability
                        0
                        disps
                        clean))))))
            unit))
        (when
          (cancel)
          (let
            [clean : CleanupReport (cleanup-inner! (&mut inner))]
            (drop-stage-inner inner)
            (return
              (PublishSupportErr
                (make-support-report
                  (SupportPreFailure)
                  (OwnershipPrivate)
                  (Cancelled)
                  -1
                  rooted.Closed
                  rooted.Closed
                  rooted.Closed
                  rooted.Closed
                  (Ok)
                  rooted.Closed
                  0
                  rooted.Closed
                  req-durability
                  0
                  disps
                  clean)))))
        ;; Revalidate private stage identity under retained parent.
        (let
          [id-status : rooted.Status
            (rooted.directory-at
              (state-parent (& inner.state))
              (& inner.state.stage-name)
              (state-stage (& inner.state)))]
          (unless
            (and (rooted.ok? id-status.operation) (rooted.ok? id-status.close))
            (let
              [why : StageFailureKind
                (if (rooted.ok? id-status.operation)
                  (RootedError id-status.close)
                  (RootedError id-status.operation))]
              [clean : CleanupReport
                (if is-dir
                  (cleanup-inner-requiring-stage-identity! (&mut inner))
                  (cleanup-inner! (&mut inner)))]
              (drop-stage-inner inner)
              (return
                (PublishSupportErr
                  (make-support-report
                    (SupportPreFailure)
                    (OwnershipPrivate)
                    why
                    -1
                    rooted.Closed
                    rooted.Closed
                    rooted.Closed
                    rooted.Closed
                    (Ok)
                    rooted.Closed
                    0
                    rooted.Closed
                    req-durability
                    0
                    disps
                    clean))))))
        ;; Confirm both retained directories admit rooted publication.
        (let
          [parent-vol : rooted.Outcome
            (match request.fault
              [(SupportFaultUnsupportedVolume) rooted.Unsupported]
              [_ (rooted.publication-volume (state-parent (& inner.state)))])]
          [stage-vol : rooted.Outcome
            (if (rooted.ok? parent-vol)
              (rooted.publication-volume (state-stage (& inner.state)))
              parent-vol)]
          (unless
            (and (rooted.ok? parent-vol) (rooted.ok? stage-vol))
            (let
              [why : StageFailureKind
                (RootedError
                  (if (rooted.ok? parent-vol)
                    stage-vol
                    parent-vol))]
              [clean : CleanupReport
                (if is-dir
                  (cleanup-inner-requiring-stage-identity! (&mut inner))
                  (cleanup-inner! (&mut inner)))]
              (drop-stage-inner inner)
              (return
                (PublishSupportErr
                  (make-support-report
                    (SupportPreFailure)
                    (OwnershipPrivate)
                    why
                    -1
                    rooted.Closed
                    rooted.Closed
                    rooted.Closed
                    rooted.Closed
                    (Ok)
                    rooted.Closed
                    0
                    rooted.Closed
                    req-durability
                    0
                    disps
                    clean))))))
        ;; Close every live verified Reader inside `stage` BEFORE flushing or
        ;; publishing (required on Windows NTFS so renaming the stage directory
        ;; never fails with EACCES / PermissionDenied).
        (let
          [readers-close-raw : rooted.Outcome
            (close-reader-table! (&mut inner.state.readers))]
          [readers-close : rooted.Outcome
            (match request.fault
              [(SupportFaultReadersCloseFailure)
                (if (outcome-ok-or-closed? readers-close-raw)
                  rooted.CloseFailure
                  readers-close-raw)]
              [_ readers-close-raw])]
          (unless
            (outcome-ok-or-closed? readers-close)
            (let
              [clean : CleanupReport
                (if is-dir
                  (cleanup-inner-requiring-stage-identity! (&mut inner))
                  (cleanup-inner! (&mut inner)))]
              (drop-stage-inner inner)
              (return
                (PublishSupportErr
                  (make-support-report
                    (SupportPreFailure)
                    (OwnershipPrivate)
                    (RootedError readers-close)
                    -1
                    readers-close
                    rooted.Closed
                    rooted.Closed
                    rooted.Closed
                    (Ok)
                    rooted.Closed
                    0
                    rooted.Closed
                    req-durability
                    0
                    disps
                    clean)))))
          ;; Caller cross-artifact verification against the private stage.
          (let
            [pre-cross-input : CrossVerifyInput
              (CrossVerifyInput
                is-dir
                (string.copy (& dir-name))
                stage-child-names
                (copy-bindings (& inner.state.bindings)))]
            [pre-cross-dec : VerifierDecision
              (match request.fault
                [(SupportFaultCrossVerifyReject) (VerifierReject -7616)]
                [_
                  (cross-verify
                    (& pre-cross-input)
                    (state-stage (& inner.state)))])]
            [expected-cross-tag : i64 0]
            (match pre-cross-dec
              [(VerifierReject code)
                (let
                  [clean : CleanupReport
                    (if is-dir
                      (cleanup-inner-requiring-stage-identity! (&mut inner))
                      (cleanup-inner! (&mut inner)))]
                  (drop-stage-inner inner)
                  (return
                    (PublishSupportErr
                      (make-support-report
                        (SupportPreFailure)
                        (OwnershipPrivate)
                        (CrossVerifierRejected code)
                        -1
                        readers-close
                        rooted.Closed
                        rooted.Closed
                        rooted.Closed
                        (Ok)
                        rooted.Closed
                        code
                        rooted.Closed
                        req-durability
                        0
                        disps
                        clean))))]
              [(VerifierAccept ctag) (set! expected-cross-tag ctag)])
            (if is-dir
              ;; ============================================================
              ;; Mode A: Complete Immutable Support Directory (no-replace)
              ;; ============================================================
              (let
                [support-dir-flush : rooted.Outcome rooted.Closed]
                (when
                  (namespace-durability? (& req-durability))
                  (set!
                    support-dir-flush
                    (match request.fault
                      [(SupportFaultSupportDirFlushFailure) rooted.FlushFailure]
                      [(SupportFaultSupportDirFlushUnsupported)
                        rooted.Unsupported]
                      [_
                        (rooted.directory-flush!
                          (state-stage (& inner.state))
                          cancel)]))
                  (unless
                    (rooted.ok? support-dir-flush)
                    (let
                      [why : StageFailureKind
                        (match support-dir-flush
                          [(Cancelled) (Cancelled)]
                          [(Unsupported) (UnsupportedDurability)]
                          [_ (RootedError support-dir-flush)])]
                      [clean : CleanupReport
                        (cleanup-inner-requiring-stage-identity! (&mut inner))]
                      (drop-stage-inner inner)
                      (return
                        (PublishSupportErr
                          (make-support-report
                            (SupportPreFailure)
                            (OwnershipPrivate)
                            why
                            -1
                            readers-close
                            support-dir-flush
                            rooted.Closed
                            rooted.Closed
                            (Ok)
                            rooted.Closed
                            0
                            rooted.Closed
                            req-durability
                            expected-cross-tag
                            disps
                            clean))))))
                (when
                  (cancel)
                  (let
                    [clean : CleanupReport
                      (cleanup-inner-requiring-stage-identity! (&mut inner))]
                    (drop-stage-inner inner)
                    (return
                      (PublishSupportErr
                        (make-support-report
                          (SupportPreFailure)
                          (OwnershipPrivate)
                          (Cancelled)
                          -1
                          readers-close
                          support-dir-flush
                          rooted.Closed
                          rooted.Closed
                          (Ok)
                          rooted.Closed
                          0
                          rooted.Closed
                          req-durability
                          expected-cross-tag
                          disps
                          clean)))))
                ;; Linearization point: rooted no-replace directory publish.
                ;; On Linux, revalidate stage identity pre-publish and issue
                ;; `publish-entry!` (`renameat2(RENAME_NOREPLACE)`) directly so
                ;; publication is a single non-retracting linearization point
                ;; with no post-rename observation open or move-back.
                ;; On Windows, keep handle-based `publish-directory!` (which has
                ;; no move-back).
                (let
                  [taken-stage : (Tuple bool rooted.Directory)
                    (__tl_array-take!
                      inner.state.dirs.slots
                      inner.state.dirs.live
                      1)]
                  [stage-dir : rooted.Directory (tuple-ref taken-stage 1)]
                  [stage-name-copy : String
                    (string.copy (& inner.state.stage-name))]
                  [pub : rooted.Mutation
                    (match request.fault
                      [(SupportFaultPublishAlreadyExists)
                        (rooted.Mutation
                          rooted.AlreadyExists
                          rooted.Closed
                          rooted.Closed)]
                      [(SupportFaultPublishUnsupported)
                        (rooted.Mutation
                          rooted.Unsupported
                          rooted.Closed
                          rooted.Closed)]
                      [(SupportFaultPublishCrossDevice)
                        (rooted.Mutation
                          rooted.CrossDevice
                          rooted.Closed
                          rooted.Closed)]
                      [(SupportFaultPublishPermissionDenied)
                        (rooted.Mutation
                          rooted.PermissionDenied
                          rooted.Closed
                          rooted.Closed)]
                      [(SupportFaultPublishIoFailure)
                        (rooted.Mutation
                          rooted.IoFailure
                          rooted.Closed
                          rooted.Closed)]
                      [_
                        (cfg
                          windows
                          (rooted.publish-directory!
                            (state-parent (& inner.state))
                            (& stage-name-copy)
                            (&mut stage-dir)
                            (state-parent (& inner.state))
                            (& dir-name)
                            cancel)
                          (let
                            [pre-id : rooted.Status
                              (rooted.directory-at
                                (state-parent (& inner.state))
                                (& stage-name-copy)
                                (& stage-dir))]
                            (if (and
                              (rooted.ok? pre-id.operation)
                              (outcome-ok-or-closed? pre-id.close))
                              (rooted.publish-entry!
                                (state-parent (& inner.state))
                                (& stage-name-copy)
                                (state-parent (& inner.state))
                                (& dir-name)
                                cancel)
                              (rooted.Mutation
                                (if (rooted.ok? pre-id.operation)
                                  pre-id.close
                                  pre-id.operation)
                                rooted.Closed
                                pre-id.close))))])]
                  [pub-close : rooted.Outcome
                    (match request.fault
                      [(SupportFaultPublishCloseFailure)
                        (if (outcome-ok-or-closed? pub.close)
                          rooted.CloseFailure
                          pub.close)]
                      [_ pub.close])]
                  (cond
                    ;; Fresh no-replace publication succeeded!
                    [(rooted.ok? pub.operation)
                      ;; IMMEDIATE PRIVATE-TO-SHARED OWNERSHIP TRANSFER:
                      ;; Clear stage-created and every entry's created bit so
                      ;; no later failure or cleanup pass can unlink support.
                      (set! inner.state.stage-created false)
                      (for [i (iterator.range 0 n)]
                        (let
                          [prev : StagedEntry (array-ref inner.state.entries i)]
                          (set!
                            (array-ref inner.state.entries i)
                            (StagedEntry
                              prev.state
                              false
                              prev.length
                              prev.digest
                              prev.has-digest))
                          (set! (array-ref disps i) (ItemPublished))))
                      (apply-support-cleanup-fault!
                        (&mut inner.state)
                        (& request.fault))
                      ;; Release our handle to the now-shared support directory
                      ;; cleanly without ever calling `cleanup-with-stage-dir!`,
                      ;; keeping `parent` (slot 0) open.
                      (let
                        [clean : CleanupReport
                          (close-published-stage-dir!
                            (&mut inner.state)
                            stage-dir)]
                        [parent-flush : rooted.Outcome rooted.Closed]
                        (when
                          (namespace-durability? (& req-durability))
                          (set!
                            parent-flush
                            (match request.fault
                              [(SupportFaultParentFlushFailure)
                                rooted.FlushFailure]
                              [(SupportFaultParentFlushUnsupported)
                                rooted.Unsupported]
                              [_
                                (rooted.directory-flush!
                                  (state-parent (& inner.state))
                                  cancel)]))
                          (unless
                            (rooted.ok? parent-flush)
                            ;; Support is ALREADY published and shared! Close
                            ;; parent only; NEVER unlink published support.
                            (let
                              [pclose : rooted.Outcome
                                (close-dir-slot! (&mut inner.state.dirs) 0)]
                              [full-clean : CleanupReport
                                (CleanupReport
                                  clean.attempted
                                  clean.writer-close
                                  clean.readers-close
                                  clean.stage-identity
                                  clean.stage-identity-close
                                  clean.unlink-components
                                  clean.unlink-components-close
                                  clean.remove-stage
                                  clean.remove-stage-close
                                  clean.stage-close
                                  pclose)]
                              [why : StageFailureKind
                                (match parent-flush
                                  [(Cancelled) (Cancelled)]
                                  [(Unsupported) (UnsupportedDurability)]
                                  [_ (RootedError parent-flush)])]
                              (drop-stage-inner inner)
                              (return
                                (PublishSupportErr
                                  (make-support-report
                                    (SupportDurabilityFailed)
                                    (OwnershipSharedPublished)
                                    why
                                    -1
                                    readers-close
                                    support-dir-flush
                                    pub.operation
                                    pub-close
                                    (Ok)
                                    rooted.Closed
                                    0
                                    parent-flush
                                    req-durability
                                    expected-cross-tag
                                    disps
                                    full-clean))))))
                        (let
                          [taken-parent : (Tuple bool rooted.Directory)
                            (__tl_array-take!
                              inner.state.dirs.slots
                              inner.state.dirs.live
                              0)]
                          [report : SupportPublishReport
                            (make-support-report
                              (SupportPublishedFresh)
                              (OwnershipSharedPublished)
                              (Ok)
                              -1
                              readers-close
                              support-dir-flush
                              pub.operation
                              pub-close
                              (Ok)
                              rooted.Closed
                              0
                              parent-flush
                              req-durability
                              expected-cross-tag
                              disps
                              clean)]
                          [pdirs : StageDirTable (empty-dir-table)]
                          (when
                            (tuple-ref taken-parent 0)
                            (__tl_array-push!
                              pdirs.slots
                              (tuple-ref taken-parent 1))
                            (__tl_array-push! pdirs.live true))
                          (let
                            [pub-state : PublishedSupportState
                              (PublishedSupportState
                                false
                                true
                                dir-name
                                (string.copy (& inner.state.stage-name))
                                (OwnershipSharedPublished)
                                req-durability
                                expected-cross-tag
                                pdirs
                                (copy-bindings (& inner.state.bindings))
                                final-names
                                (copy-dispositions (& report.dispositions))
                                report)]
                            (drop-stage-inner inner)
                            (PublishSupportOk
                              (PublishedSupport
                                (PublishedSupportInner pub-state))))))]
                    ;; No-replace collision: reopen existing directory via #7530
                    ;; and independently verify every child + cross-artifact check.
                    [(match pub.operation
                        [(AlreadyExists) true]
                        [_ false])
                      (let
                        [vrep : SupportVerifyReport
                          (verify-support-dir-with-buf!
                            (& (array-ref inner.state.dirs.slots 0))
                            (& dir-name)
                            (& inner.state.bindings)
                            (& ctxs)
                            true
                            expected-cross-tag
                            (namespace-durability? (& req-durability))
                            (&mut inner.state.buffer)
                            component-verify
                            cross-verify
                            cancel
                            (& request.fault))]
                        (unless
                          vrep.ok
                          (when
                            (and
                              (>= vrep.component-index 0)
                              (< vrep.component-index n))
                            (set!
                              (array-ref disps vrep.component-index)
                              (if (collision-failure-is-conflict?
                                (& vrep.failure))
                                (ItemConflict)
                                (ItemFailed))))
                          (apply-support-cleanup-fault!
                            (&mut inner.state)
                            (& request.fault))
                          (let
                            [status : SupportPublishStatus
                              (if (collision-failure-is-conflict?
                                (& vrep.failure))
                                (SupportConflictCorruptWinner)
                                (SupportPreFailure))]
                            [clean : CleanupReport
                              (cleanup-with-stage-dir!
                                (&mut inner.state)
                                true
                                stage-dir
                                true
                                true)]
                            (drop-stage-inner inner)
                            (return
                              (PublishSupportErr
                                (make-support-report
                                  status
                                  (OwnershipPrivate)
                                  (copy-failure-kind (& vrep.failure))
                                  vrep.component-index
                                  readers-close
                                  support-dir-flush
                                  pub.operation
                                  pub-close
                                  vrep.failure
                                  vrep.close
                                  vrep.verifier-code
                                  rooted.Closed
                                  req-durability
                                  expected-cross-tag
                                  disps
                                  clean)))))
                        ;; Exact verified match! Reuse existing immutable winner
                        ;; and clean up ONLY our still-private stage directory.
                        (for [i (iterator.range 0 n)]
                          (set! (array-ref disps i) (ItemReused)))
                        (apply-support-cleanup-fault!
                          (&mut inner.state)
                          (& request.fault))
                        (let
                          [clean : CleanupReport
                            (cleanup-with-stage-dir!
                              (&mut inner.state)
                              true
                              stage-dir
                              false
                              true)]
                          [parent-flush : rooted.Outcome rooted.Closed]
                          (when
                            (namespace-durability? (& req-durability))
                            (set!
                              parent-flush
                              (match request.fault
                                [(SupportFaultParentFlushFailure)
                                  rooted.FlushFailure]
                                [(SupportFaultParentFlushUnsupported)
                                  rooted.Unsupported]
                                [_
                                  (rooted.directory-flush!
                                    (state-parent (& inner.state))
                                    cancel)]))
                            (unless
                              (rooted.ok? parent-flush)
                              (let
                                [pclose : rooted.Outcome
                                  (close-dir-slot! (&mut inner.state.dirs) 0)]
                                [full-clean : CleanupReport
                                  (CleanupReport
                                    clean.attempted
                                    clean.writer-close
                                    clean.readers-close
                                    clean.stage-identity
                                    clean.stage-identity-close
                                    clean.unlink-components
                                    clean.unlink-components-close
                                    clean.remove-stage
                                    clean.remove-stage-close
                                    clean.stage-close
                                    pclose)]
                                [why : StageFailureKind
                                  (match parent-flush
                                    [(Cancelled) (Cancelled)]
                                    [(Unsupported) (UnsupportedDurability)]
                                    [_ (RootedError parent-flush)])]
                                (drop-stage-inner inner)
                                (return
                                  (PublishSupportErr
                                    (make-support-report
                                      (SupportDurabilityFailed)
                                      (OwnershipSharedReused)
                                      why
                                      -1
                                      readers-close
                                      support-dir-flush
                                      pub.operation
                                      pub-close
                                      (Ok)
                                      vrep.close
                                      0
                                      parent-flush
                                      req-durability
                                      expected-cross-tag
                                      disps
                                      full-clean))))))
                          (let
                            [taken-parent : (Tuple bool rooted.Directory)
                              (__tl_array-take!
                                inner.state.dirs.slots
                                inner.state.dirs.live
                                0)]
                            [report : SupportPublishReport
                              (make-support-report
                                (SupportReusedExisting)
                                (OwnershipSharedReused)
                                (Ok)
                                -1
                                readers-close
                                support-dir-flush
                                pub.operation
                                pub-close
                                (Ok)
                                vrep.close
                                0
                                parent-flush
                                req-durability
                                expected-cross-tag
                                disps
                                clean)]
                            [pdirs : StageDirTable (empty-dir-table)]
                            (when
                              (tuple-ref taken-parent 0)
                              (__tl_array-push!
                                pdirs.slots
                                (tuple-ref taken-parent 1))
                              (__tl_array-push! pdirs.live true))
                            (let
                              [pub-state : PublishedSupportState
                                (PublishedSupportState
                                  false
                                  true
                                  dir-name
                                  (string.copy (& inner.state.stage-name))
                                  (OwnershipSharedReused)
                                  req-durability
                                  expected-cross-tag
                                  pdirs
                                  (copy-bindings (& inner.state.bindings))
                                  final-names
                                  (copy-dispositions (& report.dispositions))
                                  report)]
                              (drop-stage-inner inner)
                              (PublishSupportOk
                                (PublishedSupport
                                  (PublishedSupportInner pub-state)))))))]
                    ;; Pre-publish error (support directory was never published).
                    [else
                      (let
                        [why : StageFailureKind
                          (match pub.operation
                            [(Cancelled) (Cancelled)]
                            [_ (RootedError pub.operation)])]
                        [clean : CleanupReport
                          (cleanup-with-stage-dir!
                            (&mut inner.state)
                            true
                            stage-dir
                            true
                            true)]
                        (drop-stage-inner inner)
                        (PublishSupportErr
                          (make-support-report
                            (SupportPreFailure)
                            (OwnershipPrivate)
                            why
                            -1
                            readers-close
                            support-dir-flush
                            pub.operation
                            pub-close
                            (Ok)
                            rooted.Closed
                            0
                            rooted.Closed
                            req-durability
                            expected-cross-tag
                            disps
                            clean)))])))
              ;; ============================================================
              ;; Mode B: Declared Immutable Support Files (no-replace)
              ;; ============================================================
              (let
                [published-count : i64 0]
                [reused-count : i64 0]
                [fail-idx : i64 -1]
                [fail-kind : StageFailureKind (Ok)]
                [fail-status : SupportPublishStatus (SupportPreFailure)]
                [fail-vcode : i64 0]
                [last-pub-op : rooted.Outcome rooted.Closed]
                [agg-pub-close : rooted.Outcome rooted.Closed]
                [col-detail : StageFailureKind (Ok)]
                [agg-col-close : rooted.Outcome rooted.Closed]
                (for [i (iterator.range 0 n)]
                  (when
                    (cancel)
                    (set! fail-idx i)
                    (set! fail-kind (Cancelled))
                    (set! fail-status (SupportPreFailure))
                    (set! (array-ref disps i) (ItemFailed))
                    (break))
                  (let
                    [spec-name : String
                      (string.copy
                        (& (array-ref inner.state.plan.specs i).name))]
                    [target-name : String
                      (string.copy (& (array-ref final-names i)))]
                    [pub : rooted.Mutation
                      (if (= i 0)
                        (match request.fault
                          [(SupportFaultPublishAlreadyExists)
                            (rooted.Mutation
                              rooted.AlreadyExists
                              rooted.Closed
                              rooted.Closed)]
                          [(SupportFaultPublishUnsupported)
                            (rooted.Mutation
                              rooted.Unsupported
                              rooted.Closed
                              rooted.Closed)]
                          [(SupportFaultPublishCrossDevice)
                            (rooted.Mutation
                              rooted.CrossDevice
                              rooted.Closed
                              rooted.Closed)]
                          [(SupportFaultPublishPermissionDenied)
                            (rooted.Mutation
                              rooted.PermissionDenied
                              rooted.Closed
                              rooted.Closed)]
                          [(SupportFaultPublishIoFailure)
                            (rooted.Mutation
                              rooted.IoFailure
                              rooted.Closed
                              rooted.Closed)]
                          [_
                            (rooted.publish-entry!
                              (state-stage (& inner.state))
                              (& spec-name)
                              (state-parent (& inner.state))
                              (& target-name)
                              cancel)])
                        (rooted.publish-entry!
                          (state-stage (& inner.state))
                          (& spec-name)
                          (state-parent (& inner.state))
                          (& target-name)
                          cancel))]
                    [pclose : rooted.Outcome
                      (if (= i 0)
                        (match request.fault
                          [(SupportFaultPublishCloseFailure)
                            (if (outcome-ok-or-closed? pub.close)
                              rooted.CloseFailure
                              pub.close)]
                          [_ pub.close])
                        pub.close)]
                    (set! last-pub-op pub.operation)
                    (set!
                      agg-pub-close
                      (merge-close-outcome agg-pub-close pclose))
                    (cond
                      [(rooted.ok? pub.operation)
                        ;; IMMEDIATE PER-ITEM OWNERSHIP TRANSFER:
                        ;; Never unlink `parent / target-name` on later failure!
                        (let
                          [prev : StagedEntry (array-ref inner.state.entries i)]
                          (set!
                            (array-ref inner.state.entries i)
                            (StagedEntry
                              prev.state
                              false
                              prev.length
                              prev.digest
                              prev.has-digest)))
                        (set! (array-ref disps i) (ItemPublished))
                        (+= published-count 1)]
                      [(match pub.operation
                          [(AlreadyExists) true]
                          [_ false])
                        ;; Collision: keep our staged copy private for cleanup,
                        ;; reopen and independently verify `parent / target-name`.
                        (let
                          [b (& (array-ref inner.state.bindings i))]
                          [ctx : i64 (array-ref ctxs i)]
                          [fv : FileVerifyOutcome
                            (verify-support-file-with-buf!
                              (& (array-ref inner.state.dirs.slots 0))
                              (& target-name)
                              b
                              ctx
                              (&mut inner.state.buffer)
                              component-verify
                              cancel
                              (match request.fault
                                [(SupportFaultCollisionReopenFailure) true]
                                [(SupportFaultCollisionChildReopenFailure) true]
                                [_ false])
                              (match request.fault
                                [(SupportFaultCollisionChildReadFailure) true]
                                [_ false])
                              (match request.fault
                                [(SupportFaultCollisionChildDigestMismatch)
                                  true]
                                [_ false])
                              (match request.fault
                                [(SupportFaultCollisionChildModeMismatch) true]
                                [_ false])
                              (match request.fault
                                [(SupportFaultCollisionChildVerifierReject)
                                  true]
                                [_ false])
                              (match request.fault
                                [(SupportFaultCollisionCloseFailure) true]
                                [_ false]))]
                          (set!
                            agg-col-close
                            (merge-close-outcome agg-col-close fv.close))
                          (if fv.ok
                            (begin
                              (set! (array-ref disps i) (ItemReused))
                              (+= reused-count 1))
                            (begin
                              (set! fail-idx i)
                              (set!
                                fail-kind
                                (copy-failure-kind (& fv.failure)))
                              (set! col-detail fv.failure)
                              (set! fail-vcode fv.verifier-code)
                              (set!
                                fail-status
                                (if (collision-failure-is-conflict?
                                  (& col-detail))
                                  (SupportConflictCorruptWinner)
                                  (SupportPreFailure)))
                              (set!
                                (array-ref disps i)
                                (if (collision-failure-is-conflict?
                                  (& col-detail))
                                  (ItemConflict)
                                  (ItemFailed)))
                              (break))))]
                      [else
                        (set! fail-idx i)
                        (set!
                          fail-kind
                          (match pub.operation
                            [(Cancelled) (Cancelled)]
                            [_ (RootedError pub.operation)]))
                        (set! fail-status (SupportPreFailure))
                        (set! (array-ref disps i) (ItemFailed))
                        (break)])))
                ;; If any component failed or conflicted, clean up ONLY still-
                ;; private entries in `stage`; NEVER unlink published files!
                (when
                  (not (failure-ok? (copy-failure-kind (& fail-kind))))
                  (apply-support-cleanup-fault!
                    (&mut inner.state)
                    (& request.fault))
                  (let
                    [own : SupportOwnership
                      (if (> (+ published-count reused-count) 0)
                        (OwnershipSharedPartial)
                        (OwnershipPrivate))]
                    [clean : CleanupReport (cleanup-inner! (&mut inner))]
                    (drop-stage-inner inner)
                    (return
                      (PublishSupportErr
                        (make-support-report
                          fail-status
                          own
                          fail-kind
                          fail-idx
                          readers-close
                          rooted.Closed
                          last-pub-op
                          agg-pub-close
                          col-detail
                          agg-col-close
                          fail-vcode
                          rooted.Closed
                          req-durability
                          expected-cross-tag
                          disps
                          clean)))))
                ;; All declared files are published or reused; if any collision
                ;; was reused, run cross-artifact validation against `parent`.
                (when
                  (> reused-count 0)
                  (let
                    [post-cinput : CrossVerifyInput
                      (CrossVerifyInput
                        false
                        ""
                        (copy-strings (& final-names))
                        (copy-bindings (& inner.state.bindings)))]
                    [post-cdec : VerifierDecision
                      (match request.fault
                        [(SupportFaultCollisionCrossVerifyReject)
                          (VerifierReject -7617)]
                        [_
                          (cross-verify
                            (& post-cinput)
                            (state-parent (& inner.state)))])]
                    (match post-cdec
                      [(VerifierReject code)
                        (apply-support-cleanup-fault!
                          (&mut inner.state)
                          (& request.fault))
                        (let
                          [own : SupportOwnership
                            (cond
                              [(and (> published-count 0) (> reused-count 0))
                                (OwnershipSharedMixed)]
                              [(> reused-count 0) (OwnershipSharedReused)]
                              [else (OwnershipSharedPublished)])]
                          [clean : CleanupReport (cleanup-inner! (&mut inner))]
                          (drop-stage-inner inner)
                          (return
                            (PublishSupportErr
                              (make-support-report
                                (SupportConflictCorruptWinner)
                                own
                                (CrossVerifierRejected code)
                                -1
                                readers-close
                                rooted.Closed
                                last-pub-op
                                agg-pub-close
                                (CrossVerifierRejected code)
                                agg-col-close
                                code
                                rooted.Closed
                                req-durability
                                expected-cross-tag
                                disps
                                clean))))]
                      [(VerifierAccept ctag)
                        (unless
                          (= ctag expected-cross-tag)
                          (apply-support-cleanup-fault!
                            (&mut inner.state)
                            (& request.fault))
                          (let
                            [own : SupportOwnership
                              (cond
                                [(and (> published-count 0) (> reused-count 0))
                                  (OwnershipSharedMixed)]
                                [(> reused-count 0) (OwnershipSharedReused)]
                                [else (OwnershipSharedPublished)])]
                            [clean : CleanupReport
                              (cleanup-inner! (&mut inner))]
                            (drop-stage-inner inner)
                            (return
                              (PublishSupportErr
                                (make-support-report
                                  (SupportConflictCorruptWinner)
                                  own
                                  (SupportVerifierTagMismatch)
                                  -1
                                  readers-close
                                  rooted.Closed
                                  last-pub-op
                                  agg-pub-close
                                  (SupportVerifierTagMismatch)
                                  agg-col-close
                                  ctag
                                  rooted.Closed
                                  req-durability
                                  expected-cross-tag
                                  disps
                                  clean)))))])))
                (let
                  [own : SupportOwnership
                    (cond
                      [(and (> published-count 0) (= reused-count 0))
                        (OwnershipSharedPublished)]
                      [(and (= published-count 0) (> reused-count 0))
                        (OwnershipSharedReused)]
                      [else (OwnershipSharedMixed)])]
                  [ok-status : SupportPublishStatus
                    (cond
                      [(and (> published-count 0) (= reused-count 0))
                        (SupportPublishedFresh)]
                      [(and (= published-count 0) (> reused-count 0))
                        (SupportReusedExisting)]
                      [else (SupportPublishedMixed)])]
                  (apply-support-cleanup-fault!
                    (&mut inner.state)
                    (& request.fault))
                  ;; Clean up ONLY our still-private stage (unlinks any reused
                  ;; collision copies inside `stage`, removes empty `stage`,
                  ;; keeps `parent` open).
                  (let
                    [clean : CleanupReport
                      (cleanup-stage-keep-parent! (&mut inner.state))]
                    [parent-flush : rooted.Outcome rooted.Closed]
                    (when
                      (namespace-durability? (& req-durability))
                      (set!
                        parent-flush
                        (match request.fault
                          [(SupportFaultParentFlushFailure) rooted.FlushFailure]
                          [(SupportFaultParentFlushUnsupported)
                            rooted.Unsupported]
                          [_
                            (rooted.directory-flush!
                              (state-parent (& inner.state))
                              cancel)]))
                      (unless
                        (rooted.ok? parent-flush)
                        (let
                          [pclose : rooted.Outcome
                            (close-dir-slot! (&mut inner.state.dirs) 0)]
                          [full-clean : CleanupReport
                            (CleanupReport
                              clean.attempted
                              clean.writer-close
                              clean.readers-close
                              clean.stage-identity
                              clean.stage-identity-close
                              clean.unlink-components
                              clean.unlink-components-close
                              clean.remove-stage
                              clean.remove-stage-close
                              clean.stage-close
                              pclose)]
                          [why : StageFailureKind
                            (match parent-flush
                              [(Cancelled) (Cancelled)]
                              [(Unsupported) (UnsupportedDurability)]
                              [_ (RootedError parent-flush)])]
                          (drop-stage-inner inner)
                          (return
                            (PublishSupportErr
                              (make-support-report
                                (SupportDurabilityFailed)
                                own
                                why
                                -1
                                readers-close
                                rooted.Closed
                                last-pub-op
                                agg-pub-close
                                (Ok)
                                agg-col-close
                                0
                                parent-flush
                                req-durability
                                expected-cross-tag
                                disps
                                full-clean))))))
                    (let
                      [taken-parent : (Tuple bool rooted.Directory)
                        (__tl_array-take!
                          inner.state.dirs.slots
                          inner.state.dirs.live
                          0)]
                      [report : SupportPublishReport
                        (make-support-report
                          ok-status
                          (copy-ownership (& own))
                          (Ok)
                          -1
                          readers-close
                          rooted.Closed
                          last-pub-op
                          agg-pub-close
                          (Ok)
                          agg-col-close
                          0
                          parent-flush
                          req-durability
                          expected-cross-tag
                          disps
                          clean)]
                      [pdirs : StageDirTable (empty-dir-table)]
                      (when
                        (tuple-ref taken-parent 0)
                        (__tl_array-push!
                          pdirs.slots
                          (tuple-ref taken-parent 1))
                        (__tl_array-push! pdirs.live true))
                      (let
                        [pub-state : PublishedSupportState
                          (PublishedSupportState
                            false
                            false
                            ""
                            (string.copy (& inner.state.stage-name))
                            own
                            req-durability
                            expected-cross-tag
                            pdirs
                            (copy-bindings (& inner.state.bindings))
                            final-names
                            (copy-dispositions (& report.dispositions))
                            report)]
                        (drop-stage-inner inner)
                        (PublishSupportOk
                          (PublishedSupport (PublishedSupportInner pub-state)))))))))))))))

;: Borrow the support publication report retained inside `PublishedSupport`.
(define (published-support-report [support : (& s PublishedSupport)]) : (&
    s
    SupportPublishReport)
  (& support.inner.state.report))

;: Ownership disposition of `PublishedSupport` (always shared).
(define (published-support-ownership [support : (& PublishedSupport)]) : SupportOwnership
  (copy-ownership (& support.inner.state.ownership)))

;: True when `PublishedSupport` was published as one immutable support directory.
(define (published-support-is-directory? [support : (& PublishedSupport)]) : bool
  support.inner.state.is-directory)

;: Borrow the immutable support directory name (empty for declared files mode).
(define (published-support-dir-name [support : (& s PublishedSupport)]) : (&
    s
    str)
  (& support.inner.state.support-dir-name))

;: Durability tier achieved when publishing `PublishedSupport`.
(define (published-support-durability [support : (& PublishedSupport)]) : Durability
  (copy-durability (& support.inner.state.durability)))

;: Number of globally verified support bindings in `PublishedSupport`.
(define (published-support-component-count [support : (& PublishedSupport)]) : i64
  (array-length support.inner.state.bindings))

;: Borrow the `index`th verified `ComponentBinding` in canonical role order.
(define (published-support-binding-at
  [support : (& s PublishedSupport)]
  [index : i64]) : (& s ComponentBinding)
  (& (array-ref support.inner.state.bindings index)))

;: Borrow the `index`th published one-component name (inside support dir for
;: directory mode, or directly under output parent for files mode).
(define (published-support-final-name-at
  [support : (& s PublishedSupport)]
  [index : i64]) : (& s str)
  (& (array-ref support.inner.state.final-names index)))

;: Disposition of the `index`th support component.
(define (published-support-disposition-at
  [support : (& PublishedSupport)]
  [index : i64]) : SupportItemDisposition
  (copy-disposition (& (array-ref support.inner.state.dispositions index))))

;: Caller cross-artifact verifier tag recorded for `PublishedSupport`.
(define (published-support-cross-verifier-tag [support : (& PublishedSupport)]) : i64
  support.inner.state.cross-verifier-tag)

;: Borrow the retained output parent directory handle of `PublishedSupport`.
(define (published-support-parent-directory [support : (& s PublishedSupport)]) : (&
    s
    rooted.Directory)
  (& (array-ref support.inner.state.dirs.slots 0)))

;: Compute a deterministic, unambiguously length-prefixed SHA-256 over the
;: published support representation, immutable name(s), canonical bindings, and
;: cross-artifact verifier tag. Independent of parent path and stage names.
(define (canonical-support-digest [support : (& PublishedSupport)]) : sha.Sha256FinalizeResult
  (let
    [state : sha.Sha256State (sha.new)]
    [n : i64 (array-length support.inner.state.bindings)]
    [kind-tag : String
      (if support.inner.state.is-directory
        "dir"
        "files")]
    [header : String
      (cat.str-cat
        kind-tag
        "\n"
        (string.int->string
          (string.string-length (& support.inner.state.support-dir-name)))
        ":"
        (string.copy (& support.inner.state.support-dir-name))
        "\n"
        (string.int->string support.inner.state.cross-verifier-tag)
        "\n"
        (string.int->string n)
        "\n")]
    (match (sha.update! (&mut state) (byte_buf.str-as-bytes (& header)))
      [(Sha256UpdateOk) unit]
      [(Sha256UpdateErr err) (return (Sha256FinalizeErr err))])
    (for [i (iterator.range 0 n)]
      (let
        [b (& (array-ref support.inner.state.bindings i))]
        [fname (& (array-ref support.inner.state.final-names i))]
        [line : String
          (cat.str-cat
            (string.int->string (string.string-length (& b.role)))
            ":"
            (string.copy (& b.role))
            "\n"
            (string.int->string (string.string-length fname))
            ":"
            (string.copy fname)
            "\n"
            (string.int->string b.length)
            "\n"
            (sha.to-hex (& b.digest))
            "\n"
            (mode-code (copy-mode (& b.mode)))
            "\n"
            (string.int->string b.verifier-tag)
            "\n")]
        (match (sha.update! (&mut state) (byte_buf.str-as-bytes (& line)))
          [(Sha256UpdateOk) unit]
          [(Sha256UpdateErr err) (return (Sha256FinalizeErr err))])))
    (sha.finalize! (&mut state))))

;: Build the exact canonical sorted `RecordSupportRef` array corresponding to
;: `PublishedSupport`, suitable for embedding in a consumer `CommitRecordPayload`.
(define (build-record-support-refs [support : (& PublishedSupport)]) : (__tl_dyn-array
    RecordSupportRef)
  (let
    [n : i64 (array-length support.inner.state.bindings)]
    [out : (__tl_dyn-array RecordSupportRef)
      (__tl_make-array RecordSupportRef n)]
    (for [i (iterator.range 0 n)]
      (let
        [b (& (array-ref support.inner.state.bindings i))]
        [fname (& (array-ref support.inner.state.final-names i))]
        (set!
          (array-ref out i)
          (RecordSupportRef
            (string.copy (& b.role))
            (string.copy (& support.inner.state.support-dir-name))
            (string.copy fname)
            b.length
            (sha.Sha256Digest (sha.digest-bytes (& b.digest)))
            (copy-mode (& b.mode))
            b.verifier-tag))))
    out))

;: Explicitly release `PublishedSupport` without committing a record.
;: Closes ONLY the retained output parent handle; NEVER unlinks or removes the
;: shared immutable support directory or files.
(define (abort-published-support! [support : PublishedSupport]) : rooted.Outcome
  (let
    [inner : PublishedSupportInner support.inner]
    [pclose : rooted.Outcome
      (close-published-support-state! (&mut inner.state))]
    (drop-published-support-inner inner)
    pclose))

(define (bytes-contains-subbytes? [haystack : (& bytes)] [needle : (& bytes)]) : bool
  (let
    [hlen : i64 (byte_buf.bytes-length haystack)]
    [nlen : i64 (byte_buf.bytes-length needle)]
    (when (or (<= nlen 0) (> nlen hlen)) (return false))
    (let
      [limit : i64 (+ (- hlen nlen) 1)]
      (for [i (iterator.range 0 limit)]
        (let
          [matched : bool true]
          (for [j (iterator.range 0 nlen)]
            (when
              (!=
                (byte_buf.bytes-ref haystack (+ i j))
                (byte_buf.bytes-ref needle j))
              (set! matched false)
              (break)))
          (when matched (return true))))
      false)))

(define (ascii-letter? [b : i64]) : bool
  (or (and (>= b 65) (<= b 90)) (and (>= b 97) (<= b 122))))

(define (token-boundary-byte? [b : i64]) : bool
  (or
    (= b 10)
    (= b 9)
    (= b 32)
    (= b 61)
    (= b 58)
    (= b 34)
    (= b 39)
    (= b 40)
    (= b 44)
    (= b 59)
    (= b 91)
    (= b 123)))

(define (token-end-boundary-byte? [b : i64]) : bool
  (or
    (= b 10)
    (= b 9)
    (= b 32)
    (= b 61)
    (= b 58)
    (= b 34)
    (= b 39)
    (= b 41)
    (= b 44)
    (= b 59)
    (= b 93)
    (= b 125)))

(define (validate-utf8-record-bytes [data : (& bytes)]) : StageFailureKind
  (let
    [n : i64 (byte_buf.bytes-length data)]
    ;; Reject NUL, CR, DEL, and control characters other than LF (10) / TAB (9),
    ;; as well as path traversal (`../`, `..\`, trailing `/..`, trailing `\..`,
    ;; standalone `..` token/segment), UNC (`\\`), single leading `/` or `\`
    ;; after token boundaries, and Windows drive-letter paths.
    (for [i (iterator.range 0 n)]
      (let
        [b : i64 (cast (byte_buf.bytes-ref data i) : i64)]
        (when
          (or (= b 0) (= b 13) (= b 127) (and (< b 32) (!= b 10) (!= b 9)))
          (return (InvalidRecordBytes)))
        (when
          (and
            (= b 92)
            (< (+ i 1) n)
            (= (cast (byte_buf.bytes-ref data (+ i 1)) : i64) 92))
          (return (RecordContainsForbiddenPath)))
        (when
          (and
            (= b 46)
            (< (+ i 1) n)
            (= (cast (byte_buf.bytes-ref data (+ i 1)) : i64) 46))
          (let
            [next-is-sep : bool
              (and
                (< (+ i 2) n)
                (let
                  [c : i64 (cast (byte_buf.bytes-ref data (+ i 2)) : i64)]
                  (or (= c 47) (= c 92))))]
            [prev-is-sep-or-boundary : bool
              (or
                (= i 0)
                (let
                  [p : i64 (cast (byte_buf.bytes-ref data (- i 1)) : i64)]
                  (or (= p 47) (= p 92) (token-boundary-byte? p))))]
            [next-is-sep-or-boundary : bool
              (or
                (= (+ i 2) n)
                (let
                  [q : i64 (cast (byte_buf.bytes-ref data (+ i 2)) : i64)]
                  (or (= q 47) (= q 92) (token-end-boundary-byte? q))))]
            (when
              (or
                next-is-sep
                (and prev-is-sep-or-boundary next-is-sep-or-boundary))
              (return (RecordContainsForbiddenPath)))))
        (when
          (and
            (or (= b 47) (= b 92))
            (or
              (= i 0)
              (token-boundary-byte?
                (cast (byte_buf.bytes-ref data (- i 1)) : i64))))
          (return (RecordContainsForbiddenPath)))
        (when
          (and
            (ascii-letter? b)
            (< (+ i 2) n)
            (= (cast (byte_buf.bytes-ref data (+ i 1)) : i64) 58)
            (let
              [c : i64 (cast (byte_buf.bytes-ref data (+ i 2)) : i64)]
              (or (= c 47) (= c 92)))
            (or
              (= i 0)
              (token-boundary-byte?
                (cast (byte_buf.bytes-ref data (- i 1)) : i64))))
          (return (RecordContainsForbiddenPath)))))
    ;; Validate full UTF-8 well-formedness.
    (let
      [as-str : String (byte_buf.bytes-to-string data)]
      (match (string_utf8.validate (& as-str))
        [(Valid) (Ok)]
        [(Invalid _) (InvalidRecordBytes)]))))

(define (validate-record-payload
  [state : (& PublishedSupportState)]
  [payload : (& CommitRecordPayload)]
  [max-bytes : i64]) : StageFailureKind
  (when (<= payload.schema-version 0) (return (InvalidRecordVersion)))
  (let
    [sid-check : StageFailureKind (validate-role (& payload.schema-id))]
    (unless (failure-ok? sid-check) (return (InvalidRecordSchema))))
  (let
    [blen : i64 (byte_buf.len (& payload.bytes))]
    (when (<= blen 0) (return (InvalidRecordBytes)))
    (when (> blen max-bytes) (return (SizeOverflow))))
  ;; Validate declared support refs: every role declared, strictly sorted,
  ;; no duplicates, no path/stage leaks, complete 1-to-1 coverage of bindings.
  (let
    [m : i64 (array-length payload.refs)]
    [n : i64 (array-length state.bindings)]
    (when (<= m 0) (return (RecordIncompleteBindings)))
    (for [j (iterator.range 0 m)]
      (let
        [ref (& (array-ref payload.refs j))]
        (unless
          (failure-ok? (validate-role (& ref.role)))
          (return (RecordUndeclaredRole)))
        (when
          (< (find-binding-by-role (& state.bindings) (& ref.role)) 0)
          (return (RecordUndeclaredRole)))
        (when
          (> j 0)
          (let
            [prev-role : String
              (string.copy (& (array-ref payload.refs (- j 1)).role))]
            (when
              (string.eq (& prev-role) (& ref.role))
              (return (RecordDuplicateBinding)))
            (unless
              (str-byte-less? (& prev-role) (& ref.role))
              (return (RecordUnsortedBindings)))
            unit))
        (unless
          (failure-ok? (validate-component-name (& ref.name)))
          (return (RecordContainsForbiddenPath)))
        (when
          (string.eq (& ref.name) (& state.support-stage-name))
          (return (RecordContainsStagePath)))
        (if state.is-directory
          (begin
            (unless
              (failure-ok? (validate-component-name (& ref.support-dir)))
              (return (RecordContainsForbiddenPath)))
            (when
              (string.eq (& ref.support-dir) (& state.support-stage-name))
              (return (RecordContainsStagePath))))
          (when
            (!= (string.string-length (& ref.support-dir)) 0)
            (return (RecordBindingMismatch))))))
    (when (!= m n) (return (RecordIncompleteBindings)))
    (for [i (iterator.range 0 n)]
      (let
        [ref (& (array-ref payload.refs i))]
        [b (& (array-ref state.bindings i))]
        [fname (& (array-ref state.final-names i))]
        (unless
          (and
            (string.eq (& ref.role) (& b.role))
            (string.eq (& ref.support-dir) (& state.support-dir-name))
            (string.eq (& ref.name) fname)
            (= ref.length b.length)
            (sha.digest-eq? (& ref.digest) (& b.digest))
            (file-mode-eq? (copy-mode (& ref.mode)) (copy-mode (& b.mode)))
            (= ref.verifier-tag b.verifier-tag))
          (return (RecordBindingMismatch))))))
  ;; Reject any occurrence of the private support stage directory name in the
  ;; raw record bytes.
  (when
    (bytes-contains-subbytes?
      (byte_buf.as-bytes (& payload.bytes))
      (byte_buf.str-as-bytes (& state.support-stage-name)))
    (return (RecordContainsStagePath)))
  (match payload.encoding
    [(RecordUtf8Canonical)
      (validate-utf8-record-bytes (byte_buf.as-bytes (& payload.bytes)))]
    [(RecordBinaryCanonical) (Ok)]))

(define (record-name-collides-with-support?
  [state : (& PublishedSupportState)]
  [record-final-name : (& str)]) : bool
  (if state.is-directory
    (or
      (string.eq record-final-name (& state.support-dir-name))
      (names-case-insensitive-eq? record-final-name (& state.support-dir-name)))
    (let
      [n : i64 (array-length state.final-names)]
      (for [i (iterator.range 0 n)]
        (let
          [fname (& (array-ref state.final-names i))]
          (when
            (or
              (string.eq record-final-name fname)
              (names-case-insensitive-eq? record-final-name fname))
            (return true))))
      false)))

(define (record-input-error-report
  [ownership : SupportOwnership]
  [primary : StageFailureKind]
  [durability : Durability]
  [pclose : rooted.Outcome]) : RecordCommitReport
  (RecordCommitReport
    (RecordInvalidInput)
    false
    false
    ownership
    primary
    (error-report
      (copy-failure-kind (& primary))
      -1
      rooted.Closed
      pclose
      (Ok)
      0
      (no-cleanup-report))
    (empty-commit-report durability)
    pclose
    (no-cleanup-report)))

;: Phase 5 -> Commit: consume `PublishedSupport`, validate the consumer's
;: canonical versioned record payload against every globally verified support
;: binding, stage/seal/verify the record via #7614 under the SAME retained
;: output parent handle, and atomically replace `record-final-name` via #7615
;: `commit-single-primary!`.
;:
;: Never unlinks published immutable support on any validation, staging,
;: verification, cutover, durability, cancellation, or cleanup failure.
(define (commit-support-record!
  [support : PublishedSupport]
  [payload : (& CommitRecordPayload)]
  [request : (& RecordCommitRequest)]
  [record-verify
    : (-> (& vi VerifierInput) (&mut rd rooted.Reader) VerifierDecision)]
  [cancel : (-> bool)]) : RecordCommitReport
  (let
    [inner : PublishedSupportInner support.inner]
    [ownership : SupportOwnership (copy-ownership (& inner.state.ownership))]
    [req-durability : Durability (copy-durability (& request.durability))]
    ;; 1. Guard published-support runtime state and ownership disposition.
    (when
      (or
        inner.state.closed
        (not (support-ownership-shared? (& ownership)))
        (<= (array-length inner.state.bindings) 0))
      (let
        [why : StageFailureKind
          (if inner.state.closed
            (StageClosed)
            (SupportNotPublished))]
        [pclose : rooted.Outcome
          (close-published-support-state! (&mut inner.state))]
        (drop-published-support-inner inner)
        (return (record-input-error-report ownership why req-durability pclose))))
    (for [i (iterator.range 0 (array-length inner.state.dispositions))]
      (unless
        (match (array-ref inner.state.dispositions i)
          [(ItemPublished) true]
          [(ItemReused) true]
          [_ false])
        (let
          [pclose : rooted.Outcome
            (close-published-support-state! (&mut inner.state))]
          (drop-published-support-inner inner)
          (return
            (record-input-error-report
              ownership
              (SupportNotPublished)
              req-durability
              pclose)))))
    ;; 2. Validate record request fields and prevent record/support name collision.
    (let
      [role-check : StageFailureKind (validate-role (& request.record-role))]
      (unless
        (failure-ok? role-check)
        (let
          [pclose : rooted.Outcome
            (close-published-support-state! (&mut inner.state))]
          (drop-published-support-inner inner)
          (return
            (record-input-error-report
              ownership
              role-check
              req-durability
              pclose)))))
    (let
      [sname-check : StageFailureKind
        (validate-component-name (& request.record-stage-name))]
      (unless
        (failure-ok? sname-check)
        (let
          [pclose : rooted.Outcome
            (close-published-support-state! (&mut inner.state))]
          (drop-published-support-inner inner)
          (return
            (record-input-error-report
              ownership
              sname-check
              req-durability
              pclose)))))
    (let
      [fname-check : StageFailureKind
        (validate-component-name (& request.record-final-name))]
      (unless
        (failure-ok? fname-check)
        (let
          [pclose : rooted.Outcome
            (close-published-support-state! (&mut inner.state))]
          (drop-published-support-inner inner)
          (return
            (record-input-error-report
              ownership
              fname-check
              req-durability
              pclose)))))
    (when
      (record-name-collides-with-support?
        (& inner.state)
        (& request.record-final-name))
      (let
        [pclose : rooted.Outcome
          (close-published-support-state! (&mut inner.state))]
        (drop-published-support-inner inner)
        (return
          (record-input-error-report
            ownership
            (RecordCollidesWithSupport)
            req-durability
            pclose))))
    (let
      [cfg-check : StageFailureKind
        (validate-stage-config (& request.record-stage-config))]
      (unless
        (failure-ok? cfg-check)
        (let
          [pclose : rooted.Outcome
            (close-published-support-state! (&mut inner.state))]
          (drop-published-support-inner inner)
          (return
            (record-input-error-report
              ownership
              cfg-check
              req-durability
              pclose)))))
    ;; 3. Durability tier ordering: never allow record to claim stronger
    ;;    durability than the published support achieved.
    (unless
      (durability-satisfies? (& inner.state.durability) (& req-durability))
      (let
        [pclose : rooted.Outcome
          (close-published-support-state! (&mut inner.state))]
        (drop-published-support-inner inner)
        (return
          (record-input-error-report
            ownership
            (DurabilityNotSatisfied)
            req-durability
            pclose))))
    ;; 4. Validate canonical versioned record payload against every published
    ;;    support binding BEFORE staging any record bytes.
    (let
      [max-rec-bytes : i64
        (effective-max-bytes (& request.record-stage-config))]
      [pcheck : StageFailureKind
        (validate-record-payload (& inner.state) payload max-rec-bytes)]
      (unless
        (failure-ok? pcheck)
        (let
          [pclose : rooted.Outcome
            (close-published-support-state! (&mut inner.state))]
          (drop-published-support-inner inner)
          (return
            (record-input-error-report ownership pcheck req-durability pclose)))))
    (when
      (cancel)
      (let
        [pclose : rooted.Outcome
          (close-published-support-state! (&mut inner.state))]
        (drop-published-support-inner inner)
        (return
          (RecordCommitReport
            (RecordStageFailed)
            false
            false
            ownership
            (Cancelled)
            (error-report
              (Cancelled)
              -1
              rooted.Closed
              pclose
              (Ok)
              0
              (no-cleanup-report))
            (empty-commit-report req-durability)
            pclose
            (no-cleanup-report)))))
    ;; 5. Build canonical 1-component plan for the commit record and transfer
    ;;    our retained output `parent` handle directly into #7614 `begin-stage`.
    (let
      [specs : (__tl_dyn-array ComponentSpec) (__tl_make-array ComponentSpec 1)]
      (set!
        (array-ref specs 0)
        (ComponentSpec
          (string.copy (& request.record-role))
          (string.copy (& request.record-stage-name))
          (copy-mode (& request.record-mode))
          (copy-durability (& req-durability))
          request.record-verifier-context))
      (match (make-plan (& specs))
        [(PlanErr why _)
          (let
            [pclose : rooted.Outcome
              (close-published-support-state! (&mut inner.state))]
            (drop-published-support-inner inner)
            (return
              (record-input-error-report ownership why req-durability pclose)))]
        [(PlanOk record-plan)
          (let
            [taken-parent : (Tuple bool rooted.Directory)
              (__tl_array-take! inner.state.dirs.slots inner.state.dirs.live 0)]
            (set! inner.state.closed true)
            (drop-published-support-inner inner)
            (unless
              (tuple-ref taken-parent 0)
              (return
                (record-input-error-report
                  ownership
                  (StageClosed)
                  req-durability
                  rooted.Closed)))
            ;; Stage, stream-write, seal, and verify the record via #7614.
            (match (begin-stage-with-parent!
              (tuple-ref taken-parent 1)
              (& request.record-stage-config)
              (& record-plan)
              cancel)
              [(BeginStageErr srep)
                (RecordCommitReport
                  (RecordStageFailed)
                  false
                  false
                  ownership
                  (copy-failure-kind (& srep.primary))
                  srep
                  (empty-commit-report req-durability)
                  rooted.Closed
                  (CleanupReport
                    srep.cleanup.attempted
                    (copy-outcome (& srep.cleanup.writer-close))
                    (copy-outcome (& srep.cleanup.readers-close))
                    (copy-outcome (& srep.cleanup.stage-identity))
                    (copy-outcome (& srep.cleanup.stage-identity-close))
                    (copy-outcome (& srep.cleanup.unlink-components))
                    (copy-outcome (& srep.cleanup.unlink-components-close))
                    (copy-outcome (& srep.cleanup.remove-stage))
                    (copy-outcome (& srep.cleanup.remove-stage-close))
                    (copy-outcome (& srep.cleanup.stage-close))
                    (copy-outcome (& srep.cleanup.parent-close))))]
              [(BeginStageOk begun)
                (match (begin-populating begun cancel)
                  [(PopulatingErr srep)
                    (RecordCommitReport
                      (RecordStageFailed)
                      false
                      false
                      ownership
                      (copy-failure-kind (& srep.primary))
                      srep
                      (empty-commit-report req-durability)
                      rooted.Closed
                      (CleanupReport
                        srep.cleanup.attempted
                        (copy-outcome (& srep.cleanup.writer-close))
                        (copy-outcome (& srep.cleanup.readers-close))
                        (copy-outcome (& srep.cleanup.stage-identity))
                        (copy-outcome (& srep.cleanup.stage-identity-close))
                        (copy-outcome (& srep.cleanup.unlink-components))
                        (copy-outcome (& srep.cleanup.unlink-components-close))
                        (copy-outcome (& srep.cleanup.remove-stage))
                        (copy-outcome (& srep.cleanup.remove-stage-close))
                        (copy-outcome (& srep.cleanup.stage-close))
                        (copy-outcome (& srep.cleanup.parent-close))))]
                  [(PopulatingOk pop)
                    (let
                      [opened : StageReport
                        (open-component-writer!
                          (&mut pop)
                          (& request.record-role)
                          cancel)]
                      (unless
                        (report-ok? (& opened))
                        (let
                          [clean : CleanupReport (abort-populating! pop)]
                          [srep : StageReport
                            (error-report
                              opened.primary
                              opened.component-index
                              opened.flush
                              opened.close
                              opened.verification
                              opened.verifier-code
                              (CleanupReport
                                clean.attempted
                                (copy-outcome (& clean.writer-close))
                                (copy-outcome (& clean.readers-close))
                                (copy-outcome (& clean.stage-identity))
                                (copy-outcome (& clean.stage-identity-close))
                                (copy-outcome (& clean.unlink-components))
                                (copy-outcome (& clean.unlink-components-close))
                                (copy-outcome (& clean.remove-stage))
                                (copy-outcome (& clean.remove-stage-close))
                                (copy-outcome (& clean.stage-close))
                                (copy-outcome (& clean.parent-close))))]
                          (return
                            (RecordCommitReport
                              (RecordStageFailed)
                              false
                              false
                              ownership
                              (copy-failure-kind (& srep.primary))
                              srep
                              (empty-commit-report req-durability)
                              rooted.Closed
                              clean))))
                      ;; Stream record bytes in <= 64 KiB chunks.
                      (let
                        [total : i64 (byte_buf.len (& payload.bytes))]
                        [off : i64 0]
                        (while (< off total)
                          (let
                            [rem : i64 (- total off)]
                            [chunk : i64
                              (if (> rem stream-buffer-bytes)
                                stream-buffer-bytes
                                rem)]
                            [view
                              (byte_buf.bytes-slice-view
                                (byte_buf.as-bytes (& payload.bytes))
                                off
                                chunk)]
                            [wrep : StageReport
                              (write-component-chunk! (&mut pop) view cancel)]
                            (unless
                              (report-ok? (& wrep))
                              (let
                                [clean : CleanupReport (abort-populating! pop)]
                                [srep : StageReport
                                  (error-report
                                    wrep.primary
                                    wrep.component-index
                                    wrep.flush
                                    wrep.close
                                    wrep.verification
                                    wrep.verifier-code
                                    (CleanupReport
                                      clean.attempted
                                      (copy-outcome (& clean.writer-close))
                                      (copy-outcome (& clean.readers-close))
                                      (copy-outcome (& clean.stage-identity))
                                      (copy-outcome
                                        (& clean.stage-identity-close))
                                      (copy-outcome (& clean.unlink-components))
                                      (copy-outcome
                                        (& clean.unlink-components-close))
                                      (copy-outcome (& clean.remove-stage))
                                      (copy-outcome
                                        (& clean.remove-stage-close))
                                      (copy-outcome (& clean.stage-close))
                                      (copy-outcome (& clean.parent-close))))]
                                (return
                                  (RecordCommitReport
                                    (RecordStageFailed)
                                    false
                                    false
                                    ownership
                                    (copy-failure-kind (& srep.primary))
                                    srep
                                    (empty-commit-report req-durability)
                                    rooted.Closed
                                    clean))))
                            (+= off chunk))))
                      (let
                        [frep : StageReport
                          (finish-component-write! (&mut pop) cancel)]
                        (unless
                          (report-ok? (& frep))
                          (let
                            [clean : CleanupReport (abort-populating! pop)]
                            [srep : StageReport
                              (error-report
                                frep.primary
                                frep.component-index
                                frep.flush
                                frep.close
                                frep.verification
                                frep.verifier-code
                                (CleanupReport
                                  clean.attempted
                                  (copy-outcome (& clean.writer-close))
                                  (copy-outcome (& clean.readers-close))
                                  (copy-outcome (& clean.stage-identity))
                                  (copy-outcome (& clean.stage-identity-close))
                                  (copy-outcome (& clean.unlink-components))
                                  (copy-outcome
                                    (& clean.unlink-components-close))
                                  (copy-outcome (& clean.remove-stage))
                                  (copy-outcome (& clean.remove-stage-close))
                                  (copy-outcome (& clean.stage-close))
                                  (copy-outcome (& clean.parent-close))))]
                            (return
                              (RecordCommitReport
                                (RecordStageFailed)
                                false
                                false
                                ownership
                                (copy-failure-kind (& srep.primary))
                                srep
                                (empty-commit-report req-durability)
                                rooted.Closed
                                clean)))))
                      (match (seal-stage pop cancel)
                        [(SealStageErr srep)
                          (RecordCommitReport
                            (RecordStageFailed)
                            false
                            false
                            ownership
                            (copy-failure-kind (& srep.primary))
                            srep
                            (empty-commit-report req-durability)
                            rooted.Closed
                            (CleanupReport
                              srep.cleanup.attempted
                              (copy-outcome (& srep.cleanup.writer-close))
                              (copy-outcome (& srep.cleanup.readers-close))
                              (copy-outcome (& srep.cleanup.stage-identity))
                              (copy-outcome
                                (& srep.cleanup.stage-identity-close))
                              (copy-outcome (& srep.cleanup.unlink-components))
                              (copy-outcome
                                (& srep.cleanup.unlink-components-close))
                              (copy-outcome (& srep.cleanup.remove-stage))
                              (copy-outcome (& srep.cleanup.remove-stage-close))
                              (copy-outcome (& srep.cleanup.stage-close))
                              (copy-outcome (& srep.cleanup.parent-close))))]
                        [(SealStageOk sealed)
                          (match (verify-stage sealed record-verify cancel)
                            [(VerifyStageErr srep)
                              (RecordCommitReport
                                (RecordStageFailed)
                                false
                                false
                                ownership
                                (copy-failure-kind (& srep.primary))
                                srep
                                (empty-commit-report req-durability)
                                rooted.Closed
                                (CleanupReport
                                  srep.cleanup.attempted
                                  (copy-outcome (& srep.cleanup.writer-close))
                                  (copy-outcome (& srep.cleanup.readers-close))
                                  (copy-outcome (& srep.cleanup.stage-identity))
                                  (copy-outcome
                                    (& srep.cleanup.stage-identity-close))
                                  (copy-outcome
                                    (& srep.cleanup.unlink-components))
                                  (copy-outcome
                                    (& srep.cleanup.unlink-components-close))
                                  (copy-outcome (& srep.cleanup.remove-stage))
                                  (copy-outcome
                                    (& srep.cleanup.remove-stage-close))
                                  (copy-outcome (& srep.cleanup.stage-close))
                                  (copy-outcome (& srep.cleanup.parent-close))))]
                            [(VerifyStageOk verified-record)
                              ;; Delegate atomic record cutover, post-commit
                              ;; verification, last-writer classification, and
                              ;; final parent flush directly to #7615.
                              (let
                                [creq : CommitRequest
                                  (CommitRequest
                                    (string.copy (& request.record-role))
                                    (string.copy (& request.record-final-name))
                                    (copy-durability (& req-durability))
                                    (match request.commit-fault
                                      [(CommitFaultNone) (CommitFaultNone)]
                                      [(CommitFaultUnsupportedVolume)
                                        (CommitFaultUnsupportedVolume)]
                                      [(CommitFaultUnsupportedNamespace)
                                        (CommitFaultUnsupportedNamespace)]
                                      [(CommitFaultRenameCrossDevice)
                                        (CommitFaultRenameCrossDevice)]
                                      [(CommitFaultRenamePermissionDenied)
                                        (CommitFaultRenamePermissionDenied)]
                                      [(CommitFaultRenameSharingViolation)
                                        (CommitFaultRenameSharingViolation)]
                                      [(CommitFaultRenameIoFailure)
                                        (CommitFaultRenameIoFailure)]
                                      [(CommitFaultRenameCloseFailure)
                                        (CommitFaultRenameCloseFailure)]
                                      [(CommitFaultSelectedSnapshotFailure)
                                        (CommitFaultSelectedSnapshotFailure)]
                                      [(CommitFaultSelectedRewindFailure)
                                        (CommitFaultSelectedRewindFailure)]
                                      [(CommitFaultSelectedReadFailure)
                                        (CommitFaultSelectedReadFailure)]
                                      [(CommitFaultSelectedDigestMismatch)
                                        (CommitFaultSelectedDigestMismatch)]
                                      [(CommitFaultCurrentReopenFailure)
                                        (CommitFaultCurrentReopenFailure)]
                                      [(CommitFaultCurrentSnapshotFailure)
                                        (CommitFaultCurrentSnapshotFailure)]
                                      [(CommitFaultCurrentReadFailure)
                                        (CommitFaultCurrentReadFailure)]
                                      [(CommitFaultCurrentDigestMismatch)
                                        (CommitFaultCurrentDigestMismatch)]
                                      [(CommitFaultCurrentVerifierReject)
                                        (CommitFaultCurrentVerifierReject)]
                                      [(CommitFaultCurrentCloseFailure)
                                        (CommitFaultCurrentCloseFailure)]
                                      [(CommitFaultParentFlushFailure)
                                        (CommitFaultParentFlushFailure)]
                                      [(CommitFaultParentFlushUnsupported)
                                        (CommitFaultParentFlushUnsupported)]
                                      [(CommitFaultCleanupRmdirFailure)
                                        (CommitFaultCleanupRmdirFailure)]
                                      [(CommitFaultCleanupCloseFailure)
                                        (CommitFaultCleanupCloseFailure)]))]
                                [crep : CommitReport
                                  (commit-single-primary!
                                    verified-record
                                    (& creq)
                                    record-verify
                                    cancel)]
                                [rstatus : RecordCommitStatus
                                  (match crep.status
                                    [(CommitInvalidStage) (RecordInvalidInput)]
                                    [(CommitPreFailure)
                                      (RecordPreCutoverFailed)]
                                    [(CommittedCurrent)
                                      (RecordCommittedCurrent)]
                                    [(CommittedThenSuperseded)
                                      (RecordCommittedThenSuperseded)]
                                    [(CommittedDurabilityFailed)
                                      (RecordCommittedDurabilityFailed)]
                                    [(CommittedSelectedVerifyFailed)
                                      (RecordCommittedSelectedVerifyFailed)]
                                    [(CommittedCurrentVerifyFailed)
                                      (RecordCommittedCurrentVerifyFailed)])]
                                [rclean : CleanupReport
                                  (CleanupReport
                                    crep.cleanup.attempted
                                    (copy-outcome (& crep.cleanup.writer-close))
                                    (copy-outcome
                                      (& crep.cleanup.readers-close))
                                    (copy-outcome
                                      (& crep.cleanup.stage-identity))
                                    (copy-outcome
                                      (& crep.cleanup.stage-identity-close))
                                    (copy-outcome
                                      (& crep.cleanup.unlink-components))
                                    (copy-outcome
                                      (& crep.cleanup.unlink-components-close))
                                    (copy-outcome (& crep.cleanup.remove-stage))
                                    (copy-outcome
                                      (& crep.cleanup.remove-stage-close))
                                    (copy-outcome (& crep.cleanup.stage-close))
                                    (copy-outcome (& crep.cleanup.parent-close)))]
                                [rprimary : StageFailureKind
                                  (copy-failure-kind (& crep.primary))]
                                [rcommitted : bool crep.committed]
                                [rsuperseded : bool crep.superseded]
                                (RecordCommitReport
                                  rstatus
                                  rcommitted
                                  rsuperseded
                                  ownership
                                  rprimary
                                  (ok-report 0 rooted.Closed rooted.Closed)
                                  crep
                                  rooted.Closed
                                  rclean))])]))])]))]))))

;; ============================================================================
;; #7664 Handoff: Opaque Move-Only Resolved Consumer Support Generation
;; ============================================================================
;: Internal state for a resolved, independently verified `#7616` immutable
;: support generation holding retained rewound `rooted.Reader`s, physical
;: `ReaderSnapshot`s, and canonical `ComponentBinding`s.
(defstruct VerifiedSupportGenerationState
  (closed bool (:opaque))
  (is-directory bool (:opaque))
  (support-dir-name String (:opaque))
  (cross-verifier-tag i64 (:opaque))
  (bindings (__tl_dyn-array ComponentBinding) (:opaque))
  (final-names (__tl_dyn-array String) (:opaque))
  (snapshots (__tl_dyn-array rooted.ReaderSnapshot) (:opaque))
  (readers VerifiedReaderTable (:opaque))
  (report SupportVerifyReport (:opaque)))

(define (close-verified-generation-state!
  [state : (&mut VerifiedSupportGenerationState)]) : rooted.Outcome
  (when state.closed (return rooted.Closed))
  (set! state.closed true)
  (close-reader-table! (&mut state.readers)))

(define (cleanup-verified-generation-state
  [state : VerifiedSupportGenerationState]) : unit
  (let
    [mut-state : VerifiedSupportGenerationState state]
    [_ : rooted.Outcome (close-verified-generation-state! (&mut mut-state))]
    unit))

(defstruct VerifiedSupportGenerationInner
  (:cleanup drop-verified-generation-inner)
  (state
    VerifiedSupportGenerationState
    (:opaque)
    (:cleanup cleanup-verified-generation-state)))

;: Move-only, cleanup-owning resolved consumer view of one `#7616` verified
;: immutable support generation. Retains rewound verified `rooted.Reader`s,
;: verified physical `ReaderSnapshot`s, and canonical `ComponentBinding`s so
;: handle/byte-aware consumers can read directly without copying and
;: `build_consumer_snapshot` can materialize pathname-only scratch snapshots
;: strictly from retained rooted handles.
(defstruct VerifiedSupportGeneration
  (:cleanup drop-verified-generation)
  (inner VerifiedSupportGenerationInner (:opaque) (:owned)))

;: Result of resolving a published `#7616` support generation into a retained
;: move-only `VerifiedSupportGeneration`.
(defenum ResolveSupportResult
  (:must-use)
  (:cleanup drop-resolve-support-result)
  (ResolveSupportOk VerifiedSupportGeneration (:owned))
  (ResolveSupportErr SupportVerifyReport))

;: Result of querying a live `ReaderSnapshot` from a retained generation reader.
(defenum GenerationSnapshotResult
  (GenerationSnapshotOk rooted.ReaderSnapshot)
  (GenerationSnapshotErr rooted.Outcome))

(define (validate-canonical-bindings
  [bindings : (& (__tl_dyn-array ComponentBinding))]) : (Tuple
    StageFailureKind
    i64)
  (let
    [n : i64 (array-length (deref bindings))]
    (when (<= n 0) (return (tuple (EmptyPlan) -1)))
    (when (> n max-plan-components) (return (tuple (TooManyComponents) -1)))
    (for [i (iterator.range 0 n)]
      (let
        [b (& (array-ref (deref bindings) i))]
        [rcheck : StageFailureKind (validate-role (& b.role))]
        (unless (failure-ok? rcheck) (return (tuple rcheck i)))
        (let
          [ncheck : StageFailureKind (validate-component-name (& b.name))]
          (unless (failure-ok? ncheck) (return (tuple ncheck i))))
        (when
          (or (< b.length 0) (> b.length default-max-component-bytes))
          (return (tuple (LengthMismatch) i)))
        (when
          (> i 0)
          (let
            [prev-role : String
              (string.copy (& (array-ref (deref bindings) (- i 1)).role))]
            (when
              (string.eq (& prev-role) (& b.role))
              (return (tuple (DuplicateRole) i)))
            (unless
              (str-byte-less? (& prev-role) (& b.role))
              (return (tuple (RecordUnsortedBindings) i)))
            unit))
        unit))
    (for [i (iterator.range 0 n)]
      (let
        [left (& (array-ref (deref bindings) i))]
        (for [j (iterator.range (+ i 1) n)]
          (let
            [right (& (array-ref (deref bindings) j))]
            (when
              (string.eq (& left.name) (& right.name))
              (return (tuple (DuplicateComponentName) j)))
            (when
              (names-case-insensitive-eq? (& left.name) (& right.name))
              (return (tuple (CaseInsensitiveNameCollision) j)))))))
    (tuple (Ok) -1)))

(defenum OpenGenFileResult
  (:must-use)
  (:cleanup drop-open-gen-file-result)
  (OpenGenFileOk rooted.Reader (:owned) rooted.ReaderSnapshot)
  (OpenGenFileErr FileVerifyOutcome))

(define (open-and-verify-generation-file!
  [dir : (& rooted.Directory)]
  [file-name : (& str)]
  [binding : (& ComponentBinding)]
  [buffer : (&mut byte_buf.ByteBuf)]
  [component-verify
    : (-> (& vi VerifierInput) (&mut rd rooted.Reader) VerifierDecision)]
  [cancel : (-> bool)]) : OpenGenFileResult
  (when
    (cancel)
    (return
      (OpenGenFileErr (FileVerifyOutcome false (Cancelled) 0 rooted.Closed))))
  (let
    [read-cancel
      (lambda ([_step : fs.RootedReadStep]) : bool
        (cancel))]
    [reader : rooted.Reader (rooted.open-reader dir file-name read-cancel)]
    [rstatus : rooted.Status (rooted.reader-status (& reader))]
    (unless
      (rooted.ok? rstatus.operation)
      (let
        [rclose : rooted.Outcome
          (match rstatus.close
            [(Closed) (rooted.close-reader! (&mut reader))]
            [_ rstatus.close])]
        [why : StageFailureKind
          (match rstatus.operation
            [(Cancelled) (Cancelled)]
            [(WrongKind) (SupportChildKindMismatch)]
            [_ (RootedError rstatus.operation)])]
        (rooted.drop-reader reader)
        (return (OpenGenFileErr (FileVerifyOutcome false why 0 rclose)))))
    (let
      [snap1 : rooted.ReaderSnapshot
        (rooted.reader-snapshot (& reader) read-cancel)]
      [snap1-err : StageFailureKind
        (snapshot-matches-spec?
          (& snap1)
          binding.length
          (copy-mode (& binding.mode)))]
      (unless
        (failure-ok? snap1-err)
        (let
          [rclose : rooted.Outcome (rooted.close-reader! (&mut reader))]
          (rooted.drop-reader reader)
          (return (OpenGenFileErr (FileVerifyOutcome false snap1-err 0 rclose)))))
      (let
        [rehashed : (Tuple StageFailureKind i64 sha.Sha256Digest)
          (stream-rehash-reader!
            (&mut reader)
            buffer
            binding.length
            binding.length
            cancel
            false)]
        [rh-err : StageFailureKind (tuple-ref rehashed 0)]
        [actual-digest : sha.Sha256Digest (tuple-ref rehashed 2)]
        (unless
          (failure-ok? rh-err)
          (let
            [rclose : rooted.Outcome (rooted.close-reader! (&mut reader))]
            (rooted.drop-reader reader)
            (return (OpenGenFileErr (FileVerifyOutcome false rh-err 0 rclose)))))
        (unless
          (sha.digest-eq? (& actual-digest) (& binding.digest))
          (let
            [rclose : rooted.Outcome (rooted.close-reader! (&mut reader))]
            (rooted.drop-reader reader)
            (return
              (OpenGenFileErr
                (FileVerifyOutcome false (DigestMismatch) 0 rclose)))))
        (let
          [rw1 : rooted.Outcome
            (rooted.rewind-reader! (&mut reader) read-cancel)]
          (unless
            (rooted.ok? rw1)
            (let
              [why : StageFailureKind
                (match rw1
                  [(Cancelled) (Cancelled)]
                  [_ (RootedError rw1)])]
              [rclose : rooted.Outcome (rooted.close-reader! (&mut reader))]
              (rooted.drop-reader reader)
              (return (OpenGenFileErr (FileVerifyOutcome false why 0 rclose))))))
        (let
          [vinput : VerifierInput
            (VerifierInput
              (string.copy (& binding.role))
              (string.copy file-name)
              binding.length
              (sha.Sha256Digest (sha.digest-bytes (& binding.digest)))
              (copy-mode (& binding.mode))
              0)]
          (match (component-verify (& vinput) (&mut reader))
            [(VerifierReject code)
              (let
                [rclose : rooted.Outcome (rooted.close-reader! (&mut reader))]
                (rooted.drop-reader reader)
                (return
                  (OpenGenFileErr
                    (FileVerifyOutcome
                      false
                      (VerifierRejected code)
                      code
                      rclose))))]
            [(VerifierAccept tag)
              (unless
                (= tag binding.verifier-tag)
                (let
                  [rclose : rooted.Outcome (rooted.close-reader! (&mut reader))]
                  (rooted.drop-reader reader)
                  (return
                    (OpenGenFileErr
                      (FileVerifyOutcome
                        false
                        (SupportVerifierTagMismatch)
                        tag
                        rclose)))))
              (let
                [rw2 : rooted.Outcome
                  (rooted.rewind-reader! (&mut reader) read-cancel)]
                (unless
                  (rooted.ok? rw2)
                  (let
                    [why : StageFailureKind
                      (match rw2
                        [(Cancelled) (Cancelled)]
                        [_ (RootedError rw2)])]
                    [rclose : rooted.Outcome
                      (rooted.close-reader! (&mut reader))]
                    (rooted.drop-reader reader)
                    (return
                      (OpenGenFileErr (FileVerifyOutcome false why 0 rclose))))))
              (let
                [snap2 : rooted.ReaderSnapshot
                  (rooted.reader-snapshot (& reader) read-cancel)]
                [snap2-err : StageFailureKind
                  (snapshot-matches-spec?
                    (& snap2)
                    binding.length
                    (copy-mode (& binding.mode)))]
                (unless
                  (and
                    (failure-ok? snap2-err)
                    (rooted.same-file-identity? (& snap1) (& snap2)))
                  (let
                    [why : StageFailureKind
                      (if (failure-ok? snap2-err)
                        (InputChanged)
                        snap2-err)]
                    [rclose : rooted.Outcome
                      (rooted.close-reader! (&mut reader))]
                    (rooted.drop-reader reader)
                    (return
                      (OpenGenFileErr (FileVerifyOutcome false why 0 rclose)))))
                (OpenGenFileOk reader snap2))]))))))

;: Independently reopen, verify, and retain a `#7616` published immutable
;: support directory relative to `parent`, returning a move-only
;: `VerifiedSupportGeneration` with rewound `rooted.Reader`s and snapshots.
(define (resolve-published-support-directory!
  [parent : (& rooted.Directory)]
  [dir-name : (& str)]
  [expected-bindings : (& (__tl_dyn-array ComponentBinding))]
  [expected-cross-tag : i64]
  [component-verify
    : (-> (& vi VerifierInput) (&mut rd rooted.Reader) VerifierDecision)]
  [cross-verify
    : (-> (& ci CrossVerifyInput) (& dir rooted.Directory) VerifierDecision)]
  [cancel : (-> bool)]) : ResolveSupportResult
  (let
    [bcheck : (Tuple StageFailureKind i64)
      (validate-canonical-bindings expected-bindings)]
    (unless
      (failure-ok? (tuple-ref bcheck 0))
      (return
        (ResolveSupportErr
          (SupportVerifyReport
            false
            (tuple-ref bcheck 0)
            (tuple-ref bcheck 1)
            0
            rooted.Closed
            0)))))
  (let
    [ncheck : StageFailureKind (validate-component-name dir-name)]
    (unless
      (failure-ok? ncheck)
      (return
        (ResolveSupportErr
          (SupportVerifyReport false ncheck -1 0 rooted.Closed 0)))))
  (when
    (cancel)
    (return
      (ResolveSupportErr
        (SupportVerifyReport false (Cancelled) -1 0 rooted.Closed 0))))
  (let
    [n : i64 (array-length (deref expected-bindings))]
    (with
      ([reopened
          (rooted.reopen-directory parent dir-name cancel)
          rooted.drop-directory])
      (let
        [dstatus : rooted.Status (rooted.directory-status (& reopened))]
        (unless
          (rooted.ok? dstatus.operation)
          (let
            [dclose : rooted.Outcome
              (match dstatus.close
                [(Closed) (rooted.close-directory! (&mut reopened))]
                [_ dstatus.close])]
            [why : StageFailureKind
              (match dstatus.operation
                [(Cancelled) (Cancelled)]
                [_ (RootedError dstatus.operation)])]
            (return
              (ResolveSupportErr (SupportVerifyReport false why -1 0 dclose 0)))))
        (when
          (cancel)
          (let
            [dclose : rooted.Outcome (rooted.close-directory! (&mut reopened))]
            (return
              (ResolveSupportErr
                (SupportVerifyReport false (Cancelled) -1 0 dclose 0)))))
        (let
          [byte-limit : i64 (* (+ n 1) 256)]
          [listing : rooted.Listing
            (rooted.list-directory
              (& reopened)
              byte-limit
              n
              rooted.continue-read)]
          [agg-close : rooted.Outcome listing.status.close]
          (when
            (cancel)
            (let
              [dclose : rooted.Outcome
                (rooted.close-directory! (&mut reopened))]
              (return
                (ResolveSupportErr
                  (SupportVerifyReport
                    false
                    (Cancelled)
                    -1
                    0
                    (merge-close-outcome agg-close dclose)
                    0)))))
          (unless
            (rooted.ok? listing.status.operation)
            (let
              [why : StageFailureKind
                (match listing.status.operation
                  [(Cancelled) (Cancelled)]
                  [(LengthMismatch) (SupportExtraChild)]
                  [_ (RootedError listing.status.operation)])]
              [dclose : rooted.Outcome
                (rooted.close-directory! (&mut reopened))]
              (return
                (ResolveSupportErr
                  (SupportVerifyReport
                    false
                    why
                    -1
                    0
                    (merge-close-outcome agg-close dclose)
                    0)))))
          (when
            (> listing.count n)
            (let
              [dclose : rooted.Outcome
                (rooted.close-directory! (&mut reopened))]
              (return
                (ResolveSupportErr
                  (SupportVerifyReport
                    false
                    (SupportExtraChild)
                    -1
                    0
                    (merge-close-outcome agg-close dclose)
                    0)))))
          (let
            [seen : (__tl_dyn-array bool) (__tl_make-array bool n)]
            [names-len : i64 (string.string-length (& listing.names))]
            [pos : i64 0]
            [parsed : i64 0]
            (for [i (iterator.range 0 n)]
              (set! (array-ref seen i) false))
            (while (< pos names-len)
              (let
                [end : i64 pos]
                (while (and
                  (< end names-len)
                  (!= (string.char-at (& listing.names) end) (cast 0 : char)))
                  (+= end 1))
                (let
                  [child : String
                    (string.substring (& listing.names) pos (- end pos))]
                  [idx : i64 (find-binding-by-name expected-bindings (& child))]
                  (when
                    (or (< idx 0) (array-ref seen idx))
                    (let
                      [dclose : rooted.Outcome
                        (rooted.close-directory! (&mut reopened))]
                      (return
                        (ResolveSupportErr
                          (SupportVerifyReport
                            false
                            (SupportExtraChild)
                            idx
                            0
                            (merge-close-outcome agg-close dclose)
                            0)))))
                  (set! (array-ref seen idx) true)
                  (+= parsed 1))
                (set! pos (+ end 1))))
            (when
              (!= parsed listing.count)
              (let
                [dclose : rooted.Outcome
                  (rooted.close-directory! (&mut reopened))]
                (return
                  (ResolveSupportErr
                    (SupportVerifyReport
                      false
                      (if (< parsed n)
                        (SupportMissingChild)
                        (SupportExtraChild))
                      -1
                      0
                      (merge-close-outcome agg-close dclose)
                      0)))))
            (for [i (iterator.range 0 n)]
              (unless
                (array-ref seen i)
                (let
                  [dclose : rooted.Outcome
                    (rooted.close-directory! (&mut reopened))]
                  (return
                    (ResolveSupportErr
                      (SupportVerifyReport
                        false
                        (SupportMissingChild)
                        i
                        0
                        (merge-close-outcome agg-close dclose)
                        0)))))))
          (let
            [buf : byte_buf.ByteBuf
              (byte_buf.from-array (__tl_make-array u8 stream-buffer-bytes))]
            [child-names : (__tl_dyn-array String) (__tl_make-array String n)]
            [gen-inner : VerifiedSupportGenerationInner
              (VerifiedSupportGenerationInner
                (VerifiedSupportGenerationState
                  false
                  true
                  (string.copy dir-name)
                  expected-cross-tag
                  (copy-bindings expected-bindings)
                  (__tl_make-array String 0)
                  (__tl_make-array)
                  (empty-reader-table)
                  (SupportVerifyReport true (Ok) -1 0 rooted.Closed 0)))]
            (for [i (iterator.range 0 n)]
              (let
                [b (& (array-ref (deref expected-bindings) i))]
                (match (open-and-verify-generation-file!
                  (& reopened)
                  (& b.name)
                  b
                  (&mut buf)
                  component-verify
                  cancel)
                  [(OpenGenFileErr fv)
                    (set! agg-close (merge-close-outcome agg-close fv.close))
                    (let
                      [rc : rooted.Outcome
                        (close-verified-generation-state!
                          (&mut gen-inner.state))]
                      [dc : rooted.Outcome
                        (rooted.close-directory! (&mut reopened))]
                      (drop-verified-generation-inner gen-inner)
                      (return
                        (ResolveSupportErr
                          (SupportVerifyReport
                            false
                            fv.failure
                            i
                            fv.verifier-code
                            (merge-close-outcome
                              (merge-close-outcome agg-close rc)
                              dc)
                            0))))]
                  [(OpenGenFileOk reader snap2)
                    (__tl_array-push! gen-inner.state.readers.slots reader)
                    (__tl_array-push! gen-inner.state.readers.live true)
                    (__tl_array-push! gen-inner.state.snapshots snap2)
                    (set! (array-ref child-names i) (string.copy (& b.name)))])))
            (let
              [cinput : CrossVerifyInput
                (CrossVerifyInput
                  true
                  (string.copy dir-name)
                  (copy-strings (& child-names))
                  (copy-bindings expected-bindings))]
              (match (cross-verify (& cinput) (& reopened))
                [(VerifierReject code)
                  (let
                    [rc : rooted.Outcome
                      (close-verified-generation-state! (&mut gen-inner.state))]
                    [dc : rooted.Outcome
                      (rooted.close-directory! (&mut reopened))]
                    (drop-verified-generation-inner gen-inner)
                    (return
                      (ResolveSupportErr
                        (SupportVerifyReport
                          false
                          (CrossVerifierRejected code)
                          -1
                          code
                          (merge-close-outcome
                            (merge-close-outcome agg-close rc)
                            dc)
                          0))))]
                [(VerifierAccept ctag)
                  (unless
                    (= ctag expected-cross-tag)
                    (let
                      [rc : rooted.Outcome
                        (close-verified-generation-state!
                          (&mut gen-inner.state))]
                      [dc : rooted.Outcome
                        (rooted.close-directory! (&mut reopened))]
                      (drop-verified-generation-inner gen-inner)
                      (return
                        (ResolveSupportErr
                          (SupportVerifyReport
                            false
                            (SupportVerifierTagMismatch)
                            -1
                            ctag
                            (merge-close-outcome
                              (merge-close-outcome agg-close rc)
                              dc)
                            0)))))
                  (let
                    [id-check : rooted.Status
                      (rooted.directory-at parent dir-name (& reopened))]
                    (set!
                      agg-close
                      (merge-close-outcome agg-close id-check.close))
                    (unless
                      (rooted.ok? id-check.operation)
                      (let
                        [rc : rooted.Outcome
                          (close-verified-generation-state!
                            (&mut gen-inner.state))]
                        [dc : rooted.Outcome
                          (rooted.close-directory! (&mut reopened))]
                        (drop-verified-generation-inner gen-inner)
                        (return
                          (ResolveSupportErr
                            (SupportVerifyReport
                              false
                              (RootedError id-check.operation)
                              -1
                              0
                              (merge-close-outcome
                                (merge-close-outcome agg-close rc)
                                dc)
                              0))))))
                  (let
                    [dc : rooted.Outcome
                      (rooted.close-directory! (&mut reopened))]
                    (set! agg-close (merge-close-outcome agg-close dc))
                    (unless
                      (outcome-ok-or-closed? agg-close)
                      (let
                        [rc : rooted.Outcome
                          (close-verified-generation-state!
                            (&mut gen-inner.state))]
                        (drop-verified-generation-inner gen-inner)
                        (return
                          (ResolveSupportErr
                            (SupportVerifyReport
                              false
                              (RootedError agg-close)
                              -1
                              0
                              (merge-close-outcome agg-close rc)
                              0)))))
                    (set! gen-inner.state.cross-verifier-tag ctag)
                    (set! gen-inner.state.final-names child-names)
                    (set!
                      gen-inner.state.report
                      (SupportVerifyReport true (Ok) -1 0 agg-close ctag))
                    (ResolveSupportOk (VerifiedSupportGeneration gen-inner)))]))))))))

;: Independently reopen, verify, and retain `#7616` declared immutable support
;: files relative to `parent`, returning a move-only `VerifiedSupportGeneration`.
(define (resolve-published-support-files!
  [parent : (& rooted.Directory)]
  [targets : (& (__tl_dyn-array SupportFileTarget))]
  [expected-bindings : (& (__tl_dyn-array ComponentBinding))]
  [expected-cross-tag : i64]
  [component-verify
    : (-> (& vi VerifierInput) (&mut rd rooted.Reader) VerifierDecision)]
  [cross-verify
    : (-> (& ci CrossVerifyInput) (& dir rooted.Directory) VerifierDecision)]
  [cancel : (-> bool)]) : ResolveSupportResult
  (let
    [bcheck : (Tuple StageFailureKind i64)
      (validate-canonical-bindings expected-bindings)]
    (unless
      (failure-ok? (tuple-ref bcheck 0))
      (return
        (ResolveSupportErr
          (SupportVerifyReport
            false
            (tuple-ref bcheck 0)
            (tuple-ref bcheck 1)
            0
            rooted.Closed
            0)))))
  (let
    [n : i64 (array-length (deref expected-bindings))]
    (when
      (!= (array-length (deref targets)) n)
      (return
        (ResolveSupportErr
          (SupportVerifyReport
            false
            (SupportTargetRoleMismatch)
            -1
            0
            rooted.Closed
            0))))
    (let
      [ordered-names : (__tl_dyn-array String) (__tl_make-array String n)]
      [filled : (__tl_dyn-array bool) (__tl_make-array bool n)]
      (for [i (iterator.range 0 n)]
        (set! (array-ref filled i) false))
      (for [i (iterator.range 0 n)]
        (let
          [t (& (array-ref (deref targets) i))]
          [idx : i64 (find-binding-by-role expected-bindings (& t.role))]
          (when
            (or (< idx 0) (array-ref filled idx))
            (return
              (ResolveSupportErr
                (SupportVerifyReport
                  false
                  (SupportTargetRoleMismatch)
                  i
                  0
                  rooted.Closed
                  0))))
          (let
            [nc : StageFailureKind (validate-component-name (& t.name))]
            (unless
              (failure-ok? nc)
              (return
                (ResolveSupportErr
                  (SupportVerifyReport false nc idx 0 rooted.Closed 0)))))
          (set! (array-ref filled idx) true)
          (set! (array-ref ordered-names idx) (string.copy (& t.name)))))
      (for [i (iterator.range 0 n)]
        (for [j (iterator.range (+ i 1) n)]
          (when
            (string.eq
              (& (array-ref ordered-names i))
              (& (array-ref ordered-names j)))
            (return
              (ResolveSupportErr
                (SupportVerifyReport
                  false
                  (SupportDuplicateTargetName)
                  j
                  0
                  rooted.Closed
                  0))))
          (when
            (names-case-insensitive-eq?
              (& (array-ref ordered-names i))
              (& (array-ref ordered-names j)))
            (return
              (ResolveSupportErr
                (SupportVerifyReport
                  false
                  (SupportCaseInsensitiveTargetCollision)
                  j
                  0
                  rooted.Closed
                  0))))))
      (let
        [buf : byte_buf.ByteBuf
          (byte_buf.from-array (__tl_make-array u8 stream-buffer-bytes))]
        [agg-close : rooted.Outcome rooted.Closed]
        [gen-inner : VerifiedSupportGenerationInner
          (VerifiedSupportGenerationInner
            (VerifiedSupportGenerationState
              false
              false
              ""
              expected-cross-tag
              (copy-bindings expected-bindings)
              (__tl_make-array String 0)
              (__tl_make-array)
              (empty-reader-table)
              (SupportVerifyReport true (Ok) -1 0 rooted.Closed 0)))]
        (for [i (iterator.range 0 n)]
          (let
            [b (& (array-ref (deref expected-bindings) i))]
            (match (open-and-verify-generation-file!
              parent
              (& (array-ref ordered-names i))
              b
              (&mut buf)
              component-verify
              cancel)
              [(OpenGenFileErr fv)
                (set! agg-close (merge-close-outcome agg-close fv.close))
                (let
                  [rc : rooted.Outcome
                    (close-verified-generation-state! (&mut gen-inner.state))]
                  (drop-verified-generation-inner gen-inner)
                  (return
                    (ResolveSupportErr
                      (SupportVerifyReport
                        false
                        fv.failure
                        i
                        fv.verifier-code
                        (merge-close-outcome agg-close rc)
                        0))))]
              [(OpenGenFileOk reader snap2)
                (__tl_array-push! gen-inner.state.readers.slots reader)
                (__tl_array-push! gen-inner.state.readers.live true)
                (__tl_array-push! gen-inner.state.snapshots snap2)])))
        (let
          [cinput : CrossVerifyInput
            (CrossVerifyInput
              false
              ""
              (copy-strings (& ordered-names))
              (copy-bindings expected-bindings))]
          (match (cross-verify (& cinput) parent)
            [(VerifierReject code)
              (let
                [rc : rooted.Outcome
                  (close-verified-generation-state! (&mut gen-inner.state))]
                (drop-verified-generation-inner gen-inner)
                (ResolveSupportErr
                  (SupportVerifyReport
                    false
                    (CrossVerifierRejected code)
                    -1
                    code
                    (merge-close-outcome agg-close rc)
                    0)))]
            [(VerifierAccept ctag)
              (if (= ctag expected-cross-tag)
                (begin
                  (set! gen-inner.state.cross-verifier-tag ctag)
                  (set! gen-inner.state.final-names ordered-names)
                  (set!
                    gen-inner.state.report
                    (SupportVerifyReport true (Ok) -1 0 agg-close ctag))
                  (ResolveSupportOk (VerifiedSupportGeneration gen-inner)))
                (let
                  [rc : rooted.Outcome
                    (close-verified-generation-state! (&mut gen-inner.state))]
                  (drop-verified-generation-inner gen-inner)
                  (ResolveSupportErr
                    (SupportVerifyReport
                      false
                      (SupportVerifierTagMismatch)
                      -1
                      ctag
                      (merge-close-outcome agg-close rc)
                      0))))]))))))

;: Resolve a `#7616` canonical `RecordSupportRef` list relative to `parent` into
;: a move-only `VerifiedSupportGeneration`. Rejects empty, mixed directory/files,
;: unsorted, or invalid references before opening any file.
(define (resolve-record-support-refs!
  [parent : (& rooted.Directory)]
  [refs : (& (__tl_dyn-array RecordSupportRef))]
  [expected-cross-tag : i64]
  [component-verify
    : (-> (& vi VerifierInput) (&mut rd rooted.Reader) VerifierDecision)]
  [cross-verify
    : (-> (& ci CrossVerifyInput) (& dir rooted.Directory) VerifierDecision)]
  [cancel : (-> bool)]) : ResolveSupportResult
  (let
    [n : i64 (array-length (deref refs))]
    (when
      (<= n 0)
      (return
        (ResolveSupportErr
          (SupportVerifyReport false (EmptyPlan) -1 0 rooted.Closed 0))))
    (let
      [first-dir : String
        (string.copy (& (array-ref (deref refs) 0).support-dir))]
      [is-dir : bool (not (string.eq (& first-dir) ""))]
      [bindings : (__tl_dyn-array ComponentBinding)
        (__tl_make-array ComponentBinding n)]
      [targets : (__tl_dyn-array SupportFileTarget)
        (__tl_make-array SupportFileTarget n)]
      (for [i (iterator.range 0 n)]
        (let
          [r (& (array-ref (deref refs) i))]
          (unless
            (string.eq (& r.support-dir) (& first-dir))
            (return
              (ResolveSupportErr
                (SupportVerifyReport
                  false
                  (RecordBindingMismatch)
                  i
                  0
                  rooted.Closed
                  0))))
          (set!
            (array-ref bindings i)
            (ComponentBinding
              (string.copy (& r.role))
              (string.copy (& r.name))
              r.length
              (sha.Sha256Digest (sha.digest-bytes (& r.digest)))
              (copy-mode (& r.mode))
              r.verifier-tag))
          (set!
            (array-ref targets i)
            (SupportFileTarget
              (string.copy (& r.role))
              (string.copy (& r.name))))))
      (if is-dir
        (resolve-published-support-directory!
          parent
          (& first-dir)
          (& bindings)
          expected-cross-tag
          component-verify
          cross-verify
          cancel)
        (resolve-published-support-files!
          parent
          (& targets)
          (& bindings)
          expected-cross-tag
          component-verify
          cross-verify
          cancel)))))

;: True when `gen` has been closed.
(define (generation-closed? [gen : (& VerifiedSupportGeneration)]) : bool
  gen.inner.state.closed)

;: Borrow the verification report retained inside `VerifiedSupportGeneration`.
(define (generation-report [gen : (& g VerifiedSupportGeneration)]) : (&
    g
    SupportVerifyReport)
  (& gen.inner.state.report))

;: True when `gen` was resolved from a published immutable support directory.
(define (generation-is-directory? [gen : (& VerifiedSupportGeneration)]) : bool
  gen.inner.state.is-directory)

;: Borrow the canonical support directory name (empty for declared files mode).
(define (generation-support-dir-name [gen : (& g VerifiedSupportGeneration)]) : (&
    g
    str)
  (& gen.inner.state.support-dir-name))

;: Cross-artifact verifier tag recorded for `gen`.
(define (generation-cross-verifier-tag [gen : (& VerifiedSupportGeneration)]) : i64
  gen.inner.state.cross-verifier-tag)

;: Number of verified components retained in `gen`.
(define (generation-component-count [gen : (& VerifiedSupportGeneration)]) : i64
  (array-length gen.inner.state.bindings))

;: Borrow the `index`th canonical verified `ComponentBinding` in `gen`.
(define (generation-binding-at
  [gen : (& g VerifiedSupportGeneration)]
  [index : i64]) : (& g ComponentBinding)
  (& (array-ref gen.inner.state.bindings index)))

;: Borrow the `index`th published one-component name in `gen`.
(define (generation-final-name-at
  [gen : (& g VerifiedSupportGeneration)]
  [index : i64]) : (& g str)
  (& (array-ref gen.inner.state.final-names index)))

;: Borrow the `index`th verified physical `ReaderSnapshot` captured at resolution.
(define (generation-snapshot-at
  [gen : (& g VerifiedSupportGeneration)]
  [index : i64]) : (& g rooted.ReaderSnapshot)
  (& (array-ref gen.inner.state.snapshots index)))

;: Find the canonical index of `role` in `gen`, or -1 when absent or closed.
(define (generation-find-role
  [gen : (& VerifiedSupportGeneration)]
  [role : (& str)]) : i64
  (when gen.inner.state.closed (return -1))
  (find-binding-by-role (& gen.inner.state.bindings) role))

;: Query a fresh physical `ReaderSnapshot` from the `index`th retained reader.
(define (generation-current-snapshot
  [gen : (& VerifiedSupportGeneration)]
  [index : i64]
  [cancel : (-> fs.RootedReadStep bool)]) : GenerationSnapshotResult
  (when
    (or
      gen.inner.state.closed
      (< index 0)
      (>= index (array-length gen.inner.state.readers.live))
      (not (array-ref gen.inner.state.readers.live index)))
    (return (GenerationSnapshotErr rooted.Closed)))
  (GenerationSnapshotOk
    (rooted.reader-snapshot
      (& (array-ref gen.inner.state.readers.slots index))
      cancel)))

;: Direct zero-copy read from the `index`th retained verified reader.
(define (generation-read-into!
  [gen : (&mut VerifiedSupportGeneration)]
  [index : i64]
  [storage : (&mut bytes)]
  [count : i64]
  [cancel : (-> fs.RootedReadStep bool)]) : rooted.ReadResult
  (when
    (or
      gen.inner.state.closed
      (< index 0)
      (>= index (array-length gen.inner.state.readers.live))
      (not (array-ref gen.inner.state.readers.live index)))
    (return (Err rooted.Closed)))
  (rooted.read-into!
    (&mut (array-ref gen.inner.state.readers.slots index))
    storage
    count
    cancel))

;: Rewind the `index`th retained verified reader back to byte offset zero.
(define (generation-rewind-reader!
  [gen : (&mut VerifiedSupportGeneration)]
  [index : i64]
  [cancel : (-> fs.RootedReadStep bool)]) : rooted.Outcome
  (when
    (or
      gen.inner.state.closed
      (< index 0)
      (>= index (array-length gen.inner.state.readers.live))
      (not (array-ref gen.inner.state.readers.live index)))
    (return rooted.Closed))
  (rooted.rewind-reader!
    (&mut (array-ref gen.inner.state.readers.slots index))
    cancel))

;: Close all retained readers in place, marking `gen` closed so any subsequent
;: read or snapshot attempt is deterministically rejected.
(define (close-verified-generation-in-place!
  [gen : (&mut VerifiedSupportGeneration)]) : rooted.Outcome
  (close-verified-generation-state! (&mut gen.inner.state)))

;: Explicitly consume `gen` and close all retained verified readers once.
(define (close-verified-generation! [gen : VerifiedSupportGeneration]) : rooted.Outcome
  (let
    [inner : VerifiedSupportGenerationInner gen.inner]
    [res : rooted.Outcome (close-verified-generation-state! (&mut inner.state))]
    (drop-verified-generation-inner inner)
    res))