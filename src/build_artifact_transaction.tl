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
(define (cleanup-state! [state : (&mut StageState)]) : CleanupReport
  (when state.closed (return (no-cleanup-report)))
  (set! state.closed true)
  (set! state.phase (PhaseClosed))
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
      state.stage-created
      (let
        [id-status : rooted.Status
          (rooted.directory-at
            (state-parent state)
            (& state.stage-name)
            (state-stage state))]
        (set! stage-identity id-status.operation)
        (set! stage-identity-close id-status.close))
      ;; Unlink ONLY known still-private component names created by this stage
      ;; through our retained private `stage` handle (never recursive walk).
      (let
        [n : i64 (array-length state.entries)]
        [unlinked-any : bool false]
        [all-unlinks-clean : bool true]
        (for [i (iterator.range 0 n)]
          (when
            (array-ref state.entries i).created
            (set! unlinked-any true)
            (let
              [name : String
                (string.copy (& (array-ref state.plan.specs i).name))]
              [u : rooted.Status
                (rooted.unlink-entry!
                  (state-stage state)
                  (& name)
                  rooted.never-cancelled)]
              (when
                (not (rooted.ok? u.operation))
                (when
                  (outcome-ok-or-closed? unlink-op)
                  (set! unlink-op u.operation))
                (unless
                  (match u.operation
                    [(NotFound) true]
                    [_ false])
                  (set! all-unlinks-clean false)))
              (when
                (and
                  (not (outcome-ok-or-closed? u.close))
                  (outcome-ok-or-closed? unlink-close))
                (set! unlink-close u.close))
              unit)))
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
          (set! stage-close (close-dir-slot! (&mut state.dirs) 1))
          unit)
        ;; Remove the empty stage directory ONLY when `directory-at` proved
        ;; `stage-name` still names our private stage and unlinks finished.
        (when
          (and
            (rooted.ok? stage-identity)
            (outcome-ok-or-closed? stage-identity-close)
            all-unlinks-clean)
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
    (cfg
      windows
      (when
        (not state.stage-created)
        (set! stage-close (close-dir-slot! (&mut state.dirs) 1)))
      (set! stage-close (close-dir-slot! (&mut state.dirs) 1)))
    (set! parent-close (close-dir-slot! (&mut state.dirs) 0))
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

(define (cleanup-inner! [inner : (&mut StageInner)]) : CleanupReport
  (cleanup-state! (&mut inner.state)))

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
              pclose)))))))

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
  [verify : (-> (& VerifierInput) (&mut rooted.Reader) VerifierDecision)]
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
  [verify : (-> (& VerifierInput) (&mut rooted.Reader) VerifierDecision)]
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