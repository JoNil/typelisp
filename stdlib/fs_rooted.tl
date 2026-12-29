;# Rooted staging and read-only access through retained directories on Linux and Windows.
;# Bind each acquisition with its declared cleanup and inspect its status before use.
;#
;# ```typelisp
;# (import stdlib.fs_rooted as rooted)
;# (define (main) : i64
;#   (with ([dir (rooted.open-root "." rooted.never-cancelled) rooted.drop-directory])
;#     (if (and (rooted.ok? (rooted.directory-status (& dir)).operation)
;#              (rooted.ok? (rooted.close-directory! (&mut dir))))
;#       42
;#       1)))
;# ```
(import stdlib.fs)
(cfg (not windows) (import stdlib.byte_buf))
(cfg (not windows) (import stdlib.fs_rooted_linux as native))
(cfg (not windows) (import stdlib.string))
(cfg (not windows) (import stdlib.string_utf8))
(cfg windows (import stdlib.fs_rooted_windows as native))
(cfg test (import stdlib.test))

;: Stable creation and I/O results. InvalidUtf8 carries the decoder's failure byte offset.
(defenum Outcome
  (Ok)
  (InvalidComponent)
  (InvalidUtf8 i64)
  (NameTooLong)
  (NotFound)
  (AlreadyExists)
  (UnsafeResolution)
  (WrongKind)
  (PermissionDenied)
  (Unsupported)
  (IoFailure)
  (Cancelled)
  (LengthMismatch)
  (WriteFailure)
  (ModeFailure)
  (FlushFailure)
  (CloseFailure)
  (Closed)
  (SharingViolation)
  (ReadOnly)
  (CrossDevice))

;: Operation and close results. Closed in the close slot means no close was attempted.
(defstruct Status
  (operation Outcome)
  (close Outcome))

;: Completion status and executable intent for the caller's inventory.
(defstruct Finished
  (status Status)
  (executable bool))

;: A move-only owner of one native directory in the active arena.
(cfg
  (not windows)
  (defstruct Directory
    (:cleanup drop-directory)
    (owner native.FsLinuxRootedDirectory (:opaque) (:owned))
    (local-error Outcome (:opaque))))

;: A move-only owner of one native directory in the active arena.
(cfg
  windows
  (defstruct Directory
    (:cleanup drop-directory)
    (owner native.Directory (:opaque) (:owned))))

;: A move-only owner of one exclusively created file in the active arena.
(cfg
  (not windows)
  (defstruct File
    (:cleanup drop-file)
    (owner native.FsLinuxRootedFile (:opaque) (:owned))
    (local-error Outcome (:opaque))))

;: A move-only owner of one exclusively created file in the active arena.
(cfg
  windows
  (defstruct File
    (:cleanup drop-file)
    (owner native.File (:opaque) (:owned))))

;: True for a successful operation.
(define (ok? [outcome : Outcome]) : bool
  (match outcome
    [(Ok) true]
    [_ false]))

;: True only after both file completion and its one close succeed.
(define (finished? [result : Finished]) : bool
  (and (ok? result.status.operation) (ok? result.status.close)))

;: A cancellation callback for callers without cancellation state.
(define (never-cancelled) : bool
  false)

;: Translate Linux creation outcomes into the portable taxonomy.
(cfg
  (not windows)
  (define (linux-outcome [outcome : native.FsLinuxRootedResult]) : Outcome
    (match outcome
      [(LinuxRootedOk) Ok]
      [(LinuxRootedInvalidComponent) InvalidComponent]
      [(LinuxRootedNameTooLong) NameTooLong]
      [(LinuxRootedNotFound) NotFound]
      [(LinuxRootedAlreadyExists) AlreadyExists]
      [(LinuxRootedUnsafeResolution) UnsafeResolution]
      [(or (LinuxRootedIdentityChanged) (LinuxRootedSourceChanged))
        UnsafeResolution]
      [(LinuxRootedWrongKind) WrongKind]
      [(LinuxRootedPermissionDenied) PermissionDenied]
      [(LinuxRootedUnsupported) Unsupported]
      [(LinuxRootedCancelled) Cancelled]
      [(LinuxRootedLengthMismatch) LengthMismatch]
      [(LinuxRootedWriteFailure) WriteFailure]
      [(LinuxRootedModeFailure) ModeFailure]
      [(LinuxRootedFlushFailure) FlushFailure]
      [(LinuxRootedCloseFailure) CloseFailure]
      [(LinuxRootedClosed) Closed]
      [(LinuxRootedCrossDevice) CrossDevice]
      [_ IoFailure])))

;: Translate Windows creation outcomes into the portable taxonomy.
(cfg
  windows
  (define (windows-outcome [outcome : native.Outcome]) : Outcome
    (match outcome
      [(Ok) Ok]
      [(InvalidComponent) InvalidComponent]
      [(InvalidUtf8 offset) (InvalidUtf8 offset)]
      [(NameTooLong) NameTooLong]
      [(NotFound) NotFound]
      [(AlreadyExists) AlreadyExists]
      [(UnsafeResolution) UnsafeResolution]
      [(WrongKind) WrongKind]
      [(PermissionDenied) PermissionDenied]
      [(Unsupported) Unsupported]
      [(IoFailure) IoFailure]
      [(Cancelled) Cancelled]
      [(LengthMismatch) LengthMismatch]
      [(WriteFailure) WriteFailure]
      [(FlushFailure) FlushFailure]
      [(CloseFailure) CloseFailure]
      [(Closed) Closed]
      [(SharingViolation) SharingViolation]
      [(ReadOnly) ReadOnly]
      ;; These outcomes belong to the native staging and publication API.
      [(NotAttempted) IoFailure]
      [(CrossVolume) CrossDevice]
      [(NotEmpty) IoFailure]
      [(DispositionMarked) IoFailure]
      ;; These belong to the native source-rewrite guard and snapshot API.
      [(IdentityChanged) IoFailure]
      [(SourceChanged) IoFailure]
      [(AttributesUnsupported) IoFailure]
      [(AttributeMismatch) IoFailure]
      [(LockConflict) IoFailure])))

;: Translate the independent Windows operation and close results.
(cfg
  windows
  (define (windows-status [status : native.Status]) : Status
    (Status (windows-outcome status.operation) (windows-outcome status.close))))

;: Inspect directory acquisition and its recorded close outcome.
(define (directory-status [dir : (& Directory)]) : Status
  (cfg
    windows
    (windows-status (native.directory-status (& dir.owner)))
    (Status
      (match dir.local-error
        [(InvalidUtf8 offset) (InvalidUtf8 offset)]
        [(NameTooLong) NameTooLong]
        [_ (linux-outcome (native.linux-rooted-directory-result (& dir.owner)))])
      (linux-outcome (native.linux-rooted-directory-close-result (& dir.owner))))))

;: Inspect file acquisition or completion and its recorded close outcome.
(define (file-status [file : (& File)]) : Status
  (cfg
    windows
    (windows-status (native.file-status (& file.owner)))
    (Status
      (match file.local-error
        [(InvalidUtf8 offset) (InvalidUtf8 offset)]
        [(NameTooLong) NameTooLong]
        [(LengthMismatch) LengthMismatch]
        [_ (linux-outcome (native.linux-rooted-file-result (& file.owner)))])
      (linux-outcome (native.linux-rooted-file-close-result (& file.owner))))))

;: Open a caller-selected directory, checking its final node. The prefix is caller-trusted.
;: The native owner state and checked native path buffer allocate in the active arena.
(define (open-root [path : (& str)] [cancel : (-> bool)]) : Directory
  (cfg
    windows
    (Directory (native.open-root path cancel))
    (let
      [len : i64 (string.string-length path)]
      (Directory
        (if (and (> len 1) (= (string.char-at path (- len 1)) '/'))
          (native.linux-rooted-failed-directory
            native.LinuxRootedInvalidComponent)
          (native.linux-rooted-open-root path cancel))
        Ok))))

;: Extend the Linux leaf's byte-shape checks with the shared UTF-8 decoder.
(cfg
  (not windows)
  (define (linux-component-outcome [name : (& str)]) : Outcome
    (cond
      [(>
          (string.string-length name)
          native.fs-linux-rooted-component-max-bytes)
        NameTooLong]
      [(not (native.linux-rooted-component-valid? name)) InvalidComponent]
      [else
        (match (string_utf8.validate name)
          [(Valid) Ok]
          [(Invalid failure) (InvalidUtf8 failure.failure-offset)])])))

;: Exclusively create one UTF-8 child directory relative to the retained parent.
;: Allocates owner state and a bounded native name buffer in the active arena.
(define (create-directory
  [parent : (& Directory)]
  [name : (& str)]
  [cancel : (-> bool)]) : Directory
  (cfg
    windows
    (Directory (native.create-directory (& parent.owner) name 255 cancel))
    (let
      [validation : Outcome (linux-component-outcome name)]
      (Directory
        (if (ok? validation)
          (native.linux-rooted-create-directory (& parent.owner) name cancel)
          (native.linux-rooted-failed-directory
            native.LinuxRootedInvalidComponent))
        validation))))

;: Exclusively claim a staging directory for an external process to populate.
;: Use publish-directory! or remove-owned-tree! to finish the claim.
(define (create-population-directory
  [parent : (& Directory)]
  [name : (& str)]
  [_rollback : (&mut Outcome)]
  [cancel : (-> bool)]) : Directory
  (cfg
    windows
    (Directory
      (native.create-population-directory (& parent.owner) name 255 cancel))
    (let
      [validation : Outcome (linux-component-outcome name)]
      [claimed : bool false]
      [dir : Directory
        (Directory
          (if (ok? validation)
            (native.linux-rooted-claim-directory
              (& parent.owner)
              name
              (&mut claimed)
              cancel)
            (native.linux-rooted-failed-directory
              native.LinuxRootedInvalidComponent))
          validation)]
      (when
        (and claimed (not (ok? (directory-status (& dir)).operation)))
        (set!
          (deref _rollback)
          (linux-outcome
            (native.linux-rooted-remove-empty-directory
              (& parent.owner)
              name
              never-cancelled))))
      dir)))

;: Exclusively create one UTF-8 regular file relative to the retained parent.
;: Allocates owner state and a bounded native name buffer in the active arena.
(define (create-file
  [parent : (& Directory)]
  [name : (& str)]
  [cancel : (-> bool)]) : File
  (cfg
    windows
    (File (native.create-file (& parent.owner) name 255 cancel))
    (let
      [validation : Outcome (linux-component-outcome name)]
      (File
        (if (ok? validation)
          (native.linux-rooted-create-file (& parent.owner) name cancel)
          (native.linux-rooted-failed-file native.LinuxRootedInvalidComponent))
        validation))))

;: Pin one created inode until publication. Keeping the reader live prevents
;: an unlink and recreate from recycling the same device and inode numbers.
(cfg
  (not windows)
  (defstruct FileIdentity
    (:cleanup drop-file-identity)
    (pin native.FsLinuxRootedReadFile (:opaque) (:owned))))

;: Retain the volume and file ID without keeping a child handle open across
;: a Windows directory rename.
(cfg
  windows
  (defstruct FileIdentity
    (:cleanup drop-file-identity)
    (id native.FileId (:opaque))
    (valid bool (:opaque))))

;: Allocate one empty identity in the active arena.
(define (empty-file-identity) : FileIdentity
  (cfg
    windows
    (FileIdentity
      (native.FileId (cast 0 : u64) (cast 0 : u64) (cast 0 : u64))
      false)
    (FileIdentity
      (native.linux-rooted-failed-read-file native.LinuxRootedClosed))))

;: Record the identity through the live exclusive writer. On Linux, acquire
;: the pin relative to the parent and compare it with the writer before use.
;: The caller must close the identity even if recording or finishing fails.
(define (record-file!
  [identity : (&mut FileIdentity)]
  [_parent : (& Directory)]
  [_name : (& str)]
  [file : (& File)]) : Status
  (cfg
    windows
    (let
      [result
        (windows-outcome
          (native.created-file-id (& file.owner) (&mut identity.id)))]
      (set! identity.valid (ok? result))
      (Status result Closed))
    (let
      [validation (linux-component-outcome _name)]
      (unless (ok? validation) (return (Status validation Closed)))
      (let
        [result
          (native.linux-rooted-pin-created-file!
            (&mut identity.pin)
            (& _parent.owner)
            _name
            (& file.owner)
            never-cancelled)]
        (Status (linux-outcome result.operation) (linux-outcome result.close))))))

;: Check the physical file under a retained parent without following links.
;: The temporary observation handle's close is reported independently.
(define (file-at
  [parent : (& Directory)]
  [name : (& str)]
  [identity : (& FileIdentity)]) : Status
  (cfg
    windows
    (with
      ([reader
          (native.open-reader (& parent.owner) name 255 never-cancelled)
          native.drop-reader])
      (let
        [opened (windows-status (native.reader-status (& reader)))]
        (unless (ok? opened.operation) (return opened))
        (let
          [current (native.source-snapshot (& reader) never-cancelled)]
          [result : Outcome
            (cond
              [(not identity.valid) Closed]
              [(not (native.source-identified? (& current)))
                (windows-outcome (native.source-result (& current)))]
              [(native.same-id? (& identity.id) (& current.id)) Ok]
              [else UnsafeResolution])]
          (Status result (windows-outcome (native.close-reader! (&mut reader)))))))
    (let
      [validation (linux-component-outcome name)]
      (unless (ok? validation) (return (Status validation Closed)))
      (let
        [held
          (native.linux-rooted-read-file-source-snapshot
            (& identity.pin)
            never-cancelled)]
        [result
          (native.linux-rooted-source-revalidate
            (& parent.owner)
            name
            (& held)
            never-cancelled)]
        (Status (linux-outcome result.operation) (linux-outcome result.close))))))

;: Release a recorded file identity. Closed means no pin needed closing.
(define (close-file-identity! [identity : (&mut FileIdentity)]) : Outcome
  (cfg
    windows
    (begin
      (set! identity.valid false)
      Closed)
    (linux-outcome (native.linux-rooted-read-file-close! (&mut identity.pin)))))

;: Open a standalone read-only query's root with the same final-component
;: policy as open-root, without requiring a cancellation source.
(define (inspect-root [path : (& str)]) : Directory
  (cfg
    windows
    (Directory (native.inspect-root path))
    (let
      [len (string.string-length path)]
      (Directory
        (if (and (> len 1) (= (string.char-at path (- len 1)) '/'))
          (native.linux-rooted-failed-directory
            native.LinuxRootedInvalidComponent)
          (native.linux-rooted-inspect-root path))
        Ok))))

;: Poll for a non-interruptible read-only walk.
(define (continue-read [_step : fs.RootedReadStep]) : bool
  false)

;: Open an existing physical directory relative to the retained parent for a
;: standalone read-only inventory step, without requiring a cancellation source.
(define (inspect-directory [parent : (& Directory)] [name : (& str)]) : Directory
  (cfg
    windows
    (Directory (native.inspect-directory (& parent.owner) name 255))
    (let
      [validation : Outcome (linux-component-outcome name)]
      (Directory
        (if (ok? validation)
          (native.linux-rooted-inspect-directory (& parent.owner) name)
          (native.linux-rooted-failed-directory
            native.LinuxRootedInvalidComponent))
        validation))))

;: Open an existing physical directory relative to the retained parent without
;: following links or crossing mounts, returning the same move-only authority
;: as create-directory. Reuses component validation and preserves independent
;: operation and close outcomes. On Linux, literal backslash is a single byte
;: in one component name (no traversal); Windows rejects backslash and colon.
(define (reopen-directory
  [parent : (& Directory)]
  [name : (& str)]
  [cancel : (-> bool)]) : Directory
  (cfg
    windows
    (Directory (native.reopen-directory (& parent.owner) name 255 cancel))
    (let
      [validation : Outcome (linux-component-outcome name)]
      (Directory
        (if (ok? validation)
          (native.linux-rooted-reopen-directory (& parent.owner) name cancel)
          (native.linux-rooted-failed-directory
            native.LinuxRootedInvalidComponent))
        validation))))

;: Each scan uses a fresh read-only cursor, independent of the retained owner.
;: NUL-separated names keep embedded newlines and exact Git spelling intact.
(defstruct Listing
  (status Status)
  (names String)
  (count i64))

;: Limit the listing's total bytes (including terminators) and number of
;: names. Check both outcomes before consuming names in the active arena.
(define (list-directory
  [dir : (& Directory)]
  [byte-limit : i64]
  [name-limit : i64]
  [cancel : (-> fs.RootedReadStep bool)]) : Listing
  (when
    (or (< byte-limit 0) (< name-limit 0))
    (return (Listing (Status LengthMismatch Closed) "" 0)))
  (let
    [result
      (cfg
        windows
        (native.list-directory (& dir.owner) byte-limit name-limit cancel)
        (native.linux-rooted-list-directory
          (& dir.owner)
          byte-limit
          name-limit
          cancel))]
    [status
      (cfg
        windows
        (windows-status (tuple-ref result 0))
        (let
          [scan (tuple-ref result 0)]
          (Status (linux-outcome scan.operation) (linux-outcome scan.close))))]
    (Listing status (tuple-ref result 1) (tuple-ref result 2))))

;: A move-only read cursor for one existing physical regular file.
(cfg
  (not windows)
  (defstruct Reader
    (:cleanup drop-reader)
    (owner native.FsLinuxRootedReadFile (:opaque) (:owned))
    (local-error Outcome (:opaque))))

(cfg
  windows
  (defstruct Reader
    (:cleanup drop-reader)
    (owner native.Reader (:opaque) (:owned))))

;: Open one UTF-8 component without following links. Bind with drop-reader.
(define (open-reader
  [parent : (& Directory)]
  [name : (& str)]
  [cancel : (-> fs.RootedReadStep bool)]) : Reader
  (cfg
    windows
    (Reader
      (native.inspect-reader (& parent.owner) name 255 (cancel fs.OpenReader)))
    (let
      [validation (linux-component-outcome name)]
      (Reader
        (if (ok? validation)
          (if (cancel fs.OpenReader)
            (native.linux-rooted-failed-read-file native.LinuxRootedCancelled)
            (native.linux-rooted-inspect-file (& parent.owner) name))
          (native.linux-rooted-failed-read-file
            native.LinuxRootedInvalidComponent))
        validation))))

;: Inspect acquisition and any close after a failed kind check.
(define (reader-status [reader : (& Reader)]) : Status
  (cfg
    windows
    (windows-status (native.reader-status (& reader.owner)))
    (Status
      (match reader.local-error
        [(InvalidUtf8 offset) (InvalidUtf8 offset)]
        [(NameTooLong) NameTooLong]
        [_
          (linux-outcome
            (native.linux-rooted-read-file-result (& reader.owner)))])
      (linux-outcome
        (native.linux-rooted-read-file-close-result (& reader.owner))))))

;: Match the size and, on Linux, owner execute bit through the read cursor.
(define (check-reader
  [reader : (& Reader)]
  [length : i64]
  [_executable : bool]
  [cancel : (-> fs.RootedReadStep bool)]) : Outcome
  (when (cancel fs.CheckReader) (return Cancelled))
  (cfg
    windows
    (let
      [result (native.reader-info (& reader.owner))]
      [info (tuple-ref result 1)]
      [operation (native.reader-info-outcome (tuple-ref result 0) (& info))]
      (cond
        [(not (native.ok-outcome? operation)) (windows-outcome operation)]
        [(!= length info.length) LengthMismatch]
        [else Ok]))
    (let
      [info (native.linux-rooted-inspect-metadata (& reader.owner))]
      (cond
        [(not (native.linux-rooted-result-ok? info.result))
          (linux-outcome info.result)]
        [(!= length info.length) LengthMismatch]
        [(!= _executable info.executable) ModeFailure]
        [else Ok]))))

;: A positive request returns progress or zero at EOF. Storage is caller-owned.
(defenum ReadResult
  (:must-use)
  (Ok i64)
  (Err Outcome))

;: Read up to one MiB into initialized storage. A short read is progress.
(define (read-into!
  [reader : (&mut Reader)]
  [storage : (&mut bytes)]
  [count : i64]
  [cancel : (-> fs.RootedReadStep bool)]) : ReadResult
  (when (or (<= count 0) (> count 1048576)) (return (Err LengthMismatch)))
  (cfg
    windows
    (match (native.read-once!
      (&mut reader.owner)
      storage
      count
      (cancel fs.ReadBytes))
      [(Progress n) (Ok n)]
      [(EndOfFile) (Ok 0)]
      [(ZeroRequest) (Err LengthMismatch)]
      [(ReadError reason) (Err (windows-outcome reason))])
    (begin
      (while (not (cancel fs.ReadBytes))
        (match (native.linux-rooted-read-once!
          (&mut reader.owner)
          storage
          count)
          [(Interrupted) unit]
          [(Complete result)
            (return
              (if (native.linux-rooted-read-into-ok? (& result))
                (Ok (native.linux-rooted-read-into-count (& result)))
                (Err
                  (linux-outcome
                    (native.linux-rooted-read-into-operation (& result))))))]))
      (Err Cancelled))))

;: Release a reader once. A second call returns Closed.
(define (close-reader! [reader : (&mut Reader)]) : Outcome
  (cfg
    windows
    (windows-outcome (native.close-reader! (&mut reader.owner)))
    (linux-outcome (native.linux-rooted-read-file-close! (&mut reader.owner)))))

;: Reset a live reader cursor to byte offset zero without reopening its path.
(define (rewind-reader!
  [reader : (&mut Reader)]
  [cancel : (-> fs.RootedReadStep bool)]) : Outcome
  (cfg
    windows
    (windows-outcome
      (native.rewind!
        (&mut reader.owner)
        (lambda () : bool
          (cancel fs.ReadBytes))))
    (linux-outcome
      (native.linux-rooted-read-file-rewind!
        (&mut reader.owner)
        (lambda () : bool
          (cancel fs.ReadBytes))))))

;: Verified metadata and opaque physical identity captured from a live reader.
(cfg
  (not windows)
  (defstruct ReaderSnapshot
    (result Outcome)
    (length i64)
    (permissions i64)
    (executable bool)
    (links u64)
    (device u64 (:opaque))
    (inode u64 (:opaque))))

;: Verified metadata and opaque physical identity captured from a live reader.
(cfg
  windows
  (defstruct ReaderSnapshot
    (result Outcome)
    (length i64)
    (permissions i64)
    (executable bool)
    (links u64)
    (id native.FileId (:opaque))))

;: Snapshot exact metadata and physical identity from the live read handle.
(define (reader-snapshot
  [reader : (& Reader)]
  [cancel : (-> fs.RootedReadStep bool)]) : ReaderSnapshot
  (cfg
    windows
    (let
      [snap : native.SourceSnapshot
        (native.source-snapshot
          (& reader.owner)
          (lambda () : bool
            (cancel fs.CheckReader)))]
      [outcome : Outcome
        (match snap.result
          [(AttributesUnsupported) Unsupported]
          [_ (windows-outcome snap.result)])]
      (ReaderSnapshot
        outcome
        snap.length
        (cast snap.attributes : i64)
        false
        snap.links
        snap.id))
    (let
      [snap : native.FsLinuxRootedSourceSnapshot
        (native.linux-rooted-read-file-source-snapshot
          (& reader.owner)
          (lambda () : bool
            (cancel fs.CheckReader)))]
      [outcome : Outcome (linux-outcome snap.result)]
      (ReaderSnapshot
        outcome
        snap.length
        snap.permissions
        (!= (bit-and snap.permissions 64) 0)
        snap.links
        snap.device
        snap.inode))))

(define (snapshot-identified? [snapshot : (& ReaderSnapshot)]) : bool
  (and
    (> snapshot.links (cast 0 : u64))
    (match snapshot.result
      [(Ok) true]
      [(Unsupported) true]
      [_ false])))

;: True when both snapshots carry valid physical identity for the same file.
(define (same-file-identity?
  [left : (& ReaderSnapshot)]
  [right : (& ReaderSnapshot)]) : bool
  (and
    (snapshot-identified? left)
    (snapshot-identified? right)
    (cfg
      windows
      (native.same-id? (& left.id) (& right.id))
      (and (= left.device right.device) (= left.inode right.inode)))))

;: Linux name mutations require a directory controlled by the effective user.
;: Windows callers choose a cache root with a trusted ACL.
(define (directory-control [dir : (& Directory)]) : Outcome
  (cfg
    windows
    (directory-status dir).operation
    (linux-outcome (native.linux-rooted-directory-control (& dir.owner)))))

;: Report whether `dir` is on a volume that admits rooted directory publication.
;: Windows requires a local NTFS or ReFS volume; Linux checks directory control.
(define (publication-volume [dir : (& Directory)]) : Outcome
  (cfg
    windows
    (windows-outcome (native.publication-volume (& dir.owner)))
    (directory-control dir)))

;: Closed means no flush or close was attempted, respectively.
(defstruct Mutation
  (operation Outcome)
  (flush Outcome)
  (close Outcome))

(cfg
  windows
  (define (windows-mutation [result : native.Publication] [close : Outcome]) : Mutation
    (Mutation
      (windows-outcome result.operation)
      (match result.flush
        [(NotAttempted) Closed]
        [_ (windows-outcome result.flush)])
      close)))

;: Report whether `name` under the retained parent still names the retained
;: directory `dir`. Ok means it does; UnsafeResolution means it names another
;: object or a link. Linux compares device and inode numbers, and Windows the
;: volume serial number and file ID. The close slot holds the close outcome of
;: the temporary observation handle.
(define (directory-at
  [parent : (& Directory)]
  [name : (& str)]
  [dir : (& Directory)]) : Status
  (cfg
    windows
    (windows-status
      (native.directory-at
        (& parent.owner)
        name
        255
        (& dir.owner)
        never-cancelled))
    (let
      [validation : Outcome (linux-component-outcome name)]
      (if (ok? validation)
        (let
          [result : native.FsLinuxRootedFinishResult
            (native.linux-rooted-directory-at
              (& parent.owner)
              name
              (& dir.owner))]
          (Status (linux-outcome result.operation) (linux-outcome result.close)))
        (Status validation Closed)))))

;: Move the acquired staging directory into an empty destination name.
;: Windows renames the retained handle itself. Linux renames by name: callers
;: must exclude every other mutation of the source name until this returns.
;: Linux checks that the source name still names `dir` before the rename and
;: that the target names it after. Whenever that post-check fails, it moves
;: the entry back to the source name and returns the check's own failure:
;: UnsafeResolution for a different object, WrongKind for a non-directory, or
;: IoFailure when the observation open fails. Until then the target name can
;: briefly show the foreign entry, and if the move back fails, that entry stays
;: at the target and is not deleted.
(define (publish-directory!
  [_parent : (& Directory)]
  [_name : (& str)]
  [dir : (&mut Directory)]
  [destination : (& Directory)]
  [target : (& str)]
  [cancel : (-> bool)]) : Mutation
  (cfg
    windows
    (let
      [result : (Tuple native.Publication native.Outcome)
        (native.publish-owned-directory!
          (& dir.owner)
          (& destination.owner)
          target
          cancel)]
      (windows-mutation
        (tuple-ref result 0)
        (windows-outcome (tuple-ref result 1))))
    (let
      [result : native.FsLinuxRootedFinishResult
        (native.linux-rooted-publish-directory
          (& _parent.owner)
          _name
          (& dir.owner)
          (& destination.owner)
          target
          cancel)]
      (Mutation
        (linux-outcome result.operation)
        Closed
        (linux-outcome result.close)))))

;: Move the currently named entry under the caller's coordination guard.
(define (quarantine-entry
  [parent : (& Directory)]
  [name : (& str)]
  [target : (& str)]) : Mutation
  (cfg
    windows
    (let
      [result : (Tuple native.Publication native.Outcome)
        (native.rename-entry-no-replace
          (& parent.owner)
          name
          (& parent.owner)
          target)]
      (windows-mutation
        (tuple-ref result 0)
        (windows-outcome (tuple-ref result 1))))
    (Mutation
      (linux-outcome
        (native.linux-rooted-rename-no-replace
          (& parent.owner)
          name
          (& parent.owner)
          target
          never-cancelled))
      Closed
      Closed)))

;: Atomically move one entry from `source-parent`/`source-name` to
;: `dest-parent`/`dest-name` only when `dest-name` is absent.
;: Fails with `AlreadyExists` on collision without replacing or following a
;: destination symlink or reparse point. Cancellation is polled only before
;: issuing the native rename; once rename succeeds, `operation` stays `Ok` and
;: any handle close error is reported independently in `close`.
(define (publish-entry!
  [source-parent : (& Directory)]
  [source-name : (& str)]
  [dest-parent : (& Directory)]
  [dest-name : (& str)]
  [cancel : (-> bool)]) : Mutation
  (cfg
    windows
    (match (native.wide-name source-name true 255)
      [(Rejected reason) (Mutation (windows-outcome reason) Closed Closed)]
      [(Encoded _)
        (match (native.wide-name dest-name true 255)
          [(Rejected reason) (Mutation (windows-outcome reason) Closed Closed)]
          [(Encoded _)
            (let
              [result : (Tuple native.Publication native.Outcome)
                (native.rename-entry
                  (& source-parent.owner)
                  source-name
                  (& dest-parent.owner)
                  dest-name
                  native.NoReplace
                  cancel)]
              (windows-mutation
                (tuple-ref result 0)
                (windows-outcome (tuple-ref result 1))))])])
    (let
      [src-check : Outcome (linux-component-outcome source-name)]
      (unless (ok? src-check) (return (Mutation src-check Closed Closed)))
      (let
        [dst-check : Outcome (linux-component-outcome dest-name)]
        (unless (ok? dst-check) (return (Mutation dst-check Closed Closed)))
        (Mutation
          (linux-outcome
            (native.linux-rooted-rename-no-replace
              (& source-parent.owner)
              source-name
              (& dest-parent.owner)
              dest-name
              cancel))
          Closed
          Closed)))))

;: Atomically move one entry from `source-parent`/`source-name` to
;: `dest-parent`/`dest-name`, replacing any existing entry current at cutover
;: time without following a destination symlink or reparse point.
;: Cancellation is polled only before issuing the native rename; once rename
;: succeeds, `operation` stays `Ok` and any handle close error is reported
;: independently in `close`.
(define (replace-entry!
  [source-parent : (& Directory)]
  [source-name : (& str)]
  [dest-parent : (& Directory)]
  [dest-name : (& str)]
  [cancel : (-> bool)]) : Mutation
  (cfg
    windows
    (match (native.wide-name source-name true 255)
      [(Rejected reason) (Mutation (windows-outcome reason) Closed Closed)]
      [(Encoded _)
        (match (native.wide-name dest-name true 255)
          [(Rejected reason) (Mutation (windows-outcome reason) Closed Closed)]
          [(Encoded _)
            (let
              [result : (Tuple native.Publication native.Outcome)
                (native.rename-entry
                  (& source-parent.owner)
                  source-name
                  (& dest-parent.owner)
                  dest-name
                  native.ReplaceExisting
                  cancel)]
              (windows-mutation
                (tuple-ref result 0)
                (windows-outcome (tuple-ref result 1))))])])
    (let
      [src-check : Outcome (linux-component-outcome source-name)]
      (unless (ok? src-check) (return (Mutation src-check Closed Closed)))
      (let
        [dst-check : Outcome (linux-component-outcome dest-name)]
        (unless (ok? dst-check) (return (Mutation dst-check Closed Closed)))
        (Mutation
          (linux-outcome
            (native.linux-rooted-rename-replace
              (& source-parent.owner)
              source-name
              (& dest-parent.owner)
              dest-name
              cancel))
          Closed
          Closed)))))

;: Flush a retained directory as an explicit namespace-durability boundary.
;: Windows reports Unsupported for a live directory because Win32 offers no
;: directory-flush guarantee of namespace durability.
(define (directory-flush! [dir : (& Directory)] [cancel : (-> bool)]) : Outcome
  (cfg
    windows
    (windows-outcome (native.flush-directory (& dir.owner) cancel))
    (linux-outcome (native.linux-rooted-directory-flush (& dir.owner) cancel))))

;: Dispose of an exclusively controlled stage, retaining an independent
;: operation and close outcome. Links are leaves, and walks are bounded.
(define (remove-owned-tree!
  [_parent : (& Directory)]
  [_name : (& str)]
  [dir : (&mut Directory)]) : Status
  (cfg
    windows
    (windows-status
      (native.remove-owned-tree! (& dir.owner) (+ fs.owned-tree-max-depth 1)))
    (let
      [result : native.FsLinuxRootedFinishResult
        (native.linux-rooted-remove-owned-tree
          (& _parent.owner)
          _name
          (&mut dir.owner)
          (+ fs.owned-tree-max-depth 1))]
      (Status (linux-outcome result.operation) (linux-outcome result.close)))))

;: Remove the physical directory tree named `name` under the caller's
;: coordination guard. A link, reparse point or file at `name` is rejected;
;: below it, links are leaves and walks are bounded.
(define (remove-entry-tree! [parent : (& Directory)] [name : (& str)]) : Status
  (cfg
    windows
    (windows-status
      (native.remove-entry-tree!
        (& parent.owner)
        name
        (+ fs.owned-tree-max-depth 1)))
    (with
      ([dir (reopen-directory parent name never-cancelled) drop-directory])
      (let
        [opened : Status (directory-status (& dir))]
        (if (ok? opened.operation)
          (remove-owned-tree! parent name (&mut dir))
          opened)))))

(define (remove-child-entry!
  [d : (& Directory)]
  [n : (& str)]
  [dir? : bool]
  [stop : (-> bool)]) : Status
  (cfg
    windows
    (windows-status (native.remove-entry! (& d.owner) n dir? stop))
    (let
      [v : Outcome (linux-component-outcome n)]
      (Status
        (if (ok? v)
          (linux-outcome
            (if dir?
              (native.linux-rooted-remove-empty-directory (& d.owner) n stop)
              (native.linux-rooted-unlink-entry (& d.owner) n stop)))
          v)
        Closed))))

;: Remove one non-directory entry (file, symlink, or Windows junction) without following links.
(define (unlink-entry! [d : (& Directory)] [n : (& str)] [stop : (-> bool)]) : Status
  (remove-child-entry! d n false stop))

;: Remove one empty physical directory relative to `d` without traversing descendants.
(define (remove-empty-directory!
  [d : (& Directory)]
  [n : (& str)]
  [stop : (-> bool)]) : Status
  (remove-child-entry! d n true stop))

;: Close a directory once. A second call returns Closed.
(define (close-directory! [dir : (&mut Directory)]) : Outcome
  (cfg
    windows
    (windows-outcome (native.close-directory! (&mut dir.owner)))
    (linux-outcome (native.linux-rooted-directory-close! (&mut dir.owner)))))

;: Close an unfinished file once without writing. The created entry stays in the tree.
(define (close-file! [file : (&mut File)]) : Outcome
  (cfg
    windows
    (windows-outcome (native.close-file! (&mut file.owner)))
    (linux-outcome (native.linux-rooted-file-close! (&mut file.owner)))))

;: Linux completes files as 0644, 0755 or 0600 respectively. Windows retains
;: the inherited ACL and records executable intent for the inventory.
(defenum FileMode
  (RegularFile)
  (ExecutableFile)
  (PrivateFile))

;: Write one chunk to a live exclusively created file without applying its
;: final mode, flushing, or closing. Failures stick on the file handle.
(define (write-chunk!
  [file : (&mut File)]
  [data : (& bytes)]
  [promised : i64]
  [cancel : (-> bool)]) : Outcome
  (cfg
    windows
    (windows-outcome
      (native.write-chunk! (&mut file.owner) data promised cancel))
    (let
      [prior-ok : bool
        (and
          (match file.local-error
            [(Ok) true]
            [_ false])
          (ok? (linux-outcome (native.linux-rooted-file-result (& file.owner)))))]
      [raw : native.FsLinuxRootedResult
        (native.linux-rooted-file-write-chunk!
          (&mut file.owner)
          data
          promised
          cancel)]
      [operation : Outcome (linux-outcome raw)]
      (cond
        [(match operation
            [(Closed) true]
            [_ false])
          Closed]
        [(match file.local-error
            [(LengthMismatch) true]
            [_ false])
          LengthMismatch]
        [(and
          prior-ok
          (match operation
            [(WriteFailure) (!= promised (byte_buf.bytes-length data))]
            [_ false]))
          (set! file.local-error LengthMismatch)
          LengthMismatch]
        [else operation]))))

;: Apply the requested mode, optionally flush, and close a live file once.
;: Any sticky chunk-write failure skips mode/flush while still closing once.
(define (seal!
  [file : (&mut File)]
  [mode : FileMode]
  [flush : bool]
  [cancel : (-> bool)]) : Finished
  (let
    [executable
      (match mode
        [(ExecutableFile) true]
        [_ false])]
    [status : Status
      (cfg
        windows
        (windows-status (native.seal! (&mut file.owner) flush cancel))
        (let
          [linux-mode : native.FsLinuxRootedFileMode
            (match mode
              [(RegularFile) native.LinuxRootedRegularFile]
              [(ExecutableFile) native.LinuxRootedExecutableFile]
              [(PrivateFile) native.LinuxRootedPrivateFile])]
          [result : native.FsLinuxRootedFinishResult
            (native.linux-rooted-file-seal!
              (&mut file.owner)
              linux-mode
              flush
              cancel)]
          [operation : Outcome (linux-outcome result.operation)]
          (when
            (match operation
              [(WriteFailure)
                (match file.local-error
                  [(LengthMismatch) true]
                  [_ false])]
              [_ false])
            (set! operation LengthMismatch))
          (Status operation (linux-outcome result.close))))]
    (Finished status executable)))

;: Write the exact promised bytes, apply the requested mode, optionally flush,
;: and close. A failed operation still reports its independent close result.
(define (finish!
  [file : (&mut File)]
  [data : (& bytes)]
  [promised : i64]
  [mode : FileMode]
  [flush : bool]
  [cancel : (-> bool)]) : Finished
  (let
    [_written : Outcome (write-chunk! file data promised cancel)]
    (seal! file mode flush cancel)))

(test
  cancelled-root-acquisition
  (with
    ([dir
        (open-root
          "."
          (lambda () : bool
            true))
        drop-directory])
    (let
      [status : Status (directory-status (& dir))]
      (test.assert-true
        (match status.operation
          [(Cancelled) true]
          [_ false])
        "root acquisition cancelled")
      (test.assert-true
        (match status.close
          [(Closed) true]
          [_ false])
        "no native close was needed"))))