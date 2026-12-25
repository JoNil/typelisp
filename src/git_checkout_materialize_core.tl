;; Stage one opaque, fully preflighted checkout through portable rooted owners.
(import git_checkout_plan_core as plan)
(import git_object_core as git)
(import stdlib.byte_buf as bytes)
(import stdlib.crypto_sha1_git as sha1)
(import stdlib.crypto_sha256 as sha256)
(import stdlib.fs_rooted as rooted)
(import stdlib.arena)
(import stdlib.vector)
(import (vector.vector rooted.Directory core) as directory_pins)

(cfg
  windows
  (defstruct FilePin
    (:cleanup drop-file-pin)
    (id rooted.FileIdentity (:owned))
    (reader rooted.Reader (:owned))))

(cfg windows (import (vector.vector FilePin core) as file_pins))
(cfg
  (not windows)
  (import (vector.vector rooted.FileIdentity core) as file_pins))
(import stdlib.iterator)
(import stdlib.string)

;; One live object per staged name prevents reuse of an unlinked file ID.
;; The standalone path writer has no publication phase. Only a retained
;; transaction target carries pins out of the scratch walk.
(define max-pins : i64
  4096)

(defstruct Created
  (parent i64)
  (name String)
  (directory bool)
  (slot i64))

(defstruct Identities
  (:cleanup drop-identities)
  (storage arena.Arena (:opaque))
  (retain bool (:opaque))
  (rows (__tl_dyn-array Created) (:opaque))
  (row-count i64 (:opaque))
  (files file_pins.Vec (:opaque) (:owned))
  (directories directory_pins.Vec (:opaque) (:owned)))

(define (new-identities) : Identities
  (Identities
    (arena.current)
    true
    (__tl_make-array Created 0)
    0
    (file_pins.new)
    (directory_pins.new)))

(defstruct Target
  (:lifetimes stage)
  (directory (& stage rooted.Directory))
  (identities (&mut stage Identities)))

;; Explicit close reports the first error but always drains the whole set.
;; The owning vectors provide the same one-shot cleanup on early exits.
(define (close-identities! [pins : (&mut Identities)]) : rooted.Outcome
  (let
    [result : rooted.Outcome rooted.Ok]
    (unless pins.retain (return rooted.Ok))
    (set! pins.retain false)
    (for [file (file_pins.view-mut (&mut pins.files))]
      (let
        [status
          (cfg
            windows
            (rooted.close-reader! (&mut file.reader))
            (rooted.close-file-identity! file))]
        (match status
          [(or (Ok) (Closed)) unit]
          [_ (when (rooted.ok? result) (set! result status))])))
    (for [dir (directory_pins.view-mut (&mut pins.directories))]
      (let
        [status (rooted.close-directory! dir)]
        (when
          (and (rooted.ok? result) (not (rooted.ok? status)))
          (set! result status))))
    result))

(define (identity-count [pins : (& Identities)]) : i64
  (if pins.retain
    pins.row-count
    -1))

(define (record-created!
  [pins : (&mut Identities)]
  [parent : i64]
  [name : (& str)]
  [directory : bool]
  [slot : i64]) : unit
  (let
    [row (Created parent (string.copy name) directory slot)]
    (if (< pins.row-count (array-length pins.rows))
      (set! (array-ref pins.rows pins.row-count) row)
      (__tl_array-push! pins.rows row))
    (+= pins.row-count 1)))

(define (pin-file!
  [pins : (&mut Identities)]
  [parent : (& rooted.Directory)]
  [name : (& str)]
  [file : (& rooted.File)]
  [slot : (&mut i64)]) : rooted.Status
  ;; Capture through the exclusive writer, before finish! closes it. Each
  ;; checkout gets at most max-pins entries plus the four cache proof files.
  (when
    (or
      (not pins.retain)
      (>= pins.files.len (+ max-pins 4))
      (>= (deref slot) 0))
    (return (rooted.Status rooted.LengthMismatch rooted.Closed)))
  (in-arena
    pins.storage
    (let
      [id (rooted.empty-file-identity)]
      [recorded (rooted.record-file! (&mut id) parent name file)]
      (unless
        (rooted.ok? recorded.operation)
        (rooted.drop-file-identity id)
        (return recorded))
      (set! (deref slot) pins.files.len)
      (cfg
        windows
        ;; Keep the ID reserved while the writer is still open. As with
        ;; directory creation, no caller poll runs between open and check.
        (let
          [reader (rooted.open-reader parent name rooted.continue-read)]
          [opened (rooted.reader-status (& reader))]
          [checked
            (if (rooted.ok? opened.operation)
              (rooted.file-at parent name (& id))
              opened)]
          (file_pins.push-ref! (&mut pins.files) (FilePin id reader))
          checked)
        (begin
          (file_pins.push-ref! (&mut pins.files) id)
          recorded)))))

(define (check-file
  [pins : (& Identities)]
  [parent : (& rooted.Directory)]
  [name : (& str)]
  [slot : i64]) : rooted.Status
  (when
    (or (not pins.retain) (< slot 0) (>= slot pins.files.len))
    (return (rooted.Status rooted.Closed rooted.Closed)))
  (let
    [files (file_pins.view (& pins.files))]
    (rooted.file-at
      parent
      name
      (cfg windows (& (array-ref files slot).id) (& (array-ref files slot))))))

(define (pinned-directory [pins : (& owner Identities)] [slot : i64]) : (&
    owner
    rooted.Directory)
  (let
    [directories (directory_pins.view (& pins.directories))]
    (& (array-ref directories slot))))

;; Use the actual created parent, including for an empty subtree.
(define (check-created
  [pins : (& owner Identities)]
  [root : (& owner rooted.Directory)]
  [index : i64]) : rooted.Status
  (let
    [row (& (array-ref pins.rows index))]
    [parent
      (if (< row.parent 0)
        root
        (pinned-directory pins (array-ref pins.rows row.parent).slot))]
    (if row.directory
      (rooted.directory-at parent (& row.name) (pinned-directory pins row.slot))
      (check-file pins parent (& row.name) row.slot))))

(defenum Operation
  (OpenRoot)
  (CreateDirectory)
  (CreateFile)
  (FinishFile)
  (CloseDirectory))

(defenum Error
  (Filesystem i64 Operation rooted.Status)
  (Blob i64 plan.ErrorClass)
  (Cancelled i64)
  (PinLimit)
  (InvalidParent i64))

(defenum Result
  (:must-use)
  (:lifetimes checked)
  (Ok (& checked str))
  (Err Error))

(defstruct Options
  (flush-files bool))

;; The writer's cancellation poll. Its own type confines the arena checks'
;; assumption about polls to the functions written as polls: a prebuilt
;; interface of this module names the type, and every program that imports it
;; checks its own functions of that type (#11999).
(defenum Poll
  (Polled)
  ;; A completed lookup, verified blob, created directory or finished file.
  ;; Plain cancellation checks, including rooted I/O polls, stay Polled.
  (Advanced))

(define (never-cancelled [_poll : Poll]) : bool
  false)

;; The `(-> bool)` form rooted operations poll.
(define (rooted-poll [cancel : (-> Poll bool)]) : (-> bool)
  (lambda () : bool
    (cancel Polled)))

;; A native digest callback suitable for commit resolution and planning.
(define (native-digest [format : git.GitObjectFormat]) : (-> String String)
  (lambda ([input : String]) : String
    (let
      [data (bytes.str-as-bytes (& input))]
      [width (git.git-object-id-bytes format)]
      [out : bytes.ByteBuf (bytes.from-array (__tl_make-array u8 width))]
      [view (bytes.as-mut-bytes (&mut out))]
      (match format
        [(Sha1)
          (match (sha1.git-digest data)
            [(GitSha1FinalizeOk digest)
              (for [i (iterator.range 0 width)]
                (bytes.bytes-set! view i (sha1.digest-byte (& digest) i)))]
            [_ (return "")])]
        [(Sha256)
          (match (sha256.digest data)
            [(Sha256FinalizeOk digest)
              (for [i (iterator.range 0 width)]
                (bytes.bytes-set! view i (sha256.digest-byte (& digest) i)))]
            [_ (return "")])])
      (bytes.bytes-to-string (bytes.as-bytes (& out))))))

;; The caller's `lookup` and `cancel` run inside the writer's scratch scopes.
;; Each entry scope calls them by name outside `unsafe`, and `materialize`
;; passes them to the walk outside `unsafe`, so the checker proves at each
;; call of `materialize` that neither callback stores an allocation where it
;; would outlive an arena scope. That also covers their calls from rooted
;; operations and from the recursive walk below.
(defenum Step
  (:must-use)
  (Ok)
  (Err Error))

(define (stage-file
  [pins : (&mut Identities)]
  [parent-index : i64]
  [parent : (& rooted.Directory)]
  [row : (& plan.Entry)]
  [index : i64]
  [found : plan.SourceResult]
  [digest : (-> String String)]
  [cancel : (-> Poll bool)]
  [options : (& Options)]
  [mode : rooted.FileMode]) : Step
  (match (plan.verify-planned-blob row found digest)
    [(Err failure) (Err (Blob index failure))]
    [(Ok content)
      (when (cancel Advanced) (return (Err (Cancelled index))))
      (with
        ([file
            (rooted.create-file
              parent
              (plan.entry-component row)
              (rooted-poll cancel))
            rooted.drop-file])
        (let
          [status (rooted.file-status (& file))]
          (unless
            (rooted.ok? status.operation)
            (return (Err (Filesystem index (CreateFile) status))))
          (when
            pins.retain
            (let
              [slot : i64 -1]
              [recorded
                (pin-file!
                  pins
                  parent
                  (plan.entry-component row)
                  (& file)
                  (&mut slot))]
              (unless
                (and
                  (rooted.ok? recorded.operation)
                  (match recorded.close
                    [(or (Ok) (Closed)) true]
                    [_ false]))
                (let
                  [closed (rooted.close-file! (&mut file))]
                  (return
                    (Err
                      (Filesystem
                        index
                        (CreateFile)
                        (if (rooted.ok? closed)
                          recorded
                          (rooted.Status recorded.operation closed)))))))
              (in-arena
                pins.storage
                (record-created!
                  pins
                  parent-index
                  (plan.entry-component row)
                  false
                  slot))))
          (let
            [finished
              (rooted.finish!
                (&mut file)
                (bytes.str-as-bytes (& content))
                (plan.entry-blob-length row)
                mode
                options.flush-files
                (rooted-poll cancel))]
            (cond
              [(not (rooted.finished? finished))
                (Err (Filesystem index (FinishFile) finished.status))]
              [(cancel Advanced) (Err (Cancelled index))]
              [else (Ok)]))))]))

(define (matches-parent? [row : (& plan.Entry)] [index : i64]) : bool
  (match (plan.entry-parent row)
    [(Root) (= index -1)]
    [(Directory parent) (= index parent)]))

;; Only the directory issued for the current subtree is used for its children.
;; Scratch work is reclaimed at the subtree end. The transaction owns
;; recorded handle state and copied names outside the acquisition arena.
(define (stage-children
  [pins : (&mut Identities)]
  [scratch : arena.Arena]
  [parent : (& rooted.Directory)]
  [parent-index : i64]
  [end : i64]
  [checked : (& checked plan.Plan)]
  [lookup : (-> String i64 plan.SourceResult)]
  [digest : (-> String String)]
  [cancel : (-> Poll bool)]
  [options : (& Options)]) : Step
  (let
    [index : i64 (+ parent-index 1)]
    (while (< index end)
      (let
        [row : (& checked plan.Entry) (plan.entry checked index)]
        (unless
          (matches-parent? row parent-index)
          (return (Err (InvalidParent index))))
        (let
          [subtree-end (plan.entry-subtree-end row)]
          (try
            (match (plan.entry-kind row)
              [(Directory)
                (stage-directory
                  pins
                  scratch
                  parent-index
                  parent
                  row
                  index
                  subtree-end
                  checked
                  lookup
                  digest
                  cancel
                  options)]
              [_
                (with-escape
                  scratch
                  (if (cancel Polled)
                    (Step.Err (Cancelled index))
                    (let
                      [id (plan.entry-id row)]
                      [found
                        (lookup
                          (string.copy (& id.hex))
                          (plan.entry-blob-length row))]
                      (unsafe
                        (stage-file
                          pins
                          parent-index
                          parent
                          row
                          index
                          found
                          digest
                          cancel
                          options
                          (match (plan.entry-kind row)
                            [(Executable) rooted.ExecutableFile]
                            [_ rooted.RegularFile]))))))]))
          (set!
            index
            (if (< subtree-end 0)
              (+ index 1)
              subtree-end)))))
    (Ok)))

(define (close-directory
  [dir : (&mut rooted.Directory)]
  [index : i64]
  [children : Step]) : Step
  (let
    [close (rooted.close-directory! dir)]
    (try children)
    (if (rooted.ok? close)
      (Ok)
      (Err (Filesystem index (CloseDirectory) (rooted.Status (Ok) close))))))

(define (stage-directory
  [pins : (&mut Identities)]
  [scratch : arena.Arena]
  [parent-index : i64]
  [parent : (& rooted.Directory)]
  [row : (& plan.Entry)]
  [index : i64]
  [end : i64]
  [checked : (& checked plan.Plan)]
  [lookup : (-> String i64 plan.SourceResult)]
  [digest : (-> String String)]
  [cancel : (-> Poll bool)]
  [options : (& Options)]) : Step
  ;; Do not invoke user code in the Linux mkdirat/reopen interval.
  (when (with-escape scratch (cancel Polled)) (return (Err (Cancelled index))))
  (let
    [name (plan.entry-component row)]
    [dir
      (if pins.retain
        (in-arena
          pins.storage
          (rooted.create-directory parent name rooted.never-cancelled))
        (rooted.create-directory parent name (rooted-poll cancel)))]
    [status (rooted.directory-status (& dir))]
    (unless
      (rooted.ok? status.operation)
      (rooted.drop-directory dir)
      (return (Err (Filesystem index (CreateDirectory) status))))
    (when
      pins.retain
      (in-arena pins.storage (record-created! pins parent-index name true -1)))
    (let
      [children
        (if (cancel Advanced)
          (Step.Err (Cancelled index))
          (stage-children
            pins
            scratch
            (& dir)
            index
            end
            checked
            lookup
            digest
            cancel
            options))]
      (if pins.retain
        (in-arena
          pins.storage
          (set! (array-ref pins.rows index).slot pins.directories.len)
          (directory_pins.push-ref! (&mut pins.directories) dir)
          children)
        (with
          ([owned dir rooted.drop-directory])
          (close-directory (&mut owned) index children))))))

;; Stage every planned entry under `dir`, which stands for the plan root.
(define (stage-root
  [pins : (&mut Identities)]
  [dir : (& rooted.Directory)]
  [checked : (& checked plan.Plan)]
  [lookup : (-> String i64 plan.SourceResult)]
  [cancel : (-> Poll bool)]
  [options : (& Options)]) : Step
  (let
    [entries (plan.plan-usage checked).entries]
    (when
      pins.retain
      (in-arena pins.storage (set! pins.rows (__tl_make-array Created entries))))
    (with
      ([scratch (arena.make) arena.destroy-safe!])
      (stage-children
        pins
        (in-arena scratch (arena.current))
        dir
        -1
        entries
        checked
        lookup
        (native-digest (plan.object-format (plan.plan-root checked)))
        cancel
        options))))

;; Open the caller's existing unique stage and borrow the plan inventory only
;; after every operation and close succeeds. The caller owns stage cleanup.
;; The root owner and digest live in the caller's active arena; each entry
;; allocates in its own scratch scope.
(define (materialize
  [checked : (& checked plan.Plan)]
  [path : (& str)]
  [lookup : (-> String i64 plan.SourceResult)]
  [cancel : (-> Poll bool)]
  [options : Options]) : (Result checked)
  (when (cancel Polled) (return (Err (Cancelled -1))))
  (with
    ([pins (new-identities) drop-identities]
      [dir (rooted.open-root path (rooted-poll cancel)) rooted.drop-directory])
    (let
      [status (rooted.directory-status (& dir))]
      (unless
        (rooted.ok? status.operation)
        (return (Err (Filesystem -1 (OpenRoot) status))))
      (let
        [_ (set! pins.retain false)]
        [children
          (stage-root (&mut pins) (& dir) checked lookup cancel (& options))]
        (try (close-directory (&mut dir) -1 children)))))
  (when
    (cancel Polled)
    (return (Err (Cancelled (plan.plan-usage checked).entries))))
  (Ok (plan.inventory-bytes checked)))

;; Stage into the caller's retained, exclusively created stage owner instead
;; of reopening a path, so the directory later published through this same
;; owner is the one written here. The caller keeps the owner open and closes,
;; publishes or removes it.
(define (materialize-into
  [checked : (& checked plan.Plan)]
  [stage : (Target live)]
  [lookup : (-> String i64 plan.SourceResult)]
  [cancel : (-> Poll bool)]
  [options : Options]) : (Result checked)
  (when (cancel Polled) (return (Err (Cancelled -1))))
  (let
    [status (rooted.directory-status stage.directory)]
    (unless
      (rooted.ok? status.operation)
      (return (Err (Filesystem -1 (OpenRoot) status)))))
  (when
    (or
      (!= (identity-count stage.identities) 0)
      (> (plan.plan-usage checked).entries max-pins))
    (return (Err (PinLimit))))
  (try
    (stage-root
      stage.identities
      stage.directory
      checked
      lookup
      cancel
      (& options)))
  (when
    (cancel Polled)
    (return (Err (Cancelled (plan.plan-usage checked).entries))))
  (Ok (plan.inventory-bytes checked)))