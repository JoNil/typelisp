;; Stage one opaque, fully preflighted checkout through portable rooted owners.
(import git_checkout_plan_core as plan)
(import git_object_core as git)
(import git_pack_core as pack)
(import stdlib.byte_buf as bytes)
(import stdlib.fs_rooted as rooted)
(import stdlib.arena)
(import stdlib.string)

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
    (pack.object-digest format input)))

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
;; Scratch work is reclaimed at the subtree end, and each child directory
;; handle closes as soon as its subtree finishes so open handles stay O(depth).
(define (stage-children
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
                  scratch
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
  [scratch : arena.Arena]
  [parent : (& rooted.Directory)]
  [row : (& plan.Entry)]
  [index : i64]
  [end : i64]
  [checked : (& checked plan.Plan)]
  [lookup : (-> String i64 plan.SourceResult)]
  [digest : (-> String String)]
  [cancel : (-> Poll bool)]
  [options : (& Options)]) : Step
  (when (with-escape scratch (cancel Polled)) (return (Err (Cancelled index))))
  (with
    ([dir
        (rooted.create-directory
          parent
          (plan.entry-component row)
          (rooted-poll cancel))
        rooted.drop-directory])
    (let
      [status (rooted.directory-status (& dir))]
      (unless
        (rooted.ok? status.operation)
        (return (Err (Filesystem index (CreateDirectory) status))))
      (let
        [children
          (if (cancel Advanced)
            (Step.Err (Cancelled index))
            (stage-children
              scratch
              (& dir)
              index
              end
              checked
              lookup
              digest
              cancel
              options))]
        (close-directory (&mut dir) index children)))))

;; Stage every planned entry under `dir`, which stands for the plan root.
(define (stage-root
  [dir : (& rooted.Directory)]
  [checked : (& checked plan.Plan)]
  [lookup : (-> String i64 plan.SourceResult)]
  [cancel : (-> Poll bool)]
  [options : (& Options)]) : Step
  (with
    ([scratch (arena.make) arena.destroy-safe!])
    (stage-children
      (in-arena scratch (arena.current))
      dir
      -1
      (plan.plan-usage checked).entries
      checked
      lookup
      (native-digest (plan.object-format (plan.plan-root checked)))
      cancel
      options)))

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
    ([dir (rooted.open-root path (rooted-poll cancel)) rooted.drop-directory])
    (let
      [status (rooted.directory-status (& dir))]
      (unless
        (rooted.ok? status.operation)
        (return (Err (Filesystem -1 (OpenRoot) status))))
      (let
        [children (stage-root (& dir) checked lookup cancel (& options))]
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
  [dir : (& rooted.Directory)]
  [lookup : (-> String i64 plan.SourceResult)]
  [cancel : (-> Poll bool)]
  [options : Options]) : (Result checked)
  (when (cancel Polled) (return (Err (Cancelled -1))))
  (let
    [status (rooted.directory-status dir)]
    (unless
      (rooted.ok? status.operation)
      (return (Err (Filesystem -1 (OpenRoot) status)))))
  (try (stage-root dir checked lookup cancel (& options)))
  (when
    (cancel Polled)
    (return (Err (Cancelled (plan.plan-usage checked).entries))))
  (Ok (plan.inventory-bytes checked)))