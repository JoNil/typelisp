;# Immutable artifact generations and atomically replaced records (#7614,
;# #7615, #7616). A writer holds its caller's one advisory lock for the
;# whole commit, so every stage it finds is a killed writer's.
;#
;# A generation is a directory `<parent>/<G>` of regular files, each bound by
;# role, one-component name, byte length and SHA-256. `<G>` is the hex
;# SHA-256 of the canonical binding text, so it fixes every byte beneath it.
;# A writer populates a unique create-only stage directory, reads every file
;# back, then renames the stage to `<G>` in one step. A directory already
;# named `<G>` that holds exactly those bindings is reused and the stage
;# removed; any other content under that name is no one's (only a binding
;# text hashes to `<G>`), so it is replaced whole.
;#
;# A record (head) is a small file atomically replaced from a create-only
;# stage beside it after it is flushed, closed and read back. Its caller
;# names generations only after they are published, so a reader of a record
;# never finds a partial one. A failure before the replace leaves the old
;# record in charge; a published generation is never removed by its own
;# failed commit when an earlier record may name it. `collect!` removes the
;# generations no live record names, under the same lock.
;#
;# Test-only fault points (`point!`) fail one step, or abandon the writer as
;# a killed process would. Production passes `no-faults`.
(import stdlib.byte_buf)
(import stdlib.crypto_sha256 as sha)
(import stdlib.fs)
(import stdlib.io)
(import stdlib.iterator)
(import stdlib.string)
(import stdlib.str_cat_runtime as cat)
(import stdlib.vector)
(import (vector.vector String) as svec)

;; Files.
(defenum FileRead
  (FileBytes (__tl_dyn-array u8))
  (FileMissing)
  (FileBad String)
  (FileFailed String))

;: The bytes of the regular file `path` of at most `limit` bytes. `FileBad`
;: is a file that is no such record; `FileFailed` an I/O failure, which says
;: nothing about what the file holds.
(define (read-small [path : (& str)] [limit : i64]) : FileRead
  (match (fs.try-file-metadata-no-follow path)
    [(ErrFsMetadata error)
      (if (io.error-not-found? error)
        (FileMissing)
        (FileFailed "record cannot be inspected"))]
    [(OkFsMetadata metadata)
      (cond
        [(not (fs.file-kind-regular? (fs.metadata-kind metadata)))
          (FileBad "record is not a regular file")]
        [(> (fs.metadata-size metadata) limit)
          (FileBad "record exceeds its byte limit")]
        [else
          (match (io.try-read-file path)
            [(ErrIoBytes error)
              (if (io.error-not-found? error)
                (FileMissing)
                (FileFailed "record cannot be read"))]
            [(OkIoBytes bytes) (FileBytes (byte_buf.to-array bytes))])])]))

(define (has-suffix? [name : (& str)] [suffix : (& str)]) : bool
  (let
    [start : i64 (- (string.string-length name) (string.string-length suffix))]
    (and (>= start 0) (string.is-string-prefix-at name suffix start))))

(define (hex-digest? [text : (& str)]) : bool
  (and
    (= (string.string-length text) 64)
    (all? [i (iterator.range 0 64)]
      (let
        [c (string.string-ref text i)]
        (or (and (>= c '0') (<= c '9')) (and (>= c 'a') (<= c 'f')))))))

(define (names-in [dir : (& str)]) : (__tl_dyn-array String)
  (match (fs.try-read-dir dir)
    [(OkIoStringVector entries) (entry-names (& entries))]
    [_ (__tl_make-array String 0)]))

(define (entry-names [entries : (& fs.FsStringVector)]) : (__tl_dyn-array
    String)
  (let
    [count : i64 (fs.string-vector-len entries)]
    [out : (__tl_dyn-array String) (__tl_make-array String count)]
    (for [i (iterator.range 0 count)]
      (set! (array-ref out i) (fs.string-vector-get entries i "")))
    out))

(define (remove-file! [path : (& str)]) : bool
  (match (fs.try-remove-file-if-exists path)
    [(OkIoUnit) true]
    [(ErrIoUnit _) false]))

;; Transactions.
;: Test-only fault injection: the `step`th fault point fails, or with
;: `abandon?` stops as a killed writer would (lock released, nothing cleaned).
;: Production passes `no-faults`; nothing reads it from the environment.
(defstruct Faults
  (step i64)
  (abandon? bool))

(define (no-faults) : Faults
  (Faults -1 false))

(defstruct Txn
  (faults Faults)
  (at i64)
  (abandoned bool)
  (stages i64))

(define (txn [faults : Faults]) : Txn
  (Txn faults 0 false 0))

;: Fault point `label`: "" to go on, else the injected failure.
(define (point! [txn : (&mut Txn)] [label : (& str)]) : String
  (let
    [at : i64 txn.at]
    (set! txn.at (+ at 1))
    (if (= at txn.faults.step)
      (begin
        (set! txn.abandoned txn.faults.abandon?)
        (cat.str-cat
          (if txn.faults.abandon?
            "abandoned at "
            "injected failure at ")
          (string.copy label)))
      "")))

(define stage-infix : String
  ".stage-")

;: A stage name unique to this writer.
(define (stage-name [txn : (&mut Txn)] [base : (& str)]) : String
  (set! txn.stages (+ txn.stages 1))
  (cat.str-cat
    (string.copy base)
    (string.copy (& stage-infix))
    (string.int->string (fs.process-id))
    "-"
    (string.int->string txn.stages)))

;: Whether `name` is a stage of a record whose own name ends in `suffix`.
(define (record-stage? [name : (& str)] [suffix : (& str)]) : bool
  (any? [i (iterator.range 0 (string.string-length name))]
    (and
      (string.is-string-prefix-at name (& stage-infix) i)
      (has-suffix? (& (string.substring name 0 i)) suffix))))

;: Whether `path` is a regular file holding exactly `data`.
(define (holds? [path : (& str)] [data : (& byte_buf.ByteBuf)]) : bool
  (match (read-small path (byte_buf.len data))
    [(FileBytes held)
      (and
        (= (array-length held) (byte_buf.len data))
        (all? [i (iterator.range 0 (array-length held))]
          (= (array-ref held i) (byte_buf.get data i (cast 0 : u8)))))]
    [_ false]))

;: Write `data` to the new file `path`, flushed, closed and read back: "" or
;: why not. The caller removes the file on failure.
(define (write-new!
  [txn : (&mut Txn)]
  [path : (& str)]
  [data : (& byte_buf.ByteBuf)]) : String
  (let
    [why : String (point! txn "stage create")]
    (unless (string.eq (& why) "") (return why))
    (match (io.file-open path (OpenWriteCreateNew))
      [(ErrIoFile error) (io.error-message error)]
      [(OkIoFile handle)
        (set! why (point! txn "stage write"))
        (when
          (string.eq (& why) "")
          (match (io.file-write (& handle) (byte_buf.as-bytes data))
            [(ErrIoUnit error) (set! why (io.error-message error))]
            [(OkIoUnit) (set! why (point! txn "stage flush"))]))
        (when
          (string.eq (& why) "")
          (match (io.file-flush (& handle))
            [(ErrIoUnit error) (set! why (io.error-message error))]
            [(OkIoUnit) (set! why (point! txn "stage close"))]))
        (match (io.file-close handle)
          [(ErrIoUnit error)
            (when (string.eq (& why) "") (set! why (io.error-message error)))]
          [(OkIoUnit) unit])
        (when (string.eq (& why) "") (set! why (point! txn "stage verify")))
        (when
          (and (string.eq (& why) "") (not (holds? path data)))
          (set! why (cat.str-cat "staged bytes differ: " (string.copy path))))
        why])))

;: Atomically replace the file `path` with `data` from a stage beside it: ""
;: or why not. On failure the stage is gone, unless abandoned.
(define (replace-file!
  [txn : (&mut Txn)]
  [path : (& str)]
  [data : (& byte_buf.ByteBuf)]) : String
  (let
    [stage : String (stage-name txn path)]
    [why : String (write-new! txn (& stage) data)]
    (when (string.eq (& why) "") (set! why (point! txn "rename")))
    (when
      (string.eq (& why) "")
      (match (fs.try-atomic-replace (& stage) path)
        [(ErrIoUnit error) (set! why (io.error-message error))]
        [(OkIoUnit) unit]))
    (when
      (not (or (string.eq (& why) "") txn.abandoned))
      (let
        [_ (remove-file! (& stage))]
        unit))
    why))

(defenum Locked
  (Held fs.FsFileLock)
  (LockBusy)
  (LockFailed String))

;: Take the advisory lock `path`, waiting for it when `wait?`.
(define (lock! [path : (& str)] [wait? : bool]) : Locked
  (if wait?
    (match (fs.file-lock-acquire path)
      [(OkFsFileLock lock) (Held lock)]
      [(ErrFsFileLock error) (LockFailed (io.error-message error))])
    (match (fs.file-lock-try-acquire path)
      [(LockedFsFileTryLock lock) (Held lock)]
      [(BusyFsFileTryLock) (LockBusy)]
      [(ErrFsFileTryLock error) (LockFailed (io.error-message error))])))

(define (unlock! [lock : fs.FsFileLock]) : unit
  (let
    [_ (fs.file-lock-release lock)]
    unit))

;; Bound components.
;: One file of a generation: what it is, its one-component name, its byte
;: length and the lowercase hex SHA-256 of its bytes.
(defstruct Binding
  (role String)
  (name String)
  (size i64)
  (digest String))

(defenum Digested
  (Digest i64 String)
  (DigestFailed String))

(define chunk-bytes : i64
  65536)

;: Hex SHA-256 of `data`.
(define (bytes-digest [data : (& bytes)]) : String
  (let
    [state : sha.Sha256State (sha.new)]
    (match (sha.update! (&mut state) data)
      [(Sha256UpdateOk) unit]
      [(Sha256UpdateErr _) (return "")])
    (match (sha.finalize! (&mut state))
      [(Sha256FinalizeOk digest) (sha.to-hex (& digest))]
      [(Sha256FinalizeErr _) ""])))

;: Size and hex SHA-256 of the regular file `path`, read in bounded chunks.
(define (file-digest [path : (& str)]) : Digested
  (match (fs.try-file-metadata-no-follow path)
    [(ErrFsMetadata error) (return (DigestFailed (io.error-message error)))]
    [(OkFsMetadata metadata)
      (unless
        (fs.file-kind-regular? (fs.metadata-kind metadata))
        (return
          (DigestFailed (cat.str-cat "not a regular file: " (string.copy path)))))])
  (match (io.file-open path (OpenRead))
    [(ErrIoFile error) (DigestFailed (io.error-message error))]
    [(OkIoFile handle)
      (let
        [state : sha.Sha256State (sha.new)]
        [size : i64 0]
        [why : String ""]
        [done : bool false]
        (while (and (not done) (string.eq (& why) ""))
          (match (io.file-read-chunk (& handle) chunk-bytes)
            [(ErrIoRead error) (set! why (io.error-message error))]
            [(OkIoRead chunk)
              (+= size (byte_buf.len (& chunk.bytes)))
              (set! done chunk.eof)
              (match (sha.update!
                (&mut state)
                (byte_buf.as-bytes (& chunk.bytes)))
                [(Sha256UpdateOk) unit]
                [(Sha256UpdateErr _) (set! why "digest overflow")])]))
        (match (io.file-close handle)
          [(ErrIoUnit error)
            (when (string.eq (& why) "") (set! why (io.error-message error)))]
          [(OkIoUnit) unit])
        (if (string.eq (& why) "")
          (match (sha.finalize! (&mut state))
            [(Sha256FinalizeOk digest) (Digest size (sha.to-hex (& digest)))]
            [(Sha256FinalizeErr _) (DigestFailed "digest failed")])
          (DigestFailed why)))]))

;: Whether `path` is a regular file of exactly `binding`'s size and digest.
(define (file-holds? [path : (& str)] [binding : (& Binding)]) : bool
  (match (file-digest path)
    [(Digest size digest)
      (and (= size binding.size) (string.eq (& digest) (& binding.digest)))]
    [(DigestFailed _) false]))

;: Copy the regular file `from` into the new file `to` in bounded chunks,
;: flushed, closed and read back. The binding names `to`'s last component.
(defenum Copied
  (CopiedOk Binding)
  (CopyFailed String))

(define (copy-new!
  [txn : (&mut Txn)]
  [role : (& str)]
  [from : (& str)]
  [to : (& str)]) : Copied
  (let
    [why : String (point! txn "component copy")]
    (unless (string.eq (& why) "") (return (CopyFailed why)))
    (match (io.file-open from (OpenRead))
      [(ErrIoFile error) (CopyFailed (io.error-message error))]
      [(OkIoFile source)
        (match (io.file-open to (OpenWriteCreateNew))
          [(ErrIoFile error)
            (let
              [_ (io.file-close source)]
              (CopyFailed (io.error-message error)))]
          [(OkIoFile sink)
            (let
              [state : sha.Sha256State (sha.new)]
              [size : i64 0]
              [done : bool false]
              (while (and (not done) (string.eq (& why) ""))
                (match (io.file-read-chunk (& source) chunk-bytes)
                  [(ErrIoRead error) (set! why (io.error-message error))]
                  [(OkIoRead chunk)
                    (+= size (byte_buf.len (& chunk.bytes)))
                    (set! done chunk.eof)
                    (match (sha.update!
                      (&mut state)
                      (byte_buf.as-bytes (& chunk.bytes)))
                      [(Sha256UpdateOk) unit]
                      [(Sha256UpdateErr _) (set! why "digest overflow")])
                    (when
                      (string.eq (& why) "")
                      (match (io.file-write
                        (& sink)
                        (byte_buf.as-bytes (& chunk.bytes)))
                        [(ErrIoUnit error) (set! why (io.error-message error))]
                        [(OkIoUnit) unit]))]))
              (when
                (string.eq (& why) "")
                (set! why (point! txn "component flush")))
              (when
                (string.eq (& why) "")
                (match (io.file-flush (& sink))
                  [(ErrIoUnit error) (set! why (io.error-message error))]
                  [(OkIoUnit) unit]))
              (match (io.file-close sink)
                [(ErrIoUnit error)
                  (when
                    (string.eq (& why) "")
                    (set! why (io.error-message error)))]
                [(OkIoUnit) unit])
              (match (io.file-close source)
                [(ErrIoUnit error)
                  (when
                    (string.eq (& why) "")
                    (set! why (io.error-message error)))]
                [(OkIoUnit) unit])
              (unless (string.eq (& why) "") (return (CopyFailed why)))
              (let
                [digest : String
                  (match (sha.finalize! (&mut state))
                    [(Sha256FinalizeOk value) (sha.to-hex (& value))]
                    [(Sha256FinalizeErr _) ""])]
                [binding : Binding
                  (Binding (string.copy role) (fs.basename to) size digest)]
                (set! why (point! txn "component verify"))
                (cond
                  [(not (string.eq (& why) "")) (CopyFailed why)]
                  [(file-holds? to (& binding)) (CopiedOk binding)]
                  [else
                    (CopyFailed
                      (cat.str-cat "staged bytes differ: " (string.copy to)))])))])])))

;; Generations.
;: One canonical line per binding: role, name, decimal size and digest.
(define (bindings-text [bindings : (& (__tl_dyn-array Binding))]) : String
  (let
    [out : String ""]
    (for [binding bindings]
      (set!
        out
        (cat.str-cat
          out
          (string.copy (& binding.role))
          " "
          (string.copy (& binding.name))
          " "
          (string.int->string binding.size)
          " "
          (string.copy (& binding.digest))
          "\n")))
    out))

;: The generation name of `bindings`.
(define (generation-name [bindings : (& (__tl_dyn-array Binding))]) : String
  (let
    [text : String (bindings-text bindings)]
    (bytes-digest (byte_buf.str-as-bytes (& text)))))

;: Whether the directory `dir` holds exactly `bindings` and nothing else,
;: byte for byte.
(define (generation-holds?
  [dir : (& str)]
  [bindings : (& (__tl_dyn-array Binding))]) : bool
  (match (fs.try-read-dir dir)
    [(ErrIoStringVector _) false]
    [(OkIoStringVector entries)
      (and
        (= (fs.string-vector-len (& entries)) (array-length (deref bindings)))
        (all? [i (iterator.range 0 (array-length (deref bindings)))]
          (file-holds?
            (& (fs.path-join dir (& (array-ref (deref bindings) i).name)))
            (& (array-ref (deref bindings) i)))))]))

;: Whether `path` is still there to remove as a real directory. Anything
;: else under its name, a link to a directory included, is unlinked itself
;: and never followed: `Unlinked` says whether it is gone.
(defenum Removal
  (RealDir)
  (Unlinked bool))

(define (unlink-unless-dir! [path : (& str)]) : Removal
  (match (fs.try-file-kind-no-follow path)
    [(ErrFsFileKind (IoNotFound _)) (Unlinked true)]
    [(ErrFsFileKind _) (Unlinked false)]
    [(OkFsFileKind (FsFileDirectory)) (RealDir)]
    [(OkFsFileKind _)
      (Unlinked
        (or
          (remove-file! path)
          ;; A Windows junction is removed as a directory, without its target.
          (match (fs.try-remove-dir-if-exists path)
            [(OkIoUnit) true]
            [(ErrIoUnit _) false])))]))

;: Remove the flat directory `path` and every file in it.
(define (remove-generation! [path : (& str)]) : bool
  (match (unlink-unless-dir! path)
    [(Unlinked gone) gone]
    [(RealDir)
      (let
        [ok : bool true]
        [names : (__tl_dyn-array String) (names-in path)]
        (for [name (& names)]
          (unless (remove-file! (& (fs.path-join path name))) (set! ok false)))
        (and
          ok
          (match (fs.try-remove-dir-if-exists path)
            [(OkIoUnit) true]
            [(ErrIoUnit _) false])))]))

;: Create the new stage directory beneath `parent`, creating `parent` too.
(defenum Staged
  (StageDir String)
  (StageFailed String))

(define stage-attempts : i64
  64)

(define (absent? [path : (& str)]) : bool
  (match (fs.try-file-kind-no-follow path)
    [(ErrFsFileKind (IoNotFound _)) true]
    [_ false]))

(define (create-stage! [txn : (&mut Txn)] [parent : (& str)]) : Staged
  (let
    [why : String (point! txn "generation stage")]
    (unless (string.eq (& why) "") (return (StageFailed why)))
    (match (fs.try-mkdir-if-missing parent)
      [(ErrIoUnit error) (return (StageFailed (io.error-message error)))]
      [(OkIoUnit) unit])
    ;; A stage left in use (on Windows, one holding a running image) keeps
    ;; its name until removable, and a later writer may reuse its process id.
    (for [_ (iterator.range 0 stage-attempts)]
      (let
        [stage : String (fs.path-join parent (& (stage-name txn "")))]
        (match (fs.try-mkdir (& stage))
          [(OkIoUnit) (return (StageDir stage))]
          [(ErrIoUnit error)
            (when
              (absent? (& stage))
              (return (StageFailed (io.error-message error))))])))
    (StageFailed
      (cat.str-cat "no free stage name beneath " (string.copy parent)))))

(defenum Published
  (Published String)
  (Reused String)
  (PublishFailed String))

;: Publish the populated stage `stage` beneath `parent` as the generation of
;: `bindings`. An equal generation already there is reused. On failure the
;: stage is gone, unless abandoned; the generation is left for `collect!`.
(define (publish!
  [txn : (&mut Txn)]
  [parent : (& str)]
  [stage : (& str)]
  [bindings : (& (__tl_dyn-array Binding))]) : Published
  (let
    [name : String (generation-name bindings)]
    [final : String (fs.path-join parent (& name))]
    [why : String (point! txn "generation rename")]
    (cond
      [(not (string.eq (& why) "")) unit]
      [(generation-holds? (& final) bindings)
        (if (remove-generation! stage)
          (return (Reused name))
          (set!
            why
            (cat.str-cat "cannot remove the stage " (string.copy stage))))]
      ;; Any other content under this name is no one's: replace it whole.
      [(not (remove-generation! (& final)))
        (set!
          why
          (cat.str-cat
            "cannot remove the damaged generation "
            (string.copy (& final))))]
      [else
        (match (fs.try-rename stage (& final))
          [(ErrIoUnit error) (set! why (io.error-message error))]
          [(OkIoUnit) (return (Published name))])])
    (unless
      txn.abandoned
      (let
        [_ (remove-generation! stage)]
        unit))
    (PublishFailed why)))

;: Remove every stage beneath `parent` and every record stage in `dir` whose
;: record ends in `suffix`: under the lock, each is a killed writer's or holds
;: a displaced file still in use, which stays until a later writer.
(define (remove-stages! [dir : (& str)] [suffix : (& str)] [parent : (& str)]) : unit
  (let
    [files : (__tl_dyn-array String) (names-in dir)]
    [stages : (__tl_dyn-array String) (names-in parent)]
    (for [name (& files)]
      (when
        (record-stage? name suffix)
        (let
          [_ (remove-file! (& (fs.path-join dir name)))]
          unit)))
    (for [name (& stages)]
      (when
        (string.is-string-prefix-at name (& stage-infix) 0)
        (let
          [_ (remove-generation! (& (fs.path-join parent name)))]
          unit)))))

;: Remove every generation beneath `parent` that `live` does not name. The
;: caller passes only a complete live set: when any record cannot be read it
;: skips this pass, since that record may name any generation.
(define (collect! [parent : (& str)] [live : (& svec.Vec)]) : unit
  (let
    [names : (__tl_dyn-array String) (names-in parent)]
    (for [name (& names)]
      (when
        (and
          (hex-digest? name)
          (not
            (any? [i (iterator.range 0 (svec.len live))]
              (string.eq (& (svec.get live i "")) name))))
        (let
          [_ (remove-generation! (& (fs.path-join parent name)))]
          unit)))))