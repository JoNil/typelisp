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
(import stdlib.fs_rooted as rooted)
(cfg windows (import stdlib.fs_rooted_windows as win))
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
  (read-path path (Keep limit)))

(define (read-path [path : (& str)] [mode : (ReadMode r)]) : FileRead
  (with
    ([dir (rooted.inspect-root (& (fs.dirname path))) rooted.drop-directory])
    (match (checked-outcome (rooted.directory-status (& dir)))
      [(NotFound) (return (FileMissing))]
      [(Ok) unit]
      [_ (return (FileFailed "record cannot be inspected"))])
    (let
      [chunk (read-buffer (read-limit mode))]
      [result (read-child (& dir) (& (fs.basename path)) mode (&mut chunk))]
      (if (rooted.ok? (rooted.close-directory! (&mut dir)))
        result
        (FileFailed "record directory cannot be closed")))))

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

(defenum Names
  (Listed (__tl_dyn-array String))
  (Unlisted))

(define (record-names [dir : (& str)]) : Names
  (with
    ([root (rooted.inspect-root dir) rooted.drop-directory])
    (list-names! (&mut root))))

(define (list-names! [root : (&mut rooted.Directory)]) : Names
  (let
    [listing (rooted.list-directory root 4194304 262144 rooted.continue-read)]
    (if (and
      (rooted.ok? (rooted.close-directory! root))
      (rooted.ok? listing.status.operation)
      (rooted.ok? listing.status.close))
      (Listed
        (entry-names (& (fs.read-dir-split listing.names (cast 0 : char)))))
      (Unlisted))))

(define (names-in [dir : (& str)]) : (__tl_dyn-array String)
  (match (record-names dir)
    [(Listed names) names]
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

(define (same-bytes?
  [held : (& (__tl_dyn-array u8))]
  [data : (& byte_buf.ByteBuf)]) : bool
  (and
    (= (array-length (deref held)) (byte_buf.len data))
    (all? [i (iterator.range 0 (byte_buf.len data))]
      (= (array-ref (deref held) i) (byte_buf.ref data i)))))

(define (holds? [path : (& str)] [data : (& byte_buf.ByteBuf)]) : bool
  (match (read-small path (byte_buf.len data))
    [(FileBytes held) (same-bytes? (& held) data)]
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
  (with
    ([dir (rooted.inspect-root (& (fs.dirname path))) rooted.drop-directory])
    (unless
      (and
        (rooted.ok? (rooted.directory-status (& dir)).operation)
        (rooted.ok? (rooted.close-directory! (&mut dir))))
      (return (LockFailed "cannot open store directory"))))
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

(define chunk-bytes : i64
  65536)

;: Hex SHA-256 of `data`.
(define (bytes-digest [data : (& bytes)]) : String
  (match (sha.digest data)
    [(Sha256FinalizeOk digest) (sha.to-hex (& digest))]
    [(Sha256FinalizeErr _) ""]))

(defenum ReadMode
  (:lifetimes r)
  (Keep i64)
  (Verify (& r Binding)))

(define (read-limit [mode : (ReadMode r)]) : i64
  (match mode
    [(Keep limit) limit]
    [(Verify binding) binding.size]))

(define (read-buffer [limit : i64]) : byte_buf.ByteBuf
  (byte_buf.from-array
    (__tl_make-array
      u8
      (if (< limit chunk-bytes)
        (+ limit 1)
        chunk-bytes))))

(define (read-child
  [dir : (& rooted.Directory)]
  [name : (& str)]
  [mode : (ReadMode r)]
  [chunk : (&mut byte_buf.ByteBuf)]) : FileRead
  (with
    ([reader
        (rooted.open-reader dir name rooted.continue-read)
        rooted.drop-reader])
    (match (checked-outcome (rooted.reader-status (& reader)))
      [(NotFound) (return (FileMissing))]
      [(or (WrongKind) (UnsafeResolution))
        (return (FileBad "record is not a regular file"))]
      [(Ok) unit]
      [_ (return (FileFailed "record cannot be inspected"))])
    (let
      [state (sha.new)]
      [out (byte_buf.new)]
      [remaining (read-limit mode)]
      [capacity (byte_buf.len chunk)]
      (while true
        (match (rooted.read-into!
          (&mut reader)
          (byte_buf.as-mut-bytes chunk)
          (if (< remaining capacity)
            (+ remaining 1)
            capacity)
          rooted.continue-read)
          [(Err _) (return (FileFailed "record cannot be read"))]
          [(Ok n)
            (when (= n 0) (break))
            (when
              (> n remaining)
              (return (FileBad "record exceeds its byte limit")))
            (-= remaining n)
            (let
              [bytes (byte_buf.bytes-slice-view (byte_buf.as-bytes chunk) 0 n)]
              (match mode
                [(Keep _) (set! out (byte_buf.append-bytes out bytes))]
                [(Verify _)
                  (match (sha.update! (&mut state) bytes)
                    [(Sha256UpdateOk) unit]
                    [_ (return (FileFailed "digest overflow"))])]))]))
      (unless
        (rooted.ok? (rooted.close-reader! (&mut reader)))
        (return (FileFailed "record cannot be closed")))
      (match mode
        [(Keep _) (FileBytes (byte_buf.to-array out))]
        [(Verify binding)
          (if (and
            (= remaining 0)
            (match (sha.finalize! (&mut state))
              [(Sha256FinalizeOk digest)
                (string.eq (& (sha.to-hex (& digest))) (& binding.digest))]
              [_ false]))
            (FileBytes (__tl_make-array u8 0))
            (FileBad "component differs"))]))))

(define (file-holds? [path : (& str)] [binding : (& Binding)]) : bool
  (match (read-path path (Verify binding))
    [(FileBytes _) true]
    [_ false]))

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

(defenum Members
  (:lifetimes r)
  (Bound (& r (__tl_dyn-array Binding)))
  (Records (& r (Slice String)) i64))

(defenum GenerationRead
  (Verified (__tl_dyn-array (__tl_dyn-array u8)))
  (NoGeneration)
  (Incomplete String)
  (Refused String))

(define (member-name [members : (Members r)] [i : i64]) : (& r str)
  (match members
    [(Bound bindings) (& (array-ref (deref bindings) i).name)]
    [(Records names _) (& (array-ref names i))]))

(define (checked-outcome [status : rooted.Status]) : rooted.Outcome
  (match status.close
    [(or (Ok) (Closed)) status.operation]
    [_ rooted.CloseFailure]))

(defenum Generations
  (:cleanup drop-generations)
  (Opened rooted.Directory (:owned))
  (OpenFailed rooted.Outcome))

(define (open-generations [parent : (& str)] [create? : bool]) : Generations
  (with
    ([base (rooted.inspect-root (& (fs.dirname parent))) rooted.drop-directory])
    (let
      [opened (checked-outcome (rooted.directory-status (& base)))]
      (unless (rooted.ok? opened) (return (OpenFailed opened))))
    (let
      [name (fs.basename parent)]
      [existing (rooted.reopen-directory (& base) (& name))]
      [dir
        (if (and
          create?
          (match (checked-outcome (rooted.directory-status (& existing)))
            [(NotFound) true]
            [_ false]))
          (begin
            (rooted.drop-directory existing)
            (rooted.create-directory (& base) (& name) rooted.never-cancelled))
          existing)]
      [opened (checked-outcome (rooted.directory-status (& dir)))]
      [result
        (checked-outcome
          (rooted.Status opened (rooted.close-directory! (&mut base))))]
      (if (rooted.ok? result)
        (Opened dir)
        (begin
          (rooted.drop-directory dir)
          (OpenFailed result))))))

(define (generation-names [parent : (& str)]) : (__tl_dyn-array String)
  (with
    ([root
        (match (open-generations parent false)
          [(Opened dir) dir]
          [_ (return (__tl_make-array String 0))])
        rooted.drop-directory])
    (match (list-names! (&mut root))
      [(Listed names) names]
      [_ (__tl_make-array String 0)])))

(define (read-failure [outcome : rooted.Outcome] [why : String]) : GenerationRead
  (match outcome
    [(NotFound) (NoGeneration)]
    [(CloseFailure) (Refused "cannot close generation")]
    [_ (Refused why)]))

(define (read-generation
  [parent : (& str)]
  [name : (& str)]
  [members : (Members r)]) : GenerationRead
  (with
    ([root
        (match (open-generations parent false)
          [(Opened dir) dir]
          [(OpenFailed error)
            (return (read-failure error "cannot open generations directory"))])
        rooted.drop-directory]
      [dir (rooted.reopen-directory (& root) name) rooted.drop-directory])
    (let
      [opened (checked-outcome (rooted.directory-status (& dir)))]
      [result
        (if (rooted.ok? opened)
          (read-members (& root) name (& dir) members)
          (read-failure opened "cannot open generation"))]
      [closed (rooted.close-directory! (&mut dir))]
      (if (and
        (rooted.ok? (rooted.close-directory! (&mut root)))
        (or (not (rooted.ok? opened)) (rooted.ok? closed)))
        result
        (Refused "cannot close generation")))))

(define (read-members
  [root : (& rooted.Directory)]
  [name : (& str)]
  [dir : (& rooted.Directory)]
  [members : (Members r)]) : GenerationRead
  (let
    [count
      (match members
        [(Bound bindings) (array-length (deref bindings))]
        [(Records names _) (length names)])]
    [listing
      (rooted.list-directory dir (* 256 count) count rooted.continue-read)]
    (unless
      (and
        (rooted.ok? listing.status.operation)
        (rooted.ok? listing.status.close))
      (return
        (read-failure
          (checked-outcome listing.status)
          "cannot list exact generation")))
    (let
      [actual
        (entry-names (& (fs.read-dir-split listing.names (cast 0 : char))))]
      [chunk (read-buffer chunk-bytes)]
      [files (__tl_make-array (__tl_dyn-array u8) count)]
      (for [entry (& actual)]
        (unless
          (any? [i (iterator.range 0 count)]
            (string.eq entry (member-name members i)))
          (return (Refused "unexpected generation entry"))))
      (for [i (iterator.range 0 count)]
        (let
          [mode
            (match members
              [(Bound bindings) (Verify (& (array-ref (deref bindings) i)))]
              [(Records _ limit) (Keep limit)])]
          [file (member-name members i)]
          (unless
            (any? [entry (& actual)]
              (string.eq entry file))
            (return (Incomplete (string.copy file))))
          (match (read-child dir file mode (&mut chunk))
            [(FileMissing) (return (NoGeneration))]
            [(or (FileFailed why) (FileBad why)) (return (Refused why))]
            [(FileBytes bytes) (set! (array-ref files i) bytes)])))
      (unless
        (= count listing.count)
        (return (Refused "cannot verify generation")))
      (let
        [held (rooted.directory-at root name dir)]
        (if (and (rooted.ok? held.operation) (rooted.ok? held.close))
          (Verified files)
          (read-failure (checked-outcome held) "cannot verify generation"))))))

(define (generation-holds?
  [parent : (& str)]
  [bindings : (& (__tl_dyn-array Binding))]) : bool
  (match (read-generation
    parent
    (& (generation-name bindings))
    (Bound bindings))
    [(Verified _) true]
    [_ false]))

;: Whether `path` is still there to remove as a real directory. Anything
;: else under its name, a link to a directory included, is unlinked itself
;: and never followed: `Unlinked` says whether it is gone.
(defenum Removal
  (RealDir)
  (Unlinked bool))

(define (unlink-unless-dir! [path : (& str)]) : Removal
  (with
    ([root
        (match (open-generations (& (fs.dirname path)) false)
          [(Opened dir) dir]
          [(OpenFailed (NotFound)) (return (Unlinked true))]
          [_ (return (Unlinked false))])
        rooted.drop-directory]
      [dir
        (rooted.reopen-directory (& root) (& (fs.basename path)))
        rooted.drop-directory])
    (match (checked-outcome (rooted.directory-status (& dir)))
      [(Ok) (RealDir)]
      [(NotFound) (Unlinked true)]
      [(or (WrongKind) (UnsafeResolution))
        (Unlinked
          (or
            (remove-file! path)
            (io.result-unit-ok? (fs.try-remove-dir-if-exists path))))]
      [_ (Unlinked false)])))

;: Remove the flat directory `path` and every file in it.
(define (remove-generation! [path : (& str)]) : bool
  (match (unlink-unless-dir! path)
    [(Unlinked gone) gone]
    [(RealDir)
      (let
        [ok : bool true]
        [names : (__tl_dyn-array String) (names-in path)]
        (for [name (& names)]
          (match (unlink-unless-dir! (& (fs.path-join path name)))
            [(Unlinked true) unit]
            [_ (set! ok false)]))
        (and
          ok
          (match (fs.try-remove-dir-if-exists path)
            [(OkIoUnit) true]
            [(ErrIoUnit _) false])))]))

;: Create the new stage directory beneath `parent`, creating `parent` too.
(defenum Staged
  (StageDir String)
  (StageFailed String))

(defstruct Stage
  (:cleanup drop-stage)
  (path String)
  (published? bool)
  (directory rooted.Directory (:opaque) (:owned)))

(defenum StageClaim
  (:cleanup drop-stage-claim)
  (Claimed Stage (:owned))
  (ClaimFailed String))

(define stage-attempts : i64
  64)

(define (absent? [path : (& str)]) : bool
  (match (fs.try-file-kind-no-follow path)
    [(ErrFsFileKind (IoNotFound _)) true]
    [_ false]))

(define (claim-stage! [txn : (&mut Txn)] [parent : (& str)]) : StageClaim
  (let
    [why : String (point! txn "generation stage")]
    (unless (string.eq (& why) "") (return (ClaimFailed why)))
    ;; A stage left in use (on Windows, one holding a running image) keeps
    ;; its name until removable, and a later writer may reuse its process id.
    (with
      ([root
          (match (open-generations parent true)
            [(Opened dir) dir]
            [_ (return (ClaimFailed "cannot open generations directory"))])
          rooted.drop-directory])
      (for [_ (iterator.range 0 stage-attempts)]
        (let
          [name (stage-name txn "")]
          [rollback : rooted.Outcome rooted.Closed]
          [dir
            (rooted.create-population-directory
              (& root)
              (& name)
              (&mut rollback)
              rooted.never-cancelled)]
          (match (checked-outcome (rooted.directory-status (& dir)))
            [(Ok)
              (let
                [stage (Stage (fs.path-join parent (& name)) false dir)]
                (when
                  (rooted.ok? (rooted.close-directory! (&mut root)))
                  (return (Claimed stage)))
                (let
                  [_ (discard-stage! (&mut stage) remove-generation!)]
                  (drop-stage stage)
                  (return (ClaimFailed "cannot close generations directory"))))]
            [(AlreadyExists) (rooted.drop-directory dir)]
            [_
              (rooted.drop-directory dir)
              (return (ClaimFailed "cannot create generation stage"))]))))
    (ClaimFailed
      (cat.str-cat "no free stage name beneath " (string.copy parent)))))

(define (create-stage! [txn : (&mut Txn)] [parent : (& str)]) : Staged
  (match (claim-stage! txn parent)
    [(ClaimFailed why) (StageFailed why)]
    [(Claimed stage)
      (let
        [path (string.copy (& stage.path))]
        [closed (rooted.close-directory! (&mut stage.directory))]
        (drop-stage stage)
        (if (rooted.ok? closed)
          (StageDir path)
          (StageFailed "cannot close generation stage")))]))

(define (stage-at? [root : (& rooted.Directory)] [stage : (& Stage)]) : bool
  (let
    [held
      (rooted.directory-at
        root
        (& (fs.basename (& stage.path)))
        (& stage.directory))]
    (and (rooted.ok? held.operation) (rooted.ok? held.close))))

(define (discard-stage! [stage : (&mut Stage)] [remove : (-> (& str) bool)]) : bool
  (when stage.published? (return true))
  (with
    ([root
        (match (open-generations (& (fs.dirname (& stage.path))) false)
          [(Opened dir) dir]
          [_ (return false)])
        rooted.drop-directory])
    (and
      (stage-at? (& root) stage)
      (rooted.ok? (rooted.close-directory! (&mut root)))
      (rooted.ok? (rooted.close-directory! (&mut stage.directory)))
      (remove (& stage.path)))))

(cfg
  windows
  (define (unlink-junction! [parent : (& str)] [name : (& str)]) : bool
    (with
      ([base (win.inspect-root (& (fs.dirname parent))) win.drop-directory]
        [root
          (win.inspect-directory (& base) (& (fs.basename parent)) 255)
          win.drop-directory]
        [dir (win.inspect-directory (& root) name 255) win.drop-directory])
      (let
        [opened (win.directory-status (& dir))]
        (and
          (match opened.operation
            [(UnsafeResolution) (win.ok-outcome? opened.close)]
            [_ false])
          (win.ok-outcome? (win.close-directory! (&mut base)))
          (win.ok-outcome? (win.publication-volume (& root)))
          (let
            [removed (win.unlink-entry (& root) name rooted.never-cancelled)]
            (and
              (win.ok-outcome? removed.operation)
              (win.ok-outcome? removed.close)
              (win.ok-outcome? (win.close-directory! (&mut root))))))))))

(define (finish-install! [stage : (&mut Stage)] [installed : rooted.Mutation]) : String
  (unless (rooted.ok? installed.operation) (return "cannot publish generation"))
  (set! stage.published? true)
  (if (and
    (rooted.ok? (rooted.close-directory! (&mut stage.directory)))
    (rooted.ok? installed.close))
    ""
    "cannot close published generation"))

(define (install!
  [txn : (&mut Txn)]
  [stage : (&mut Stage)]
  [name : (& str)]
  [remove : (-> (& str) bool)]) : String
  (let
    [parent (fs.dirname (& stage.path))]
    [why (point! txn "generation rename")]
    (unless (string.eq (& why) "") (return why))
    (with
      ([root
          (match (open-generations (& parent) false)
            [(Opened dir) dir]
            [_ (return "cannot open generations directory")])
          rooted.drop-directory])
      (unless
        (stage-at? (& root) stage)
        (return "cannot open generation stage"))
      (let
        [aside (stage-name txn "")]
        [moved (rooted.quarantine-entry (& root) name (& aside))]
        [ready?
          (match (checked-outcome (rooted.Status moved.operation moved.close))
            [(or (Ok) (NotFound)) true]
            [(Unsupported)
              (cfg
                windows
                (and
                  (rooted.ok? moved.close)
                  (unlink-junction! (& parent) name))
                false)]
            [_ false])]
        [result
          (if ready?
            (let
              [installed
                (rooted.publish-directory!
                  (& root)
                  (& (fs.basename (& stage.path)))
                  (&mut stage.directory)
                  (& root)
                  name
                  rooted.never-cancelled)]
              (finish-install! stage installed))
            "cannot set aside damaged generation")]
        (when
          (rooted.ok? moved.operation)
          (if stage.published?
            (let
              [_ (remove (& (fs.path-join (& parent) (& aside))))]
              unit)
            (let
              [restored (rooted.quarantine-entry (& root) (& aside) name)]
              (unless
                (rooted.ok?
                  (checked-outcome
                    (rooted.Status restored.operation restored.close)))
                (return "cannot restore displaced generation")))))
        (if (rooted.ok? (rooted.close-directory! (&mut root)))
          result
          "cannot close generations directory")))))

;: Remove every stage beneath `parent` and every record stage in `dir` whose
;: record ends in `suffix`: under the lock, each is a killed writer's or holds
;: a displaced file still in use, which stays until a later writer.
(define (remove-stages!
  [dir : (& str)]
  [parent : (& str)]
  [file-stage? : (-> (& str) bool)]
  [remove : (-> (& str) bool)]) : unit
  (let
    [files : (__tl_dyn-array String) (names-in dir)]
    [stages : (__tl_dyn-array String) (generation-names parent)]
    (for [name (& files)]
      (when
        (file-stage? name)
        (let
          [_ (remove-file! (& (fs.path-join dir name)))]
          unit)))
    (for [name (& stages)]
      (when
        (string.is-string-prefix-at name (& stage-infix) 0)
        (let
          [_ (remove (& (fs.path-join parent name)))]
          unit)))))

;: Remove every generation beneath `parent` that `live` does not name. The
;: caller passes only a complete live set: when any record cannot be read it
;: skips this pass, since that record may name any generation.
(define (collect!
  [parent : (& str)]
  [live : (& svec.Vec)]
  [remove : (-> (& str) bool)]
  [only : (& str)]) : unit
  (let
    [names
      (if (string.eq only "")
        (generation-names parent)
        (__tl_make-array (string.copy only)))]
    (for [name (& names)]
      (when
        (and
          (hex-digest? name)
          (not
            (any? [i (iterator.range 0 (svec.len live))]
              (string.eq (& (svec.get live i "")) name))))
        (let
          [_ (remove (& (fs.path-join parent name)))]
          unit)))))