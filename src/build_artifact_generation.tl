;# Immutable artifact generations and atomically replaced records (#7614,
;# #7615, #7616). A writer holds its caller's one advisory lock for the
;# whole commit, so every stage it finds is a killed writer's.
;#
;# A generation is a directory `<dir>/<child>/<G>` of regular files, each bound
;# by role, one-component name, byte length and SHA-256. `<G>` is the hex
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
(import stdlib.io)
(import stdlib.iterator)
(import stdlib.string)
(import stdlib.str_cat_runtime as cat)
(import stdlib.vector)
(import (vector.vector String) as svec)

;; Files and unambiguous component names.
;: True when `name` is one unambiguous directory entry name on every host:
;: non-empty, not `.` or `..`, and free of NUL, `/` and `\`.
(define (safe-component? [name : (& str)]) : bool
  (let
    [len : i64 (string.string-length name)]
    (and
      (> len 0)
      (not (string.eq name "."))
      (not (string.eq name ".."))
      (< (string.index-of-byte name 0 (cast 0 : u8)) 0)
      (< (string.index-of-byte name 0 (cast '/' : u8)) 0)
      (< (string.index-of-byte name 0 (cast 92 : u8)) 0))))

(cfg
  (not windows)
  (define (trim-slash [p : (& str)]) : String
    (let
      [n : i64 (string.string-length p)]
      (while (and (> n 1) (= (string.string-ref p (- n 1)) '/'))
        (-= n 1))
      (string.substring p 0 n))))

(define (inspect-root [dir : (& str)]) : rooted.Directory
  (cfg
    windows
    (rooted.inspect-root dir)
    (rooted.inspect-root (& (trim-slash dir)))))

(define (join-child [dir : (& str)] [name : (& str)]) : String
  (when (string.eq dir "") (return ""))
  (cfg
    windows
    (fs.path-join dir name)
    (let
      [b (trim-slash dir)]
      (if (string.eq (& b) "/")
        (cat.str-cat "/" (string.copy name))
        (cat.str-cat b "/" (string.copy name))))))

(cfg
  (not windows)
  (define (last-slash [p : (& str)]) : i64
    (let
      [i : i64 (- (string.string-length p) 1)]
      (while (and (>= i 0) (!= (string.string-ref p i) '/'))
        (-= i 1))
      i)))

(define (host-dirname [p : (& str)]) : String
  (cfg
    windows
    (fs.dirname p)
    (let
      [i : i64 (last-slash p)]
      (cond
        [(< i 0) (string.copy ".")]
        [(= i 0) (string.copy "/")]
        [else (trim-slash (& (string.substring p 0 i)))]))))

(define (host-basename [p : (& str)]) : String
  (cfg
    windows
    (fs.basename p)
    (let
      [n : i64 (string.string-length p)]
      [i : i64 (last-slash p)]
      (if (< i 0)
        (string.copy p)
        (string.substring p (+ i 1) (- n (+ i 1)))))))

(defenum FileRead
  (FileBytes (__tl_dyn-array u8))
  (FileMissing)
  (FileBad String)
  (FileFailed String))

(define (read-path-at [d : (& str)] [n : (& str)] [m : (ReadMode r)]) : FileRead
  (unless (safe-component? n) (return (FileBad "unsafe record name")))
  (with
    ([root (inspect-root d) rooted.drop-directory])
    (match (dir-outcome (& root))
      [(NotFound) (return (FileMissing))]
      [(Ok) unit]
      [_ (return (FileFailed "record cannot be inspected"))])
    (let
      [res (read-child (& root) n m)]
      (if (rooted.ok? (rooted.close-directory! (&mut root)))
        res
        (FileFailed "record directory cannot be closed")))))

(define (read-small [path : (& str)] [limit : i64]) : FileRead
  (read-path-at (& (host-dirname path)) (& (host-basename path)) (Keep limit)))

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

(define (list-names [root : (& rooted.Directory)]) : Names
  (let
    [l (rooted.list-directory root 4194304 262144 rooted.continue-read)]
    (if (status-ok? l.status)
      (Listed (entry-names (& (fs.read-dir-split l.names (cast 0 : char)))))
      (Unlisted))))

(define (entry-names [entries : (& fs.FsStringVector)]) : (__tl_dyn-array
    String)
  (let
    [count : i64 (fs.string-vector-len entries)]
    [out : (__tl_dyn-array String) (__tl_make-array String count)]
    (for [i (iterator.range 0 count)]
      (set! (array-ref out i) (fs.string-vector-get entries i "")))
    out))

(define (ok-or-missing? [status : rooted.Status]) : bool
  (match (checked-outcome status)
    [(or (Ok) (NotFound)) true]
    [_ false]))

(define (remove-file-in! [p : (& rooted.Directory)] [n : (& str)]) : bool
  (and
    (safe-component? n)
    (ok-or-missing? (rooted.unlink-entry! p n rooted.never-cancelled))))

(define (remove-file-at! [dir : (& str)] [name : (& str)]) : bool
  (unless (safe-component? name) (return false))
  (with
    ([r (inspect-root dir) rooted.drop-directory])
    (match (dir-outcome (& r))
      [(NotFound) true]
      [(Ok)
        (and
          (remove-file-in! (& r) name)
          (rooted.ok? (rooted.close-directory! (&mut r))))]
      [_ false])))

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
  (and
    (safe-component? name)
    (any? [i (iterator.range 0 (string.string-length name))]
      (and
        (string.is-string-prefix-at name (& stage-infix) i)
        (has-suffix? (& (string.substring name 0 i)) suffix)))))

(define (same-bytes?
  [held : (& (__tl_dyn-array u8))]
  [data : (& byte_buf.ByteBuf)]) : bool
  (and
    (= (array-length (deref held)) (byte_buf.len data))
    (all? [i (iterator.range 0 (byte_buf.len data))]
      (= (array-ref (deref held) i) (byte_buf.ref data i)))))

(define (holds-at? [d : (& str)] [n : (& str)] [data : (& byte_buf.ByteBuf)]) : bool
  (match (read-path-at d n (Keep (byte_buf.len data)))
    [(FileBytes held) (same-bytes? (& held) data)]
    [_ false]))

;: Write `data` to the new file `dir`/`name`, flushed, closed and read back:
;: "" or why not. The caller removes the file on failure.
(define (write-new!
  [txn : (&mut Txn)]
  [dir : (& str)]
  [name : (& str)]
  [data : (& byte_buf.ByteBuf)]) : String
  (let
    [why : String (point! txn "stage create")]
    [path : String (join-child dir name)]
    (unless (string.eq (& why) "") (return why))
    (match (io.file-open (& path) (OpenWriteCreateNew))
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
          (and (string.eq (& why) "") (not (holds-at? dir name data)))
          (set! why (cat.str-cat "staged bytes differ: " path)))
        why])))

;: Atomically replace the file `name` in `dir` with `data` from a stage beside
;: it: "" or why not. On failure the stage is gone, unless abandoned.
(define (replace-file!
  [txn : (&mut Txn)]
  [dir : (& str)]
  [name : (& str)]
  [data : (& byte_buf.ByteBuf)]) : String
  (unless (safe-component? name) (return "unsafe record name"))
  (when (string.eq dir "") (return "cannot open store directory"))
  (let
    [leaf : String (stage-name txn name)]
    [why : String (write-new! txn dir (& leaf) data)]
    (when (string.eq (& why) "") (set! why (point! txn "rename")))
    (when
      (string.eq (& why) "")
      (match (fs.try-atomic-replace
        (& (join-child dir (& leaf)))
        (& (join-child dir name)))
        [(ErrIoUnit error) (set! why (io.error-message error))]
        [(OkIoUnit) unit]))
    (when
      (not (or (string.eq (& why) "") txn.abandoned))
      (ignore (remove-file-at! dir (& leaf))))
    why))

(defenum Locked
  (Held fs.FsFileLock)
  (LockBusy)
  (LockFailed String))

;: Take the advisory lock `name` in `dir`, waiting for it when `wait?`.
(define (lock! [dir : (& str)] [name : (& str)] [wait? : bool]) : Locked
  (unless (safe-component? name) (return (LockFailed "unsafe lock name")))
  (with
    ([root (inspect-root dir) rooted.drop-directory])
    (unless
      (and
        (rooted.ok? (dir-outcome (& root)))
        (rooted.ok? (rooted.close-directory! (&mut root))))
      (return (LockFailed "cannot open store directory"))))
  (let
    [path : String (join-child dir name)]
    (if wait?
      (match (fs.file-lock-acquire (& path))
        [(OkFsFileLock lock) (Held lock)]
        [(ErrFsFileLock error) (LockFailed (io.error-message error))])
      (match (fs.file-lock-try-acquire (& path))
        [(LockedFsFileTryLock lock) (Held lock)]
        [(BusyFsFileTryLock) (LockBusy)]
        [(ErrFsFileTryLock error) (LockFailed (io.error-message error))]))))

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
  (Verify (& r Binding) i64))

(define (read-child
  [d : (& rooted.Directory)]
  [nm : (& str)]
  [m : (ReadMode r)]) : FileRead
  (unless (safe-component? nm) (return (FileBad "unsafe record name")))
  (with
    ([r (rooted.open-reader d nm rooted.continue-read) rooted.drop-reader])
    (match (checked-outcome (rooted.reader-status (& r)))
      [(NotFound) (return (FileMissing))]
      [(or (WrongKind) (UnsafeResolution))
        (return (FileBad "record is not a regular file"))]
      [(Ok) unit]
      [_ (return (FileFailed "record cannot be inspected"))])
    (let
      [left
        (match m
          [(Keep lim) lim]
          [(Verify b lim)
            (when
              (and (> lim 0) (or (< b.size 0) (> b.size lim)))
              (return (FileBad "record exceeds its byte limit")))
            b.size])]
      [cap
        (if (< left chunk-bytes)
          (+ left 1)
          chunk-bytes)]
      [buf (byte_buf.from-array (__tl_make-array u8 cap))]
      [st (sha.new)]
      [out (byte_buf.new)]
      (while true
        (match (rooted.read-into!
          (&mut r)
          (byte_buf.as-mut-bytes (&mut buf))
          (if (< left cap)
            (+ left 1)
            cap)
          rooted.continue-read)
          [(Err _) (return (FileFailed "record cannot be read"))]
          [(Ok n)
            (when (= n 0) (break))
            (when (> n left) (return (FileBad "record exceeds its byte limit")))
            (-= left n)
            (let
              [b (byte_buf.bytes-slice-view (byte_buf.as-bytes (& buf)) 0 n)]
              (match m
                [(Keep _) (set! out (byte_buf.append-bytes out b))]
                [(Verify _ lim)
                  (when (> lim 0) (set! out (byte_buf.append-bytes out b)))
                  (match (sha.update! (&mut st) b)
                    [(Sha256UpdateOk) unit]
                    [_ (return (FileFailed "digest overflow"))])]))]))
      (unless
        (rooted.ok? (rooted.close-reader! (&mut r)))
        (return (FileFailed "record cannot be closed")))
      (match m
        [(Keep _) (FileBytes (byte_buf.to-array out))]
        [(Verify b _)
          (if (and
            (= left 0)
            (match (sha.finalize! (&mut st))
              [(Sha256FinalizeOk dig)
                (string.eq (& (sha.to-hex (& dig))) (& b.digest))]
              [_ false]))
            (FileBytes (byte_buf.to-array out))
            (FileBad "component differs"))]))))

(define (file-holds? [p : (& str)] [b : (& Binding)]) : bool
  (match (read-path-at (& (host-dirname p)) (& (host-basename p)) (Verify b 0))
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
                  (Binding (string.copy role) (host-basename to) size digest)]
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
  (BoundBytes (& r (__tl_dyn-array Binding)) i64)
  (Records (& r (Slice String)) i64))

(defenum GenerationRead
  (Verified (__tl_dyn-array (__tl_dyn-array u8)))
  (NoGeneration)
  (Incomplete String)
  (Refused String))

(define (member-name [members : (Members r)] [i : i64]) : (& r str)
  (match members
    [(Bound bindings) (& (array-ref (deref bindings) i).name)]
    [(BoundBytes bindings _) (& (array-ref (deref bindings) i).name)]
    [(Records names _) (& (array-ref names i))]))

(define (checked-outcome [status : rooted.Status]) : rooted.Outcome
  (match status.close
    [(or (Ok) (Closed)) status.operation]
    [_ rooted.CloseFailure]))

(define (dir-outcome [dir : (& rooted.Directory)]) : rooted.Outcome
  (checked-outcome (rooted.directory-status dir)))

(define (status-ok? [status : rooted.Status]) : bool
  (and (rooted.ok? status.operation) (rooted.ok? status.close)))

(define (close-dir! [d : (&mut rooted.Directory)]) : unit
  (let
    [_ (rooted.close-directory! d)]
    unit))

(define (ignore [_ : bool]) : unit
  unit)

(defenum Generations
  (:cleanup drop-generations)
  (Opened rooted.Directory (:owned))
  (OpenFailed rooted.Outcome))

(define (open-generations [dir : (& str)] [child : (& str)] [create? : bool]) : Generations
  (let
    [base (inspect-root dir)]
    [ok (dir-outcome (& base))]
    (when (and (rooted.ok? ok) (string.eq child "")) (return (Opened base)))
    (with
      ([p base rooted.drop-directory])
      (unless (rooted.ok? ok) (return (OpenFailed ok)))
      (unless
        (safe-component? child)
        (return (OpenFailed rooted.InvalidComponent)))
      (let
        [d (rooted.reopen-directory (& p) child rooted.never-cancelled)]
        [o
          (match (dir-outcome (& d))
            [(NotFound)
              (if create?
                (begin
                  (rooted.drop-directory d)
                  (rooted.create-directory (& p) child rooted.never-cancelled))
                d)]
            [_ d])]
        [closed (rooted.close-directory! (&mut p))]
        [r (checked-outcome (rooted.Status (dir-outcome (& o)) closed))]
        (if (rooted.ok? r)
          (Opened o)
          (begin
            (rooted.drop-directory o)
            (OpenFailed r)))))))

(define (read-failure [outcome : rooted.Outcome] [why : String]) : GenerationRead
  (match outcome
    [(NotFound) (NoGeneration)]
    [(CloseFailure) (Refused "cannot close generation")]
    [_ (Refused why)]))

(define (read-generation
  [dir : (& str)]
  [child : (& str)]
  [name : (& str)]
  [m : (Members r)]) : GenerationRead
  (unless (safe-component? name) (return (Refused "unsafe generation name")))
  (with
    ([r
        (match (open-generations dir child false)
          [(Opened d) d]
          [(OpenFailed e)
            (return (read-failure e "cannot open generations directory"))])
        rooted.drop-directory]
      [e
        (rooted.reopen-directory (& r) name rooted.never-cancelled)
        rooted.drop-directory])
    (let
      [o (dir-outcome (& e))]
      [res
        (if (rooted.ok? o)
          (read-members (& r) name (& e) m)
          (read-failure o "cannot open generation"))]
      [c (rooted.close-directory! (&mut e))]
      (if (and
        (rooted.ok? (rooted.close-directory! (&mut r)))
        (or (not (rooted.ok? o)) (rooted.ok? c)))
        res
        (Refused "cannot close generation")))))

(define (read-members
  [r : (& rooted.Directory)]
  [nm : (& str)]
  [d : (& rooted.Directory)]
  [m : (Members a)]) : GenerationRead
  (let
    [n
      (match m
        [(Bound bs) (array-length (deref bs))]
        [(BoundBytes bs _) (array-length (deref bs))]
        [(Records ns _) (length ns)])]
    [l (rooted.list-directory d (* 256 n) n rooted.continue-read)]
    (unless
      (status-ok? l.status)
      (return
        (read-failure (checked-outcome l.status) "cannot list exact generation")))
    (let
      [act (entry-names (& (fs.read-dir-split l.names (cast 0 : char))))]
      [out (__tl_make-array (__tl_dyn-array u8) n)]
      (for [e (& act)]
        (unless
          (and
            (safe-component? e)
            (any? [i (iterator.range 0 n)]
              (string.eq e (member-name m i))))
          (return (Refused "unexpected generation entry"))))
      (for [i (iterator.range 0 n)]
        (let
          [mode
            (match m
              [(Bound bs) (Verify (& (array-ref (deref bs) i)) 0)]
              [(BoundBytes bs lim) (Verify (& (array-ref (deref bs) i)) lim)]
              [(Records _ lim) (Keep lim)])]
          [f (member-name m i)]
          (unless
            (any? [e (& act)]
              (string.eq e f))
            (return (Incomplete (string.copy f))))
          (match (read-child d f mode)
            [(FileMissing) (return (NoGeneration))]
            [(or (FileFailed why) (FileBad why)) (return (Refused why))]
            [(FileBytes bs) (set! (array-ref out i) bs)])))
      (unless (= n l.count) (return (Refused "cannot verify generation")))
      (let
        [h (rooted.directory-at r nm d)]
        (if (status-ok? h)
          (Verified out)
          (read-failure (checked-outcome h) "cannot verify generation"))))))

(define (generation-holds?
  [d : (& str)]
  [c : (& str)]
  [bs : (& (__tl_dyn-array Binding))]) : bool
  (match (read-generation d c (& (generation-name bs)) (Bound bs))
    [(Verified _) true]
    [_ false]))

(define (remove-entry-dir-in!
  [p : (& a rooted.Directory)]
  [n : (& b str)]
  [clear : (-> (& rooted.Directory) bool)]) : bool
  (unless (safe-component? n) (return false))
  (let
    [ok : bool false]
    (with
      ([d
          (rooted.reopen-directory p n rooted.never-cancelled)
          rooted.drop-directory])
      (match (dir-outcome (& d))
        [(NotFound) (return true)]
        [(or (WrongKind) (UnsafeResolution)) (return (remove-file-in! p n))]
        [(Ok)
          (set!
            ok
            (and (clear (& d)) (rooted.ok? (rooted.close-directory! (&mut d)))))]
        [_ (return false)]))
    (and
      ok
      (ok-or-missing?
        (rooted.remove-empty-directory! p n rooted.never-cancelled)))))

(define (remove-generation-in! [p : (& a rooted.Directory)] [n : (& b str)]) : bool
  (remove-entry-dir-in!
    p
    n
    (lambda ([d : (& rooted.Directory)]) : bool
      (match (list-names d)
        [(Unlisted) false]
        [(Listed ns)
          (let
            [ok : bool true]
            (for [e (& ns)]
              (unless
                (and (safe-component? e) (remove-file-in! d e))
                (set! ok false)))
            ok)]))))

;: Create the new stage directory beneath `dir`/`child`, creating `child` too.
(defenum Staged
  (StageDir String)
  (StageFailed String))

(defstruct Stage
  (:cleanup drop-stage)
  (parent String)
  (child String)
  (name String)
  (path String)
  (published? bool)
  (directory rooted.Directory (:opaque) (:owned)))

(defenum StageClaim
  (:cleanup drop-stage-claim)
  (Claimed Stage (:owned))
  (ClaimFailed String))

(define (absent? [path : (& str)]) : bool
  (match (fs.try-file-kind-no-follow path)
    [(ErrFsFileKind (IoNotFound _)) true]
    [_ false]))

(define (claim-stage! [txn : (&mut Txn)] [dir : (& str)] [child : (& str)]) : StageClaim
  (let
    [why : String (point! txn "generation stage")]
    (unless (string.eq (& why) "") (return (ClaimFailed why))))
  (let
    [p
      (if (string.eq child "")
        (string.copy dir)
        (join-child dir child))]
    (with
      ([r
          (match (open-generations dir child true)
            [(Opened d) d]
            [_ (return (ClaimFailed "cannot open generations directory"))])
          rooted.drop-directory])
      (for [_ (iterator.range 0 64)]
        (let
          [n (stage-name txn "")]
          [rb : rooted.Outcome rooted.Closed]
          [d
            (rooted.create-population-directory
              (& r)
              (& n)
              (&mut rb)
              rooted.never-cancelled)]
          (match (dir-outcome (& d))
            [(Ok)
              (let
                [path (join-child (& p) (& n))]
                [st
                  (Stage (string.copy dir) (string.copy child) n path false d)]
                (when
                  (rooted.ok? (rooted.close-directory! (&mut r)))
                  (return (Claimed st)))
                (ignore (discard-stage! (&mut st) remove-generation-in!))
                (drop-stage st)
                (return (ClaimFailed "cannot close generations directory")))]
            [(AlreadyExists) (rooted.drop-directory d)]
            [_
              (rooted.drop-directory d)
              (return (ClaimFailed "cannot create generation stage"))]))))
    (ClaimFailed (cat.str-cat "no free stage name beneath " p))))

(define (create-stage! [txn : (&mut Txn)] [dir : (& str)] [child : (& str)]) : Staged
  (match (claim-stage! txn dir child)
    [(ClaimFailed why) (StageFailed why)]
    [(Claimed st)
      (let
        [path (string.copy (& st.path))]
        [ok (rooted.ok? (rooted.close-directory! (&mut st.directory)))]
        (drop-stage st)
        (if ok
          (StageDir path)
          (StageFailed "cannot close generation stage")))]))

(define (stage-at? [r : (& rooted.Directory)] [st : (& Stage)]) : bool
  (and
    (safe-component? (& st.name))
    (status-ok? (rooted.directory-at r (& st.name) (& st.directory)))))

(define (discard-stage!
  [st : (&mut Stage)]
  [rm : (-> (& p rooted.Directory) (& n str) bool)]) : bool
  (when st.published? (return true))
  (with
    ([r
        (match (open-generations (& st.parent) (& st.child) false)
          [(Opened d) d]
          [_ (return false)])
        rooted.drop-directory])
    (and
      (stage-at? (& r) st)
      (rooted.ok? (rooted.close-directory! (&mut st.directory)))
      (rm (& r) (& st.name))
      (rooted.ok? (rooted.close-directory! (&mut r))))))

(define (unlink-reparse-in! [r : (& rooted.Directory)] [n : (& str)]) : bool
  (unless
    (and (safe-component? n) (rooted.ok? (rooted.publication-volume r)))
    (return false))
  (with
    ([d
        (rooted.reopen-directory r n rooted.never-cancelled)
        rooted.drop-directory])
    (match (dir-outcome (& d))
      [(UnsafeResolution) (remove-file-in! r n)]
      [_ false])))

(define (finish-install! [st : (&mut Stage)] [m : rooted.Mutation]) : String
  (unless (rooted.ok? m.operation) (return "cannot publish generation"))
  (set! st.published? true)
  (if (and
    (rooted.ok? (rooted.close-directory! (&mut st.directory)))
    (rooted.ok? m.close))
    ""
    "cannot close published generation"))

(define (install!
  [txn : (&mut Txn)]
  [st : (&mut Stage)]
  [name : (& str)]
  [rm : (-> (& p rooted.Directory) (& n str) bool)]) : String
  (unless (safe-component? name) (return "unsafe generation name"))
  (let
    [why (point! txn "generation rename")]
    (unless (string.eq (& why) "") (return why)))
  (with
    ([r
        (match (open-generations (& st.parent) (& st.child) false)
          [(Opened d) d]
          [_ (return "cannot open generations directory")])
        rooted.drop-directory])
    (unless (stage-at? (& r) st) (return "cannot open generation stage"))
    (let
      [a (stage-name txn "")]
      [m (rooted.quarantine-entry (& r) name (& a))]
      [ready?
        (match (checked-outcome (rooted.Status m.operation m.close))
          [(or (Ok) (NotFound)) true]
          [(Unsupported)
            (cfg
              windows
              (and (rooted.ok? m.close) (unlink-reparse-in! (& r) name))
              false)]
          [_ false])]
      [res
        (if ready?
          (finish-install!
            st
            (rooted.publish-directory!
              (& r)
              (& st.name)
              (&mut st.directory)
              (& r)
              name
              rooted.never-cancelled))
          "cannot set aside damaged generation")]
      (when
        (rooted.ok? m.operation)
        (if st.published?
          (ignore (rm (& r) (& a)))
          (let
            [q (rooted.quarantine-entry (& r) (& a) name)]
            (unless
              (rooted.ok? (checked-outcome (rooted.Status q.operation q.close)))
              (return "cannot restore displaced generation")))))
      (if (rooted.ok? (rooted.close-directory! (&mut r)))
        res
        "cannot close generations directory"))))

(define (remove-stages!
  [dir : (& str)]
  [child : (& str)]
  [file-stage? : (-> (& str) bool)]
  [rm : (-> (& p rooted.Directory) (& n str) bool)]) : unit
  (with
    ([r (inspect-root dir) rooted.drop-directory])
    (unless (rooted.ok? (dir-outcome (& r))) (return unit))
    (match (list-names (& r))
      [(Listed ns)
        (for [n (& ns)]
          (when
            (and (safe-component? n) (file-stage? n))
            (ignore (remove-file-in! (& r) n))))]
      [_ unit])
    (when
      (safe-component? child)
      (with
        ([p
            (rooted.reopen-directory (& r) child rooted.never-cancelled)
            rooted.drop-directory])
        (when
          (rooted.ok? (dir-outcome (& p)))
          (match (list-names (& p))
            [(Listed ns)
              (for [n (& ns)]
                (when
                  (and
                    (safe-component? n)
                    (string.is-string-prefix-at n (& stage-infix) 0))
                  (ignore (rm (& p) n))))]
            [_ unit])
          (close-dir! (&mut p)))))
    (close-dir! (&mut r))))

(define (collect-in!
  [root : (& rooted.Directory)]
  [child : (& str)]
  [live : (& svec.Vec)]
  [rm : (-> (& p rooted.Directory) (& n str) bool)]
  [only : (& str)]
  [stages? : bool]
  [remove-empty? : bool]) : bool
  (unless (safe-component? child) (return false))
  (let
    [ok : bool true]
    [empty? : bool false]
    (with
      ([p
          (rooted.reopen-directory root child rooted.never-cancelled)
          rooted.drop-directory])
      (match (dir-outcome (& p))
        [(NotFound) (return true)]
        [(Ok)
          (let
            [ns
              (if (string.eq only "")
                (match (list-names (& p))
                  [(Listed es) es]
                  [(Unlisted) (return false)])
                (__tl_make-array (string.copy only)))]
            (for [n (& ns)]
              (when
                (and
                  (safe-component? n)
                  (or
                    (and
                      (hex-digest? n)
                      (not
                        (any? [i (iterator.range 0 (svec.len live))]
                          (string.eq (& (svec.get live i "")) n))))
                    (and
                      stages?
                      (string.is-string-prefix-at n (& stage-infix) 0))))
                (unless (rm (& p) n) (set! ok false))))
            (when
              (and ok remove-empty?)
              (match (list-names (& p))
                [(Listed left) (set! empty? (= (array-length left) 0))]
                [(Unlisted) (set! ok false)])))
          (unless
            (rooted.ok? (rooted.close-directory! (&mut p)))
            (set! ok false))]
        [_ (return false)]))
    (when
      (and ok empty?)
      (unless
        (ok-or-missing?
          (rooted.remove-empty-directory! root child rooted.never-cancelled))
        (set! ok false)))
    ok))

(define (collect!
  [root : (& rooted.Directory)]
  [child : (& str)]
  [live : (& svec.Vec)]
  [rm : (-> (& p rooted.Directory) (& n str) bool)]
  [only : (& str)]) : unit
  (ignore (collect-in! root child live rm only false false)))