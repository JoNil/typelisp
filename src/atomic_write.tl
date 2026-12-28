;; atomic_write.tl - Crash-safe per-file atomic source replacement.
;;
;; Replaces each candidate file through a sibling temporary file in the
;; resolved target's directory: stale-file guard -> symlink resolution ->
;; exclusive temp create -> best-effort Unix mode preservation -> full write ->
;; best-effort fsync/FlushFileBuffers -> checked close -> atomic rename /
;; MoveFileExW. Any error before rename completes unlinks the temp sibling.
(import stdlib.byte_buf)
(import stdlib.fs)
(import stdlib.hashmap)
(import stdlib.io)
(import stdlib.iterator)
(import stdlib.str_cat_runtime as str_cat)
(import stdlib.string)
(import stdlib.time)
(import stdlib.vector)

(defstruct Candidate
  (path String)
  (original String)
  (updated String))

(import (vector.vector Candidate core) as candidate_vec)
(import (vector.vector String) as string_vec)
(import (vector.vector i64) as i64_vec)
(import (hashmap.hashmap String i64) as path_map)

(defenum FaultStep
  (BeforeCreateTemp)
  (AfterCreateTemp)
  (MidWrite)
  (AfterWrite)
  (AfterSync)
  (BeforeRename)
  (AfterRename))

(defenum Fault
  (Continue)
  (Fail String))

(defenum Outcome
  (:must-use)
  (Unchanged)
  (Ready)
  (Committed)
  (Stale String)
  (Failed String))

(define (no-faults [_step : FaultStep] [_index : i64]) : Fault
  Continue)

(defenum ResolveResult
  (:must-use)
  (Resolved String i64)
  (ResolveErr String))

(defenum WriteResult
  (:must-use)
  (WriteOk)
  (WriteErr String))

(define max-symlink-hops : i64
  40)
(define max-temp-attempts : i64
  64)

;; ---------------------------------------------------------------------------
;; Path helpers
(define (path-sep? [c : char]) : bool
  (cfg windows (or (= c '/') (= c '\\')) (= c '/')))

(define (last-path-sep [path : (& str)]) : i64
  (let
    [i : i64 (- (string.string-length path) 1)]
    (while (and (>= i 0) (not (path-sep? (string.char-at path i))))
      (set! i (- i 1)))
    i))

(define (path-parent-dir [path : (& str)]) : String
  (let
    [sep : i64 (last-path-sep path)]
    (cond
      [(< sep 0) ""]
      [(= sep 0) (string.copy (string.substring-view path 0 1))]
      [(cfg windows (and (= sep 2) (= (string.char-at path 1) ':')) false)
        (string.copy (string.substring-view path 0 3))]
      [else (string.copy (string.substring-view path 0 sep))])))

(define (join-dir [dir : (& str)] [name : (& str)]) : String
  (let
    [len : i64 (string.string-length dir)]
    (cond
      [(= len 0) (string.copy name)]
      [(path-sep? (string.char-at dir (- len 1))) (str_cat.str-cat dir name)]
      [else
        (cfg
          windows
          (str_cat.str-cat dir "\\" name)
          (str_cat.str-cat dir "/" name))])))

;; Convert `GetFinalPathNameByHandleW` output (`\\?\C:\...`, `\\?\UNC\...`) to
;; ordinary Windows paths while leaving volume-GUID paths (`\\?\Volume{...}`)
;; intact. Kept target-neutral so unit tests exercise it on Linux too.
(define (normalize-windows-final-path [path : (& str)]) : String
  (let
    [len : i64 (string.string-length path)]
    (cond
      [(and (>= len 8) (string.is-string-prefix-at path "\\\\?\\UNC\\" 0))
        (str_cat.str-cat "\\\\" (string.substring-view path 8 (- len 8)))]
      [(and
          (>= len 6)
          (string.is-string-prefix-at path "\\\\?\\" 0)
          (= (string.char-at path 5) ':'))
        (string.copy (string.substring-view path 4 (- len 4)))]
      [else (string.copy path)])))

(define (temp-sibling-path
  [dir : (& str)]
  [pid : i64]
  [stamp : i64]
  [index : i64]
  [attempt : i64]) : String
  (join-dir
    dir
    (&
      (str_cat.str-cat
        ".typelisp-tmp-"
        (string.int->string pid)
        "-"
        (string.int->string stamp)
        "-"
        (string.int->string index)
        "-"
        (string.int->string attempt)))))

;; ---------------------------------------------------------------------------
;; Linux host primitives
(cfg
  (not windows)
  (define (linux-errno-message [err : i64]) : String
    (match err
      [1 "operation not permitted"]
      [2 "not found"]
      [5 "i/o error"]
      [13 "permission denied"]
      [17 "already exists"]
      [20 "not a directory"]
      [21 "is a directory"]
      [22 "invalid argument"]
      [28 "no space left on device"]
      [30 "read-only file system"]
      [40 "too many symbolic links"]
      [122 "disk quota exceeded"]
      [_ (str_cat.str-cat "os error " (string.int->string err))])))

(cfg
  (not windows)
  (define (resolve-target [path : (& str)]) : ResolveResult
    (when (= (string.string-length path) 0) (return (ResolveErr "empty path")))
    (let
      [cur : String (string.copy path)]
      [hops : i64 0]
      [capacity : i64 4096]
      [buf : (__tl_dyn-array u8) (__tl_make-array u8 capacity)]
      (while true
        (let
          [cpath : (__tl_dyn-array u8) (io.c-string (& cur))]
          [raw : i64
            (unsafe
              (syscall
                89
                (io.linux-ptr-arg (ptr-cast (__tl_array-data cpath) : (Ptr u8)))
                (io.linux-ptr-arg (ptr-cast (__tl_array-data buf) : (Ptr u8)))
                capacity))]
          (cond
            [(> raw 0)
              (when
                (>= raw capacity)
                (return (ResolveErr "symlink target too long")))
              (+= hops 1)
              (when
                (> hops max-symlink-hops)
                (return (ResolveErr "too many symbolic links")))
              (let
                [target : String
                  (unsafe
                    (string-from-bytes
                      (ptr-cast (__tl_array-data buf) : (Ptr u8))
                      raw))]
                (if (= (string.char-at (& target) 0) '/')
                  (set! cur target)
                  (set! cur (join-dir (& (path-parent-dir (& cur))) (& target)))))]
            [(= raw 0) (return (ResolveErr "empty symlink target"))]
            [(= raw -22) (break)]
            [else (return (ResolveErr (linux-errno-message (- 0 raw))))])))
      (let
        [cpath : (__tl_dyn-array u8) (io.c-string (& cur))]
        [statbuf : (__tl_dyn-array u8) (__tl_make-array u8 160)]
        [raw : i64
          (unsafe
            (syscall
              262
              -100
              (io.linux-ptr-arg (ptr-cast (__tl_array-data cpath) : (Ptr u8)))
              (io.linux-ptr-arg (ptr-cast (__tl_array-data statbuf) : (Ptr u8)))
              256))]
        (when (< raw 0) (return (ResolveErr (linux-errno-message (- 0 raw)))))
        (let
          [mode : i64
            (bit-or
              (cast (array-ref statbuf 24) : i64)
              (bit-or
                (shl (cast (array-ref statbuf 25) : i64) 8)
                (bit-or
                  (shl (cast (array-ref statbuf 26) : i64) 16)
                  (shl (cast (array-ref statbuf 27) : i64) 24))))]
          (if (= (bit-and mode 61440) 32768)
            (Resolved cur (bit-and mode 511))
            (ResolveErr "not a regular file")))))))

(cfg
  (not windows)
  (define (create-temp [dir : (& str)] [pid : i64] [stamp : i64] [index : i64]) : (Tuple
      i64
      String
      String)
    (for [attempt (iterator.range 0 max-temp-attempts)]
      (let
        [temp : String (temp-sibling-path dir pid stamp index attempt)]
        [cpath : (__tl_dyn-array u8) (io.c-string (& temp))]
        [fd : i64 -4]
        (while (= fd -4)
          (set!
            fd
            (unsafe
              (syscall
                257
                -100
                (io.linux-ptr-arg (ptr-cast (__tl_array-data cpath) : (Ptr u8)))
                524481
                384))))
        (cond
          [(>= fd 0) (return (tuple fd temp ""))]
          [(= fd -17) unit]
          [else (return (tuple -1 "" (linux-errno-message (- 0 fd))))])))
    (tuple -1 "" "could not create temporary file")))

(cfg
  (not windows)
  (define (apply-mode [fd : i64] [mode : i64]) : WriteResult
    (let
      [raw : i64 -4]
      (while (= raw -4)
        (set!
          raw
          (unsafe
            (syscall 91 fd mode))))
      (if (>= raw 0)
        WriteOk
        (let
          [err : i64 (- 0 raw)]
          (if (or (= err 1) (= err 22) (= err 30) (= err 95))
            WriteOk
            (WriteErr (linux-errno-message err))))))))

(cfg
  (not windows)
  (define (write-range [fd : i64] [data : (& bytes)] [start : i64] [end : i64]) : WriteResult
    (let
      [pos : i64 start]
      (while (< pos end)
        (let
          [raw : i64
            (unsafe
              (syscall
                1
                fd
                (io.linux-ptr-arg (ptr-offset (byte_buf.bytes-data data) pos))
                (- end pos)))]
          (cond
            [(= raw -4) unit]
            [(< raw 0) (return (WriteErr (linux-errno-message (- 0 raw))))]
            [(= raw 0) (return (WriteErr "short write"))]
            [else (+= pos raw)])))
      WriteOk)))

(cfg
  (not windows)
  (define (sync-handle [fd : i64]) : WriteResult
    (let
      [raw : i64 -4]
      (while (= raw -4)
        (set!
          raw
          (unsafe
            (syscall 74 fd))))
      (if (>= raw 0)
        WriteOk
        (let
          [err : i64 (- 0 raw)]
          (if (or (= err 22) (= err 30) (= err 95))
            WriteOk
            (WriteErr (linux-errno-message err))))))))

(cfg
  (not windows)
  (define (close-handle [fd : i64]) : WriteResult
    (let
      [raw : i64
        (unsafe
          (syscall 3 fd))]
      (if (< raw 0)
        (WriteErr (linux-errno-message (- 0 raw)))
        WriteOk))))

(cfg
  (not windows)
  (define (close-quiet [fd : i64]) : unit
    (let
      [_raw : i64
        (unsafe
          (syscall 3 fd))]
      unit)))

(cfg
  (not windows)
  (define (atomic-rename [from : (& str)] [to : (& str)]) : WriteResult
    (let
      [cfrom : (__tl_dyn-array u8) (io.c-string from)]
      [cto : (__tl_dyn-array u8) (io.c-string to)]
      [raw : i64
        (unsafe
          (syscall
            82
            (io.linux-ptr-arg (ptr-cast (__tl_array-data cfrom) : (Ptr u8)))
            (io.linux-ptr-arg (ptr-cast (__tl_array-data cto) : (Ptr u8)))))]
      (if (< raw 0)
        (WriteErr (linux-errno-message (- 0 raw)))
        WriteOk))))

;; ---------------------------------------------------------------------------
;; Windows host primitives
(cfg
  windows
  (unsafe
    (extern (win-get-final-path-name-by-handle
      [handle : i64]
      [buffer : (MutPtr u16)]
      [capacity : u32]
      [flags : u32]) : u32 (:symbol "GetFinalPathNameByHandleW"))))

(cfg
  windows
  (define (win-error-message [code : i64]) : String
    (match code
      [2 "not found"]
      [3 "not found"]
      [5 "permission denied"]
      [29 "i/o error"]
      [32 "in use by another process"]
      [33 "in use by another process"]
      [39 "no space left on device"]
      [112 "no space left on device"]
      [1117 "i/o error"]
      [1921 "too many symbolic links"]
      [_ (str_cat.str-cat "windows error " (string.int->string code))])))

(cfg
  windows
  (define (win-wide-to-string [wide : (__tl_dyn-array u16)] [units : i64]) : String
    (let
      [codepage : u32 (io.windows-file-api-codepage)]
      [src : (Ptr u16)
        (unsafe
          (ptr-cast (__tl_array-data wide) : (Ptr u16)))]
      [null-bytes : (MutPtr u8)
        (unsafe
          (int->ptr (cast 0 : u64) : (MutPtr u8)))]
      [size : i64
        (cast
          (unsafe
            (fs.fs-win-wide-char-to-multi-byte
              codepage
              (cast 0 : u32)
              src
              (cast units : i32)
              null-bytes
              0
              0
              0))
          : i64)]
      (when (<= size 0) (return ""))
      (let
        [out : (__tl_dyn-array u8) (__tl_make-array u8 size)]
        [wrote : i64
          (cast
            (unsafe
              (fs.fs-win-wide-char-to-multi-byte
                codepage
                (cast 0 : u32)
                src
                (cast units : i32)
                (__tl_array-data out)
                (cast size : i32)
                0
                0))
            : i64)]
        (if (!= wrote size)
          ""
          (unsafe
            (string-from-bytes (ptr-cast (__tl_array-data out) : (Ptr u8)) size)))))))

(cfg
  windows
  (define (resolve-target [path : (& str)]) : ResolveResult
    (when (= (string.string-length path) 0) (return (ResolveErr "empty path")))
    (let
      [cpath : (__tl_dyn-array u8) (io.c-string path)]
      [handle : i64
        (unsafe
          (io.windows-create-file
            (ptr-cast (__tl_array-data cpath) : (Ptr u8))
            128
            7
            0
            3
            128
            0))]
      (when
        (= handle -1)
        (return
          (ResolveErr
            (win-error-message (cast (io.io-win-get-last-error) : i64)))))
      (let
        [null-wide : (MutPtr u16)
          (unsafe
            (int->ptr (cast 0 : u64) : (MutPtr u16)))]
        [needed : i64
          (cast
            (unsafe
              (win-get-final-path-name-by-handle
                handle
                null-wide
                (cast 0 : u32)
                (cast 0 : u32)))
            : i64)]
        (when
          (= needed 0)
          (let
            [err : i64 (cast (io.io-win-get-last-error) : i64)]
            (close-quiet handle)
            (return (ResolveErr (win-error-message err)))))
        (let
          [wide : (__tl_dyn-array u16) (__tl_make-array u16 needed)]
          [got : i64
            (cast
              (unsafe
                (win-get-final-path-name-by-handle
                  handle
                  (__tl_array-data wide)
                  (cast needed : u32)
                  (cast 0 : u32)))
              : i64)]
          [err : i64 (cast (io.io-win-get-last-error) : i64)]
          (close-quiet handle)
          (when
            (or (<= got 0) (>= got needed))
            (return (ResolveErr (win-error-message err))))
          (let
            [narrow : String (win-wide-to-string wide got)]
            (if (= (string.string-length (& narrow)) 0)
              (ResolveErr "cannot convert resolved path")
              (Resolved (normalize-windows-final-path (& narrow)) 0))))))))

(cfg
  windows
  (define (create-temp [dir : (& str)] [pid : i64] [stamp : i64] [index : i64]) : (Tuple
      i64
      String
      String)
    (for [attempt (iterator.range 0 max-temp-attempts)]
      (let
        [temp : String (temp-sibling-path dir pid stamp index attempt)]
        [cpath : (__tl_dyn-array u8) (io.c-string (& temp))]
        [handle : i64
          (unsafe
            (io.windows-create-file
              (ptr-cast (__tl_array-data cpath) : (Ptr u8))
              1073741824
              7
              0
              1
              128
              0))]
        (cond
          [(!= handle -1) (return (tuple handle temp ""))]
          [else
            (let
              [err : i64 (cast (io.io-win-get-last-error) : i64)]
              (unless
                (or (= err 80) (= err 183))
                (return (tuple -1 "" (win-error-message err)))))])))
    (tuple -1 "" "could not create temporary file")))

(cfg
  windows
  (define (apply-mode [_handle : i64] [_mode : i64]) : WriteResult
    WriteOk))

(cfg
  windows
  (define (write-range
    [handle : i64]
    [data : (& bytes)]
    [start : i64]
    [end : i64]) : WriteResult
    (let
      [pos : i64 start]
      (while (< pos end)
        (let
          [rem : i64 (- end pos)]
          [chunk : i64
            (if (> rem 1073741824)
              1073741824
              rem)]
          [written : i32 (cast 0 : i32)]
          [ok : i32
            (unsafe
              (io.io-win-write-file
                handle
                (ptr-offset (byte_buf.bytes-data data) pos)
                (cast chunk : i32)
                (ptr-addr-of written)
                0))]
          (when
            (= ok (cast 0 : i32))
            (return
              (WriteErr
                (win-error-message (cast (io.io-win-get-last-error) : i64)))))
          (let
            [n : i64 (cast written : i64)]
            (when (<= n 0) (return (WriteErr "short write")))
            (+= pos n))))
      WriteOk)))

(cfg
  windows
  (define (sync-handle [handle : i64]) : WriteResult
    (if (!=
      (unsafe
        (io.io-win-flush-file-buffers handle))
      (cast 0 : i32))
      WriteOk
      (let
        [err : i64 (cast (io.io-win-get-last-error) : i64)]
        (if (or (= err 1) (= err 50) (= err 87))
          WriteOk
          (WriteErr (win-error-message err)))))))

(cfg
  windows
  (define (close-handle [handle : i64]) : WriteResult
    (if (=
      (unsafe
        (io.io-win-close-handle handle))
      (cast 0 : i32))
      (WriteErr (win-error-message (cast (io.io-win-get-last-error) : i64)))
      WriteOk)))

(cfg
  windows
  (define (close-quiet [handle : i64]) : unit
    (let
      [_ok : i32
        (unsafe
          (io.io-win-close-handle handle))]
      unit)))

(cfg
  windows
  (define (atomic-rename [from : (& str)] [to : (& str)]) : WriteResult
    (let
      [cfrom : (__tl_dyn-array u8) (io.c-string from)]
      [cto : (__tl_dyn-array u8) (io.c-string to)]
      [wfrom : (__tl_dyn-array u16)
        (unsafe
          (io.windows-extended-path
            (ptr-cast (__tl_array-data cfrom) : (Ptr u8))))]
      [wto : (__tl_dyn-array u16)
        (if (= (array-length wfrom) 0)
          (__tl_make-array u16 0)
          (unsafe
            (io.windows-extended-path
              (ptr-cast (__tl_array-data cto) : (Ptr u8)))))]
      (when
        (or (= (array-length wfrom) 0) (= (array-length wto) 0))
        (return
          (WriteErr (win-error-message (cast (io.io-win-get-last-error) : i64)))))
      (for [attempt (iterator.range 1 6)]
        ;; MOVEFILE_REPLACE_EXISTING (1) | MOVEFILE_WRITE_THROUGH (8) = 9.
        (let
          [ok : i32
            (unsafe
              (fs.fs-win-move-file-ex
                (ptr-cast (__tl_array-data wfrom) : (Ptr u16))
                (ptr-cast (__tl_array-data wto) : (Ptr u16))
                (cast 9 : i32)))]
          (when (!= ok (cast 0 : i32)) (return WriteOk))
          (let
            [err : i64 (cast (io.io-win-get-last-error) : i64)]
            (if (and (< attempt 5) (or (= err 5) (= err 32) (= err 33)))
              (fs.fs-win-sleep (cast (* attempt 10) : u32))
              (return (WriteErr (win-error-message err)))))))
      (WriteErr "rename failed"))))

;; ---------------------------------------------------------------------------
;; Per-file crash-safe replacement & batch publication
(define (unlink-quiet [path : (& str)]) : unit
  (match (fs.try-remove-file-if-exists path)
    [(OkIoUnit) unit]
    [(ErrIoUnit _) unit]))

(define (fail-open-temp [handle : i64] [temp : (& str)] [reason : String]) : WriteResult
  (close-quiet handle)
  (unlink-quiet temp)
  (WriteErr reason))

(define (replace-one
  [target : (& str)]
  [mode : i64]
  [updated : (& str)]
  [pid : i64]
  [stamp : i64]
  [index : i64]
  [fault : (-> FaultStep i64 Fault)]) : WriteResult
  (match (fault BeforeCreateTemp index)
    [(Fail msg) (return (WriteErr msg))]
    [(Continue) unit])
  (let
    [parent : String (path-parent-dir target)]
    [created : (Tuple i64 String String)
      (create-temp (& parent) pid stamp index)]
    [handle : i64 (tuple-ref created 0)]
    [temp : String (tuple-ref created 1)]
    [create-err : String (tuple-ref created 2)]
    (when (< handle 0) (return (WriteErr create-err)))
    (match (fault AfterCreateTemp index)
      [(Fail msg) (return (fail-open-temp handle (& temp) msg))]
      [(Continue) unit])
    (match (apply-mode handle mode)
      [(WriteErr msg) (return (fail-open-temp handle (& temp) msg))]
      [(WriteOk) unit])
    (let
      [data (byte_buf.str-as-bytes updated)]
      [total : i64 (byte_buf.bytes-length data)]
      [mid : i64
        (if (> total 1)
          (/ total 2)
          total)]
      (match (write-range handle data 0 mid)
        [(WriteErr msg) (return (fail-open-temp handle (& temp) msg))]
        [(WriteOk) unit])
      (match (fault MidWrite index)
        [(Fail msg) (return (fail-open-temp handle (& temp) msg))]
        [(Continue) unit])
      (match (write-range handle data mid total)
        [(WriteErr msg) (return (fail-open-temp handle (& temp) msg))]
        [(WriteOk) unit]))
    (match (fault AfterWrite index)
      [(Fail msg) (return (fail-open-temp handle (& temp) msg))]
      [(Continue) unit])
    (match (sync-handle handle)
      [(WriteErr msg) (return (fail-open-temp handle (& temp) msg))]
      [(WriteOk) unit])
    (match (fault AfterSync index)
      [(Fail msg) (return (fail-open-temp handle (& temp) msg))]
      [(Continue) unit])
    (match (close-handle handle)
      [(WriteErr msg)
        (unlink-quiet (& temp))
        (return (WriteErr msg))]
      [(WriteOk) unit])
    (match (fault BeforeRename index)
      [(Fail msg)
        (unlink-quiet (& temp))
        (return (WriteErr msg))]
      [(Continue) unit])
    (match (atomic-rename (& temp) target)
      [(WriteErr msg)
        (unlink-quiet (& temp))
        (return (WriteErr msg))]
      [(WriteOk) unit])
    (match (fault AfterRename index)
      [(Fail msg) (WriteErr msg)]
      [(Continue) WriteOk])))

(defstruct Prepared
  (targets string_vec.Vec)
  (modes i64_vec.Vec)
  (active i64_vec.Vec))

(defenum PrepareResult
  (:must-use)
  (PreparedOk Prepared)
  (PrepareOutcome Outcome))

(define (prepare-batch
  [tool : (& str)]
  [changes : (& candidate_vec.Vec)]
  [report : (-> bool String unit)]) : PrepareResult
  (let
    [items (candidate_vec.view changes)]
    [count : i64 (length items)]
    (when (= count 0) (return (PrepareOutcome Unchanged)))
    (let
      [targets : string_vec.Vec (string_vec.new)]
      [modes : i64_vec.Vec (i64_vec.new)]
      [active : i64_vec.Vec (i64_vec.new)]
      [seen : path_map.Map (path_map.with-capacity count)]
      (for [i (iterator.range 0 count)]
        (let
          [cand (& (array-ref items i))]
          (match (resolve-target (& cand.path))
            [(ResolveErr msg)
              (report
                true
                (str_cat.str-cat
                  tool
                  ": cannot rewrite "
                  (& cand.path)
                  ": "
                  (& msg)))
              (return (PrepareOutcome (Failed msg)))]
            [(Resolved resolved mode)
              (let
                [prev : i64
                  (path_map.lookup-value-or
                    (path_map.get-borrowed (& seen) (& resolved))
                    -1)]
                (if (>= prev 0)
                  (if (string.eq
                    (& cand.updated)
                    (& (array-ref items prev).updated))
                    (begin
                      (string_vec.push-ref! (&mut targets) resolved)
                      (i64_vec.push-ref! (&mut modes) mode)
                      (i64_vec.push-ref! (&mut active) 0))
                    (let
                      [msg : String "conflicting updates to the same target"]
                      (report
                        true
                        (str_cat.str-cat
                          tool
                          ": cannot rewrite "
                          (& cand.path)
                          ": "
                          (& msg)))
                      (return (PrepareOutcome (Failed msg)))))
                  (match (io.try-read-file (& resolved))
                    [(ErrIoBytes _)
                      (let
                        [msg : String "cannot read file"]
                        (report
                          true
                          (str_cat.str-cat
                            tool
                            ": cannot rewrite "
                            (& cand.path)
                            ": "
                            (& msg)))
                        (return (PrepareOutcome (Failed msg))))]
                    [(OkIoBytes current)
                      (unless
                        (string.eq
                          (& (byte_buf.to-string current))
                          (& cand.original))
                        (report
                          true
                          (str_cat.str-cat
                            tool
                            ": "
                            (& cand.path)
                            ": file changed while reading; refusing to overwrite"))
                        (return
                          (PrepareOutcome (Stale (string.copy (& cand.path))))))
                      (path_map.insert-ref!
                        (&mut seen)
                        (string.copy (& resolved))
                        i)
                      (string_vec.push-ref! (&mut targets) resolved)
                      (i64_vec.push-ref! (&mut modes) mode)
                      (i64_vec.push-ref! (&mut active) 1)])))])))
      (PreparedOk (Prepared targets modes active)))))

;; Verify every candidate resolves cleanly and still matches `original`,
;; without creating or modifying any file.
(define (preflight
  [tool : (& str)]
  [changes : (& candidate_vec.Vec)]
  [report : (-> bool String unit)]) : Outcome
  (match (prepare-batch tool changes report)
    [(PrepareOutcome outcome) outcome]
    [(PreparedOk _) Ready]))

;; Atomically replace every changed file in `changes`.
(define (publish
  [tool : (& str)]
  [changes : (& candidate_vec.Vec)]
  [fault : (-> FaultStep i64 Fault)]
  [report : (-> bool String unit)]) : Outcome
  (match (prepare-batch tool changes report)
    [(PrepareOutcome outcome) outcome]
    [(PreparedOk batch)
      (let
        [items (candidate_vec.view changes)]
        [targets (string_vec.view (& batch.targets))]
        [modes (i64_vec.view (& batch.modes))]
        [active (i64_vec.view (& batch.active))]
        [pid : i64 (fs.process-id)]
        [stamp : i64
          (match (time.monotonic-ms)
            [(OkTimeMs ms) ms]
            [(ErrTimeMs _) 0])]
        (for [i (iterator.range 0 (length items))]
          (when
            (!= (array-ref active i) 0)
            (match (replace-one
              (& (array-ref targets i))
              (array-ref modes i)
              (& (array-ref items i).updated)
              pid
              stamp
              i
              fault)
              [(WriteOk) unit]
              [(WriteErr msg)
                (report
                  true
                  (str_cat.str-cat
                    tool
                    ": cannot rewrite "
                    (& (array-ref items i).path)
                    ": "
                    (& msg)))
                (return (Failed msg))])))
        Committed)]))