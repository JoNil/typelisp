;; Ordinary linker operand files. Linux follows symlinks and opens nonblocking;
;; descriptor fstat admission rejects non-regular files before any read.
;; Windows uses ordinary CreateFileW semantics and checks the handle file type.
(import package_archive as pa)
(import stdlib.crypto_sha256 as sha)
(import stdlib.byte_buf)
(import stdlib.io)
(import stdlib.math)
(import stdlib.string)
(import stdlib.str_cat_runtime as cat)
(cfg (not windows) (import stdlib.fs_rooted_linux as lx))
(cfg windows (import stdlib.fs_rooted_windows as wx))

(cfg
  (not windows)
  (defstruct Reader
    (:cleanup drop-reader)
    (file lx.FsLinuxRootedReadFile (:owned))))

(cfg
  windows
  (defstruct Reader
    (:cleanup drop-reader)
    (file i64 (:cleanup close-input))))

(cfg
  windows
  (define (close-input [file : i64]) : unit
    (when
      (>= file 0)
      (unsafe
        (io.platform-close file)
        unit))))

(cfg
  (not windows)
  (define (open-reader [path : (& str)]) : Reader
    (let
      [name (io.c-string path)]
      ;; The NUL-free path was checked before conversion. The terminated
      ;; buffer lives through openat and admission consumes the result once.
      (unsafe
        (Reader
          (lx.linux-rooted-admit-reader
            (lx.linux-rooted-raw-openat
              lx.fs-linux-rooted-at-fdcwd
              (io.array-const-ptr name)
              (bit-or
                lx.fs-linux-rooted-o-nonblock
                lx.fs-linux-rooted-o-cloexec))
            false))))))

;; Open the complete operand with ordinary CreateFileW semantics. Splitting
;; off a drive root changes C:\ into drive-relative C: and rooted traversal
;; would reject aliases that the ordinary file open follows.
(cfg
  windows
  (define (open-reader [path : (& str)]) : Reader
    (let
      [name (io.c-string path)]
      (unsafe
        (Reader
          (io.platform-open (io.array-const-ptr name) (io.open-read-flags) 0))))))

(define (reader-size [reader : (& Reader)]) : i64
  (cfg
    windows
    (unsafe
      (when (< reader.file 0) (return -1))
      (let
        [handle (io.io-windows-fd-handle (cast reader.file : i32))]
        [info (wx.StandardInfo 0 0 (cast 0 : u32) (cast 0 : u8) (cast 0 : u8))]
        (unless (= (wx.file-type handle) (cast 1 : u32)) (return -1))
        (let
          [status
            (wx.query-info
              handle
              (cast 1 : i32)
              (ptr-cast (ptr-addr-of info) : (MutPtr u8))
              (cast (comptime (size-of (type wx.StandardInfo))) : u32))]
          (if (wx.ok-outcome? (wx.reader-info-outcome status (& info)))
            info.length
            -1))))
    (let
      [info (lx.linux-rooted-inspect-metadata (& reader.file))]
      (if (lx.linux-rooted-result-ok? info.result)
        info.length
        -1))))

(define (read-chunk! [reader : (&mut Reader)] [dest : (&mut bytes)]) : i64
  (cfg
    windows
    (unsafe
      (io.platform-read
        reader.file
        (byte_buf.bytes-mut-data dest)
        (byte_buf.bytes-mut-length dest)))
    (let
      [n (byte_buf.bytes-mut-length dest)]
      [read
        (lx.linux-rooted-read-file-into!
          (&mut reader.file)
          dest
          n
          lx.linux-rooted-never-cancelled)]
      (if (lx.linux-rooted-read-into-ok? (& read))
        (lx.linux-rooted-read-into-count (& read))
        -1))))

(define (fill!
  [reader : (&mut Reader)]
  [buf : (&mut byte_buf.ByteBuf)]
  [start : i64]) : bool
  (let
    [pos start]
    (while (< pos buf.len)
      (let
        [n (math.i64-min 1048576 (- buf.len pos))]
        [count
          (read-chunk!
            reader
            (byte_buf.bytes-mut-slice-view (byte_buf.as-mut-bytes buf) pos n))]
        (when (<= count 0) (return false))
        (+= pos count)))
    true))

(defenum ReadFile
  (Ok byte_buf.ByteBuf)
  (Limit)
  (Failure String))

(cfg
  (not windows)
  (define (reader-io-error [path : (& str)] [reader : (& Reader)]) : io.IoError
    (let
      [owned : String (string.copy path)]
      (match (lx.linux-rooted-read-file-result (& reader.file))
        [(LinuxRootedNotFound) (io.IoNotFound owned)]
        [(LinuxRootedPermissionDenied) (io.IoPermissionDenied owned)]
        [(or (LinuxRootedInvalidComponent) (LinuxRootedNameTooLong))
          (io.IoInvalidPath owned)]
        [(LinuxRootedCancelled) (io.IoInterrupted owned)]
        [(or (LinuxRootedWrongKind) (LinuxRootedUnsupported))
          (io.IoUnsupported owned)]
        [_ (io.IoUnknown owned)]))))

(cfg
  windows
  (define (reader-io-error [path : (& str)] [reader : (& Reader)]) : io.IoError
    (if (< reader.file 0)
      (io.error-from-status path (io.last-error-code))
      (io.IoUnsupported (string.copy path)))))

;; Validate and read the complete regular file `path` on one handle. Reject
;; negative sizes and sizes over `limit` before allocating; then read exact
;; bytes and verify EOF and unchanged length, including empty files.
(define (read-bounded [path : (& str)] [limit : i64]) : ReadFile
  (when
    (or
      (= (string.string-length path) 0)
      (>= (string.index-of-byte path 0 (cast 0 : u8)) 0))
    (return (Failure (io.error-message (io.invalid-path-error path)))))
  (with
    ([reader (open-reader path) drop-reader])
    (let
      [size (reader-size (& reader))]
      (when
        (< size 0)
        (return (Failure (io.error-message (reader-io-error path (& reader))))))
      (when (or (< limit 0) (> size limit)) (return (Limit)))
      (let
        [bytes (byte_buf.from-array (__tl_make-array u8 size))]
        [probe (byte_buf.from-array (__tl_make-array u8 1))]
        (unless
          (and
            (fill! (&mut reader) (&mut bytes) 0)
            (=
              (read-chunk! (&mut reader) (byte_buf.as-mut-bytes (&mut probe)))
              0)
            (= (reader-size (& reader)) size))
          (return
            (Failure
              (cat.str-cat
                "io: input changed or read failed: "
                (string.copy path)))))
        (Ok bytes)))))

(define (read-archive
  [archives : (& pa.Selections)]
  [path : (& str)]
  [limit : i64]) : ReadFile
  (let
    [i (pa.find archives path)]
    (when (< i 0) (return (read-bounded path limit)))
    (let
      [item (& (array-ref archives.items.slots i))]
      (when (> item.size limit) (return (Limit)))
      (match (read-bounded (& item.file) item.size)
        [(Ok bytes)
          (when
            (and
              (= (byte_buf.len (& bytes)) item.size)
              (match (sha.digest (byte_buf.as-bytes (& bytes)))
                [(Sha256FinalizeOk hash)
                  (string.eq (& item.digest) (& (sha.to-hex (& hash))))]
                [_ false]))
            (return (Ok bytes)))]
        [_ unit])
      (Failure
        (cat.str-cat
          "build: missing or changed selected archive "
          (string.copy path))))))