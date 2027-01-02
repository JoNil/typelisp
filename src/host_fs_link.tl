;# Host symlink text, shared by the CLI's own image path and toolchain
;# discovery's symlink-free canonicalization; imports only stdlib.
(cfg (not windows) (import stdlib.io))
(import stdlib.fs)
(cfg (not windows) (import stdlib.string))
(cfg (not windows) (import stdlib.str_cat_runtime as str_cat))

;: The target text of the symlink at `path` (Linux `readlink`), or empty
;: when `path` is not a symlink or its target exceeds 4095 bytes.
(cfg
  (not windows)
  (define (read-link [path : (& str)]) : String
    (let
      [name : (__tl_dyn-array u8) (io.c-string path)]
      [capacity : i64 4096]
      [bytes : (__tl_dyn-array u8) (__tl_make-array u8 capacity)]
      [size : i64
        (unsafe
          (syscall
            89
            (io.linux-ptr-arg (ptr-cast (__tl_array-data name) : (Ptr u8)))
            (io.linux-ptr-arg (ptr-cast (__tl_array-data bytes) : (Ptr u8)))
            capacity))]
      (if (or (<= size 0) (>= size capacity))
        ""
        (unsafe
          (string-from-bytes (ptr-cast (__tl_array-data bytes) : (Ptr u8)) size))))))

;: Windows has no POSIX symlink text here; nothing resolves.
(cfg
  windows
  (define (read-link [_path : (& str)]) : String
    ""))

(define (same-disk-file [a : (& str)] [b : (& str)]) : i64
  (match (fs.file-identity a)
    [(OkFsFileIdentity left)
      (match (fs.file-identity b)
        [(OkFsFileIdentity right)
          (if (and (= left.device right.device) (= left.file right.file))
            1
            0)]
        [_ -1])]
    [_ -1]))

(define (verified-path [path : (& str)] [canonical : String])
  (:cold) : String
  (when (= (same-disk-file path (& canonical)) 1) (return canonical))
  (cfg
    windows
    ""
    (let
      [bytes (io.c-string path)]
      [o-path-cloexec : i64 0x280000]
      [fd
        (unsafe
          (io.linux-syscall-open (io.array-const-ptr bytes) o-path-cloexec 0))]
      (when (< fd 0) (return ""))
      (let
        [actual
          (read-link
            (& (str_cat.str-cat "/proc/self/fd/" (string.int->string fd))))]
        (unsafe
          (io.linux-syscall-close fd))
        (if (and
          (fs.path-absolute? (& actual))
          (= (same-disk-file path (& actual)) 1))
          actual
          "")))))