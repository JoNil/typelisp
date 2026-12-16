;# Host helpers shared by the toolchain discovery routes (#7510, #7513):
;# string vectors as arrays, file-kind checks, create-new writes and the
;# canonical quoting of rendered requests.
(import stdlib.byte_buf)
(import stdlib.fs)
(import stdlib.io)
(import stdlib.iterator)
(import stdlib.string)
(import stdlib.str_cat)
(import stdlib.text_buf)
(import stdlib.vector)
(import (vector.vector String) as svec)

;; The portable fs helpers accept either separator. On Linux a backslash
;; belongs to the filename, even when looking up a Windows SDK, so roots and
;; leaves are split and joined at the separators the host itself honours.
;: Index of the last separator in `path` that the host's filesystem honours
;: (either Windows separator on Windows, only `/` elsewhere), or -1.
(define (last-separator [path : (& str)]) : i64
  (cfg
    windows
    (fs.last-separator-index path)
    (let
      [last : i64 -1]
      (for [i (iterator.range 0 (string.string-length path))]
        (when (= (string.string-ref path i) '/') (set! last i)))
      last)))

;: The directory holding the leaf of `path`, keeping a POSIX or drive root.
(define (parent [path : (& str)]) : String
  (let
    [cut (+ 1 (last-separator path))]
    (string.substring
      path
      0
      (if (or
        (<= cut 1)
        (cfg windows (and (= cut 3) (= (string.string-ref path 1) ':')) false))
        cut
        (- cut 1)))))

;: The final component of `path` after its last host separator.
(define (leaf [path : (& str)]) : String
  (let
    [cut (+ 1 (last-separator path))]
    (string.substring path cut (- (string.string-length path) cut))))

;: `name`, a relative child, beneath `dir`.
(define (child [dir : (& str)] [name : (& str)]) : String
  (let
    [n (string.string-length dir)]
    (if (or
      (= n 0)
      (= (string.string-length name) 0)
      (= (last-separator dir) (- n 1)))
      (str_cat.str-cat dir name)
      (str_cat.str-cat dir (fs.path-separator) name))))

(define (to-array [values : (& svec.Vec)]) : (__tl_dyn-array String)
  (let
    [n : i64 (svec.len values)]
    [out : (__tl_dyn-array String) (__tl_make-array String n)]
    (for [i (iterator.range 0 n)]
      (set! (array-ref out i) (svec.get values i "")))
    out))

(define (regular-file? [path : (& str)]) : bool
  (match (fs.try-file-metadata path)
    [(OkFsMetadata metadata)
      (fs.file-kind-regular? (fs.metadata-kind metadata))]
    [(ErrFsMetadata _) false]))

(define (directory? [path : (& str)]) : bool
  (match (fs.try-file-metadata path)
    [(OkFsMetadata metadata)
      (fs.file-kind-directory? (fs.metadata-kind metadata))]
    [(ErrFsMetadata _) false]))

;: Write `text` with a create-new open, which fails on any existing path, a
;: symlink included, instead of following or truncating it.
(define (write-new [path : (& str)] [text : (& str)]) : bool
  (match (io.file-open path (OpenWriteCreateNew))
    [(ErrIoFile _) false]
    [(OkIoFile handle)
      (let
        [written : bool
          (match (io.file-write (& handle) (byte_buf.str-as-bytes text))
            [(OkIoUnit) true]
            [(ErrIoUnit _) false])]
        (match (io.file-close handle)
          [(OkIoUnit) written]
          [(ErrIoUnit _) false]))]))

;: `text` in double quotes with `"` and `\` escaped.
(define (quoted [text : (& str)]) : String
  (let
    [out : text_buf.TextBuf (text_buf.empty)]
    [start : i64 0]
    (text_buf.append! out "\"")
    (for [i (iterator.range 0 (string.string-length text))]
      (let
        [c : char (string.string-ref text i)]
        (when
          (or (string.char-eq c '"') (string.char-eq c '\\'))
          (text_buf.append! out (string.substring text start (- i start)))
          (text_buf.append! out "\\")
          (set! start i))))
    (text_buf.append!
      out
      (string.substring text start (- (string.string-length text) start)))
    (text_buf.append! out "\"")
    (text_buf.render out)))