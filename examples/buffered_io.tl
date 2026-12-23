;; Number the lines of a file with buffered reads and writes.
(import stdlib.byte_buf)
(import stdlib.format)
(import stdlib.fs)
(import stdlib.io)
(import stdlib.io.buffered)
(import stdlib.string)

;: Copy numbered lines from `reader` to `writer`; false after any I/O error.
(define (number-lines
  [reader : (&mut reader buffered.BufReader)]
  [writer : (&mut writer buffered.BufWriter)]) : bool
  (let
    [number : i64 0]
    (while true
      ;; Each line and its rendered number live in this arena only.
      (with-arena
        line
        (match (buffered.read-line reader)
          [(ErrIoRead _) (return false)]
          [(OkIoRead read)
            (when read.eof (return true))
            (+= number 1)
            (match (format.writeln!
              (deref writer)
              "{}: {}"
              number
              (byte_buf.to-string read.bytes))
              [(FormatOk) unit]
              [(FormatErr _) (return false)])])))
    true))

(define (main) : i64
  (let
    [path : String "target/buffered_io_example.tmp"]
    [text : String "first\n\nlast"]
    (io.write-file (& path) (byte_buf.str-as-bytes (& text)))
    (match (io.file-open (string.copy (& path)) (io.OpenRead))
      [(ErrIoFile _) 1]
      [(OkIoFile file)
        (let
          [reader (buffered.file-reader file buffered.default-capacity)]
          [writer (buffered.stdout-writer buffered.default-capacity)]
          [copied? : bool (number-lines (&mut reader) (&mut writer))]
          (buffered.cleanup-buf-reader reader)
          (let
            [_removed (fs.try-remove-file (& path))]
            unit)
          (match (buffered.finish writer)
            [(OkIoUnit)
              (if copied?
                0
                1)]
            [(ErrIoUnit _) 1]))])))