(import stdlib.io)

(define (main) : i64
  (with
    ([input (io.empty-file-input) io.cleanup-file-input])
    (match (io.file-read-chunk (& input.handle) 1)
      [(OkIoRead _) 1]
      [(ErrIoRead _) 42])))