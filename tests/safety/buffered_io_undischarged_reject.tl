;; A writer must reach `finish` or its cleanup on every path.
(import stdlib.format)
(import stdlib.io.buffered)

(define (main) : i64
  (let
    [out (buffered.stdout-writer 8)]
    [_line : format.FormatResult (format.writeln! out "x")]
    0))