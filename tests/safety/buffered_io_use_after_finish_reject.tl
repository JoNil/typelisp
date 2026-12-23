;; `finish` consumes the writer.
(import stdlib.io)
(import stdlib.io.buffered)

(define (main) : i64
  (let
    [out (buffered.stdout-writer 8)]
    [_finished : io.ResultIoUnit (buffered.finish out)]
    [_late : io.ResultIoUnit (buffered.flush (&mut out))]
    0))