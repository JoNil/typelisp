;; A shared borrow cannot write, so a Display hook that holds one cannot run
;; beside a callback on another thread.
(import stdlib.io)
(import stdlib.io.buffered)

(define (flush-shared [out : (& w buffered.BufWriter)]) : io.ResultIoUnit
  (buffered.flush out))

(define (main) : i64
  0)