;; A writer made inside an arena cannot replace one outside it.
(import stdlib.io.buffered)

(define (main) : i64
  (let
    [out (buffered.stdout-writer 8)]
    (with-arena
      inner
      (let
        [other (buffered.stdout-writer 8)]
        (buffered.cleanup-buf-writer out)
        (set! out other)))
    (buffered.cleanup-buf-writer out)
    0))