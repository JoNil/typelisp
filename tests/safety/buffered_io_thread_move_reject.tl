;; A writer stays on its thread.
(import stdlib.io.buffered)
(import stdlib.thread)

(define (main) : i64
  (let
    [out (buffered.stdout-writer 8)]
    [_task
      (thread.spawn-string
        (lambda () : String
          (begin
            (buffered.cleanup-buf-writer out)
            "")))]
    0))