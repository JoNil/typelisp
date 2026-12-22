;; #12644: a user module named `stdlib.thread` has no stdlib macros.
(import spoofed_thread_lib as thread)
(import (thread.handle i64) as t)

(define (main) : i64
  (match (t.spawn
    (lambda () : i64
      1))
    [(t.Done v) v]))