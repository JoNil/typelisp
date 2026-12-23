;; #12645: a defdispatch cannot hold a renamed spawn.
(import stdlib.thread)
(import stdlib.thread.spawn-string as go)

(defdispatch start (scalar go))

(define (main) : i64
  0)