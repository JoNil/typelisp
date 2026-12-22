;; #12645: a spawn is no value: a borrow.
(import stdlib.thread)
(import stdlib.thread.spawn-string as go)

(define g : i64
  3)

(define (main) : i64
  (let
    [f (& go)]
    g))