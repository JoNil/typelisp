;; #12645: a spawn is no value: an array element.
(import stdlib.thread)
(import stdlib.thread.spawn-string as go)

(define g : i64
  3)

(define (main) : i64
  (let
    [fs (array go go)]
    (array-length fs)))