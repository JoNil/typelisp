;; #12645: a glob import of a spawn keeps the task's global checks.
(import stdlib.thread)
(import stdlib.thread.*)

(define g : i64
  3)

(define (main) : i64
  (match (spawn-string
    (lambda () : String
      (begin
        (set! g 6)
        "x")))
    [(thread.ThreadStringSpawnOk h)
      (begin
        (set! g 9)
        (match (thread.join-string h)
          [(thread.ThreadStringJoinOk _) 0]
          [_ 1]))]
    [_ 2]))