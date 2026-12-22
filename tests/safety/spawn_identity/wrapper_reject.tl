;; #12645: a wrapper hides the task's captures from its spawn.
(import stdlib.thread)
(import stdlib.thread.spawn-string as go)

(define g : i64
  3)

(define (run [task : (-> String)]) : i64
  (match (go task)
    [(thread.ThreadStringSpawnOk h)
      (begin
        (set! g 9)
        (match (thread.join-string h)
          [(thread.ThreadStringJoinOk _) 0]
          [_ 1]))]
    [_ 2]))

(define (main) : i64
  (run
    (lambda () : String
      (begin
        (set! g 6)
        "x"))))