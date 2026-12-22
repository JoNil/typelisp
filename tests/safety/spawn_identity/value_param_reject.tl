;; #12645: a spawn is no value: an argument.
(import stdlib.thread)
(import stdlib.thread.spawn-string as go)

(define g : i64
  3)

(define (run [f : (-> (-> String) thread.ThreadStringSpawnResult)]) : i64
  (match (f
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

(define (main) : i64
  (run go))