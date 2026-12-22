;; #12645: a spawn in a macro's output keeps the task's global checks.
(import stdlib.thread)
(import stdlib.thread.spawn-string as go)

(define g : i64
  3)

(defmacro (start [task : Expr]) : Expr
  `(go ,task))

(define (main) : i64
  (match (start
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