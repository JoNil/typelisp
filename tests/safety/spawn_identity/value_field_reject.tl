;; #12645: a spawn is no value: a field.
(import stdlib.thread)
(import stdlib.thread.spawn-string as go)

(define g : i64
  3)

(defstruct Holder
  (f (-> (-> String) thread.ThreadStringSpawnResult)))

(define (main) : i64
  (let
    [h (Holder go)]
    (match ((deref (& h.f))
      (lambda () : String
        (begin
          (set! g 6)
          "x")))
      [(thread.ThreadStringSpawnOk w)
        (begin
          (set! g 9)
          (match (thread.join-string w)
            [(thread.ThreadStringJoinOk _) 0]
            [_ 1]))]
      [_ 2])))