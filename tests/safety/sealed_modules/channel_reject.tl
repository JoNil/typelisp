;; #12647: the same for the channel macro of stdlib.sync.
(module stdlib.sync.channel.generated.fake)

(import stdlib.arena)

(defstruct Channel
  (a arena.Arena))

(define (main) : i64
  0)