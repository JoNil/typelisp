(import stdlib.arena)

(define (switch-on-call [other : i64]) : unit
  (unsafe
    (arena.tl_arena_set other)))

(defstruct Holder
  (f (-> i64 unit)))

(define holder : Holder
  (Holder switch-on-call))