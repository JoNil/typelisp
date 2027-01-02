;; The arena ends after a call that may store its allocation in a global.
(import stdlib.arena)
(import quiet as writer)
(import uses_writer)

(define (main) : i64
  (let
    [o (arena.make)]
    (begin
      (in-arena o (writer.f))
      (arena.destroy-safe! o)
      0)))