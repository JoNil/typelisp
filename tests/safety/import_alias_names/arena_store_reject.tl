;; The arena ends after a call that may store its allocation in a global.
(import stdlib.arena)
(import writer as quiet)
(import uses_quiet)

(define (main) : i64
  (let
    [o (arena.make)]
    (begin
      (in-arena o (quiet.f))
      (arena.destroy-safe! o)
      0)))