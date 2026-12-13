;; `pop!` moves an element out of an arena vector.
(import stdlib.arena)
(import stdlib.string)
(import stdlib.vector)
(import (vector.vector String) as svec)

(define (main) : i64
  (let
    [o (arena.make)]
    [v (in-arena o (svec.new))]
    (in-arena o (svec.push! v (string.append "ab" "cd")))
    (let
      [t (svec.pop! v)]
      (arena.destroy-safe! o)
      (match t
        [(svec.Pop.Ok s) (string.string-length (string.append s "x"))]
        [_ 0]))))