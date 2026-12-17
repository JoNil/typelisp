;; #11921: a region-tagged string read by a stdlib call, then pushed through `&mut`, stays the active arena's.
(import stdlib.arena)
(import stdlib.string)
(import stdlib.vector)
(import (vector.vector String) as svec)

(define (keep [v : (&mut svec.Vec)]) : unit
  (let
    [t (in-arena (arena.current) (string.append "ab" "cd"))]
    (string.string-length t)
    (svec.push-ref! v (string.substring t 0 2))))

(define (main) : i64
  (let
    [v (svec.new)]
    (with-scratch
      (begin
        (keep (&mut v))
        unit))
    (string.string-length (svec.get (& v) 0 ""))))