;; #11921: a fresh `arena.make` owner made in a scratch body and stored through `&mut` outlives the body.
(import stdlib.arena)
(import stdlib.string)
(import stdlib.vector)
(import (vector.vector String) as svec)

(defstruct HS
  (s String)
  (n i64))

(defstruct H
  (a arena.Arena)
  (n i64))

(define (put [k : (&mut H)] [h : arena.Arena]) : unit
  (set! (deref k) (H h 1)))

(define (main) : i64
  (let
    [k (H (arena.make) 0)]
    (with-scratch
      (begin
        (put (&mut k) (arena.make))
        unit))
    (if (= (string.string-length (in-arena k.a (string.append "ab" "cd"))) 4)
      0
      1)))