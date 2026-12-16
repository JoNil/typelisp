;; #11921: the same through a field of a `&mut`, under with-arena.
(import stdlib.arena)
(import stdlib.string)

(defstruct H
  (a arena.Arena)
  (n i64))

(define (cur [k : (&mut H)]) : unit
  (set! k.a (arena.current)))

(define (main) : i64
  (let
    [k (H (arena.make) 0)]
    (with-arena z (cur (&mut k)))
    (string.string-length (in-arena k.a (string.append "ab" "cd")))))