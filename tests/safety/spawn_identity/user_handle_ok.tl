;; #12644: a user type with the name of a thread handle is no handle, so its
;; atomic arena needs no join.
(import stdlib.arena)

(defstruct ThreadString
  (v (Box i64)))

(define (main) : i64
  (let
    [a : arena.Arena (arena.make-atomic)]
    [r : i64
      (let
        [b : ThreadString (in-arena a (ThreadString (box 42)))]
        (deref b.v))]
    (arena.destroy-safe! a)
    r))