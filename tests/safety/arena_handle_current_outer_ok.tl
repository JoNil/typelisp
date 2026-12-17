;; #11921: the handle `arena.current` gives outside every scope outlives a scratch body that stores it.
(import stdlib.arena)
(import stdlib.string)

(defstruct H
  (a arena.Arena)
  (n i64))

(define (put [x : (&mut H)] [a : H]) : unit
  (set! (deref x) a))

(define (main) : i64
  (let
    [here (arena.current)]
    [k (H (arena.make) 0)]
    (with-scratch (put (&mut k) (H here 1)))
    (with-scratch
      (let
        [j (H (arena.current) 2)]
        (put (&mut j) (H (arena.current) 3))
        unit))
    (if (= (string.string-length (in-arena k.a (string.append "ab" "cd"))) 4)
      0
      1)))