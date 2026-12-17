;; #11921: inside `in-arena` over an arena made here, `arena.current` is that arena, which outlives the store.
(import stdlib.arena)
(import stdlib.string)

(defstruct H
  (a arena.Arena)
  (n i64))

(define (put [k : (&mut H)] [a : arena.Arena]) : unit
  (set! k.a a))

(define (main) : i64
  (let
    [k (H (arena.make) 0)]
    [o (arena.make)]
    (in-arena o (put (&mut k) (arena.current)))
    (if (= (string.string-length (in-arena k.a (string.append "ab" "cd"))) 4)
      0
      1)))