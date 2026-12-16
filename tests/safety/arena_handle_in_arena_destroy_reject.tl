;; #11921: the `arena.current` handle of an `in-arena` owner stored through `&mut` is followed to the owner's end.
(import stdlib.arena)
(import stdlib.string)

(defstruct H
  (a arena.Arena)
  (n i64))

(define (put [k : (&mut H)] [a : arena.Arena]) : unit
  (set! k.a a))

(define (put2 [k : (&mut H)]) : unit
  (set! k.a (arena.current)))

(define (main) : i64
  (let
    [k (H (arena.make) 0)]
    [o (arena.make)]
    (in-arena o (put (&mut k) (arena.current)))
    (arena.destroy-safe! o)
    (if (= (string.string-length (in-arena k.a (string.append "ab" "cd"))) 4)
      0
      1)))