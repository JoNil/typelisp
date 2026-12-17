;; #11921: inside `in-arena (arena.current)` in a scratch body, `arena.current` is the scratch arena.
(import stdlib.arena)
(import stdlib.string)

(defstruct H
  (a arena.Arena)
  (n i64))

(define (put2 [k : (&mut H)]) : unit
  (set! k.a (arena.current)))

(define (main) : i64
  (let
    [k (H (arena.make) 0)]
    (with-scratch (in-arena (arena.current) (put2 (&mut k))))
    (if (= (string.string-length (in-arena k.a (string.append "ab" "cd"))) 4)
      0
      1)))