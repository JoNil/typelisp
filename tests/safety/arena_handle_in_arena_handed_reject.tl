;; #11921: a scratch handle handed to a function that selects it with `in-arena` and stores `arena.current`.
(import stdlib.arena)
(import stdlib.string)

(defstruct H
  (a arena.Arena)
  (n i64))

(define (put2 [k : (&mut H)]) : unit
  (set! k.a (arena.current)))

(define (via [k : (&mut H)] [o : arena.Arena]) : unit
  (in-arena o (put2 k)))

(define (main) : i64
  (let
    [k (H (arena.make) 0)]
    (with-scratch (via (&mut k) (arena.current)))
    (if (= (string.string-length (in-arena k.a (string.append "ab" "cd"))) 4)
      0
      1)))