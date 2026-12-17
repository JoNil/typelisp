;; #11921: inside `in-arena` over a parameter, `arena.current` counts as content the function was handed;
;; rejected though safe (SPEC 5.16): make the arena in the function.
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
    [o (arena.make)]
    (with-scratch (via (&mut k) o))
    (if (= (string.string-length (in-arena k.a (string.append "ab" "cd"))) 4)
      0
      1)))