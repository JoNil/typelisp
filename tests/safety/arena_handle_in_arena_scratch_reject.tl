;; #11921: an `in-arena` inside a scratch body does not hide the scratch arena from a callee that stores `arena.current`.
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
    [o (arena.make)]
    (in-arena o (with-scratch (put2 (&mut k))))
    (if (= (string.string-length (in-arena k.a (string.append "ab" "cd"))) 4)
      0
      1)))