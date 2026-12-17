;; #11921: a Copy struct of handles made outside the scratch body, stored through `&mut` by a callee.
(import stdlib.arena)
(import stdlib.string)

(defstruct H
  (a arena.Arena)
  (n i64))

(define (put [k : (&mut H)] [h : H]) : unit
  (set! (deref k) h))

(define (main) : i64
  (let
    [k (H (arena.make) 0)]
    [h2 (H (arena.make) 5)]
    (with-scratch
      (begin
        (put (&mut k) h2)
        unit))
    (if (= (string.string-length (in-arena k.a (string.append "ab" "cd"))) 4)
      0
      1)))