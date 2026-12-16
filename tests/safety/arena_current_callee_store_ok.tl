;; #11921: a callee that writes only a scalar, or a fresh `(arena.make)`,
;; through a `&mut` to a struct holding an arena handle stays callable under
;; with-scratch.
(import stdlib.arena)
(import stdlib.string)

(defstruct H
  (a arena.Arena)
  (n i64))

(define (bump [k : (&mut H)]) : unit
  (set! k.n (+ k.n 1)))

(define (fresh [k : (&mut H)]) : unit
  (set! (deref k) (H (arena.make) k.n)))

(define (main) : i64
  (let
    [k (H (arena.make) 0)]
    (with-scratch
      (begin
        (bump (&mut k))
        (bump (&mut k))
        (fresh (&mut k))
        unit))
    (-
      (+ k.n (string.string-length (in-arena k.a (string.append "ab" "cd"))))
      6)))