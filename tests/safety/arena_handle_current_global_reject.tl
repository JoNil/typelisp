;; #11921: a callee stores `arena.current` into a global it is handed by `&mut`.
(import stdlib.arena)
(import stdlib.string)

(defstruct H
  (a arena.Arena)
  (n i64))

(define G : H
  (H (arena.make) 0))

(define (cur [k : (&mut H)]) : unit
  (set! (deref k) (H (arena.current) 1)))

(define (main) : i64
  (begin
    (with-scratch
      (begin
        (cur (&mut G))
        unit))
    (string.string-length (in-arena G.a (string.append "ab" "cd")))))