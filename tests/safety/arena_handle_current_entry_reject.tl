;; #11921: a callee that stores the `arena.current` handle it took outside every scope stores that of its caller's scratch body.
(import stdlib.arena)
(import stdlib.string)

(defstruct H
  (a arena.Arena)
  (n i64))

(define (put [x : (&mut H)] [a : H]) : unit
  (set! (deref x) a))

(define (f [o : (&mut H)]) : unit
  (let
    [here (arena.current)]
    (set! (deref o) (H here 1))))

(define (main) : i64
  (let
    [out (H (arena.make) 0)]
    (with-scratch (f (&mut out)))
    (string.string-length (in-arena out.a (string.append "ab" "cd")))))