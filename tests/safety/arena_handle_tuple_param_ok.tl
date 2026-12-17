;; #11921: a handle parameter packed with a `&mut` into a tuple holds what the caller passed.
(import stdlib.arena)
(import stdlib.string)

(defstruct H
  (a arena.Arena)
  (n i64))

(define (put [t : (Tuple (&mut H) arena.Arena)]) : unit
  (set! (deref (tuple-ref t 0)) (H (tuple-ref t 1) 1)))

(define (relay [k : (&mut H)] [a : arena.Arena]) : unit
  (put (tuple k a)))

(define (main) : i64
  (let
    [k (H (arena.make) 0)]
    [a2 (arena.make)]
    (with-scratch
      (begin
        (relay (&mut k) a2)
        unit))
    (if (= (string.string-length (in-arena k.a (string.append "ab" "cd"))) 4)
      0
      1)))