(import stdlib.arena)

(defstruct S
  (x i64))

(define (go [o : (& (arena.Arena p))] [a : (&mut p S)] [b : (&mut p S)]) : i64
  (let
    [h (in-arena o (box a))]
    (set!
      (deref (deref h)).x
      (begin
        (set! (deref h) b)
        9))
    (deref (deref h)).x))

(define (main) : i64
  (let
    [o (arena.make)]
    [a (S 1)]
    [b (S 2)]
    (go (& o) (&mut a) (&mut b))))