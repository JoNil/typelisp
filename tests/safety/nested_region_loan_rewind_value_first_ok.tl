;; #12864: a rewind keeps a returned `(in p (in y T))` view older than the phase.
(import stdlib.arena)

(defstruct BoxHolder
  (b (Box i64)))

(define (view [y : (& y BoxHolder)]) : (in y (Box i64))
  y.b)

(define (lend [o : (& (arena.Arena p))] [y : (& y BoxHolder)]) : (in
    p
    (in y (Box i64)))
  (in-arena o (view y)))

(define (main) : i64
  (let
    [o (arena.make)]
    [h (BoxHolder (box (cast 42 : i64)))]
    [v (lend (& o) (& h))]
    [ph (arena.phase o)]
    (arena.rewind-safe! ph)
    (deref v)))