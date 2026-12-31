;; #12864: a rewind ends the `(in p (in y T))` result of a function value, which may
;; have allocated it in the phase.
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
    [f : (-> (& (arena.Arena p)) (& y BoxHolder) (in p (in y (Box i64)))) lend]
    [h (BoxHolder (box (cast 42 : i64)))]
    [ph (arena.phase o)]
    [v (f (& o) (& h))]
    (arena.rewind-safe! ph)
    (deref v)))