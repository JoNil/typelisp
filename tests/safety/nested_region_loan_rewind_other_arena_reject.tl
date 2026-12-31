;; #12864: a rewind ends a returned `(in q (in y T))` view of storage of the phase,
;; whatever arena the view is tagged with.
(import stdlib.arena)

(defstruct BoxHolder
  (b (Box i64)))

(define (view [y : (& y BoxHolder)]) : (in y (Box i64))
  y.b)

(define (lend [o : (& (arena.Arena p))] [y : (& y BoxHolder)]) : (in
    p
    (in y (Box i64)))
  (in-arena o (view y)))

(define (mk [o : (& (arena.Arena p))]) : (in p (Box BoxHolder))
  (in-arena o (box (BoxHolder (box (cast 42 : i64))))))

(define (main) : i64
  (let
    [o (arena.make)]
    [q (arena.make)]
    [ph (arena.phase o)]
    [h (mk (& o))]
    [v (lend (& q) (& (deref h)))]
    (arena.rewind-safe! ph)
    (deref v)))