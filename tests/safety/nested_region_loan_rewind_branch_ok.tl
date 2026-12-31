;; #12864: a rewind keeps a returned `(in p (in y T))` view whose callee allocated
;; nothing in the phase; one branch rewinds.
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
    [ph (arena.phase o)]
    [h (BoxHolder (box (cast 42 : i64)))]
    [v (lend (& o) (& h))]
    (when (> (deref v) 0) (arena.rewind-safe! ph))
    (deref v)))