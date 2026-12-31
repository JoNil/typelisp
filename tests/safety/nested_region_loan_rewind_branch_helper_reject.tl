;; #12864: a rewind ends a returned `(in p (in y T))` view of storage a callee's helper
;; allocated in the phase; one branch rewinds.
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

(define (mk-through [o : (& (arena.Arena p))]) : (in p (Box BoxHolder))
  (mk o))

(define (main) : i64
  (let
    [o (arena.make)]
    [ph (arena.phase o)]
    [h (mk-through (& o))]
    [v (lend (& o) (& (deref h)))]
    (when (> (deref v) 0) (arena.rewind-safe! ph))
    (deref v)))