;; #12864: a rewind ends a nested handle a callee's helper
;; allocated in the phase,
;; although its other operand is older.
(import stdlib.arena)

(defstruct BoxHolder
  (b (Box i64)))

(define (fresh [o : (& (arena.Arena p))] [y : (& y BoxHolder)]) : (in
    p
    (&mut p BoxHolder))
  (let
    [b (in-arena o (box (BoxHolder (box (deref y.b)))))]
    (&mut (deref b))))

(define (fresh-nested [o : (& (arena.Arena p))] [y : (& y BoxHolder)]) : (in
    p
    (in p (&mut p BoxHolder)))
  (in-arena o (fresh o y)))

(define (fresh-through [o : (& (arena.Arena p))] [y : (& y BoxHolder)]) : (in
    p
    (in p (&mut p BoxHolder)))
  (fresh-nested o y))

(define (main) : i64
  (let
    [o (arena.make)]
    [h (BoxHolder (box (cast 42 : i64)))]
    [ph (arena.phase o)]
    [v (fresh-through (& o) (& h))]
    (arena.rewind-safe! ph)
    (deref v.b)))