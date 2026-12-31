;; #12864: the owner lent to a returned `(in p (in y T))` view cannot be borrowed
;; mutably before its last use.
(import stdlib.arena)

(defstruct BoxHolder
  (b (Box i64)))

(define (view [y : (& y BoxHolder)]) : (in y (Box i64))
  y.b)

(define (lend [o : (& (arena.Arena p))] [y : (& y BoxHolder)]) : (in
    p
    (in y (Box i64)))
  (in-arena o (view y)))

(define (poke [h : (&mut BoxHolder)]) : unit
  (set! h.b (box (cast 1 : i64))))

(define (main) : i64
  (let
    [o (arena.make)]
    [h (BoxHolder (box (cast 42 : i64)))]
    [v (lend (& o) (& h))]
    (poke (&mut h))
    (deref v)))