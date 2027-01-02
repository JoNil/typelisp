(import stdlib.arena)

(defstruct Big
  (a i64)
  (b i64)
  (c i64)
  (d i64))

(define (make-bad [_a1 : (& r (arena.Arena b1))]) : (->
    (:invalidate b1 (arena.Arena b1))
    (& b1 Big)
    i64)
  (let
    [a2 (arena.make)]
    [g0
      (lambda ([victim : (arena.Arena b1) (:invalidate b1)] [_x : (& b1 Big)]) : i64
        (arena.destroy-safe! victim)
        0)]
    [f
      (lambda ([victim : (arena.Arena b1) (:invalidate b1)] [x : (& a2 Big)]) : i64
        (arena.destroy-safe! victim)
        (+ x.a x.d))]
    [arr (array g0 f)]
    (array-ref arr 1)))

(define (main) : i64
  (let
    [a1 (arena.make)]
    [_bad (make-bad (& a1))]
    0))