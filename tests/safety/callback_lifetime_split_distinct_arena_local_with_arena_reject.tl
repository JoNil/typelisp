(import stdlib.arena)

(defstruct Big
  (a i64)
  (b i64)
  (c i64)
  (d i64))

(define (make-bad [_a1 : (& r (arena.Arena b1))]) : (->
    (:invalidate b1 (arena.Arena b1))
    (in b1 (Box Big))
    i64)
  (with-arena
    w
    (let
      [g0
        (lambda ([victim : (arena.Arena b1) (:invalidate b1)]
          [_x : (in b1 (Box Big))]) : i64
          (arena.destroy-safe! victim)
          0)]
      [f
        (lambda ([victim : (arena.Arena b1) (:invalidate b1)]
          [x : (in w (Box Big))]) : i64
          (arena.destroy-safe! victim)
          (+ (deref x).a (deref x).d))]
      [arr (array g0 f)]
      (array-ref arr 1))))

(define (main) : i64
  (let
    [a1 (arena.make)]
    [s1 (in-arena a1 (box (Big 1 2 3 4)))]
    [bad (make-bad (& a1))]
    (bad a1 s1)))