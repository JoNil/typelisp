(import stdlib.arena)

(defstruct Big
  (a i64)
  (b i64)
  (c i64)
  (d i64))

(defstruct Runner
  (:lifetimes x y)
  (f (-> (:invalidate y (arena.Arena y)) (in x (Box Big)) i64)))

(define (make-bad [_a1 : (& r (arena.Arena b1))]) : (Runner b1 b1)
  (let
    [a2 (arena.make)]
    [f
      (lambda ([victim : (arena.Arena b1) (:invalidate b1)]
        [x : (in a2 (Box Big))]) : i64
        (arena.destroy-safe! victim)
        (+ (deref x).a (deref x).d))]
    [r2 : (Runner a2 b1) (Runner f)]
    [r1 : (Runner b1 b1) r2]
    r1))

(define (main) : i64
  (let
    [a1 (arena.make)]
    [s1 (in-arena a1 (box (Big 1 2 3 4)))]
    [bad (make-bad (& a1))]
    (bad.f a1 s1)))