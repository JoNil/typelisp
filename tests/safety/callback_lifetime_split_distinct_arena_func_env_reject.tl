(import stdlib.arena)

(defstruct Big
  (a i64)
  (b i64)
  (c i64)
  (d i64))

(defstruct Tag
  (x i64))

(defstruct Runner
  (:lifetimes x y)
  (f (-> (:invalidate y (arena.Arena y)) (in x (Box Big)) i64)))

(define (make-bad [_o : (-> (& r (arena.Arena b1)) i64)] [_t : (& b1 Tag)]) : (Runner
    b1
    b1)
  (let
    [dummy : i64 0]
    [f
      (lambda ([victim : (arena.Arena b1) (:invalidate b1)]
        [x : (in dummy (Box Big))]) : i64
        (arena.destroy-safe! victim)
        (+ (deref x).a (deref x).d))]
    [r2 : (Runner dummy b1) (Runner f)]
    [r1 : (Runner b1 b1) r2]
    r1))

(define (main) : i64
  (let
    [tag (Tag 1)]
    [cb
      (lambda ([_a : (& r (arena.Arena b))]) : i64
        0)]
    [_bad (make-bad cb (& tag))]
    0))