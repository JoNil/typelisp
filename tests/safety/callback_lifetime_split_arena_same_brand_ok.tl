(import stdlib.arena)

(defstruct Big
  (a i64)
  (b i64))

(defstruct Tag
  (x i64))

(defstruct Runner
  (:lifetimes x)
  (f (-> (in x (Box Big)) i64)))

(define (run-same
  [_a : (& r (arena.Arena b))]
  [f : (-> (in b (Box Big)) i64)]
  [x : (in b (Box Big))]) : i64
  (f x))

(define (use-runner
  [_a : (& r (arena.Arena b))]
  [r1 : (Runner b)]
  [x : (in b (Box Big))]) : i64
  (r1.f x))

;; Enclosing Func binding that names `r` only as a reference (never an arena
;; brand) still allows pure reference view tag erasure.
(define (pure-view-with-func-env
  [_o : (-> (& r Tag) i64)]
  [f : (-> (& r Tag) (in r (Box Big)) i64)]
  [t : (& r Tag)]
  [v : (Box Big)]) : i64
  (let
    [g0
      (lambda ([_t : (& r Tag)] [_x : (Box Big)]) : i64
        0)]
    [arr (array g0 f)]
    ((array-ref arr 1) t v)))

(define (main) : i64
  (let
    [a1 (arena.make)]
    [s1 (in-arena a1 (box (Big 10 20)))]
    [f1
      (lambda ([x : (in a1 (Box Big))]) : i64
        (+ (deref x).a (deref x).b))]
    [r1 (run-same (& a1) f1 s1)]
    [s2 (in-arena a1 (box (Big 3 4)))]
    [wrap : (Runner a1) (Runner f1)]
    [r2 (use-runner (& a1) wrap s2)]
    [tag (Tag 1)]
    [cb
      (lambda ([t : (& r Tag)]) : i64
        t.x)]
    [fv
      (lambda ([_t : (& r Tag)] [x : (in r (Box Big))]) : i64
        (+ (deref x).a (deref x).b))]
    [r3 (pure-view-with-func-env cb fv (& tag) (box (Big 2 3)))]
    (arena.destroy-safe! a1)
    (+ (+ r1 r2) r3)))