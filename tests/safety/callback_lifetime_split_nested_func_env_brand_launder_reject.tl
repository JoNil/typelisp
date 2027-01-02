(import stdlib.arena)

(defstruct S
  (n (Box i64))
  (x i64))

(defenum V
  (A S)
  (B i64 i64))

(defstruct Tag
  (x i64))

(defstruct BrandFn
  (:lifetimes b)
  (cb (-> i64 (-> (& r (arena.Arena b)) i64))))

(define (launder
  [_o : (BrandFn b)]
  [f : (-> (& b Tag) (in b (Box V)) i64)]
  [t : (& b Tag)]
  [v : (Box V)]) : i64
  (let
    [g0
      (lambda ([_t : (& b Tag)] [_x : (Box V)]) : i64
        0)]
    [arr (array g0 f)]
    ((array-ref arr 1) t v)))

(define (main) : i64
  (let
    [tag (Tag 1)]
    [f
      (lambda ([_t : (& a Tag)] [_x : (in a (Box V))]) : i64
        7)]
    [bf
      (BrandFn
        (lambda ([_ : i64]) : (-> (& r (arena.Arena b)) i64)
          (lambda ([_a : (& r (arena.Arena b))]) : i64
            0)))]
    (launder bf f (& tag) (box (V.A (S (box 7) 1))))))