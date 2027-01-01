(import stdlib.arena)

(defstruct S
  (n (Box i64))
  (x i64))

(defenum V
  (A S)
  (B i64 i64))

(defstruct Tag
  (x i64))

(define (launder
  [_o : (& r (arena.Arena b))]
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
    [a2 (arena.make-atomic)]
    [tag (Tag 1)]
    [f
      (lambda ([_t : (& a Tag)] [_x : (in a (Box V))]) : i64
        7)]
    (launder (& a2) f (& tag) (box (V.A (S (box 7) 1))))))