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
  [f : (-> (-> (& r (arena.Arena b)) i64) (& b Tag) (in b (Box V)) i64)]
  [cb : (-> (& r (arena.Arena b)) i64)]
  [t : (& b Tag)]
  [v : (Box V)]) : i64
  (let
    [g0
      (lambda ([_cb : (-> (& r (arena.Arena b)) i64)]
        [_t : (& b Tag)]
        [_x : (Box V)]) : i64
        0)]
    [arr (array g0 f)]
    ((array-ref arr 1) cb t v)))

(define (main) : i64
  (let
    [tag (Tag 1)]
    [cb
      (lambda ([_a : (& r (arena.Arena b))]) : i64
        0)]
    [f
      (lambda ([_cb : (-> (& r (arena.Arena a)) i64)]
        [_t : (& a Tag)]
        [_x : (in a (Box V))]) : i64
        7)]
    (launder f cb (& tag) (box (V.A (S (box 7) 1))))))