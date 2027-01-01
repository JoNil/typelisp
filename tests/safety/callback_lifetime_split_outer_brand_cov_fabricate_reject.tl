(import stdlib.arena)

(defstruct S
  (n (Box i64))
  (x i64))

(defenum V
  (A S)
  (B i64 i64))

(define (launder-ret
  [_o : (& r (arena.Arena b))]
  [f : (-> (in b (Box V)) (in b (Box V)))]
  [g : (-> (in b (Box V)) (Box V))]) : i64
  (let
    [_arr (array f g)]
    0))

(define (main) : i64
  (let
    [a2 (arena.make-atomic)]
    [f
      (lambda ([x : (in a2 (Box V))]) : (in a2 (Box V))
        x)]
    [g
      (lambda ([_ : (in a2 (Box V))]) : (Box V)
        (box (V.A (S (box 7) 1))))]
    (launder-ret (& a2) f g)))