(import stdlib.arena)

(defstruct S
  (n (Box i64))
  (x i64))

(defenum V
  (A S)
  (B i64 i64))

(defstruct HS
  (b (Box V)))

(define (f-gg
  [_r : (& p i64)]
  [_x : (& x HS)]
  [_y : (& y HS)]
  [v : (in p (in y (Box V)))]) : (in p (in y (Box V)))
  v)

(define (take-mut
  [_m
    : (&mut
      f
      (->
        (& p i64)
        (& x HS)
        (& y HS)
        (in p (in x (Box V)))
        (in p (in y (Box V)))))]
  [_r : (& p i64)]
  [_x : (& x HS)]
  [_y : (& y HS)]) : i64
  0)

(define (run-mut [r : (& p i64)]) : i64
  (let
    [g (HS (box (V.A (S (box 8) 1))))]
    [h (HS (box (V.A (S (box 7) 1))))]
    [f2 : (->
      (& p i64)
      (& h HS)
      (& g HS)
      (in p (in g (Box V)))
      (in p (in g (Box V))))
      f-gg]
    (take-mut (&mut f2) r (& h) (& g))))

(define (main) : i64
  (let
    [op (arena.make)]
    [x (in-arena op (cast 1 : i64))]
    (run-mut (& x))))