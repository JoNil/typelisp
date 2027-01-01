(import stdlib.arena)
(import stdlib.io)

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

(define (f-hg
  [_r : (& p i64)]
  [_x : (& x HS)]
  [_y : (& y HS)]
  [_v : (in p (in x (Box V)))]) : (in p (in y (Box V)))
  (io.panic "unreachable"))

(define (run-match [_r : (& p i64)]) : i64
  (let
    [g (HS (box (V.A (S (box 8) 1))))]
    [h (HS (box (V.A (S (box 7) 1))))]
    [f1 : (->
      (& p i64)
      (& g HS)
      (& h HS)
      (in p (in g (Box V)))
      (in p (in h (Box V))))
      f-hg]
    [f2 : (->
      (& p i64)
      (& g HS)
      (& h HS)
      (in p (in h (Box V)))
      (in p (in h (Box V))))
      f-gg]
    [_
      (match 1
        [0 f1]
        [_ f2])]
    0))

(define (main) : i64
  (let
    [op (arena.make)]
    [x (in-arena op (cast 1 : i64))]
    (run-match (& x))))