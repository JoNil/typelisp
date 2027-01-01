(defstruct S
  (n (Box i64))
  (x i64))

(defenum V
  (A S)
  (B i64 i64))

(defstruct HS
  (v V))

(define (ownr
  [_p : (& p HS)]
  [_x : (& h HS)]
  [_y : (& g HS)]
  [v : (in p (in g V))]) : (in p (in g V))
  v)

(define (user
  [_f : (-> (& p HS) (& x HS) (& y HS) (in p (in x V)) (in p (in y V)))]
  [_p : (& p HS)]
  [_x : (& x HS)]
  [_y : (& y HS)]) : i64
  0)

(define (main) : i64
  (let
    [p (HS (V.A (S (box 6) 1)))]
    [g (HS (V.A (S (box 8) 1)))]
    [h (HS (V.A (S (box 7) 1)))]
    (user ownr (& p) (& h) (& g))))