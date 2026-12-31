(defstruct S
  (n (Box i64))
  (x i64))

(defenum V
  (A S)
  (B i64 i64))

(defstruct HS
  (v V))

(define (ownr [_y : (& y HS)] [v : (&mut y V)]) : (&mut y V)
  v)

(define (user
  [f : (-> (& y HS) (&mut x V) (&mut y V))]
  [y : (& y HS)]
  [v : (&mut x V)]) : (&mut y V)
  (f y v))

(define (main) : i64
  (let
    [h (HS (V.A (S (box 7) 1)))]
    [g (HS (V.A (S (box 8) 1)))]
    [v (user ownr (& g) (&mut h.v))]
    (set! (deref v) (V.B 1 2))
    0))