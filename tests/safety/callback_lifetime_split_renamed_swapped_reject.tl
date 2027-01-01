(defstruct S
  (n (Box i64))
  (x i64))

(defenum V
  (A S)
  (B i64 i64))

(defstruct HS
  (v V))

(define (ownr-swapped [_a : (& y HS)] [_b : (& x HS)] [v : (& x V)]) : (& x V)
  v)

(define (user
  [f : (-> (& x HS) (& y HS) (& x V) (& y V))]
  [x : (& x HS)]
  [y : (& y HS)]) : (& y V)
  (f x y (& x.v)))

(define (main) : i64
  (let
    [h (HS (V.A (S (box 7) 1)))]
    [g (HS (V.A (S (box 8) 1)))]
    [v (user ownr-swapped (& h) (& g))]
    (match v
      [(A s) (deref s.n)]
      [_ 90])))