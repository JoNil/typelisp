(defstruct S
  (n (Box i64))
  (x i64))

(defenum V
  (A S)
  (B i64 i64))

(defstruct HS
  (v V))

(defstruct Cb
  (:lifetimes x y)
  (f (-> (& x HS) (& y HS) (& x V) (& y V))))

(define (ownr [_x : (& x HS)] [_y : (& y HS)] [v : (& y V)]) : (& y V)
  v)

(define (user
  [f : (-> (& x HS) (& y HS) (& x V) (& y V))]
  [x : (& x HS)]
  [y : (& y HS)]) : (& y V)
  (f x y (& x.v)))

(define (main) : i64
  (let
    [g (HS (V.A (S (box 8) 1)))]
    [h (HS (V.A (S (box 7) 1)))]
    [cb1 : (Cb h h) (Cb ownr)]
    [cb2 : (Cb g h) cb1]
    [v (user cb2.f (& g) (& h))]
    (match v
      [(A s)
        (begin
          (set! g.v (V.B 1234567 1))
          (deref s.n))]
      [_ 90])))