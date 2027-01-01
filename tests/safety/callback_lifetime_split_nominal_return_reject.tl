(defstruct S
  (n (Box i64))
  (x i64))

(defenum V
  (A S)
  (B i64 i64))

(defstruct HS
  (v V))

(defstruct View
  (:lifetimes r)
  (v (& r V)))

(define (wrap [_x : (& x HS)] [_y : (& y HS)] [v : (& y V)]) : (View y)
  (View v))

(define (user
  [f : (-> (& x HS) (& y HS) (& x V) (View y))]
  [x : (& x HS)]
  [y : (& y HS)]) : (View y)
  (f x y (& x.v)))

(define (main) : i64
  (let
    [h (HS (V.A (S (box 7) 1)))]
    [g (HS (V.A (S (box 8) 1)))]
    [vw (user wrap (& h) (& g))]
    (match vw.v
      [(A s) (deref s.n)]
      [_ 90])))