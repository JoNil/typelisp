(defstruct S
  (n (Box i64))
  (x i64))

(defenum V
  (A S)
  (B i64 i64))

(defstruct HS
  (v V))

(define (take-cb [_x : (& x HS)] [y : (& y HS)] [cb : (-> (& y V) (& y V))]) : i64
  (match (cb (& y.v))
    [(A s) (deref s.n)]
    [_ 0]))

(define (user
  [_f : (-> (& x HS) (& y HS) (-> (& y V) (& x V)) i64)]
  [_x : (& x HS)]
  [_y : (& y HS)]) : i64
  0)

(define (main) : i64
  (let
    [h (HS (V.A (S (box 7) 1)))]
    [g (HS (V.A (S (box 8) 1)))]
    (user take-cb (& h) (& g))))