(defstruct S
  (n (Box i64))
  (x i64))

(defenum V
  (A S)
  (B i64 i64))

(defstruct HS
  (v V))

(defstruct Slot
  (:lifetimes r)
  (v (& r V)))

(define (put [slot : (&mut s (Slot y))] [v : (& y V)]) : unit
  (set! slot.v v))

(define (user
  [f : (-> (&mut s (Slot y)) (& x V) unit)]
  [slot : (&mut s (Slot y))]
  [x : (& x HS)]) : unit
  (f slot (& x.v)))

(define (main) : i64
  (let
    [h (HS (V.A (S (box 7) 1)))]
    [g (HS (V.A (S (box 8) 1)))]
    [slot (Slot (& g.v))]
    (user put (&mut slot) (& h))
    (match slot.v
      [(A s) (deref s.n)]
      [_ 90])))