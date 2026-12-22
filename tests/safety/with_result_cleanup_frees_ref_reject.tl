;; The cleanup takes a `&mut` by value, so it may free the box the result refers to.
(defstruct G
  (p (Box (Box i64))))

(define (clear [r : (&mut G)]) : unit
  (set! r.p (box (box 9))))

(define (main) : i64
  (let
    [g (G (box (box 7)))]
    [v (with ([r (&mut g) clear]) (& (deref r.p)))]
    (deref (deref v))))