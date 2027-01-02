;; #12873: a lambda declared to give a view of lifetime `x` gives one of its
;; parameter's lifetime `y`. Naming it `(in x T)` would lose the borrow of `own`
;; and free the box that `s` reads.
(defstruct S
  (n (Box i64))
  (x i64))

(defenum V
  (A S)
  (B i64 i64))

(defstruct G
  (:lifetimes p)
  (b (Box (&mut p V)))
  (n i64))

(define (uaf [dummy : (& x i64)] [own : (&mut z (G p))]) : i64
  (let
    [view
      (lambda ([g : (& y (G p))]) : (in x (Box (&mut p V)))
        (begin
          dummy
          g.b))]
    [r (view (& (deref own)))]
    (match (& (deref (deref r)))
      [(A s)
        (begin
          (set! (deref (deref own.b)) (V.B 1234567 1))
          (deref s.n))]
      [_ 0])))

(define (main) : i64
  (let
    [v (V.A (S (box 7) 1))]
    [n 3]
    [g (G (box (&mut v)) 1)]
    (uaf (& n) (&mut g))))