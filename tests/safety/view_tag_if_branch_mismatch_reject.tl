;; #13417: an `if` join must preserve non-arena view tags from both branches.
(defstruct S
  (n (Box i64))
  (x i64))

(defenum V
  (:lifetimes p)
  (A S)
  (B i64 i64)
  (C (& p i64)))

(defstruct H
  (:lifetimes p)
  (b (Box (V p)))
  (n i64))

(define (kill [o : (&mut z (H p))]) : unit
  (set! (deref o.b) (V.B 1234567 1)))

(define (f [g : (& x (H p))] [q : (& y (H p))] [c : i64]) : (in x (Box (V p)))
  (if (= c 1)
    g.b
    q.b))

(define (uaf [g : (& x (H p))] [own : (&mut z2 (H p))]) : i64
  (let
    [r (f g (& (deref own)) 0)]
    (match (& (deref r))
      [(A s)
        (begin
          (kill own)
          (deref s.n))]
      [_ 0])))

(define (main) : i64
  (let
    [n : i64 5]
    [m (V.C (& n))]
    [g (H (box (V.A (S (box 7) 1))) 1)]
    [o (H (box (V.A (S (box 8) 1))) 1)]
    (begin
      m
      (uaf (& g) (&mut o)))))