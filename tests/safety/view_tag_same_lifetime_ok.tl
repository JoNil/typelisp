;; #13417 neighbour: same-lifetime views across if, match, early return, and lambda.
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

(define (pick-if [g : (& x (H p))] [g2 : (& x (H p))] [c : i64]) : (in
    x
    (Box (V p)))
  (if (= c 1)
    g.b
    g2.b))

(define (pick-match [g : (& x (H p))] [g2 : (& x (H p))] [c : i64]) : (in
    x
    (Box (V p)))
  (match c
    [1 g.b]
    [_ g2.b]))

(define (pick-return [g : (& x (H p))] [g2 : (& x (H p))] [c : i64]) : (in
    x
    (Box (V p)))
  (begin
    (when (!= c 1) (return g2.b))
    g.b))

(define (read-box [r : (& x (V p))]) : i64
  (match r
    [(A s) (deref s.n)]
    [_ 0]))

(define (main) : i64
  (let
    [n : i64 5]
    [m (V.C (& n))]
    [g (H (box (V.A (S (box 10) 1))) 1)]
    [f
      (lambda ([a : (& x (H p))] [b : (& x (H p))] [c : i64]) : (in
          x
          (Box (V p)))
        (begin
          (when (= c 2) (return b.b))
          (if (= c 1)
            a.b
            b.b)))]
    [r1 (pick-if (& g) (& g) 0)]
    [r2 (pick-match (& g) (& g) 1)]
    [r3 (pick-return (& g) (& g) 0)]
    [r4 (f (& g) (& g) 2)]
    (begin
      m
      (+
        (+ (read-box (& (deref r1))) (read-box (& (deref r2))))
        (+ (read-box (& (deref r3))) (read-box (& (deref r4))))))))