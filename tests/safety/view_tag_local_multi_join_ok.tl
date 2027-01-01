;; #13417 neighbour: local multi-view join, multi-tag return, outlives view
;; shortening, and Copy struct reads through references remain accepted.
(defstruct N
  (b (Box i64)))

(defstruct Pt
  (x i64)
  (y i64))

(defstruct W
  (pt Pt))

(define (read-either [g : (& x N)] [q : (& y N)] [c : i64]) : i64
  (let
    [r
      (if (= c 1)
        g.b
        q.b)]
    (deref r)))

(define (pick-both [g : (& x N)] [q : (& y N)] [c : i64]) : (in
    x
    (in y (Box i64)))
  (if (= c 1)
    g.b
    q.b))

(define (pick-copy [a : (& r1 W)] [b : (& r2 W)] [c : i64]) : Pt
  (if (= c 1)
    a.pt
    b.pt))

(define (main) : i64
  (let
    [g (N (box 7))]
    [o (N (box 8))]
    [a (+ (read-either (& g) (& o) 1) (read-either (& g) (& o) 0))]
    [b (deref (pick-both (& g) (& o) 0))]
    [w1 (W (Pt 3 4))]
    [w2 (W (Pt 5 7))]
    [p (pick-copy (& w1) (& w2) 0)]
    [c
      (let
        [inner (N (box 7))]
        [r : (in inner (Box i64))
          (if true
            (& g).b
            (& inner).b)]
        (deref r))]
    (+ (+ a b) (+ (+ p.x p.y) c))))