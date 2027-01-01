;; #13417: owned Copy structs carrying lifetime parameters can be copied out of
;; references on early `return` and in lambdas.
(defstruct RefPair
  (:lifetimes p)
  (r (& p i64))
  (x i64))

(defstruct Wrap
  (:lifetimes p)
  (pair (RefPair p)))

(define (get-pair [a : (& x (Wrap p))] [b : (& y (Wrap p))] [c : i64]) : (RefPair
    p)
  (begin
    (when (= c 1) (return a.pair))
    (if (= c 2)
      a.pair
      b.pair)))

(define (main) : i64
  (let
    [v : i64 38]
    [w1 (Wrap (RefPair (& v) 2))]
    [w2 (Wrap (RefPair (& v) 1))]
    [p1 (get-pair (& w1) (& w2) 1)]
    [p2 (get-pair (& w1) (& w2) 3)]
    [read-pair
      (lambda ([w : (& x (Wrap p))]) : (RefPair p)
        w.pair)]
    [p3 (read-pair (& w2))]
    (+ (deref p1.r) (+ p1.x (+ p2.x p3.x)))))