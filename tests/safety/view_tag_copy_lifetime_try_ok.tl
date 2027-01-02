;; #13417: owned Copy structs carrying lifetime parameters work with `try`
;; propagation without spurious view-tag escapes.
(defstruct RefPair
  (:lifetimes p)
  (r (& p i64))
  (x i64))

(defstruct Wrap
  (:lifetimes p)
  (pair (RefPair p)))

(defenum PairRes
  (:lifetimes p)
  (Ok i64)
  (Err (RefPair p)))

(define (pick-pair [a : (& x (Wrap p))] [b : (& y (Wrap p))] [c : i64]) : (RefPair
    p)
  (begin
    (when (= c 1) (return a.pair))
    (if (= c 2)
      a.pair
      b.pair)))

(define (step [a : (& x (Wrap p))] [b : (& y (Wrap p))] [c : i64]) : (PairRes p)
  (if (= c 1)
    (PairRes.Err (pick-pair a b c))
    (PairRes.Ok 7)))

(define (run-try [a : (& x (Wrap p))] [b : (& y (Wrap p))] [c : i64]) : (PairRes
    p)
  (let
    [n : i64 (try (step a b c))]
    (PairRes.Ok (+ n 1))))

(define (main) : i64
  (let
    [v : i64 40]
    [w1 (Wrap (RefPair (& v) 2))]
    [w2 (Wrap (RefPair (& v) 9))]
    (match (run-try (& w1) (& w2) 1)
      [(PairRes.Ok n) n]
      [(PairRes.Err rp) (+ (deref rp.r) rp.x)])))