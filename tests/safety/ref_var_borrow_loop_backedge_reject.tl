;; #12657: reassigning a reference variable in a loop while (& r) is live across the back edge must be E0207.
(defstruct M
  (a i64)
  (p (Box i64)))

(defstruct G
  (m M)
  (o M))

(define (rm [m : (& M)]) : i64
  m.a)

(define (f [c : bool]) : i64
  (let
    [g (G (M 1 (box 1)) (M 2 (box 2)))]
    [r
      (if c
        (& g.m)
        (& g.o))]
    [rr (& g.m)]
    [acc : i64 0]
    [i : i64 0]
    (while (< i 2)
      (begin
        (when (> i 0) (set! acc (+ acc (rm (deref rr)))))
        (set! rr (& r))
        (set! r (& g.o))
        (set! i (+ i 1))))
    acc))

(define (main) : i64
  (f true))