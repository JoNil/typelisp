;; A wide closure call in a function that then calls itself: its slots must
;; survive the call at every level of recursion (#11719).
(import stdlib.io)

(defstruct Pair
  (x i64)
  (y i64))

(define (note [k : i64])
  (:cold) : i64
  (io.print "{}\n" k)
  k)

(define (callee
  [_a0 : Pair]
  [_a1 : Pair]
  [_a2 : Pair]
  [_a3 : Pair]
  [_a4 : Pair]
  [_a5 : Pair]
  [_a6 : i64]
  [_a7 : Pair]
  [a8 : Pair]
  [_a9 : Pair])
  (:cold) : Pair
  a8)

(define (caller
  [g : (-> Pair Pair Pair Pair Pair Pair i64 Pair Pair Pair Pair)]
  [n : i64]
  [p0 : Pair]
  [p1 : Pair]
  [_k : i64]
  [l : i64]
  [m : i64])
  (:cold) : i64
  (let
    [v0 : Pair
      (g p1 p0 p0 (Pair p0.y p0.x) p1 p1 m (Pair 86 27) (Pair 146 186) p1)]
    (note v0.x)
    (note v0.y)
    (note p0.x)
    (note p0.y)
    (note m)
    (note l)
    (if (<= n 0)
      5
      (caller g (- n 1) p1 v0 v0.y 410 v0.y))))

(define (main) : i64
  (note (caller callee 2 (Pair 150 350) (Pair 372 85) 260 154 257))
  0)