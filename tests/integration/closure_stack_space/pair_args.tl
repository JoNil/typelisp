;; Eleven closure arguments, mostly pairs: the stack-passed ones must stay below
;; the caller's own slots, which still hold `p0`, `p1` and `p2` (#11719).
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
  [a6 : i64]
  [_a7 : Pair]
  [_a8 : Pair]
  [a9 : i64]
  [_a10 : Pair])
  (:cold) : Pair
  (Pair a6 a9))

(define (caller
  [g : (-> Pair Pair Pair Pair Pair Pair i64 Pair Pair i64 Pair Pair)]
  [p0 : Pair]
  [p1 : i64]
  [p2 : i64])
  (:cold) : i64
  (let
    [v0 : Pair p0]
    [v1 : Pair (g v0 p0 v0 p0 p0 (Pair p2 v0.y) p1 p0 p0 p2 v0)]
    (note p2)
    (note p0.y)
    (note v0.x)
    (note v1.x)
    p1))

(define (main) : i64
  (note (caller callee (Pair 119 490) 196 13))
  0)