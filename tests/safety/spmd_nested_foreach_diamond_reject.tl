;; #8505: diamond call DAG reaching a leaf with foreach must be rejected.
(define (leaf [out : (&mut (Slice i64))] [n : i64]) : unit
  (foreach ([j : i64 0 n]) (set! (array-ref out j) j)))

(define (left [out : (&mut (Slice i64))] [n : i64]) : unit
  (leaf out n))

(define (right [out : (&mut (Slice i64))] [n : i64]) : unit
  (leaf out n))

(define (top [out : (&mut (Slice i64))] [n : i64]) : unit
  (left out n)
  (right out n))

(define (main) : i64
  (let
    [out : (Array i64 4) (make-array i64 4)]
    (foreach ([i : i64 0 4]) (top (&mut out) 4))
    0))