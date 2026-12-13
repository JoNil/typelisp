;; A constant quotient stored right after the division, where the dividend dies
;; at the division but a copy of it, in the same register, is still needed
;; (#11720). The division left the quotient in that register for the store.
(import stdlib.io)

(defstruct Pair
  (x i64)
  (y i64))

(define (one [k : i64])
  (:cold) : i64
  (+ k 1))

(define (power-literal [q : i64]) : Pair
  (let
    [v : i64 (one q)]
    [_a : (Array i64 7) (array 5 255 (/ v 8) (/ 31 1) 5 (/ v 4) 3)]
    (Pair v 4096)))

(define (power [out : (&mut out (Array i64 4))] [q : i64]) : Pair
  (let
    [v : i64 (one q)]
    (set! (array-ref out 0) (/ v 8))
    (set! (array-ref out 1) (/ v 4))
    (Pair v 4096)))

(define (magic [out : (&mut out (Array i64 4))] [q : i64]) : Pair
  (let
    [v : i64 (one q)]
    (set! (array-ref out 0) (/ v 10))
    (set! (array-ref out 1) (/ v 7))
    (Pair v 4096)))

(define (negative [out : (&mut out (Array i64 4))] [q : i64]) : Pair
  (let
    [v : i64 (one q)]
    (set! (array-ref out 0) (/ v -8))
    (set! (array-ref out 1) (/ v -10))
    (Pair v 4096)))

(define (remainder [out : (&mut out (Array i64 4))] [q : i64]) : Pair
  (let
    [v : i64 (one q)]
    (set! (array-ref out 0) (% v 8))
    (set! (array-ref out 1) (% v 7))
    (Pair v 4096)))

(define (failed-checks [n : i64]) : i64
  (let
    [out : (Array i64 4) (make-array i64 4)]
    [bad : i64 0]
    (let
      [p : Pair (power-literal n)]
      (unless (and (= p.x 62) (= p.y 4096)) (+= bad 1)))
    (let
      [p : Pair (power (&mut out) n)]
      (unless
        (and
          (= p.x 62)
          (= p.y 4096)
          (= (array-ref out 0) 7)
          (= (array-ref out 1) 15))
        (+= bad 2)))
    (let
      [p : Pair (magic (&mut out) n)]
      (unless
        (and
          (= p.x 62)
          (= p.y 4096)
          (= (array-ref out 0) 6)
          (= (array-ref out 1) 8))
        (+= bad 4)))
    (let
      [p : Pair (negative (&mut out) n)]
      (unless
        (and
          (= p.x 62)
          (= p.y 4096)
          (= (array-ref out 0) -7)
          (= (array-ref out 1) -6))
        (+= bad 8)))
    (let
      [p : Pair (remainder (&mut out) n)]
      (unless
        (and
          (= p.x 62)
          (= p.y 4096)
          (= (array-ref out 0) 6)
          (= (array-ref out 1) 6))
        (+= bad 16)))
    bad))

(define (main) : i64
  ;; 61 when run without arguments, out of the constant folder's reach.
  (let
    [bad : i64 (failed-checks (+ 60 (io.arg-count)))]
    (if (= bad 0)
      42
      bad)))