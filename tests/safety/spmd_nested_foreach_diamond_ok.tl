;; #8505: diamond call DAG of clean uniform-arg helpers called from foreach
;; must terminate cleanly via the visited set and run.
(define (leaf [x : i64]) : i64
  (+ x 1))

(define (left [x : i64]) : i64
  (+ (leaf x) (leaf (+ x 1))))

(define (right [x : i64]) : i64
  (+ (leaf (+ x 2)) (leaf (+ x 3))))

(define (top [x : i64]) : i64
  (+ (left x) (right x)))

(define (main) : i64
  (let
    [out : (Array i64 4) (make-array i64 4)]
    (foreach ([i : i64 0 4]) (set! (array-ref out i) (+ (top 8) i)))
    ;; top(8) = (9 + 10) + (11 + 12) = 42; out[0] = 42.
    (array-ref out 0)))