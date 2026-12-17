;; Inside an SPMD helper with index param `x`, a non-shadowing `let` binder
;; keeps `x` usable as the index param in `array-ref` and `%` (#12036).
(import stdlib.iterator)

(define (helper-ok [xs : (& xs (__tl_dyn-array i64))] [x : i64]) : i64
  (let
    [pad : i64 (+ 1 (+ 2 (+ 3 (+ 4 (+ 5 (+ 6 (+ 7 (+ 8 (+ 9 10)))))))))]
    [y : i64 (+ x 3)]
    (- (+ (+ y (+ (array-ref xs x) (% x 4))) pad) pad)))

(define (fill
  [xs : (& xs (__tl_dyn-array i64))]
  [out : (&mut out (__tl_dyn-array i64))]) : unit
  (foreach ([i : i64 0 8]) (set! (array-ref out i) (helper-ok xs i))))

(define (main) : i64
  (let
    [xs : (__tl_dyn-array i64) (__tl_make-array i64 8)]
    [out : (__tl_dyn-array i64) (__tl_make-array i64 8)]
    (for [k (iterator.range 0 8)]
      (set! (array-ref xs k) (+ 10 k)))
    (fill (& xs) (&mut out))
    (if (and
      (= (array-ref out 0) 13)
      (= (array-ref out 1) 16)
      (= (array-ref out 2) 19)
      (= (array-ref out 5) 24)
      (= (array-ref out 7) 30))
      42
      1)))