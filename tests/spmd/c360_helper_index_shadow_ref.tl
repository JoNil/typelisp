;; Inside an SPMD helper with index param `x`, a `let` binder shadowing `x`
;; must not be lowered as the unshadowed index param in `array-ref` (#12036).
(import stdlib.iterator)

(define (helper-ref [xs : (& xs (__tl_dyn-array i64))] [x : i64]) : i64
  (let
    [pad : i64 (+ 1 (+ 2 (+ 3 (+ 4 (+ 5 (+ 6 (+ 7 (+ 8 (+ 9 10)))))))))]
    [x : i64 (+ x 3)]
    (- (+ (array-ref xs x) pad) pad)))

(define (fill
  [xs : (& xs (__tl_dyn-array i64))]
  [out : (&mut out (__tl_dyn-array i64))]) : unit
  (foreach ([i : i64 0 8]) (set! (array-ref out i) (helper-ref xs i))))

(define (main) : i64
  (let
    [xs : (__tl_dyn-array i64) (__tl_make-array i64 16)]
    [out : (__tl_dyn-array i64) (__tl_make-array i64 8)]
    (for [k (iterator.range 0 16)]
      (set! (array-ref xs k) (+ 100 k)))
    (fill (& xs) (&mut out))
    (if (and
      (= (array-ref out 0) 103)
      (= (array-ref out 3) 106)
      (= (array-ref out 7) 110))
      42
      1)))