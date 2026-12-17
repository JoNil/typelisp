;; Inside an SPMD helper with index param `x`, a `let` binder shadowing `x`
;; must not be lowered as the unshadowed index param in `%` (#12036).
(define (helper-mod [x : i64]) : i64
  (if (< (+ x (+ 1 (+ 2 (+ 3 (+ 4 (+ 5 (+ 6 (+ 7 8)))))))) 0)
    0
    (let
      [x : i64 (* x 3)]
      (% x 4))))

(define (main) : i64
  (let
    [out : (__tl_dyn-array i64) (__tl_make-array i64 8)]
    (foreach ([i : i64 0 8]) (set! (array-ref out i) (helper-mod i)))
    (if (and
      (= (array-ref out 0) 0)
      (= (array-ref out 1) 3)
      (= (array-ref out 2) 2)
      (= (array-ref out 3) 1)
      (= (array-ref out 5) 3)
      (= (array-ref out 7) 1))
      42
      1)))