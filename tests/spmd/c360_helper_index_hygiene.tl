;; Inside an SPMD helper with index param `x`, a hygienic macro introducing its
;; own `let [x ...]` must not shadow the caller's index param `x` (#12036).
(import stdlib.iterator)

(defmacro (with-local-x [body : Expr]) : Expr
  `(let
    [x : i64 99]
    (+ ,body (- x 99))))

(define (helper-hygiene [xs : (& xs (__tl_dyn-array i64))] [x : i64]) : i64
  (let
    [pad : i64 (+ 1 (+ 2 (+ 3 (+ 4 (+ 5 (+ 6 (+ 7 (+ 8 (+ 9 10)))))))))]
    (- (+ (with-local-x (array-ref xs x)) pad) pad)))

(define (fill
  [xs : (& xs (__tl_dyn-array i64))]
  [out : (&mut out (__tl_dyn-array i64))]) : unit
  (foreach ([i : i64 0 8]) (set! (array-ref out i) (helper-hygiene xs i))))

(define (main) : i64
  (let
    [xs : (__tl_dyn-array i64) (__tl_make-array i64 8)]
    [out : (__tl_dyn-array i64) (__tl_make-array i64 8)]
    (for [k (iterator.range 0 8)]
      (set! (array-ref xs k) (+ 10 k)))
    (fill (& xs) (&mut out))
    (if (and
      (= (array-ref out 0) 10)
      (= (array-ref out 3) 13)
      (= (array-ref out 7) 17))
      42
      1)))