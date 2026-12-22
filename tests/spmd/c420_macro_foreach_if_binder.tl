;; A macro masked foreach index must not read a caller parameter of the same
;; name (#11708). Exit 42.
(defmacro (map-offset [out : Expr] [offset : Expr]) : Expr
  `(foreach
    ([i : i64 0 8])
    (if (< i 5)
      (set! (array-ref ,out i) (+ i ,offset))
      (set! (array-ref ,out i) 0))))

(define (shift [out : (&mut out (__tl_dyn-array i64))] [i : i64]) : unit
  (map-offset out i))

(define (main) : i64
  (let
    [out : (__tl_dyn-array i64) (__tl_make-array i64 8)]
    (shift (&mut out) 41)
    (array-ref out 1)))