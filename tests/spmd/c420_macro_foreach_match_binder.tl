;; A macro masked foreach index in a match must not read the caller parameter
;; of the same name (#11708). Exit 81.
(defmacro (mo [out : Expr] [offset : Expr]) : Expr
  `(foreach
    ([i : i64 0 8])
    (match i
      [1 (set! (array-ref ,out i) (+ i ,offset))]
      [_ (set! (array-ref ,out i) (* i ,offset))])))

(define (shift [out : (&mut (Slice i64))] [i : i64]) : unit
  (mo out i))

(define (main) : i64
  (let
    [out (make-array i64 8)]
    (shift (&mut out) 20)
    (+ (array-ref out 1) (array-ref out 3))))