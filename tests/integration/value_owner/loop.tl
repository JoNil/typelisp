(import sibling)

(define (lane [x : i64]) : i64
  (+ x 41))

(define (shift [x : i64]) : i64
  (* x 97))

(define (run) : i64
  (let
    [out : (__tl_dyn-array i64) (__tl_make-array i64 8)]
    (foreach ([i : i64 0 8]) (set! (array-ref out i) (lane i)))
    (array-ref out 1)))

(define (run-nested) : i64
  (let
    [out : (__tl_dyn-array i64) (__tl_make-array i64 8)]
    (foreach ([i : i64 0 8]) (set! (array-ref out i) (sibling.nested i)))
    (+ (array-ref out 1) (- (shift 1) 97))))