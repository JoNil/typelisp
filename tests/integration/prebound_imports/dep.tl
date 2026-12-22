(import defs.xgetbv)
(import defs.choose as cpuid)

(define fetch : (-> String i64)
  xgetbv)

(define (answer) : i64
  (let
    [direct (+ (xgetbv "direct") (cpuid true))]
    [pick : (-> bool i64) cpuid]
    [xgetbv : (-> bool i64) pick]
    (+ direct (fetch "value") (xgetbv true))))