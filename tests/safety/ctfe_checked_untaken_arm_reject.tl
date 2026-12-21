;; An ill-typed untaken arm of a comptime body is rejected like its runtime
;; twin (#12322).
(define (main) : i64
  (let
    [n : f32
      (comptime
        (if true
          (ann 42.0 : f32)
          (ann 2.0 : f64)))]
    (cast n : i64)))