;; A `for` binder over an owned array named like a template shadows it.
(define (g [comptime n : i64]) : i64
  n)

(define (main) : i64
  (let
    [fs : (Array (-> i64 i64) 1)
      (array
        (lambda ([x : i64]) : i64
          (+ x 40)))]
    [acc : i64 0]
    (for [g fs]
      (set! acc (g 2)))
    acc))