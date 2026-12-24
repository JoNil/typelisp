(import stdlib.io)

(define len : i64
  4)
(define xs : (Array i64 8)
  (make-array i64 8))

(define (f [n : i64]) : i64
  (let
    [i : i64 0]
    [s : i64 0]
    (while (< i len)
      (set! s (+ s (+ 1 (array-ref xs i))))
      (when (= i n) (set! len 3))
      (+= i 1))
    s))

(define (main) : i64
  (begin
    (io.println "{}" (f (io.arg-count)))
    0))