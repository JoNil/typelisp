;; Regression (#10935): out-of-range slice-view reports file:line:col and bounds info.
(import stdlib.io)
(import stdlib.string)

(define (echo [v : (& (Slice i64))]) : i64
  (array-length v))

(define g-len : i64
  0)
(define g-start : i64
  0)

(define (main) : i64
  (let
    [arr : (Array i64 7) (array 1 2 3 4 5 6 7)]
    [mode : i64 (string.>int (io.arg 1))]
    (set! g-len 9)
    (set! g-start 9)
    (cond
      [(= mode 0) (+ 42 (echo (slice-view arr 7 0)))]
      [(= mode 1) (echo (slice-view arr 1 g-len))]
      [(= mode 2) (echo (slice-view arr g-start 1))]
      [else (echo (slice-view arr (- 0 1) 2))])))