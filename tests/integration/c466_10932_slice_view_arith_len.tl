(define (echo [v : (& (Slice i64))]) : i64
  (array-length v))

(define (main) : i64
  (let
    [n : i64 1]
    [arr : (Array i64 7) (array 1 2 3 4 5 6 7)]
    (echo (slice-view arr 0 (+ (- 7 2) n)))))