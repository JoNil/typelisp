(import stdlib.io)
(import stdlib.string)

;; The first read precedes the loop test, even when the requested count is zero.
(define (sum-first [items : (& (Slice i64))] [n : i64]) : i64
  (let
    [i : i64 0]
    [sum : i64 0]
    (while true
      (set! sum (+ sum (array-ref items i)))
      (+= i 1)
      (when (>= i n) (break)))
    sum))

(define (sum-prefix [items : (& (Slice i64))] [n : i64]) : i64
  (let
    [i : i64 0]
    [sum : i64 0]
    (while (< i n)
      (set! sum (+ sum (array-ref items i)))
      (+= i 1))
    sum))

(define (main) : i64
  (let
    [items : (Array i64 3) (array 7 11 24)]
    [len (string.>int (io.arg 1))]
    [n (string.>int (io.arg 2))]
    [view (slice-view items 0 len)]
    [result
      (if (= (io.arg-count) 4)
        (sum-first view n)
        (sum-prefix view n))]
    (io.println "{}" result)
    42))