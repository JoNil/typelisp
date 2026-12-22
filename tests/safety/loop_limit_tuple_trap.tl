(import stdlib.io)
(import stdlib.string)

;; A loop limit can be negative, and then so can the indices below it (#12432).
;; The loop tests its limit at the bottom, so its first index is always read.
;; The limit is the second word of the tuple, where an array keeps its length.
(define (sum
  [xs : (&mut (__tl_dyn-array i64))]
  [range : (& (Tuple i64 i64))]
  [start : i64]) : i64
  (let
    [i : i64 start]
    [go : bool true]
    [total : i64 0]
    (while go
      (+= total (array-ref xs i))
      (+= i 1)
      (set! go (< i (tuple-ref range 1))))
    total))

(define (fill
  [xs : (&mut (__tl_dyn-array i64))]
  [range : (& (Tuple i64 i64))]
  [start : i64]) : i64
  (let
    [i : i64 start]
    [go : bool true]
    [hi : i64 (tuple-ref range 1)]
    (while go
      (set! (array-ref xs i) 7)
      (+= i 1)
      (set! go (< i hi)))
    i))

;; Reads or writes from `start` up to `limit`. Choosing the loop here keeps it
;; out of line, so it has to load the limit.
(define (run [write? : bool] [start : i64] [limit : i64]) : i64
  (let
    [xs : (__tl_dyn-array i64) (__tl_make-array i64 8)]
    [range : (Tuple i64 i64) (tuple 1 limit)]
    [walk
      (if write?
        fill
        sum)]
    (io.println "{}" (walk (&mut xs) (& range) start))
    42))

;; Arguments: r or w to read or write, the first index and the limit.
(define (main) : i64
  (if (= (io.arg-count) 4)
    (run
      (string.eq (io.arg 1) "w")
      (string.>int (io.arg 2))
      (string.>int (io.arg 3)))
    (run false -2 -1)))