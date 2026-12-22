(import stdlib.io)
(import stdlib.string)

;; A signed remainder before the loop and an unsigned one in it
;; differ for a negative operand, so the first says nothing about the mask the
;; loop indexes with (#12434).
(define (sum
  [xs : (&mut (__tl_dyn-array i64))]
  [m : i64]
  [trips : i64]
  [hash : i64]) : i64
  (let
    [before : i64 (% m 100)]
    [cap : i64 m]
    [total : i64 (array-ref xs (bit-and before 3))]
    [c : i64 hash]
    [i : i64 0]
    (while true
      (let
        [mask : i64 (cast (% (cast cap : u64) (cast 100 : u64)) : i64)]
        (+= total (array-ref xs (bit-and c mask)))
        (set! c (+ (* c 5) 3))
        (+= i 1)
        (when (>= i trips) (set! cap (+ cap 9)) (break))))
    (+ total (+ cap before))))

(define (fill
  [xs : (&mut (__tl_dyn-array i64))]
  [m : i64]
  [trips : i64]
  [hash : i64]) : i64
  (let
    [before : i64 (% m 100)]
    [cap : i64 m]
    [total : i64 (array-ref xs (bit-and before 3))]
    [c : i64 hash]
    [i : i64 0]
    (while true
      (let
        [mask : i64 (cast (% (cast cap : u64) (cast 100 : u64)) : i64)]
        (set! (array-ref xs (bit-and c mask)) 77)
        (set! c (+ (* c 5) 3))
        (+= i 1)
        (when (>= i trips) (set! cap (+ cap 9)) (break))))
    (+ total (+ cap before))))

(define (run [write? : bool] [m : i64]) : i64
  (let
    [xs : (__tl_dyn-array i64) (__tl_make-array i64 8)]
    [walk
      (if write?
        fill
        sum)]
    (io.println "{}" (walk (&mut xs) m 6 41))
    42))

;; Arguments: r or w to read or write, and the operand.
(define (main) : i64
  (if (= (io.arg-count) 3)
    (run (string.eq (io.arg 1) "w") (string.>int (io.arg 2)))
    (run false -100)))