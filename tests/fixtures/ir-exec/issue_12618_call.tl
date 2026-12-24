(import stdlib.io)

(define len : i64
  4)
(define xs : (Array i64 8)
  (make-array i64 8))

;; The write is in a called function, kept out of line.
(define (shrink [i : i64])
  (:cold) : unit
  (when (= i 1) (set! len 3)))

(define (f [n : i64]) : i64
  (let
    [i : i64 0]
    [s : i64 0]
    (while (< i len)
      (set! s (+ s (+ 1 (array-ref xs i))))
      (when (= i n) (shrink i))
      (+= i 1))
    s))

(define (main) : i64
  (begin
    (io.println "{}" (f (io.arg-count)))
    0))