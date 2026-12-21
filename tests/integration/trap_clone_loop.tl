;; Versioning removes the check on i. Unrolling must retain both the check
;; on the loaded index and the inlined division, even in later copies.
(import stdlib.io)
(import stdlib.string)

(define (divide [i : i64] [base : i64] [stop : i64]) : i64
  (/ (+ base i) (- i stop)))

(define (main) : i64
  (let
    [base (string.>int (io.arg 1))]
    [stop (string.>int (io.arg 2))]
    [index (string.>int (io.arg 3))]
    [values (make-array i64 40)]
    [table : (Array i64 4) (array 1 3 9 16)]
    [i : i64 0]
    [sum : i64 0]
    (set! (array-ref values 7) index)
    (while (< i 40)
      (+= sum (array-ref table (array-ref values i)))
      (+= sum (divide i base stop))
      (+= i 1))
    sum))