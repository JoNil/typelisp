;; Operands that count their runs and keep the last value they saw.
(define runs : i64
  0)
(define last : i64
  0)

(define (note! [n : i64]) : unit
  (set! runs (+ runs 1))
  (set! last n))

(define (i64-operand [n : i64]) : i64
  (note! n)
  n)

(define (string-operand [n : i64]) : String
  (note! n)
  "operand")

(define (unit-operand [n : i64]) : unit
  (note! n))

(define (wrong? [result : i64] [want : i64] [want-runs : i64] [want-last : i64]) : bool
  (let
    [right : bool (and (= result want) (= runs want-runs) (= last want-last))]
    (set! runs 0)
    (set! last 0)
    (not right)))