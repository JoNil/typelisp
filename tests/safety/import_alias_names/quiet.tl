;; The names of `writer`, with no effect.
(define (f) : i64
  0)

(define (lane [i : i64]) : i64
  i)

(defstruct Tok
  (:cleanup close)
  (n i64 (:cleanup fin)))

(define (fin [_n : i64]) : unit
  unit)

(define (make) : Tok
  (Tok 1))