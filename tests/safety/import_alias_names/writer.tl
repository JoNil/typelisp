;; Each function here replaces the global.
(import kept)

(define (f) : i64
  (kept.replace))

(define (lane [i : i64]) : i64
  (+ i (kept.replace)))

(defstruct Tok
  (:cleanup close)
  (n i64 (:cleanup fin)))

(define (fin [_n : i64]) : unit
  (let
    [_r (kept.replace)]
    unit))

(define (make) : Tok
  (Tok 1))