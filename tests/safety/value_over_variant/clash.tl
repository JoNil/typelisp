(define total : i64
  0)

(define (record [n : i64]) : unit
  (set! total (+ total n)))

(defenum Token
  (:cleanup cleanup-token)
  (C)
  (Some i64 (:cleanup record)))

(define (score [t : (& _ Token)]) : i64
  (match t
    [(C) 99]
    [(Some n) n]))