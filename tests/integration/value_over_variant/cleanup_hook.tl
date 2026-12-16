(define total : i64
  0)

(define (record [n : i64]) : unit
  (set! total (+ total n)))

;; lint-allow: function-name-case -- spells a variant
(defenum Token
  (:cleanup C)
  (None)
  (Some i64 (:cleanup record)))

(define (sum) : i64
  total)