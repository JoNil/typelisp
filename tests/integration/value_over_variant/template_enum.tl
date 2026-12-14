;; Here `Op.C` is the imported value, and only a pattern or another module's
;; `template_enum.Op.C` is the variant.
(import template_value as Op)

(defenum Op
  (A i64)
  (C))

(define (score [o : Op]) : i64
  (match o
    [(Op.A n) n]
    [(Op.C) 5]))

(define (value) : i64
  Op.C)