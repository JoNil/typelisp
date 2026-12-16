;; Templates that spell the variant, the value, and the variant in a pattern.
(import template_enum)
(import template_value as Op)

(defenum Op
  (A i64)
  (C))

(defmacro (variant) : Expr
  `template_enum.Op.C)

(defmacro (borrowed-value) : Expr
  `(deref (& Op.C)))

(defmacro (pattern [e : Expr]) : Expr
  `(match ,e
    [(Op.C) Op.C]
    [(Op.A n) n]))

(define (own-variant) : Op
  C)