(import nest as base)

;; lint-allow: global-name-case -- spells a variant
(define C : base.Grade
  (base.Grade.T 5))

;; lint-allow: function-name-case -- spells a variant
(define (T [n : i64]) : base.Grade
  (base.Grade.T (+ n 20)))