;; Declarations spelled like the variants of `star_enums.Plain`.
(import star_enums as enums)

;; lint-allow: global-name-case -- spells a variant
(define C : enums.Plain
  (enums.Plain.T 5))

;; lint-allow: function-name-case -- spells a variant
(define (T [n : i64]) : enums.Plain
  (enums.Plain.T (+ n 20)))