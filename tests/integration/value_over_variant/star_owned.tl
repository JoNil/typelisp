;; Declarations spelled like the variants of `star_enums.Owned`.
(import star_enums as enums)

;; lint-allow: global-name-case -- spells a variant
(define D : enums.Owned
  (enums.Owned.U 7))

;; lint-allow: function-name-case -- spells a variant
(define (U [n : i64]) : enums.Owned
  (enums.Owned.U (+ n 30)))