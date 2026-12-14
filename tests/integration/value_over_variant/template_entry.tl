;; A template's `Op.C` is the value in an expression and the variant in a
;; pattern, also under a local named like the alias.
(import template)
(import template_enum)

;; lint-allow: local-name-case -- shadows the alias
(define (run [Op : i64]) : i64
  (let
    [plain template_enum.Op.C]
    (cond
      [(!= (template_enum.score (template.variant)) 5) 1]
      [(!= (template_enum.score plain) 5) 2]
      [(!= (template.borrowed-value) 21) 3]
      [(!= (template.pattern (template.own-variant)) 21) 4]
      [(!= (template_enum.value) 21) 5]
      [else Op])))

(define (main) : i64
  (run 42))