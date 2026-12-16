(import nest)

;; lint-allow: global-name-case -- spells a variant
(define D : nest.Mark
  (nest.Mark.U 7))

(define (own) : i64
  (let
    [d D]
    (nest.mark-score (& d))))