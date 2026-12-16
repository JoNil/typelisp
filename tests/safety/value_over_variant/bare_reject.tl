(import clash)

;; lint-allow: global-name-case -- spells a variant
(define C : clash.Token
  (clash.Token.Some 5))

(define (one) : unit
  (let
    [token C]
    (clash.cleanup-token token)))

(define (main) : i64
  (one)
  (one)
  clash.total)