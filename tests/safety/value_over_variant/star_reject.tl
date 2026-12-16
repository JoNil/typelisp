(import clash)
(import clash_value.*)

(define (one) : unit
  (let
    [token C]
    (clash.cleanup-token token)))

(define (main) : i64
  (one)
  (one)
  clash.total)