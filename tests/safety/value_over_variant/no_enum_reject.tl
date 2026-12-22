;; No enum is named `Values`, so `Values.C` stays the module's global, though
;; another enum has a variant `C`.
(import clash)
(import clash_value as Values)

(define (main) : i64
  (let
    [token Values.C]
    (clash.cleanup-token token)
    0))