;; `Values` only imports the global `C`. No enum is named `Values`, so it stays a
;; global, though another enum has a variant `C`.
(import clash)
(import reimport as Values)

(define (main) : i64
  (let
    [token Values.C]
    (clash.cleanup-token token)
    (Values.zero)))