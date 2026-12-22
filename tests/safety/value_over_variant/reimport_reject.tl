;; `Values` only imports the global `C`, so it does not reach it, and no enum is
;; named `Values`.
(import clash)
(import reimport as Values)

(define (main) : i64
  (let
    [token Values.C]
    (clash.cleanup-token token)
    (Values.zero)))