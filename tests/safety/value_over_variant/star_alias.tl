;; `Token.C` is the global of the module that the alias names, not the variant
;; of the enum imported with `.*`.
(import clash.*)
(import star_alias_value as Token)

(define (take) : unit
  (let
    [token Token.C]
    (cleanup-token token)))