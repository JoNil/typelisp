(import c382_variant_safety_defs.Mk as make-p)

(define (main) : i64
  (let
    [f make-p]
    (match (f 42)
      [(Mk n) n]
      [_ 0])))