;; Renamed direct item imports of a payload and a nullary variant are expression
;; constructors (#11711, #11981); an unrelated module's same-spelled variants
;; must not change which enum they build.
(import c382_variant_decoy.*)
(import c382_variant_defs.Mk as make-p)
(import c382_variant_defs.payload-value)
(import c382_variant_defs.Neither as absent)
(import c382_variant_defs.nullary-value)

(define (main) : i64
  (cond
    [(!= (payload-value (make-p 35)) 35) 1]
    [(!= (nullary-value absent) 7) 2]
    ;; The expected argument types also disambiguate the original spellings
    ;; even though the wildcard import supplies different variants.
    [(!= (payload-value (Mk 35)) 35) 3]
    [(!= (nullary-value Neither) 7) 4]
    [else 42]))