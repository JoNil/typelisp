;; Same-spelled variants in an unrelated module; their tags differ from
;; c382_variant_defs so building the wrong owner changes the fixture result.
(defenum DecoyPayload
  (Spare)
  (Mk i64)
  (No))

(defenum DecoyNullary
  (Neither)
  (On))