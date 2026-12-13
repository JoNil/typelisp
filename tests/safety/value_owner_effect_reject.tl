;; The unqualified `clear` assigns the borrowed global; the qualified one does not.
(import value_owner_decoy)
(import value_owner_store.*)
(import stdlib.string)

(define (main) : i64
  (value_owner_decoy.clear)
  (match (& current)
    [(Text s)
      (clear)
      (string.string-length s)]
    [Vacant 0]))