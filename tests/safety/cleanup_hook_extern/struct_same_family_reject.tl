;; A struct field :cleanup hook cannot name an unsafe extern from its own
;; module family (#12885).
(import family_root.child_extern as _child)

(define (main) : i64
  0)