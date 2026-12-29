;; An enum payload :cleanup hook cannot name an unsafe extern from its own
;; module family (#12885).
(import family_root.child_enum_extern as _child)

(define (main) : i64
  0)