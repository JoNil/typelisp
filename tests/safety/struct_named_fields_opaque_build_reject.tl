;; Building a foreign opaque struct by field name is refused before its field
;; names are looked at (#6999).
(import opaque_dep)

(define (forge) : opaque_dep.Connection
  (opaque_dep.Connection [no-such-field 1]))

(define (main) : i64
  0)