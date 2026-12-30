;; Naming the fields of a foreign opaque struct in a pattern reads its
;; representation, like a positional pattern (#6999).
(import opaque_dep)

(define (peek [c : (& a opaque_dep.Connection)]) : i64
  (match c
    [(opaque_dep.Connection [no-such-field] & _) no-such-field]))

(define (main) : i64
  0)