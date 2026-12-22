;; A selected-import `length` shadows the builtin on a string receiver (#12380).
(import c406_length_shadow_string_dep.length)

(define (main) : i64
  (length "abc"))