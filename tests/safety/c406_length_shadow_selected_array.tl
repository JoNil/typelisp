;; A selected-import `length` shadows the builtin on an array receiver (#12380).
(import c406_length_shadow_array_dep.length)

(define (main) : i64
  (let
    [values : (Array i64 3) (array 1 2 3)]
    (length values)))