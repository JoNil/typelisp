;; A selected-import `length` shadows the builtin on a slice receiver (#12380).
(import c406_length_shadow_slice_dep.length)

(define (main) : i64
  (let
    [values : (Array i64 3) (array 1 2 3)]
    (length (slice-view values 0 2))))