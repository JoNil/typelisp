;; The bare `(replace! x 5)` would be the built-in.
(import reserved_form_name_lib.replace!)

(define (main) : i64
  (let
    [x : i64 1]
    (replace! x 5)))