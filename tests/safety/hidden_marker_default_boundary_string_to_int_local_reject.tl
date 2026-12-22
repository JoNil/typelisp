;; hidden_marker_default_boundary_length_local_reject.tl for
;; `__tl_string_to_int` (#12591).
(import stdlib.arena)

(define (__tl_string_to_int [b : (Box i64)]) : (Box i64)
  b)

(define (main) : i64
  (let
    [a (arena.make)]
    [r
      (with-arena
        t
        (let
          [n : (Box i64) (box 77)]
          [__tl_default_boundary : i64 0]
          (in-arena a (__tl_string_to_int n))))]
    (with-arena
      s
      (let
        [m : (Box i64) (box 55)]
        (deref r)))))