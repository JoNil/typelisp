;; Control for hidden_marker_default_boundary_length_local_reject.tl with an
;; ordinary local name (#12591).
(import stdlib.arena)

(define (length [b : (Box i64)]) : (Box i64)
  b)

(define (main) : i64
  (let
    [a (arena.make)]
    [r
      (with-arena
        t
        (let
          [n : (Box i64) (box 77)]
          [plain : i64 0]
          (in-arena a (length n))))]
    (with-arena
      s
      (let
        [m : (Box i64) (box 55)]
        (deref r)))))