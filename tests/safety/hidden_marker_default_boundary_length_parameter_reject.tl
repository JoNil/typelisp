;; hidden_marker_default_boundary_length_local_reject.tl with the name as a
;; parameter (#12591).
(import stdlib.arena)

(define (length [b : (Box i64)]) : (Box i64)
  b)

(define (go [a : arena.Arena] [__tl_default_boundary : i64]) : i64
  (let
    [r
      (with-arena
        t
        (let
          [n : (Box i64) (box 77)]
          (in-arena a (length n))))]
    (with-arena
      s
      (let
        [m : (Box i64) (box 55)]
        (deref r)))))

(define (main) : i64
  (let
    [a (arena.make)]
    (go a 0)))