;; The checker's former default-boundary marker as a name made a call to this
;; `length` typecheck as the builtin, so `r` read the ended arena `t` (#12591).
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
          [__tl_default_boundary : i64 0]
          (in-arena a (length n))))]
    (with-arena
      s
      (let
        [m : (Box i64) (box 55)]
        (deref r)))))