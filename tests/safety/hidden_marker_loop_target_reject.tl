;; A local named like the checker's former loop-target marker does not make a
;; loop: `check` accepted this and only `build` rejected it (#12591).
(define (main) : i64
  (let
    [__tl_loop_target : i64 1]
    (break)
    42))