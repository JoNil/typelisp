;; A local named like the checker's former active-region marker crashed the
;; checker once an allocation read the region (#12591).
(define (main) : i64
  (let
    [k : i64 2]
    [f : (Box i64) (box 1)]
    (with-arena
      a
      (let
        [__tl_active_region : i64 0]
        (set! f (box k))
        unit))
    (deref f)))