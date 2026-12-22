;; hidden_marker_active_region_reject.tl with a local whose type is named like
;; the outer region, which must not make the allocation an outer one (#12591).
(defstruct a
  (x i64))

(define (main) : i64
  (with-arena
    a
    (let
      [k : i64 2]
      [f : (Box i64) (box 1)]
      (with-arena
        b
        (let
          [__tl_active_region : a (a 0)]
          (set! f (box (+ k 40)))
          unit))
      (deref f))))