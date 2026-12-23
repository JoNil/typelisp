;; Only stdlib source may write the step of an owned loop (#12640).
(defstruct Token
  (:cleanup drop-token)
  (value i64))

(define (main) : i64
  (let
    [src : (Array Token 1) (array (Token 1))]
    [idx : i64 0]
    (__tl_for-owned-step src idx x true (drop-token x))
    0))
