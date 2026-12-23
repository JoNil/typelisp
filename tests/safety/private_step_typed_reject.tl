;; Only stdlib source may write the typed step of an owned loop (#12640).
(defstruct Token
  (:cleanup drop-token)
  (value i64))

(define (main) : i64
  (let
    [src : (Array Token 1) (array (Token 1))]
    [idx : i64 0]
    (__tl_for-owned-step-typed src idx x Token true (drop-token x))
    0))
