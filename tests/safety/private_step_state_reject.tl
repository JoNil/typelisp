;; Only stdlib source may write the state of an owned loop (#12640).
(defstruct Token
  (:cleanup drop-token)
  (value i64))

(define (main) : i64
  (let
    [items : (Array Token 1) (array (Token 1))]
    (__tl_for-owned-state
      src
      idx
      items
      (for [i (array 1)]
        unit))
    0))