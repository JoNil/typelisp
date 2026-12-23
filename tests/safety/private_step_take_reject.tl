;; Only stdlib source may take an element by a liveness bitmap (#12562).
(define (main) : i64
  (let
    [items : (__tl_dyn-array String) (__tl_make-array String 1)]
    [live : (__tl_dyn-array bool) (__tl_make-array bool 1)]
    (unsafe
      (__tl_array-take! items live 0))
    0))
