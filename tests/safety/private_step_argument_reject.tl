;; An operand of a stdlib macro stays user source inside the expansion.
(define (main) : i64
  (let
    [items : (__tl_dyn-array String) (__tl_make-array String 1)]
    [live : (__tl_dyn-array bool) (__tl_make-array bool 1)]
    (for [_i (array 1)]
      (when true (__tl_array-take! items live 0)))
    0))
