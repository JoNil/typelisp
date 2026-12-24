;; The index grows a boxed dynamic array. It would be right, but what the box
;; holds is held; `let_first_ok` has the rewrite.
(define (grow! [v : (&mut (__tl_dyn-array i64))]) : i64
  (__tl_array-push! v 5)
  (__tl_array-push! v 5)
  (__tl_array-push! v 5)
  0)

(define (main) : i64
  (let
    [b : (Box (__tl_dyn-array i64)) (box (__tl_make-array i64 1))]
    (let
      [x (&mut (array-ref (deref b) (grow! (&mut (deref b)))))]
      (set! (deref x) 9))
    (array-ref (deref b) 0)))