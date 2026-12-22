;; #12542: `replace!` of a whole captured owner.
(define (main) : i64
  (let
    [s : (__tl_dyn-array i64) (__tl_make-array i64 2)]
    [f
      (lambda () : i64
        (array-length (replace! s (__tl_make-array i64 3))))]
    (f)))