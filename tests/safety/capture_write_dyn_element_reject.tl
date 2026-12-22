;; #12474: an element behind a by-value captured dynamic-array handle.
(define (main) : i64
  (let
    [a : (__tl_dyn-array i64) (__tl_make-array i64 4)]
    [f
      (lambda () : i64
        (set! (array-ref a 0) 1)
        (array-ref a 0))]
    (f)))