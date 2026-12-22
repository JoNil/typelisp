;; #12474: the contents of a captured box are storage the capture owns.
(define (main) : i64
  (let
    [b (box (ann 5 : i64))]
    [f
      (lambda () : i64
        (set! (deref b) 1)
        (deref b))]
    (f)))