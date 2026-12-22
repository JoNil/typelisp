;; #12542: a lambda that is never called still may not write its capture.
(define (main) : i64
  (let
    [s : i64 1]
    [f
      (lambda () : i64
        (set! s 2)
        s)]
    0))