;; #12474: the rule does not depend on the capture's size.
(defstruct Narrow
  (a i64)
  (b i64))

(define (main) : i64
  (let
    [s (Narrow 0 0)]
    [f
      (lambda () : i64
        (set! s.a (+ s.a 1))
        s.a)]
    (f)))