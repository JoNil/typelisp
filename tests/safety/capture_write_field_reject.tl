;; #12474: every call of the closure would write the same `s.a`.
(defstruct Wide
  (a i64)
  (b i64)
  (c i64)
  (d i64))

(define (main) : i64
  (let
    [s (Wide 0 0 0 0)]
    [f
      (lambda () : i64
        (set! s.a (+ s.a 1))
        s.a)]
    (f)))