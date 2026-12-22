;; #12474: `replace!` of a field.
(defstruct Wide
  (a i64)
  (b i64)
  (c i64)
  (d i64))

(define (main) : i64
  (let
    [s (Wide 1 2 3 4)]
    [f
      (lambda () : i64
        (replace! s.a 9))]
    (f)))