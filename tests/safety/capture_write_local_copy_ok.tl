;; #12474: a lambda that writes a local copy of its capture starts from the
;; captured value on every call.
(defstruct Wide
  (a i64)
  (b i64)
  (c i64)
  (d i64))

(define (main) : i64
  (let
    [s (Wide 20 0 0 0)]
    [f
      (lambda () : i64
        (let
          [s s]
          (set! s.a (+ s.a 1))
          s.a))]
    (+ (f) (f))))