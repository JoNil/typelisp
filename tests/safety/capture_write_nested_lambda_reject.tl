;; #12474: an inner lambda captures the outer lambda's capture.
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
        ((lambda () : i64
            (set! s.a 9)
            s.a)))]
    (f)))