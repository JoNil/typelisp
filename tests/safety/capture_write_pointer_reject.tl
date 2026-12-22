;; #12474: the captured raw pointer itself; its pointee stays writable.
(defstruct Wide
  (a i64)
  (b i64)
  (c i64)
  (d i64))

(define (aim [w : Wide] [p : (MutPtr Wide)] [q : (MutPtr Wide)]) : i64
  (let
    [h (tuple p w)]
    [f
      (lambda () : i64
        (set! (tuple-ref h 0) q)
        0)]
    (f)))

(define (main) : i64
  0)