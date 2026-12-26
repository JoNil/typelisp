;; #8505: a helper containing foreach remains legal outside SPMD and when called
;; from a serialized foreach-active body.
(define (fill-range [out : (&mut (Slice i64))] [bias : i64]) : i64
  (foreach ([j : i64 0 (length out)]) (set! (array-ref out j) (+ bias j)))
  (array-ref out (- (length out) 1)))

(define (main) : i64
  (let
    [a : (Array i64 4) (make-array i64 4)]
    [b : (Array i64 4) (make-array i64 4)]
    [outside : i64 (fill-range (&mut a) 10)]
    [active-last : i64 0]
    (foreach
      ([i : i64 0 3])
      (foreach-active
        [lane : i64]
        (set! active-last (fill-range (&mut b) (+ (lane-value i) 24)))))
    ;; outside = 10 + 3 = 13; active-last = (2 + 24) + 3 = 29; 13 + 29 = 42.
    (+ outside active-last)))