;; #8505: mutually recursive uniform-arg helpers without foreach called from
;; foreach must terminate cleanly during no-foreach checking and run.
(define (ping [n : i64]) : i64
  (if (<= n 0)
    0
    (+ 1 (pong (- n 1)))))

(define (pong [n : i64]) : i64
  (if (<= n 0)
    0
    (+ 1 (ping (- n 1)))))

(define (main) : i64
  (let
    [out : (Array i64 4) (make-array i64 4)]
    (foreach ([i : i64 0 4]) (set! (array-ref out i) (+ (ping 10) i)))
    ;; out[3] = 10 + 3 = 13; 13 + 29 = 42.
    (+ (array-ref out 3) 29)))