;; The helper's 64 KB are off the stack again before the next level starts: 20,000
;; levels that kept them would need 1.3 GB.
(define (pick [n : i64]) : i64
  (let
    [xs : (Array i64 8000) (make-array i64 8000)]
    (set! (array-ref xs 7) n)
    (when (> (% n 3) 1) (set! (array-ref xs 7999) 1))
    (+ (array-ref xs 7) (array-ref xs 7999))))

(define (descend [n : i64]) : i64
  (if (= n 0)
    0
    (let
      [here : i64 (pick n)]
      (+ (descend (- n 1)) (- here n)))))

(define (main) : i64
  (if (= (descend 20000) 6667)
    42
    1))