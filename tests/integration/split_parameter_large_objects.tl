;; `s` arrives in two words, and the second gets a var of its own, above all
;; others. The five arrays must still find room in the frame, however few vars
;; the function has.
(import stdlib.io)
(import stdlib.string)

(define (touch [p : (&mut (Array i64 300))] [n : i64])
  (:cold) : i64
  (set! (array-ref p (% n 300)) n)
  (array-ref p 1))

(define (sum [s : String] [a : i64])
  (:cold) : i64
  (let
    [t : i64 (string.string-length (& s))]
    [x0 : (Array i64 300) (make-array i64 300)]
    [x1 : (Array i64 300) (make-array i64 300)]
    [x2 : (Array i64 300) (make-array i64 300)]
    [x3 : (Array i64 300) (make-array i64 300)]
    [x4 : (Array i64 300) (make-array i64 300)]
    (+
      (+
        (+
          (+ (+ (+ t a) (touch (&mut x0) a)) (touch (&mut x1) (+ a 1)))
          (touch (&mut x2) (+ a 2)))
        (touch (&mut x3) (+ a 3)))
      (touch (&mut x4) (+ a 4)))))

(define (main) : i64
  ;; With `a` 1, the first call stores and reads index 1.
  (if (and (= (sum "abc" 5) 8) (= (sum "abc" 1) 5))
    42
    1))