;; A struct passed by value beside an `Array` parameter of a closure (#11737).
(import stdlib.io)

(defstruct Big
  (a i64)
  (b i64)
  (c i64))

(define (g [v : (Array i64 5)] [b : Big] [k : i64])
  (:cold) : i64
  (+ (* 100 b.a) (+ (* 10 b.c) (+ k (array-ref v 1)))))

(define (call [f : (-> (Array i64 5) Big i64 i64)] [b : Big])
  (:cold) : i64
  (f (array 1 2 3 4 5) b 1))

(define (main) : i64
  (io.print "{}\n" (call g (Big 7 8 9)))
  0)