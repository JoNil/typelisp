;; The first request for CTFE metadata comes from checking
;; the generic argument, before the final declaration layout is available.
(defstruct Pair
  (n i64))

(define (generic [comptime n : i64]) : i64
  n)

(define (dummy) : i64
  7)

(define (main) : i64
  (let
    [bare
      (generic
        (if true
          17
          (dummy)))]
    [wrapped
      (generic
        (comptime
          (if true
            17
            (let
              [p (make-array i64 1)]
              (array-ref p 0)))))]
    (unless (= (comptime (size-of (type Pair))) 8) (return 1))
    (unless (= (comptime (offset-of (type Pair) n)) 0) (return 2))
    (+ (+ bare wrapped) (comptime (align-of (type Pair))))))