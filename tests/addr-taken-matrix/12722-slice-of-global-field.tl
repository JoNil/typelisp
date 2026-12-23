;; #12722: safe code. The array is a field of a global struct, and the word read
;; again after the store is an index into another array.
;; Expected exit 59 at --opt-level 0, 1, 2 and s (opt2 and s exited 55).
(defstruct P
  (n i64)
  (w (Array i64 4)))

(define gp : P
  (P 5 (array 1 3 5 0)))
(define table : (Array i64 8)
  (array 1 2 3 5 6 7 8 9))
(define ticks : i64
  0)

(define (tick)
  (:cold) : i64
  (begin
    (+= ticks 1)
    ticks))

(define (put
  [to-a? : bool]
  [a : (&mut (Slice i64))]
  [b : (&mut (Slice i64))]
  [i : i64]
  [k : i64]) : unit
  (if to-a?
    (set! (array-ref a i) k)
    (set! (array-ref b i) k)))

(define (f [to-a? : bool] [i : i64] [k : i64]) : i64
  (let
    [other : (Array i64 4) (make-array i64 4)]
    [x : i64 (array-ref table (array-ref gp.w 1))]
    (put
      to-a?
      (slice-mut-view (&mut gp.w) 0 4)
      (slice-mut-view (&mut other) 0 4)
      i
      k)
    (+ (* 10 x) (array-ref table (array-ref gp.w 1)))))

(define (main) : i64
  (let
    [first? : bool (= (tick) 1)]
    [out : i64 (f first? 1 7)]
    (tick)
    out))