;; #12722: safe code. `put` replaces an array in the global `gm` by a number. The
;; tag of the element was read before, and load CSE kept it: `get` took the
;; number for the address of an array.
;; Expected exit 3 at --opt-level 0, 1, 2 and s (opt2 and s crashed).
(defenum Em
  (Num i64)
  (Arr (__tl_dyn-array i64)))

(define gm : (Array Em 4)
  (array (Num 0) (Num 0) (Num 0) (Num 0)))
(define ticks : i64
  0)

(define (tick)
  (:cold) : i64
  (begin
    (+= ticks 1)
    ticks))

(define (put
  [c : bool]
  [a : (&mut (Slice Em))]
  [b : (&mut (Slice Em))]
  [i : i64]
  [k : i64]) : unit
  (if c
    (set! (array-ref a i) (Num k))
    (set! (array-ref b i) (Num k))))

(define (arr? [e : (& e Em)]) : bool
  (match e
    [(Num _) false]
    [(Arr _) true]))

(define (get [e : (& e Em)]) : i64
  (match e
    [(Num _) 1]
    [(Arr xs) (array-ref xs 0)]))

(define (f [i : i64] [k : i64]) : i64
  (let
    [t : i64 (tick)]
    [other : (Array Em 4) (array (Num 0) (Num 0) (Num 0) (Num 0))]
    [before : bool (arr? (& (array-ref gm 1)))]
    (put
      (= t 2)
      (slice-mut-view (&mut gm) 0 4)
      (slice-mut-view (&mut other) 0 4)
      i
      k)
    (+
      (if before
        2
        0)
      (get (& (array-ref gm 1))))))

(define (main) : i64
  (begin
    (set! (array-ref gm 1) (Arr (__tl_make-array i64 5)))
    (tick)
    (let
      [out : i64 (f 1 81985529216486895)]
      (tick)
      out)))