;; A do-while runs its first trip whatever the bound says. The x2 unroller for
;; versioned loops must not pair two trips when the loop only makes one (#12431).
;; Versioning the outer loop removes the inner loop's checks, because its accesses
;; use the outer counter, so nothing about the inner loop's own entry is proven.
(import stdlib.io)
(import stdlib.iterator)

(define (until-less
  [xs : (&mut (__tl_dyn-array i64))]
  [rows : i64]
  [seed : i64]
  [bound : i64]
  [p : i64]) : unit
  (for [r (iterator.range 0 rows)]
    (let
      [i : i64 seed]
      [go : bool true]
      (while go
        (if (> (array-ref xs r) p)
          (set! (array-ref xs r) (- (array-ref xs r) p))
          (set! (array-ref xs r) (+ (array-ref xs r) 5)))
        (+= i 1)
        (set! go (< i bound))))))

;; `i + 1 <= bound` is the same test until `i + 1` wraps.
(define (until-at-most
  [xs : (&mut (__tl_dyn-array i64))]
  [rows : i64]
  [seed : i64]
  [bound : i64]
  [p : i64]) : unit
  (for [r (iterator.range 0 rows)]
    (let
      [i : i64 seed]
      [go : bool true]
      (while go
        (if (> (array-ref xs r) p)
          (set! (array-ref xs r) (- (array-ref xs r) p))
          (set! (array-ref xs r) (+ (array-ref xs r) 5)))
        (+= i 1)
        (set! go (<= (+ i 1) bound))))))

(define (reset! [xs : (&mut (__tl_dyn-array i64))]) : unit
  (for [i (iterator.range 0 (array-length xs))]
    (set! (array-ref xs i) (* i 3))))

(define (show [xs : (& (__tl_dyn-array i64))]) : unit
  (for [i (iterator.range 0 (array-length xs))]
    (io.print "{} " (array-ref xs i)))
  (io.println ""))

(define (main) : i64
  (let
    [a : i64 (io.arg-count)]
    [xs : (__tl_dyn-array i64) (__tl_make-array i64 (+ a 5))]
    [most : i64 (- 9223372036854775807 (- a 1))]
    [least : i64 (+ most a)]
    ;; seed, bound: one trip, one trip, four, five
    (for [k (iterator.range 0 4)]
      (reset! (&mut xs))
      (until-less
        (&mut xs)
        (+ a 4)
        (cond [(< k 2) (+ a 3)] [else 0])
        (cond [(= k 0) (+ a 3)] [(= k 1) (- a 1)] [else (+ k 2)])
        7)
      (show (& xs)))
    ;; the counter wraps after one trip: one, two and three trips
    (for [k (iterator.range 0 3)]
      (reset! (&mut xs))
      (until-less (&mut xs) (+ a 4) most (+ least k) 7)
      (show (& xs)))
    ;; the test's own sum wraps: two, three and one trips
    (for [k (iterator.range 0 3)]
      (reset! (&mut xs))
      (until-at-most
        (&mut xs)
        (+ a 4)
        (if (< k 2)
          (- most 1)
          3)
        (if (< k 2)
          (+ least k)
          3)
        7)
      (show (& xs)))
    0))