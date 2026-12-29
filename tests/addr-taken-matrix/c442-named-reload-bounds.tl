;; A push names the count it reloads after a possible growth and uses the name
;; after the bounds check. The way that skips the check must give it the same value
;; as the way through `grow!`, which also moves the count.
;; Expected exit 42 at --opt-level 0, 1, 2 and s.
(define slots : (__tl_dyn-array i64)
  (__tl_make-array i64 2))
(define count : i64
  0)
(define grown : i64
  0)

(define (grow!)
  (:cold) : unit
  (let
    [next : (__tl_dyn-array i64)
      (__tl_make-array i64 (+ (* (array-length slots) 2) 1))]
    [i : i64 0]
    (while (< i count)
      (set! (array-ref next i) (array-ref slots i))
      (set! i (+ i 1)))
    (set! slots next)
    (set! grown (+ grown 1))
    ;; Leave a hole, so that a count read before the call is the wrong one.
    (set! (array-ref slots count) -1)
    (set! count (+ count 1))))

(define (push! [value : i64]) : i64
  (if (>= count (array-length slots))
    (grow!)
    unit)
  (let
    [id : i64 count]
    (set! (array-ref slots id) value)
    (set! count (+ id 1))
    id))

(define (main) : i64
  (let
    [ids : i64 0]
    [sum : i64 0]
    [i : i64 0]
    (while (< i 20)
      (set! ids (+ ids (push! (* i 3))))
      (set! i (+ i 1)))
    (set! i 0)
    (while (< i count)
      (set! sum (+ sum (* (array-ref slots i) (+ i 1))))
      (set! i (+ i 1)))
    ;; The holes are at 2, 5 and 11.
    (if (and (= grown 3) (= count 23) (= ids 235) (= sum 9540))
      42
      (bit-and sum 31))))