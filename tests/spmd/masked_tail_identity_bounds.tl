;; Lane identity in the one-lane tail of a masked `foreach` (#12413).
;;
;; An array shorter than the range keeps the tail out of the predicated gang,
;; and so does a start below zero. Every index must still see its lane in the
;; gang based at `start + k * width`, and the full width as the count. The sweep
;; covers lengths below, at and above every width, tails that span several
;; gangs, and starts that are not a multiple of the width.
;; Exit 40 + width, or the number of a failed check.
(import stdlib.iterator)

(define bias : i64
  12)

(define (width) : i64
  (let
    [out : (__tl_dyn-array i64) (__tl_make-array i64 8)]
    (foreach ([i : i64 0 8]) (set! (array-ref out i) (program-count)))
    (array-ref out 0)))

;; Indexes below CUT store their identity. The others store to a long array.
(define (fill
  [out : (&mut (__tl_dyn-array i64))]
  [rest : (&mut (__tl_dyn-array i64))]
  [start : i64]
  [end : i64]
  [cut : i64])
  (:cold) : unit
  (foreach
    ([i : i64 start end])
    (if (< i cut)
      (set!
        (array-ref out (+ i 12))
        (+ (* 100 (program-count)) (program-index)))
      (set!
        (array-ref rest (+ i 12))
        (+ (* 100 (program-count)) (program-index))))))

(define (check [w : i64] [start : i64] [end : i64] [cut : i64]) : bool
  (let
    [out : (__tl_dyn-array i64) (__tl_make-array i64 (+ cut bias))]
    [rest : (__tl_dyn-array i64) (__tl_make-array i64 64)]
    [ok : bool true]
    (fill (&mut out) (&mut rest) start end cut)
    (for [i (iterator.range start end)]
      (when
        (!=
          (if (< i cut)
            (array-ref out (+ i bias))
            (array-ref rest (+ i bias)))
          (+ (* 100 w) (% (- i start) w)))
        (set! ok false)))
    ok))

(define (main) : i64
  (let
    [w : i64 (width)]
    (for [start (iterator.range -9 4)]
      (for [len (iterator.range 0 35)]
        (let
          [end : i64 (+ start len)]
          (unless (check w start end end) (return 1))
          (unless (check w start end (- end 1)) (return 2))
          (unless (check w start end (+ start (/ len 2))) (return 3))
          (unless (check w start end start) (return 4)))))
    (+ 40 w)))