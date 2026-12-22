;; Lane identity through each body shape that reaches the one-lane tail of a
;; masked `foreach` (#12413): nested `if`, `let`, `match`, `while`, `f64` lanes,
;; and helpers that are inlined, stay out of line, or store through an array.
;; `out` is shorter than the range, so its last gangs run one lane at a time.
;; Exit 40 + width, or the number of a failed check.
(import stdlib.iterator)

(define (width) : i64
  (let
    [out : (__tl_dyn-array i64) (__tl_make-array i64 8)]
    (foreach ([i : i64 0 8]) (set! (array-ref out i) (program-count)))
    (array-ref out 0)))

(define (small [count : i64] [lane : i64]) : i64
  (+ (* 100 count) lane))

(define (large [count : i64] [lane : i64]) : i64
  (let
    [sum : i64 (+ (+ (+ (+ (+ (+ (+ lane 1) 2) 3) 4) 5) 6) 7)]
    (if (> lane 0)
      (+ (* 100 count) (- sum 28))
      (- (+ (* 100 count) sum) 28))))

(define (store-large [out : (&mut (__tl_dyn-array i64))] [i : i64] [v : i64]) : unit
  (set! (array-ref out i) (- (+ (+ (+ (+ (+ (+ (+ v 1) 2) 3) 4) 5) 6) 7) 28)))

(define (nested
  [out : (&mut (__tl_dyn-array i64))]
  [rest : (&mut (__tl_dyn-array i64))]
  [n : i64]
  [cut : i64])
  (:cold) : unit
  (foreach
    ([i : i64 0 n])
    (if (< i cut)
      (if (> (program-index) 0)
        (set! (array-ref out i) (+ (* 100 (program-count)) (program-index)))
        (set! (array-ref out i) (* 100 (program-count))))
      (set! (array-ref rest i) 0))))

(define (bound
  [out : (&mut (__tl_dyn-array i64))]
  [rest : (&mut (__tl_dyn-array i64))]
  [n : i64]
  [cut : i64])
  (:cold) : unit
  (foreach
    ([i : i64 0 n])
    (let
      [base : i64 (* 100 (program-count))]
      [lane : i64 (program-index)]
      (if (< i cut)
        (set! (array-ref out i) (+ base lane))
        (set! (array-ref rest i) lane)))))

(define (matched
  [out : (&mut (__tl_dyn-array i64))]
  [rest : (&mut (__tl_dyn-array i64))]
  [n : i64]
  [cut : i64])
  (:cold) : unit
  (foreach
    ([i : i64 0 n])
    (if (< i cut)
      (match (program-index)
        [0 (set! (array-ref out i) (* 100 (program-count)))]
        [1 (set! (array-ref out i) (+ (* 100 (program-count)) 1))]
        [lane (set! (array-ref out i) (+ (* 100 (program-count)) lane))])
      (set! (array-ref rest i) 0))))

(define (looped
  [out : (&mut (__tl_dyn-array i64))]
  [rest : (&mut (__tl_dyn-array i64))]
  [n : i64]
  [cut : i64])
  (:cold) : unit
  (foreach
    ([i : i64 0 n])
    (if (< i cut)
      (while (< (array-ref out i) (+ (* 100 (program-count)) (program-index)))
        (set! (array-ref out i) (+ (array-ref out i) 1)))
      (set! (array-ref rest i) 0))))

(define (inlined
  [out : (&mut (__tl_dyn-array i64))]
  [rest : (&mut (__tl_dyn-array i64))]
  [n : i64]
  [cut : i64])
  (:cold) : unit
  (foreach
    ([i : i64 0 n])
    (if (< i cut)
      (set! (array-ref out i) (small (program-count) (program-index)))
      (set! (array-ref rest i) 0))))

(define (called
  [out : (&mut (__tl_dyn-array i64))]
  [rest : (&mut (__tl_dyn-array i64))]
  [n : i64]
  [cut : i64])
  (:cold) : unit
  (foreach
    ([i : i64 0 n])
    (if (< i cut)
      (set! (array-ref out i) (large (program-count) (program-index)))
      (set! (array-ref rest i) 0))))

(define (stored
  [out : (&mut (__tl_dyn-array i64))]
  [rest : (&mut (__tl_dyn-array i64))]
  [n : i64]
  [cut : i64])
  (:cold) : unit
  (foreach
    ([i : i64 0 n])
    (if (< i cut)
      (store-large out i (+ (* 100 (program-count)) (program-index)))
      (set! (array-ref rest i) 0))))

(define (float
  [out : (&mut (__tl_dyn-array f64))]
  [rest : (&mut (__tl_dyn-array f64))]
  [n : i64]
  [cut : i64])
  (:cold) : unit
  (foreach
    ([i : i64 0 n])
    (if (< i cut)
      (if (= (program-index) 1)
        (set! (array-ref out i) 1.0)
        (set! (array-ref out i) 2.0))
      (set! (array-ref rest i) 0.0))))

(define (check [out : (&mut (__tl_dyn-array i64))] [w : i64] [cut : i64]) : bool
  (let
    [ok : bool true]
    (for [i (iterator.range 0 cut)]
      (when (!= (array-ref out i) (+ (* 100 w) (% i w))) (set! ok false))
      (set! (array-ref out i) 0))
    ok))

(define (main) : i64
  (let
    [w : i64 (width)]
    [rest : (__tl_dyn-array i64) (__tl_make-array i64 64)]
    (for [cut (iterator.range 1 20)]
      (let
        [n : i64 (+ cut 18)]
        [out : (__tl_dyn-array i64) (__tl_make-array i64 cut)]
        [fout : (__tl_dyn-array f64) (__tl_make-array f64 cut)]
        [frest : (__tl_dyn-array f64) (__tl_make-array f64 64)]
        (nested (&mut out) (&mut rest) n cut)
        (unless (check (&mut out) w cut) (return 1))
        (bound (&mut out) (&mut rest) n cut)
        (unless (check (&mut out) w cut) (return 2))
        (matched (&mut out) (&mut rest) n cut)
        (unless (check (&mut out) w cut) (return 3))
        (looped (&mut out) (&mut rest) n cut)
        (unless (check (&mut out) w cut) (return 4))
        (inlined (&mut out) (&mut rest) n cut)
        (unless (check (&mut out) w cut) (return 5))
        (called (&mut out) (&mut rest) n cut)
        (unless (check (&mut out) w cut) (return 6))
        (stored (&mut out) (&mut rest) n cut)
        (unless (check (&mut out) w cut) (return 7))
        (float (&mut fout) (&mut frest) n cut)
        (for [i (iterator.range 0 cut)]
          (when
            (!=
              (array-ref fout i)
              (if (= (% i w) 1)
                1.0
                2.0))
            (return 8)))))
    (+ 40 w)))