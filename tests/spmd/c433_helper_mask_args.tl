;; With `--cfg call` a loop has a `while`, so that it calls its helper. Without it the loop
;; takes in the helper's code.
;; Varying bool parameters of out-of-line foreach helpers (#12514). The active
;; mask and a mask last read by the helper's first instruction shared one opmask
;; register, which the backend reported as a duplicate entry destination.
(import stdlib.iterator)

(define (inner [q : bool] [w : f64] [t : f64]) : f64
  (+
    (+
      (+
        (if q
          (* w (cast 2 : f64))
          (+ w (cast 1 : f64)))
        (* t (cast 3 : f64)))
      (* w (cast 4 : f64)))
    (* t (cast 5 : f64))))

;; one mask, read by the first instruction
(define (one [p0 : bool] [v : f64] [u : f64]) : f64
  (+
    (+
      (+
        (if p0
          (cast 11 : f64)
          (cast 2 : f64))
        (* v (cast 3 : f64)))
      (* u (cast 9 : f64)))
    (cast 7 : f64)))

;; the first mask is never read
(define (unread [_p0 : bool] [p1 : bool] [v : f64] [u : f64]) : f64
  (+
    (+
      (+
        (if p1
          (cast 14 : f64)
          (cast 4 : f64))
        (* v (cast 3 : f64)))
      (* u (cast 9 : f64)))
    (cast 7 : f64)))

;; masks read only at the end
(define (late [p0 : bool] [p1 : bool] [v : f64] [u : f64]) : f64
  (+
    (+
      (+
        (+
          (+ (+ (* v (cast 3 : f64)) (* u (cast 9 : f64))) (cast 7 : f64))
          (* v v))
        (* u v))
      (if p0
        (cast 11 : f64)
        (cast 2 : f64)))
    (if p1
      (cast 14 : f64)
      (cast 4 : f64))))

;; masks read in both arms
(define (arms [p0 : bool] [p1 : bool] [p2 : bool] [v : f64] [u : f64]) : f64
  (if (< v (cast 400 : f64))
    (+
      (+
        (+
          (+
            (+
              (if p0
                (cast 11 : f64)
                (cast 2 : f64))
              (if p1
                (cast 14 : f64)
                (cast 4 : f64)))
            (if p2
              (cast 17 : f64)
              (cast 6 : f64)))
          (* v (cast 3 : f64)))
        (* u (cast 9 : f64)))
      (cast 7 : f64))
    (+
      (+
        (+
          (+
            (+
              (+
                (if p2
                  (cast 17 : f64)
                  (cast 6 : f64))
                (if p1
                  (cast 14 : f64)
                  (cast 4 : f64)))
              (if p0
                (cast 11 : f64)
                (cast 2 : f64)))
            (cast 5 : f64))
          (* v (cast 3 : f64)))
        (* u (cast 9 : f64)))
      (cast 7 : f64))))

;; one mask and the active mask go on to another helper
(define (across [p0 : bool] [p1 : bool] [v : f64] [u : f64]) : f64
  (+
    (+
      (+
        (+
          (+
            (inner p0 v u)
            (if p0
              (cast 11 : f64)
              (cast 2 : f64)))
          (if p1
            (cast 14 : f64)
            (cast 4 : f64)))
        (* v (cast 3 : f64)))
      (* u (cast 9 : f64)))
    (cast 7 : f64)))

;; the same with every mask register in use
(define (five
  [p0 : bool]
  [p1 : bool]
  [p2 : bool]
  [p3 : bool]
  [p4 : bool]
  [v : f64]
  [u : f64]) : f64
  (+
    (+
      (+
        (+
          (+
            (+
              (+
                (+
                  (inner p0 v u)
                  (if p0
                    (cast 11 : f64)
                    (cast 2 : f64)))
                (if p1
                  (cast 14 : f64)
                  (cast 4 : f64)))
              (if p2
                (cast 17 : f64)
                (cast 6 : f64)))
            (if p3
              (cast 20 : f64)
              (cast 8 : f64)))
          (if p4
            (cast 23 : f64)
            (cast 10 : f64)))
        (* v (cast 3 : f64)))
      (* u (cast 9 : f64)))
    (cast 7 : f64)))

(define (gangs
  [which : i64]
  [o : (&mut (Slice f64))]
  [u : f64]
  [x : (& (Slice f64))]
  [n : i64]) : unit
  (cond
    [(= which 0)
      (foreach
        ([i : i64 0 n])
        (let
          [_
            (cfg
              call
              (begin
                (while (< (program-index) 0)
                  unit)
                (program-index))
              0)]
          (set!
            (array-ref o i)
            (+
              (one (< i 19) (* (array-ref x i) (cast 23 : f64)) u)
              (array-ref x i)))))]
    [(= which 1)
      (foreach
        ([i : i64 0 n])
        (let
          [_
            (cfg
              call
              (begin
                (while (< (program-index) 0)
                  unit)
                (program-index))
              0)]
          (set!
            (array-ref o i)
            (+
              (unread (< i 19) (> i 6) (* (array-ref x i) (cast 23 : f64)) u)
              (array-ref x i)))))]
    [(= which 2)
      (foreach
        ([i : i64 0 n])
        (let
          [_
            (cfg
              call
              (begin
                (while (< (program-index) 0)
                  unit)
                (program-index))
              0)]
          (set!
            (array-ref o i)
            (+
              (late (< i 19) (> i 6) (* (array-ref x i) (cast 23 : f64)) u)
              (array-ref x i)))))]
    [(= which 3)
      (foreach
        ([i : i64 0 n])
        (let
          [_
            (cfg
              call
              (begin
                (while (< (program-index) 0)
                  unit)
                (program-index))
              0)]
          (set!
            (array-ref o i)
            (+
              (arms
                (< i 19)
                (> i 6)
                (!= (bit-and i 3) 2)
                (* (array-ref x i) (cast 23 : f64))
                u)
              (array-ref x i)))))]
    [(= which 4)
      (foreach
        ([i : i64 0 n])
        (let
          [_
            (cfg
              call
              (begin
                (while (< (program-index) 0)
                  unit)
                (program-index))
              0)]
          (set!
            (array-ref o i)
            (+
              (across (< i 19) (> i 6) (* (array-ref x i) (cast 23 : f64)) u)
              (array-ref x i)))))]
    [else
      (foreach
        ([i : i64 0 n])
        (let
          [_
            (cfg
              call
              (begin
                (while (< (program-index) 0)
                  unit)
                (program-index))
              0)]
          (set!
            (array-ref o i)
            (+
              (five
                (< i 19)
                (> i 6)
                (!= (bit-and i 3) 2)
                (!= (bit-and i 5) 4)
                (< (array-ref x i) (cast 500 : f64))
                (* (array-ref x i) (cast 23 : f64))
                u)
              (array-ref x i)))))]))

(define (scalars
  [which : i64]
  [o : (&mut (Slice f64))]
  [u : f64]
  [x : (& (Slice f64))]
  [n : i64]) : unit
  (for [i (iterator.range 0 n)]
    (cond
      [(= which 0)
        (set!
          (array-ref o i)
          (+
            (one (< i 19) (* (array-ref x i) (cast 23 : f64)) u)
            (array-ref x i)))]
      [(= which 1)
        (set!
          (array-ref o i)
          (+
            (unread (< i 19) (> i 6) (* (array-ref x i) (cast 23 : f64)) u)
            (array-ref x i)))]
      [(= which 2)
        (set!
          (array-ref o i)
          (+
            (late (< i 19) (> i 6) (* (array-ref x i) (cast 23 : f64)) u)
            (array-ref x i)))]
      [(= which 3)
        (set!
          (array-ref o i)
          (+
            (arms
              (< i 19)
              (> i 6)
              (!= (bit-and i 3) 2)
              (* (array-ref x i) (cast 23 : f64))
              u)
            (array-ref x i)))]
      [(= which 4)
        (set!
          (array-ref o i)
          (+
            (across (< i 19) (> i 6) (* (array-ref x i) (cast 23 : f64)) u)
            (array-ref x i)))]
      [else
        (set!
          (array-ref o i)
          (+
            (five
              (< i 19)
              (> i 6)
              (!= (bit-and i 3) 2)
              (!= (bit-and i 5) 4)
              (< (array-ref x i) (cast 500 : f64))
              (* (array-ref x i) (cast 23 : f64))
              u)
            (array-ref x i)))])))

(define (main) : i64
  (let
    [x (make-array f64 48)]
    (for [k (iterator.range 0 48)]
      (set! (array-ref x k) (cast (* 17 k) : f64)))
    (for [which (iterator.range 0 6)]
      (let
        [got (make-array f64 48)]
        [want (make-array f64 48)]
        (gangs which (&mut got) (cast 4 : f64) (& x) 37)
        (scalars which (&mut want) (cast 4 : f64) (& x) 37)
        (when (= (array-ref want 36) (cast 0 : f64)) (return 1))
        (for [k (iterator.range 0 48)]
          (when (!= (array-ref got k) (array-ref want k)) (return (+ which 2)))))))
  42)