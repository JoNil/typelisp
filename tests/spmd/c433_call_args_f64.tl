;; With `--cfg call` a loop has a `while`, so that it calls its helper. Without it the loop
;; takes in the helper's code.
;; Seven or more uniform f64 arguments of one foreach helper call reach %xmm6
;; and %xmm7, where varying arguments of the same call can live (#12513).
(define (sum7
  [a0 : f64]
  [a1 : f64]
  [a2 : f64]
  [a3 : f64]
  [a4 : f64]
  [a5 : f64]
  [a6 : f64]
  [v : f64]
  [w : f64]) : f64
  (+
    (+
      (+ (+ (+ (+ (+ v (* a0 v)) (* a1 w)) (* a2 v)) (* a3 w)) (* a4 v))
      (* a5 w))
    (* a6 v)))

;; The arguments reach the inner call in another order.
(define (swap7
  [a0 : f64]
  [a1 : f64]
  [a2 : f64]
  [a3 : f64]
  [a4 : f64]
  [a5 : f64]
  [a6 : f64]
  [v : f64]
  [w : f64]) : f64
  (+ (sum7 a6 a5 a4 a3 a2 a1 a0 w v) (cast 1 : f64)))

;; Every argument lives across the first call, so the second one reads spills.
(define (twice7
  [a0 : f64]
  [a1 : f64]
  [a2 : f64]
  [a3 : f64]
  [a4 : f64]
  [a5 : f64]
  [a6 : f64]
  [v : f64]
  [w : f64]) : f64
  (+ (sum7 a6 a5 a4 a3 a2 a1 a0 w v) (+ (sum7 a0 a1 a2 a3 a4 a5 a6 v w) v)))

(define (run7
  [out : (&mut (Slice f64))]
  [x : (& (Slice f64))]
  [a0 : f64]
  [twice? : bool]
  [n : i64]) : unit
  (let
    [a1 : f64 (* a0 (cast 2 : f64))]
    [a2 : f64 (* a0 (cast 3 : f64))]
    [a3 : f64 (* a0 (cast 4 : f64))]
    [a4 : f64 (* a0 (cast 5 : f64))]
    [a5 : f64 (* a0 (cast 6 : f64))]
    [a6 : f64 (* a0 (cast 7 : f64))]
    (if twice?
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
            (array-ref out i)
            (twice7
              a0
              a1
              a2
              a3
              a4
              a5
              a6
              (array-ref x i)
              (* (array-ref x i) (cast 10 : f64))))))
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
            (array-ref out i)
            (swap7
              a0
              a1
              a2
              a3
              a4
              a5
              a6
              (array-ref x i)
              (* (array-ref x i) (cast 10 : f64)))))))))

(define (sum8
  [a0 : f64]
  [a1 : f64]
  [a2 : f64]
  [a3 : f64]
  [a4 : f64]
  [a5 : f64]
  [a6 : f64]
  [a7 : f64]
  [v : f64]
  [w : f64]) : f64
  (+
    (+
      (+
        (+ (+ (+ (+ (+ v (* a0 v)) (* a1 w)) (* a2 v)) (* a3 w)) (* a4 v))
        (* a5 w))
      (* a6 v))
    (* a7 w)))

;; The arguments reach the inner call in another order.
(define (swap8
  [a0 : f64]
  [a1 : f64]
  [a2 : f64]
  [a3 : f64]
  [a4 : f64]
  [a5 : f64]
  [a6 : f64]
  [a7 : f64]
  [v : f64]
  [w : f64]) : f64
  (+ (sum8 a7 a6 a5 a4 a3 a2 a1 a0 w v) (cast 1 : f64)))

;; Every argument lives across the first call, so the second one reads spills.
(define (twice8
  [a0 : f64]
  [a1 : f64]
  [a2 : f64]
  [a3 : f64]
  [a4 : f64]
  [a5 : f64]
  [a6 : f64]
  [a7 : f64]
  [v : f64]
  [w : f64]) : f64
  (+
    (sum8 a7 a6 a5 a4 a3 a2 a1 a0 w v)
    (+ (sum8 a0 a1 a2 a3 a4 a5 a6 a7 v w) v)))

(define (run8
  [out : (&mut (Slice f64))]
  [x : (& (Slice f64))]
  [a0 : f64]
  [twice? : bool]
  [n : i64]) : unit
  (let
    [a1 : f64 (* a0 (cast 2 : f64))]
    [a2 : f64 (* a0 (cast 3 : f64))]
    [a3 : f64 (* a0 (cast 4 : f64))]
    [a4 : f64 (* a0 (cast 5 : f64))]
    [a5 : f64 (* a0 (cast 6 : f64))]
    [a6 : f64 (* a0 (cast 7 : f64))]
    [a7 : f64 (* a0 (cast 8 : f64))]
    (if twice?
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
            (array-ref out i)
            (twice8
              a0
              a1
              a2
              a3
              a4
              a5
              a6
              a7
              (array-ref x i)
              (* (array-ref x i) (cast 10 : f64))))))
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
            (array-ref out i)
            (swap8
              a0
              a1
              a2
              a3
              a4
              a5
              a6
              a7
              (array-ref x i)
              (* (array-ref x i) (cast 10 : f64)))))))))

(define (sum9
  [a0 : f64]
  [a1 : f64]
  [a2 : f64]
  [a3 : f64]
  [a4 : f64]
  [a5 : f64]
  [a6 : f64]
  [a7 : f64]
  [a8 : f64]
  [v : f64]
  [w : f64]) : f64
  (+
    (+
      (+
        (+
          (+ (+ (+ (+ (+ v (* a0 v)) (* a1 w)) (* a2 v)) (* a3 w)) (* a4 v))
          (* a5 w))
        (* a6 v))
      (* a7 w))
    (* a8 v)))

;; The arguments reach the inner call in another order.
(define (swap9
  [a0 : f64]
  [a1 : f64]
  [a2 : f64]
  [a3 : f64]
  [a4 : f64]
  [a5 : f64]
  [a6 : f64]
  [a7 : f64]
  [a8 : f64]
  [v : f64]
  [w : f64]) : f64
  (+ (sum9 a8 a7 a6 a5 a4 a3 a2 a1 a0 w v) (cast 1 : f64)))

;; Every argument lives across the first call, so the second one reads spills.
(define (twice9
  [a0 : f64]
  [a1 : f64]
  [a2 : f64]
  [a3 : f64]
  [a4 : f64]
  [a5 : f64]
  [a6 : f64]
  [a7 : f64]
  [a8 : f64]
  [v : f64]
  [w : f64]) : f64
  (+
    (sum9 a8 a7 a6 a5 a4 a3 a2 a1 a0 w v)
    (+ (sum9 a0 a1 a2 a3 a4 a5 a6 a7 a8 v w) v)))

(define (run9
  [out : (&mut (Slice f64))]
  [x : (& (Slice f64))]
  [a0 : f64]
  [twice? : bool]
  [n : i64]) : unit
  (let
    [a1 : f64 (* a0 (cast 2 : f64))]
    [a2 : f64 (* a0 (cast 3 : f64))]
    [a3 : f64 (* a0 (cast 4 : f64))]
    [a4 : f64 (* a0 (cast 5 : f64))]
    [a5 : f64 (* a0 (cast 6 : f64))]
    [a6 : f64 (* a0 (cast 7 : f64))]
    [a7 : f64 (* a0 (cast 8 : f64))]
    [a8 : f64 (* a0 (cast 9 : f64))]
    (if twice?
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
            (array-ref out i)
            (twice9
              a0
              a1
              a2
              a3
              a4
              a5
              a6
              a7
              a8
              (array-ref x i)
              (* (array-ref x i) (cast 10 : f64))))))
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
            (array-ref out i)
            (swap9
              a0
              a1
              a2
              a3
              a4
              a5
              a6
              a7
              a8
              (array-ref x i)
              (* (array-ref x i) (cast 10 : f64)))))))))

(define (check [arity : i64] [twice? : bool] [scale : i64] [plus : i64]) : bool
  (let
    [out (make-array f64 48)]
    [x (make-array f64 48)]
    [k : i64 0]
    (while (< k 48)
      (set! (array-ref x k) (cast k : f64))
      (set! k (+ k 1)))
    (cond
      [(= arity 7) (run7 (&mut out) (& x) (cast 1 : f64) twice? 37)]
      [(= arity 8) (run8 (&mut out) (& x) (cast 1 : f64) twice? 37)]
      [else (run9 (&mut out) (& x) (cast 1 : f64) twice? 37)])
    (set! k 0)
    (while (< k 48)
      (when
        (!=
          (cast (array-ref out k) : i64)
          (if (< k 37)
            (+ plus (* scale k))
            0))
        (return false))
      (set! k (+ k 1))))
  true)

(define (main) : i64
  (unless (check 7 false 182 1) (return 1))
  (unless (check 7 true 320 0) (return 2))
  (unless (check 8 false 226 1) (return 3))
  (unless (check 8 true 444 0) (return 4))
  (unless (check 9 false 280 1) (return 5))
  (unless (check 9 true 507 0) (return 6))
  42)