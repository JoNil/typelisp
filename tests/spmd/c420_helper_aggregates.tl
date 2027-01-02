;; With `--cfg call` a loop has a `while`, so that it calls its helper. Without it the loop
;; takes in the helper's code.
;; A foreach helper takes a struct by value between two slices (#12477): one
;; word, two integer, float or mixed words, a slice view, and a 32-byte struct
;; passed in memory. The plain helper reads the struct through a scalar call. The
;; masked `if` accepts no such call, so its helper only takes the struct in.
(defstruct One
  (x i64))

(define (sum-one [g : One]) : i64
  g.x)

(define (put-one
  [a : (&mut (Slice i64))]
  [g : One]
  [b : (& (Slice i64))]
  [i : i64]
  [v : i64]) : unit
  (set! (array-ref a i) (+ (+ (+ (+ (+ v 1) 2) 3) (sum-one g)) (array-ref b i))))

(define (skip-one
  [a : (&mut (Slice i64))]
  [_g : One]
  [b : (& (Slice i64))]
  [i : i64]
  [v : i64]) : unit
  (set! (array-ref a i) (+ (+ (+ (+ (+ v 1) 2) 3) 24) (array-ref b i))))

(define (check-one) : bool
  (let
    [a (make-array i64 48)]
    [b (make-array i64 48)]
    [k : i64 0]
    (while (< k 48)
      (set! (array-ref b k) (* 3 k))
      (set! k (+ k 1)))
    (run-one (&mut a) (One 24) (& b) 16 25)
    (set! k 0)
    (while (< k 48)
      (when
        (!=
          (array-ref a k)
          (if (< k 25)
            (+ (* 6 k) 30)
            0))
        (return false))
      (set! k (+ k 1))))
  true)

(define (run-one
  [a : (&mut (Slice i64))]
  [g : One]
  [b : (& (Slice i64))]
  [n : i64]
  [end : i64]) : unit
  (foreach ([i : i64 0 n]) (put-one a g b i (array-ref b i)))
  (foreach
    ([i : i64 16 (+ 16 n)])
    (let
      [_
        (cfg
          call
          (begin
            (while (< (program-index) 0)
              unit)
            (program-index))
          0)]
      (if (< i end)
        (skip-one a g b i (array-ref b i))
        unit))))

(defstruct Ints
  (x i64)
  (y i64))

(define (sum-ints [g : Ints]) : i64
  (+ g.x g.y))

(define (put-ints
  [a : (&mut (Slice i64))]
  [g : Ints]
  [b : (& (Slice i64))]
  [i : i64]
  [v : i64]) : unit
  (set!
    (array-ref a i)
    (+ (+ (+ (+ (+ v 1) 2) 3) (sum-ints g)) (array-ref b i))))

(define (skip-ints
  [a : (&mut (Slice i64))]
  [_g : Ints]
  [b : (& (Slice i64))]
  [i : i64]
  [v : i64]) : unit
  (set! (array-ref a i) (+ (+ (+ (+ (+ v 1) 2) 3) 24) (array-ref b i))))

(define (check-ints) : bool
  (let
    [a (make-array i64 48)]
    [b (make-array i64 48)]
    [k : i64 0]
    (while (< k 48)
      (set! (array-ref b k) (* 3 k))
      (set! k (+ k 1)))
    (run-ints (&mut a) (Ints 7 17) (& b) 16 25)
    (set! k 0)
    (while (< k 48)
      (when
        (!=
          (array-ref a k)
          (if (< k 25)
            (+ (* 6 k) 30)
            0))
        (return false))
      (set! k (+ k 1))))
  true)

(define (run-ints
  [a : (&mut (Slice i64))]
  [g : Ints]
  [b : (& (Slice i64))]
  [n : i64]
  [end : i64]) : unit
  (foreach ([i : i64 0 n]) (put-ints a g b i (array-ref b i)))
  (foreach
    ([i : i64 16 (+ 16 n)])
    (let
      [_
        (cfg
          call
          (begin
            (while (< (program-index) 0)
              unit)
            (program-index))
          0)]
      (if (< i end)
        (skip-ints a g b i (array-ref b i))
        unit))))

(defstruct Floats
  (x f64)
  (y f64))

(define (sum-floats [g : Floats]) : i64
  (+ (cast g.x : i64) (cast g.y : i64)))

(define (put-floats
  [a : (&mut (Slice i64))]
  [g : Floats]
  [b : (& (Slice i64))]
  [i : i64]
  [v : i64]) : unit
  (set!
    (array-ref a i)
    (+ (+ (+ (+ (+ v 1) 2) 3) (sum-floats g)) (array-ref b i))))

(define (skip-floats
  [a : (&mut (Slice i64))]
  [_g : Floats]
  [b : (& (Slice i64))]
  [i : i64]
  [v : i64]) : unit
  (set! (array-ref a i) (+ (+ (+ (+ (+ v 1) 2) 3) 24) (array-ref b i))))

(define (check-floats) : bool
  (let
    [a (make-array i64 48)]
    [b (make-array i64 48)]
    [k : i64 0]
    (while (< k 48)
      (set! (array-ref b k) (* 3 k))
      (set! k (+ k 1)))
    (run-floats (&mut a) (Floats (cast 7 : f64) (cast 17 : f64)) (& b) 16 25)
    (set! k 0)
    (while (< k 48)
      (when
        (!=
          (array-ref a k)
          (if (< k 25)
            (+ (* 6 k) 30)
            0))
        (return false))
      (set! k (+ k 1))))
  true)

(define (run-floats
  [a : (&mut (Slice i64))]
  [g : Floats]
  [b : (& (Slice i64))]
  [n : i64]
  [end : i64]) : unit
  (foreach ([i : i64 0 n]) (put-floats a g b i (array-ref b i)))
  (foreach
    ([i : i64 16 (+ 16 n)])
    (let
      [_
        (cfg
          call
          (begin
            (while (< (program-index) 0)
              unit)
            (program-index))
          0)]
      (if (< i end)
        (skip-floats a g b i (array-ref b i))
        unit))))

(defstruct Mixed
  (x f64)
  (y i64))

(define (sum-mixed [g : Mixed]) : i64
  (+ (cast g.x : i64) g.y))

(define (put-mixed
  [a : (&mut (Slice i64))]
  [g : Mixed]
  [b : (& (Slice i64))]
  [i : i64]
  [v : i64]) : unit
  (set!
    (array-ref a i)
    (+ (+ (+ (+ (+ v 1) 2) 3) (sum-mixed g)) (array-ref b i))))

(define (skip-mixed
  [a : (&mut (Slice i64))]
  [_g : Mixed]
  [b : (& (Slice i64))]
  [i : i64]
  [v : i64]) : unit
  (set! (array-ref a i) (+ (+ (+ (+ (+ v 1) 2) 3) 24) (array-ref b i))))

(define (check-mixed) : bool
  (let
    [a (make-array i64 48)]
    [b (make-array i64 48)]
    [k : i64 0]
    (while (< k 48)
      (set! (array-ref b k) (* 3 k))
      (set! k (+ k 1)))
    (run-mixed (&mut a) (Mixed (cast 7 : f64) 17) (& b) 16 25)
    (set! k 0)
    (while (< k 48)
      (when
        (!=
          (array-ref a k)
          (if (< k 25)
            (+ (* 6 k) 30)
            0))
        (return false))
      (set! k (+ k 1))))
  true)

(define (run-mixed
  [a : (&mut (Slice i64))]
  [g : Mixed]
  [b : (& (Slice i64))]
  [n : i64]
  [end : i64]) : unit
  (foreach ([i : i64 0 n]) (put-mixed a g b i (array-ref b i)))
  (foreach
    ([i : i64 16 (+ 16 n)])
    (let
      [_
        (cfg
          call
          (begin
            (while (< (program-index) 0)
              unit)
            (program-index))
          0)]
      (if (< i end)
        (skip-mixed a g b i (array-ref b i))
        unit))))

(defstruct Big
  (x i64)
  (y i64)
  (z i64)
  (w i64))

(define (sum-big [g : Big]) : i64
  (+ (+ g.x g.y) (+ g.z g.w)))

(define (put-big
  [a : (&mut (Slice i64))]
  [g : Big]
  [b : (& (Slice i64))]
  [i : i64]
  [v : i64]) : unit
  (set! (array-ref a i) (+ (+ (+ (+ (+ v 1) 2) 3) (sum-big g)) (array-ref b i))))

(define (skip-big
  [a : (&mut (Slice i64))]
  [_g : Big]
  [b : (& (Slice i64))]
  [i : i64]
  [v : i64]) : unit
  (set! (array-ref a i) (+ (+ (+ (+ (+ v 1) 2) 3) 24) (array-ref b i))))

(define (check-big) : bool
  (let
    [a (make-array i64 48)]
    [b (make-array i64 48)]
    [k : i64 0]
    (while (< k 48)
      (set! (array-ref b k) (* 3 k))
      (set! k (+ k 1)))
    (run-big (&mut a) (Big 1 2 4 17) (& b) 16 25)
    (set! k 0)
    (while (< k 48)
      (when
        (!=
          (array-ref a k)
          (if (< k 25)
            (+ (* 6 k) 30)
            0))
        (return false))
      (set! k (+ k 1))))
  true)

(define (run-big
  [a : (&mut (Slice i64))]
  [g : Big]
  [b : (& (Slice i64))]
  [n : i64]
  [end : i64]) : unit
  (foreach ([i : i64 0 n]) (put-big a g b i (array-ref b i)))
  (foreach
    ([i : i64 16 (+ 16 n)])
    (let
      [_
        (cfg
          call
          (begin
            (while (< (program-index) 0)
              unit)
            (program-index))
          0)]
      (if (< i end)
        (skip-big a g b i (array-ref b i))
        unit))))

(defstruct View
  (:lifetimes r)
  (s (& r (Slice i64))))

(define (sum-view [g : (View r)]) : i64
  (+ (array-ref g.s 4) (- (array-length g.s) 36)))

(define (put-view
  [a : (&mut (Slice i64))]
  [g : (View r)]
  [b : (& (Slice i64))]
  [i : i64]
  [v : i64]) : unit
  (set!
    (array-ref a i)
    (+ (+ (+ (+ (+ v 1) 2) 3) (sum-view g)) (array-ref b i))))

(define (skip-view
  [a : (&mut (Slice i64))]
  [_g : (View r)]
  [b : (& (Slice i64))]
  [i : i64]
  [v : i64]) : unit
  (set! (array-ref a i) (+ (+ (+ (+ (+ v 1) 2) 3) 24) (array-ref b i))))

(define (check-view) : bool
  (let
    [a (make-array i64 48)]
    [b (make-array i64 48)]
    [k : i64 0]
    (while (< k 48)
      (set! (array-ref b k) (* 3 k))
      (set! k (+ k 1)))
    (run-view (&mut a) (View (slice-view b 0 48)) (& b) 16 25)
    (set! k 0)
    (while (< k 48)
      (when
        (!=
          (array-ref a k)
          (if (< k 25)
            (+ (* 6 k) 30)
            0))
        (return false))
      (set! k (+ k 1))))
  true)

(define (run-view
  [a : (&mut (Slice i64))]
  [g : (View r)]
  [b : (& (Slice i64))]
  [n : i64]
  [end : i64]) : unit
  (foreach ([i : i64 0 n]) (put-view a g b i (array-ref b i)))
  (foreach
    ([i : i64 16 (+ 16 n)])
    (let
      [_
        (cfg
          call
          (begin
            (while (< (program-index) 0)
              unit)
            (program-index))
          0)]
      (if (< i end)
        (skip-view a g b i (array-ref b i))
        unit))))

(define (main) : i64
  (unless (check-one) (return 1))
  (unless (check-ints) (return 2))
  (unless (check-floats) (return 3))
  (unless (check-mixed) (return 4))
  (unless (check-big) (return 5))
  (unless (check-view) (return 6))
  42)