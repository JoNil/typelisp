;; Reductions of a bare literal have the type of the reduction, 64-bit lanes are compared
;; by both of their halves, ranges nest in `init`, and an index is the one that was read,
;; whatever its array holds by the time it is used.
(import stdlib.iterator)

(define (max-literal [n : i64] [init : i64]) : i64
  (spmd-reduce max ([i : i64 0 n]) init 3))

(define (min-literal [n : i64] [init : i64]) : i64
  (spmd-reduce min ([i : i64 0 n]) init 3))

(define (sum-literal [n : i64] [init : i64]) : i64
  (spmd-reduce sum ([i : i64 0 n]) init 3))

(define (sum-half [n : i64] [init : f32]) : f32
  (spmd-reduce sum ([i : i64 0 n]) init 0.5))

(define (greatest [xs : (& (Slice i64))] [init : i64]) : i64
  (spmd-reduce max ([i : i64 0 (array-length xs)]) init (array-ref xs i)))

(define (least [xs : (& (Slice i64))] [init : i64]) : i64
  (spmd-reduce min ([i : i64 0 (array-length xs)]) init (array-ref xs i)))

(define (greatest-at [xs : (& (Slice i64))] [at : (& (Slice i64))] [n : i64]) : i64
  (spmd-reduce
    max
    ([i : i64 0 n])
    (array-ref xs (array-ref at 0))
    (array-ref xs (array-ref at i))))

(define (least-at [xs : (& (Slice i64))] [at : (& (Slice i64))] [n : i64]) : i64
  (spmd-reduce
    min
    ([i : i64 0 n])
    (array-ref xs (array-ref at 0))
    (array-ref xs (array-ref at i))))

;; Lanes that get wider: a gang would put each of them on the stack for that.
(define (sum-widened [xs : (& (Slice i32))] [n : i64]) : i64
  (spmd-reduce sum ([i : i64 0 n]) 0 (cast (array-ref xs i) : i64)))

(define (take-at!
  [at : (&mut (Slice i64))]
  [xs : (& (Slice i64))]
  [out : (&mut (Slice i64))]
  [n : i64]) : unit
  (foreach
    ([i : i64 0 n])
    (let
      [k : i64 (array-ref at i)]
      (set! (array-ref at i) -1)
      (set! (array-ref out i) (array-ref xs k)))))

;; No gang divides 64-bit integers, so each of these ranges is for a scalar loop.
(defmacro (after [xs : Expr] [n : Expr] [init : Expr]) : Expr
  `(spmd-reduce sum ([i : i64 0 ,n]) ,init (/ (array-ref ,xs i) 3)))

(defmacro (after-four [xs : Expr] [n : Expr] [init : Expr]) : Expr
  `(after ,xs ,n (after ,xs ,n (after ,xs ,n (after ,xs ,n ,init)))))

(define (sum-nested [xs : (& (Slice i64))] [n : i64]) : i64
  (after-four
    xs
    n
    (after-four
      xs
      n
      (after-four xs n (after-four xs n (after-four xs n (after-four xs n 1)))))))

(define (main) : i64
  (let
    [xs (make-array i64 64)]
    [at (make-array i64 64)]
    [out (make-array i64 64)]
    [edges : (Array i64 8)
      (array
        0
        -1
        4294967296
        4294967295
        -4294967296
        2147483648
        9223372036854775807
        -9223372036854775808)]
    [result : i64 42]
    (unless
      (and
        (= (max-literal 9 1) 3)
        (= (max-literal 9 5) 5)
        (= (max-literal 0 1) 1)
        (= (min-literal 9 5) 3)
        (= (min-literal 9 1) 1)
        (= (sum-literal 9 1) 28)
        (= (sum-half 9 (cast 1.0 : f32)) (cast 5.5 : f32)))
      (set! result 1))
    ;; Each pair of edges, next to each other in a gang and in its two orders.
    (for [a (iterator.range 0 8)]
      (for [b (iterator.range 0 8)]
        (let
          [x : i64 (array-ref edges a)]
          [y : i64 (array-ref edges b)]
          [more : i64
            (if (> x y)
              x
              y)]
          [less : i64
            (if (> x y)
              y
              x)]
          (for [i (iterator.range 0 64)]
            (set!
              (array-ref xs i)
              (if (= (% i 3) 0)
                x
                y))
            (set! (array-ref at i) (% (* i 37) 64)))
          (unless
            (and
              (= (greatest (& xs) x) more)
              (= (least (& xs) x) less)
              (= (greatest-at (& xs) (& at) 63) more)
              (= (least-at (& xs) (& at) 63) less))
            (set! result 2)))))
    (for [i (iterator.range 0 64)]
      (set! (array-ref xs i) (* i 1000))
      (set! (array-ref at i) (% (* i 37) 64)))
    (take-at! (&mut at) (& xs) (&mut out) 63)
    (for [i (iterator.range 0 63)]
      (unless
        (and
          (= (array-ref at i) -1)
          (= (array-ref out i) (* 1000 (% (* i 37) 64))))
        (set! result 3)))
    (let
      [narrow (make-array i32 64)]
      (for [i (iterator.range 0 64)]
        (set! (array-ref narrow i) (cast (- 2147483647 (* i 100000000)) : i32)))
      (let
        [sum : i64 0]
        (for [i (iterator.range 0 63)]
          (+= sum (cast (array-ref narrow i) : i64)))
        (unless (= (sum-widened (& narrow) 63) sum) (set! result 5))))
    (unless (= (sum-nested (& xs) 5) (+ 1 (* 24 3332))) (set! result 4))
    result))