;; C reads a variadic `float` as a `double`, so a C call promotes an `f32` in the
;; tail to `f64` (#12653). A fixed `f32` parameter before the tail stays a single.
;; C side: benchmarks/c_abi_vararg_f32/baseline.c.
(import stdlib.iterator)

(unsafe
  (extern (half [x : f32]) : f32 (:symbol "tl_cabi_vararg_f32_half")))

(unsafe
  (extern (fold [count : i64] ...) : f64 (:symbol "tl_cabi_vararg_f32_fold")))

(unsafe
  (extern (fold-typed [count : i64] [value : ...f32]) : f64 (:symbol "tl_cabi_vararg_f32_fold")))

(unsafe
  (extern (mixed [fixed : f32] [rounds : i64] ...) : f64 (:symbol "tl_cabi_vararg_f32_mixed")))

(defstruct Sample
  (tag i64)
  (value f32))

(define scale : f32
  0.75)
(define failures : i64
  0)

(define (check [got : f64] [want : f64])
  (:cold) : unit
  (when (!= got want) (set! failures (+ failures 1))))

(define (fold-variable [x : f32])
  (:cold) : f64
  (unsafe
    (fold 1 x)))

(define (fold-literals)
  (:cold) : f64
  (let
    [arg (ann 1.25 : f32)]
    [arg-arg (ann -3.5 : f32)]
    (unsafe
      (fold 2 arg arg-arg))))

(define (fold-field [sample : (& Sample)])
  (:cold) : f64
  (unsafe
    (fold 1 sample.value)))

(define (fold-element [items : (& (Array f32 3))] [index : i64])
  (:cold) : f64
  (let
    [arg (array-ref items index)]
    [arg-arg (array-ref items 0)]
    (unsafe
      (fold 2 arg arg-arg))))

(define (fold-result [x : f32])
  (:cold) : f64
  (let
    [arg
      (unsafe
        (half x))]
    [arg-arg (+ x scale)]
    (unsafe
      (fold 2 arg arg-arg))))

;; An `f64` is passed unchanged, and `x` is still a single after the call.
(define (fold-both [x : f32] [y : f64])
  (:cold) : f64
  (+
    (unsafe
      (fold 3 y x y))
    (cast (* x x) : f64)))

;; More floats than either ABI has registers for.
(define (fold-many [x : f32] [y : f32])
  (:cold) : f64
  (let
    [arg
      (unsafe
        (half x))]
    (unsafe
      (fold 12 x y x y x y x y x y arg scale))))

(define (fold-typed-many [x : f32] [y : f32])
  (:cold) : f64
  (let
    [value
      (unsafe
        (half y))]
    (unsafe
      (fold-typed 11 x 1.5 y x y x y x y value x))))

(define (mixed-one [x : f32] [n : i64])
  (:cold) : f64
  (let
    [arg (> n 0)]
    (unsafe
      (mixed x 1 x arg n))))

(define (mixed-many [x : f32] [y : f32] [n : i64])
  (:cold) : f64
  (let
    [arg (> n 0)]
    [arg-arg (< n 0)]
    [arg-3 (cast n : i8)]
    [arg-4 (cast n : u16)]
    (unsafe
      (mixed y 4 x arg n y arg-arg n x arg-3 n y arg-4 n))))

(define (fold-loop [x : f32] [count : i64])
  (:cold) : f64
  (let
    [total : f64 0.0]
    [step : f32 x]
    (for [_ (iterator.range 0 count)]
      (set!
        total
        (+
          total
          (unsafe
            (fold 2 step x))))
      (set! step (+ step x)))
    total))

(define (main) : i64
  (let
    [x : f32
      (unsafe
        (half 5.0))]
    [y : f32
      (unsafe
        (half -0.25))]
    [sample : Sample (Sample 7 x)]
    [items : (Array f32 3) (array y x 6.0)]
    (check (fold-variable x) 2.5)
    (check (fold-literals) -1.0)
    (check (fold-field (& sample)) 2.5)
    (check (fold-element (& items) 1) 4.875)
    (check (fold-result x) 5.75)
    (check (fold-both x 0.5) 13.75)
    (check (fold-many x y) 6652.75)
    (check (fold-typed-many x y) 3707.875)
    (check (mixed-one x 3) 35.0)
    (check (mixed-many x y 3) 7488.5)
    (check (fold-loop x 4) 60.0)
    (if (= failures 0)
      42
      1)))