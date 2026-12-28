;; Divides by a value that is 0, or -1 under the smallest dividend, at every
;; integer width. `values.tl` runs them behind a guard and `traps.tl` without.
;;
;; The divisor never changes in a loop, so a pass that moves a divide wants to
;; move these. A guard in front of one is then all that keeps it from trapping,
;; and what the loop did before the divide has to have happened when it traps.
(import stdlib.io)
(import stdlib.iterator)

;; Quotient and remainder of `x` by `d` as q * 1000 + r, in a callee that
;; inlines. Written out, because a trap in a function a macro defines has no line.
(define (i8-of [x : i8] [d : i8]) : i64
  (+ (* (cast (/ x d) : i64) 1000) (cast (% x d) : i64)))

(define (i16-of [x : i16] [d : i16]) : i64
  (+ (* (cast (/ x d) : i64) 1000) (cast (% x d) : i64)))

(define (i32-of [x : i32] [d : i32]) : i64
  (+ (* (cast (/ x d) : i64) 1000) (cast (% x d) : i64)))

(define (i64-of [x : i64] [d : i64]) : i64
  (+ (* (cast (/ x d) : i64) 1000) (cast (% x d) : i64)))

(define (u8-of [x : u8] [d : u8]) : i64
  (+ (* (cast (/ x d) : i64) 1000) (cast (% x d) : i64)))

(define (u16-of [x : u16] [d : u16]) : i64
  (+ (* (cast (/ x d) : i64) 1000) (cast (% x d) : i64)))

(define (u32-of [x : u32] [d : u32]) : i64
  (+ (* (cast (/ x d) : i64) 1000) (cast (% x d) : i64)))

(define (u64-of [x : u64] [d : u64]) : i64
  (+ (* (cast (/ x d) : i64) 1000) (cast (% x d) : i64)))

;; LOOP: the sum of OF over `n` trips, when `d` is a divisor that cannot trap.
;; POSITIVE: the same behind `d > 0`. FROM: trips that print their number and
;; divide from trip `at` on.
(defmacro (define-divides
  [ty : Expr]
  [of : Expr]
  [loop : Expr]
  [positive : Expr]
  [from : Expr]) : Decls
  `(begin
    (define (,loop [x : ,ty] [d : ,ty] [n : i64]) : i64
      (let
        [sum : i64 0]
        (for [i (iterator.range 0 n)]
          (when
            (and (!= d (cast 0 : ,ty)) (!= d (cast -1 : ,ty)))
            (set! sum (+ sum (+ i (,of x d))))))
        sum))
    (define (,positive [x : ,ty] [d : ,ty] [n : i64]) : i64
      (let
        [sum : i64 0]
        (for [i (iterator.range 0 n)]
          (if (> d (cast 0 : ,ty))
            (set! sum (+ sum (+ (cast (/ x d) : i64) i)))
            (set! sum (- sum 1))))
        sum))
    (define (,from [x : ,ty] [d : ,ty] [at : i64] [n : i64]) : i64
      (let
        [sum : i64 0]
        (for [i (iterator.range 0 n)]
          (io.print "{}" i)
          (when (>= i at) (set! sum (+ sum (,of x d)))))
        sum))))

(define-divides i8 i8-of i8-loop i8-positive i8-from)

(define-divides i16 i16-of i16-loop i16-positive i16-from)

(define-divides i32 i32-of i32-loop i32-positive i32-from)

(define-divides i64 i64-of i64-loop i64-positive i64-from)

(define-divides u8 u8-of u8-loop u8-positive u8-from)

(define-divides u16 u16-of u16-loop u16-positive u16-from)

(define-divides u32 u32-of u32-loop u32-positive u32-from)

(define-divides u64 u64-of u64-loop u64-positive u64-from)

;; Divisors that are 0 or -1 only at the width of the divide.
(define (u8-by-256 [x : u8] [run? : bool] [n : i64]) : i64
  (let
    [sum : i64 0]
    (for [i (iterator.range 0 n)]
      (when run? (set! sum (+ sum (cast (/ x (cast 256 : u8)) : i64))))
      (set! sum (+ sum i)))
    sum))

(define (i8-by-255 [x : i8] [run? : bool] [n : i64]) : i64
  (let
    [sum : i64 0]
    (for [i (iterator.range 0 n)]
      (when run? (set! sum (+ sum (cast (/ x (cast 255 : i8)) : i64))))
      (set! sum (+ sum i)))
    sum))

(define (i16-rest-by-65535 [x : i16] [run? : bool] [n : i64]) : i64
  (let
    [sum : i64 0]
    (for [i (iterator.range 0 n)]
      (when run? (set! sum (+ sum (cast (% x (cast 65535 : i16)) : i64))))
      (set! sum (+ sum i)))
    sum))

;; A row stride that is only known at run time. The compiler guards the whole
;; rectangle with a division by it.
(define (add-rows
  [out : (&mut out (Slice i64))]
  [src : (& src (Slice i64))]
  [stride : i64]
  [rows : i64]
  [width : i64]) : unit
  (foreach
    ([y : i64 0 rows] [x : i64 0 width])
    (set!
      (array-ref out (+ (* y width) x))
      (+ (array-ref src (+ (* y stride) x)) y))))