;; Every divide of `divides.tl` behind a guard that keeps it from trapping.
(import divides as d)
(import stdlib.io)
(import stdlib.iterator)

(define checks : i64
  0)
(define failures : i64
  0)

(define (check [name : String] [got : i64] [want : i64]) : unit
  (+= checks 1)
  (when
    (!= got want)
    (+= failures 1)
    (io.println "{}: got {} want {}" name got want)))

;; 5 trips over 100 by 7 (q 14, r 2), by 0 and by -1, and over the smallest
;; value. Trips add their number, 10 in all.
(defmacro (check-divides
  [ty : Expr]
  [name : Expr]
  [loop : Expr]
  [positive : Expr]
  [least : Expr]
  [least-by-2 : Expr]
  [minus-one : Expr]) : Expr
  `(let
    [zero : ,ty (cast (- (io.arg-count) 1) : ,ty)]
    [hundred : ,ty (+ zero (cast 100 : ,ty))]
    [least : ,ty (+ zero (cast ,least : ,ty))]
    (check ,name (,loop hundred (+ zero (cast 7 : ,ty)) 5) 70020)
    (check ,name (,loop hundred zero 5) 0)
    (check ,name (,loop least zero 5) 0)
    (check ,name (,loop least (+ zero (cast -1 : ,ty)) 5) 0)
    (check
      ,name
      (,loop least (+ zero (cast 2 : ,ty)) 5)
      (+ (* 5000 ,least-by-2) 10))
    (check ,name (,positive hundred (+ zero (cast 7 : ,ty)) 5) 80)
    (check ,name (,positive hundred zero 5) -5)
    (check ,name (,positive least zero 5) -5)
    (check ,name (,positive least (+ zero (cast -1 : ,ty)) 5) ,minus-one)))

(define (check-rows [stride : i64] [rows : i64] [width : i64]) : unit
  (let
    [src : (Array i64 64) (make-array i64 64)]
    [out : (Array i64 64) (make-array i64 64)]
    [good? : bool true]
    (for [i (iterator.range 0 64)]
      (set! (array-ref src i) (* i 3)))
    (d.add-rows (&mut out) (& src) stride rows width)
    (for [y (iterator.range 0 rows)]
      (for [x (iterator.range 0 width)]
        (when
          (!= (array-ref out (+ (* y width) x)) (+ (* 3 (+ (* y stride) x)) y))
          (set! good? false))))
    (check
      "rows"
      (if good?
        1
        0)
      1)))

(define (main) : i64
  (check-divides i8 "i8" d.i8-loop d.i8-positive -128 -64 -5)
  (check-divides i16 "i16" d.i16-loop d.i16-positive -32768 -16384 -5)
  (check-divides i32 "i32" d.i32-loop d.i32-positive -2147483648 -1073741824 -5)
  (check-divides
    i64
    "i64"
    d.i64-loop
    d.i64-positive
    -9223372036854775808
    -4611686018427387904
    -5)
  ;; Unsigned: the smallest value is 0, and -1 is the largest divisor.
  (check-divides u8 "u8" d.u8-loop d.u8-positive 0 0 10)
  (check-divides u16 "u16" d.u16-loop d.u16-positive 0 0 10)
  (check-divides u32 "u32" d.u32-loop d.u32-positive 0 0 10)
  (check-divides u64 "u64" d.u64-loop d.u64-positive 0 0 10)
  (let
    [zero : i64 (- (io.arg-count) 1)]
    [run? : bool (!= zero 0)]
    (check "256 : u8" (d.u8-by-256 (cast (+ zero 9) : u8) run? 5) 10)
    (check "255 : i8" (d.i8-by-255 (cast (+ zero -128) : i8) run? 5) 10)
    (check "255 : i8" (d.i8-by-255 (cast (+ zero 9) : i8) (not run?) 5) -35)
    (check
      "65535 : i16"
      (d.i16-rest-by-65535 (cast (+ zero -32768) : i16) run? 5)
      10)
    (check-rows (+ zero 9) 6 9)
    (check-rows (+ zero 13) 4 9)
    (check-rows zero 7 8)
    (check-rows (+ zero 1) 7 8)
    (check-rows (+ zero 9223372036854775807) 1 8)
    (check-rows (+ zero 9) 0 9))
  (io.println "{} checks, {} failures" checks failures)
  failures)