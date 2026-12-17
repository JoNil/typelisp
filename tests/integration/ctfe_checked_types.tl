;; A comptime body is checked as run-time code and evaluated at the integer
;; types the checker gives it (#11846, #11942). Each row checks the comptime
;; value, the same expression at run time and the expected value; any
;; disagreement prints the row and fails the exit.
(import stdlib.io)

(defmacro (agree [label : Expr] [want : Expr] [e : Expr]) : Expr
  `(let
    [ct : i64 (comptime (cast ,e : i64))]
    [rt : i64 (cast ,e : i64)]
    (if (and (= ct ,want) (= rt ,want))
      0
      (begin
        (io.print "{}: comptime {} run {}\n" ,label ct rt)
        1))))

(defmacro (ct [x : Expr]) : Expr
  `(comptime ,x))

;; One argument node spliced at two or three integer types: each splice keeps
;; its own type, as at run time.
(defmacro (splice-wide-narrow [x : Expr]) : Expr
  `(+ (cast (ann ,x : i64) : i64) (cast (ann ,x : u8) : i64)))

(defmacro (splice-narrow-wide [x : Expr]) : Expr
  `(+ (cast (ann ,x : u8) : i64) (cast (ann ,x : i64) : i64)))

(defmacro (splice-three [x : Expr]) : Expr
  `(+
    (cast (ann ,x : i32) : i64)
    (cast (ann ,x : u8) : i64)
    (cast (ann ,x : i64) : i64)))

;; One argument node spliced at two types, once or twice under a nested comptime
;; (also as the nested body itself): each splice keeps its own type.
(defmacro (splice-outside-nested [x : Expr]) : Expr
  `(+ (cast (ann ,x : i64) : i64) (comptime (cast (ann ,x : u8) : i64))))

(defmacro (splice-both-nested [x : Expr]) : Expr
  `(+
    (comptime (cast (ann ,x : i64) : i64))
    (comptime (cast (ann ,x : u8) : i64))))

(defmacro (splice-nested-arg [x : Expr]) : Expr
  `(+ (cast (ann ,x : u8) : i64) (cast (ann (comptime ,x) : i64) : i64)))

(defstruct LayoutPair
  (tag u8)
  (value i64))

(define (shift-i16 [k : i16])
  (:cold) : i32
  (ann (shl 3 k) : i32))

(define (main) : i64
  (let
    [direct-11846-a : i64
      (let
        [ct : i64 (comptime (ann (shl 3 (ann 15 : i16)) : i32))]
        [rt : i32 (shift-i16 15)]
        (if (and (= ct (cast rt : i64)) (= rt 98304))
          0
          1))]
    [direct-11846-b : i64
      (if (= (comptime (cast (shr (bit-not 0) (ann 3 : u8)) : i32)) -1)
        0
        1)]
    [direct-nested-bool : i64
      (let
        [ct : i64
          (comptime
            (if (comptime true)
              (ann (shl 3 (ann 15 : i16)) : i32)
              0))]
        [rt : i32
          (if (comptime true)
            (shift-i16 15)
            0)]
        (if (and (= ct (cast rt : i64)) (= ct 98304))
          0
          1))]
    [direct-layout-queries : i64
      (let
        [ct-size : i64
          (comptime
            (cast
              (+
                (cast (size-of (type i64)) : i32)
                (shr (bit-not 0) (ann 3 : u8)))
              : i64))]
        [rt-size : i64
          (cast
            (+
              (cast (comptime (size-of (type i64))) : i32)
              (shr (bit-not 0) (ann 3 : u8)))
            : i64)]
        [ct-align : i64
          (comptime
            (cast
              (+
                (cast (align-of (type LayoutPair)) : i32)
                (shr (bit-not 0) (ann 3 : u8)))
              : i64))]
        [rt-align : i64
          (cast
            (+
              (cast (comptime (align-of (type LayoutPair))) : i32)
              (shr (bit-not 0) (ann 3 : u8)))
            : i64)]
        [ct-offset : i64
          (comptime
            (cast
              (+
                (cast (offset-of (type LayoutPair) value) : i32)
                (shr (bit-not 0) (ann 3 : u8)))
              : i64))]
        [rt-offset : i64
          (cast
            (+
              (cast (comptime (offset-of (type LayoutPair) value)) : i32)
              (shr (bit-not 0) (ann 3 : u8)))
            : i64)]
        [ct-type-let : i64
          (comptime
            (let
              [t (type LayoutPair)]
              (cast
                (+ (cast (size-of t) : i32) (shr (bit-not 0) (ann 3 : u8)))
                : i64)))]
        [rt-type-let : i64
          (cast
            (+
              (cast (comptime (size-of (type LayoutPair))) : i32)
              (shr (bit-not 0) (ann 3 : u8)))
            : i64)]
        (if (and
          (= ct-size 7)
          (= rt-size 7)
          (= ct-align 7)
          (= rt-align 7)
          (= ct-offset 7)
          (= rt-offset 7)
          (= ct-type-let 15)
          (= rt-type-let 15))
          0
          1))]
    [mismatches : i64
      (+
        direct-11846-a
        direct-11846-b
        direct-nested-bool
        direct-layout-queries
        (agree
          "shift untyped left, i16 count (#11846)"
          98304
          (ann (shl 3 (ann 15 : i16)) : i32))
        (agree
          "shr bit-not 0, u8 count (#11846)"
          -1
          (cast (shr (bit-not 0) (ann 3 : u8)) : i32))
        (agree
          "count nested comptime"
          -2147483648
          (+ (shl (+ 1 0) (comptime 31)) 0))
        (agree
          "count nested comptime, if left"
          -2147483648
          (+
            (shl
              (if true
                1
                2)
              (comptime 31))
            0))
        (agree
          "count nested annotated comptime"
          -2147483648
          (+ (shl (+ 1 0) (comptime (ann 31 : i32))) 0))
        (agree
          "count nested comptime, bit-not left"
          -2147483648
          (+ (shl (bit-not 0) (comptime 31)) 0))
        (agree
          "shr count nested comptime"
          -1
          (+ (shr (- 0 1) (comptime (ann 31 : i32))) 0))
        (agree "count macro comptime" -2147483648 (+ (shl (+ 1 0) (ct 31)) 0))
        (agree
          "bit-or of shift"
          -2147483648
          (bit-or (shl (+ 1 0) (comptime 31)) 0))
        (agree
          "i64 context"
          2147483648
          (ann (+ (shl (+ 1 0) (comptime 31)) 0) : i64))
        (agree
          "typed binding"
          2147483648
          (let
            [x : i64 (+ (shl (+ 1 0) (comptime 31)) 0)]
            x))
        (agree
          "untyped binding"
          -2147483648
          (let
            [x (+ (shl (+ 1 0) (comptime 31)) 0)]
            x))
        (agree "cast operand" -2147483648 (shl (+ 1 0) (comptime 31)))
        (agree
          "computed left, u8 count (#11942)"
          0
          (+ 1 (shr (bit-not 0) (ann 3 : u8))))
        (agree
          "nested comptime left (#11942)"
          8589934592
          (shl (comptime 1073741824) 3))
        (agree
          "nested body that fails its check"
          75000000000
          (shr (comptime (* 1500000000 (ann 100 : u16))) 1))
        (agree "splice i64 then u8" 254 (splice-wide-narrow (bit-not 0)))
        (agree "splice u8 then i64" 254 (splice-narrow-wide (bit-not 0)))
        (agree "splice i32, u8, i64" 253 (splice-three (bit-not 0)))
        (agree "splice i64, nested u8" 254 (splice-outside-nested (bit-not 0)))
        (agree
          "splice nested i64, nested u8"
          254
          (splice-both-nested (bit-not 0)))
        (agree "splice u8, nested arg i64" 544 (splice-nested-arg (shl 200 1)))
        (agree
          "nested bool comptime + shift"
          98304
          (if (comptime true)
            (ann (shl 3 (ann 15 : i16)) : i32)
            0))
        (agree
          "nested bool comptime + shr"
          0
          (if (comptime true)
            (cast (+ 1 (shr (bit-not 0) (ann 3 : u8))) : i64)
            0))
        (agree
          "nested char comptime + shift"
          98304
          (if (= (comptime 'a') 'a')
            (ann (shl 3 (ann 15 : i16)) : i32)
            0))
        (agree
          "nested unit comptime + shr"
          0
          (begin
            (comptime unit)
            (+ 1 (shr (bit-not 0) (ann 3 : u8))))))]
    (if (= mismatches 0)
      42
      1)))