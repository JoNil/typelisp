;; A comptime body is checked as run-time code and evaluated at the integer
;; types the checker gives it (#11846, #11942). Each row checks the comptime
;; value, the same expression at run time and the expected value; any
;; disagreement prints the row and fails the exit.
(import stdlib.comptime)
(import stdlib.io)
(import stdlib.string)

(defmacro (agree [label : Expr] [want : Expr] [e : Expr]) : Expr
  `(let
    [ct : i64 (comptime (cast ,e : i64))]
    [rt : i64 (cast ,e : i64)]
    (if (and (= ct ,want) (= rt ,want))
      0
      (begin
        (io.print "{}: comptime {} run {}\n" ,label ct rt)
        1))))

(defmacro (agree-raw [label : Expr] [ty : Expr] [e : Expr]) : Expr
  `(let
    [ct : i64 (comptime ,e)]
    [rt : ,ty ,e]
    (if (= ct (cast rt : i64))
      0
      (begin
        (io.print "{}: comptime {} run {}\n" ,label ct (cast rt : i64))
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

(defmacro (twice-ann-float [x : Expr]) : Expr
  `(+ (cast (ann ,x : f64) : i64) (cast (ann ,x : f32) : i64)))

(defmacro (twice-no-f32 [x : Expr]) : Expr
  `(+ (cast ,x : i64) (cast (ann ,x : f32) : i64)))

(defmacro (twice-cmp-float [x : Expr]) : Expr
  `(+
    (if (= (ann 1.0 : f64) ,x)
      1
      0)
    (if (= (ann 1.0 : f32) ,x)
      2
      0)))

(defmacro (splice-cmp [x : Expr]) : Expr
  `(+
    (if (= (ann -1 : i64) ,x)
      1
      0)
    (if (= (ann 536870911 : u32) ,x)
      2
      0)))

(defmacro (splice-cmp-lhs-rhs [x : Expr]) : Expr
  `(+
    (if (= (ann 536870911 : u32) ,x)
      1
      0)
    (if (= ,x (ann -1 : i32))
      2
      0)))

(defmacro (splice-cmp-lhs-ann [x : Expr]) : Expr
  `(+
    (cast (ann ,x : u32) : i64)
    (if (= ,x (ann -1 : i32))
      1
      0)))

(defmacro (splice-cmp-lhs-lit [x : Expr]) : Expr
  `(+
    (if (= ,x (ann 4294967295 : i64))
      1
      0)
    (if (= ,x (ann 4294967295 : u32))
      2
      0)))

(defmacro (splice-add-rhs [x : Expr]) : Expr
  `(+
    (cast (+ (ann -1 : i64) ,x) : i64)
    (cast (+ (ann 536870911 : u32) ,x) : i64)))

(defmacro (splice-add-lhs-ann [x : Expr]) : Expr
  `(+
    (cast (ann (+ ,x (ann -1 : i64)) : i64) : i64)
    (cast (ann (+ ,x (ann 536870911 : u32)) : u32) : i64)))

(defmacro (splice-add-lhs-lit [x : Expr]) : Expr
  `(+ (cast (+ ,x (ann 1 : i64)) : i64) (cast (+ ,x (ann 1 : u32)) : i64)))

(defstruct LayoutPair
  (tag u8)
  (value i64))

(defenum LayoutEnum
  (A)
  (B i64))

(define (shift-i16 [k : i16])
  (:cold) : i32
  (ann (shl 3 k) : i32))

;; Runtime parameters shadowing `size-of`/`align-of` must not poison comptime.
(define (shadow-layout [size-of : i64] [align-of : i64]) : i64
  (let
    [ct-s : i64
      (comptime
        (cast
          (+ (cast (size-of (type i64)) : i32) (shr (bit-not 0) (ann 3 : u8)))
          : i64))]
    [ct-a : i64
      (comptime
        (cast
          (+
            (cast (align-of (type LayoutPair)) : i32)
            (shr (bit-not 0) (ann 3 : u8)))
          : i64))]
    (+
      (if (= ct-s 7)
        0
        1)
      (if (= ct-a 7)
        0
        1)
      (if (= (+ size-of align-of) 3)
        0
        1))))

(define (check-match-arms) : i64
  (+
    (agree-raw "direct root bit-not u32" u32 (ann (bit-not 0) : u32))
    (agree-raw "direct root shl i32" i32 (ann (shl 1 31) : i32))
    (agree-raw "direct root sub u32" u32 (ann (- 0 1) : u32))
    (agree-raw "direct root neg u8" u8 (ann (neg 1) : u8))
    (agree-raw "direct root add i32" i32 (ann (+ 2147483647 1) : i32))
    (agree-raw
      "non-cast match bit-not u32"
      u32
      (match 0
        [0 (bit-not 0)]
        [_ (ann 1 : u32)]))
    (agree-raw
      "non-cast match shl i32"
      i32
      (match 0
        [0 (shl 1 31)]
        [_ (ann 1 : i32)]))
    (agree-raw
      "non-cast match sub u32"
      u32
      (match 0
        [0 (- 0 1)]
        [_ (ann 1 : u32)]))
    (agree-raw
      "non-cast match neg u8"
      u8
      (match 0
        [0 (neg 1)]
        [_ (ann 1 : u8)]))
    (agree-raw
      "non-cast match add i32"
      i32
      (match 0
        [0 (+ 2147483647 1)]
        [_ (ann 1 : i32)]))
    (agree-raw
      "non-cast match arm1 bit-not u32"
      u32
      (match 1
        [0 (ann 1 : u32)]
        [_ (bit-not 0)]))
    (agree-raw
      "non-cast match arm1 neg u8"
      u8
      (match 1
        [0 (ann 1 : u8)]
        [_ (neg 1)]))
    (agree-raw
      "non-cast 3-arm match u32"
      u32
      (match 0
        [0 (bit-not 0)]
        [1 (ann 1 : u32)]
        [_ (- 0 1)]))
    (agree-raw
      "non-cast 3-arm match arm2 u32"
      u32
      (match 2
        [0 (bit-not 0)]
        [1 (ann 1 : u32)]
        [_ (- 0 1)]))
    (agree-raw
      "non-cast 3-arm match arm2 i32"
      i32
      (match 2
        [0 (ann 1 : i32)]
        [1 (+ 2147483647 1)]
        [_ (shl 1 31)]))
    (agree
      "untyped 2-arm match shl i32"
      -2147483648
      (match 0
        [0 (shl 1 31)]
        [_ 1]))
    (agree
      "untyped 2-arm match add i32"
      -2147483648
      (match 0
        [0 (+ 2147483647 1)]
        [_ 1]))
    (agree
      "untyped 3-arm match shl i32"
      -2147483648
      (match 0
        [0 (shl 1 31)]
        [1 (+ 2147483647 1)]
        [_ 1]))
    (agree-raw
      "untyped match shl i64"
      i64
      (match 0
        [0 (shl 1 31)]
        [_ 1]))
    (agree-raw
      "non-cast nested match u32"
      u32
      (match 0
        [0
          (match 0
            [0 (bit-not 0)]
            [_ 2])]
        [_ (ann 1 : u32)]))
    (agree-raw
      "non-cast nested match inner-typed u8"
      u8
      (match 0
        [0
          (match 1
            [0 (ann 2 : u8)]
            [_ (neg 1)])]
        [_ 3]))
    (agree-raw
      "non-cast nested match i32"
      i32
      (match 0
        [0
          (match 0
            [0 (shl 1 31)]
            [_ (+ 2147483647 1)])]
        [_ (ann 1 : i32)]))
    (agree
      "untyped nested match i32"
      -2147483648
      (match 0
        [0
          (match 0
            [0 (+ 2147483647 1)]
            [_ 2])]
        [_ 1]))
    (agree-raw
      "match scrutinee shl i32"
      i32
      (match (shl 1 31)
        [-2147483648 (ann 7 : i32)]
        [_ (ann 0 : i32)]))))

(define (check-r1-regressions) : i64
  (+
    (if (=
      (comptime
        (let
          [x : i64 1]
          [old
            (replace!
              x
              (begin
                (set! x 99)
                2))]
          (+ (* old 10) x)))
      992)
      0
      (begin
        (io.print "replace! rhs self-mutation mismatch\n")
        1))
    (agree
      "nested comptime spliced f64 and f32"
      2
      (twice-ann-float
        (comptime
          (if (= (shr (bit-not 0) (ann 3 : u8)) -1)
            1.0
            100.0))))
    (agree
      "nested comptime spliced f64 and f32 retains kinds"
      2
      (twice-ann-float
        (comptime
          (if (=
            (if false
              (size-of (type i64))
              (shl 1 31))
            2147483648)
            1.0
            100.0))))
    (agree
      "nested comptime spliced no-expected and f32"
      2
      (twice-no-f32
        (comptime
          (if (= (shr (bit-not 0) (ann 3 : u8)) -1)
            1.0
            100.0))))
    (agree
      "nested comptime spliced cmp f64 and f32"
      3
      (twice-cmp-float
        (comptime
          (if (= (shr (bit-not 0) (ann 3 : u8)) -1)
            1.0
            100.0))))
    (agree
      "macro spliced cmp RHS i64 and u32"
      3
      (splice-cmp (shr (bit-not 0) (ann 3 : u8))))
    (agree
      "macro spliced cmp RHS u32 and LHS i32"
      3
      (splice-cmp-lhs-rhs (shr (bit-not 0) (ann 3 : u8))))
    (agree
      "macro spliced ann u32 and cmp LHS i32"
      536870912
      (splice-cmp-lhs-ann (shr (bit-not 0) (ann 3 : u8))))
    (agree
      "macro spliced cmp LHS literal i64 and u32"
      3
      (splice-cmp-lhs-lit 4294967295))
    (agree
      "macro spliced add RHS i64 and u32"
      1073741820
      (splice-add-rhs (shr (bit-not 0) (ann 3 : u8))))
    (agree
      "macro spliced add LHS ann i64 and u32"
      1073741820
      (splice-add-lhs-ann (shr (bit-not 0) (ann 3 : u8))))
    (agree
      "macro spliced add LHS literal i64 and u32"
      4294967296
      (splice-add-lhs-lit 4294967295))))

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
    [direct-nested-float : i64
      (let
        [ct-f32 : i64
          (comptime
            (let
              [f : f32 (comptime (ann 1.5 : f64))]
              (if (= f (ann 1.5 : f32))
                0
                32)))]
        [rt-f32 : i64
          (let
            [f : f32 (comptime (ann 1.5 : f64))]
            (if (= f (ann 1.5 : f32))
              0
              32))]
        [ct-f64 : i64
          (comptime
            (let
              [f : f64 (comptime (ann 1.5 : f64))]
              (if (= f (ann 1.5 : f64))
                0
                32)))]
        [rt-f64 : i64
          (let
            [f : f64 (comptime (ann 1.5 : f64))]
            (if (= f (ann 1.5 : f64))
              0
              32))]
        (if (and (= ct-f32 0) (= rt-f32 0) (= ct-f64 0) (= rt-f64 0))
          0
          1))]
    [direct-reflection : i64
      (let
        [s-ok : i64
          (comptime
            (match (comptime.type-info (type LayoutPair))
              [(comptime.TypeInfo.Struct _ _)
                (cast (+ 1 (shr (bit-not 0) (ann 3 : u8))) : i64)]
              [_ 1]))]
        [e-ok : i64
          (comptime
            (match (comptime.type-info (type LayoutEnum))
              [(comptime.TypeInfo.Enum _ _) 0]
              [_ 1]))]
        [fc : i64 (comptime (comptime.struct-field-count (type LayoutPair)))]
        (if (and (= s-ok 0) (= e-ok 0) (= fc 2))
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
        direct-nested-float
        direct-reflection
        direct-layout-queries
        (shadow-layout 1 2)
        (agree-raw
          "non-cast + u64"
          u64
          (+ (ann 0 : u64) (shr (bit-not 0) (ann 3 : u8))))
        (agree-raw
          "non-cast bit-or u32"
          u32
          (bit-or (ann 0 : u32) (shr (bit-not 0) (ann 3 : u8))))
        (agree-raw
          "non-cast - u16"
          u16
          (- (ann 0 : u16) (shr (bit-not 0) (ann 3 : u8))))
        (agree-raw
          "non-cast + u8"
          u8
          (+ (ann 0 : u8) (shr (bit-not 0) (ann 3 : u8))))
        (agree-raw
          "non-cast lhs shift + u64"
          u64
          (+ (shr (bit-not 0) (ann 3 : u8)) (ann 0 : u64)))
        (agree-raw
          "non-cast lhs shl bit-or u32"
          u32
          (bit-or (shl (bit-not 0) (ann 3 : u8)) (ann 1 : u32)))
        (agree-raw
          "non-cast bit-xor i16"
          i16
          (bit-xor (ann 0 : i16) (shr (bit-not 0) (ann 3 : u8))))
        (agree-raw
          "non-cast bit-and i32"
          i32
          (bit-and (ann 255 : i32) (shr (bit-not 0) (ann 3 : u8))))
        (agree-raw
          "non-cast * i8"
          i8
          (* (ann 2 : i8) (shr (bit-not 0) (ann 3 : u8))))
        (agree-raw
          "non-cast cmp u8"
          i64
          (if (< (ann 10 : u8) (shr (bit-not 0) (ann 3 : u8)))
            1
            0))
        (agree-raw
          "non-cast if branch u16"
          u16
          (if true
            (shr (bit-not 0) (ann 3 : u8))
            (ann 1 : u16)))
        (agree-raw
          "non-cast match arm u32"
          u32
          (match 1
            [0 (ann 1 : u32)]
            [_ (shr (bit-not 0) (ann 3 : u8))]))
        (agree-raw
          "non-cast match arm0 u32"
          u32
          (match 0
            [0 (shr (bit-not 0) (ann 3 : u8))]
            [_ (ann 1 : u32)]))
        (check-match-arms)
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
            (+ 1 (shr (bit-not 0) (ann 3 : u8)))))
        (agree
          "replace! i64 shl"
          2147483648
          (let
            [x : i64 0]
            [_ (replace! x (shl 1 31))]
            x))
        (agree
          "replace! u32 shr"
          536870911
          (let
            [x : u32 0]
            [_ (replace! x (shr 4294967295 3))]
            x))
        (agree
          "replace! i64 div"
          2147483648
          (let
            [x : i64 0]
            [_ (replace! x (/ -2147483648 -1))]
            x))
        (agree
          "replace! i64 returns old and updates"
          2147483655
          (let
            [x : i64 7]
            [old (replace! x (shl 1 31))]
            (+ old x)))
        (agree
          "replace! i64 shr bit-not"
          -1
          (let
            [x : i64 0]
            [_ (replace! x (shr (bit-not 0) (ann 3 : u8)))]
            x))
        (agree
          "replace! f32 literal"
          1
          (let
            [x : f32 1.0]
            [old (replace! x 16777217.0)]
            (if (and (= old 1.0) (= x (ann 16777216.0 : f32)))
              1
              0)))
        (check-r1-regressions)
        (let
          [a (make-array i64 (comptime (+ 2 (shr (bit-not 0) (ann 3 : u8)))))]
          [b (make-array i64 (+ 2 (shr (bit-not 0) (ann 3 : u8))))]
          [c
            (make-array
              i64
              (comptime
                (let
                  [x : i64 0]
                  [_ (replace! x (shr 4294967295 30))]
                  (cast x : i64))))]
          (if (and
            (= (array-length a) 1)
            (= (array-length b) 1)
            (= (array-length c) 3))
            0
            (begin
              (io.print
                "make-array comptime len: {} {} {}\n"
                (array-length a)
                (array-length b)
                (array-length c))
              1)))
        (if (and
          (=
            (comptime
              (string.string-ref "abcdef" (+ 2 (shr (bit-not 0) (ann 3 : u8)))))
            'b')
          (=
            (comptime (string.string-ref "0123456789" (shr 4294967295 30)))
            '3')
          (=
            (comptime
              (if (string.eq (string.int->string (shl 1 31)) "2147483648")
                1
                0))
            1)
          (=
            (comptime
              (if (string.eq
                (comptime.string-slice
                  "abcdef"
                  (+ 2 (shr (bit-not 0) (ann 3 : u8)))
                  2)
                "bc")
                1
                0))
            1)
          (=
            (comptime
              (if (string.eq
                (if (= (shr (bit-not 0) (ann 3 : u8)) -1)
                  (comptime.type-nominal-name (type LayoutPair))
                  "wrong")
                "LayoutPair")
                1
                0))
            1))
          0
          (begin
            (io.print "comptime builtin/call arg check mismatch\n")
            1)))]
    (if (= mismatches 0)
      42
      1)))