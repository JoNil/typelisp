(import stdlib.io)

;; Paired comptime-vs-runtime regression suite for CTFE static-kind and
;; scalar-family context preservation (#11846, #11942).
(defstruct FloatBox
  (val f32))

(defstruct U32Box
  (val u32))

(defstruct I8Box
  (val i8))

(define (dummy-f32) : f32
  1.0)

(define (dummy-u32) : u32
  1)

(define (dummy-i8) : i8
  1)

(define (dummy-i64) : i64
  1)

(define (size-of [x : i64]) : u32
  (cast x : u32))

(defmacro (twice [e : Expr]) : Expr
  `(+ ,e ,e))

;; README Repro 1 at top level (no macro splice): untaken Call returning f32.
(define top-repro1-ct : i64
  (cast
    (ann
      (comptime
        (if true
          (+ (+ 16777216.0 0.75) 0.75)
          (dummy-f32)))
      : f32)
    : i64))

;; README Repro 2 at top level (pure comptime): local binding + twice + ArrayRef.
(define top-repro2-ct : i64
  (comptime
    (let
      [_unused 1]
      (twice
        (cast
          (ann
            (comptime
              (if true
                (+ (+ 16777216.0 0.75) 0.75)
                (let
                  [a (make-array f32 1)]
                  (array-ref a 0))))
            : f32)
          : i64)))))

(define (check-pair [label : String] [want : i64] [ct : i64] [rt : i64]) : i64
  (if (and (= ct want) (= rt want))
    0
    (begin
      (io.print "FAIL {}: want={} ct={} rt={}\n" label want ct rt)
      1)))

(define (check-readme-repros) : i64
  (+
    (check-pair
      "repro1 top-level Call f32"
      16777216
      top-repro1-ct
      (cast
        (ann
          (if true
            (+ (+ 16777216.0 0.75) 0.75)
            (dummy-f32))
          : f32)
        : i64))
    (check-pair
      "repro1 in-fn Call f32"
      16777216
      (cast
        (ann
          (comptime
            (if true
              (+ (+ 16777216.0 0.75) 0.75)
              (dummy-f32)))
          : f32)
        : i64)
      (cast
        (ann
          (if true
            (+ (+ 16777216.0 0.75) 0.75)
            (dummy-f32))
          : f32)
        : i64))
    (check-pair
      "repro1 flipped Call f32"
      16777216
      (cast
        (ann
          (comptime
            (if false
              (dummy-f32)
              (+ (+ 16777216.0 0.75) 0.75)))
          : f32)
        : i64)
      (cast
        (ann
          (if false
            (dummy-f32)
            (+ (+ 16777216.0 0.75) 0.75))
          : f32)
        : i64))
    (check-pair
      "repro2 top-level pure comptime ArrayRef f32"
      33554432
      top-repro2-ct
      (let
        [_unused 1]
        (twice
          (cast
            (ann
              (if true
                (+ (+ 16777216.0 0.75) 0.75)
                (let
                  [a (make-array f32 1)]
                  (array-ref a 0)))
              : f32)
            : i64))))
    (check-pair
      "repro2 in-fn pure comptime ArrayRef f32"
      33554432
      (comptime
        (let
          [_unused 1]
          (twice
            (cast
              (ann
                (comptime
                  (if true
                    (+ (+ 16777216.0 0.75) 0.75)
                    (let
                      [a (make-array f32 1)]
                      (array-ref a 0))))
                : f32)
              : i64))))
      (let
        [_unused 1]
        (twice
          (cast
            (ann
              (if true
                (+ (+ 16777216.0 0.75) 0.75)
                (let
                  [a (make-array f32 1)]
                  (array-ref a 0)))
              : f32)
            : i64))))))

(define (check-struct-get-cases) : i64
  (+
    (check-pair
      "StructGet f32 direct"
      16777216
      (cast
        (ann
          (comptime
            (if true
              (+ (+ 16777216.0 0.75) 0.75)
              (let
                [s (FloatBox 1.0)]
                (__tl-project-field s val))))
          : f32)
        : i64)
      (cast
        (ann
          (if true
            (+ (+ 16777216.0 0.75) 0.75)
            (let
              [s (FloatBox 1.0)]
              (__tl-project-field s val)))
          : f32)
        : i64))
    (check-pair
      "StructGet f32 pure-comptime twice"
      33554432
      (comptime
        (let
          [_unused 1]
          (twice
            (cast
              (ann
                (comptime
                  (if true
                    (+ (+ 16777216.0 0.75) 0.75)
                    (let
                      [s (FloatBox 1.0)]
                      (__tl-project-field s val))))
                : f32)
              : i64))))
      (let
        [_unused 1]
        (twice
          (cast
            (ann
              (if true
                (+ (+ 16777216.0 0.75) 0.75)
                (let
                  [s (FloatBox 1.0)]
                  (__tl-project-field s val)))
              : f32)
            : i64))))
    (check-pair
      "StructGet u32 direct"
      536870911
      (cast
        (comptime
          (ann
            (if true
              (shr (bit-not 0) (ann 3 : u8))
              (let
                [s (U32Box 1)]
                (__tl-project-field s val)))
            : u32))
        : i64)
      (cast
        (ann
          (if true
            (shr (bit-not 0) (ann 3 : u8))
            (let
              [s (U32Box 1)]
              (__tl-project-field s val)))
          : u32)
        : i64))
    (check-pair
      "StructGet u32 pure-comptime twice"
      1073741822
      (comptime
        (let
          [_unused 1]
          (twice
            (cast
              (comptime
                (ann
                  (if true
                    (shr (bit-not 0) (ann 3 : u8))
                    (let
                      [s (U32Box 1)]
                      (__tl-project-field s val)))
                  : u32))
              : i64))))
      (let
        [_unused 1]
        (twice
          (cast
            (ann
              (if true
                (shr (bit-not 0) (ann 3 : u8))
                (let
                  [s (U32Box 1)]
                  (__tl-project-field s val)))
              : u32)
            : i64))))
    (check-pair
      "StructGet i8 pure-comptime twice"
      -256
      (comptime
        (let
          [_unused 1]
          (twice
            (cast
              (comptime
                (ann
                  (if true
                    (+ 127 1)
                    (let
                      [s (I8Box 1)]
                      (__tl-project-field s val)))
                  : i8))
              : i64))))
      (let
        [_unused 1]
        (twice
          (cast
            (ann
              (if true
                (+ 127 1)
                (let
                  [s (I8Box 1)]
                  (__tl-project-field s val)))
              : i8)
            : i64))))))

(define (check-box-cases) : i64
  (+
    (check-pair
      "BoxGet f32 pure-comptime twice"
      33554432
      (comptime
        (let
          [_unused 1]
          (twice
            (cast
              (ann
                (comptime
                  (if true
                    (+ (+ 16777216.0 0.75) 0.75)
                    (let
                      [b : (Box f32) (box 1.0)]
                      (__tl-box-place b))))
                : f32)
              : i64))))
      (let
        [_unused 1]
        (twice
          (cast
            (ann
              (if true
                (+ (+ 16777216.0 0.75) 0.75)
                (let
                  [b : (Box f32) (box 1.0)]
                  (__tl-box-place b)))
              : f32)
            : i64))))
    (check-pair
      "BoxGet u32 direct"
      536870911
      (cast
        (comptime
          (ann
            (if true
              (shr (bit-not 0) (ann 3 : u8))
              (let
                [b : (Box u32) (box 1)]
                (__tl-box-place b)))
            : u32))
        : i64)
      (cast
        (ann
          (if true
            (shr (bit-not 0) (ann 3 : u8))
            (let
              [b : (Box u32) (box 1)]
              (__tl-box-place b)))
          : u32)
        : i64))
    (check-pair
      "BoxGet u32 pure-comptime twice"
      1073741822
      (comptime
        (let
          [_unused 1]
          (twice
            (cast
              (comptime
                (ann
                  (if true
                    (shr (bit-not 0) (ann 3 : u8))
                    (let
                      [b : (Box u32) (box 1)]
                      (__tl-box-place b)))
                  : u32))
              : i64))))
      (let
        [_unused 1]
        (twice
          (cast
            (ann
              (if true
                (shr (bit-not 0) (ann 3 : u8))
                (let
                  [b : (Box u32) (box 1)]
                  (__tl-box-place b)))
              : u32)
            : i64))))
    (check-pair
      "BoxTake f32 pure-comptime twice"
      33554432
      (comptime
        (let
          [_unused 1]
          (twice
            (cast
              (ann
                (comptime
                  (if true
                    (+ (+ 16777216.0 0.75) 0.75)
                    (let
                      [b : (Box f32) (box 1.0)]
                      (deref b))))
                : f32)
              : i64))))
      (let
        [_unused 1]
        (twice
          (cast
            (ann
              (if true
                (+ (+ 16777216.0 0.75) 0.75)
                (let
                  [b : (Box f32) (box 1.0)]
                  (deref b)))
              : f32)
            : i64))))
    (check-pair
      "BoxTake u32 direct"
      536870911
      (cast
        (comptime
          (ann
            (if true
              (shr (bit-not 0) (ann 3 : u8))
              (let
                [b : (Box u32) (box 1)]
                (deref b)))
            : u32))
        : i64)
      (cast
        (ann
          (if true
            (shr (bit-not 0) (ann 3 : u8))
            (let
              [b : (Box u32) (box 1)]
              (deref b)))
          : u32)
        : i64))
    (check-pair
      "BoxTake u32 pure-comptime twice"
      1073741822
      (comptime
        (let
          [_unused 1]
          (twice
            (cast
              (comptime
                (ann
                  (if true
                    (shr (bit-not 0) (ann 3 : u8))
                    (let
                      [b : (Box u32) (box 1)]
                      (deref b)))
                  : u32))
              : i64))))
      (let
        [_unused 1]
        (twice
          (cast
            (ann
              (if true
                (shr (bit-not 0) (ann 3 : u8))
                (let
                  [b : (Box u32) (box 1)]
                  (deref b)))
              : u32)
            : i64))))))

(define (check-family-and-layout-cases) : i64
  (+
    (check-pair
      "Call u32 narrow int"
      536870911
      (cast
        (comptime
          (ann
            (if true
              (shr (bit-not 0) (ann 3 : u8))
              (dummy-u32))
            : u32))
        : i64)
      (cast
        (ann
          (if true
            (shr (bit-not 0) (ann 3 : u8))
            (dummy-u32))
          : u32)
        : i64))
    (check-pair
      "Call i8 narrow int"
      -128
      (cast
        (comptime
          (ann
            (if true
              (+ 127 1)
              (dummy-i8))
            : i8))
        : i64)
      (cast
        (ann
          (if true
            (+ 127 1)
            (dummy-i8))
          : i8)
        : i64))
    (check-pair
      "ArrayRef u32 pure-comptime twice"
      1073741822
      (comptime
        (let
          [_unused 1]
          (twice
            (cast
              (comptime
                (ann
                  (if true
                    (shr (bit-not 0) (ann 3 : u8))
                    (let
                      [a (make-array u32 1)]
                      (array-ref a 0)))
                  : u32))
              : i64))))
      (let
        [_unused 1]
        (twice
          (cast
            (ann
              (if true
                (shr (bit-not 0) (ann 3 : u8))
                (let
                  [a (make-array u32 1)]
                  (array-ref a 0)))
              : u32)
            : i64))))
    (check-pair
      "Match untaken Call f32"
      16777216
      (cast
        (ann
          (comptime
            (match 1
              [1 (+ (+ 16777216.0 0.75) 0.75)]
              [_ (dummy-f32)]))
          : f32)
        : i64)
      (cast
        (ann
          (match 1
            [1 (+ (+ 16777216.0 0.75) 0.75)]
            [_ (dummy-f32)])
          : f32)
        : i64))
    (check-pair
      "Match untaken BoxTake u32"
      536870911
      (cast
        (comptime
          (ann
            (match 1
              [1 (shr (bit-not 0) (ann 3 : u8))]
              [_
                (let
                  [b : (Box u32) (box 1)]
                  (deref b))])
            : u32))
        : i64)
      (cast
        (ann
          (match 1
            [1 (shr (bit-not 0) (ann 3 : u8))]
            [_
              (let
                [b : (Box u32) (box 1)]
                (deref b))])
          : u32)
        : i64))
    ;; Float family: explicit f32 vs f64 sibling branches.
    (check-pair
      "float family f32 sibling branch"
      16777216
      (cast
        (comptime
          (ann
            (if false
              (ann 1.0 : f32)
              (+ (+ 16777216.0 0.75) 0.75))
            : f32))
        : i64)
      (cast
        (ann
          (if false
            (ann 1.0 : f32)
            (+ (+ 16777216.0 0.75) 0.75))
          : f32)
        : i64))
    (check-pair
      "float family f64 sibling branch"
      16777217
      (cast
        (comptime
          (if false
            (ann 1.0 : f64)
            (+ (+ 16777216.0 0.75) 0.75)))
        : i64)
      (cast
        (if false
          (ann 1.0 : f64)
          (+ (+ 16777216.0 0.75) 0.75))
        : i64))
    ;; Int family: same-family i8 sibling branch under i64 comptime context.
    (check-pair
      "int family i8 sibling branch under i64 context"
      -256
      (comptime
        (let
          [_unused 1]
          (twice
            (ann
              (comptime
                (cast
                  (ann
                    (if false
                      (ann 0 : i8)
                      (+ 127 1))
                    : i8)
                  : i64))
              : i64))))
      (let
        [_unused 1]
        (twice
          (cast
            (ann
              (if false
                (ann 0 : i8)
                (+ 127 1))
              : i8)
            : i64))))
    ;; Known layout-query calls keep i64 static kind when joined with shift.
    ;; This file declares its own `size-of`, which shadows the layout query
    ;; inside comptime as at run time; ctfe_checked_types covers `size-of`.
    (check-pair
      "layout query align-of keeps i64 kind"
      2147483648
      (comptime
        (let
          [_unused 1]
          (if false
            (align-of (type FloatBox))
            (shl 1 31))))
      (let
        [_unused 1]
        (if false
          (comptime (align-of (type FloatBox)))
          (shl 1 31))))
    (check-pair
      "layout query offset-of keeps i64 kind"
      2147483648
      (comptime
        (let
          [_unused 1]
          (if false
            (offset-of (type FloatBox) val)
            (shl 1 31))))
      (let
        [_unused 1]
        (if false
          (comptime (offset-of (type FloatBox) val))
          (shl 1 31))))))

(define (check-r1-regressions) : i64
  (+
    ;; Finding 1: joining unknown (0) with untyped float (13) must not forge f64.
    (check-pair
      "unknown+float let add under f32"
      33554432
      (comptime
        (let
          [_unused 1]
          (twice
            (cast
              (ann
                (comptime
                  (if true
                    (+ (+ 16777216.0 0.75) 0.75)
                    (let
                      [x (+ (dummy-f32) 1.0)]
                      x)))
                : f32)
              : i64))))
      (let
        [_unused 1]
        (twice
          (cast
            (ann
              (if true
                (+ (+ 16777216.0 0.75) 0.75)
                (let
                  [x (+ (dummy-f32) 1.0)]
                  x))
              : f32)
            : i64))))
    (check-pair
      "unknown+float let if under f32"
      33554432
      (comptime
        (let
          [_unused 1]
          (twice
            (cast
              (ann
                (comptime
                  (if true
                    (+ (+ 16777216.0 0.75) 0.75)
                    (let
                      [x
                        (if false
                          (dummy-f32)
                          1.0)]
                      x)))
                : f32)
              : i64))))
      (let
        [_unused 1]
        (twice
          (cast
            (ann
              (if true
                (+ (+ 16777216.0 0.75) 0.75)
                (let
                  [x
                    (if false
                      (dummy-f32)
                      1.0)]
                  x))
              : f32)
            : i64))))
    ;; Finding 1: joining unknown (0) with untyped int (10) must not forge i32.
    (check-pair
      "unknown+int let add under u32"
      1073741822
      (comptime
        (let
          [_unused 1]
          (twice
            (cast
              (comptime
                (ann
                  (if true
                    (shr (bit-not 0) (ann 3 : u8))
                    (let
                      [x (+ (dummy-u32) 1)]
                      x))
                  : u32))
              : i64))))
      (let
        [_unused 1]
        (twice
          (cast
            (ann
              (if true
                (shr (bit-not 0) (ann 3 : u8))
                (let
                  [x (+ (dummy-u32) 1)]
                  x))
              : u32)
            : i64))))
    (check-pair
      "unknown+int let match arms under u32"
      1073741822
      (comptime
        (let
          [_unused 1]
          (twice
            (cast
              (comptime
                (ann
                  (if true
                    (shr (bit-not 0) (ann 3 : u8))
                    (let
                      [x
                        (match 1
                          [1 (dummy-u32)]
                          [_ 1])]
                      x))
                  : u32))
              : i64))))
      (let
        [_unused 1]
        (twice
          (cast
            (ann
              (if true
                (shr (bit-not 0) (ann 3 : u8))
                (let
                  [x
                    (match 1
                      [1 (dummy-u32)]
                      [_ 1])]
                  x))
              : u32)
            : i64))))
    (check-pair
      "unknown+int match scrutinee binder under u32"
      1073741822
      (comptime
        (let
          [_unused 1]
          (twice
            (cast
              (comptime
                (ann
                  (if true
                    (shr (bit-not 0) (ann 3 : u8))
                    (match (+ (dummy-u32) 1)
                      [x x]))
                  : u32))
              : i64))))
      (let
        [_unused 1]
        (twice
          (cast
            (ann
              (if true
                (shr (bit-not 0) (ann 3 : u8))
                (match (+ (dummy-u32) 1)
                  [x x]))
              : u32)
            : i64))))
    (check-pair
      "unknown+int let add with shl under i64"
      4294967296
      (comptime
        (let
          [_unused 1]
          (twice
            (comptime
              (ann
                (if true
                  (shl 1 31)
                  (let
                    [x (+ (dummy-i64) 1)]
                    x))
                : i64)))))
      (let
        [_unused 1]
        (twice
          (ann
            (if true
              (shl 1 31)
              (let
                [x (+ (dummy-i64) 1)]
                x))
            : i64))))
    ;; Finding 2: comptime f64 adapts to f32 without suppressing f32 context.
    (check-pair
      "comptime f64 sibling adapts to f32"
      33554432
      (comptime
        (let
          [_unused 1]
          (twice
            (cast
              (ann
                (comptime
                  (if true
                    (+ (+ 16777216.0 0.75) 0.75)
                    (comptime (ann 1.0 : f64))))
                : f32)
              : i64))))
      (let
        [_unused 1]
        (twice
          (cast
            (ann
              (if true
                (+ (+ 16777216.0 0.75) 0.75)
                (comptime (ann 1.0 : f64)))
              : f32)
            : i64))))
    (check-pair
      "comptime f64 in unknown+float let adapts to f32"
      33554432
      (comptime
        (let
          [_unused 1]
          (twice
            (cast
              (ann
                (comptime
                  (if true
                    (+ (+ 16777216.0 0.75) 0.75)
                    (let
                      [x (+ (dummy-f32) (comptime (ann 1.0 : f64)))]
                      x)))
                : f32)
              : i64))))
      (let
        [_unused 1]
        (twice
          (cast
            (ann
              (if true
                (+ (+ 16777216.0 0.75) 0.75)
                (let
                  [x (+ (dummy-f32) (comptime (ann 1.0 : f64)))]
                  x))
              : f32)
            : i64))))
    (check-pair
      "comptime f64 sibling without ctx keeps f64"
      16777217
      (cast
        (comptime
          (if false
            (comptime (ann 1.0 : f64))
            (+ (+ 16777216.0 0.75) 0.75)))
        : i64)
      (cast
        (if false
          (comptime (ann 1.0 : f64))
          (+ (+ 16777216.0 0.75) 0.75))
        : i64))
    (check-pair
      "comptime f32 sibling without ctx stays f32"
      16777216
      (cast
        (comptime
          (ann
            (if false
              (comptime (ann 1.0 : f32))
              (+ (+ 16777216.0 0.75) 0.75))
            : f32))
        : i64)
      (cast
        (ann
          (if false
            (comptime (ann 1.0 : f32))
            (+ (+ 16777216.0 0.75) 0.75))
          : f32)
        : i64))
    ;; Finding 3: top-level user (size-of 1) must not forge i64 or suppress u32.
    (check-pair
      "top-level user size-of does not suppress u32"
      1073741822
      (comptime
        (let
          [_unused 1]
          (twice
            (cast
              (comptime
                (ann
                  (if true
                    (shr (bit-not 0) (ann 3 : u8))
                    (size-of 1))
                  : u32))
              : i64))))
      (let
        [_unused 1]
        (twice
          (cast
            (ann
              (if true
                (shr (bit-not 0) (ann 3 : u8))
                (size-of 1))
              : u32)
            : i64))))))

(define (main) : i64
  (let
    [failures : i64
      (+
        (check-readme-repros)
        (+
          (check-struct-get-cases)
          (+
            (check-box-cases)
            (+ (check-family-and-layout-cases) (check-r1-regressions)))))]
    (if (= failures 0)
      42
      failures)))