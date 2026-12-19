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

(defmacro (splice-let-int [body : Expr]) : Expr
  `(+
    (cast ,(comptime.expr-let-scope "x" `(ann 1 : u8) body) : i64)
    (cast ,(comptime.expr-let-scope "x" `(ann 1000 : i64) body) : i64)))

(defmacro (splice-let-int-rev [body : Expr]) : Expr
  `(+
    (cast ,(comptime.expr-let-scope "x" `(ann 1000 : i64) body) : i64)
    (cast ,(comptime.expr-let-scope "x" `(ann 1 : u8) body) : i64)))

(defmacro (splice-let-float [body : Expr]) : Expr
  `(+
    (cast ,(comptime.expr-let-scope "x" `(ann 0.0 : f32) body) : i64)
    (cast ,(comptime.expr-let-scope "x" `(ann 0.0 : f64) body) : i64)))

;; PR #12123 R2 repros: nested comptime spliced under distinct let-scopes with
;; different expected types (cast/if vs ann) and bool-vs-scalar kinds conflicts.
(defmacro (splice-r2-i64-u8-cast [body : Expr]) : Expr
  `(+
    ,(comptime.expr-let-scope
      "x"
      `(ann 1 : i64)
      (comptime.expr-let-scope "y" `(ann 255 : i64) `(cast ,body : i64)))
    ,(comptime.expr-let-scope
      "x"
      `(ann 1 : i64)
      (comptime.expr-let-scope "y" `(ann 255 : u8) `(ann ,body : i64)))))

(defmacro (splice-r2-u8-i64-cast [body : Expr]) : Expr
  `(+
    ,(comptime.expr-let-scope
      "x"
      `(ann 1 : i64)
      (comptime.expr-let-scope "y" `(ann 255 : u8) `(ann ,body : i64)))
    ,(comptime.expr-let-scope
      "x"
      `(ann 1 : i64)
      (comptime.expr-let-scope "y" `(ann 255 : i64) `(cast ,body : i64)))))

(defmacro (splice-r2-i64-u8-if [body : Expr]) : Expr
  `(+
    ,(comptime.expr-let-scope
      "x"
      `(ann 1 : i64)
      (comptime.expr-let-scope
        "y"
        `(ann 255 : i64)
        `(if true
          ,body
          (ann 0 : i64))))
    ,(comptime.expr-let-scope
      "x"
      `(ann 1 : i64)
      (comptime.expr-let-scope "y" `(ann 255 : u8) `(ann ,body : i64)))))

(defmacro (splice-r2-u8-i64-if [body : Expr]) : Expr
  `(+
    ,(comptime.expr-let-scope
      "x"
      `(ann 1 : i64)
      (comptime.expr-let-scope "y" `(ann 255 : u8) `(ann ,body : i64)))
    ,(comptime.expr-let-scope
      "x"
      `(ann 1 : i64)
      (comptime.expr-let-scope
        "y"
        `(ann 255 : i64)
        `(if true
          ,body
          (ann 0 : i64))))))

(defmacro (splice-r2-f64-f32-cast [body : Expr]) : Expr
  `(+
    ,(comptime.expr-let-scope
      "x"
      `(ann 0.0 : f32)
      (comptime.expr-let-scope "y" `(ann 16777216.0 : f64) `(cast ,body : i64)))
    ,(comptime.expr-let-scope
      "x"
      `(ann 0.0 : f32)
      (comptime.expr-let-scope
        "y"
        `(ann 16777216.0 : f32)
        `(cast (ann ,body : f32) : i64)))))

(defmacro (splice-r2-f32-f64-cast [body : Expr]) : Expr
  `(+
    ,(comptime.expr-let-scope
      "x"
      `(ann 0.0 : f32)
      (comptime.expr-let-scope
        "y"
        `(ann 16777216.0 : f32)
        `(cast (ann ,body : f32) : i64)))
    ,(comptime.expr-let-scope
      "x"
      `(ann 0.0 : f32)
      (comptime.expr-let-scope "y" `(ann 16777216.0 : f64) `(cast ,body : i64)))))

(defmacro (splice-r2-f64-f32-if [body : Expr]) : Expr
  `(+
    ,(comptime.expr-let-scope
      "x"
      `(ann 0.0 : f32)
      (comptime.expr-let-scope
        "y"
        `(ann 16777216.0 : f64)
        `(cast
          (if true
            ,body
            (ann 0.0 : f32))
          : i64)))
    ,(comptime.expr-let-scope
      "x"
      `(ann 0.0 : f32)
      (comptime.expr-let-scope
        "y"
        `(ann 16777216.0 : f32)
        `(cast (ann ,body : f32) : i64)))))

(defmacro (splice-r2-f32-f64-if [body : Expr]) : Expr
  `(+
    ,(comptime.expr-let-scope
      "x"
      `(ann 0.0 : f32)
      (comptime.expr-let-scope
        "y"
        `(ann 16777216.0 : f32)
        `(cast (ann ,body : f32) : i64)))
    ,(comptime.expr-let-scope
      "x"
      `(ann 0.0 : f32)
      (comptime.expr-let-scope
        "y"
        `(ann 16777216.0 : f64)
        `(cast
          (if true
            ,body
            (ann 0.0 : f32))
          : i64)))))

(defmacro (splice-r2-bool-i64 [body : Expr]) : Expr
  `(+
    ,(comptime.expr-let-scope
      "x"
      `true
      (comptime.expr-let-scope
        "z"
        `false
        (comptime.expr-let-scope
          "y"
          `(ann 255 : i64)
          `(if ,body
            (ann 100 : i64)
            (ann 0 : i64)))))
    ,(comptime.expr-let-scope
      "x"
      `(ann 1 : i64)
      (comptime.expr-let-scope
        "z"
        `(ann 10 : i64)
        (comptime.expr-let-scope "y" `(ann 255 : u8) `(ann ,body : i64))))))

(defmacro (splice-r2-i64-bool [body : Expr]) : Expr
  `(+
    ,(comptime.expr-let-scope
      "x"
      `(ann 1 : i64)
      (comptime.expr-let-scope
        "z"
        `(ann 10 : i64)
        (comptime.expr-let-scope "y" `(ann 255 : u8) `(ann ,body : i64))))
    ,(comptime.expr-let-scope
      "x"
      `true
      (comptime.expr-let-scope
        "z"
        `false
        (comptime.expr-let-scope
          "y"
          `(ann 255 : i64)
          `(if ,body
            (ann 100 : i64)
            (ann 0 : i64)))))))

(defmacro (splice-r2-bool-f32 [body : Expr]) : Expr
  `(+
    ,(comptime.expr-let-scope
      "x"
      `true
      (comptime.expr-let-scope
        "z"
        `false
        (comptime.expr-let-scope
          "y"
          `(ann 16777216.0 : f64)
          `(if ,body
            (ann 100 : i64)
            (ann 0 : i64)))))
    ,(comptime.expr-let-scope
      "x"
      `(ann 1.0 : f32)
      (comptime.expr-let-scope
        "z"
        `(ann 10.0 : f32)
        (comptime.expr-let-scope
          "y"
          `(ann 16777216.0 : f32)
          `(cast (ann ,body : f32) : i64))))))

(defmacro (splice-r2-f32-bool [body : Expr]) : Expr
  `(+
    ,(comptime.expr-let-scope
      "x"
      `(ann 1.0 : f32)
      (comptime.expr-let-scope
        "z"
        `(ann 10.0 : f32)
        (comptime.expr-let-scope
          "y"
          `(ann 16777216.0 : f32)
          `(cast (ann ,body : f32) : i64))))
    ,(comptime.expr-let-scope
      "x"
      `true
      (comptime.expr-let-scope
        "z"
        `false
        (comptime.expr-let-scope
          "y"
          `(ann 16777216.0 : f64)
          `(if ,body
            (ann 100 : i64)
            (ann 0 : i64)))))))

(defmacro (splice-r2-outer-shadow [body : Expr]) : Expr
  (comptime.expr-let-scope
    "y"
    `(ann 255 : i64)
    `(+
      (if true
        ,body
        (ann 0 : i64))
      ,(comptime.expr-let-scope "y" `(ann 255 : u8) `(ann ,body : i64)))))

(defmacro (splice-r2-shadow-outer [body : Expr]) : Expr
  (comptime.expr-let-scope
    "y"
    `(ann 255 : i64)
    `(+
      ,(comptime.expr-let-scope "y" `(ann 255 : u8) `(ann ,body : i64))
      (if true
        ,body
        (ann 0 : i64)))))

(defmacro (twice-r3 [e : Expr]) : Expr
  `(+ ,e ,e))

(defmacro (splice-r3-cast [body : Expr]) : Expr
  `(+
    ,(comptime.expr-let-scope "y" `(ann 255 : i64) `(cast ,body : i64))
    ,(comptime.expr-let-scope "y" `(ann 255 : u8) `(cast ,body : i64))))

(defmacro (splice-r3-ann [body : Expr]) : Expr
  `(+
    ,(comptime.expr-let-scope "y" `(ann 255 : i64) `(ann ,body : i64))
    ,(comptime.expr-let-scope "y" `(ann 255 : u8) `(ann ,body : i64))))

(defmacro (splice-r3-rev-ann [body : Expr]) : Expr
  `(+
    ,(comptime.expr-let-scope "y" `(ann 255 : u8) `(ann ,body : i64))
    ,(comptime.expr-let-scope "y" `(ann 255 : i64) `(ann ,body : i64))))

(defmacro (splice-r3-shl-ann [body : Expr]) : Expr
  `(+
    ,(comptime.expr-let-scope "y" `(ann 4 : i64) `(ann ,body : i64))
    ,(comptime.expr-let-scope "y" `(ann 4 : u8) `(ann ,body : i64))))

(defmacro (splice-r3-zero-ann [body : Expr]) : Expr
  `(+
    ,(comptime.expr-let-scope "y" `(ann 0 : i64) `(ann ,body : i64))
    ,(comptime.expr-let-scope "y" `(ann 0 : u8) `(ann ,body : i64))))

(defmacro (splice-r3-f32 [body : Expr]) : Expr
  `(+
    ,(comptime.expr-let-scope
      "y"
      `(ann 16777216.0 : f64)
      `(cast (ann ,body : f32) : i64))
    ,(comptime.expr-let-scope
      "y"
      `(ann 16777216.0 : f32)
      `(cast (ann ,body : f32) : i64))))

(defmacro (splice-r3-flt-let [body : Expr]) : Expr
  `(+
    ,(comptime.expr-let-scope
      "y"
      `(ann 1 : i64)
      `(cast (ann ,body : f32) : i64))
    ,(comptime.expr-let-scope "y" `(ann 1 : u8) `(cast (ann ,body : f32) : i64))))

(defmacro (splice-r2-rollback-zero [x : Expr]) : Expr
  `(+
    (cast
      (match 0
        [0
          (begin
            (let
              [_
                (if (= ,x 0)
                  true
                  false)]
              0)
            ,x)]
        [_ (ann 1 : u32)])
      : i64)
    (cast (ann ,x : u32) : i64)))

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

;; R2-1 & match-arm retype macros: splice an expression before/within/after a
;; match whose arms 0..1 retype in either direction.
(defmacro (splice-match-retype-a0 [x : Expr]) : Expr
  `(+
    (cast (ann ,x : i32) : i64)
    (cast
      (match 0
        [0 ,x]
        [_ (ann 1 : u32)])
      : i64)))

(defmacro (splice-match-retype-a1 [x : Expr]) : Expr
  `(+
    (cast (ann ,x : i32) : i64)
    (cast
      (match 1
        [0 (ann 1 : u32)]
        [_ ,x])
      : i64)))

(defmacro (splice-match-3arm-a0 [x : Expr]) : Expr
  `(let
    [pre (cast ,x : i64)]
    [m
      (match 0
        [0 ,x]
        [1
          (begin
            (let
              [_ ,x]
              0)
            (ann 0 : u16))]
        [_ ,x])]
    [post (cast ,x : i64)]
    (+ pre (+ (cast m : i64) post))))

(defmacro (splice-match-3arm-a1 [x : Expr]) : Expr
  `(let
    [pre (cast ,x : i64)]
    [m
      (match 1
        [0
          (begin
            (let
              [_ ,x]
              0)
            (ann 0 : u16))]
        [1 ,x]
        [_ ,x])]
    [post (cast ,x : i64)]
    (+ pre (+ (cast m : i64) post))))

(defmacro (splice-nested-match-retype [x : Expr]) : Expr
  `(+
    (cast (ann ,x : i32) : i64)
    (cast
      (match 0
        [0
          (match 0
            [0 ,x]
            [_ (ann 1 : u16)])]
        [_ (ann 2 : u16)])
      : i64)))

(defmacro (splice-nested-match-outer [x : Expr]) : Expr
  `(+
    (cast (ann ,x : i32) : i64)
    (cast
      (match 0
        [0
          (match 0
            [0 ,x]
            [_ 2])]
        [_ (ann 1 : u32)])
      : i64)))

(defmacro (splice-comptime-retyped-a0 [x : Expr]) : Expr
  `(+
    (cast (ann ,x : i32) : i64)
    (cast
      (match 0
        [0
          (begin
            (comptime (cast (ann ,x : u8) : i64))
            ,x)]
        [_ (ann 1 : u32)])
      : i64)))

(defmacro (splice-comptime-retyped-a1 [x : Expr]) : Expr
  `(+
    (cast (ann ,x : i32) : i64)
    (cast
      (match 1
        [0 (ann 1 : u32)]
        [_
          (begin
            (comptime (cast (ann ,x : u8) : i64))
            ,x)])
      : i64)))

(defmacro (splice-if-in-retyped-arm [x : Expr]) : Expr
  `(+
    (cast ,x : i64)
    (cast
      (match 0
        [0
          (if true
            ,x
            0)]
        [_ (ann 0 : u16)])
      : i64)))

(defmacro (splice-retyped-match-in-if [x : Expr]) : Expr
  `(+
    (cast ,x : i64)
    (cast
      (if true
        (match 0
          [0 ,x]
          [_ (ann 0 : u16)])
        (ann 1 : u16))
      : i64)))

(defmacro (splice-if-rollback [x : Expr]) : Expr
  `(let
    [pre (cast ,x : i64)]
    [m
      (if true
        (begin
          (let
            [_ ,x]
            0)
          1)
        (ann 2 : u16))]
    [post (cast ,x : i64)]
    (+ pre (+ (cast m : i64) post))))

;; R2-2 & literal-demotion helper: splicing `a` at i64 + untyped `(= a b)`
;; forces conflict 16 so `(= a b)` runs via `ctfe-eval-binary-peers`.
(defmacro (splice-peers [a : Expr] [b : Expr]) : Expr
  `(+
    (cast (ann ,a : i64) : i64)
    (if (= ,a ,b)
      1
      0)))

;; Forces conflict 16 on `x` at u32 and u16 so `(= x (ann 8191 : u16))`
;; exercises `ctfe-int-static-kind` on match arms.
(defmacro (splice-u32-eq-u16 [x : Expr]) : Expr
  `(+
    (cast (ann ,x : u32) : i64)
    (if (= ,x (ann 8191 : u16))
      1
      0)))

;; Forces conflict 16 on `x` at i64 and i32 so `x` evaluates dynamically in
;; `(= x 0)`.
(defmacro (splice-eq-zero [x : Expr]) : Expr
  `(+
    (cast (ann ,x : i64) : i64)
    (if (= ,x 0)
      1
      0)))

;; Evaluates `e` inside a comptime body whose outer check falls back to
;; `int-kinds == 0` (`(* 1500000000 (ann 100 : u16))` fails static typing in
;; the dead branch) and compares with `e` at run time.
(defmacro (agree-fallback [label : Expr] [want : Expr] [e : Expr]) : Expr
  `(let
    [ct : i64
      (comptime
        (if false
          (cast (* 1500000000 (ann 100 : u16)) : i64)
          (cast ,e : i64)))]
    [rt : i64 (cast ,e : i64)]
    (if (and (= ct ,want) (= rt ,want))
      0
      (begin
        (io.print "{}: comptime {} run {}\n" ,label ct rt)
        1))))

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

(define (check-r2-and-audit-regressions) : i64
  (+
    ;; R2-1: undo-log rollback across match arm 0..1 retyping preserves pre-match
    ;; kinds and marks conflict 16 instead of overwriting.
    (agree
      "R2-1 match arm0 retype splice"
      536870910
      (splice-match-retype-a0 (shr (bit-not 0) (ann 3 : u8))))
    (agree
      "R2-1 match arm1 retype splice"
      536870910
      (splice-match-retype-a1 (shr (bit-not 0) (ann 3 : u8))))
    (agree
      "match 3-arm retype arm0 pre/mid/post splice"
      8189
      (splice-match-3arm-a0 (shr (bit-not 0) (ann 3 : u8))))
    (agree
      "match 3-arm retype arm1 pre/mid/post splice"
      8189
      (splice-match-3arm-a1 (shr (bit-not 0) (ann 3 : u8))))
    (agree
      "nested match inner retype splice"
      8190
      (splice-nested-match-retype (shr (bit-not 0) (ann 3 : u8))))
    (agree
      "nested match outer retype splice"
      536870910
      (splice-nested-match-outer (shr (bit-not 0) (ann 3 : u8))))
    (agree
      "comptime inside retyped match arm0"
      536870910
      (splice-comptime-retyped-a0 (shr (bit-not 0) (ann 3 : u8))))
    (agree
      "comptime inside retyped match arm1"
      536870910
      (splice-comptime-retyped-a1 (shr (bit-not 0) (ann 3 : u8))))
    (agree
      "if inside retyped match arm"
      8190
      (splice-if-in-retyped-arm (shr (bit-not 0) (ann 3 : u8))))
    (agree
      "retyped match inside if"
      8190
      (splice-retyped-match-in-if (shr (bit-not 0) (ann 3 : u8))))
    (agree
      "standalone if rollback with pre/post splice"
      -1
      (splice-if-rollback (shr (bit-not 0) (ann 3 : u8))))
    ;; R2-2: untyped non-literal LHS forwards i32 to RHS in binary peers.
    (agree
      "R2-2 peers untyped add vs shl i16-15"
      98304
      (splice-peers (+ 98304 0) (shl 1 (ann 15 : i16))))
    (agree
      "R2-2 peers untyped add vs shl i16-16 (no trap)"
      98304
      (splice-peers (+ 98304 0) (shl 1 (ann 16 : i16))))
    (agree
      "R2-2 peers neg vs shl i16-16"
      -98304
      (splice-peers (neg 98304) (shl 1 (ann 16 : i16))))
    (agree
      "R2-2 peers bit-not vs shl i16-16"
      -1
      (splice-peers (bit-not 0) (shl 1 (ann 16 : i16))))
    ;; Audit (c1): non-literal wrappers demote literal kind to untyped.
    (agree
      "peers begin literal demotes to untyped"
      98304
      (let
        [_a : i64 0]
        (splice-peers
          (begin
            (set! _a 1)
            98304)
          (shl 1 (ann 15 : i16)))))
    (agree
      "peers unsafe literal demotes to untyped"
      98304
      (splice-peers
        (unsafe
          (when
            false
            (let
              [_ (int->ptr (cast 0 : u64) : (Ptr i64))]
              unit))
          98304)
        (shl 1 (ann 16 : i16))))
    (agree
      "peers let literal demotes to untyped"
      98304
      (splice-peers
        (let
          [_ 0]
          98304)
        (shl 1 (ann 16 : i16))))
    (agree
      "peers if literal demotes to untyped"
      98304
      (splice-peers
        (if true
          98304
          0)
        (shl 1 (ann 16 : i16))))
    (agree
      "peers match literal demotes to untyped"
      98304
      (splice-peers
        (match 0
          [_ 98304])
        (shl 1 (ann 16 : i16))))
    (agree
      "shl begin literal demotes to untyped i32"
      128
      (let
        [_a : i64 0]
        (splice-eq-zero
          (shl
            (begin
              (set! _a 1)
              1)
            (ann 7 : i8)))))
    (agree
      "shl begin literal i16-16 no trap"
      65536
      (let
        [_a : i64 0]
        (splice-eq-zero
          (shl
            (begin
              (set! _a 1)
              1)
            (ann 16 : i16)))))
    (agree
      "shl unsafe literal i16-16 no trap"
      65536
      (splice-eq-zero
        (shl
          (unsafe
            (when
              false
              (let
                [_ (int->ptr (cast 0 : u64) : (Ptr i64))]
                unit))
            1)
          (ann 16 : i16))))
    ;; Audit (c2): ctfe-int-static-kind for literal-LHS shift, 3-arm div, replace!.
    (agree-fallback
      "static-kind match arm with shl literal u16"
      8191
      (match 0
        [0 (shr (bit-not 0) (ann 3 : u8))]
        [_ (shl 1 (ann 15 : u16))]))
    (agree-fallback
      "static-kind 3-arm match with div arm0 and u16 arm1"
      8191
      (match 2
        [0 (/ 4 2)]
        [1 (shl 1 (ann 15 : u16))]
        [_ (shr (bit-not 0) (ann 3 : u8))]))
    (agree-fallback
      "static-kind match with replace! u16 arm"
      8191
      (let
        [x : u16 0]
        (match 0
          [0 (shr (bit-not 0) (ann 3 : u8))]
          [_ (replace! x 2)])))
    (agree
      "static-kind spliced match shl literal u16"
      536870912
      (splice-u32-eq-u16
        (match 0
          [0 (shr (bit-not 0) (ann 3 : u8))]
          [_ (shl 1 (ann 15 : u16))])))
    (agree
      "static-kind spliced 3-arm match div and u16"
      536870912
      (splice-u32-eq-u16
        (match 2
          [0 (/ 4 2)]
          [1 (shl 1 (ann 15 : u16))]
          [_ (shr (bit-not 0) (ann 3 : u8))])))
    ;; Audit (c3): nested comptime uses in-context evaluation even when outer
    ;; int-kinds == 0 (fallback path).
    (agree-fallback
      "nested comptime in-context i64 fallback"
      0
      (if (< (comptime 2147483648) 0)
        1
        0))
    (agree-fallback
      "nested comptime ann u8 in-context fallback"
      256
      (+ (comptime (ann 255 : u8)) 1))))

(define (check-pr-r1-regressions) : i64
  (+
    (agree
      "checked float if f32"
      16777216
      (if true
        16777217.0
        (ann 0.0 : f32)))
    (agree
      "checked float match f32"
      16777216
      (match 0
        [0 (+ 16777216.0 1.0)]
        [_ (ann 0.0 : f32)]))
    (let
      [ct-x
        (comptime
          (if true
            16777217.0
            (ann 0.0 : f32)))]
      [rt-x
        (if true
          16777217.0
          (ann 0.0 : f32))]
      [ct (cast ct-x : i64)]
      [rt (cast rt-x : i64)]
      (if (and (= ct 16777216) (= rt 16777216))
        0
        (begin
          (io.print
            "checked float let unannotated f32: comptime {} run {}\n"
            ct
            rt)
          1)))
    (let
      [ct
        (comptime
          (=
            (if true
              16777217.0
              (ann 0.0 : f32))
            (ann 16777216.0 : f32)))]
      [rt
        (=
          (if true
            16777217.0
            (ann 0.0 : f32))
          (ann 16777216.0 : f32))]
      (if (and ct rt)
        0
        (begin
          (io.print "checked float eq f32 mismatch\n")
          1)))
    (agree
      "macro spliced float add f64 and f32"
      33554433
      (twice-ann-float (+ 16777216.0 1.0)))
    (agree
      "macro spliced float if f64 and f32"
      33554433
      (twice-ann-float
        (if true
          16777217.0
          0.0)))
    (agree
      "macro spliced float neg f64 and f32"
      -33554433
      (twice-ann-float (neg 16777217.0)))
    (agree
      "macro spliced float no-expected and f32"
      33554433
      (twice-no-f32 (+ 16777216.0 1.0)))
    (agree
      "macro spliced float let-scope if"
      33554433
      (splice-let-float
        (if true
          16777217.0
          x)))
    (agree
      "macro spliced float let-scope match"
      33554433
      (splice-let-float
        (match 0
          [0 (+ 16777216.0 1.0)]
          [_ x])))
    (let
      [ct
        (comptime
          (splice-let-float
            (comptime
              (if true
                16777217.0
                x))))]
      [rt
        (splice-let-float
          (if true
            16777217.0
            x))]
      (if (and (= ct 33554433) (= rt 33554433))
        0
        (begin
          (io.print
            "nested comptime let-scope float: comptime {} run {}\n"
            ct
            rt)
          1)))
    (let
      [ct (comptime (splice-let-int (comptime (+ x 0))))]
      [rt (splice-let-int (+ x 0))]
      (if (and (= ct 1001) (= rt 1001))
        0
        (begin
          (io.print
            "nested comptime let-scope u8/i64: comptime {} run {}\n"
            ct
            rt)
          1)))
    (let
      [ct (comptime (splice-let-int-rev (comptime (+ x 0))))]
      [rt (splice-let-int-rev (+ x 0))]
      (if (and (= ct 1001) (= rt 1001))
        0
        (begin
          (io.print
            "nested comptime let-scope i64/u8: comptime {} run {}\n"
            ct
            rt)
          1)))
    (agree
      "inferred f32 let replace!"
      33554436
      (let
        [x
          (if true
            16777217.0
            (ann 0.0 : f32))]
        [old (replace! x 16777219.0)]
        (+ (cast old : i64) (cast x : i64))))
    (agree-fallback
      "fallback checked float if f32"
      16777216
      (if true
        16777217.0
        (ann 0.0 : f32)))
    (agree-fallback
      "fallback checked float match f32"
      16777216
      (match 0
        [0 (+ 16777216.0 1.0)]
        [_ (ann 0.0 : f32)]))))

(define (check-pr-r2-regressions) : i64
  (+
    (let
      [ct
        (comptime
          (splice-r2-i64-u8-cast
            (comptime
              (if (= (+ y 1) 0)
                x
                (+ x 10)))))]
      [rt
        (splice-r2-i64-u8-cast
          (if (= (+ y 1) 0)
            x
            (+ x 10)))]
      (if (and (= ct 12) (= rt 12))
        0
        (begin
          (io.print "r2 i64/u8 cast: comptime {} run {}\n" ct rt)
          1)))
    (let
      [ct
        (comptime
          (splice-r2-u8-i64-cast
            (comptime
              (if (= (+ y 1) 0)
                x
                (+ x 10)))))]
      [rt
        (splice-r2-u8-i64-cast
          (if (= (+ y 1) 0)
            x
            (+ x 10)))]
      (if (and (= ct 12) (= rt 12))
        0
        (begin
          (io.print "r2 u8/i64 cast: comptime {} run {}\n" ct rt)
          1)))
    (let
      [ct
        (comptime
          (splice-r2-i64-u8-if
            (comptime
              (if (= (+ y 1) 0)
                x
                (+ x 10)))))]
      [rt
        (splice-r2-i64-u8-if
          (if (= (+ y 1) 0)
            x
            (+ x 10)))]
      (if (and (= ct 12) (= rt 12))
        0
        (begin
          (io.print "r2 i64/u8 if: comptime {} run {}\n" ct rt)
          1)))
    (let
      [ct
        (comptime
          (splice-r2-u8-i64-if
            (comptime
              (if (= (+ y 1) 0)
                x
                (+ x 10)))))]
      [rt
        (splice-r2-u8-i64-if
          (if (= (+ y 1) 0)
            x
            (+ x 10)))]
      (if (and (= ct 12) (= rt 12))
        0
        (begin
          (io.print "r2 u8/i64 if: comptime {} run {}\n" ct rt)
          1)))
    (let
      [ct
        (comptime
          (splice-r2-f64-f32-cast
            (comptime
              (if (= (+ y 1.0) y)
                x
                (+ x 10.0)))))]
      [rt
        (splice-r2-f64-f32-cast
          (if (= (+ y 1.0) y)
            x
            (+ x 10.0)))]
      (if (and (= ct 10) (= rt 10))
        0
        (begin
          (io.print "r2 f64/f32 cast: comptime {} run {}\n" ct rt)
          1)))
    (let
      [ct
        (comptime
          (splice-r2-f32-f64-cast
            (comptime
              (if (= (+ y 1.0) y)
                x
                (+ x 10.0)))))]
      [rt
        (splice-r2-f32-f64-cast
          (if (= (+ y 1.0) y)
            x
            (+ x 10.0)))]
      (if (and (= ct 10) (= rt 10))
        0
        (begin
          (io.print "r2 f32/f64 cast: comptime {} run {}\n" ct rt)
          1)))
    (let
      [ct
        (comptime
          (splice-r2-f64-f32-if
            (comptime
              (if (= (+ y 1.0) y)
                x
                (+ x 10.0)))))]
      [rt
        (splice-r2-f64-f32-if
          (if (= (+ y 1.0) y)
            x
            (+ x 10.0)))]
      (if (and (= ct 10) (= rt 10))
        0
        (begin
          (io.print "r2 f64/f32 if: comptime {} run {}\n" ct rt)
          1)))
    (let
      [ct
        (comptime
          (splice-r2-f32-f64-if
            (comptime
              (if (= (+ y 1.0) y)
                x
                (+ x 10.0)))))]
      [rt
        (splice-r2-f32-f64-if
          (if (= (+ y 1.0) y)
            x
            (+ x 10.0)))]
      (if (and (= ct 10) (= rt 10))
        0
        (begin
          (io.print "r2 f32/f64 if: comptime {} run {}\n" ct rt)
          1)))
    (let
      [ct
        (comptime
          (splice-r2-bool-i64
            (comptime
              (if (= (+ y 1) 0)
                x
                z))))]
      [rt
        (splice-r2-bool-i64
          (if (= (+ y 1) 0)
            x
            z))]
      (if (and (= ct 1) (= rt 1))
        0
        (begin
          (io.print "r2 bool/i64 nested: comptime {} run {}\n" ct rt)
          1)))
    (let
      [ct
        (comptime
          (splice-r2-i64-bool
            (comptime
              (if (= (+ y 1) 0)
                x
                z))))]
      [rt
        (splice-r2-i64-bool
          (if (= (+ y 1) 0)
            x
            z))]
      (if (and (= ct 1) (= rt 1))
        0
        (begin
          (io.print "r2 i64/bool nested: comptime {} run {}\n" ct rt)
          1)))
    (agree
      "r2 bool/i64 flat"
      1
      (splice-r2-bool-i64
        (if (= (+ y 1) 0)
          x
          z)))
    (agree
      "r2 i64/bool flat"
      1
      (splice-r2-i64-bool
        (if (= (+ y 1) 0)
          x
          z)))
    (let
      [ct
        (comptime
          (splice-r2-bool-f32
            (comptime
              (if (= (+ y 1.0) y)
                x
                z))))]
      [rt
        (splice-r2-bool-f32
          (if (= (+ y 1.0) y)
            x
            z))]
      (if (and (= ct 1) (= rt 1))
        0
        (begin
          (io.print "r2 bool/f32 nested: comptime {} run {}\n" ct rt)
          1)))
    (let
      [ct
        (comptime
          (splice-r2-f32-bool
            (comptime
              (if (= (+ y 1.0) y)
                x
                z))))]
      [rt
        (splice-r2-f32-bool
          (if (= (+ y 1.0) y)
            x
            z))]
      (if (and (= ct 1) (= rt 1))
        0
        (begin
          (io.print "r2 f32/bool nested: comptime {} run {}\n" ct rt)
          1)))
    (agree
      "r2 bool/f32 flat"
      1
      (splice-r2-bool-f32
        (if (= (+ y 1.0) y)
          x
          z)))
    (agree
      "r2 f32/bool flat"
      1
      (splice-r2-f32-bool
        (if (= (+ y 1.0) y)
          x
          z)))
    (let
      [ct
        (comptime
          (splice-r2-outer-shadow
            (comptime
              (if (= (+ y 1) 0)
                (ann 1 : i64)
                (ann 11 : i64)))))]
      [rt
        (splice-r2-outer-shadow
          (if (= (+ y 1) 0)
            (ann 1 : i64)
            (ann 11 : i64)))]
      (if (and (= ct 12) (= rt 12))
        0
        (begin
          (io.print "r2 outer/shadow: comptime {} run {}\n" ct rt)
          1)))
    (let
      [ct
        (comptime
          (splice-r2-shadow-outer
            (comptime
              (if (= (+ y 1) 0)
                (ann 1 : i64)
                (ann 11 : i64)))))]
      [rt
        (splice-r2-shadow-outer
          (if (= (+ y 1) 0)
            (ann 1 : i64)
            (ann 11 : i64)))]
      (if (and (= ct 12) (= rt 12))
        0
        (begin
          (io.print "r2 shadow/outer: comptime {} run {}\n" ct rt)
          1)))
    (agree
      "r2 undo rollback over non-scalar zero"
      1073741822
      (splice-r2-rollback-zero (shr (bit-not 0) (ann 3 : u8))))))

(define (check-pr-r3-regressions) : i64
  (+
    (let
      [ct (comptime (splice-r3-cast (comptime (+ 1 y))))]
      [rt (splice-r3-cast (+ 1 y))]
      (if (and (= ct 256) (= rt 256))
        0
        (begin
          (io.print "r3 spliced (+ 1 y) cast: ct {} rt {}\n" ct rt)
          1)))
    (let
      [ct (comptime (splice-r3-ann (comptime (+ 1 y))))]
      [rt (splice-r3-cast (+ 1 y))]
      (if (and (= ct 256) (= rt 256))
        0
        (begin
          (io.print "r3 spliced (+ 1 y) ann: ct {} rt {}\n" ct rt)
          1)))
    (let
      [ct (comptime (splice-r3-rev-ann (comptime (+ 1 y))))]
      [rt (splice-r3-cast (+ 1 y))]
      (if (and (= ct 256) (= rt 256))
        0
        (begin
          (io.print "r3 spliced (+ 1 y) rev ann: ct {} rt {}\n" ct rt)
          1)))
    (let
      [ct
        (comptime
          (splice-r3-cast
            (comptime
              (match 0
                [0 (+ 1 255)]
                [_ y]))))]
      [rt
        (splice-r3-cast
          (match 0
            [0 (+ 1 255)]
            [_ y]))]
      (if (and (= ct 256) (= rt 256))
        0
        (begin
          (io.print "r3 spliced match cast: ct {} rt {}\n" ct rt)
          1)))
    (let
      [ct
        (comptime
          (splice-r3-ann
            (comptime
              (match 0
                [0 (+ 1 255)]
                [_ y]))))]
      [rt
        (splice-r3-cast
          (match 0
            [0 (+ 1 255)]
            [_ y]))]
      (if (and (= ct 256) (= rt 256))
        0
        (begin
          (io.print "r3 spliced match ann: ct {} rt {}\n" ct rt)
          1)))
    (let
      [ct
        (comptime
          (splice-r3-rev-ann
            (comptime
              (match 0
                [0 (+ 1 255)]
                [_ y]))))]
      [rt
        (splice-r3-cast
          (match 0
            [0 (+ 1 255)]
            [_ y]))]
      (if (and (= ct 256) (= rt 256))
        0
        (begin
          (io.print "r3 spliced match rev ann: ct {} rt {}\n" ct rt)
          1)))
    (let
      [ct
        (comptime
          (splice-r3-ann
            (comptime
              (let
                [z
                  (if true
                    1
                    y)]
                (+ z 255)))))]
      [rt
        (splice-r3-cast
          (let
            [z
              (if true
                1
                y)]
            (+ z 255)))]
      (if (and (= ct 256) (= rt 256))
        0
        (begin
          (io.print "r3 spliced if let: ct {} rt {}\n" ct rt)
          1)))
    (let
      [ct (comptime (splice-r3-shl-ann (comptime (shl 16 y))))]
      [rt (splice-r3-shl-ann (shl 16 y))]
      (if (and (= ct 512) (= rt 512))
        0
        (begin
          (io.print "r3 spliced shl lit: ct {} rt {}\n" ct rt)
          1)))
    (let
      [ct (comptime (splice-r3-shl-ann (comptime (shl (ann 16 : u8) y))))]
      [rt
        (+
          (cast
            (let
              [y : i64 4]
              (shl (ann 16 : u8) y))
            : i64)
          (cast
            (let
              [y : u8 4]
              (shl (ann 16 : u8) y))
            : i64))]
      (if (and (= ct 0) (= rt 0))
        0
        (begin
          (io.print "r3 spliced shl u8: ct {} rt {}\n" ct rt)
          1)))
    (let
      [ct
        (comptime
          (splice-r3-shl-ann
            (comptime
              (let
                [z (shl 16 y)]
                z))))]
      [rt
        (+
          (cast
            (let
              [y : i64 4]
              [z (shl 16 y)]
              z)
            : i64)
          (cast
            (let
              [y : u8 4]
              [z (shl 16 y)]
              z)
            : i64))]
      (if (and (= ct 256) (= rt 256))
        0
        (begin
          (io.print "r3 spliced shl let: ct {} rt {}\n" ct rt)
          1)))
    (let
      [ct (comptime (splice-r3-zero-ann (comptime (bit-not y))))]
      [rt
        (+
          (cast
            (let
              [y : i64 0]
              (bit-not y))
            : i64)
          (cast
            (let
              [y : u8 0]
              (bit-not y))
            : i64))]
      (if (and (= ct 254) (= rt 254))
        0
        (begin
          (io.print "r3 spliced bit-not: ct {} rt {}\n" ct rt)
          1)))
    (let
      [ct (comptime (splice-r3-f32 (comptime (+ (+ 0.75 y) 0.75))))]
      [rt (splice-r3-f32 (cast (+ (+ 0.75 y) 0.75) : f32))]
      (if (and (= ct 33554434) (= rt 33554434))
        0
        (begin
          (io.print "r3 spliced float f32 ctx: ct {} rt {}\n" ct rt)
          1)))
    (let
      [ct
        (comptime
          (splice-r3-flt-let
            (comptime
              (let
                [x 0.75]
                (if (= y 1)
                  (+ (+ 16777216.0 x) x)
                  0.0)))))]
      [rt
        (splice-r3-flt-let
          (cast
            (let
              [x 0.75]
              (if (= y 1)
                (+ (+ 16777216.0 x) x)
                0.0))
            : f32))]
      (if (and (= ct 33554436) (= rt 33554436))
        0
        (begin
          (io.print "r3 spliced float let f32 ctx: ct {} rt {}\n" ct rt)
          1)))
    (let
      [ct (comptime (twice-r3 (comptime (+ 1 (ann 255 : u8)))))]
      [rt (twice-r3 (cast (+ 1 (ann 255 : u8)) : i64))]
      (if (and (= ct 0) (= rt 0))
        0
        (begin
          (io.print "r3 twice non-local nested u8: ct {} rt {}\n" ct rt)
          1)))
    (let
      [ct
        (comptime
          (twice-r3
            (comptime
              (cast
                (if true
                  256
                  (comptime (ann 1 : u8)))
                : i64))))]
      [rt
        (twice-r3
          (cast
            (if true
              256
              (comptime (ann 1 : u8)))
            : i64))]
      (if (and (= ct 512) (= rt 512))
        0
        (begin
          (io.print "r3 twice nested comptime in if: ct {} rt {}\n" ct rt)
          1)))
    (let
      [ct
        (comptime
          (twice-r3
            (comptime
              (cast
                (match 0
                  [0 256]
                  [_ (comptime (ann 1 : u8))])
                : i64))))]
      [rt
        (twice-r3
          (cast
            (match 0
              [0 256]
              [_ (comptime (ann 1 : u8))])
            : i64))]
      (if (and (= ct 512) (= rt 512))
        0
        (begin
          (io.print "r3 twice nested comptime in match: ct {} rt {}\n" ct rt)
          1)))
    (let
      [ct (comptime (twice-r3 (comptime (+ 256 (comptime (ann 1 : u8))))))]
      [rt (twice-r3 (+ 256 (comptime (ann 1 : u8))))]
      (if (and (= ct 514) (= rt 514))
        0
        (begin
          (io.print "r3 twice nested comptime in add: ct {} rt {}\n" ct rt)
          1)))
    (let
      [ct
        (comptime
          (twice-r3
            (comptime
              (let
                [z (comptime (ann 1 : u8))]
                (+ z 255)))))]
      [rt
        (twice-r3
          (let
            [z (comptime (ann 1 : u8))]
            (+ z 255)))]
      (if (and (= ct 512) (= rt 512))
        0
        (begin
          (io.print "r3 twice nested comptime in let: ct {} rt {}\n" ct rt)
          1)))
    (let
      [ct
        (comptime
          (twice-r3
            (comptime
              (cast
                (if true
                  16777217.0
                  (comptime (ann 1.0 : f32)))
                : i64))))]
      [rt
        (twice-r3
          (cast
            (if true
              16777217.0
              (comptime (ann 1.0 : f32)))
            : i64))]
      (if (and (= ct 33554432) (= rt 33554432))
        0
        (begin
          (io.print "r3 twice nested f32 comptime in if: ct {} rt {}\n" ct rt)
          1)))))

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
          (shr (comptime (* (ann 1500000000 : i64) (ann 100 : u16))) 1))
        (agree
          "nested body that fails its check (narrow rhs)"
          11776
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
        (check-r2-and-audit-regressions)
        (check-pr-r1-regressions)
        (check-pr-r2-regressions)
        (check-pr-r3-regressions)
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