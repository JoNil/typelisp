;; A pair of agreeing splices must still be distinguishable from a third
;; use at another width (#12147). The shift is 128 as u8 or i32, -128 as i8.
(import stdlib.io)

(define (g [comptime n : i64]) : i64
  n)

(defmacro (shifted) : Expr
  `(match 0
    [0 (shl 1 (ann 7 : i8))]
    [_ 0]))

(defmacro (narrow-pair [x : Expr]) : Expr
  `(+
    (cast (ann ,x : u8) : i64)
    (cast (ann ,x : u8) : i64)
    (if (< ,x 0)
      100
      200)))

(defmacro (wide-pair [x : Expr]) : Expr
  `(+
    (if (< ,x 0)
      100
      200)
    (if (< ,x 0)
      100
      200)
    (cast (ann ,x : u8) : i64)))

(defmacro (alternating [x : Expr]) : Expr
  `(+
    (cast (ann ,x : u8) : i64)
    (if (< ,x 0)
      100
      200)
    (cast (ann ,x : u8) : i64)
    (if (< ,x 0)
      100
      200)))

(defmacro (retry [x : Expr]) : Expr
  `(+
    (cast (ann ,x : u8) : i64)
    (cast (ann ,x : u8) : i64)
    (cast
      (match 0
        [0 ,x]
        [_ (ann 1 : i8)])
      : i64)
    (if (< ,x 0)
      100
      200)))

(defmacro (row [title : Expr] [want : Expr] [value : Expr] [specialized : Expr]) : Expr
  `(let
    [rt : i64 ,value]
    [ct : i64 (comptime ,value)]
    [spec : i64 ,specialized]
    (if (and (= rt ,want) (= ct rt) (= spec rt))
      0
      (begin
        (io.print
          "{} runtime {} comptime {} specialized {}\n"
          ,title
          rt
          ct
          spec)
        1))))

(define (main) : i64
  (let
    [errors : i64
      (+
        (row
          "narrow first"
          456
          (narrow-pair (shifted))
          (g (narrow-pair (shifted))))
        (row "wide first" 528 (wide-pair (shifted)) (g (wide-pair (shifted))))
        (row
          "explicit"
          528
          (wide-pair (shifted))
          (g (comptime (wide-pair (shifted)))))
        (row
          "alternating"
          656
          (alternating (shifted))
          (g (alternating (shifted))))
        (row "retry" 328 (retry (shifted)) (g (retry (shifted))))
        (row
          "signed"
          -128
          (cast (ann (shifted) : i8) : i64)
          (g (cast (ann (shifted) : i8) : i64)))
        (row "wide" 128 (ann (shifted) : i64) (g (ann (shifted) : i64))))]
    (if (= errors 0)
      42
      errors)))