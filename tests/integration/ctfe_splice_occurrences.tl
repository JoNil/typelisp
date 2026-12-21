;; One operand spliced into several contexts keeps the checked facts of each
;; splice occurrence (#12107, #12147). Every row compares the comptime value
;; with the same expression at run time and the expected value; a mismatch
;; prints the row and fails the exit.
(import stdlib.comptime)
(import stdlib.io)
(import stdlib.string)

(defmacro (row [label : Expr] [want : Expr] [value : Expr]) : Expr
  `(let
    [rt : i64 ,value]
    [ct : i64 (comptime ,value)]
    (if (and (= rt ,want) (= ct rt))
      0
      (begin
        (io.print "{}: runtime {} comptime {}\n" ,label rt ct)
        1))))

(defmacro (first [x : Expr]) : Expr
  `(+
    (cast (ann ,x : u8) : i64)
    (if (= ,x 0)
      100
      200)))

(defmacro (last [x : Expr]) : Expr
  `(+
    (if (= ,x 0)
      100
      200)
    (cast (ann ,x : u8) : i64)))

(defmacro (narrow [x : Expr]) : Expr
  `(+
    (cast (ann ,x : u8) : i64)
    (if (< ,x 0)
      100
      200)))

(defmacro (narrow-last [x : Expr]) : Expr
  `(+
    (if (< ,x 0)
      100
      200)
    (cast (ann ,x : u8) : i64)))

(defmacro (forward [x : Expr]) : Expr
  `(begin
    ,x))

(defmacro (twice [x : Expr]) : Expr
  `(+ ,x ,x))

(defmacro (shifted) : Expr
  `(match 0
    [0 (shl 1 (ann 7 : i8))]
    [_ 0]))

(defmacro (nested [x : Expr]) : Expr
  `(+
    (comptime (cast (ann ,x : u8) : i64))
    (comptime
      (if (< ,x 0)
        100
        200))))

(defmacro (retry [x : Expr]) : Expr
  `(+
    (cast (ann ,x : u8) : i64)
    (cast
      (match 0
        [0 ,x]
        [_ (ann 1 : i32)])
      : i64)))

(defmacro (repeat [x : Expr]) : Expr
  `(+
    (if false
      (cast (ann ,x : i8) : i64)
      0)
    (if (< ,x 0)
      100
      200)
    (cast (ann ,x : u8) : i64)
    (if (< ,x 0)
      100
      200)))

;; Sibling bindings of the same body.
(defmacro (local [body : Expr] [a : Expr] [b : Expr]) : Expr
  `(+
    (cast ,(comptime.expr-let-scope "x" a body) : i64)
    (cast ,(comptime.expr-let-scope "x" b body) : i64)))

;; Two match arms sharing one body under different scrutinee types.
(defmacro (arms [body : Expr]) : Expr
  (let
    [arms
      (comptime.match-arm-list-cons
        (comptime.match-arm (comptime.pattern-binding "x") body)
        (comptime.match-arm-list-empty))]
    `(+
      (cast ,(comptime.expr-match `(ann 1 : u8) arms) : i64)
      (cast ,(comptime.expr-match `(ann 1 : i64) arms) : i64))))

;; A marker reached through contextual boolean negation.
(defmacro (negate [x : Expr]) : Expr
  (let
    [n (comptime.expr-not x)]
    `(if (ann ,n : bool)
      200
      100)))

(defmacro (negated) : Expr
  (let
    [v `(< (shifted) 0)]
    [a (comptime.expr-let-scope "_t" `1 v)]
    (comptime.expr-call
      `negate
      (comptime.expr-list-cons a (comptime.expr-list-empty)))))

;; The same operand twice under one generated conditional.
(defmacro (both [x : Expr]) : Expr
  (comptime.expr-call
    `negate
    (comptime.expr-list-cons
      (comptime.expr-if `true x x)
      (comptime.expr-list-empty))))

;; A marker passed by value to a builtin argument.
(defmacro (render [x : Expr]) : Expr
  (comptime.expr-call
    `string.int->string
    (comptime.expr-list-cons x (comptime.expr-list-empty))))

(defmacro (rendered) : Expr
  (let
    [v
      `(if (< (shifted) 0)
        100
        200)]
    [a (comptime.expr-let-scope "_t" `1 v)]
    (comptime.expr-call
      `render
      (comptime.expr-list-cons a (comptime.expr-list-empty)))))

(define (main) : i64
  (let
    [bad : i64
      (+
        (row "first" 132 (first (+ 1 (shr (bit-not 0) (ann 3 : u8)))))
        (row "last" 132 (last (+ 1 (shr (bit-not 0) (ann 3 : u8)))))
        (row "narrow" 328 (narrow (shifted)))
        (row "narrow-last" 328 (narrow-last (shifted)))
        (row "forward" 328 (narrow (forward (shifted))))
        (row "forward-last" 328 (narrow-last (forward (shifted))))
        (row "repeat" 528 (repeat (forward (shifted))))
        (row "nested" 328 (nested (forward (shifted))))
        (row "retry" 256 (retry (forward (shifted))))
        (row "i8" -128 (cast (ann (shifted) : i8) : i64))
        (row "i64" 128 (cast (ann (shifted) : i64) : i64))
        (row
          "local"
          252
          (local (forward (bit-not x)) (ann 1 : u8) (ann 1 : i64)))
        (row
          "local-last"
          252
          (local (forward (bit-not x)) (ann 1 : i64) (ann 1 : u8)))
        (row "arms" 252 (arms (bit-not x)))
        (row "arms-twice" 248 (arms (twice (bit-not x))))
        (row "arms-forward" 248 (arms (twice (forward (bit-not x)))))
        (row
          "twice-local"
          400
          (twice
            (let
              [_t 1]
              (comptime
                (if (< (shifted) 0)
                  100
                  200)))))
        (row
          "local-twice"
          400
          (let
            [_t 1]
            (forward
              (twice
                (comptime
                  (if (< (shifted) 0)
                    100
                    200))))))
        (row
          "local-twice-narrow"
          656
          (let
            [_t 1]
            (forward (twice (comptime (narrow (shifted)))))))
        (row
          "twice-local-narrow"
          656
          (twice
            (let
              [_t 1]
              (comptime (narrow (shifted))))))
        (row
          "local-narrow"
          328
          (let
            [_t 1]
            (comptime (narrow (shifted)))))
        (row "negated" 200 (forward (negated)))
        (row "both" 200 (both (< (shifted) 0)))
        (row
          "rendered"
          200
          (if (string.eq (rendered) "200")
            200
            100))
        ;; Sibling bindings of one nested comptime body.
        (if (=
          (comptime
            (local (forward (comptime (bit-not x))) (ann 1 : u8) (ann 1 : i64)))
          252)
          0
          1)
        (if (=
          (comptime
            (local (forward (comptime (bit-not x))) (ann 1 : i64) (ann 1 : u8)))
          252)
          0
          1))]
    (if (= bad 0)
      42
      bad)))