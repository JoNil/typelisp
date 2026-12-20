;; One shared operand, different checked integer types (#12107).
(import stdlib.comptime)

(defmacro (agrees [want : Expr] [value : Expr]) : Expr
  `(let
    [rt : i64 ,value]
    [ct : i64 (comptime ,value)]
    (and (= rt ,want) (= ct rt))))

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

(defmacro (narrow-first [x : Expr]) : Expr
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

(defmacro (local [body : Expr] [a : Expr] [b : Expr]) : Expr
  `(+
    (cast ,(comptime.expr-let-scope "x" a body) : i64)
    (cast ,(comptime.expr-let-scope "x" b body) : i64)))

(define (main) : i64
  (unless (agrees 132 (first (+ 1 (shr (bit-not 0) (ann 3 : u8))))) (return 1))
  (unless (agrees 132 (last (+ 1 (shr (bit-not 0) (ann 3 : u8))))) (return 2))
  ;; The unannotated match probes i8 for the shift, then rechecks it as i32.
  (unless
    (agrees
      328
      (narrow-first
        (match 0
          [0 (shl 1 (ann 7 : i8))]
          [_ 0])))
    (return 3))
  (unless
    (agrees
      328
      (narrow-last
        (match 0
          [0 (shl 1 (ann 7 : i8))]
          [_ 0])))
    (return 4))
  (unless
    (agrees
      328
      (narrow-first
        (forward
          (match 0
            [0 (shl 1 (ann 7 : i8))]
            [_ 0]))))
    (return 5))
  (unless
    (agrees
      328
      (narrow-last
        (forward
          (match 0
            [0 (shl 1 (ann 7 : i8))]
            [_ 0]))))
    (return 6))
  (unless (agrees 528 (repeat (forward (shifted)))) (return 7))
  (unless (agrees 328 (nested (forward (shifted)))) (return 8))
  (unless (agrees -128 (cast (ann (shifted) : i8) : i64)) (return 9))
  (unless (agrees 128 (cast (ann (shifted) : i64) : i64)) (return 10))
  ;; Forwarding the same no-want marker must retain the enclosing binding.
  (unless
    (agrees 252 (local (forward (bit-not x)) (ann 1 : u8) (ann 1 : i64)))
    (return 11))
  (unless
    (agrees 252 (local (forward (bit-not x)) (ann 1 : i64) (ann 1 : u8)))
    (return 12))
  (unless (agrees 256 (retry (forward (shifted)))) (return 13))
  ;; Rechecking the same nested body under a local must keep its selected kinds.
  (unless
    (agrees
      400
      (twice
        (let
          [_t 1]
          (comptime
            (if (< (shifted) 0)
              100
              200)))))
    (return 14))
  (unless
    (agrees
      656
      (let
        [_t 1]
        (forward (twice (comptime (narrow-first (shifted)))))))
    (return 15))
  ;; Sibling bindings have equal depth but different types for the same body.
  (unless
    (=
      (comptime
        (local (forward (comptime (bit-not x))) (ann 1 : u8) (ann 1 : i64)))
      252)
    (return 16))
  (unless
    (=
      (comptime
        (local (forward (comptime (bit-not x))) (ann 1 : i64) (ann 1 : u8)))
      252)
    (return 17))
  42)