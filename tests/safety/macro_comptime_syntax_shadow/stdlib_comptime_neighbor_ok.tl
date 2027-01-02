(import comptime)
(import stdlib.comptime as std_ct)

(defmacro (accept-std [x : stdlib.comptime.Expr]) : i64
  `(+ ,x 2))

(defmacro (accept-alias [x : std_ct.Expr]) : i64
  `(+ ,x 3))

(defmacro (accept-user [x : comptime.Expr]) : i64
  `(let
    [e : comptime.Expr ,x]
    e.v))

(define (main) : i64
  (+ (accept-std 10) (+ (accept-alias 10) (accept-user (comptime.Expr 17)))))