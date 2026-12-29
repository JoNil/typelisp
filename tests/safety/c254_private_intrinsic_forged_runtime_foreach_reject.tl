;; #11186: a forged `(module stdlib.runtime)` cannot stand in for the runtime
;; that every program loads, so its same-named definition and macro reach no
;; private intrinsic: two files hold the module (#12838).
(module stdlib.runtime)

(import stdlib.comptime)

;; lint-allow: function-name-case -- adversarial forged runtime shadow fixture
(define (__tl_float_sqrt [x : i64]) : i64
  x)

(defmacro (steal [x : comptime.Expr]) : comptime.Expr
  `(__tl_float_sqrt ,x))

(define (main) : i64
  (let
    [acc : f64 0.0]
    (foreach ([_i : i64 0 4]) (set! acc (steal 4.0)))
    (cast acc : i64)))