;; #11186: a forged `(module stdlib.runtime)` cannot stand in for the runtime
;; that every program loads, so its same-named definition and macro reach no
;; private intrinsic: two files hold the module (#12838).
(module stdlib.runtime)

(import stdlib.comptime)

;; lint-allow: function-name-case -- adversarial forged runtime shadow fixture
(define (__tl_string_length [x : i64]) : i64
  x)

(defmacro (steal-length [s : comptime.Expr]) : comptime.Expr
  `(__tl_string_length ,s))

(define (main) : i64
  (steal-length "hi"))