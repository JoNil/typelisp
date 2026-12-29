; #12907: a root file without a `(module ...)` line that another file imports is
; one module. A second copy would keep its own `total`.
(import state_user as user)

(define total : i64
  0)

(define (add [value : i64]) : unit
  (+= total value))

(defstruct Pair
  (left i64)
  (right i64))

(defmacro (twice [value : i64]) : i64
  `(* 2 ,value))

(define (main) : i64
  (begin
    (user.run)
    total))