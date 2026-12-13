;; A user macro cannot be named unsafe, so it cannot pose as an unsafe context.
(defmacro (unsafe
  [e : Expr]) : Expr
  e)

(define (main) : i64
  (let
    [x : i64 3]
    (ptr-read (ptr-addr-of x))))