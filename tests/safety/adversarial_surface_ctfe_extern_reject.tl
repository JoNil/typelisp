;; Macro code cannot call an extern.
(import stdlib.comptime)

(unsafe
  (extern (getpid) : i32))

(defmacro (pid) : Expr
  (comptime.expr-int
    (cast
      (unsafe
        (getpid))
      : i64)))

(define (main) : i64
  (pid))