;; #9097: a returned closure that owns a move-only capture named only by a field read; the place is a macro-built field node.
(import stdlib.string)

(defmacro (read-field [receiver : Expr]) : Expr
  (comptime.expr-struct-get receiver "name"))

(defstruct Owned
  (name String))

(define (make [o : Owned]) : (-> i64)
  (lambda () : i64
    (string.string-length (& (read-field o)))))

(define (main) : i64
  0)