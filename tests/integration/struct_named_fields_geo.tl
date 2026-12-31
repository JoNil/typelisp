(module struct_named_fields_geo)

(import stdlib.comptime)

(defstruct Point
  (x i64)
  (y i64)
  (z i64))

(defstruct Tag
  (name String)
  (n i64))

(defmacro (def-pair [name : Expr] [t : type]) : Decls
  `(defstruct ,name
    (a ,t)
    (b ,t)))

;; Built and matched by name in templates, in and out of declaration order.
(defmacro (point-at [height : Expr]) : Expr
  `(Point [z ,height] [x 1] [y 2]))

(defmacro (raised [height : Expr] [p : Expr]) : Expr
  `(Point [z ,height] & ,p))

;; The caller's clauses, forwarded.
(defmacro (forwarded [fields : ExprClause ...]) : Expr
  `(Point ,@(comptime.expr-clause-list->expr-list fields)))

(defmacro (z-less-x [p : Expr]) : Expr
  `(match ,p
    [(Point [z height] [x] & _) (- height x)]))