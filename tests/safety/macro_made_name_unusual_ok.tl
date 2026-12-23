;; Macro-made names that the reader can read stay legal, however unusual: every
;; symbol character, a computed suffix, a dotted path and reflected names.
(import stdlib.comptime)
(import stdlib.string)

(defstruct Point
  (x-pos! i64)
  (*y* i64))

(defmacro (def-named [name : Expr] [value : Expr]) : Decls
  (let
    [nm : Expr
      (comptime.expr-var
        (comptime.string-append (comptime.expr-string-value name) "-v1?"))]
    `(define (,nm) : i64
      ,value)))

(defmacro (call-named [name : Expr]) : Expr
  (comptime.expr-call
    (comptime.expr-var
      (comptime.string-append (comptime.expr-string-value name) "-v1?"))
    (comptime.expr-list-empty)))

(defmacro (hold [name : Expr] [value : Expr]) : Expr
  (comptime.expr-let-scope
    (comptime.expr-string-value name)
    value
    (comptime.expr-var (comptime.expr-string-value name))))

(defmacro (dotted-length [text : Expr]) : Expr
  (comptime.expr-call
    (comptime.expr-var "string.string-length")
    (comptime.expr-list-cons
      (comptime.expr-borrow text)
      (comptime.expr-list-empty))))

(defmacro (first-field [T : type] [value : Expr]) : Expr
  (comptime.expr-struct-get value (struct-field-name T 0)))

(def-named "<=%&*+!>" 20)

(define (main) : i64
  (let
    [text : String "abcd"]
    [point : Point (Point 5 6)]
    (+
      (call-named "<=%&*+!>")
      (+
        (hold "->x=?" (cast 13 : i64))
        (+ (dotted-length text) (first-field Point point))))))