;; A struct's field names its module's own `T`, which holds a reference, also
;; where a template with a type parameter `T` asks about that struct (#12853).
(import stdlib.comptime)
(import stdlib.string)

(defmacro (tag [e : Expr]) : i64
  (comptime.expr-int (string.string-length (type-key (comptime.expr-type e)))))

(defstruct T
  (:lifetimes a)
  (r (& a str)))

(defstruct W
  (t (T program)))

(define (make) : (T program)
  (T "x"))

(define (template [comptime T : type] [x : T]) : i64
  (tag (W (make))))

(define (plain) : i64
  (tag (W (make))))

(define (main) : i64
  (plain))