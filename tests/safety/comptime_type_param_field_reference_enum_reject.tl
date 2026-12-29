;; The payloads of an enum name its module's own `T`, an enum that holds a
;; reference, also where a template with a type parameter `T` asks (#12853).
(import stdlib.comptime)
(import stdlib.string)

(defmacro (tag [e : Expr]) : i64
  (comptime.expr-int (string.string-length (type-key (comptime.expr-type e)))))

(defenum T
  (:lifetimes a)
  (Held (& a str))
  (Empty))

(defenum W
  (Boxed (Box (T program)))
  (None))

(define (make) : (T program)
  (Held "x"))

(define (template [comptime T : type] [x : T]) : i64
  (tag
    (let
      [w (Boxed (box (make)))]
      1)))

(define (plain) : i64
  (tag (Boxed (box (make)))))

(define (main) : i64
  (plain))