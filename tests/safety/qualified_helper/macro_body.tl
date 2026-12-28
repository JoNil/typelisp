;; In a macro body, `comptime.x` and `string.x` name the imported helper beside
;; an own declaration of its bare spelling (#12843).
(import stdlib.comptime)
(import stdlib.string)

(define (expr-not [a : i64]) : i64
  a)

(define (expr-string [a : i64]) : i64
  a)

(define (string-append [a : i64] [b : i64]) : i64
  (+ a b))

(defmacro (flipped [a : Expr]) : bool
  (comptime.expr-not a))

(defmacro (greeting) : String
  (comptime.expr-string (string.append "ab" "cd")))

(define (main) : i64
  (if (and (flipped false) (string.eq (greeting) "abcd"))
    (string-append (expr-not 30) (expr-string 12))
    1))