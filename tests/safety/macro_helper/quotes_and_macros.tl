;; Heads in templates, in unquotes, in syntax quoted twice and in another macro's
;; output keep their own meaning beside own functions with helper names (#12877).
(import stdlib.comptime)
(import stdlib.string as text)

(define (append [a : i64] [b : i64]) : i64
  (+ a b))

(defmacro (helper-size) : i64
  `(string-length ,(comptime.expr-string (text.append "abc" "de"))))

(defmacro (quoted [a : Expr]) : i64
  `(append ,a ,(comptime.expr-int (string-length (text.append "ab" "c")))))

(defmacro (outer [a : Expr]) : i64
  (let
    [deep : Expr
      `(append `(append ,(comptime.expr-int (text.string-length "ab"))) 1)]
    (match deep
      [(comptime.Expr.Call _ items)
        `(append (quoted ,a) ,(comptime.expr-int (expr-list-length items)))]
      [_ `0])))

(defmacro (quoted-unquote) : i64
  (let
    [q : Expr '(append ,(append 1 2))]
    (match q
      [(comptime.Expr.Call _ items)
        (comptime.expr-int (expr-list-length items))]
      [_ `0])))

(define (main) : i64
  (+ (append (outer 32) (helper-size)) (- (quoted-unquote) 1)))