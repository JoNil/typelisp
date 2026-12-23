;; Lifetimes that a macro takes from a type keep their identity, whether source
;; wrote them or the checker chose them, and a macro can make one as a symbol
;; (#12591).
(import stdlib.comptime)

(defmacro (def-reader [name : Expr] [T : type]) : Decls
  (let
    [nm : Expr (comptime.expr-var (comptime.expr-string-value name))]
    `(define (,nm [x : ,T]) : i64
      (deref x))))

(defmacro (def-same [lifetime : Expr]) : Decls
  (let
    [r : Expr (comptime.expr-var (comptime.expr-string-value lifetime))]
    [ref : Expr
      (comptime.expr-call
        (comptime.expr-var "&")
        (comptime.expr-list-cons
          r
          (comptime.expr-list-cons `i64 (comptime.expr-list-empty))))]
    `(define (same [x : ,ref]) : ,ref
      x)))

(defmacro (read-through [value : Expr]) : Expr
  (let
    [ty : Expr (comptime.type-expr (comptime.expr-type value))]
    `(let
      [copy : ,ty ,value]
      (deref copy))))

(def-reader "spelled" (& q i64))

(def-same "life-time!")

(define (main) : i64
  (let
    [n : i64 10]
    [r : (& n i64) (& n)]
    (+
      (+ (spelled r) (deref (same r)))
      (+ (read-through r) (+ (read-through (& n)) 2)))))