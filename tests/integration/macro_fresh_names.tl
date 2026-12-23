;; `syntax-name-fresh` names one variable per expansion and text (#12779).
(import stdlib.comptime)
(import macro_fresh_names.names as names)

(define failures : i64
  0)

(define (check! [actual : i64] [expected : i64]) : unit
  (unless (= actual expected) (+= failures 1)))

(defmacro (add-two [value : Expr]) : i64
  (let
    [n (comptime.syntax-name-fresh "n")]
    (comptime.expr-let-scope
      n
      `(cast 2 : i64)
      `(+ ,value ,(comptime.expr-var n)))))

;; The output calls another macro that uses the same text.
(defmacro (handed-on) : i64
  (let
    [n (comptime.syntax-name-fresh "n")]
    (comptime.expr-let-scope
      n
      `(cast 40 : i64)
      `(add-two ,(comptime.expr-var n)))))

;; Two calls and a helper macro in one expansion make the same name.
(defmacro (same-text) : i64
  (let
    [helper : comptime.Expr (names.reference)]
    (comptime.expr-let-scope
      (comptime.syntax-name-fresh "n")
      `(cast 21 : i64)
      `(+ ,helper ,(comptime.expr-var (comptime.syntax-name-fresh "n"))))))

;; `expr-type` types an operand that another expansion made.
(defmacro (typed-between [value : Expr]) : i64
  (let
    [first (comptime.syntax-name-fresh "n")]
    [kind : String (type-kind (comptime.expr-type value))]
    [second (comptime.syntax-name-fresh "n")]
    (comptime.expr-let-scope
      first
      `(cast 40 : i64)
      (if (string-eq kind "i64")
        `(+ ,(comptime.expr-var second) ,value)
        (comptime.expr-int 1)))))

(defmacro (sum-down [count : Expr] [total : Expr]) : i64
  (match count
    [(comptime.Expr.Int left)
      (if (= left 0)
        total
        (let
          [n (comptime.syntax-name-fresh "n")]
          (comptime.expr-let-scope
            n
            `(+ ,total 14)
            `(sum-down ,(comptime.expr-int (- left 1)) ,(comptime.expr-var n)))))]
    [_ (comptime.comptime-error "expected a literal")]))

;; Another macro makes the binder from the name it is handed.
(defmacro (let-named [name : Expr] [init : Expr] [body : Expr]) : i64
  (match name
    [(comptime.Expr.Var binder) (comptime.expr-let-scope binder init body)]
    [_ (comptime.comptime-error "expected a name")]))

(defmacro (hands-binder) : i64
  (let
    [n : comptime.Expr (comptime.expr-var (comptime.syntax-name-fresh "n"))]
    `(let-named ,n (cast 42 : i64) ,n)))

;; The macro's own template symbol of the same text is another variable.
(defmacro (beside-template) : i64
  `(let
    [n (cast 40 : i64)]
    ,(comptime.expr-let-scope
      (comptime.syntax-name-fresh "n")
      `(cast 2 : i64)
      `(+ n ,(comptime.expr-var (comptime.syntax-name-fresh "n"))))))

(defmacro (other-binders) : i64
  (let
    [bound (comptime.syntax-name-fresh "n")]
    [parameter (comptime.syntax-name-fresh "p")]
    (comptime.expr-match
      `(cast 40 : i64)
      (comptime.match-arm-list-cons
        (comptime.match-arm
          (comptime.pattern-binding bound)
          `(,(comptime.expr-lambda1
              parameter
              (type i64)
              `(+ ,(comptime.expr-var bound) ,(comptime.expr-var parameter)))
            (cast 2 : i64)))
        (comptime.match-arm-list-empty)))))

(defmacro (assigned [value : Expr]) : i64
  (let
    [n (comptime.syntax-name-fresh "n")]
    (comptime.expr-let-scope
      n
      `(cast 0 : i64)
      `(begin
        ,(comptime.expr-set-var n value)
        ,(comptime.expr-var n)))))

;; The syntax parameter makes the second import compare a fresh body.
(defmacro (family [T : type] [value : Expr]) : Module
  (let
    [n (comptime.syntax-name-fresh "n")]
    `(module
      macro_fresh_names.family
      (define (get) : ,T
        ,(comptime.expr-let-scope
          n
          value
          `(+ ,(comptime.expr-var n) ,(comptime.expr-var n)))))))

(import (family i64 (cast 21 : i64)) as first)
(import (family i64 (cast 21 : i64)) as second)

(define (main) : i64
  (let
    [n : i64 40]
    [items : (Array String 2) (array "a" "b")]
    [seen : i64 0]
    (check! (handed-on) 42)
    (check! (add-two n) 42)
    (check! (same-text) 42)
    (check! (typed-between (add-two (cast 0 : i64))) 42)
    (check! (sum-down 3 (cast 0 : i64)) 42)
    (check! (hands-binder) 42)
    (check! (beside-template) 42)
    (check! (other-binders) 42)
    (check! (assigned (assigned (+ n 2))) 42)
    (check! (first.get) 42)
    (check! (second.get) 42)
    ;; The loop's own hidden names, used by a nested loop and by the caller.
    (for [__for_owned_index_0 items]
      (for [_inner (array "c" "d")]
        (+= seen (add-two (cast 1 : i64)))))
    (check! seen 12)
    (+ 42 failures)))