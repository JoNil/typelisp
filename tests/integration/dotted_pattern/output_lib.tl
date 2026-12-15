;; Macros whose `Decls` and `Module` output is reparsed (#11753). A dotted name
;; written in a pattern there is the variant it names, however the `match` is
;; assembled, and a computed dotted binder stays a binder.
(import stdlib.comptime)

(defenum E
  (A i64)
  (B)
  (C))

(defenum N
  (W E)
  (Z))

(defenum K
  (P i64 i64)
  (Q))

;; One macro a form: an unsupported form sends its whole macro to the interpreter.
(defmacro (written-function) : Decls
  `(define (in-function [n : N]) : i64
    (match n
      [(N.W E.B) 1]
      [_ 2])))

(defmacro (written-lambda) : Decls
  `(define (in-lambda [i : i64]) : i64
    (let
      [pick : (-> i64 i64)
        (lambda ([j : i64]) : i64
          (match (N.W
            (if (= j 0)
              E.B
              E.C))
            [(N.W E.B) 1]
            [_ 2]))]
      (pick i))))

(defmacro (written-globals) : Decls
  `(begin
    (define global-b : i64
      (match (N.W E.B)
        [(N.W E.B) 1]
        [_ 2]))
    (define global-c : i64
      (match (N.W E.C)
        [(N.W E.B) 1]
        [_ 2]))))

(defmacro (written-unsafe) : Decls
  `(unsafe
    (define (in-unsafe [n : N]) : i64
      (match n
        [(N.W E.B) 1]
        [_ 2]))))

(defmacro (written-cfg) : Decls
  `(cfg
    (not never-set)
    (define (in-cfg [n : N]) : i64
      (match n
        [(N.W E.B) 1]
        [_ 2]))))

;; Written in a macro that a macro defines.
(defmacro (written-macro) : Decls
  `(defmacro (in-macro [v : Expr]) : Expr
    `(match ,v
      [(N.W E.B) 1]
      [_ 2])))

(written-macro)

;; The `match` is only recognized when the output is reparsed.
(defmacro (computed-head) : Decls
  (let
    [head : Expr (comptime.expr-var "match")]
    `(define (in-head [n : N]) : i64
      (,head n [(N.W E.B) 1] [_ 2]))))

;; The arms are the caller's operands.
(defmacro (operand-arms [arms : ExprClause ...]) : Decls
  `(define (in-arms [n : N]) : i64
    ,(comptime.expr-call
      (comptime.expr-var "match")
      (comptime.expr-list-cons `n (comptime.expr-clause-list->expr-list arms)))))

;; Every value of the payload takes the first arm.
(defmacro (computed-binders) : Decls
  `(begin
    (define (binds-one [n : N]) : i64
      ,(comptime.expr-match
        `n
        (comptime.match-arm-list-cons
          (comptime.match-arm
            (comptime.pattern-variant
              "W"
              (comptime.pattern-list-cons
                (comptime.pattern-binding "E.B")
                (comptime.pattern-list-empty)))
            (comptime.expr-int 1))
          (comptime.match-arm-list-cons
            (comptime.match-arm
              (comptime.pattern-wildcard)
              (comptime.expr-int 2))
            (comptime.match-arm-list-empty)))))
    (define (binds-list [k : K]) : i64
      ,(comptime.expr-match
        `k
        (comptime.match-arm-list-cons
          (comptime.match-arm
            (comptime.pattern-variant
              "P"
              (comptime.pattern-list-bindings "a.b" 2))
            (comptime.expr-int 1))
          (comptime.match-arm-list-cons
            (comptime.match-arm
              (comptime.pattern-wildcard)
              (comptime.expr-int 2))
            (comptime.match-arm-list-empty)))))))

(defmacro (made) : Module
  (let
    [head : Expr (comptime.expr-var "match")]
    `(begin
      (module dotted_pattern.made)
      (defenum E
        (A i64)
        (B)
        (C))
      (defenum N
        (W E)
        (Z))
      (define (written [n : N]) : i64
        (match n
          [(N.W E.B) 1]
          [_ 2]))
      (define (headed [n : N]) : i64
        (,head n [(N.W E.B) 1] [_ 2]))
      (define (bound [n : N]) : i64
        ,(comptime.expr-match
          `n
          (comptime.match-arm-list-cons
            (comptime.match-arm
              (comptime.pattern-variant
                "W"
                (comptime.pattern-list-cons
                  (comptime.pattern-binding "E.B")
                  (comptime.pattern-list-empty)))
              (comptime.expr-int 1))
            (comptime.match-arm-list-cons
              (comptime.match-arm
                (comptime.pattern-wildcard)
                (comptime.expr-int 2))
              (comptime.match-arm-list-empty))))))))