;; Regression test for #13054: opt-switch stays linear on wide (>1024-arm)
;; compare chains and preserves the jump table on a dense tail after a wide head.
(import stdlib.comptime as ct)

(defmacro (gen-arms [x : Expr]) : Expr
  (let
    [i : i64 2047]
    [res : ct.Expr (ct.expr-int -1)]
    (while (>= i 0)
      (let
        [v : ct.Expr (ct.expr-int i)]
        (set!
          res
          `(if (= ,x ,v)
            ,v
            ,res)))
      (-= i 1))
    res))

(define (dispatch [x : i64]) : i64
  (gen-arms x))

(define (wide-start [x : i64]) : i64
  (match x
    [1000000 10]
    [1 11]
    [2 12]
    [3 13]
    [4 14]
    [5 15]
    [_ -1]))

(define (main) : i64
  (if (and
    (= (dispatch 0) 0)
    (= (dispatch 42) 42)
    (= (dispatch 1023) 1023)
    (= (dispatch 1024) 1024)
    (= (dispatch 2047) 2047)
    (= (dispatch 2048) -1)
    (= (dispatch -1) -1)
    (= (wide-start 1000000) 10)
    (= (wide-start 1) 11)
    (= (wide-start 3) 13)
    (= (wide-start 5) 15)
    (= (wide-start 0) -1)
    (= (wide-start 6) -1)
    (= (wide-start 999999) -1))
    42
    1))