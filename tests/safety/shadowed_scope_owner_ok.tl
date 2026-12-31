;; A scope owner may shadow a binding, a parameter, a loop variable or another
;; owner: each cleanup runs once, before its arena ends or not at all once the
;; owner moved away (#13444).
(import stdlib.arena)
(import stdlib.comptime)
(import stdlib.iterator)
(import stdlib.string)

(define total : i64
  0)

(define (close [v : String]) : unit
  (set! total (+ total (string.string-length (& v)))))

(define (take [v : String]) : unit
  (set! total (+ total 100)))

(defmacro (cleaning [c : ExprBindingClause] [body : Expr]) : unit
  (comptime.expr-resource-scope
    (comptime.expr-binding-clause-name c)
    (comptime.expr-binding-clause-init c)
    `close
    body
    true))

(define (outlived [k : i64]) : i64
  (let
    [s (arena.make)]
    (begin
      (cleaning [k (in-arena s (string.int->string 1111111))] unit)
      (arena.destroy-safe! s)
      k)))

(define (moved [k : i64]) : i64
  (let
    [s (arena.make)]
    (begin
      (cleaning
        [k (in-arena s (string.int->string 1111111))]
        (begin
          (take k)
          (arena.destroy-safe! s)))
      k)))

(define (moved-in-branch [n : i64]) : unit
  (let
    [s (arena.make)]
    (match (tuple n 2)
      [(tuple k _)
        (cleaning
          [k (in-arena s (string.int->string 1111111))]
          (if (> n 3)
            (begin
              (take k)
              (arena.destroy-safe! s))
            unit))])))

(define (other-arena) : unit
  (for [k (iterator.range 0 2)]
    (cleaning
      [k (string.int->string k)]
      (let
        [s (arena.make)]
        (arena.destroy-safe! s)))))

(define (nested) : unit
  (let
    [s (arena.make)]
    (begin
      (cleaning
        [k (string.int->string 12)]
        (cleaning [k (in-arena s (string.int->string 1111111))] unit))
      (arena.destroy-safe! s))))

(define (main) : i64
  (let
    [kept (+ (outlived 1) (moved 2))]
    (begin
      (moved-in-branch 4)
      (moved-in-branch 1)
      (other-arena)
      (nested)
      (+ total kept))))