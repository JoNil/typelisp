;; #12937: multi-binding `with`, early `return`/`break`, sequential mutation
;; between bindings, move-aware `with`, and direct/local cleanup neighbors all
;; snapshot top-level function variables on binding entry and dispatch
;; indirectly on exit.
(import stdlib.comptime)
(import stdlib.string)

;; Not `Copy`, so that a call moves it out of its scope.
(defstruct Handle
  (id i64)
  (name String))

(define log : i64
  0)

(define (push-log [v : i64]) : unit
  (set! log (+ (* log 10) v)))

(define (close-a [n : i64]) : unit
  (push-log n))

(define (close-b [n : i64]) : unit
  (push-log (+ n 5)))

(define (close-handle [h : Handle]) : unit
  (push-log h.id))

(define (consume-handle [h : Handle]) : i64
  h.id)

(define closer : (-> i64 unit)
  close-a)
(define handle-closer : (-> Handle unit)
  close-handle)

(defmacro (with-move-global [c : ExprBindingClause] [body : Expr]) : Expr
  (comptime.expr-resource-scope
    (comptime.expr-binding-clause-name c)
    (comptime.expr-binding-clause-init c)
    `handle-closer
    body
    true))

(define (early-return-case) : i64
  (let
    [local-fn : (-> i64 unit) close-a]
    (with
      ([first 1 closer]
        [second
          (begin
            (set! closer close-b)
            2)
          closer]
        [third 3 local-fn]
        [fourth 4 close-a])
      (set! closer close-a)
      (return 100))))

(define (early-break-case) : unit
  (let
    [i : i64 0]
    (while (< i 3)
      (with
        ([x 2 closer] [y 3 close-a])
        (set! closer close-b)
        (set! i (+ i 1))
        (break)))))

(define (move-aware-case [move? : bool]) : i64
  (with-move-global
    [h (Handle 9 (string.int->string 9))]
    (if move?
      (consume-handle h)
      0)))

(define (main) : i64
  (begin
    (let
      [r1 : i64 (early-return-case)]
      ;; Reverse cleanup order: fourth=4, third=3, second=2+5=7, first=1 -> 4371
      (when (!= r1 100) (return 1))
      (when (!= log 4371) (return 2))
      (set! log 0)
      (set! closer close-a)
      (early-break-case)
      ;; Reverse cleanup order on break: y=3, x=2 (entry snapshot close-a) -> 32
      (when (!= log 32) (return 3))
      (set! log 0)
      ;; Moved out -> cleanup skipped (log stays 0), not moved -> cleanup runs (9).
      (let
        [m1 : i64 (move-aware-case true)]
        [m2 : i64 (move-aware-case false)]
        (if (and (= m1 9) (= m2 0) (= log 9))
          42
          4)))))