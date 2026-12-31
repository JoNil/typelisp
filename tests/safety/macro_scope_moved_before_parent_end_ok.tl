;; A scope that cleans up only an owner it still holds accepts one that moved
;; away before its arena ended, and one whose arena outlives it (#13415).
(import stdlib.arena)
(import stdlib.comptime)

;; The owner is an arena its scope destroys.
(defmacro (destroying [c : ExprBindingClause] [body : Expr]) : unit
  (comptime.expr-resource-scope
    (comptime.expr-binding-clause-name c)
    (comptime.expr-binding-clause-init c)
    `arena.destroy-safe!
    body
    true))

(defmacro (rewinding [c : ExprBindingClause] [body : Expr]) : unit
  (comptime.expr-resource-scope
    (comptime.expr-binding-clause-name c)
    (comptime.expr-binding-clause-init c)
    `arena.rewind-safe!
    body
    true))

(define (release [owner : (arena.Arena r) (:invalidate r)]) : unit
  (arena.destroy-safe! owner))

(define (moved-then-destroyed) : i64
  (let
    [s (arena.make)]
    (begin
      (rewinding
        [k (arena.phase s)]
        (begin
          (arena.rewind-safe! k)
          (release s)))
      1)))

(define (moved-in-one-branch [n : i64]) : i64
  (let
    [s (arena.make)]
    (begin
      (rewinding
        [k (arena.phase s)]
        (if (> n 3)
          (begin
            (arena.rewind-safe! k)
            (arena.destroy-safe! s))
          unit))
      2)))

(define (moved-in-loop) : i64
  (let
    [n : i64 0]
    (begin
      (while (< n 4)
        (let
          [s (arena.make)]
          (rewinding
            [k (arena.phase s)]
            (begin
              (set! n (+ n 1))
              (arena.rewind-safe! k)
              (arena.destroy-safe! s)
              (continue)))))
      n)))

(define (inner-phase-ends) : i64
  (let
    [s (arena.make)]
    (begin
      (rewinding
        [k (arena.phase s)]
        (let
          [inner (arena.phase s)]
          (arena.rewind-safe! inner)))
      (arena.destroy-safe! s)
      8)))

(define (owner-destroyed) : i64
  (begin
    (destroying [k (arena.make)] (arena.destroy-safe! k))
    (destroying [k (arena.make)] (release k))
    (destroying [k (arena.make)] unit)
    16))

(define (main) : i64
  (+
    (moved-then-destroyed)
    (+
      (moved-in-one-branch 9)
      (+
        (moved-in-one-branch 1)
        (+ (moved-in-loop) (+ (inner-phase-ends) (owner-destroyed)))))))