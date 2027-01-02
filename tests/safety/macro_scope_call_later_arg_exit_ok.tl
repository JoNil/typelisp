;; A move-aware macro scope marks its owner gone only when all arguments of a
;; call finish evaluating (#13472): early exits in later arguments (`break`,
;; `return`, `try`) still run the scope cleanup once (zero leak), normal calls
;; still disarm it once (zero double-destroy), and later `set! k` keeps the new
;; value live.
(import stdlib.arena)
(import stdlib.comptime)
(import stdlib.string)

(define open : i64
  0)
(define hook-open : i64
  0)
(define copy-open : i64
  0)

(define (mk) : String
  (begin
    (set! open (+ open 1))
    "a"))

(define (closes [_s : String]) : unit
  (set! open (- open 1)))

(define (eat2 [s : String] [_n : i64]) : unit
  (closes s))

(define (eat2-ret [s : String] [n : i64]) : i64
  (begin
    (closes s)
    n))

(define (close-hooked-id [_id : i64]) : unit
  (set! hook-open (- hook-open 1)))

(defstruct Hooked
  (:cleanup close-hooked)
  (id i64 (:cleanup close-hooked-id)))

(define (mk-hooked) : Hooked
  (begin
    (set! hook-open (+ hook-open 1))
    (Hooked 1)))

(define (eat2-hooked [h : Hooked] [_n : i64]) : unit
  (close-hooked h))

(defstruct Pair
  (a String)
  (b String))

(define (close-pair [p : Pair]) : unit
  (begin
    (closes p.a)
    (closes p.b)))

(define (eat2-pair [p : Pair] [_n : i64]) : unit
  (close-pair p))

(defstruct PlainPair
  (a String)
  (b String))

(define (close-plain-pair [_p : PlainPair]) : unit
  unit)

(define (eat2-plain-pair [_p : PlainPair] [_n : i64]) : unit
  unit)

(define (mk-copy) : i64
  (begin
    (set! copy-open (+ copy-open 1))
    7))

(define (close-copy [_h : i64]) : unit
  (set! copy-open (- copy-open 1)))

(define (eat2-copy [h : i64] [_n : i64]) : unit
  (close-copy h))

(defenum Res
  (Ok i64)
  (Err i64))

(define (bad) : Res
  (Res.Err 1))

(define (good) : Res
  (Res.Ok 2))

(defmacro (owning [c : ExprBindingClause] [body : Expr]) : unit
  (comptime.expr-resource-scope
    (comptime.expr-binding-clause-name c)
    (comptime.expr-binding-clause-init c)
    `closes
    body
    true))

(defmacro (owning-hooked [c : ExprBindingClause] [body : Expr]) : unit
  (comptime.expr-resource-scope
    (comptime.expr-binding-clause-name c)
    (comptime.expr-binding-clause-init c)
    `close-hooked
    body
    true))

(defmacro (owning-copy [c : ExprBindingClause] [body : Expr]) : unit
  (comptime.expr-resource-scope
    (comptime.expr-binding-clause-name c)
    (comptime.expr-binding-clause-init c)
    `close-copy
    body
    true))

(defmacro (owning-phase [c : ExprBindingClause] [body : Expr]) : unit
  (comptime.expr-resource-scope
    (comptime.expr-binding-clause-name c)
    (comptime.expr-binding-clause-init c)
    `arena.rewind-safe!
    body
    true))

(defmacro (owning-pair [c : ExprBindingClause] [body : Expr]) : unit
  (comptime.expr-resource-scope
    (comptime.expr-binding-clause-name c)
    (comptime.expr-binding-clause-init c)
    `close-pair
    body
    true))

(defmacro (owning-plain-pair [c : ExprBindingClause] [body : Expr]) : unit
  (comptime.expr-resource-scope
    (comptime.expr-binding-clause-name c)
    (comptime.expr-binding-clause-init c)
    `close-plain-pair
    body
    true))

(define (try-case [fail? : bool]) : Res
  (owning
    [k (mk)]
    (begin
      (eat2
        k
        (try
          (if fail?
            (bad)
            (good))))
      (Res.Ok 0))))

(define (try-hooked-case [fail? : bool]) : Res
  (owning-hooked
    [k (mk-hooked)]
    (begin
      (eat2-hooked
        k
        (try
          (if fail?
            (bad)
            (good))))
      (Res.Ok 0))))

(define (try-copy-case [fail? : bool]) : Res
  (owning-copy
    [k (mk-copy)]
    (begin
      (eat2-copy
        k
        (try
          (if fail?
            (bad)
            (good))))
      (Res.Ok 0))))

(define (return-case) : i64
  (owning
    [k (mk)]
    (begin
      (eat2 k (return 5))
      0)))

(define (nested-try-case [fail? : bool]) : Res
  (owning
    [k1 (mk)]
    (owning
      [k2 (mk)]
      (begin
        (eat2
          k1
          (eat2-ret
            k2
            (try
              (if fail?
                (bad)
                (good)))))
        (Res.Ok 0)))))

(define (conditional-set-case [rebind? : bool]) : unit
  (owning
    [k (mk)]
    (eat2
      k
      (begin
        (if rebind?
          (set! k (mk))
          unit)
        0))))

(define (unconditional-set-case) : unit
  (owning
    [k (mk)]
    (eat2
      k
      (begin
        (set! k (mk))
        0))))

(define (hooked-begin-overwrite-case) : unit
  (owning-hooked
    [k (mk-hooked)]
    (eat2-hooked
      k
      (begin
        (set! k (mk-hooked))
        0))))

(define (hooked-if-overwrite-or-break-case [flag : bool]) : unit
  (while true
    (begin
      (owning-hooked
        [k (mk-hooked)]
        (eat2-hooked
          k
          (if flag
            (begin
              (set! k (mk-hooked))
              0)
            (break))))
      (break))))

(define (pair-unconditional-overwrite-part-store-case) : unit
  (owning-pair
    [k (Pair (mk) (mk))]
    (begin
      (eat2-pair
        k
        (begin
          (set! k (Pair (mk) (mk)))
          0))
      (closes k.a)
      (set! k.a (mk)))))

(define (pair-conditional-overwrite-whole-rebind-case [flag : bool]) : unit
  (owning-pair
    [k (Pair (mk) (mk))]
    (begin
      (eat2-pair
        k
        (if flag
          (begin
            (set! k (Pair (mk) (mk)))
            0)
          0))
      (set! k (Pair (mk) (mk)))
      (closes k.a)
      (set! k.a (mk)))))

(define (plain-pair-conditional-overwrite-whole-rebind-case [flag : bool]) : unit
  (owning-plain-pair
    [k (PlainPair "a" "b")]
    (begin
      (eat2-plain-pair
        k
        (if flag
          (begin
            (set! k (PlainPair "c" "d"))
            0)
          0))
      (set! k (PlainPair "e" "f"))
      (set! k.a "g"))))

(define (main) : i64
  (begin
    ;; 1. Direct call with break in later arg
    (while true
      (owning [k (mk)] (eat2 k (break))))
    (when (!= open 0) (return 1))
    ;; 2. Direct call with try Err vs Ok in later arg
    (let
      [_r1 (try-case true)]
      [_r2 (try-case false)]
      unit)
    (when (!= open 0) (return 2))
    ;; 3. Direct call with return in later arg
    (let
      [rv : i64 (return-case)]
      (when (or (!= rv 5) (!= open 0)) (return 3)))
    ;; 4. Nested calls with break, try Err, and try Ok
    (while true
      (owning [k1 (mk)] (owning [k2 (mk)] (eat2 k1 (eat2-ret k2 (break))))))
    (let
      [_n1 (nested-try-case true)]
      [_n2 (nested-try-case false)]
      unit)
    (when (!= open 0) (return 4))
    ;; 5. Indirect call with break and normal completion
    (let
      [f eat2]
      (begin
        (while true
          (owning [k (mk)] (f k (break))))
        (owning [k (mk)] (f k 0))))
    (when (!= open 0) (return 5))
    ;; 6. Direct lambda and capturing closure calls with break and normal completion
    (let
      [tag : i64 1]
      [eat-closure
        (lambda ([s : String] [n : i64]) : i64
          (begin
            (closes s)
            (+ n tag)))]
      (begin
        (while true
          (owning
            [k (mk)]
            ((lambda ([s : String] [_n : i64]) : unit
                (closes s))
              k
              (break))))
        (while true
          (owning
            [k (mk)]
            (begin
              (eat-closure k (break))
              unit)))
        (owning
          [k (mk)]
          (begin
            (eat-closure k 0)
            unit))))
    (when (!= open 0) (return 6))
    ;; 7. Cleanup-hooked owner with break and try Err/Ok
    (while true
      (owning-hooked [k (mk-hooked)] (eat2-hooked k (break))))
    (let
      [_h1 (try-hooked-case true)]
      [_h2 (try-hooked-case false)]
      unit)
    (when (!= hook-open 0) (return 7))
    ;; 8. Copy owner with break and try Err/Ok
    (while true
      (owning-copy [k (mk-copy)] (eat2-copy k (break))))
    (let
      [_c1 (try-copy-case true)]
      [_c2 (try-copy-case false)]
      unit)
    (when (!= copy-open 0) (return 8))
    ;; 9. Later arg reassigning k (conditional true/false and unconditional)
    (conditional-set-case true)
    (conditional-set-case false)
    (unconditional-set-case)
    (when (!= open 0) (return 9))
    ;; 10. Copy ArenaPhase owner with break in later arg still rewinds
    (let
      [s (arena.make)]
      [before : i64 (in-arena s (arena.mark-raw-handle (arena.mark)))]
      (begin
        (while true
          (owning-phase
            [k (arena.phase s)]
            (begin
              (let
                [_tmp (in-arena s (string.int->string 123456789))]
                unit)
              ((lambda ([_p : arena.ArenaPhase] [_n : i64]) : unit
                  unit)
                k
                (break)))))
        (let
          [after : i64 (in-arena s (arena.mark-raw-handle (arena.mark)))]
          (begin
            (arena.destroy-safe! s)
            (when (!= before after) (return 10))))))
    ;; 11. Hooked owner overwritten in later `begin` and `if ... (break)` arg
    (hooked-begin-overwrite-case)
    (hooked-if-overwrite-or-break-case true)
    (hooked-if-overwrite-or-break-case false)
    (when (!= hook-open 0) (return 11))
    ;; 12. Pair partial store allowed after unconditional overwrite or whole rebind
    (pair-unconditional-overwrite-part-store-case)
    (pair-conditional-overwrite-whole-rebind-case false)
    (plain-pair-conditional-overwrite-whole-rebind-case true)
    (plain-pair-conditional-overwrite-whole-rebind-case false)
    (when (!= open 0) (return 12))
    0))