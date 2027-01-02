;; A move-aware scope skips its cleanup only where a call took the owner: any
;; by-value call of a value that is not Copy, but for a Copy one only a call that
;; ends it (#13411). Each row checks how often the cleanup ran.
(import stdlib.comptime)
(import stdlib.iterator)
(import stdlib.string)

(define cleaned : i64
  0)
(define failed : i64
  0)

(defenum Attempt
  (Ok i64)
  (Err i64))

(defmacro (scoped [c : ExprBindingClause] [cleanup : Expr] [body : Expr]) : unit
  (comptime.expr-resource-scope
    (comptime.expr-binding-clause-name c)
    (comptime.expr-binding-clause-init c)
    cleanup
    body
    true))

(define (closes [_h : i64]) : unit
  (set! cleaned (+ cleaned 1)))

(define (closes-text [_s : String]) : unit
  (set! cleaned (+ cleaned 1)))

(define (look [h : i64]) : i64
  h)

(define (closes-wrong [_h : i64]) : unit
  (set! cleaned (+ cleaned 100)))

(define closer : (-> i64 unit)
  closes)

(define (take-text [_s : String]) : unit
  unit)

(define (shut [h : i64]) : unit
  (closes h))

(define (bad) : Attempt
  (Attempt.Err 1))

(define (text) : String
  (string.int->string 7))

(defmacro (twice [e : Expr]) : Expr
  `(begin
    ,e
    ,e))

(defmacro (look-then-close [e : Expr]) : Expr
  `(begin
    (look ,e)
    (closes ,e)))

(unsafe
  (extern (joined [a : String] [b : String]) : String (:symbol "tl_string_concat") (:safe)))

(define (expect [row : i64] [want : i64]) : unit
  (begin
    (when (and (= failed 0) (!= cleaned want)) (set! failed row))
    (set! cleaned 0)))

(define (passed-then-returned [n : i64]) : i64
  (begin
    (scoped
      [k n]
      closes
      (begin
        (look k)
        (when (> n 0) (return 1))
        (closes k)))
    2))

(define (returned-through-variable [n : i64]) : i64
  (begin
    (scoped
      [k n]
      closer
      (begin
        (look k)
        (return 1)))
    2))

(define (dead-calls [n : i64]) : i64
  (begin
    (scoped
      [k n]
      closes
      (begin
        (return 1)
        (look k)
        (closes k)))
    2))

(define (argument-fails [n : i64]) : Attempt
  (begin
    (scoped [k n] closes (look (+ (look k) (try (bad)))))
    (Attempt.Ok 0)))

(define (main) : i64
  (begin
    ;; A Copy owner that the call only reads.
    (scoped [k 1] closes (look k))
    (expect 1 1)
    (scoped [k 1] closes (twice (look k)))
    (expect 2 1)
    (scoped [k 1] closes (look (ann k : i64)))
    (expect 3 1)
    (for [i (iterator.range 0 3)]
      (scoped
        [k i]
        closes
        (begin
          (look k)
          (when (= i 1) (continue)))))
    (expect 4 3)
    (passed-then-returned 1)
    (expect 5 1)
    (argument-fails 1)
    (expect 6 1)
    (let
      [f
        (lambda ([n : i64]) : i64
          (scoped [k n] closes (look k)))]
      (f 1))
    (expect 7 1)
    (scoped [k 1] closes (scoped [j 2] closes (look (+ (look k) (look j)))))
    (expect 8 2)
    (let
      [f : (-> i64 i64) look]
      (scoped [k 1] closes (f k)))
    (expect 9 1)
    ;; The scope's own cleanup, called directly, ends it.
    (scoped [k 1] closes (closes k))
    (expect 10 1)
    (passed-then-returned 0)
    (expect 11 1)
    (dead-calls 1)
    (expect 12 1)
    (scoped [k 1] closes (look-then-close k))
    (expect 13 1)
    (scoped
      [k 1]
      closes
      (if (> failed 99)
        (closes k)
        unit))
    (expect 14 1)
    (scoped
      [k 1]
      closes
      (begin
        (closes k)
        (set! k 2)))
    (expect 15 2)
    (scoped
      [k 1]
      closes
      (let
        [k : i64 2]
        (closes k)))
    (expect 16 2)
    ;; A wrapper of the cleanup, and the cleanup as a function value, do not.
    (scoped [k 1] closes (shut k))
    (expect 17 2)
    (let
      [f : (-> i64 unit) closes]
      (scoped [k 1] f (f k)))
    (expect 18 2)
    (scoped [k 1] closer (look k))
    (expect 23 1)
    (returned-through-variable 1)
    (expect 25 1)
    (for [i (iterator.range 0 3)]
      (scoped
        [k i]
        closer
        (begin
          (look k)
          (when (= i 1) (break)))))
    (expect 26 2)
    (scoped
      [k 1]
      closer
      (begin
        (set! closer closes-wrong)
        (closer k)))
    (expect 24 101)
    ;; A String moves into the call.
    (scoped [k (text)] closes-text (take-text k))
    (expect 19 0)
    (scoped [k (text)] closes-text (closes-text k))
    (expect 20 1)
    ;; A foreign call and a builtin never take it.
    (scoped
      [k (text)]
      closes-text
      (let
        [_n : String (joined k "x")]
        unit))
    (expect 21 1)
    (scoped
      [k (text)]
      closes-text
      (let
        [_n : i64 (string.string-length k)]
        unit))
    (expect 22 1)
    (if (= failed 0)
      42
      failed)))