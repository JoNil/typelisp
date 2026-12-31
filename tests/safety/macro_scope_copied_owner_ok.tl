;; A copy of a Copy owner leaves the owner with its scope, so it may still be
;; read, passed on or ended by name (#13415). An owner that holds a phase in a
;; tuple, struct or enum is cleaned once, also after the arena ended.
(import stdlib.arena)
(import stdlib.comptime)
(import stdlib.string)

(define cleaned : i64
  0)

(defmacro (scoped [c : ExprBindingClause] [cleanup : Expr] [body : Expr]) : unit
  (comptime.expr-resource-scope
    (comptime.expr-binding-clause-name c)
    (comptime.expr-binding-clause-init c)
    cleanup
    body
    true))

(defstruct Held
  (phase arena.ArenaPhase)
  (n i64))

(defenum Maybe
  (Has arena.ArenaPhase)
  (Non))

(define (look [_k : arena.ArenaPhase]) : unit
  unit)

(define (count-tuple [_t : (Tuple arena.ArenaPhase i64)]) : unit
  (set! cleaned (+ cleaned 1)))

(define (count-struct [_h : Held]) : unit
  (set! cleaned (+ cleaned 10)))

(define (count-enum [_m : Maybe]) : unit
  (set! cleaned (+ cleaned 20)))

(define (fill [n : i64]) : unit
  (when
    (= (string.string-length (& (string.int->string n))) 0)
    (set! cleaned 100)))

(define (copied-then-ended) : i64
  (let
    [s (arena.make)]
    [before : i64 (in-arena s (arena.mark-raw-handle (arena.mark)))]
    (begin
      (scoped
        [k (arena.phase s)]
        arena.rewind-safe!
        (begin
          (in-arena s (fill 123456789))
          (let
            [_m k]
            unit)
          (arena.rewind-safe! k)))
      (if (= before (in-arena s (arena.mark-raw-handle (arena.mark))))
        1
        0))))

(define (copied-then-cleaned) : i64
  (let
    [s (arena.make)]
    [before : i64 (in-arena s (arena.mark-raw-handle (arena.mark)))]
    (begin
      (scoped
        [k (arena.phase s)]
        arena.rewind-safe!
        (begin
          (in-arena s (fill 123456789))
          (let
            [_t (tuple k 1)]
            unit)))
      (if (= before (in-arena s (arena.mark-raw-handle (arena.mark))))
        2
        0))))

(define (passed-then-ended) : i64
  (let
    [s (arena.make)]
    [before : i64 (in-arena s (arena.mark-raw-handle (arena.mark)))]
    [n : i64 0]
    (begin
      (scoped
        [k (arena.phase s)]
        arena.rewind-safe!
        (begin
          (in-arena s (fill 123456789))
          (look k)
          (look k)
          (while (< n 3)
            (begin
              (look k)
              (set! n (+ n 1))))
          (arena.rewind-safe! k)))
      (if (= before (in-arena s (arena.mark-raw-handle (arena.mark))))
        3
        0))))

(define (passed-then-parent-ended) : i64
  (let
    [s (arena.make)]
    (begin
      (scoped
        [k (arena.phase s)]
        arena.rewind-safe!
        (begin
          (look k)
          (look k)
          (arena.destroy-safe! s)))
      5)))

(define (holders) : i64
  (begin
    (let
      [s (arena.make)]
      (scoped [t (tuple (arena.phase s) 1)] count-tuple (arena.destroy-safe! s)))
    (let
      [s (arena.make)]
      (scoped [h (Held (arena.phase s) 1)] count-struct (arena.destroy-safe! s)))
    (let
      [s (arena.make)]
      (scoped
        [m (Maybe.Has (arena.phase s))]
        count-enum
        (arena.destroy-safe! s)))
    cleaned))

(define (main) : i64
  (+
    (+ (copied-then-ended) (copied-then-cleaned))
    (+ (passed-then-ended) (+ (passed-then-parent-ended) (holders)))))