(import stdlib.arena)
(import stdlib.string)
(import stdlib.thread)
(import (thread.handle i64) as ti)

(defmacro (spawn-atomic-annotated) : Expr
  `(let
    [a : arena.Arena (arena.make-atomic)]
    [r : i64
      (match (ti.spawn
        (lambda () : i64
          (in-arena a (string.string-length (string.append "hello" "world")))))
        [(ti.I64SpawnOk h) (ti.join-value-or (ti.join h) -1)]
        [(ti.I64SpawnErr _) -2])]
    (arena.destroy-safe! a)
    r))

(defmacro (spawn-atomic-inferred) : Expr
  `(let
    [a (arena.make-atomic)]
    [r : i64
      (match (ti.spawn
        (lambda () : i64
          (in-arena
            a
            (string.string-length
              (string.append "0123456789abcdef" "0123456789abcdef")))))
        [(ti.I64SpawnOk h) (ti.join-value-or (ti.join h) -1)]
        [(ti.I64SpawnErr _) -2])]
    (arena.destroy-safe! a)
    r))

(define (main) : i64
  (+ (spawn-atomic-annotated) (spawn-atomic-inferred)))