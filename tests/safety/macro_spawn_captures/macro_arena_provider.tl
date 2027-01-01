(import stdlib.arena as ar)
(import stdlib.string)
(import stdlib.thread)
(import (thread.handle i64) as ti)

(defmacro (cross-module-ordinary-alias-uaf) : Expr
  `(let
    [a (ar.make)]
    [s (in-arena a (string.append "hello" "world"))]
    [b a]
    (ar.destroy-safe! b)
    (string.string-length s)))

(defmacro (cross-module-ordinary-alias-ok) : Expr
  `(let
    [a (ar.make)]
    [b a]
    [len : i64
      (in-arena b (string.string-length (string.append "hello" "world")))]
    (ar.destroy-safe! b)
    len))

(defmacro (spawn-cross-module-atomic-destroy-early) : Expr
  `(let
    [a (ar.make-atomic)]
    [b a]
    (match (ti.spawn
      (lambda () : i64
        (in-arena b (string.string-length (string.append "a" "b")))))
      [(ti.I64SpawnOk h)
        (ar.destroy-safe! b)
        (ti.join-value-or (ti.join h) -1)]
      [(ti.I64SpawnErr _)
        (ar.destroy-safe! b)
        -2])))

(defmacro (spawn-cross-module-atomic-ok) : Expr
  `(let
    [a (ar.make-atomic)]
    [r : i64
      (match (ti.spawn
        (lambda () : i64
          (in-arena a (string.string-length (string.append "hello" "world")))))
        [(ti.I64SpawnOk h) (ti.join-value-or (ti.join h) -1)]
        [(ti.I64SpawnErr _) -2])]
    (ar.destroy-safe! a)
    r))