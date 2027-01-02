(import stdlib.string)
(import stdlib.thread)
(import (thread.handle i64) as ti)

(defmacro (spawn-str-val) : Expr
  `(let
    [s : String (string.append "a" "b")]
    (ti.spawn
      (lambda () : i64
        (string.string-length s)))))

(define (main) : i64
  (match (spawn-str-val)
    [(ti.I64SpawnOk h) (ti.join-value-or (ti.join h) -1)]
    [(ti.I64SpawnErr _) -2]))