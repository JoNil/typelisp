(import stdlib.thread)
(import (thread.handle i64) as ti)

(defenum PtrWrap
  (Hold (Ptr i64)))

(defmacro (spawn-match-ptr) : Expr
  `(match (PtrWrap.Hold (ptr-null : (Ptr i64)))
    [(PtrWrap.Hold p)
      (ti.spawn
        (lambda () : i64
          (if (ptr-null? p)
            42
            1)))]))

(define (main) : i64
  (match (spawn-match-ptr)
    [(ti.I64SpawnOk h) (ti.join-value-or (ti.join h) -1)]
    [(ti.I64SpawnErr _) -2]))