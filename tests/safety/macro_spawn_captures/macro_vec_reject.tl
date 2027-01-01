(import stdlib.thread)
(import stdlib.vector)
(import (vector.vector i64) as ivec)

(define (make-v) : ivec.Vec
  (let
    [v : ivec.Vec (ivec.new)]
    (ivec.push-ref! (&mut v) 42)
    v))

(define (read-v [v : (& v ivec.Vec)]) : ivec.Vec
  (let
    [out : ivec.Vec (ivec.new)]
    (ivec.push-ref! (&mut out) (ivec.get v 0 0))
    out))

(defmacro (do-spawn-local) : Expr
  `(let
    [items : ivec.Vec (make-v)]
    (thread.spawn-i64-vec
      (lambda () : ivec.Vec
        (read-v (& items))))))

(define (main) : i64
  (match (do-spawn-local)
    [(ThreadI64VecSpawnOk h)
      (match (thread.join-i64-vec h)
        [(ThreadI64VecJoinOk v) (ivec.get (& v) 0 0)]
        [(ThreadI64VecJoinErr _) 1])]
    [(ThreadI64VecSpawnErr _) 2]))