(import stdlib.debug)
(import stdlib.vector)

(defstruct BadTask
  (run (-> i64 i64)))

(import (vector.vector BadTask core) as tasks)
(import (stdlib.debug.derive tasks.Vec) as tasks-debug)

(define (main) : i64
  0)