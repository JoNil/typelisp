;; #12626: an element without Debug is still named in the error.
(import stdlib.vector)
(import stdlib.debug)

(define (note! [_value : i64]) : unit
  unit)

(defstruct Task
  (:cleanup drop-task)
  (run (-> i64 i64))
  (value i64 (:cleanup note!)))

(import (vector.vector Task) as tasks)
(import (stdlib.debug.derive tasks.Vec) as printed)

(define (main) : i64
  0)