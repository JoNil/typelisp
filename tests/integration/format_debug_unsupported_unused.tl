(import stdlib.vector)

(define (note! [_value : i64]) : unit
  unit)

(defstruct Task
  (:cleanup drop-task)
  (run (-> i64 i64))
  (value i64 (:cleanup note!)))

(import (vector.vector Task) as tasks)

(define (main) : i64
  (let
    [v (tasks.new)]
    [n (tasks.len (& v))]
    (tasks.cleanup-vec v)
    n))