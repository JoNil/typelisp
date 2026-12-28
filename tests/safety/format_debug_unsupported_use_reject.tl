(import stdlib.vector)
(import stdlib.debug)
(import stdlib.format)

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
    [text (format.format "{:?}" v)]
    (tasks.cleanup-vec v)
    (__tl_string_length (& text))))