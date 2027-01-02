(import stdlib.format)
(import stdlib.queue)

(defstruct NoDebug
  (value i64))

(define (clone-no-debug [v : (& NoDebug)]) : NoDebug
  (NoDebug v.value))

(import (queue.deque NoDebug) as ndq)

(define (main) : i64
  (let
    [q (ndq.new)]
    (format.format "{:?}" q))
  0)