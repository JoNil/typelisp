(import stdlib.debug)
(import stdlib.format)
(import stdlib.queue)

(defstruct PtrNode
  (ptr (Ptr i64)))

(define (clone-ptr-node [v : (& PtrNode)]) : PtrNode
  (PtrNode v.ptr))

(import (stdlib.debug.derive PtrNode) as ptr-node-debug)
(import (queue.deque PtrNode) as pdq)

(define (main) : i64
  (let
    [q (pdq.new)]
    [args (format.args "{:?}" q)]
    (string-length (format.format args))))