(import stdlib.debug)
(import stdlib.queue)

(defstruct BadItem
  (run (-> i64 i64)))

(define (clone-bad-item [v : (& BadItem)]) : BadItem
  (BadItem v.run))

(import (queue.deque BadItem) as bad-dq)
(import (stdlib.debug.derive bad-dq.Deque) as bad-dq-debug)

(define (main) : i64
  0)