(import stdlib.debug)
(import stdlib.format)
(import stdlib.queue)

(defstruct PtrWrap
  (p (Ptr i64)))

(define (clone-ptr-wrap [v : (& PtrWrap)]) : PtrWrap
  (PtrWrap v.p))

(import (queue.deque PtrWrap) as pdq)
(import (stdlib.debug.derive pdq.Deque) as pdq-debug)

(define (main) : i64
  (let
    [q (pdq.new)]
    (format.format "{:?}" q))
  0)