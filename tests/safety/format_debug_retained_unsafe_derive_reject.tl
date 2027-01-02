(import stdlib.debug)
(import stdlib.format)

(defstruct PtrNode
  (ptr (Ptr i64)))

(import (stdlib.debug.derive PtrNode) as ptr-node-debug)

(define (main) : i64
  (let
    [p : (Ptr i64)
      (unsafe
        (int->ptr 16 : (Ptr i64)))]
    [node (PtrNode p)]
    [args (format.args "{:?}" node)]
    (string-length (format.format args))))