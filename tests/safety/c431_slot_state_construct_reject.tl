;; #12562: a SlotState made from hand-made arrays, whose hook would clean a restored slot.
(import stdlib.vector)

(define cleaned : i64
  0)

(define (note! [_value : i64]) : unit
  (set! cleaned (+ cleaned 1)))

(defstruct Token
  (:cleanup drop-token)
  (value i64 (:cleanup note!)))

(import (vector.vector Token) as tokens)

(define (main) : i64
  (let
    [state : tokens.SlotState
      (tokens.SlotState (__tl_make-array) (__tl_make-array bool 0))]
    (tokens.cleanup-slot-state state)
    0))