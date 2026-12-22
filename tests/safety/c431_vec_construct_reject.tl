;; #12562: a Vec made from hand-made parts.
(import stdlib.vector)

(define cleaned : i64
  0)

(define (note! [_value : i64]) : unit
  (set! cleaned (+ cleaned 1)))

(defstruct Token
  (:cleanup drop-token)
  (value i64 (:cleanup note!)))

(import (vector.vector Token) as tokens)

(define (forge [state : tokens.SlotState] [spare : (__tl_dyn-array u64)]) : tokens.Vec
  (tokens.Vec state 0 1 spare))

(define (main) : i64
  0)