;; #12562: replacing the slots and bitmap of a Vec at once.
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
    [v : tokens.Vec (tokens.new)]
    (tokens.push! v (Token 1))
    (set! v.state (tokens.SlotState (__tl_make-array) (__tl_make-array bool 0)))
    (tokens.cleanup-vec v)
    cleaned))