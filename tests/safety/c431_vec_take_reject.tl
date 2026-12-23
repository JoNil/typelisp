;; #12562: take on the slots and bitmap of a Vec, even inside unsafe, is private
;; to stdlib source. The other `c431_vec_*` cases pin the opaque fields.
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
    (unsafe
      (__tl_array-take! v.state.slots v.state.live 0))
    (tokens.cleanup-vec v)
    cleaned))