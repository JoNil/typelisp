;; #12562: moving the bitmap of one Vec into another.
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
    [w : tokens.Vec (tokens.new)]
    (set! v.state.live w.state.live)
    (tokens.cleanup-vec v)
    cleaned))