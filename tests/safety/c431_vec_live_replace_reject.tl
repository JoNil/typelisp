;; #12562: replace! of the bitmap of a Vec.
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
    (let
      [_old : (__tl_dyn-array bool)
        (replace! v.state.live (__tl_make-array bool 1))]
      unit)
    (tokens.cleanup-vec v)
    cleaned))