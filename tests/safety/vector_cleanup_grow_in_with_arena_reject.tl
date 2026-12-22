;; A cleanup-owning Vec grown inside with-arena would keep its slots, liveness
;; map and spare words in the dying arena (#11384).
(import stdlib.vector)

(define (ignore [_value : i64]) : unit
  unit)

(defstruct Token
  (:cleanup drop-token)
  (value i64 (:cleanup ignore)))

(import (vector.vector Token) as tokens)

(define (main) : i64
  (let
    [v : tokens.Vec (tokens.new)]
    (with-arena r (tokens.push-ref! (&mut v) (Token 1)))
    (tokens.cleanup-vec v)
    42))