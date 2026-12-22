;; #12562: a pattern that takes a Vec apart.
(import stdlib.vector)

(define cleaned : i64
  0)

(define (note! [_value : i64]) : unit
  (set! cleaned (+ cleaned 1)))

(defstruct Token
  (:cleanup drop-token)
  (value i64 (:cleanup note!)))

(import (vector.vector Token) as tokens)

(define (forge [v : (& tokens.Vec)]) : i64
  (match v
    [(tokens.Vec state len capacity spare) (deref len)]))

(define (main) : i64
  0)