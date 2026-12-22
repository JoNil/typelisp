;; #12562: a defdispatch variant that writes the bitmap.
(import stdlib.vector)

(define cleaned : i64
  0)

(define (note! [_value : i64]) : unit
  (set! cleaned (+ cleaned 1)))

(defstruct Token
  (:cleanup drop-token)
  (value i64 (:cleanup note!)))

(import (vector.vector Token) as tokens)

(define (revive-scalar! [v : (&mut tokens.Vec)]) : unit
  (set! (array-ref v.state.live 0) true))

(defdispatch revive! (scalar revive-scalar!))

(define (main) : i64
  (let
    [v : tokens.Vec (tokens.new)]
    (tokens.push! v (Token 1))
    (revive! (&mut v))
    (tokens.cleanup-vec v)
    cleaned))