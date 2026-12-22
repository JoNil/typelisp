;; #12562: a closure that writes the bitmap of the Vec it captures.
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
      [r (&mut v)]
      [mark!
        (lambda () : unit
          (set! (array-ref r.state.live 0) true))]
      (mark!))
    (tokens.cleanup-vec v)
    cleaned))