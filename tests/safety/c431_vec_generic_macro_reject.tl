;; #12562: a function generated once per type that writes the bitmap.
(import stdlib.vector)

(define cleaned : i64
  0)

(define (note! [_value : i64]) : unit
  (set! cleaned (+ cleaned 1)))

(defstruct Token
  (:cleanup drop-token)
  (value i64 (:cleanup note!)))

(import (vector.vector Token) as tokens)

(defmacro (reviver [V : type]) : Module
  `(begin
    (module c431.reviver)
    (define (revive! [v : (&mut ,V)]) : unit
      (set! (array-ref v.state.live 0) true))))

(import (reviver tokens.Vec) as reviver)

(define (main) : i64
  (let
    [v : tokens.Vec (tokens.new)]
    (tokens.push! v (Token 1))
    (reviver.revive! (&mut v))
    (tokens.cleanup-vec v)
    cleaned))