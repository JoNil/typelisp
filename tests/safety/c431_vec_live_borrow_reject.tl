;; #12562: a mutable borrow of the bitmap passed to a function.
(import stdlib.vector)

(define cleaned : i64
  0)

(define (note! [_value : i64]) : unit
  (set! cleaned (+ cleaned 1)))

(defstruct Token
  (:cleanup drop-token)
  (value i64 (:cleanup note!)))

(import (vector.vector Token) as tokens)

(define (mark! [live : (&mut (__tl_dyn-array bool))]) : unit
  (set! (array-ref live 0) true))

(define (main) : i64
  (let
    [v : tokens.Vec (tokens.new)]
    (tokens.push! v (Token 1))
    (mark! (&mut v.state.live))
    (tokens.cleanup-vec v)
    cleaned))