;; #12562: a user macro that expands to a bitmap write.
(import stdlib.vector)

(define cleaned : i64
  0)

(define (note! [_value : i64]) : unit
  (set! cleaned (+ cleaned 1)))

(defstruct Token
  (:cleanup drop-token)
  (value i64 (:cleanup note!)))

(import (vector.vector Token) as tokens)

(defmacro (revive! [v : Expr]) : Expr
  `(set! (array-ref (__tl_struct-get (__tl_struct-get ,v state) live) 0) true))

(define (main) : i64
  (let
    [v : tokens.Vec (tokens.new)]
    (tokens.push! v (Token 1))
    (revive! v)
    (tokens.cleanup-vec v)
    cleaned))