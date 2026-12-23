;; User code still gets the steps through `for` and `vector`, also from its own
;; macro, a template function and a loop in a loop.
(import stdlib.comptime)
(import stdlib.vector)

(define closed : i64
  0)

(define (add! [value : i64]) : unit
  (+= closed value))

(defstruct Token
  (:cleanup close-token)
  (value i64 (:cleanup add!)))

(import (vector.vector Token) as tokens)

(defmacro (each-token [items : Expr]) : unit
  `(for [token ,items]
    (close-token token)))

(define (close-all [comptime weight : i64] [items : (Array Token 2)]) : unit
  (for [token items]
    (+= closed weight)
    (close-token token)))

(define (main) : i64
  (let
    [stored : tokens.Vec (tokens.new)]
    (each-token (array (Token 1) (Token 2)))
    (close-all 3 (array (Token 4) (Token 5)))
    (for [left (array (Token 1) (Token 1))]
      [right (array (Token 2) (Token 2))]
      (close-token left)
      (close-token right))
    (tokens.push! stored (Token 7))
    (tokens.push! stored (Token 8))
    (for [token stored]
      (close-token token))
    (when (!= closed 39) (return closed))
    42))