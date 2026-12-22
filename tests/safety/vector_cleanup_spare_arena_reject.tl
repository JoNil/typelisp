;; Words of a dying arena must not become the spare of an outer Vec (#11384):
;; no code outside the module can store to `spare` (#12562).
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
    (with-arena r (set! v.spare (__tl_make-array u64 4)))
    (tokens.push! v (Token 1))
    (tokens.cleanup-vec v)
    42))