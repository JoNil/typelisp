;: A cleanup-owning vector at the doubling boundary traps before its capacity,
;: length or slot state changes. The length and capacity are forged so no
;: huge allocation is needed to reach the boundary.
(import stdlib.vector)

(define (close-token [_value : i64]) : unit
  unit)

(defstruct CleanupToken
  (:cleanup cleanup-token)
  (value i64 (:cleanup close-token)))

(import (vector.vector CleanupToken) as tokens)

(define (main) : i64
  (with
    ([items (tokens.new) tokens.cleanup-vec])
    (set! items.len 4611686018427387904)
    (set! items.capacity 4611686018427387904)
    (tokens.push-ref! (&mut items) (CleanupToken 1))
    (tokens.len (& items))))