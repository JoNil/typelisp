;; `Op.C` is the imported cleanup function, not the local enum's constructor.
(import cleanup_hook as Op)

(defenum Op
  (A i64)
  (C i64))

(define (one) : unit
  (let
    [token (Op.Token.Some 21)]
    (Op.C token)))

(define (main) : i64
  (one)
  (one)
  (Op.sum))