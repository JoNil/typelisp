(import state_ok as entry)

(define (run) : unit
  (let
    [pair : entry.Pair (entry.Pair 20 1)]
    (entry.add pair.left)
    (entry.add (entry.twice (+ pair.right 10)))))