(import macro_head)
(import nest)

(define (main) : i64
  (let
    [g (macro_head.T 5)]
    (nest.grade-score (& g))))