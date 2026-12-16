;; The same forms in the entry module and in an imported one.
(import alias)
(import fns as Op)

(defenum Op
  (A i64)
  (B i64)
  (C))

(define (main) : i64
  (if (= (+ (Op.score Op.C) (Op.score (Op.A 3))) 20)
    (alias.run)
    20))