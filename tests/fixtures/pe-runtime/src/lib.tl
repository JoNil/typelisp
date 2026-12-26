(import stdlib.arena)
(import stdlib.string)

(define (probe [n : i64])
  (:export-symbol "probe") : i64
  (let
    [s (string.int->string n)]
    [a (arena.raw-handle (arena.current))]
    (when (= a 0) (return 100))
    (+ (* 10 (program-argc)) (string.string-length (& s)))))