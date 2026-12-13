;; #11675: calling a field of a local named like the import alias uses the
;; local, so it is rejected after the arena holding its closure is destroyed.
(import stdlib.arena)
(import stdlib.string)
(import holders as h)

(defstruct Calls
  (Named (-> String i64 i64))
  (n i64))

(define (main) : i64
  (let
    [base : i64 5]
    [a : arena.Arena (arena.make)]
    [h
      (in-arena
        a
        (Calls
          (lambda ([text : String] [n : i64]) : i64
            (+ base (+ n (string.string-length text))))
          1))]
    (arena.destroy-safe! a)
    (h.Named "xy" 4)))