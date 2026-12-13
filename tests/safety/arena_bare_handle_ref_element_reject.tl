;; A handle read from an array behind a reference keeps its lifetime (#11558).
(import stdlib.arena)
(import stdlib.string)

(define saved : arena.Arena
  (arena.make))

(define (stash [xs : (& (Array arena.Arena 2))]) : unit
  (set! saved (array-ref xs 0)))

(define (main) : i64
  0)