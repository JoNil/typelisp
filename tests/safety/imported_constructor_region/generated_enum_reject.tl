;; #11675: a generated module's variant keeps its payload's region.
(import stdlib.arena)
(import stdlib.string)
(import holders)
(import (holders.family String) as gen)

(define saved : String
  "")

(define (lend [a : arena.Arena]) : unit
  (match (gen.Slot.Full (in-arena a (string.append "x" "y")))
    [(gen.Slot.Full text) (set! saved text)]
    [_ unit]))

(define (main) : i64
  (let
    [a : arena.Arena (arena.make)]
    (lend a)
    (arena.destroy-safe! a)
    (string.string-length saved)))