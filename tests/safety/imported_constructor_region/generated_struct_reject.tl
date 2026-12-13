;; #11675: a generated module's struct keeps its argument's region.
(import stdlib.arena)
(import stdlib.string)
(import holders)
(import (holders.family String) as gen)

(define saved : String
  "")

(define (lend [a : arena.Arena]) : unit
  (let
    [text (in-arena a (string.append "x" "y"))]
    [held (gen.Named text 1)]
    (set! saved held.text)))

(define (main) : i64
  (let
    [a : arena.Arena (arena.make)]
    (lend a)
    (arena.destroy-safe! a)
    (string.string-length saved)))