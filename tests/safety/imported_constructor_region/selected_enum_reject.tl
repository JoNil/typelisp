;; #11675: a variant of a selected, renamed enum import keeps its payload's
;; region.
(import stdlib.arena)
(import stdlib.string)
(import holders.Slot as Place)

(define saved : String
  "")

(define (lend [a : arena.Arena]) : unit
  (match (Place.Full (in-arena a (string.append "x" "y")))
    [(Place.Full text) (set! saved text)]
    [_ unit]))

(define (main) : i64
  (let
    [a : arena.Arena (arena.make)]
    (lend a)
    (arena.destroy-safe! a)
    (string.string-length saved)))