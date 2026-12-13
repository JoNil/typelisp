;; #11675: an enum variant built through an import alias keeps its payload's
;; region.
(import stdlib.arena)
(import stdlib.string)
(import holders as h)

(define saved : String
  "")

(define (lend [a : arena.Arena]) : unit
  (match (h.Slot.Full (in-arena a (string.append "x" "y")))
    [(h.Slot.Full text) (set! saved text)]
    [_ unit]))

(define (main) : i64
  (let
    [a : arena.Arena (arena.make)]
    (lend a)
    (arena.destroy-safe! a)
    (string.string-length saved)))