;; #11675: a selected, renamed struct import keeps its argument's region.
(import stdlib.arena)
(import stdlib.string)
(import holders.Named as Label)

(define saved : String
  "")

(define (lend [a : arena.Arena]) : unit
  (let
    [text (in-arena a (string.append "x" "y"))]
    [held (Label text 1)]
    (set! saved held.text)))

(define (main) : i64
  (let
    [a : arena.Arena (arena.make)]
    (lend a)
    (arena.destroy-safe! a)
    (string.string-length saved)))