;; #11675: a struct built through an import alias keeps its String argument's
;; region, so the field cannot outlive the lent arena in a global.
(import stdlib.arena)
(import stdlib.string)
(import holders)

(define saved : String
  "")

(define (lend [a : arena.Arena]) : unit
  (let
    [text (in-arena a (string.append "x" "y"))]
    [held (holders.Named text 1)]
    (set! saved held.text)))

(define (main) : i64
  (let
    [a : arena.Arena (arena.make)]
    (lend a)
    (arena.destroy-safe! a)
    (string.string-length saved)))