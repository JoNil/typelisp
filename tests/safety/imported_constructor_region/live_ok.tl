;; #11675: imported constructors still build values used inside their arena.
(import stdlib.arena)
(import stdlib.string)
(import holders)
(import (holders.family String) as gen)

(define kept : holders.Named
  (holders.Named "" 0))

(define (wrap [text : String]) : holders.Named
  (holders.Named text 1))

(define (main) : i64
  (let
    [a : arena.Arena (arena.make)]
    [inner : i64
      (in-arena
        a
        (let
          [named (holders.Named (string.append "ab" "cd") 10)]
          [wrapped (wrap (string.append "ab" "c"))]
          [made (gen.Named (string.append "a" "b") 20)]
          (+
            (+ named.n made.n)
            (+
              (string.string-length wrapped.text)
              (match (gen.Slot.Full (string.append "ab" "cde"))
                [(gen.Slot.Full text) (string.string-length text)]
                [_ 0])))))]
    (arena.destroy-safe! a)
    (set! kept (holders.Named (string.append "ab" "cd") 0))
    (+ inner (string.string-length kept.text))))