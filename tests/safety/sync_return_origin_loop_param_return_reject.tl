(import stdlib.arena)
(import stdlib.iterator)
(import stdlib.string)
(import stdlib.sync)
(import (sync.channel String) as texts)

;; Early return inside a loop returns a parameter from a non-atomic arena.
(define (loop-launder [s : String] [n : i64]) : String
  (for [i (iterator.range 0 n)]
    (when (= i 1) (return s)))
  (string.append "ok" "-tail"))

(define (main) : i64
  (let
    [owner : arena.Arena (arena.make-atomic)]
    [ordinary : String (string.append "default" "-arena")]
    (match (texts.create 1)
      [(texts.CreateErr _) 1]
      [(texts.CreateOk ch-owned)
        (with
          ([ch ch-owned texts.release])
          (match (texts.send (& ch) (in-arena owner (loop-launder ordinary 3)))
            [(texts.SendOk) 42]
            [_ 2]))])))