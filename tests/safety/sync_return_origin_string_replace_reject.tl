(import stdlib.arena)
(import stdlib.string)
(import stdlib.sync)
(import (sync.channel String) as texts)

;; stdlib.string/replace returns its input parameter unchanged when `old` is
;; not found, so it must NOT be accepted as a fresh allocation.
(define (main) : i64
  (let
    [owner : arena.Arena (arena.make-atomic)]
    [ordinary : String (string.append "default" "-arena")]
    (match (texts.create 1)
      [(texts.CreateErr _) 1]
      [(texts.CreateOk ch-owned)
        (with
          ([ch ch-owned texts.release])
          (match (texts.send
            (& ch)
            (in-arena owner (string.replace ordinary "missing" "x")))
            [(texts.SendOk) 42]
            [_ 2]))])))