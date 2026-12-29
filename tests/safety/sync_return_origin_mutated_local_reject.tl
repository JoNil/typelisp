(import stdlib.arena)
(import stdlib.string)
(import stdlib.sync)
(import (sync.channel String) as texts)

;; Reassigns a fresh local with a non-atomic parameter before returning it.
(define (reassigned-local [s : String] [flag : bool]) : String
  (let
    [out : String (string.append "fresh" "-init")]
    (when flag (set! out s))
    out))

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
            (in-arena owner (reassigned-local ordinary true)))
            [(texts.SendOk) 42]
            [_ 2]))])))