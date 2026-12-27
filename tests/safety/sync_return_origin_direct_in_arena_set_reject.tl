(import stdlib.arena)
(import stdlib.string)
(import stdlib.sync)
(import (sync.channel String) as texts)

;; Switching the active arena directly inside `(in-arena owner ...)` before a
;; fresh allocation must fail closed.
(define (main) : i64
  (let
    [owner : arena.Arena (arena.make-atomic)]
    [ordinary : arena.Arena (arena.make)]
    (match (texts.create 1)
      [(texts.CreateErr _) 1]
      [(texts.CreateOk ch-owned)
        (with
          ([ch ch-owned texts.release])
          (match (texts.send
            (& ch)
            (in-arena
              owner
              (begin
                (unsafe
                  (arena.set!
                    (arena.from-raw-handle (arena.raw-handle ordinary))))
                (string.append "direct" "-switch"))))
            [(texts.SendOk) 42]
            [_ 2]))])))