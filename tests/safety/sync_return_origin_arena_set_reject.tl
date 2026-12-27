(import stdlib.arena)
(import stdlib.string)
(import stdlib.sync)
(import (sync.channel String) as texts)

;; Switching the active arena via `arena.set!` must fail closed.
(define (build-with-arena-set [other : i64]) : String
  (let
    [prev : i64 (arena.tl_arena_current)]
    (unsafe
      (arena.set! (arena.from-raw-handle other)))
    (let
      [s : String (string.append "switched" "-set")]
      (unsafe
        (arena.set! (arena.from-raw-handle prev)))
      s)))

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
              (build-with-arena-set
                (unsafe
                  (arena.raw-handle ordinary)))))
            [(texts.SendOk) 42]
            [_ 2]))])))