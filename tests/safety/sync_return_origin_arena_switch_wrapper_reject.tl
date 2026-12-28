(import stdlib.arena)
(import stdlib.string)
(import stdlib.sync)
(import (sync.channel String) as texts)

;; Switching the active arena via a wrapper helper must propagate and fail closed.
(define (switch-to! [other : i64]) : unit
  (unsafe
    (arena.set! (arena.from-raw-handle other))))

(define (build-via-wrapper [other : i64]) : String
  (let
    [prev : i64 (arena.tl_arena_current)]
    (switch-to! other)
    (let
      [s : String (string.append "switched" "-wrapper")]
      (switch-to! prev)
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
              (build-via-wrapper
                (unsafe
                  (arena.raw-handle ordinary)))))
            [(texts.SendOk) 42]
            [_ 2]))])))