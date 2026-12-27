(import stdlib.arena)
(import stdlib.string)
(import stdlib.sync)
(import (sync.channel String) as texts)

;; Switching the active arena via a `with` cleanup callee inside a helper
;; function must prevent the helper from claiming fresh caller-arena storage.
(define (switch-on-cleanup [other : i64]) : unit
  (unsafe
    (arena.tl_arena_set other)))

(define (build-via-with-cleanup [other : i64]) : String
  (with ([_h other switch-on-cleanup]) unit)
  (string.append "switched" "-via-with"))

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
              (build-via-with-cleanup
                (unsafe
                  (arena.raw-handle ordinary)))))
            [(texts.SendOk) 42]
            [_ 2]))])))