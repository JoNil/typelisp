(import stdlib.arena)
(import stdlib.string)
(import stdlib.sync)
(import (sync.channel String) as texts)

;; Switching the active arena via a `with` cleanup callee directly inside
;; `(in-arena owner ...)` before a fresh allocation must fail closed.
(define (switch-on-cleanup [other : i64]) : unit
  (unsafe
    (arena.tl_arena_set other)))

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
                (with
                  ([_h
                      (unsafe
                        (arena.raw-handle ordinary))
                      switch-on-cleanup])
                  unit)
                (string.append "direct" "-with-cleanup"))))
            [(texts.SendOk) 42]
            [_ 2]))])))