(import stdlib.arena)
(import stdlib.string)
(import stdlib.sync)
(import (sync.channel String) as texts)

;; A locally bound lambda used as a `with` cleanup callee directly inside
;; `(in-arena owner ...)` must fail closed.
(define (main) : i64
  (let
    [owner : arena.Arena (arena.make-atomic)]
    [ordinary : arena.Arena (arena.make)]
    [cleanup : (-> i64 unit)
      (lambda ([other : i64]) : unit
        (unsafe
          (arena.tl_arena_set other)))]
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
                      cleanup])
                  unit)
                (string.append "direct" "-with-lambda"))))
            [(texts.SendOk) 42]
            [_ 2]))])))