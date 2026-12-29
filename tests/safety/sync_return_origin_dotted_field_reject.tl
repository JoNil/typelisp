(import stdlib.arena)
(import stdlib.string)
(import stdlib.sync)
(import (sync.channel String) as texts)
(import sync_return_origin_dotted_field_mod as m)

;; Calling a function pointer field on an imported module global `(m.holder.f ...)`
;; is an indirect call that may switch the active arena and must fail closed.
(define (build-via-imported-field [other : i64]) : String
  (m.holder.f other)
  (string.append "switched" "-via-dotted-field"))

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
              (build-via-imported-field
                (unsafe
                  (arena.raw-handle ordinary)))))
            [(texts.SendOk) 42]
            [_ 2]))])))