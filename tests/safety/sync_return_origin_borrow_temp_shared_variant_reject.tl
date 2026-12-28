(import stdlib.arena)
(import stdlib.string)
(import stdlib.sync)
(import (sync.channel String) as texts)

;; Two enums share bare variant `Hit`: the first has no cleanup, the second has
;; a cleanup hook that switches the active arena. `main` is defined before the
;; helper so `tc-sync-borrow-temp-may-cleanup?` runs before the helper is
;; typechecked/retargeted and must fail closed on the ambiguous bare variant.
(define (switch-on-drop [h : i64]) : unit
  (unsafe
    (arena.tl_arena_set h)))

(defenum Plain
  (Hit i64))

(defenum SwitchEnum
  (:cleanup close-switch-enum)
  (Hit i64 (:cleanup switch-on-drop)))

(define (read-sw [s : (& SwitchEnum)]) : i64
  (match s
    [(SwitchEnum.Hit h) h]))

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
              (build-via-shared-variant
                (unsafe
                  (arena.raw-handle ordinary)))))
            [(texts.SendOk) 42]
            [_ 2]))])))

(define (build-via-shared-variant [other : i64]) : String
  (let
    [_ : i64 (read-sw (& (Hit other)))]
    (string.append "switched" "-via-shared-variant")))