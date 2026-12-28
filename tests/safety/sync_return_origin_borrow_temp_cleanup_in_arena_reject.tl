(import stdlib.arena)
(import stdlib.string)
(import stdlib.sync)
(import (sync.channel String) as texts)

;; A borrowed temporary carrying a `:cleanup` hook that switches the active
;; arena directly inside `(in-arena owner ...)` before a fresh allocation must
;; fail closed.
(define (switch-on-drop [h : i64]) : unit
  (unsafe
    (arena.tl_arena_set h)))

(defstruct Switcher
  (:cleanup close-switcher)
  (h i64 (:cleanup switch-on-drop)))

(define (read-sw [s : (& Switcher)]) : i64
  s.h)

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
                (read-sw
                  (&
                    (Switcher
                      (unsafe
                        (arena.raw-handle ordinary)))))
                (string.append "direct" "-temp-drop"))))
            [(texts.SendOk) 42]
            [_ 2]))])))