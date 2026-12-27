(import stdlib.arena)
(import stdlib.string)
(import stdlib.sync)
(import (sync.channel String) as texts)

;; A borrowed temporary carrying a `:cleanup` hook that switches the active
;; arena inside a helper function must prevent claiming fresh caller-arena
;; storage.
(define (switch-on-drop [h : i64]) : unit
  (unsafe
    (arena.tl_arena_set h)))

(defstruct Switcher
  (:cleanup close-switcher)
  (h i64 (:cleanup switch-on-drop)))

(define (read-sw [s : (& Switcher)]) : i64
  s.h)

(define (build-via-temp-drop [other : i64]) : String
  (let
    [_ : i64 (read-sw (& (Switcher other)))]
    (string.append "switched" "-via-temp-drop")))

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
              (build-via-temp-drop
                (unsafe
                  (arena.raw-handle ordinary)))))
            [(texts.SendOk) 42]
            [_ 2]))])))