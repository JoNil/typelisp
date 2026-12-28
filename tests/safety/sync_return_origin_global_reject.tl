(import stdlib.arena)
(import stdlib.string)
(import stdlib.sync)
(import (sync.channel String) as texts)

(defstruct Holder
  (text String))

(define shared-global : Holder
  (Holder "init"))

(define (take-holder [p : (&mut p Holder)]) : String
  (replace! (deref p).text ""))

(define (from-global) : String
  (take-holder (&mut shared-global)))

(define (main) : i64
  (let
    [owner : arena.Arena (arena.make-atomic)]
    (set! shared-global.text (string.append "default" "-arena"))
    (match (texts.create 1)
      [(texts.CreateErr _) 1]
      [(texts.CreateOk ch-owned)
        (with
          ([ch ch-owned texts.release])
          (match (texts.send (& ch) (in-arena owner (from-global)))
            [(texts.SendOk) 42]
            [_ 2]))])))