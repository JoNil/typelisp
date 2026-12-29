(import stdlib.arena)
(import stdlib.sync)
(import (sync.channel String) as texts)

(unsafe
  (extern (foreign-make-string) : String (:symbol "foreign_make_string")))

(define (from-extern) : String
  (unsafe
    (foreign-make-string)))

(define (main) : i64
  (let
    [owner : arena.Arena (arena.make-atomic)]
    (match (texts.create 1)
      [(texts.CreateErr _) 1]
      [(texts.CreateOk ch-owned)
        (with
          ([ch ch-owned texts.release])
          (match (texts.send (& ch) (in-arena owner (from-extern)))
            [(texts.SendOk) 42]
            [_ 2]))])))