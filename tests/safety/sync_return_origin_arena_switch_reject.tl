(import stdlib.arena)
(import stdlib.string)
(import stdlib.sync)
(import (sync.channel String) as texts)

;; Temporarily switches the TLS active arena to a non-atomic arena via
;; tl_arena_set before allocating: must NOT be treated as fresh in caller's arena.
(define (build-with-arena-switch [other : i64]) : String
  (let
    [prev : i64 (arena.tl_arena_current)]
    (unsafe
      (arena.tl_arena_set other))
    (let
      [s : String (string.append "switched" "-arena")]
      (unsafe
        (arena.tl_arena_set prev))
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
              (build-with-arena-switch
                (unsafe
                  (arena.raw-handle ordinary)))))
            [(texts.SendOk) 42]
            [_ 2]))])))