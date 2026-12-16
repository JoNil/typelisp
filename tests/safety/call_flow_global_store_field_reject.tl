;; #11558: the arena's own body stores a struct with its handle into a field of
;; a global, which another function reads after the end.
(import stdlib.arena)
(import stdlib.string)

(defstruct Holder
  (a arena.Arena)
  (n i64))

(defstruct Slot
  (h Holder)
  (n i64))

(define (hold [a : arena.Arena]) : Holder
  (Holder a 1))

(define kept : Slot
  (Slot (hold (arena.make)) 0))

(define (late) : i64
  (string.string-length (in-arena kept.h.a (string.append "ab" "cd"))))

(define (main) : i64
  (let
    [o (arena.make)]
    (set! kept.h (hold o))
    (arena.destroy-safe! o)
    (late)))