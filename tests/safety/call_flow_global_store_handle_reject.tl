;; #11558: the arena's own body stores a handle copied from it into a global,
;; which another function reads after the end.
(import stdlib.arena)
(import stdlib.string)

(defstruct Holder
  (a arena.Arena)
  (n i64))

(define kept : arena.Arena
  (arena.make))

(define (hold [a : arena.Arena]) : Holder
  (Holder a 1))

(define (late) : i64
  (string.string-length (in-arena kept (string.append "ab" "cd"))))

(define (main) : i64
  (let
    [o (arena.make)]
    [h (hold o)]
    (set! kept h.a)
    (arena.destroy-safe! o)
    (late)))