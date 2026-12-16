;; #11668: a callee keeps the handle it selected through a field.
(import stdlib.arena)
(import stdlib.string)

(defstruct Holder
  (a arena.Arena)
  (n i64))

(define saved : arena.Arena
  (arena.make))

(define (mk [a : arena.Arena]) : Holder
  (Holder a 1))

(define (keep [h : (& Holder)]) : unit
  (in-arena h.a (set! saved (arena.current))))

(define (main) : i64
  (let
    [o (arena.make)]
    [h (mk o)]
    (keep (& h))
    (arena.destroy-safe! o)
    (in-arena saved (string.string-length (string.append "ab" "cd")))))