;; #11668: a callee allocates through a handle field and keeps the result.
(import stdlib.arena)
(import stdlib.string)

(defstruct Holder
  (a arena.Arena)
  (n i64))

(define gs : String
  "")

(define (mk [a : arena.Arena]) : Holder
  (Holder a 1))

(define (keep [h : (& Holder)]) : unit
  (set! gs (in-arena h.a (string.append "ab" "cd"))))

(define (main) : i64
  (let
    [o (arena.make)]
    [h (mk o)]
    (keep (& h))
    (arena.destroy-safe! o)
    (string.string-length (string.append gs "x"))))