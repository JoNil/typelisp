;; #11668: what a callee allocates through a handle field ends at a rewind.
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
    [p (arena.phase o)]
    [h (mk o)]
    (keep (& h))
    (arena.rewind-safe! p)
    (string.string-length (string.append gs "x"))))