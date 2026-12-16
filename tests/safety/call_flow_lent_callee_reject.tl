;; #11668: a callee selects a handle field and calls one that keeps its allocation.
(import stdlib.arena)
(import stdlib.string)

(defstruct Holder
  (a arena.Arena)
  (n i64))

(define gs : String
  "")

(define (mk [a : arena.Arena]) : Holder
  (Holder a 1))

(define (st) : unit
  (set! gs (string.append "ab" "cd")))

(define (keep [h : (& Holder)]) : unit
  (in-arena h.a (st)))

(define (main) : i64
  (let
    [o (arena.make)]
    [h (mk o)]
    (keep (& h))
    (arena.destroy-safe! o)
    (string.string-length (string.append gs "x"))))