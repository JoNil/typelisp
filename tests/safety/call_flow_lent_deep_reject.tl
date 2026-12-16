;; #11668: a callee two calls down keeps what it allocates under a handle field.
(import stdlib.arena)
(import stdlib.string)

(defstruct Holder
  (a arena.Arena)
  (n i64))

(define gs : String
  "")

(define (hold [a : arena.Arena]) : Holder
  (Holder a 1))

(define (mk) : String
  (string.append "ab" "cd"))

(define (st) : unit
  (set! gs (mk)))

(define (st2) : unit
  (st))

(define (main) : i64
  (let
    [o (arena.make)]
    [h (hold o)]
    (in-arena h.a (st2))
    (arena.destroy-safe! o)
    (string.string-length (string.append gs "x"))))