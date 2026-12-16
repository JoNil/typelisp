;; #11668: a body stores what it allocates through a handle field.
(import stdlib.arena)
(import stdlib.string)

(defstruct Bag
  (s String)
  (n i64))

(define all : Bag
  (Bag "" 0))

(define (put! [b : (&mut Bag)] [s : String]) : unit
  (set! b.s s))

(define (st) : unit
  (set! all.s (string.append "ab" "cd")))

(defstruct Holder
  (a arena.Arena)
  (n i64))

(define (mk [a : arena.Arena]) : Holder
  (Holder a 1))

(define (main) : i64
  (let
    [o (arena.make)]
    [h (mk o)]
    (set! all.s (in-arena h.a (string.append "ab" "cd")))
    (arena.destroy-safe! o)
    (string.string-length (string.append (& all.s) "x"))))