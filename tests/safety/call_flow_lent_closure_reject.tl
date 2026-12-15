;; #11668: a closure allocates through a captured handle field.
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

(define (run [f : (-> unit)]) : unit
  (f))

(define (main) : i64
  (let
    [o (arena.make)]
    [h (mk o)]
    (run
      (lambda () : unit
        (in-arena h.a (st))))
    (arena.destroy-safe! o)
    (string.string-length (string.append (& all.s) "x"))))