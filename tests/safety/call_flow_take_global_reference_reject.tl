;; #11653: a callee stores content through a local reference to a global.
(import stdlib.arena)
(import stdlib.string)

(defstruct HS
  (s String)
  (n i64))

(define (steal [s : (&mut HS)]) : String
  (replace! s.s ""))

(defstruct Bag
  (s String)
  (n i64))

(define all : Bag
  (Bag "" 0))

(define (put! [b : (&mut Bag)] [s : String]) : unit
  (set! b.s s))

(define (reg! [s : String]) : unit
  (let
    [r (&mut all)]
    (put! r s)))

(define (main) : i64
  (let
    [a (arena.make)]
    [h (in-arena a (HS (string.append "ab" "cd") 1))]
    [s (steal (&mut h))]
    (reg! s)
    (arena.destroy-safe! a)
    (string.string-length (string.append (& all.s) "x"))))