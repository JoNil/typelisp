(import stdlib.arena)

(defstruct Inner
  (text String)
  (n i64))

(defstruct Container
  (item Inner))

(define (get [w : (&mut k Container)]) : (in k Inner)
  w.item)

(define (caller
  [scratch : (& s (arena.Arena owner))]
  [w : (&mut owner Container)]) : unit
  (in-arena
    scratch
    (let
      [i (get w)]
      (set! i.n 7))))

(define (main) : i64
  0)