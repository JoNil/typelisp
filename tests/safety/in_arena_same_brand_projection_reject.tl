(import stdlib.arena)

(defstruct Inner
  (text String)
  (n i64))

(defstruct Container
  (item Inner))

(define (get [w : (& k Container)]) : (in k Inner)
  w.item)

(define (caller [scratch : (& s (arena.Arena owner))] [w : (& owner Container)]) : (in
    owner
    (Array String 1))
  (in-arena
    scratch
    (let
      [i (get w)]
      [t i.text]
      (array t))))

(define (main) : i64
  0)