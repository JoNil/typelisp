(import stdlib.arena)

(defstruct Inner
  (text String)
  (n i64))

(defstruct Container
  (:lifetimes k)
  (item (in k Inner)))

(define (caller
  [scratch : (& s (arena.Arena owner))]
  [w : (&mut owner (Container owner))]) : i64
  (in-arena
    scratch
    (let
      [i w.item]
      (set! i.n 7)
      (+ w.item.n i.n))))

(define (main) : i64
  0)