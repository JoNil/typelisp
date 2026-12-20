;; A direct view through &mut retains write permission until its last use.
(import stdlib.arena)
(import stdlib.string)

(defstruct Inner
  (text String)
  (n i64))

(defstruct Outer
  (:lifetimes k)
  (item (in k Inner)))

(define (bump [i : (&mut t Inner)]) : unit
  (set! i.n (+ i.n 1)))

(define (update
  [scratch : (& s (arena.Arena owner))]
  [w : (&mut owner (Outer owner))]) : i64
  (in-arena
    scratch
    (let
      [i w.item]
      (bump (&mut i))
      w.item.n)))

(define (main) : i64
  (let
    [owner (arena.make)]
    [w (in-arena owner (Outer (Inner (string.copy "text") 41)))]
    [result (update (& owner) (&mut w))]
    (arena.destroy-safe! owner)
    result))