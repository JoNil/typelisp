;; #12864: a `(in p (in y T))` view is not returned as another arena's.
(import stdlib.arena)

(defstruct BoxHolder
  (b (Box i64)))

(define (relabel
  [_o : (& (arena.Arena p))]
  [_y : (& y BoxHolder)]
  [_q : (& (arena.Arena q))]
  [v : (in p (in y (Box i64)))]) : (in q (in y (Box i64)))
  v)

(define (main) : i64
  0)