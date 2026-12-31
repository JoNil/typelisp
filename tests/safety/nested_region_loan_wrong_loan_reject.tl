;; #12864: a `(in p (in y T))` view is not returned as a loan of another input.
(import stdlib.arena)

(defstruct BoxHolder
  (b (Box i64)))

(define (relabel
  [_o : (& (arena.Arena p))]
  [_y : (& y BoxHolder)]
  [_z : (& z BoxHolder)]
  [v : (in p (in y (Box i64)))]) : (in p (in z (Box i64)))
  v)

(define (main) : i64
  0)