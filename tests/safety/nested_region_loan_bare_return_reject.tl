;; #12864: a `(in p (in y T))` view is not returned as an owned box.
(import stdlib.arena)

(defstruct BoxHolder
  (b (Box i64)))

(define (steal
  [_o : (& (arena.Arena p))]
  [_y : (& y BoxHolder)]
  [v : (in p (in y (Box i64)))]) : (Box i64)
  v)

(define (main) : i64
  0)