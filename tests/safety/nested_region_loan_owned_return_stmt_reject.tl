;; #12864: `return` does not turn a `(in p (in y T))` view into the arena's own
;; value.
(import stdlib.arena)

(defstruct BoxHolder
  (b (Box i64)))

(define (steal
  [_o : (& (arena.Arena p))]
  [_y : (& y BoxHolder)]
  [v : (in p (in y (Box i64)))]) : (in p (Box i64))
  (return v))

(define (main) : i64
  0)