;; #12864: callback loan comparison must peel outer arena tags to compare the
;; underlying non-brand reference loan owners (`x` vs `y`).
(import stdlib.arena)

(defstruct BoxHolder
  (b (Box i64)))

(define (take-y
  [_o : (& (arena.Arena p))]
  [_x : (& x BoxHolder)]
  [_y : (& y BoxHolder)]
  [v : (in p (in y (Box i64)))]) : i64
  (deref v))

(define (take-cb
  [_f
    : (->
      (& (arena.Arena p))
      (& x BoxHolder)
      (& y BoxHolder)
      (in p (in x (Box i64)))
      i64)]) : i64
  0)

(define (main) : i64
  (take-cb take-y))