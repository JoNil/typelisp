;; Modules that import each other's inferred globals, `cycle_right` first. Which
;; module's initializers run first differs, so only their types are used.
(import cycle_right)
(import cycle_left)

(define (types-only [_ : cycle_right.Side] [_ : i64]) : i64
  0)

(define (main) : i64
  (match cycle_right.right-inferred
    [(cycle_right.Payload n)
      (+
        (+ n cycle_left.left)
        (types-only cycle_left.left-type-only cycle_right.other-copy))]
    [_ 0]))