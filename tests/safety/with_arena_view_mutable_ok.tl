(import stdlib.string)

(defstruct Inner
  (text String)
  (n i64))

(defstruct Wrapped
  (item Inner))

(define (main) : i64
  (with-arena
    a
    (let
      [w (Wrapped (Inner (string.copy "x") 41))]
      [r : (&mut a Wrapped) (&mut a w)]
      [i : Inner r.item]
      (set! i.n 42)
      w.item.n)))