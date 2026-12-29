(defstruct Wrapped
  (text String))

(define (bad-for
  [arr : (& a (Array (&mut r (-> (& k Wrapped) (in k String) i64)) 1))]) : i64
  (for [x : (& a (&mut r (-> (& k Wrapped) String i64))) arr]
    (let
      [_y x]
      unit))
  0)

(define (main) : i64
  0)