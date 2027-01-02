;; Storing a shorter-lived `&mut local` into a nested `(&mut b (&mut a Cell))` payload must fail.
(import stdlib.string)

(defstruct Cell
  (n i64)
  (s String))

(defenum E
  (:lifetimes a)
  (Wrap (&mut a Cell)))

(define (put! [slot : (&mut b (&mut a Cell))] [v : (&mut a Cell)]) : unit
  (set! (deref slot) v))

(define (bad [e : (&mut b (E a))]) : unit
  (let
    [local (Cell 0 (string.copy "x"))]
    (match e
      [(Wrap r) (put! r (&mut local))])))