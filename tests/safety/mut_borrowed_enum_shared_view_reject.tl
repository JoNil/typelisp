;; Mutating a `&mut` enum payload matched through a shared view of a holder must fail.
(import stdlib.string)

(defenum Wrap
  (One String)
  (Empty))

(defstruct Holder
  (:lifetimes b)
  (item (&mut b Wrap)))

(define (bad [h : (& a (Holder b))]) : unit
  (match h.item
    [(One s) (set! (deref s) (string.copy "x"))]
    [Empty unit]))