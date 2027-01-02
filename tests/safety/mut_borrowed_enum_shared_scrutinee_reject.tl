;; Mutably borrowing an enum through a shared reference must fail (E0207).
(import stdlib.string)

(defenum Wrap
  (One String)
  (Empty))

(define (bad [w : (& Wrap)]) : unit
  (match (&mut (deref w))
    [(One s) (set! (deref s) (string.copy "x"))]
    [Empty unit]))