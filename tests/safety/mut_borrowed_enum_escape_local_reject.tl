;; Escaping a `&mut` payload reference past a local enum owner must fail.
(import stdlib.io)
(import stdlib.string)

(defenum Wrap
  (One String)
  (Empty))

(define (bad [dummy : (&mut a i64)]) : (&mut a String)
  (let
    [_ dummy]
    [w : Wrap (Wrap.One (string.copy "abc"))]
    (match (&mut w)
      [(One s) s]
      [Empty (io.panic "empty")])))