;; Aliasing the matched owner place in a guarded arm while `&mut` payload stays live must fail.
(import stdlib.string)

(defenum Wrap
  (One String)
  (Empty))

(define (check-owner [w : (& Wrap)]) : bool
  (match w
    [(One s) (> (string.string-length s) 0)]
    [Empty false]))

(define (bad) : i64
  (let
    [w : Wrap (Wrap.One (string.copy "abc"))]
    (match (&mut w)
      [(One s)
        (if (check-owner (& w))
          (begin
            (set! (deref s) (string.copy "z"))
            1)
          0)]
      [Empty 0])))