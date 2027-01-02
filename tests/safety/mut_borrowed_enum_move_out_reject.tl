;; Moving a non-Copy payload out of its `&mut` binding via deref must fail (E0208).
(import stdlib.string)

(defenum Wrap
  (One String)
  (Empty))

(define (take [s : String]) : i64
  (string.string-length (& s)))

(define (bad [w : (&mut Wrap)]) : i64
  (match w
    [(One s) (take (deref s))]
    [Empty 0]))