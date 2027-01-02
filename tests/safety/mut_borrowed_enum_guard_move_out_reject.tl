;; Moving out of a `&mut` payload inside a guarded arm condition must fail (E0208).
(import stdlib.string)

(defenum Wrap
  (One String)
  (Empty))

(define (non-empty? [s : String]) : bool
  (> (string.string-length (& s)) 0))

(define (bad [w : (&mut Wrap)]) : i64
  (match w
    [(One s)
      (if (non-empty? (deref s))
        1
        0)]
    [Empty 0]))