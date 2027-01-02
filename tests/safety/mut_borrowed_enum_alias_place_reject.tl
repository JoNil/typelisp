;; Accessing the matched owner place while a `&mut` payload binding is live must fail.
(import stdlib.string)

(defenum Wrap
  (One String)
  (Empty))

(define (use-both [s : (&mut String)] [w : (& Wrap)]) : i64
  (let
    [_ w]
    (string.string-length (& (deref s)))))

(define (bad) : i64
  (let
    [w : Wrap (Wrap.One (string.copy "abc"))]
    (match (&mut w)
      [(One s) (use-both s (& w))]
      [Empty 0])))