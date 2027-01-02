;; Accessing the scrutinee reference while a `&mut` payload binding is live must fail.
(import stdlib.string)

(defenum Wrap
  (One String)
  (Empty))

(define (use-both [s : (&mut String)] [w : (& Wrap)]) : i64
  (let
    [_ w]
    (string.string-length (& (deref s)))))

(define (bad [w : (&mut Wrap)]) : i64
  (match (&mut (deref w))
    [(One s) (use-both s (& (deref w)))]
    [Empty 0]))