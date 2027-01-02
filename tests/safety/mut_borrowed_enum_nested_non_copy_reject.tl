;; Nested destructuring of a non-Copy payload in a mutable borrowed enum match must fail.
(import stdlib.string)

(defstruct Inner
  (s String))

(defenum Wrap
  (One Inner)
  (Empty))

(define (bad [w : (&mut Wrap)]) : i64
  (match w
    [(One (Inner s)) (string.string-length s)]
    [Empty 0]))