;; #11891: the alias's module exports macro `T`, so it beats the variant `e.Tok.T`.
(import e.*)
(import g as Tok)

(define (main) : i64
  (val (Tok.T 5)))