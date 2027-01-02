;; `quiet` is an alias of `writer` here, whatever module is named so elsewhere:
;; the call in the operand replaces the global that `view` is of.
(import stdlib.string)
(import kept)
(import writer as quiet)
(import uses_quiet)

(defmacro (twice [e : Expr]) : i64
  `(+ ,e ,e))

(define (show [v : (& r kept.Big)]) : i64
  (let
    [view : (& r str) (& v.s)]
    [_k : i64 (twice (quiet.f))]
    (string.string-length view)))

(define (main) : i64
  (begin
    (kept.init)
    (show (& kept.g))))