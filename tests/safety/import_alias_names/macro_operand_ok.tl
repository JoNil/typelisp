;; `writer` is an alias of `quiet` here, whatever module is named so elsewhere:
;; the call in the operand has no effect.
(import stdlib.string)
(import kept)
(import quiet as writer)
(import uses_writer)

(defmacro (twice [e : Expr]) : i64
  `(+ ,e ,e))

(define (show [v : (& r kept.Big)]) : i64
  (let
    [view : (& r str) (& v.s)]
    [_k : i64 (twice (writer.f))]
    (string.string-length view)))

(define (main) : i64
  (begin
    (kept.init)
    (show (& kept.g))))