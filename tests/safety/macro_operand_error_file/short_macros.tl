;; Shorter than its callers, so that a line of theirs is not one of this file.
(define (narrow-id [x : i32]) : i32
  x)

(defmacro (bind-narrow [v : i64]) : i64
  `(let
    [t : i32 ,v]
    (cast t : i64)))

(defmacro (pass-narrow [v : i64]) : i64
  `(cast (narrow-id ,v) : i64))

(defmacro (bind-expr [v : Expr]) : i64
  `(let
    [t : i32 ,v]
    (cast t : i64)))