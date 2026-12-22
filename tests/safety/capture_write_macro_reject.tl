;; #12474: a closure body a macro expands in the caller.
(defstruct Wide
  (a i64)
  (b i64)
  (c i64)
  (d i64))

(defmacro (counter [start : Expr]) : Expr
  `(let
    [s (Wide ,start 0 0 0)]
    (lambda () : i64
      (set! s.a (+ s.a 1))
      s.a)))

(define (main) : i64
  (let
    [f (counter 0)]
    (f)
    (f)))