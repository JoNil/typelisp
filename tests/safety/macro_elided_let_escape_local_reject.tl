;; #13448: escaping a local borrow from a macro `let` is still rejected with E0205.
(defstruct Own
  (s String)
  (n i64))

(defmacro (bad-local) : Expr
  `(let
    [loc (Own "local" 7)]
    (& loc)))

(define (bad [_r : (& Own)]) : (& Own)
  (let
    [q (bad-local)]
    q))

(define (main) : i64
  0)