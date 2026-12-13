;; #11671: both calls have the macro's source span; only the second one stores.
(import stdlib.string)

(defstruct HS
  (s String)
  (n i64))

(defmacro (fill [f : Expr] [k : Expr]) : Expr
  `(,f (&mut ,k)))

(define (main) : i64
  (let
    [k (HS "" 1)]
    [bump
      (lambda ([m : (&mut HS)]) : unit
        (set! m.n 2))]
    [store
      (lambda ([m : (&mut HS)]) : unit
        (set! m.s (string.append "ab" "cd")))]
    (with-arena
      z
      (begin
        (fill bump k)
        (fill store k)))
    42))