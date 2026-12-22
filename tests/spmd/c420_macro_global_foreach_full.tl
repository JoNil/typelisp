;; A macro reading a module global in an unmasked foreach whose index has the
;; same name returns the global (#12105). Exit 77 in every mode.
(define x : i64
  77)

(defmacro (read-global-x) : Expr
  `x)

(define (f [a : (&mut (Slice i64))]) : unit
  (foreach ([x : i64 0 8]) (set! (array-ref a x) (read-global-x))))

(define (main) : i64
  (let
    [a (make-array i64 8)]
    (f (&mut a))
    (array-ref a 1)))