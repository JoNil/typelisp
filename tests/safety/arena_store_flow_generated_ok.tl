;; The callee-store flow (#11706) follows a function a macro generated.
(import stdlib.arena)
(import stdlib.string)

(defstruct HS
  (s String)
  (n i64))

(defmacro (def-store [name : Expr]) : Decls
  `(define (,name [m : (&mut HS)] [s : String]) : unit
    (set! m.s s)))

(def-store store!)

(define (main) : i64
  (let
    [k (HS "" 1)]
    (with-arena z (store! (&mut k) "lit"))
    (if (string.eq (& k.s) "lit")
      0
      1)))