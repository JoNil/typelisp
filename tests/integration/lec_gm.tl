(defmacro (mk) : Module
  `(begin
    (module gen.lec_flat)
    (defstruct Cell
      (v i64))
    (defenum Shape
      (Sq i64)
      (Ci i64))
    (define (mkc) : Cell
      (Cell 11))
    (define (mks) : Shape
      (Sq 11))
    (define (get) : i64
      11)))

;; Names of `mk` with other meanings, for a second flat import.
(defmacro (other) : Module
  `(begin
    (module gen.lec_other)
    (defstruct Cell
      (v i64)
      (w i64))
    (defenum Shape
      (Ci i64)
      (Sq i64))
    (define (mks) : Shape
      (Ci 9))
    (define (get) : i64
      9)))