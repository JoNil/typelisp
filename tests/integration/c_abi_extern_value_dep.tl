;; A module whose C extern is used as a function value by its importers and by
;; its own code.
(defstruct Triple
  (:repr c)
  (a i64)
  (b i64)
  (c i64))

(extern (triple-make [n : i64]) : Triple (:symbol "cabi_value_triple_make"))
(extern (triple-score [k : i64] [t : Triple] [m : i64]) : i64 (:symbol "cabi_value_triple_score"))

(define (maker) : (-> i64 Triple)
  triple-make)