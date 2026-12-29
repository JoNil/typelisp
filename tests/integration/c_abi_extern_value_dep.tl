;; A module whose C extern is used as a function value by its importers and by
;; its own code.
(defstruct Triple
  (:repr c)
  (a i64)
  (b i64)
  (c i64))

(unsafe
  (extern (triple-make [n : i64]) : Triple (:symbol "cabi_value_triple_make")))

(unsafe
  (extern (triple-score [k : i64] [t : Triple] [m : i64]) : i64 (:symbol "cabi_value_triple_score")))

(define (maker) : (-> i64 Triple)
  (unsafe
    triple-make))