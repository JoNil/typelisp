;; A user module exporting a function value for ctfe_checked_value_alias_reject.
(module ctfe_checked_value_alias_dep)

(define (first [a : String] [_b : String]) : String
  a)

(define pick : (-> String String String)
  first)