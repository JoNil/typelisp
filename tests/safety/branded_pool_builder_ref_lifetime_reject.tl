;; Builder must reject constructing a branded Pool using a reference lifetime a.
(import stdlib.string)

(defstruct Pool
  (:lifetimes r)
  (last (in r String))
  (n i64))

(define (bad-mk [x : (& a String)]) : (Pool a)
  (Pool (deref x) 0))

(define (main) : i64
  0)