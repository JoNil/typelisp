;; This module does not see value_lib's macro `foo`, so its own function `foo`
;; is fine, and value_lib's `foo` is judged as the plain value it is there.
(import value_lib.get)

(define (foo) : i64
  7)

(test
  valid
  (when
    (!= (+ (foo) (get)) 49)
    (begin
      (array-ref (array 1 2) (- 0 1))
      unit)))

(define (main) : i64
  (if (= (foo) 7)
    (get)
    1))