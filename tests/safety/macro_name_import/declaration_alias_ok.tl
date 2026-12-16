;; A function is called in expression position, where `test` is no declaration.
(import declaration_lib.twice as test)
(import declaration_lib.make as make-test)

(make-test answer)

(define (main) : i64
  (test (answer)))