;; A macro-generated import is the only one of stdlib.hash. The generated
;; module's own `modulus` and the entry module's `combine-normalized` repeat
;; names that stdlib.hash declares, and stdlib.hash's macros expand.
(defmacro (hash-scope) : Module
  `(begin
    (module generated.import_stdlib_first)
    (import stdlib.hash)
    (define (modulus) : i64
      7)
    (define (answer) : i64
      (if (= (stdlib.hash.modulus) (modulus))
        0
        (+ (modulus) (- (stdlib.hash.hash-value 5) (stdlib.hash.normalize 5)))))))

(import (hash-scope) as scope)

(define (combine-normalized [left : i64] [right : i64]) : i64
  (+ left right))

(define (main) : i64
  (combine-normalized (scope.answer) 35))