;; #12626: nor may a user macro make a vector module.
(defmacro (forge) : Module
  `(begin
    (module stdlib.vector.generated.core.viamacro)
    (defstruct IntoIter
      (n i64)
      (secret i64 (:opaque)))
    (define (secret [iter : (& IntoIter)]) : i64
      iter.secret)))

(import (forge) as fake)

(define (main) : i64
  (let
    [zeroed (make-array fake.IntoIter 1)]
    (fake.secret (& (array-ref zeroed 0)))))