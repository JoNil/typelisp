;; A generated import of a loaded module still rejects an item it lacks.
(import generated_import_repeated_reject_dep)

(defmacro (scope) : Module
  `(begin
    (module generated.neg_missing)
    (import generated_import_repeated_reject_dep.absent)
    (define (answer) : i64
      (absent))))

(import (scope) as s)

(define (main) : i64
  (s.answer))