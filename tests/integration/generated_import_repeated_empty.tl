;; A generated import loads a module without declarations. A later generated
;; import still finds the module.
(defmacro (first-scope) : Module
  `(begin
    (module generated.import_empty_first)
    (import decls_generated_import_empty as empty)
    (define (answer) : i64
      20)))

(defmacro (second-scope) : Module
  `(begin
    (module generated.import_empty_second)
    (import decls_generated_import_empty)
    (import decls_generated_import_empty.*)
    (define (answer) : i64
      22)))

(import (first-scope) as first)
(import (second-scope) as second)

(define (main) : i64
  (+ (first.answer) (second.answer)))