;; Generated modules import a source module the program already holds, in every
;; import form. Each one binds the module's values and macros.
(import generated_import_repeated_dep)

(defmacro (plain-scope) : Module
  `(begin
    (module generated.import_repeated_plain)
    (import generated_import_repeated_dep)
    (define (answer) : i64
      (generated_import_repeated_dep.three! (generated_import_repeated_dep.one)))))

(defmacro (aliased-scope) : Module
  `(begin
    (module generated.import_repeated_aliased)
    (import generated_import_repeated_dep as dep)
    (define (answer) : i64
      (dep.three! (dep.one)))))

(defmacro (wildcard-scope) : Module
  `(begin
    (module generated.import_repeated_wildcard)
    (import generated_import_repeated_dep.*)
    (define (answer) : i64
      (three! (one)))))

(defmacro (selected-scope) : Module
  `(begin
    (module generated.import_repeated_selected)
    (import generated_import_repeated_dep.one as single)
    (import generated_import_repeated_dep.three!)
    (define (answer) : i64
      (+ (single) (three! 1)))))

(import (plain-scope) as plain)
(import (aliased-scope) as aliased)
(import (wildcard-scope) as wildcard)
(import (selected-scope) as selected)

(define (main) : i64
  (+
    29
    (+
      (+ (plain.answer) (aliased.answer))
      (+ (wildcard.answer) (selected.answer)))))