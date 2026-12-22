;; Each output uses a module macro before its own `defmacro`. The macro's error
;; is located here, not in the importing file.
(defmacro (emit) : Decls
  `(begin
    (import (late) as z)
    (defmacro (late) : Module
      `(begin
        (module generated.error_path_late)
        (define (broken) : i64
          (missing-late 1))))))

(defmacro (emit-after-import) : Decls
  `(begin
    (import generated_import_repeated_reject_dep as dep)
    (import (later) as z)
    (defmacro (later) : Module
      `(begin
        (module generated.error_path_later)
        (define (broken) : i64
          (missing-later 1))))))