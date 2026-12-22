;; So does one used after a repeated import of a loaded module.
(import generated_macro_error_path_dep as macros)
(import generated_import_repeated_reject_dep as source)

(macros.emit-after-import)

(define (main) : i64
  (z.broken))