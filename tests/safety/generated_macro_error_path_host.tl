;; The importer of a splice without a `Module` row, declared under another name.
(module actual.error_path_host)

(import generated_macro_error_path_dep as macros)

(macros.emit)

(define (answer) : i64
  (z.broken))