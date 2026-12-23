(module comptime_global_lib)

(define (twice [comptime n : i64]) : i64
  (* n 2))

;; Specialization rewrites `base` and `use`, and leaves `plain` alone.
(defmacro (generate) : Module
  `(begin
    (module demo.generated.globals)
    (import comptime_global_lib as lib)
    (define base : i64
      (lib.twice 4))
    (define plain : i64
      5)
    (define (use) : i64
      (+ base plain (lib.twice 3)))))