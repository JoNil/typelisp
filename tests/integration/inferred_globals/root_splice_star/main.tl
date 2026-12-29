;; A root-module macro that splices a star import alongside an inferred global
;; must resolve the star import against the module's symbols in top-env.
(import other)

(defmacro (gen) : Decls
  '(begin
    (import other.*)
    (define g
      (+ (f) base))))

(gen)

(define (main) : i64
  g)