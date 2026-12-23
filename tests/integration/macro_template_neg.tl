;; `neg` in a declaration macro's template: `(- x)` is not a negation.
(defmacro (gen-module) : Module
  `(begin
    (module gen.template_neg)
    (define (f [x : i64]) : i64
      (+ (neg x) 13))))

(import (gen-module) as g)

(defmacro (gen-decls) : Decls
  `(begin
    (define (f [x : f64]) : f64
      (+ (neg x) 35.0))))

(gen-decls)

(define (main) : i64
  ;; 10 + 32 = 42
  (+ (g.f 3) (cast (f 3.0) : i64)))