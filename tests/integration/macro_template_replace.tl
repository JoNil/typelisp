;; `replace!` in a declaration macro's template (#12538). This file's own
;; `expr-replace` must never be called in its place.
(import stdlib.comptime)

(define (expr-replace [a : i64] [b : i64]) : i64
  (* a b))

(defmacro (gen-module) : Module
  `(begin
    (module gen.template_replace)
    (define (f) : i64
      (let
        [x : i64 3]
        (+ (replace! x 7) x)))))

(import (gen-module) as g)

(defmacro (gen-decls) : Decls
  `(begin
    (define (f) : i64
      (let
        [x : i64 4]
        (+ (* 2 (replace! x 7)) x)))))

(gen-decls)

;; The same node, built by a macro instead of written in the template.
(defmacro (gen-built) : Decls
  `(begin
    (define (built) : i64
      (let
        [x : i64 5]
        (+ (* 2 ,(comptime.expr-replace `x `7)) x)))))

(gen-built)

(define (main) : i64
  ;; 10 + 15 + 17 = 42
  (+ (g.f) (f) (built)))