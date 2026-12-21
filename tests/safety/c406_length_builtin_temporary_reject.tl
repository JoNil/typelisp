;; A macro template's `length` is the builtin even where the caller defines its
;; own `length`, so a borrowed temporary operand is still rejected (#12380).
(import c406_length_builtin_macro_dep)

(define (length [_v : (& str)]) : i64
  99)

(define (main) : i64
  (c406_length_builtin_macro_dep.count-of (& (array 1 2 3))))