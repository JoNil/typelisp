;; Selected and aliased imports in an imported module are the calls it makes.
(module call_head_selected)

(import call_head_dep.length)
(import call_head_dep.zero as string-length)

(define (f) : i64
  (+ (length "abcd") (string-length "abcd") 38))