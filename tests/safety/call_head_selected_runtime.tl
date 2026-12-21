;; Selected and aliased imports of an imported module shadow the builtins.
(import call_head_selected)

(define (main) : i64
  (call_head_selected.f))