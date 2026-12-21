;; Comptime rejects a call to a selected import in an imported module.
(import call_head_selected_ct)

(define (main) : i64
  (call_head_selected_ct.f))