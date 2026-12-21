;; The comptime twin of call_head_selected's selected import.
(module call_head_selected_ct)

(import call_head_dep.length)

(define (f) : i64
  (+ (comptime (length "abcd")) 38))