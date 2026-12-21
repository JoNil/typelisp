;; The comptime twin of call_head_selected's aliased import.
(module call_head_alias_ct)

(import call_head_dep.zero as length)

(define (f) : i64
  (+ (comptime (length "abcd")) 38))