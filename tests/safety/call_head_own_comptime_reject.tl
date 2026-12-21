;; Comptime rejects the call call_head_own makes to its own `string-length`.
(import call_head_own_ct)

(define (main) : i64
  (call_head_own_ct.f))