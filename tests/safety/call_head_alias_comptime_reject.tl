;; Comptime rejects a call to an aliased import in an imported module.
(import call_head_alias_ct)

(define (main) : i64
  (call_head_alias_ct.f))