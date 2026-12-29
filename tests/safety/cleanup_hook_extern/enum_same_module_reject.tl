;; An enum payload :cleanup hook cannot name an unsafe extern, even in its own
;; module (#12885).
(unsafe
  (extern (c-close [fd : i64]) : unit (:symbol "tl_arena_poison_enable")))

(defenum Res
  (:cleanup close-res)
  (Open i64 (:cleanup c-close))
  (Closed))

(define (main) : i64
  0)