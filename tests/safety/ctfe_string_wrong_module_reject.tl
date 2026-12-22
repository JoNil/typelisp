;; An unrelated alias named string supplies no string helpers.
(import call_head_dep as string)

(define (main) : i64
  (comptime (length (string.int->string 42))))