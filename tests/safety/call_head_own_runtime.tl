;; An imported module's own `string-length` shadows the builtin (#12365).
(import call_head_own)

(define (main) : i64
  (call_head_own.f))