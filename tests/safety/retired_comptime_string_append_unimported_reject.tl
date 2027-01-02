;; Without `(import stdlib.comptime)`, `comptime.string-append` is unbound.
(module comptime)

(define (main) : i64
  (comptime (length (comptime.string-append "ab" "cd"))))