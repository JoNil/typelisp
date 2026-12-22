;; Bare length retains its builtin argument diagnostic.
(define (main) : i64
  (comptime (length true)))