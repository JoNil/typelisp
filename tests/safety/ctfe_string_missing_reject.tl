;; The runtime twin is unimported_string_length_reject.tl.
(define (main) : i64
  (comptime (string-length "abcd")))