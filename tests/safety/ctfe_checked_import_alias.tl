;; An import alias spelled like a builtin calls what the checker selected, in
;; comptime as at run time.
(import stdlib.string.>int as string-length)

(define (main) : i64
  (if (= (comptime (string-length "42")) (string-length "42"))
    42
    1))