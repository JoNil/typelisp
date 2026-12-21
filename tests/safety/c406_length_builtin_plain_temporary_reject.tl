;; The builtin `length` still rejects a borrowed temporary operand (#12380).
(define (main) : i64
  (length (& (array 1 2 3))))