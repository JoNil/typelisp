;; stdlib.string declares no `string-append`, and an own one does not make it a
;; member (#12843).
(import stdlib.string)

(define (string-append [_a : i64] [_b : i64]) : i64
  5)

(define (main) : i64
  (string.string-append 1 2))