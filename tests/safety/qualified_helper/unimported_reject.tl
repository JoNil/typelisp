;; Without the import, `string.append` names nothing (#12843).
(define (string-append [_a : i64] [_b : i64]) : i64
  5)

(define (main) : i64
  (string.append 1 2))