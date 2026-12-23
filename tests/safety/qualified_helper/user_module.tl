;; `string.append` is the imported user module's function, not an own
;; `string-append` (#12843).
(import user.string)

(define (string-append [_a : i64] [_b : i64]) : i64
  9)

(define (main) : i64
  (string.append 4 10 (- (string-append 1 2) 7)))