;; Loads `pair` under its own name.
(import pair)

(define (other) : i64
  (pair.go
    (lambda () : i64
      0)))