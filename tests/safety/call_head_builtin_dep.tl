;; Bare `length` here is the builtin whatever its importer defines (#12358).
(module call_head_builtin_dep)

(import stdlib.string)

(define (own [n : i64]) : i64
  (+ n (length "abcd")))

(define (own-ct [n : i64]) : i64
  (+ n (comptime (length "abcd"))))

(define (own-string [n : i64]) : i64
  (+ n (string-length "abcd")))