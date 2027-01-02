;; `read` reads a global that is not borrowed.
(import spare as pair)
(import uses_pair)

(define (read) : i64
  pair.g.a)

(define (main) : i64
  (+ (read) (uses_pair.other)))