;; The stdlib function returns a String: this returned part of its address (#12843).
(import stdlib.string)

(define (string-append [_a : (& a str)] [_b : (& b str)]) : i64
  5)

(define (main) : i64
  (string.append "ab" "cd"))