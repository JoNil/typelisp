;; The retired bare `string-concat` spelling is unbound whether or not the
;; module imports `stdlib.string`.
(define (joined) : String
  (string-concat "ab" "cd"))

(define (main) : i64
  42)