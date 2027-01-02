;; Importing stdlib.string does not bring back the retired bare `string-concat`.
(import stdlib.string)

(define (joined) : String
  (string-concat "ab" "cd"))

(define (main) : i64
  42)