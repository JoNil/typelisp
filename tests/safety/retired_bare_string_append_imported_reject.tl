;; Importing stdlib.string does not bring back the retired bare `string-append`.
(import stdlib.string)

(define (joined) : String
  (string-append "ab" "cd"))

(define (main) : i64
  42)