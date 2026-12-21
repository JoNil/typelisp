;; An imported module's own `string-length` is the call it makes (#12365).
(module call_head_own)

(define (f) : i64
  (+ (string-length "abcd") 38))

(define (string-length [_s : String]) : i64
  0)