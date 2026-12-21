;; The comptime twin of call_head_own: the head is a user declaration.
(module call_head_own_ct)

(define (f) : i64
  (+ (comptime (string-length "abcd")) 38))

(define (string-length [_s : String]) : i64
  0)