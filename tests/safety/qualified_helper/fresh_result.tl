;; `string.append` returns a fresh String, so `text` may change while the result
;; is live, although an own `string-append` returns a borrow of it (#12843).
(import stdlib.string)

(define (string-append [a : (& a str)] [_b : (& b str)]) : (& a str)
  a)

(define (main) : i64
  (let
    [text : String (string.copy "abcdefghijklmnopqrst")]
    [joined (string.append (& text) "u")]
    (set! text "changed")
    (* 2 (string.string-length joined))))