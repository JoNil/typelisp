;; An own function spelled like a string helper is what its bare call names, and
;; never what `string.x` names (#12843).
(import stdlib.string)
(import stdlib.string as text)

(define (string-append [a : i64] [b : i64]) : i64
  (+ a b))

(define (string-concat [a : i64]) : i64
  (* a 3))

(define (int->string [_a : i64] [_b : i64]) : i64
  5)

(define (main) : i64
  (let
    [joined : String (string.append "ab" (text.append "c" "de"))]
    [more : String (string.concat joined (string.int->string 1234567))]
    (if (string.eq more "abcde1234567")
      (+ (string-append 20 10) (string-concat 2) (int->string 1 2) 1)
      1)))