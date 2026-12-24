;; Reading the own function's aggregate out of the stdlib result (#12843).
(import stdlib.string)

(defstruct Big
  (a i64)
  (b i64)
  (c i64)
  (s String))

(define (string-append [a : (& a str)] [_b : (& b str)]) : Big
  (Big 1 2 3 (string.copy a)))

(define (main) : i64
  (let
    [x (string.append "ab" "cd")]
    (string.string-length x.s)))