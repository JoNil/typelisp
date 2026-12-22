;; #12628, #12639: a view cannot be assigned: a `String` field.
(import stdlib.string)

(defstruct T
  (s String)
  (n i64))

(define (main) : i64
  (let
    [t (T "a" 1)]
    [u (& t).s]
    [n (string.string-length u)]
    (set! u "b")
    (+ n (string.string-length u))))