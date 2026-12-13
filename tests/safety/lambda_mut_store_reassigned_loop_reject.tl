;; #11671: the assignment follows the call in a loop.
(import stdlib.string)

(define kept : String
  "")

(define (main) : i64
  (let
    [f
      (lambda ([i : i64]) : unit
        unit)]
    [i : i64 0]
    (while (< i 2)
      (with-arena z (f 1))
      (set!
        f
        (lambda ([i : i64]) : unit
          (set! kept (string.append "ab" "cd"))))
      (+= i 1))
    42))