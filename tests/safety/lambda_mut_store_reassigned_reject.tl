;; #11671: the local naming a harmless lambda was assigned one that stores.
(import stdlib.string)

(define kept : String
  "")

(define (main) : i64
  (let
    [f
      (lambda ([i : i64]) : unit
        unit)]
    [g f]
    (set!
      g
      (lambda ([i : i64]) : unit
        (set! kept (string.append "ab" "cd"))))
    (with-arena z (g 1))
    42))