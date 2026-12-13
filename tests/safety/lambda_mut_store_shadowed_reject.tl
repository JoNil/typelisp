;; #11671: a pattern binding shadows a harmless lambda.
(import stdlib.string)

(defenum Held
  (Held (-> i64 unit)))

(define kept : String
  "")

(define (main) : i64
  (let
    [f
      (lambda ([i : i64]) : unit
        unit)]
    (match (Held.Held
      (lambda ([i : i64]) : unit
        (set! kept (string.append "ab" "cd"))))
      [(Held.Held f) (with-arena z (f 1))])
    42))