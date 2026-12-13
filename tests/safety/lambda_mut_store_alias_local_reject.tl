;; #11671: the store goes through a local alias of the parameter.
(import stdlib.string)

(defstruct HS
  (s String)
  (n i64))

(define (main) : i64
  (let
    [k (HS "" 1)]
    [f
      (lambda ([m : (&mut HS)]) : unit
        (let
          [q m]
          (set! q.s (string.append "ab" "cd"))))]
    (with-arena z (f (&mut k)))
    42))