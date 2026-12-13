;; #11671: a lambda inside the lambda stores.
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
          [g
            (lambda ([p : (&mut HS)]) : unit
              (set! p.s (string.append "ab" "cd")))]
          (g m)))]
    (with-arena z (f (&mut k)))
    42))