;; #11671: the lambda stores through a captured `&mut`.
(import stdlib.string)

(defstruct HS
  (s String)
  (n i64))

(define (main) : i64
  (let
    [k (HS "" 1)]
    (let
      [p (&mut k)]
      [f
        (lambda ([i : i64]) : unit
          (set! p.s (string.append "ab" "cd")))]
      (with-arena z (f 1)))
    42))