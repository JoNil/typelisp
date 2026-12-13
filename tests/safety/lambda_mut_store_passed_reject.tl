;; #11671: the lambda is passed to a function that calls it under an arena.
(import stdlib.string)

(defstruct HS
  (s String)
  (n i64))

(define (run-in [f : (-> (&mut HS) unit)] [k : (&mut HS)]) : unit
  (with-arena z (f k)))

(define (main) : i64
  (let
    [k (HS "" 1)]
    (run-in
      (lambda ([m : (&mut HS)]) : unit
        (set! m.s (string.append "ab" "cd")))
      (&mut k))
    42))