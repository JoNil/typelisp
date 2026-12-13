;; #11671: a storing lambda used outside any arena.
(import stdlib.string)

(defstruct HS
  (s String)
  (n i64))

(define (main) : i64
  (let
    [k (HS "" 38)]
    [f
      (lambda ([m : (&mut HS)]) : unit
        (set! m.s (string.append "ab" "cd")))]
    (f (&mut k))
    (let
      [n (with-arena z (string.string-length (& k.s)))]
      (+ k.n n))))