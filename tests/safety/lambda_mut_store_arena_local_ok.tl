;; #11671: a storing lambda, capturing only a string, on a value that dies with the arena.
(import stdlib.string)

(defstruct HS
  (s String)
  (n i64))

(define (main) : i64
  (let
    [prefix "ab"]
    [f
      (lambda ([m : (&mut HS)]) : unit
        (set! m.s (string.append prefix "cd")))]
    (with-arena
      z
      (let
        [k (HS "" 38)]
        (f (&mut k))
        (+ k.n (string.string-length (& k.s)))))))