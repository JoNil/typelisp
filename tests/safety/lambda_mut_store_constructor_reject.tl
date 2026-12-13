;; #11671: a variant constructed around the allocation.
(import stdlib.string)

(defstruct HS
  (s String)
  (n i64))

(defenum Os
  (None)
  (Has String))

(defstruct HO
  (o Os))

(define (main) : i64
  (let
    [k (HO Os.None)]
    [f
      (lambda ([m : (&mut HO)]) : unit
        (set! m.o (Os.Has (string.append "ab" "cd"))))]
    (with-arena z (f (&mut k)))
    42))