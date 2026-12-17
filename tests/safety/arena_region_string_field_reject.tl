;; #11921: a region-tagged string handed to a stdlib call is still followed into a `&mut` field.
(import stdlib.arena)
(import stdlib.string)

(defstruct HS
  (s String)
  (n i64))

(define (fill [d : (&mut HS)]) : unit
  (let
    [t (in-arena (arena.current) (string.append "ab" "cd"))]
    (string.string-length (& t))
    (set! d.s t)))

(define (main) : i64
  (let
    [k (HS "" 0)]
    (with-scratch
      (begin
        (fill (&mut k))
        unit))
    (string.string-length k.s)))