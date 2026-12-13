;; #11671: the lambda is called through a struct field.
(import stdlib.string)

(defstruct HS
  (s String)
  (n i64))

(defstruct Ops
  (f (-> (&mut HS) unit)))

(define (main) : i64
  (let
    [k (HS "" 1)]
    [o
      (Ops
        (lambda ([m : (&mut HS)]) : unit
          (set! m.s (string.append "ab" "cd"))))]
    (with-arena z (o.f (&mut k)))
    42))