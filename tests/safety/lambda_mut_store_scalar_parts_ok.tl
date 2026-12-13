;; #11671: a struct or variant of literals and scalar variables, fields and results allocates nothing.
(import stdlib.string)

(defstruct HS
  (s String)
  (n i64))

(defenum Mode
  (Idle)
  (Level String i64))

(defstruct Rec
  (h HS)
  (mode Mode)
  (n i64))

(define (twice [n : i64]) : i64
  (* n 2))

(define (main) : i64
  (let
    [r (Rec (HS "" 0) Mode.Idle 5)]
    [by-parameter
      (lambda ([m : (&mut Rec)] [n : i64]) : unit
        (set! m.mode (Mode.Level "level" n)))]
    [by-field
      (lambda ([m : (&mut Rec)]) : unit
        (set! m.h (HS "held" m.n)))]
    [by-call
      (lambda ([m : (&mut Rec)]) : unit
        (let
          [n (+ (twice m.h.n) 1)]
          (set! m.h (HS "call" (- n 1)))
          (set! m.h (HS "local" n))))]
    (with-arena
      z
      (begin
        (by-parameter (&mut r) 31)
        (by-field (&mut r))
        (by-call (&mut r))))
    (match (& r.mode)
      [(Mode.Level _ n) (+ n r.h.n)]
      [_ 1])))