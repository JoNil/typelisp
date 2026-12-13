;; #11671: literals, scalars and inline values of them allocate nothing in the caller's arena.
(import stdlib.string)

(defstruct HS
  (s String)
  (n i64))

(defenum Mode
  (Idle)
  (Named String)
  (Level i64))

(defstruct Rec
  (s String)
  (n i64)
  (mode Mode)
  (h HS)
  (t (Tuple i64 String)))

(define (main) : i64
  (let
    [r (Rec "" 1 Mode.Idle (HS "" 1) (tuple 1 ""))]
    [f
      (lambda ([m : (&mut Rec)] [long : bool]) : unit
        (set! m.n 2)
        (set!
          m.s
          (if long
            "long"
            "x"))
        (set!
          m.mode
          (match m.n
            [2 (Mode.Named "two")]
            [_ Mode.Idle]))
        (set! m.h (HS "held" 3))
        (set! m.t (tuple 4 "tup")))]
    (with-arena
      z
      (let
        [_ (string.append "aaaaaaaaaaaaaaaa" "bbbbbbbbbbbbbbbb")]
        (f (&mut r) true)))
    (let
      [w (string.append "zzzzzzzzzzzzzzzz" "yyyyyyyyyyyyyyyy")]
      (if (and
        (string.eq (& r.s) "long")
        (string.eq (& r.h.s) "held")
        (string.eq (& (tuple-ref r.t 1)) "tup")
        (= (+ r.n r.h.n (tuple-ref r.t 0)) 9)
        (match (& r.mode)
          [(Mode.Named s) (string.eq s "two")]
          [_ false])
        (= (string.string-length w) 32))
        42
        1))))