(defstruct I
  (n i64)
  (b (Box i64)))

(define (f [p0 : (&mut x I)] [q : (&mut x I)]) : i64
  (let
    [p p0]
    [z (& (deref p).n)]
    (set!
      (deref p).n
      (begin
        (set! p q)
        99))
    (deref z)))

(define (main) : i64
  (let
    [a (I 7 (box 1))]
    [b (I 1 (box 1))]
    (f (&mut a) (&mut b))))