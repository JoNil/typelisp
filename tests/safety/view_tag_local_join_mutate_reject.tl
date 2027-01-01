;; #13417: a local multi-view join still tracks both borrows for ownership.
(defstruct N
  (b (Box i64)))

(define (bad [g : (& x N)] [own : (&mut z N)] [c : i64]) : i64
  (let
    [r
      (if (= c 1)
        g.b
        (& (deref own)).b)]
    (begin
      (set! (deref own.b) 99)
      (deref r))))

(define (main) : i64
  (let
    [g (N (box 7))]
    [o (N (box 8))]
    (bad (& g) (&mut o) 0)))