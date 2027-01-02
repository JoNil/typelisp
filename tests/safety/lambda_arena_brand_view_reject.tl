;; #12873: a lifetime that is both a parameter arena's brand and a loan's can tag a
;; borrowed view, which the lambda must name. Unnamed, this overwrites what `s` reads.
(import stdlib.arena)

(defstruct S
  (n (Box i64))
  (x i64))

(defenum V
  (A S)
  (B i64 i64))

(defstruct G
  (:lifetimes p)
  (b (Box (&mut p V)))
  (n i64))

(define (close [v : (&mut p V)]) : unit
  (set! (deref v) (V.B 1234567 1)))

(define (view [g : (& x (G p))]) : (in x (Box (&mut p V)))
  g.b)

(define (go [_o : (& (arena.Arena x))] [g : (& x (G p))]) : i64
  (match (& (deref (deref g.b)))
    [(A s)
      (begin
        (with-arena
          z
          (close
            (deref
              ((lambda ([q : (& x (G p))]) : (Box (&mut p V))
                  (if (= q.n 1)
                    (view q)
                    q.b))
                g))))
        (deref s.n))]
    [_ 90]))

(define (main) : i64
  (let
    [o (arena.make)]
    [v (V.A (S (box 7) 1))]
    [h (in-arena o (box (G (box (&mut v)) 1)))]
    (go (& o) (& (deref h)))))