;; #12628, #12639: a view cannot be assigned: nor a join
;; that `in-arena` passes on.
;; The matched part holds a reference, so its view isn't recorded as one.
(import stdlib.arena)

(defstruct K
  (:lifetimes p)
  (g (& p i64))
  (bx (Box i64))
  (n i64))

(defenum EK
  (:lifetimes p)
  (Y (K p))
  (N))

(defstruct HK
  (:lifetimes p)
  (e (EK p)))

(define (f [a : (& (arena.Arena x))] [b : (&mut x (HK x))] [g : (& x i64)]) : i64
  (match b.e
    [(Y p)
      (let
        [u
          (in-arena
            a
            (if (= p.n 1)
              p
              (let
                [q p]
                q)))]
        (set! u (in-arena a (K g (box 2) 2)))
        (+ (* 10 p.n) u.n))]
    [(N) 0]))

(define (main) : i64
  0)