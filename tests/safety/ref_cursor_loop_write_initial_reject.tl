;; #12655: writing the initial target while a repointed loop reference cursor may still point to it must be E0207.
(defstruct M
  (a i64)
  (b i64)
  (p (Box i64)))

(defstruct G
  (m M)
  (o M))

(define (mg) : G
  (G (M 1 0 (box 1)) (M 2 0 (box 2))))

(define (main) : i64
  (let
    [g (mg)]
    [u (& g.m)]
    [r : i64 0]
    [i : i64 0]
    (while (< i 2)
      (begin
        (set! g.m.a 99)
        (set! r (+ (* r 10) u.a))
        (set! u (& g.o))
        (set! i (+ i 1))))
    r))