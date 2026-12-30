;; #12655: moving the owner while a repointed loop reference cursor is live must be E0207.
(defstruct M
  (a i64)
  (b i64)
  (p (Box i64)))

(defstruct G
  (m M)
  (o M))

(define (mg) : G
  (G (M 1 0 (box 1)) (M 2 0 (box 2))))

(define (drop-g [g : G]) : i64
  g.m.a)

(define (main) : i64
  (let
    [g (mg)]
    [u (& g.m)]
    [r : i64 0]
    [i : i64 0]
    (while (< i 2)
      (begin
        (set! r (+ (* r 10) u.a))
        (set! u (& g.o))
        (set! i (+ i 1))))
    (+ (drop-g g) u.a r)))