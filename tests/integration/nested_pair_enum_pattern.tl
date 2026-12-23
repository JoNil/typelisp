;; A nested pattern on a two-word enum field dispatches on the pair's tag word
;; alone; the payload word beside it must not matter (#12444).
(defenum In
  (A i64)
  (B i64)
  (C))

(defenum Out
  (N)
  (S In)
  (T In i64))

(define (f [o : Out])
  (:cold) : i64
  (match o
    [(S (A x)) (+ x 1)]
    [(S (B x)) (+ x 2)]
    [(S (C)) 3]
    [(T (B x) y) (+ (* x 10) y)]
    [(T (A x) y) (- x y)]
    [(T (C) y) y]
    [(N) 9]))

(define (g [o : Out]) : i64
  (match o
    [(S (B x)) x]
    [(S (A x)) (- 0 x)]
    [_ 50]))

(define (main) : i64
  (let
    [bad : i64 0]
    (when (!= (f (S (A -1))) 0) (+= bad 1))
    (when (!= (f (S (B -1))) 1) (+= bad 2))
    (when (!= (f (S C)) 3) (+= bad 4))
    (when (!= (f (T (B 4) 2)) 42) (+= bad 8))
    (when (!= (f (T (A 9) 2)) 7) (+= bad 16))
    (when (!= (f N) 9) (+= bad 32))
    (when (!= (g (S (B 5))) 5) (+= bad 64))
    (when (!= (g (S (A 5))) -5) (+= bad 1))
    (when (!= (g (T C 1)) 50) (+= bad 2))
    (+ 42 bad)))