;; Objects that never leave their function share frame bytes once one is dead;
;; objects whose address reaches a call have bytes of their own. So nothing here
;; is passed on: the function itself writes and reads each object at an index it
;; does not know, which keeps the object in memory. `b` starts late in the life
;; of `a`, and `c` may take the place of one that has ended.
(defstruct Triple
  (x i64)
  (y i64)
  (z i64))

;; Recursive, so it stays a call and its result is unknown.
(define (same [x : i64] [n : i64]) : i64
  (if (<= n 0)
    x
    (same x (- n 1))))

(define (straight [s : i64]) : i64
  (let
    [i : i64 (same 3 s)]
    [bad : i64 0]
    [a (make-array i64 4)]
    (set! (array-ref a i) (+ s 100))
    (set! (array-ref a (- i 1)) (+ s 101))
    (set! (array-ref a (- i 3)) (+ s 102))
    (unless (= (array-ref a (same 3 s)) (+ s 100)) (+= bad 1))
    (unless (= (array-ref a (same 2 s)) (+ s 101)) (+= bad 1))
    (let
      [b (make-array i64 6)]
      (set! (array-ref b (- i 3)) (+ s 200))
      (set! (array-ref b i) (+ s 201))
      (set! (array-ref b (+ i 2)) (+ s 202))
      (unless (= (array-ref a (same 3 s)) (+ s 100)) (+= bad 1))
      (unless (= (array-ref a (same 0 s)) (+ s 102)) (+= bad 1))
      (let
        [c (make-array i64 5)]
        (set! (array-ref c (- i 3)) (+ s 300))
        (set! (array-ref c (+ i 1)) (+ s 301))
        (unless (= (array-ref b (same 0 s)) (+ s 200)) (+= bad 1))
        (unless (= (array-ref b (same 3 s)) (+ s 201)) (+= bad 1))
        (unless (= (array-ref b (same 5 s)) (+ s 202)) (+= bad 1))
        (unless (= (array-ref c (same 0 s)) (+ s 300)) (+= bad 1))
        (unless (= (array-ref c (same 4 s)) (+ s 301)) (+= bad 1))))
    bad))

;; Objects of one arm, and one that starts after the join, beside `outer`.
(define (branches [s : i64]) : i64
  (let
    [i : i64 (same 1 s)]
    [bad : i64 0]
    [outer (make-array i64 3)]
    (set! (array-ref outer i) s)
    (set! (array-ref outer (+ i 1)) (+ s 1))
    (set! (array-ref outer (- i 1)) (+ s 2))
    (if (= (bit-and s 1) 0)
      (let
        [even (make-array i64 4)]
        (set! (array-ref even (- i 1)) (+ s 10))
        (set! (array-ref even (+ i 2)) (+ s 11))
        (unless
          (=
            (+ (array-ref even (same 0 s)) (array-ref even (same 3 s)))
            (+ s (+ s 21)))
          (+= bad 1)))
      (let
        [odd (make-array i64 7)]
        (set! (array-ref odd (- i 1)) (+ s 20))
        (set! (array-ref odd (+ i 5)) (+ s 21))
        (unless
          (=
            (+ (array-ref odd (same 0 s)) (array-ref odd (same 6 s)))
            (+ s (+ s 41)))
          (+= bad 1))))
    (let
      [late (make-array i64 5)]
      (set! (array-ref late (- i 1)) (+ s 30))
      (set! (array-ref late (+ i 3)) (+ s 31))
      (unless (= (array-ref outer (same 0 s)) (+ s 2)) (+= bad 1))
      (unless (= (array-ref outer (same 1 s)) s) (+= bad 1))
      (unless (= (array-ref outer (same 2 s)) (+ s 1)) (+= bad 1))
      (unless (= (array-ref late (same 0 s)) (+ s 30)) (+= bad 1))
      (unless (= (array-ref late (same 4 s)) (+ s 31)) (+= bad 1)))
    bad))

;; `keep` is written before the loop and read early in each trip, so in the text
;; its last read comes before `step` starts. The next trip still needs it.
(define (loops [n : i64]) : i64
  (let
    [i : i64 (same 2 n)]
    [bad : i64 0]
    [trip : i64 0]
    [keep (make-array i64 3)]
    (set! (array-ref keep i) 70)
    (set! (array-ref keep (- i 2)) 71)
    (while (< trip n)
      (unless (= (array-ref keep (same 2 trip)) 70) (+= bad 1))
      (unless (= (array-ref keep (same 0 trip)) 71) (+= bad 1))
      (let
        [step (make-array i64 5)]
        (set! (array-ref step (- i 2)) trip)
        (set! (array-ref step (+ i 2)) (+ trip 1))
        (unless (= (array-ref step (same 0 trip)) trip) (+= bad 1))
        (unless (= (array-ref step (same 4 trip)) (+ trip 1)) (+= bad 1)))
      (+= trip 1))
    bad))

;; Copies of a whole object: the copy and its source are alive together.
(define (copies [s : i64]) : i64
  (let
    [i : i64 (same 1 s)]
    [bad : i64 0]
    [a : (Array Triple 2) (array (Triple s 2 3) (Triple 4 5 6))]
    [before : (Array Triple 2) a]
    [one : Triple (array-ref a i)]
    (set! (array-ref a i) (Triple 7 8 (+ s 9)))
    (set! (array-ref a (- i 1)) (Triple 10 11 12))
    (let
      [k : i64 (same 1 s)]
      [t : Triple (array-ref before k)]
      [u : Triple (array-ref a k)]
      [v : Triple (array-ref before (- k 1))]
      (unless (= (+ t.x (+ t.y t.z)) 15) (+= bad 1))
      (unless (= (+ u.x (+ u.y u.z)) (+ s 24)) (+= bad 1))
      (unless (= (+ v.x (+ v.y v.z)) (+ s 5)) (+= bad 1))
      (unless (= (+ one.x (+ one.y one.z)) 15) (+= bad 1)))
    bad))

(define (main) : i64
  (unless (= (straight 7) 0) (return 1))
  (unless (= (+ (branches 8) (branches 9)) 0) (return 2))
  (unless (= (loops 5) 0) (return 3))
  (unless (= (copies 6) 0) (return 4))
  42)