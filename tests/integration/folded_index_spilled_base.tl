;; The base of `a[j + 1]` lives in the frame and `j` dies at the access: the
;; reloaded base must not replace `j` in its register.
(define seen : i64
  1)

(define (same [k : i64]) : i64
  k)

(define hook : (-> i64 i64)
  same)

(define (note [k : i64])
  (:cold) : i64
  (begin
    (set! seen (+ seen (hook k)))
    seen))

(define (put
  [a : (&mut (Array i64 12))]
  [p : i64]
  [q : i64]
  [r : i64]
  [s : i64])
  (:cold) : i64
  (let
    [x : i64 (note p)]
    [y : i64 (note q)]
    [z : i64 (note r)]
    [w : i64 (note s)]
    [j : i64 (bit-and (note 0) 7)]
    (set! (array-ref a (+ j 1)) y)
    (+ x (+ y (+ z (+ w (+ p (+ q (+ r s)))))))))

(define (main) : i64
  (let
    [a : (Array i64 12) (array 0 0 0 0 0 0 0 0 0 0 0 0)]
    [t : i64 (put (&mut a) 1 1 1 1)]
    (+ (* 10 t) (array-ref a 6))))