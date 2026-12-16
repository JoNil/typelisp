;; A match-arm binder that shadows the foreach index is read as the binder,
;; not as the foreach index, in array subscripts and `%` (#11819).
(define src : (Array i64 8)
  (array 10 11 12 13 14 15 16 17))

(define (main) : i64
  (let
    [out : (Array i64 4) (array 0 0 0 0)]
    [mods : (Array i64 4) (array 0 0 0 0)]
    (foreach
      ([i : i64 0 4])
      (set!
        (array-ref out i)
        (match (+ i 1)
          [i (array-ref src i)])))
    (foreach
      ([i : i64 0 4])
      (set!
        (array-ref mods i)
        (match (+ i 1)
          [i (% i 3)])))
    (if (and
      (= (array-ref out 2) 13)
      (= (array-ref mods 0) 1)
      (= (array-ref mods 1) 2)
      (= (array-ref mods 2) 0)
      (= (array-ref mods 3) 1))
      42
      1)))