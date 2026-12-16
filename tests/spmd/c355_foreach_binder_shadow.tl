;; A match-arm or let binder that shadows the foreach index is read as the
;; binder, not as the foreach index, in subscripts, `%`, and calls (#11819).
(define src : (Array i64 8)
  (array 30 10 32 12 35 13 37 14))
(define sub : (Array i64 8)
  (array 10 11 12 13 14 15 16 17))

(define (k1 [x : i64]) : i64
  (if (< (+ x (+ 1 (+ 2 (+ 3 (+ 4 (+ 5 (+ 6 (+ 7 8)))))))) 0)
    0
    (% x 3)))

(define (main) : i64
  (let
    [out : (Array i64 4) (array 0 0 0 0)]
    [mods : (Array i64 4) (array 0 0 0 0)]
    [masked-mod : (Array i64 8) (array 0 0 0 0 0 0 0 0)]
    [if-let-mod : (Array i64 8) (array 0 0 0 0 0 0 0 0)]
    [unmasked-call : (Array i64 8) (array 0 0 0 0 0 0 0 0)]
    (foreach
      ([i : i64 0 4])
      (set!
        (array-ref out i)
        (match (+ i 1)
          [i (array-ref sub i)])))
    (foreach
      ([i : i64 0 4])
      (set!
        (array-ref mods i)
        (match (+ i 1)
          [i (% i 3)])))
    (foreach
      ([i : i64 0 8])
      (when
        (> (array-ref src i) 20)
        (set!
          (array-ref masked-mod i)
          (match (+ i 1)
            [i (% i 3)]))))
    (foreach
      ([i : i64 0 8])
      (set!
        (array-ref if-let-mod i)
        (if (> (array-ref src i) 20)
          (let
            [i : i64 (+ i 1)]
            (% i 3))
          0)))
    (foreach
      ([i : i64 0 8])
      (set!
        (array-ref unmasked-call i)
        (let
          [i : i64 (+ i 1)]
          (k1 i))))
    (if (and
      (= (array-ref out 2) 13)
      (= (array-ref mods 0) 1)
      (= (array-ref mods 1) 2)
      (= (array-ref mods 2) 0)
      (= (array-ref mods 3) 1)
      (= (array-ref masked-mod 0) 1)
      (= (array-ref masked-mod 2) 0)
      (= (array-ref masked-mod 4) 2)
      (= (array-ref masked-mod 6) 1)
      (= (array-ref if-let-mod 0) 1)
      (= (array-ref if-let-mod 2) 0)
      (= (array-ref if-let-mod 4) 2)
      (= (array-ref if-let-mod 6) 1)
      (= (array-ref unmasked-call 0) 1)
      (= (array-ref unmasked-call 1) 2)
      (= (array-ref unmasked-call 2) 0)
      (= (array-ref unmasked-call 3) 1)
      (= (array-ref unmasked-call 4) 2)
      (= (array-ref unmasked-call 5) 0)
      (= (array-ref unmasked-call 6) 1)
      (= (array-ref unmasked-call 7) 2))
      42
      1)))