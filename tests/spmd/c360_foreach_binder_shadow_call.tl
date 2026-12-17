;; A call argument that is a binder shadowing the foreach index is not the
;; foreach index argument (#11819).
(define src : (Array i64 8)
  (array 30 10 32 12 35 13 37 14))

(define (k1 [x : i64]) : i64
  (if (< (+ x (+ 1 (+ 2 (+ 3 (+ 4 (+ 5 (+ 6 (+ 7 8)))))))) 0)
    0
    (% x 3)))

(define (main) : i64
  (let
    [masked-call : (Array i64 8) (array 0 0 0 0 0 0 0 0)]
    (foreach
      ([i : i64 0 8])
      (when
        (> (array-ref src i) 20)
        (set!
          (array-ref masked-call i)
          (match (+ i 1)
            [i (k1 i)]))))
    (if (and
      (= (array-ref masked-call 0) 1)
      (= (array-ref masked-call 2) 0)
      (= (array-ref masked-call 4) 2)
      (= (array-ref masked-call 6) 1))
      42
      1)))