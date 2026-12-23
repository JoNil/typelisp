;; C449: vector instructions whose scalar operands are explicit reads of a
;; global's cell. `fill` holds more of them than there are general registers, and
;; nothing writes `g0` to `g13`, so -O0 and -O1 code reads some of those cells
;; again at the splat that needs the word. `moving` is written. Exits 42.
(define g0 : i64
  1)
(define g1 : i64
  4)
(define g2 : i64
  7)
(define g3 : i64
  10)
(define g4 : i64
  13)
(define g5 : i64
  16)
(define g6 : i64
  19)
(define g7 : i64
  22)
(define g8 : i64
  25)
(define g9 : i64
  28)
(define g10 : i64
  31)
(define g11 : i64
  34)
(define g12 : i64
  37)
(define g13 : i64
  40)
(define moving : i64
  3)

(define (bump! [k : i64]) : unit
  (set! moving (+ moving k)))

(define (fill
  [out : (&mut (Slice i64))]
  [a : (& (Slice i64))]
  [b : (& (Slice i64))]
  [n : i64])
  (:cold) : unit
  (let
    [x0 : i64 g0]
    [x1 : i64 g1]
    [x2 : i64 g2]
    [x3 : i64 g3]
    [x4 : i64 g4]
    [x5 : i64 g5]
    [x6 : i64 g6]
    [x7 : i64 g7]
    [x8 : i64 g8]
    [x9 : i64 g9]
    [x10 : i64 g10]
    [x11 : i64 g11]
    [x12 : i64 g12]
    [x13 : i64 g13]
    [m : i64 moving]
    (foreach
      ([i : i64 0 n])
      (set!
        (array-ref out i)
        (if (= (bit-and (array-ref a i) 1) 0)
          (+
            (+
              (-
                (bit-and
                  (+
                    (+
                      (-
                        (+
                          (bit-and
                            (+
                              (-
                                (+
                                  (+
                                    (bit-and
                                      (- (+ (+ (array-ref a i) x0) x1) x2)
                                      (array-ref b i))
                                    x3)
                                  x4)
                                x5)
                              x6)
                            (array-ref b i))
                          x7)
                        x8)
                      x9)
                    x10)
                  (array-ref b i))
                x11)
              x12)
            x13)
          (+ (array-ref b i) (+ m x5)))))))

(define (ref
  [out : (&mut (Slice i64))]
  [a : (& (Slice i64))]
  [b : (& (Slice i64))]
  [n : i64])
  (:cold) : unit
  (let
    [x0 : i64 g0]
    [x1 : i64 g1]
    [x2 : i64 g2]
    [x3 : i64 g3]
    [x4 : i64 g4]
    [x5 : i64 g5]
    [x6 : i64 g6]
    [x7 : i64 g7]
    [x8 : i64 g8]
    [x9 : i64 g9]
    [x10 : i64 g10]
    [x11 : i64 g11]
    [x12 : i64 g12]
    [x13 : i64 g13]
    [m : i64 moving]
    [i : i64 0]
    (while (< i n)
      (set!
        (array-ref out i)
        (if (= (bit-and (array-ref a i) 1) 0)
          (+
            (+
              (-
                (bit-and
                  (+
                    (+
                      (-
                        (+
                          (bit-and
                            (+
                              (-
                                (+
                                  (+
                                    (bit-and
                                      (- (+ (+ (array-ref a i) x0) x1) x2)
                                      (array-ref b i))
                                    x3)
                                  x4)
                                x5)
                              x6)
                            (array-ref b i))
                          x7)
                        x8)
                      x9)
                    x10)
                  (array-ref b i))
                x11)
              x12)
            x13)
          (+ (array-ref b i) (+ m x5))))
      (set! i (+ i 1)))))

(define (main) : i64
  (let
    [a : (Array i64 23) (make-array i64 23)]
    [b : (Array i64 23) (make-array i64 23)]
    [x : (Array i64 23) (make-array i64 23)]
    [y : (Array i64 23) (make-array i64 23)]
    [j : i64 0]
    (while (< j 23)
      (set! (array-ref a j) (* j 5))
      (set! (array-ref b j) (- 40 (* j 3)))
      (set! j (+ j 1)))
    (bump! 2)
    (fill (&mut x) (& a) (& b) 23)
    (ref (&mut y) (& a) (& b) 23)
    (when (!= (array-ref y 1) 58) (return 1))
    (set! j 0)
    (while (< j 23)
      (unless (= (array-ref x j) (array-ref y j)) (return 2))
      (set! j (+ j 1)))
    42))