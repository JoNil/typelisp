;; Foreach helpers with more varying values and varying bools than there are
;; vector and mask registers for arguments: AVX-512 once took eight and five.
;; Each argument has its own weight, so a swapped or lost one changes the result.
(import stdlib.iterator)

(define (weigh
  [x0 : i64]
  [m0 : bool]
  [x1 : i64]
  [m1 : bool]
  [x2 : i64]
  [m2 : bool]
  [u : i64]
  [x3 : i64]
  [m3 : bool]
  [x4 : i64]
  [m4 : bool]
  [x5 : i64]
  [m5 : bool]
  [x6 : i64]
  [m6 : bool]
  [x7 : i64]
  [x8 : i64]
  [x9 : i64]) : i64
  (+
    (+
      (+
        (+
          (if m0
            x0
            1)
          (*
            3
            (if m1
              x1
              2)))
        (+
          (*
            5
            (if m2
              x2
              3))
          (*
            7
            (if m3
              x3
              4))))
      (+
        (+
          (*
            11
            (if m4
              x4
              5))
          (*
            13
            (if m5
              x5
              6)))
        (*
          17
          (if m6
            x6
            7))))
    (+ (+ (* 19 x7) (* 23 x8)) (+ (* 29 x9) u))))

;; A varying bool result from seven varying bools and nine varying floats.
(define (odd-one?
  [m0 : bool]
  [m1 : bool]
  [m2 : bool]
  [m3 : bool]
  [m4 : bool]
  [m5 : bool]
  [m6 : bool]
  [y0 : f32]
  [y1 : f32]
  [y2 : f32]
  [y3 : f32]
  [y4 : f32]
  [y5 : f32]
  [y6 : f32]
  [y7 : f32]
  [y8 : f32]) : bool
  (let
    [a : f32
      (+
        (+
          (if m0
            y0
            y1)
          (if m1
            y2
            y3))
        (+
          (if m2
            y4
            y5)
          (if m3
            y6
            y7)))]
    [b : f32
      (+
        (if m4
          y8
          y0)
        (if m5
          y1
          y2))]
    (if m6
      (< a (* b y3))
      (< (* b y5) a))))

;; The comparison that makes the last argument is right before the call, where a
;; scratch mask register may hold it while the other masks are stored.
(define (between [x : i64] [low? : bool] [y : i64] [high? : bool]) : i64
  (if high?
    (if low?
      (+ (* x 3) (+ y 1))
      (- (* y 5) (+ x 2)))
    (if low?
      (- (* x 7) (+ y 3))
      (+ (* y 11) (+ x 4)))))

(define (run-between
  [out : (&mut (__tl_dyn-array i64))]
  [a : (& (__tl_dyn-array i64))]
  [n : i64]) : unit
  (foreach
    ([i : i64 0 n])
    (let
      [x : i64 (array-ref a i)]
      [y : i64 (+ x (bit-and x 5))]
      [low? : bool (= (bit-and x 1) 0)]
      [r : i64 (between x low? y (= (bit-and x 3) 2))]
      [q : i64 (between y low? r (= (bit-and r 4) 0))]
      (set!
        (array-ref out i)
        (if low?
          (+ q r)
          (- q r))))))

(define (bit? [x : i64] [k : i64]) : bool
  (!= (bit-and x k) 0))

(define (run-weigh
  [out : (&mut (__tl_dyn-array i64))]
  [a : (& (__tl_dyn-array i64))]
  [n : i64]) : unit
  (foreach
    ([i : i64 0 n])
    (let
      [x : i64 (array-ref a i)]
      (set!
        (array-ref out i)
        (weigh
          x
          (= (bit-and x 1) 0)
          (+ x 1)
          (= (bit-and x 2) 0)
          (+ x 2)
          (= (bit-and x 4) 0)
          n
          (+ x 3)
          (= (bit-and x 8) 0)
          (+ x 4)
          (= (bit-and x 3) 0)
          (+ x 5)
          (= (bit-and x 6) 0)
          (+ x 6)
          (= (bit-and x 5) 0)
          (+ x 7)
          (+ x 8)
          (+ x 9))))))

(define (run-odd
  [out : (&mut (__tl_dyn-array f32))]
  [a : (& (__tl_dyn-array f32))]
  [n : i64]) : unit
  (foreach
    ([i : i64 0 n])
    (let
      [x : f32 (array-ref a i)]
      (set!
        (array-ref out i)
        (if (odd-one?
          (< x 3.0)
          (< 5.0 x)
          (< x 9.0)
          (< 11.0 x)
          (< x 14.0)
          (< 17.0 x)
          (< x 20.0)
          x
          (+ x 1.0)
          (* x 2.0)
          (- 3.0 x)
          (+ x 4.0)
          (- x 5.0)
          (* x 0.5)
          (- 7.0 x)
          (+ x 8.0))
          x
          (- 0.0 x))))))

(define (main) : i64
  (let
    [n : i64 37]
    [btw : (__tl_dyn-array i64) (__tl_make-array i64 38)]
    [a : (__tl_dyn-array i64) (__tl_make-array i64 n)]
    [out : (__tl_dyn-array i64) (__tl_make-array i64 (+ n 1))]
    [fa : (__tl_dyn-array f32) (__tl_make-array f32 n)]
    [fout : (__tl_dyn-array f32) (__tl_make-array f32 (+ n 1))]
    (for [i (iterator.range 0 n)]
      (set! (array-ref a i) (- (* i 7) 90))
      (set! (array-ref fa i) (cast i : f32)))
    (run-weigh (&mut out) (& a) n)
    (run-odd (&mut fout) (& fa) n)
    (run-between (&mut btw) (& a) n)
    (for [i (iterator.range 0 n)]
      (let
        [x : i64 (- (* i 7) 90)]
        [f : f32 (cast i : f32)]
        [want : i64
          (weigh
            x
            (not (bit? x 1))
            (+ x 1)
            (not (bit? x 2))
            (+ x 2)
            (not (bit? x 4))
            n
            (+ x 3)
            (not (bit? x 8))
            (+ x 4)
            (not (bit? x 3))
            (+ x 5)
            (not (bit? x 6))
            (+ x 6)
            (not (bit? x 5))
            (+ x 7)
            (+ x 8)
            (+ x 9))]
        [odd? : bool
          (odd-one?
            (< i 3)
            (> i 5)
            (< i 9)
            (> i 11)
            (< i 14)
            (> i 17)
            (< i 20)
            f
            (+ f 1.0)
            (* f 2.0)
            (- 3.0 f)
            (+ f 4.0)
            (- f 5.0)
            (* f 0.5)
            (- 7.0 f)
            (+ f 8.0))]
        [y : i64 (+ x (bit-and x 5))]
        [r : i64 (between x (not (bit? x 1)) y (= (bit-and x 3) 2))]
        [q : i64 (between y (not (bit? x 1)) r (not (bit? r 4)))]
        (when (!= (array-ref out i) want) (return 1))
        (when
          (!=
            (array-ref btw i)
            (if (bit? x 1)
              (- q r)
              (+ q r)))
          (return 4))
        (when
          (!=
            (array-ref fout i)
            (if odd?
              f
              (- 0.0 f)))
          (return 2))))
    ;; The tail writes nothing past the last element.
    (if (and (= (array-ref out n) 0) (= (array-ref fout n) 0.0))
      42
      3)))