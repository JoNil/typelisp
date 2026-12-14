;; Two fields of one struct are read by a fused pair of loads. The first field
;; lives in a register and the second in the frame, so the second passes through
;; a scratch register, which must not be the home of the first. Each call before
;; a pair has floating-point arguments homed in %xmm2 to %xmm5 (#11785).
(defstruct Wide
  (a f64)
  (b f64)
  (c f64)
  (d f64))

(defstruct Narrow
  (a f32)
  (b f32)
  (c f32)
  (d f32)
  (e f32))

(define (is [x : f64] [y : f64])
  (:cold) : i64
  (if (= x y)
    0
    1))

(define (bad [wrong : i64] [k : i64])
  (:cold) : i64
  (if (> k 0)
    (bad wrong (- k 1))
    wrong))

(define (wide
  [k : i64]
  [a : f64]
  [b : f64]
  [c : f64]
  [d : f64]
  [e : f64]
  [f : f64]
  [g : f64]
  [h : f64])
  (:cold) : Wide
  (if (> k 0)
    (wide (- k 1) b c d e f g h a)
    (Wide (+ a b) (+ c d) (+ e f) (+ g h))))

(define (narrow
  [k : i64]
  [a : f32]
  [b : f32]
  [c : f32]
  [d : f32]
  [e : f32]
  [f : f32]
  [g : f32]
  [h : f32])
  (:cold) : Narrow
  (if (> k 0)
    (narrow (- k 1) b c d e f g h a)
    (Narrow (+ a b) (+ c d) (+ e f) (+ g h) a)))

(define (wide-forward [x : f64] [y : f64] [z : f64] [keep : f64] [w : f64])
  (:cold) : i64
  (let
    [s : Wide (wide 0 x y z (+ z 1.0) (* w x) 7.0 x y)]
    [a : f64 s.a]
    [b : f64 s.b]
    [first : i64
      (bad
        (if (= a 3.0)
          0
          1)
        1)]
    (+ first (+ (* 2 (is b 7.0)) (* 4 (is keep 9.0))))))

(define (wide-backward [x : f64] [y : f64] [z : f64] [keep : f64] [w : f64])
  (:cold) : i64
  (let
    [s : Wide (wide 0 x y z (+ z 1.0) (* w x) 7.0 x y)]
    [c : f64 s.c]
    [a : f64 s.a]
    [first : i64
      (bad
        (if (= c 12.0)
          0
          1)
        1)]
    (+ first (+ (* 2 (is a 3.0)) (* 4 (is keep 9.0))))))

(define (narrow-forward [x : f32] [y : f32] [z : f32] [keep : f32] [w : f32])
  (:cold) : i64
  (let
    [s : Narrow
      (narrow 0 x y z (+ z (cast 1.0 : f32)) (* w x) (cast 7.0 : f32) x y)]
    [a : f32 s.a]
    [b : f32 s.b]
    [first : i64
      (bad
        (if (= a (cast 3.0 : f32))
          0
          1)
        1)]
    (+ first (+ (* 2 (is (cast b : f64) 7.0)) (* 4 (is (cast keep : f64) 9.0))))))

;; Win64 counts argument positions, so it needs more of them to fill the pool.
(define (many
  [k : i64]
  [a : f64]
  [b : f64]
  [c : f64]
  [d : f64]
  [e : f64]
  [f : f64]
  [g : f64]
  [h : f64]
  [i : f64]
  [j : f64])
  (:cold) : Wide
  (if (> k 0)
    (many (- k 1) b c d e f g h i j a)
    (Wide (+ a b) (+ c d) (+ e f) (+ g (+ h (+ i j))))))

(define (many-forward
  [k : i64]
  [p : f64]
  [q : f64]
  [_r : f64]
  [_s : f64]
  [t : f64]
  [u : f64]
  [v : f64]
  [w : f64])
  (:cold) : i64
  (let
    [m : Wide (many k (* w q) q (+ u 1.0) (+ t 1.0) 13.0 (+ w 1.0) v w 15.0 p)]
    [a : f64 m.a]
    [b : f64 m.b]
    [first : i64 (bad (is (+ a 1.0) 19.0) 1)]
    (+ first (* 2 (is b 13.0)))))

(define (main) : i64
  (let
    [wrong : i64
      (+
        (+
          (wide-forward 1.0 2.0 3.0 9.0 5.0)
          (* 128 (many-forward 0 1.0 2.0 3.0 4.0 5.0 6.0 7.0 8.0)))
        (+
          (* 4 (wide-backward 1.0 2.0 3.0 9.0 5.0))
          (*
            16
            (narrow-forward
              (cast 1.0 : f32)
              (cast 2.0 : f32)
              (cast 3.0 : f32)
              (cast 9.0 : f32)
              (cast 5.0 : f32)))))]
    (if (= wrong 0)
      42
      1)))