;; One-float structs travel in float registers through a closure call, also beside
;; other floats, aggregates and more integers than there are registers (#11737).
(import stdlib.io)

(defstruct F
  (x f64))

(defstruct Big
  (a i64)
  (b i64)
  (c i64))

(define (g1 [a : F] [k : i64] [b : F])
  (:cold) : i64
  (+ k (cast (+ a.x (* 10.0 b.x)) : i64)))

(define (g2 [v : (Array i64 5)] [f : F] [b : Big] [x : f64])
  (:cold) : i64
  (+ (array-ref v 4) (+ b.c (cast (+ f.x x) : i64))))

(define (g3
  [_a : i64]
  [_b : i64]
  [_c : i64]
  [_d : i64]
  [_e : i64]
  [_f : i64]
  [h : i64]
  [z : F]
  [w : Big])
  (:cold) : i64
  (+ h (+ w.b (cast z.x : i64))))

(define (c1 [f : (-> F i64 F i64)] [p : F])
  (:cold) : i64
  (f p 5 (F 2.0)))

(define (c2 [f : (-> (Array i64 5) F Big f64 i64)] [p : F] [b : Big])
  (:cold) : i64
  (f (array 1 2 3 4 5) p b 1.5))

(define (c3 [f : (-> i64 i64 i64 i64 i64 i64 i64 F Big i64)] [p : F] [b : Big])
  (:cold) : i64
  (f 1 2 3 4 5 6 7 p b))

(define (m [p : (& F)])
  (:cold) : F
  (F (+ p.x 1.0)))

(define (main) : i64
  (let
    [p : F (F 3.5)]
    [b : Big (Big 10 20 30)]
    [q : F (m (& p))]
    (set! p (F (+ q.x 0.5)))
    (io.print "{} {} {} {}\n" (c1 g1 p) (c2 g2 p b) (c3 g3 q b) (c1 g1 q))
    0))