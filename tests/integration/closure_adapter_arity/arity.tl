;; Named functions called through function values enter through their closure
;; entry adapters: 0..8 arguments with integer, narrow, float and aggregate
;; arguments, including arguments that arrive or leave on the stack.
(import stdlib.io)

(defstruct Pair
  (x i64)
  (y i64))

(defstruct Mix
  (a i64)
  (b f64))

(define (mx [h : i64] [x : i64]) : i64
  (% (+ (* h 31) x) 1000003))

(define (a0) : i64
  7)

(define (a1 [x : i64]) : i64
  (mx 1 x))

(define (a2 [x : i64] [y : i64]) : i64
  (mx (mx 1 x) y))

(define (a3 [x : i64] [y : i32] [z : i64]) : i64
  (mx (mx (mx 1 x) (cast y : i64)) z))

(define (a4 [x : i64] [y : f64] [z : i64] [w : f64]) : i64
  (mx (mx (mx (mx 1 x) (cast (* 4.0 y) : i64)) z) (cast (* 8.0 w) : i64)))

(define (a5 [x : i64] [y : i64] [z : i64] [w : i64] [v : i64]) : i64
  (mx (mx (mx (mx (mx 1 x) y) z) w) v))

(define (a6 [x : i64] [y : i64] [z : i64] [w : i64] [v : i64] [u : i64]) : i64
  (mx (mx (mx (mx (mx (mx 1 x) y) z) w) v) u))

(define (a7
  [x : i64]
  [y : f64]
  [z : i64]
  [w : bool]
  [v : i64]
  [u : f64]
  [t : i64]) : i64
  (mx
    (mx
      (mx
        (mx
          (mx (mx (mx 1 x) (cast (* 2.0 y) : i64)) z)
          (if w
            3
            5))
        v)
      (cast (* 2.0 u) : i64))
    t))

(define (a8
  [x : i64]
  [y : i64]
  [z : i64]
  [w : i64]
  [v : i64]
  [u : i64]
  [t : i64]
  [s : i64]) : i64
  (mx (mx (mx (mx (mx (mx (mx (mx 1 x) y) z) w) v) u) t) s))

(define (f8
  [x : f64]
  [y : f64]
  [z : f64]
  [w : f64]
  [v : f64]
  [u : f64]
  [t : f64]
  [s : f64]) : f64
  (+ x (* 2.0 y) (* 3.0 z) (* 4.0 w) (* 5.0 v) (* 6.0 u) (* 7.0 t) (* 8.0 s)))

(define (fpair [p : Pair] [k : i64] [q : Pair]) : i64
  (mx (mx (mx (mx 1 p.x) p.y) k) (- q.x q.y)))

(define (fmix [k : i64] [m : Mix] [r : f64]) : f64
  (+ (cast (+ k m.a) : f64) (* m.b r)))

(define (fpair-ret [k : i64] [r : f64]) : Pair
  (Pair (+ k 1) (cast (* r 3.0) : i64)))

;; Two-word groups that leave the registers part way: SysV puts a group that
;; does not fit on the stack whole, Win64 splits it by position.
(define (gsplit
  [a : i64]
  [b : i64]
  [c : i64]
  [d : i64]
  [p : Pair]
  [e : i64]
  [q : Pair]) : i64
  (mx (mx (mx (mx (mx (mx (mx (mx 1 a) b) c) d) (- p.x p.y)) e) q.x) q.y))

(defstruct Triple
  (a i64)
  (b i64)
  (c i64))

;; A three-word aggregate is passed in memory (SysV) or by reference (Win64).
(define (fmem [k : i64] [t : Triple] [r : f64]) : i64
  (mx (mx (mx (mx 1 k) t.a) (- t.b t.c)) (cast (* r 4.0) : i64)))

(define (narrow-ret [k : i64]) : i32
  (cast (- 0 k) : i32))

(define (bool-ret [k : i64]) : bool
  (> k 3))

(define (run
  [g0 : (-> i64)]
  [g1 : (-> i64 i64)]
  [g2 : (-> i64 i64 i64)]
  [g3 : (-> i64 i32 i64 i64)]
  [g4 : (-> i64 f64 i64 f64 i64)]
  [g5 : (-> i64 i64 i64 i64 i64 i64)]
  [g6 : (-> i64 i64 i64 i64 i64 i64 i64)]
  [g7 : (-> i64 f64 i64 bool i64 f64 i64 i64)]
  [g8 : (-> i64 i64 i64 i64 i64 i64 i64 i64 i64)]
  [n : i64]) : i64
  (let
    [h : i64 0]
    [i : i64 0]
    (while (< i n)
      (set! h (mx h (g0)))
      (set! h (mx h (g1 i)))
      (set! h (mx h (g2 i h)))
      (set! h (mx h (g3 h (cast (- 0 i) : i32) 5)))
      (set! h (mx h (g4 i 0.25 h 1.5)))
      (set! h (mx h (g5 i 2 3 h 5)))
      (set! h (mx h (g6 1 i 3 4 h 6)))
      (set! h (mx h (g7 i 0.5 h (> i 2) 9 2.5 i)))
      (set! h (mx h (g8 1 2 i 4 5 h 7 8)))
      (set! i (+ i 1)))
    h))

(define (run-aggregates
  [gf : (-> f64 f64 f64 f64 f64 f64 f64 f64 f64)]
  [gp : (-> Pair i64 Pair i64)]
  [gm : (-> i64 Mix f64 f64)]
  [gr : (-> i64 f64 Pair)]
  [gn : (-> i64 i32)]
  [gb : (-> i64 bool)]
  [gs : (-> i64 i64 i64 i64 Pair i64 Pair i64)]
  [gt : (-> i64 Triple f64 i64)]
  [n : i64]) : i64
  (let
    [h : i64 0]
    [i : i64 0]
    (while (< i n)
      (let
        [p : Pair (gr i 1.5)]
        (set!
          h
          (mx h (cast (gf 1.0 2.0 3.0 4.0 5.0 6.0 7.0 (cast i : f64)) : i64)))
        (set! h (mx h (gp (Pair i 2) h p)))
        (set! h (mx h (cast (gm i (Mix 3 0.5) 4.0) : i64)))
        (set! h (mx h (+ p.x p.y)))
        (set! h (mx h (cast (gn i) : i64)))
        (set!
          h
          (mx
            h
            (if (gb i)
              11
              13)))
        (set! h (mx h (gs 1 i 3 h p 6 (Pair h 9))))
        (set! h (mx h (gt i (Triple h 2 i) 0.75))))
      (set! i (+ i 1)))
    h))

(define (main) : i64
  (io.print "{}\n" (run a0 a1 a2 a3 a4 a5 a6 a7 a8 1000))
  (io.print
    "{}\n"
    (run-aggregates
      f8
      fpair
      fmix
      fpair-ret
      narrow-ret
      bool-ret
      gsplit
      fmem
      1000))
  0)