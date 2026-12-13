;; Closure calls whose stack arguments mix pairs, floats, strings and scalars,
;; and calls at the register limit (#11719).
(import stdlib.io)
(import stdlib.string)

(defstruct Pair
  (x i64)
  (y i64))

(defstruct Mix
  (a i64)
  (b f64))

(define (note [k : i64])
  (:cold) : i64
  (io.print "{}\n" k)
  k)

(define (mx [h : i64] [x : i64]) : i64
  (% (+ (* h 31) x) 1000003))

(define (add-pair [h : i64] [p : Pair]) : i64
  (mx (mx h p.x) p.y))

(define (add-mix [h : i64] [m : Mix]) : i64
  (mx (mx h m.a) (cast (* 2.0 m.b) : i64)))

(define (add-string [h : i64] [s : (& str)]) : i64
  (mx (mx h (string.string-length s)) (cast (string.string-ref s 0) : i64)))

(define (callee
  [a0 : Pair]
  [a1 : Pair]
  [a2 : i64]
  [a3 : Pair]
  [a4 : Pair]
  [a5 : String]
  [a6 : Pair]
  [a7 : Pair]
  [a8 : Mix]
  [a9 : Pair]
  [a10 : Pair]
  [a11 : i64]
  [a12 : Mix]
  [a13 : String])
  (:cold) : i64
  (let
    [head : i64
      (add-string
        (add-pair (add-pair (mx (add-pair (add-pair 1 a0) a1) a2) a3) a4)
        (& a5))]
    [middle : i64
      (add-pair (add-pair (add-mix (add-pair (add-pair head a6) a7) a8) a9) a10)]
    (add-string (add-mix (mx middle a11) a12) (& a13))))

(define (caller
  [g
    : (->
      Pair
      Pair
      i64
      Pair
      Pair
      String
      Pair
      Pair
      Mix
      Pair
      Pair
      i64
      Mix
      String
      i64)]
  [p0 : Pair]
  [p1 : i64])
  (:cold) : unit
  (let
    [w0 : Pair (Pair (mx p0.y p0.y) p0.x)]
    [v0 : i64
      (g
        (Pair (mx p0.y 438) p0.y)
        w0
        w0.y
        w0
        (Pair p0.y (mx 372 486))
        "dddd"
        (Pair p1 (mx 107 w0.x))
        w0
        (Mix (mx p1 262) 241.5)
        w0
        p0
        w0.x
        (Mix 300 270.5)
        "aaaaaaaa")]
    (note w0.x)
    (note w0.y)
    (note p0.x)
    (note p0.y)
    (note v0)
    (note p1)
    unit))

;; The environment pointer takes the first register, so two pairs and a scalar
;; fill the bank and the next argument is the first on the stack.
(define (full [a : Pair] [b : Pair] [c : i64])
  (:cold) : i64
  (mx (add-pair (add-pair 2 a) b) c))

(define (split [a : Pair] [b : Pair] [c : Pair])
  (:cold) : i64
  (add-pair (add-pair (add-pair 3 a) b) c))

(define (over [a : Pair] [b : Pair] [c : i64] [d : i64])
  (:cold) : i64
  (mx (full a b c) d))

(define (limit
  [f : (-> Pair Pair i64 i64)]
  [g : (-> Pair Pair Pair i64)]
  [h : (-> Pair Pair i64 i64 i64)]
  [p : Pair]
  [k : i64])
  (:cold) : unit
  (let
    [u : i64 (f p (Pair k p.x) k)]
    [v : i64 (g (Pair p.y k) p (Pair u k))]
    [w : i64 (h p p u v)]
    (note u)
    (note v)
    (note w)
    (note p.x)
    (note p.y)
    (note k)
    unit))

(define (main) : i64
  (caller callee (Pair 19 71) 15)
  (limit full split over (Pair 19 71) 15)
  0)