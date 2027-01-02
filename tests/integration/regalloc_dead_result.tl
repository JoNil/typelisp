;; A result nobody reads must not overwrite a live value. In each loop `c` and
;; `d` only feed each other, so what arm 3 computes from `b` is dead, while the
;; later iterations still read `b`: the last value noted is 3.
(import stdlib.io)

(defstruct Pair
  (x i64)
  (y i64))

(define seen-i64 : i64
  0)

(define (note-i64! [x : i64]) : unit
  (set! seen-i64 x))

(define (loop-i64 [n : i64] [q : i64])
  (:cold) : i64
  (let
    [a : i64 q]
    [b : i64 0]
    [c : i64 0]
    [d : i64 0]
    [i : i64 0]
    (while (< i n)
      (note-i64! b)
      (match (bit-and i 7)
        [0 (set! b (+ a 2))]
        [2 (set! c 0)]
        [3 (set! c (+ b 3))]
        [4
          (let
            [t : i64 d]
            (set! c t))]
        [_ (set! a 0)])
      (set! d c)
      (set! i (+ i 1)))
    0))

(define seen-i32 : i32
  (cast 0 : i32))

(define (note-i32! [x : i32]) : unit
  (set! seen-i32 x))

(define (loop-i32 [n : i64] [q : i64])
  (:cold) : i64
  (let
    [a : i32 (cast q : i32)]
    [b : i32 (cast 0 : i32)]
    [c : i32 (cast 0 : i32)]
    [d : i32 (cast 0 : i32)]
    [i : i64 0]
    (while (< i n)
      (note-i32! b)
      (match (bit-and i 7)
        [0 (set! b (+ a (cast 2 : i32)))]
        [2 (set! c (cast 0 : i32))]
        [3 (set! c (+ b (cast 3 : i32)))]
        [4
          (let
            [t : i32 d]
            (set! c t))]
        [_ (set! a (cast 0 : i32))])
      (set! d c)
      (set! i (+ i 1)))
    0))

(define seen-u8 : u8
  (cast 0 : u8))

(define (note-u8! [x : u8]) : unit
  (set! seen-u8 x))

(define (loop-u8 [n : i64] [q : i64])
  (:cold) : i64
  (let
    [a : u8 (cast q : u8)]
    [b : u8 (cast 0 : u8)]
    [c : u8 (cast 0 : u8)]
    [d : u8 (cast 0 : u8)]
    [i : i64 0]
    (while (< i n)
      (note-u8! b)
      (match (bit-and i 7)
        [0 (set! b (bit-or a (cast 2 : u8)))]
        [2 (set! c (cast 0 : u8))]
        [3 (set! c (bit-xor b (cast 3 : u8)))]
        [4
          (let
            [t : u8 d]
            (set! c t))]
        [_ (set! a (cast 0 : u8))])
      (set! d c)
      (set! i (+ i 1)))
    0))

(define seen-f64 : f64
  0.0)

(define (note-f64! [x : f64]) : unit
  (set! seen-f64 x))

(define (loop-f64 [n : i64] [q : i64])
  (:cold) : i64
  (let
    [a : f64 (cast q : f64)]
    [b : f64 0.0]
    [c : f64 0.0]
    [d : f64 0.0]
    [i : i64 0]
    (while (< i n)
      (note-f64! b)
      (match (bit-and i 7)
        [0 (set! b (+ a 2.0))]
        [2 (set! c 0.0)]
        [3 (set! c (* b 3.0))]
        [4
          (let
            [t : f64 d]
            (set! c t))]
        [_ (set! a 0.0)])
      (set! d c)
      (set! i (+ i 1)))
    0))

(define seen-f32 : f32
  (cast 0.0 : f32))

(define (note-f32! [x : f32]) : unit
  (set! seen-f32 x))

(define (loop-f32 [n : i64] [q : i64])
  (:cold) : i64
  (let
    [a : f32 (cast q : f32)]
    [b : f32 (cast 0.0 : f32)]
    [c : f32 (cast 0.0 : f32)]
    [d : f32 (cast 0.0 : f32)]
    [i : i64 0]
    (while (< i n)
      (note-f32! b)
      (match (bit-and i 7)
        [0 (set! b (+ a (cast 2.0 : f32)))]
        [2 (set! c (cast 0.0 : f32))]
        [3 (set! c (+ b (cast 3.0 : f32)))]
        [4
          (let
            [t : f32 d]
            (set! c t))]
        [_ (set! a (cast 0.0 : f32))])
      (set! d c)
      (set! i (+ i 1)))
    0))

(define seen-pair : Pair
  (Pair 0 0))

(define (note-pair! [x : Pair]) : unit
  (set! seen-pair x))

(define (loop-pair [n : i64] [q : i64])
  (:cold) : i64
  (let
    [a : Pair (Pair q q)]
    [b : Pair (Pair 0 0)]
    [c : Pair (Pair 0 0)]
    [d : Pair (Pair 0 0)]
    [i : i64 0]
    (while (< i n)
      (note-pair! b)
      (match (bit-and i 7)
        [0 (set! b (Pair (+ a.x 2) a.x))]
        [2 (set! c (Pair 0 0))]
        [3 (set! c (Pair (+ b.x 3) (+ b.y 5)))]
        [4
          (let
            [t : Pair d]
            (set! c t))]
        [_ (set! a (Pair 0 0))])
      (set! d c)
      (set! i (+ i 1)))
    0))

;; The same at -Os as well: `c`, `d` and `e` pass dead values round, one of them
;; computed from `b`.
(define seen-round : i64
  0)

(define (note-round! [x : i64]) : unit
  (set! seen-round x))

(define (loop-round [n : i64] [q : i64])
  (:cold) : i64
  (let
    [a : i64 q]
    [b : i64 0]
    [c : i64 2]
    [d : i64 2]
    [e : i64 0]
    [i : i64 0]
    (while (< i n)
      (match (bit-and i 7)
        [0 (set! c (+ e c))]
        [1 (set! a (- 7 a))]
        [6 (set! b (+ a 7))]
        [_ (set! d (+ b 6))])
      (set! c d)
      (set! d e)
      (set! e c)
      (note-round! b)
      (set! i (+ i 1)))
    0))

(define (main) : i64
  (let
    [z : i64 0]
    (loop-round (+ 9 z) (+ 1 z))
    (loop-i64 (+ 9 z) (+ 1 z))
    (loop-i32 (+ 9 z) (+ 1 z))
    (loop-u8 (+ 9 z) (+ 1 z))
    (loop-f64 (+ 9 z) (+ 1 z))
    (loop-f32 (+ 9 z) (+ 1 z))
    (loop-pair (+ 9 z) (+ 1 z))
    (io.println
      "{} {} {} {} {} {} {}"
      seen-i64
      seen-i32
      seen-u8
      seen-f64
      seen-f32
      seen-pair.x
      seen-round)
    42))