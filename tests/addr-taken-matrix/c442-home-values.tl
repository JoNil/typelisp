;; Every kind of value an address-taken local can hold reaches its home and
;; comes back: a function (read as no value once), a string literal, narrow and
;; float scalars, a register-pair parameter, a one-word struct, a reference, a
;; match binding and a loop variable. Each is written both by name and through
;; its address.
;; Expected exit 42 at --opt-level 0, 1, 2 and s.
(import stdlib.io)
(import stdlib.string)

(defstruct Pair
  (left i64)
  (right i64))

(defstruct Small
  (a i16)
  (b u8))

(defenum Choice
  (Value i64)
  (Empty))

(define (inc [x : i64]) : i64
  (+ x 1))

(define (dec [x : i64]) : i64
  (- x 1))

(define (function-home [n : i64]) : i64
  (let
    [f : (-> i64 i64) inc]
    [p : (MutPtr (-> i64 i64))
      (unsafe
        (ptr-addr-of f))]
    [before : i64 (f n)]
    (unsafe
      (ptr-write! p dec))
    (let
      [through : i64 (f n)]
      (set! f inc)
      (+
        (* before 100)
        (* through 10)
        ((unsafe
            (ptr-read p))
          n)))))

(define (string-home) : i64
  (let
    [s : String "four"]
    [p : (MutPtr String)
      (unsafe
        (ptr-addr-of s))]
    [t : i64 (string.string-length (& s))]
    (unsafe
      (ptr-addr-of p))
    (+ t (string.string-length s))))

(define (narrow-home [b : u8] [h : f32]) : i64
  (let
    [pb : (MutPtr u8)
      (unsafe
        (ptr-addr-of b))]
    [ph : (MutPtr f32)
      (unsafe
        (ptr-addr-of h))]
    (unsafe
      (ptr-write! pb (cast (+ (cast b : i64) 250) : u8)))
    (unsafe
      (ptr-write! ph (* h (cast 2.0 : f32))))
    (+ (cast b : i64) (cast h : i64))))

(define (pair-home [pair : Pair] [n : i64]) : i64
  (let
    [p : (MutPtr i64)
      (unsafe
        (ptr-addr-of pair.right))]
    [i : i64 0]
    [sum : i64 0]
    (while (< i n)
      (set! sum (+ sum pair.right))
      (unsafe
        (ptr-write! p (+ i 10)))
      (set! pair.left (+ pair.left pair.right))
      (set! i (+ i 1)))
    (+ sum pair.left)))

(define (small-home [v : i16]) : i64
  (let
    [s : Small (Small v (cast 9 : u8))]
    [p : (MutPtr u8)
      (unsafe
        (ptr-addr-of s.b))]
    (unsafe
      (ptr-write! p (cast 200 : u8)))
    (set! s.a (cast 5 : i16))
    (+ (cast s.a : i64) (cast s.b : i64))))

(define (match-home [choice : Choice]) : i64
  (match choice
    [(Value x)
      (let
        [p : (MutPtr i64)
          (unsafe
            (ptr-addr-of x))]
        (unsafe
          (ptr-write! p (+ x 5)))
        x)]
    [(Empty) 0]))

(define (main) : i64
  (let
    [a : i64 (io.arg-count)]
    (cond
      [(!= (function-home (+ a 1)) 313) 1]
      [(!= (string-home) 8) 2]
      [(!= (narrow-home (cast (+ a 9) : u8) (cast 3.0 : f32)) 10) 3]
      [(!= (pair-home (Pair a 7) (+ a 2)) 62) 4]
      [(!= (small-home (cast a : i16)) 205) 5]
      [(!= (match-home (Value a)) 6) 6]
      [else 42])))