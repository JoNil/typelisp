;; Expected exit 42 at --opt-level 0, 1, 2 and s.
;;
;; The address of an array field goes through 20 variables, one step a turn, and is then
;; returned. A function writes through it while a loop reads the array. (#12901)
(import stdlib.io)

(defstruct Rec
  (items (__tl_dyn-array i64))
  (len i64))

(define (fill [v : i64])
  (:cold) : (__tl_dyn-array i64)
  (let
    [a (__tl_make-array i64 8)]
    [i : i64 0]
    (while (< i 8)
      (set! (array-ref a i) v)
      (+= i 1))
    a))

(define rec : Rec
  (Rec (fill 1) 8))
(define other : Rec
  (Rec (fill 2) 8))

(define (put [p : (MutPtr (__tl_dyn-array i64))])
  (:cold) : unit
  (unsafe
    (ptr-write! p (fill 5))))

(define (shift [n : i64])
  (:cold) : (MutPtr (__tl_dyn-array i64))
  (let
    [o
      (unsafe
        (ptr-addr-of other.items))]
    [p0 o]
    [p1 o]
    [p2 o]
    [p3 o]
    [p4 o]
    [p5 o]
    [p6 o]
    [p7 o]
    [p8 o]
    [p9 o]
    [p10 o]
    [p11 o]
    [p12 o]
    [p13 o]
    [p14 o]
    [p15 o]
    [p16 o]
    [p17 o]
    [p18 o]
    [p19
      (unsafe
        (ptr-addr-of rec.items))]
    [i : i64 0]
    (while (< i n)
      (set! p0 p1)
      (set! p1 p2)
      (set! p2 p3)
      (set! p3 p4)
      (set! p4 p5)
      (set! p5 p6)
      (set! p6 p7)
      (set! p7 p8)
      (set! p8 p9)
      (set! p9 p10)
      (set! p10 p11)
      (set! p11 p12)
      (set! p12 p13)
      (set! p13 p14)
      (set! p14 p15)
      (set! p15 p16)
      (set! p16 p17)
      (set! p17 p18)
      (set! p18 p19)
      (+= i 1))
    p0))

(define (sum [n : i64])
  (:cold) : i64
  (let
    [p (shift 20)]
    [i : i64 0]
    [s : i64 0]
    (while (< i n)
      (+= s (array-ref rec.items i))
      (when (= i 2) (put p))
      (+= i 1))
    s))

;; 1 + 1 + 1, then 5 + 5 + 5 + 5
(define (main) : i64
  (if (= (sum (+ (io.arg-count) 6)) 23)
    42
    1))