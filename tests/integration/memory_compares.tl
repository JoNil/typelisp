;; Compares whose operand is a load: at the load's own width, widened to i64,
;; with a literal, a register or another load, on either side, as a branch and
;; as a value. A byte 0xC8 read as i8 is not 200, an unsigned byte is ordered
;; unsigned at its own width and as a positive number when widened. The second
;; half has what must keep the load where it is: a store before the compare, a
;; second use, and an operation that sets flags. `order` compares the values as
;; numbers in registers.
(import stdlib.io)
(import stdlib.iterator)

;; -1, 0 or 1.
(define (order [x : i64] [y : i64])
  (:cold) : i64
  (cond [(= x y) 0] [(< x y) -1] [else 1]))

;; `r` with a base-3 digit for each compare of `x` and `y`: 1 or 2 when true.
(defmacro (six [r : Expr] [x : Expr] [y : Expr]) : unit
  `(begin
    (set! ,r (bit-and (* ,r 3) 0xffffffffffff))
    (when (= ,x ,y) (+= ,r 1))
    (set! ,r (bit-and (* ,r 3) 0xffffffffffff))
    (when (!= ,x ,y) (+= ,r 1))
    (set! ,r (bit-and (* ,r 3) 0xffffffffffff))
    (when (< ,x ,y) (+= ,r 1))
    (set! ,r (bit-and (* ,r 3) 0xffffffffffff))
    (when (<= ,x ,y) (+= ,r 1))
    (set! ,r (bit-and (* ,r 3) 0xffffffffffff))
    (unless (> ,x ,y) (+= ,r 2))
    (set! ,r (bit-and (* ,r 3) 0xffffffffffff))
    (+=
      ,r
      (if (>= ,x ,y)
        1
        2))))

(define (six-of [r : i64] [o : i64])
  (:cold) : i64
  (let
    [h : i64 r]
    [digits : (Array i64 6)
      (array
        (if (= o 0)
          1
          0)
        (if (= o 0)
          0
          1)
        (if (= o -1)
          1
          0)
        (if (= o 1)
          0
          1)
        (if (= o 1)
          0
          2)
        (if (= o -1)
          2
          1))]
    (for [d (& digits)]
      (set! h (+ (bit-and (* h 3) 0xffffffffffff) (deref d))))
    h))

;; For one element type: every compare of `a[i]` and `a[j]` at its own width,
;; and of `a[i]` widened with literals around each type's limits.
(defmacro (define-type-cases
  [own : Expr]
  [own-want : Expr]
  [wide : Expr]
  [wide-want : Expr]
  [cases : Expr]
  [ty : type]
  [flip : Expr]) : Decls
  `(begin
    (define (,own [a : (& (Slice ,ty))] [i : i64] [j : i64] [y : ,ty]) : i64
      (let
        [r : i64 1]
        (six r (array-ref a i) y)
        (six r y (array-ref a i))
        (six r (array-ref a i) (array-ref a j))
        (six r (array-ref a i) (cast 100 : ,ty))
        (six r (cast 100 : ,ty) (array-ref a i))
        (six r (array-ref a i) (cast 0 : ,ty))
        r))
    ;; The elements as numbers whose signed order is that of the type.
    (define (,own-want [x : i64] [y : i64])
      (:cold) : i64
      (let
        [h : i64 (bit-xor 100 ,flip)]
        [r : i64 1]
        (set! r (six-of r (order x y)))
        (set! r (six-of r (order y x)))
        (set! r (six-of r (order x y)))
        (set! r (six-of r (order x h)))
        (set! r (six-of r (order h x)))
        (six-of r (order x (bit-xor 0 ,flip)))))
    (define (,wide [a : (& (Slice ,ty))] [i : i64] [j : i64] [y : i64]) : i64
      (let
        [r : i64 1]
        (six r (cast (array-ref a i) : i64) y)
        (six r y (cast (array-ref a i) : i64))
        (six r (cast (array-ref a i) : i64) (cast (array-ref a j) : i64))
        (six r (cast (array-ref a i) : i64) -129)
        (six r (cast (array-ref a i) : i64) -56)
        (six r (cast (array-ref a i) : i64) -1)
        (six r (cast (array-ref a i) : i64) 0)
        (six r (cast (array-ref a i) : i64) 10)
        (six r (cast (array-ref a i) : i64) 127)
        (six r (cast (array-ref a i) : i64) 200)
        (six r 200 (cast (array-ref a i) : i64))
        (six r (cast (array-ref a i) : i64) 256)
        (six r (cast (array-ref a i) : i64) 40000)
        (six r (cast (array-ref a i) : i64) 65535)
        (six r (cast (array-ref a i) : i64) 3000000000)
        r))
    (define (,wide-want [x : i64] [y : i64] [k : i64])
      (:cold) : i64
      (let
        [r : i64 1]
        [literals : (Array i64 7) (array -129 -56 -1 0 10 127 200)]
        [more : (Array i64 4) (array 256 40000 65535 3000000000)]
        (set! r (six-of r (order x k)))
        (set! r (six-of r (order k x)))
        (set! r (six-of r (order x y)))
        (for [l (& literals)]
          (set! r (six-of r (order x (deref l)))))
        (set! r (six-of r (order 200 x)))
        (for [l (& more)]
          (set! r (six-of r (order x (deref l)))))
        r))
    (define (,cases [bits : (& (Slice i64))])
      (:cold) : i64
      (let
        [n : i64 16]
        [a : (Array ,ty 16) (make-array ,ty 16)]
        [bad : i64 0]
        (for [i (iterator.range 0 n)]
          (set! (array-ref a i) (cast (array-ref bits i) : ,ty)))
        (for [i (iterator.range 0 n)]
          (for [j (iterator.range 0 n)]
            (let
              [x : i64 (cast (array-ref a i) : i64)]
              [y : i64 (cast (array-ref a j) : i64)]
              (unless
                (and
                  (=
                    (,own (& a) i j (array-ref a j))
                    (,own-want (bit-xor x ,flip) (bit-xor y ,flip)))
                  (=
                    (,wide (& a) i j (array-ref bits j))
                    (,wide-want x y (array-ref bits j))))
                (+= bad 1)))))
        bad))))

(define-type-cases own-i8 want-i8 wide-i8 wide-want-i8 cases-i8 i8 0)

(define-type-cases own-u8 want-u8 wide-u8 wide-want-u8 cases-u8 u8 0)

(define-type-cases own-i16 want-i16 wide-i16 wide-want-i16 cases-i16 i16 0)

(define-type-cases own-u16 want-u16 wide-u16 wide-want-u16 cases-u16 u16 0)

(define-type-cases own-i32 want-i32 wide-i32 wide-want-i32 cases-i32 i32 0)

(define-type-cases own-u32 want-u32 wide-u32 wide-want-u32 cases-u32 u32 0)

(define-type-cases own-i64 want-i64 wide-i64 wide-want-i64 cases-i64 i64 0)

(define-type-cases
  own-u64
  want-u64
  wide-u64
  wide-want-u64
  cases-u64
  u64
  (shl 1 63))

(define generation : i64
  0)
(define bound : i64
  0)

(define (global-compares [x : i64] [seed : i64] [cap : i64]) : i64
  (let
    [r : i64 1]
    (set! generation seed)
    (set! bound cap)
    (six r generation x)
    (six r x generation)
    (six r generation bound)
    (six r generation 7)
    (six r 7 generation)
    r))

(define (global-want [x : i64] [seed : i64] [cap : i64])
  (:cold) : i64
  (let
    [r : i64 (six-of 1 (order seed x))]
    (set! r (six-of r (order x seed)))
    (set! r (six-of r (order seed cap)))
    (set! r (six-of r (order seed 7)))
    (six-of r (order 7 seed))))

;; The word is read before the store and compared after it.
(define (store-between [a : (&mut (Slice i64))] [i : i64] [j : i64] [y : i64]) : i64
  (let
    [x : i64 (array-ref a i)]
    (set! (array-ref a j) 7)
    (if (< x y)
      1
      2)))

(define (global-store-between [y : i64] [z : i64]) : i64
  (let
    [x : i64 generation]
    (set! generation z)
    (if (< x y)
      1
      2)))

;; The word is compared and used again.
(define (second-use [a : (& (Slice i64))] [i : i64] [y : i64]) : i64
  (let
    [x : i64 (array-ref a i)]
    (if (< x y)
      (+ x 1000)
      (- x 1000))))

(define (global-second-use [y : i64]) : i64
  (let
    [x : i64 generation]
    (if (< x y)
      (+ x 1000)
      (- x 1000))))

;; `y - 1` sets flags between the load and the branch, and is used after it.
(define (flags-between [a : (& (Slice i64))] [i : i64] [y : i64]) : i64
  (let
    [x : i64 (array-ref a i)]
    [d : i64 (- y 1)]
    (if (< x y)
      (* d 3)
      (* d 5))))

;; An index checked against a length that is also returned.
(define (checked [a : (& (Slice i64))] [i : i64]) : i64
  (let
    [n : i64 (array-length a)]
    (+ (array-ref a i) (* n 100))))

(define (kept-loads)
  (:cold) : i64
  (let
    [bad : i64 0]
    [values : (Array i64 5) (array -9 0 6 7 8)]
    (for [i (iterator.range 0 5)]
      (for [j (iterator.range 0 5)]
        (let
          [a : (Array i64 5) (array -9 0 6 7 8)]
          [b : (Array i64 5) (array -9 0 6 7 8)]
          [x : i64 (array-ref values i)]
          [y : i64 (array-ref values j)]
          [less : bool (= (order x y) -1)]
          (when
            (!=
              (store-between (&mut a) i i y)
              (if less
                1
                2))
            (+= bad 1))
          (when
            (!=
              (store-between (&mut b) i j y)
              (if less
                1
                2))
            (+= bad 1))
          (set! generation x)
          (when
            (!=
              (global-store-between y 100)
              (if less
                1
                2))
            (+= bad 1))
          (when (!= generation 100) (+= bad 1))
          (set! generation x)
          (when
            (!=
              (global-second-use y)
              (if less
                (+ x 1000)
                (- x 1000)))
            (+= bad 1))
          (when
            (!=
              (second-use (& values) i y)
              (if less
                (+ x 1000)
                (- x 1000)))
            (+= bad 1))
          (when
            (!=
              (flags-between (& values) i y)
              (*
                (- y 1)
                (if less
                  3
                  5)))
            (+= bad 1))
          (when (!= (checked (& values) i) (+ x 500)) (+= bad 1))
          (when
            (!= (global-compares x y (- 8 i)) (global-want x y (- 8 i)))
            (+= bad 1)))))
    bad))

(define (report [what : String] [bad : i64])
  (:cold) : i64
  (when (> bad 0) (io.println "{}: {} differ" what bad))
  bad)

(define (main) : i64
  (let
    [bits : (Array i64 16)
      (array
        0
        1
        -1
        10
        100
        127
        128
        200
        -56
        -128
        255
        256
        40000
        0x80000000
        0x7fffffffffffffff
        (shl 1 63))]
    [bad : i64 (report "kept loads" (kept-loads))]
    (+= bad (report "i8" (cases-i8 (& bits))))
    (+= bad (report "u8" (cases-u8 (& bits))))
    (+= bad (report "i16" (cases-i16 (& bits))))
    (+= bad (report "u16" (cases-u16 (& bits))))
    (+= bad (report "i32" (cases-i32 (& bits))))
    (+= bad (report "u32" (cases-u32 (& bits))))
    (+= bad (report "i64" (cases-i64 (& bits))))
    (+= bad (report "u64" (cases-u64 (& bits))))
    (io.println "{} differ" bad)
    (if (= bad 0)
      0
      1)))