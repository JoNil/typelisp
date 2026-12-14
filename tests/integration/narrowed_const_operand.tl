;; A constant that a cast narrows reaches its reader at the reader's width, so
;; every operand below encodes as an immediate of that width (#11729). Each wide
;; constant arrives through a branch, which keeps the cast past the first fold.
(defstruct Bytes
  (a u8)
  (b i16))

(define (add-i8 [x : i8])
  (:cold) : i8
  (+
    (% x 100)
    (cast
      (if (= 1 2)
        (cast 0 : i16)
        (cast 32643 : i16))
      : i8)))

(define (sub-i8 [x : i8])
  (:cold) : i8
  (-
    (% x 100)
    (cast
      (if (= 1 2)
        (cast 0 : i16)
        (cast 32643 : i16))
      : i8)))

(define (and-i8 [x : i8])
  (:cold) : i8
  (bit-and
    (% x 100)
    (cast
      (if (= 1 2)
        (cast 0 : i16)
        (cast 32643 : i16))
      : i8)))

(define (or-i8 [x : i8])
  (:cold) : i8
  (bit-or
    (% x 100)
    (cast
      (if (= 1 2)
        (cast 0 : i16)
        (cast 32643 : i16))
      : i8)))

(define (xor-i8 [x : i8])
  (:cold) : i8
  (bit-xor
    (% x 100)
    (cast
      (if (= 1 2)
        (cast 0 : i16)
        (cast 32643 : i16))
      : i8)))

(define (mul-i8 [x : i8])
  (:cold) : i8
  (*
    (% x 100)
    (cast
      (if (= 1 2)
        (cast 0 : i16)
        (cast 32643 : i16))
      : i8)))

(define (lt-i8 [x : i8])
  (:cold) : bool
  (<
    (% x 100)
    (cast
      (if (= 1 2)
        (cast 0 : i16)
        (cast 32643 : i16))
      : i8)))

(define (eq-i8 [x : i8])
  (:cold) : bool
  (=
    x
    (cast
      (if (= 1 2)
        (cast 0 : i16)
        (cast 32643 : i16))
      : i8)))

(define (pick-i8 [x : i8])
  (:cold) : i8
  (if (= x 5)
    (cast
      (if (= 1 2)
        (cast 0 : i16)
        (cast 32643 : i16))
      : i8)
    x))

(define (add-u8 [x : u8])
  (:cold) : u8
  (+
    (% x 100)
    (cast
      (if (= 1 2)
        (cast 0 : u16)
        (cast 32767 : u16))
      : u8)))

(define (sub-u8 [x : u8])
  (:cold) : u8
  (-
    (% x 100)
    (cast
      (if (= 1 2)
        (cast 0 : u16)
        (cast 32767 : u16))
      : u8)))

(define (and-u8 [x : u8])
  (:cold) : u8
  (bit-and
    (% x 100)
    (cast
      (if (= 1 2)
        (cast 0 : u16)
        (cast 32767 : u16))
      : u8)))

(define (or-u8 [x : u8])
  (:cold) : u8
  (bit-or
    (% x 100)
    (cast
      (if (= 1 2)
        (cast 0 : u16)
        (cast 32767 : u16))
      : u8)))

(define (xor-u8 [x : u8])
  (:cold) : u8
  (bit-xor
    (% x 100)
    (cast
      (if (= 1 2)
        (cast 0 : u16)
        (cast 32767 : u16))
      : u8)))

(define (mul-u8 [x : u8])
  (:cold) : u8
  (*
    (% x 100)
    (cast
      (if (= 1 2)
        (cast 0 : u16)
        (cast 32767 : u16))
      : u8)))

(define (lt-u8 [x : u8])
  (:cold) : bool
  (<
    (% x 100)
    (cast
      (if (= 1 2)
        (cast 0 : u16)
        (cast 32767 : u16))
      : u8)))

(define (eq-u8 [x : u8])
  (:cold) : bool
  (=
    x
    (cast
      (if (= 1 2)
        (cast 0 : u16)
        (cast 32767 : u16))
      : u8)))

(define (pick-u8 [x : u8])
  (:cold) : u8
  (if (= x 5)
    (cast
      (if (= 1 2)
        (cast 0 : u16)
        (cast 32767 : u16))
      : u8)
    x))

(define (add-i16 [x : i16])
  (:cold) : i16
  (+
    (% x 100)
    (cast
      (if (= 1 2)
        (cast 0 : i64)
        (cast 1311768467463790211 : i64))
      : i16)))

(define (sub-i16 [x : i16])
  (:cold) : i16
  (-
    (% x 100)
    (cast
      (if (= 1 2)
        (cast 0 : i64)
        (cast 1311768467463790211 : i64))
      : i16)))

(define (and-i16 [x : i16])
  (:cold) : i16
  (bit-and
    (% x 100)
    (cast
      (if (= 1 2)
        (cast 0 : i64)
        (cast 1311768467463790211 : i64))
      : i16)))

(define (or-i16 [x : i16])
  (:cold) : i16
  (bit-or
    (% x 100)
    (cast
      (if (= 1 2)
        (cast 0 : i64)
        (cast 1311768467463790211 : i64))
      : i16)))

(define (xor-i16 [x : i16])
  (:cold) : i16
  (bit-xor
    (% x 100)
    (cast
      (if (= 1 2)
        (cast 0 : i64)
        (cast 1311768467463790211 : i64))
      : i16)))

(define (mul-i16 [x : i16])
  (:cold) : i16
  (*
    (% x 100)
    (cast
      (if (= 1 2)
        (cast 0 : i64)
        (cast 1311768467463790211 : i64))
      : i16)))

(define (lt-i16 [x : i16])
  (:cold) : bool
  (<
    (% x 100)
    (cast
      (if (= 1 2)
        (cast 0 : i64)
        (cast 1311768467463790211 : i64))
      : i16)))

(define (eq-i16 [x : i16])
  (:cold) : bool
  (=
    x
    (cast
      (if (= 1 2)
        (cast 0 : i64)
        (cast 1311768467463790211 : i64))
      : i16)))

(define (pick-i16 [x : i16])
  (:cold) : i16
  (if (= x 5)
    (cast
      (if (= 1 2)
        (cast 0 : i64)
        (cast 1311768467463790211 : i64))
      : i16)
    x))

(define (add-u16 [x : u16])
  (:cold) : u16
  (+
    (% x 100)
    (cast
      (if (= 1 2)
        (cast 0 : u32)
        (cast 305430659 : u32))
      : u16)))

(define (sub-u16 [x : u16])
  (:cold) : u16
  (-
    (% x 100)
    (cast
      (if (= 1 2)
        (cast 0 : u32)
        (cast 305430659 : u32))
      : u16)))

(define (and-u16 [x : u16])
  (:cold) : u16
  (bit-and
    (% x 100)
    (cast
      (if (= 1 2)
        (cast 0 : u32)
        (cast 305430659 : u32))
      : u16)))

(define (or-u16 [x : u16])
  (:cold) : u16
  (bit-or
    (% x 100)
    (cast
      (if (= 1 2)
        (cast 0 : u32)
        (cast 305430659 : u32))
      : u16)))

(define (xor-u16 [x : u16])
  (:cold) : u16
  (bit-xor
    (% x 100)
    (cast
      (if (= 1 2)
        (cast 0 : u32)
        (cast 305430659 : u32))
      : u16)))

(define (mul-u16 [x : u16])
  (:cold) : u16
  (*
    (% x 100)
    (cast
      (if (= 1 2)
        (cast 0 : u32)
        (cast 305430659 : u32))
      : u16)))

(define (lt-u16 [x : u16])
  (:cold) : bool
  (<
    (% x 100)
    (cast
      (if (= 1 2)
        (cast 0 : u32)
        (cast 305430659 : u32))
      : u16)))

(define (eq-u16 [x : u16])
  (:cold) : bool
  (=
    x
    (cast
      (if (= 1 2)
        (cast 0 : u32)
        (cast 305430659 : u32))
      : u16)))

(define (pick-u16 [x : u16])
  (:cold) : u16
  (if (= x 5)
    (cast
      (if (= 1 2)
        (cast 0 : u32)
        (cast 305430659 : u32))
      : u16)
    x))

(define (add-i32 [x : i32])
  (:cold) : i32
  (+
    (% x 100)
    (cast
      (if (= 1 2)
        (cast 0 : i64)
        (cast 1311768467463790211 : i64))
      : i32)))

(define (sub-i32 [x : i32])
  (:cold) : i32
  (-
    (% x 100)
    (cast
      (if (= 1 2)
        (cast 0 : i64)
        (cast 1311768467463790211 : i64))
      : i32)))

(define (and-i32 [x : i32])
  (:cold) : i32
  (bit-and
    (% x 100)
    (cast
      (if (= 1 2)
        (cast 0 : i64)
        (cast 1311768467463790211 : i64))
      : i32)))

(define (or-i32 [x : i32])
  (:cold) : i32
  (bit-or
    (% x 100)
    (cast
      (if (= 1 2)
        (cast 0 : i64)
        (cast 1311768467463790211 : i64))
      : i32)))

(define (xor-i32 [x : i32])
  (:cold) : i32
  (bit-xor
    (% x 100)
    (cast
      (if (= 1 2)
        (cast 0 : i64)
        (cast 1311768467463790211 : i64))
      : i32)))

(define (mul-i32 [x : i32])
  (:cold) : i32
  (*
    (% x 100)
    (cast
      (if (= 1 2)
        (cast 0 : i64)
        (cast 1311768467463790211 : i64))
      : i32)))

(define (lt-i32 [x : i32])
  (:cold) : bool
  (<
    (% x 100)
    (cast
      (if (= 1 2)
        (cast 0 : i64)
        (cast 1311768467463790211 : i64))
      : i32)))

(define (eq-i32 [x : i32])
  (:cold) : bool
  (=
    x
    (cast
      (if (= 1 2)
        (cast 0 : i64)
        (cast 1311768467463790211 : i64))
      : i32)))

(define (pick-i32 [x : i32])
  (:cold) : i32
  (if (= x 5)
    (cast
      (if (= 1 2)
        (cast 0 : i64)
        (cast 1311768467463790211 : i64))
      : i32)
    x))

(define (add-u32 [x : u32])
  (:cold) : u32
  (+
    (% x 100)
    (cast
      (if (= 1 2)
        (cast 0 : u64)
        (cast 1311768467463790211 : u64))
      : u32)))

(define (sub-u32 [x : u32])
  (:cold) : u32
  (-
    (% x 100)
    (cast
      (if (= 1 2)
        (cast 0 : u64)
        (cast 1311768467463790211 : u64))
      : u32)))

(define (and-u32 [x : u32])
  (:cold) : u32
  (bit-and
    (% x 100)
    (cast
      (if (= 1 2)
        (cast 0 : u64)
        (cast 1311768467463790211 : u64))
      : u32)))

(define (or-u32 [x : u32])
  (:cold) : u32
  (bit-or
    (% x 100)
    (cast
      (if (= 1 2)
        (cast 0 : u64)
        (cast 1311768467463790211 : u64))
      : u32)))

(define (xor-u32 [x : u32])
  (:cold) : u32
  (bit-xor
    (% x 100)
    (cast
      (if (= 1 2)
        (cast 0 : u64)
        (cast 1311768467463790211 : u64))
      : u32)))

(define (mul-u32 [x : u32])
  (:cold) : u32
  (*
    (% x 100)
    (cast
      (if (= 1 2)
        (cast 0 : u64)
        (cast 1311768467463790211 : u64))
      : u32)))

(define (lt-u32 [x : u32])
  (:cold) : bool
  (<
    (% x 100)
    (cast
      (if (= 1 2)
        (cast 0 : u64)
        (cast 1311768467463790211 : u64))
      : u32)))

(define (eq-u32 [x : u32])
  (:cold) : bool
  (=
    x
    (cast
      (if (= 1 2)
        (cast 0 : u64)
        (cast 1311768467463790211 : u64))
      : u32)))

(define (pick-u32 [x : u32])
  (:cold) : u32
  (if (= x 5)
    (cast
      (if (= 1 2)
        (cast 0 : u64)
        (cast 1311768467463790211 : u64))
      : u32)
    x))

(define (store [s : (&mut Bytes)])
  (:cold) : unit
  (begin
    (set!
      s.a
      (cast
        (if (= 1 2)
          (cast 0 : u16)
          (cast 32767 : u16))
        : u8))
    (set!
      s.b
      (cast
        (if (= 1 2)
          (cast 0 : i64)
          (cast 1311768467463790211 : i64))
        : i16))))

(define (main) : i64
  (let
    [bytes : Bytes (Bytes 0 0)]
    (store (&mut bytes))
    (cond
      [(!= (cast (add-i8 5) : i64) -120) 1]
      [(!= (cast (sub-i8 5) : i64) -126) 2]
      [(!= (cast (and-i8 5) : i64) 1) 3]
      [(!= (cast (or-i8 5) : i64) -121) 4]
      [(!= (cast (xor-i8 5) : i64) -122) 5]
      [(!= (cast (mul-i8 5) : i64) -113) 6]
      [(lt-i8 5) 7]
      [(not (eq-i8 (cast 32643 : i8))) 8]
      [(!= (cast (pick-i8 5) : i64) -125) 9]
      [(!= (cast (add-u8 5) : i64) 4) 10]
      [(!= (cast (sub-u8 5) : i64) 6) 11]
      [(!= (cast (and-u8 5) : i64) 5) 12]
      [(!= (cast (or-u8 5) : i64) 255) 13]
      [(!= (cast (xor-u8 5) : i64) 250) 14]
      [(!= (cast (mul-u8 5) : i64) 251) 15]
      [(not (lt-u8 5)) 16]
      [(not (eq-u8 (cast 32767 : u8))) 17]
      [(!= (cast (pick-u8 5) : i64) 255) 18]
      [(!= (cast (add-i16 5) : i64) -8568) 19]
      [(!= (cast (sub-i16 5) : i64) 8578) 20]
      [(!= (cast (and-i16 5) : i64) 1) 21]
      [(!= (cast (or-i16 5) : i64) -8569) 22]
      [(!= (cast (xor-i16 5) : i64) -8570) 23]
      [(!= (cast (mul-i16 5) : i64) 22671) 24]
      [(lt-i16 5) 25]
      [(not (eq-i16 (cast 1311768467463790211 : i16))) 26]
      [(!= (cast (pick-i16 5) : i64) -8573) 27]
      [(!= (cast (add-u16 5) : i64) 32904) 28]
      [(!= (cast (sub-u16 5) : i64) 32642) 29]
      [(!= (cast (and-u16 5) : i64) 1) 30]
      [(!= (cast (or-u16 5) : i64) 32903) 31]
      [(!= (cast (xor-u16 5) : i64) 32902) 32]
      [(!= (cast (mul-u16 5) : i64) 33423) 33]
      [(not (lt-u16 5)) 34]
      [(not (eq-u16 (cast 305430659 : u16))) 35]
      [(!= (cast (pick-u16 5) : i64) 32899) 36]
      [(!= (cast (add-i32 5) : i64) -1698898296) 37]
      [(!= (cast (sub-i32 5) : i64) 1698898306) 38]
      [(!= (cast (and-i32 5) : i64) 1) 39]
      [(!= (cast (or-i32 5) : i64) -1698898297) 40]
      [(!= (cast (xor-i32 5) : i64) -1698898298) 41]
      [(!= (cast (mul-i32 5) : i64) 95443087) 42]
      [(lt-i32 5) 43]
      [(not (eq-i32 (cast 1311768467463790211 : i32))) 44]
      [(!= (cast (pick-i32 5) : i64) -1698898301) 45]
      [(!= (cast (add-u32 5) : i64) 2596069000) 46]
      [(!= (cast (sub-u32 5) : i64) 1698898306) 47]
      [(!= (cast (and-u32 5) : i64) 1) 48]
      [(!= (cast (or-u32 5) : i64) 2596068999) 49]
      [(!= (cast (xor-u32 5) : i64) 2596068998) 50]
      [(!= (cast (mul-u32 5) : i64) 95443087) 51]
      [(not (lt-u32 5)) 52]
      [(not (eq-u32 (cast 1311768467463790211 : u32))) 53]
      [(!= (cast (pick-u32 5) : i64) 2596068995) 54]
      [(!= (cast bytes.a : i64) 255) 55]
      [(!= (cast bytes.b : i64) -8573) 56]
      [else 42])))