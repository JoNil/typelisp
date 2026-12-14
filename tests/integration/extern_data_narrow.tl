;; A C data symbol has only the bytes of its type, so a read of a narrow one takes
;; no more than that, in a condition too (#11792). The C side follows each symbol
;; with nonzero bytes. `main` returns 42, or the number of its first wrong check.
(extern c-false (:symbol "tl_narrow_false") : bool)
(extern c-true (:symbol "tl_narrow_true") : bool)
(extern c-char (:symbol "tl_narrow_char") : char)
(extern c-i8 (:symbol "tl_narrow_i8") : i8)
(extern c-u8 (:symbol "tl_narrow_u8") : u8)
(extern c-i16 (:symbol "tl_narrow_i16") : i16)
(extern c-u16 (:symbol "tl_narrow_u16") : u16)
(extern c-i32 (:symbol "tl_narrow_i32") : i32)
(extern c-u32 (:symbol "tl_narrow_u32") : u32)
(extern c-f32 (:symbol "tl_narrow_f32") : f32)
(extern (stored) : i64 (:symbol "tl_narrow_stored"))

(define own-true : bool
  true)
(define own-i32 : i32
  -1)

(define (truth [b : bool])
  (:cold) : i64
  (if b
    1
    0))

(define (pick [a : i64] [b : i64])
  (:cold) : i64
  (if c-false
    a
    b))

(define (pick-float [a : f64] [b : f64])
  (:cold) : f64
  (if c-false
    a
    b))

(define (inverted)
  (:cold) : bool
  (not c-false))

(define (both [a : bool])
  (:cold) : bool
  (and c-false a))

(define (either [a : bool])
  (:cold) : bool
  (or a c-false))

(define (steps [n : i64])
  (:cold) : i64
  (let
    [i : i64 0]
    (while (and c-true (< i n) (not c-false))
      (+= i 1))
    i))

(define (bools [one : i64])
  (:cold) : i64
  (cond
    [c-false 1]
    [(not c-true) 2]
    [(!= (truth c-false) 0) 3]
    [(!= (truth c-true) 1) 4]
    [(!= (pick 1 2) 2) 5]
    [(!= (pick-float 1.0 2.0) 2.0) 6]
    [(!= (truth (inverted)) 1) 7]
    [(both (> one 0)) 8]
    [(either (< one 0)) 9]
    [(!= (steps 3) 3) 10]
    [(= c-false c-true) 11]
    [(!= c-false (< one 0)) 12]
    [(!= (cast c-char : i64) 65) 13]
    [else 0]))

(define (keep-i8 [x : i8])
  (:cold) : i8
  x)

(define (read-i8)
  (:cold) : i8
  c-i8)

(define (check-i8 [one : i8])
  (:cold) : i64
  (cond
    [(!= (cast c-i8 : i64) -5) 20]
    [(!= (cast (keep-i8 c-i8) : i64) -5) 21]
    [(!= (cast (read-i8) : i64) -5) 22]
    [(!= (cast c-i8 : f64) -5.0) 23]
    [(> c-i8 one) 24]
    [(< one c-i8) 25]
    [(!= (cast (+ c-i8 one) : i64) -4) 26]
    [(!= (cast (- c-i8 one) : i64) -6) 27]
    [(!= (/ c-i8 one) c-i8) 28]
    [(!= (cast (bit-not c-i8) : i64) 4) 29]
    [else 0]))

(define (keep-u8 [x : u8])
  (:cold) : u8
  x)

(define (read-u8)
  (:cold) : u8
  c-u8)

(define (check-u8 [one : u8])
  (:cold) : i64
  (cond
    [(!= (cast c-u8 : i64) 200) 30]
    [(!= (cast (keep-u8 c-u8) : i64) 200) 31]
    [(!= (cast (read-u8) : i64) 200) 32]
    [(!= (cast c-u8 : f64) 200.0) 33]
    [(< c-u8 one) 34]
    [(> one c-u8) 35]
    [(!= (cast (+ c-u8 one) : i64) 201) 36]
    [(!= (cast (- c-u8 one) : i64) 199) 37]
    [(!= (/ c-u8 one) c-u8) 38]
    [(!= (cast (bit-not c-u8) : i64) 55) 39]
    [else 0]))

(define (keep-i16 [x : i16])
  (:cold) : i16
  x)

(define (read-i16)
  (:cold) : i16
  c-i16)

(define (check-i16 [one : i16])
  (:cold) : i64
  (cond
    [(!= (cast c-i16 : i64) -500) 40]
    [(!= (cast (keep-i16 c-i16) : i64) -500) 41]
    [(!= (cast (read-i16) : i64) -500) 42]
    [(!= (cast c-i16 : f64) -500.0) 43]
    [(> c-i16 one) 44]
    [(< one c-i16) 45]
    [(!= (cast (+ c-i16 one) : i64) -499) 46]
    [(!= (cast (- c-i16 one) : i64) -501) 47]
    [(!= (/ c-i16 one) c-i16) 48]
    [(!= (cast (bit-not c-i16) : i64) 499) 49]
    [else 0]))

(define (keep-u16 [x : u16])
  (:cold) : u16
  x)

(define (read-u16)
  (:cold) : u16
  c-u16)

(define (check-u16 [one : u16])
  (:cold) : i64
  (cond
    [(!= (cast c-u16 : i64) 60000) 50]
    [(!= (cast (keep-u16 c-u16) : i64) 60000) 51]
    [(!= (cast (read-u16) : i64) 60000) 52]
    [(!= (cast c-u16 : f64) 60000.0) 53]
    [(< c-u16 one) 54]
    [(> one c-u16) 55]
    [(!= (cast (+ c-u16 one) : i64) 60001) 56]
    [(!= (cast (- c-u16 one) : i64) 59999) 57]
    [(!= (/ c-u16 one) c-u16) 58]
    [(!= (cast (bit-not c-u16) : i64) 5535) 59]
    [else 0]))

(define (keep-i32 [x : i32])
  (:cold) : i32
  x)

(define (read-i32)
  (:cold) : i32
  c-i32)

(define (check-i32 [one : i32])
  (:cold) : i64
  (cond
    [(!= (cast c-i32 : i64) -70000) 60]
    [(!= (cast (keep-i32 c-i32) : i64) -70000) 61]
    [(!= (cast (read-i32) : i64) -70000) 62]
    [(!= (cast c-i32 : f64) -70000.0) 63]
    [(> c-i32 one) 64]
    [(< one c-i32) 65]
    [(!= (cast (+ c-i32 one) : i64) -69999) 66]
    [(!= (cast (- c-i32 one) : i64) -70001) 67]
    [(!= (/ c-i32 one) c-i32) 68]
    [(!= (cast (bit-not c-i32) : i64) 69999) 69]
    [else 0]))

(define (keep-u32 [x : u32])
  (:cold) : u32
  x)

(define (read-u32)
  (:cold) : u32
  c-u32)

(define (check-u32 [one : u32])
  (:cold) : i64
  (cond
    [(!= (cast c-u32 : i64) 4000000000) 70]
    [(!= (cast (keep-u32 c-u32) : i64) 4000000000) 71]
    [(!= (cast (read-u32) : i64) 4000000000) 72]
    [(!= (cast c-u32 : f64) 4000000000.0) 73]
    [(< c-u32 one) 74]
    [(> one c-u32) 75]
    [(!= (cast (+ c-u32 one) : i64) 4000000001) 76]
    [(!= (cast (- c-u32 one) : i64) 3999999999) 77]
    [(!= (/ c-u32 one) c-u32) 78]
    [(!= (cast (bit-not c-u32) : i64) 294967295) 79]
    [else 0]))

(define (check-f32 [one : f32])
  (:cold) : i64
  (cond
    [(!= c-f32 1.5) 80]
    [(<= c-f32 one) 81]
    [(!= (+ c-f32 one) 2.5) 82]
    [(!= (cast c-f32 : f64) 1.5) 83]
    [else 0]))

;; Stores write the symbol's own bytes too, and an ordinary global keeps whole
;; words even when only its low bytes are written through its address.
(define (store)
  (:cold) : unit
  (set! c-false (inverted))
  (set! c-i8 (- (cast 0 : i8) c-i8))
  (set! c-u8 (bit-not c-u8))
  (set! c-i16 (bit-not c-i16))
  (set! c-u16 (bit-not c-u16))
  (set! c-i32 (- (cast 0 : i32) c-i32))
  (set! c-u32 (bit-not c-u32))
  (set! c-f32 (+ c-f32 c-f32))
  (unsafe
    (ptr-write! (ptr-addr-of own-true) false)
    (ptr-write! (ptr-addr-of own-i32) (cast 5 : i32))))

(define (after-store)
  (:cold) : i64
  (cond
    [(!= (stored) 1) 84]
    [(not c-false) 85]
    [own-true 86]
    [(!= (cast own-i32 : i64) 5) 87]
    [else 42]))

(define (first-error [codes : (Array i64 8)]) : i64
  (for [code codes]
    (when (!= code 0) (return code)))
  0)

(define (main) : i64
  (let
    [error
      (first-error
        (array
          (bools 1)
          (check-i8 (cast 1 : i8))
          (check-u8 (cast 1 : u8))
          (check-i16 (cast 1 : i16))
          (check-u16 (cast 1 : u16))
          (check-i32 (cast 1 : i32))
          (check-u32 (cast 1 : u32))
          (check-f32 1.0)))]
    (if (!= error 0)
      error
      (begin
        (store)
        (after-store)))))