;; #11717: a register holding a narrow integer can have garbage above the type's
;; width, so an int-to-float cast must convert at that width. Each source below
;; wraps its type, or truncates a wider value, directly before the cast.
(define (add-i8 [a : i8] [b : i8])
  (:cold) : f64
  (cast (+ a b) : f64))

(define (add-i16 [a : i16] [b : i16])
  (:cold) : f32
  (cast (+ a b) : f32))

(define (add-i32 [a : i32] [b : i32])
  (:cold) : f64
  (cast (+ a b) : f64))

(define (mul-u8 [a : u8] [b : u8])
  (:cold) : f32
  (cast (* a b) : f32))

(define (sub-u16 [a : u16] [b : u16])
  (:cold) : f64
  (cast (- a b) : f64))

(define (not-u32 [a : u32])
  (:cold) : f64
  (cast (bit-not a) : f64))

(define (div-i32-f64 [a : i32])
  (:cold) : f64
  (cast (/ a 2) : f64))

(define (div-i32-f32 [a : i32])
  (:cold) : f32
  (cast (/ a 2) : f32))

(define (rem-i32 [a : i32] [b : i32])
  (:cold) : f64
  (cast (% a b) : f64))

(define (shr-i32 [a : i32])
  (:cold) : f32
  (cast (shr a 1) : f32))

(define (cut-i8 [a : i64])
  (:cold) : f32
  (cast (cast a : i8) : f32))

(define (cut-i16 [a : i64])
  (:cold) : f64
  (cast (cast a : i16) : f64))

(define (cut-i32 [a : i64])
  (:cold) : f32
  (cast (cast a : i32) : f32))

(define (cut-u8 [a : i64])
  (:cold) : f64
  (cast (cast a : u8) : f64))

(define (cut-u16 [a : i64])
  (:cold) : f32
  (cast (cast a : u16) : f32))

(define (cut-u32-f64 [a : i64])
  (:cold) : f64
  (cast (cast a : u32) : f64))

(define (cut-u32-f32 [a : i64])
  (:cold) : f32
  (cast (cast a : u32) : f32))

;; The converted integer stays live: the cast must not change its register.
(define (live-u8 [a : i64])
  (:cold) : i64
  (let
    [narrow : u8 (cast a : u8)]
    [float : f64 (cast narrow : f64)]
    (+ (* (cast narrow : i64) 1000) (cast float : i64))))

(define (main) : i64
  (cond
    [(!= (add-i8 100 100) -56.0) 1]
    [(!= (add-i16 30000 30000) -5536.0) 2]
    [(!= (add-i32 2000000000 2000000000) -294967296.0) 3]
    [(!= (mul-u8 20 20) 144.0) 4]
    [(!= (sub-u16 1 2) 65535.0) 5]
    [(!= (not-u32 5) 4294967290.0) 6]
    [(!= (div-i32-f64 -8) -4.0) 7]
    [(!= (div-i32-f32 -8) -4.0) 8]
    [(!= (rem-i32 -8 3) -2.0) 9]
    [(!= (shr-i32 -8) -4.0) 10]
    [(!= (cut-i8 -129) 127.0) 11]
    [(!= (cut-i16 -32769) 32767.0) 12]
    [(!= (cut-i32 2147483648) -2147483648.0) 13]
    [(!= (cut-u8 -1) 255.0) 14]
    [(!= (cut-u16 -1) 65535.0) 15]
    [(!= (cut-u32-f64 -1) 4294967295.0) 16]
    [(!= (cut-u32-f32 -2147483648) 2147483648.0) 17]
    [(!= (live-u8 -1) 255255) 18]
    [else 42]))