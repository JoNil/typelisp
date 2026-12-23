;; A narrow scalar field of a struct or enum payload that lives in one or two
;; registers is cleared above its own width before it is packed, so those bits
;; never reach its neighbour, whatever defined the value (#12444).
;; Each type is packed first, next to a second field of the same type, from a
;; load, a parameter, a call, a join, wrapped arithmetic, casts and field updates.
(defstruct OneI8
  (a i8)
  (b i8)
  (c i32))

(defstruct TwoI8
  (x i64)
  (a i8)
  (b i8)
  (c i32))

(defenum PayloadI8
  (EmptyI8)
  (FullI8 i8 i8 i32))

(define (i8-one [a : i8]) : OneI8
  (OneI8 a (cast 1 : i8) (cast 9 : i32)))

(define (i8-load [xs : (& (Slice i8))])
  (:cold) : OneI8
  (i8-one (array-ref xs 0)))

(define (i8-param [x : i8])
  (:cold) : OneI8
  (i8-one x))

(define (i8-id [x : i8])
  (:cold) : i8
  (+ x (cast 0 : i8)))

(define (i8-call [x : i8])
  (:cold) : OneI8
  (i8-one (i8-id x)))

(define (i8-join [xs : (& (Slice i8))] [c : bool])
  (:cold) : OneI8
  (i8-one
    (if c
      (array-ref xs 0)
      (array-ref xs 1))))

(define (i8-wrap [x : i8])
  (:cold) : OneI8
  (i8-one (- (* x (cast 3 : i8)) (+ x x))))

(define (i8-narrow [x : i64])
  (:cold) : OneI8
  (i8-one (cast x : i8)))

(define (i8-resign [xs : (& (Slice u8))])
  (:cold) : OneI8
  (i8-one (cast (array-ref xs 0) : i8)))

(define (i8-update [s : OneI8] [xs : (& (Slice i8))])
  (:cold) : OneI8
  (let
    [r : OneI8 s]
    (set! r.a (array-ref xs 0))
    r))

(define (i8-two [x : i8])
  (:cold) : TwoI8
  (TwoI8 5 (- (* x (cast 3 : i8)) (+ x x)) (cast 1 : i8) (cast 9 : i32)))

(define (i8-payload [x : i8])
  (:cold) : PayloadI8
  (FullI8 (- (* x (cast 3 : i8)) (+ x x)) (cast 1 : i8) (cast 9 : i32)))

(define (i8-bad [a : i8] [b : i8]) : i64
  (if (and (= (cast a : i64) -1) (= (cast b : i64) 1))
    0
    1))

(define (i8-one-bad [s : OneI8])
  (:cold) : i64
  (i8-bad s.a s.b))

(define (i8-two-bad [s : TwoI8])
  (:cold) : i64
  (+ (i8-bad s.a s.b) (- s.x 5)))

(define (i8-payload-bad [p : PayloadI8])
  (:cold) : i64
  (match p
    [(FullI8 a b _) (i8-bad a b)]
    [_ 1]))

(define (i8-test)
  (:cold) : i64
  (let
    [xs (make-array i8 2)]
    [ys (make-array u8 1)]
    [v : i8 (cast -1 : i8)]
    (set! (array-ref xs 0) v)
    (set! (array-ref xs 1) v)
    (set! (array-ref ys 0) (cast v : u8))
    (+
      (i8-one-bad (i8-load (& xs)))
      (i8-one-bad (i8-param v))
      (i8-one-bad (i8-call v))
      (i8-one-bad (i8-join (& xs) true))
      (i8-one-bad (i8-join (& xs) false))
      (i8-one-bad (i8-wrap v))
      (i8-one-bad (i8-narrow -1))
      (i8-one-bad (i8-resign (& ys)))
      (i8-one-bad (i8-update (i8-param (cast 5 : i8)) (& xs)))
      (i8-two-bad (i8-two v))
      (i8-payload-bad (i8-payload v)))))

(defstruct OneU16
  (a u16)
  (b u16)
  (c i32))

(defstruct TwoU16
  (x i64)
  (a u16)
  (b u16)
  (c i32))

(defenum PayloadU16
  (EmptyU16)
  (FullU16 u16 u16 i32))

(define (u16-one [a : u16]) : OneU16
  (OneU16 a (cast 1 : u16) (cast 9 : i32)))

(define (u16-load [xs : (& (Slice u16))])
  (:cold) : OneU16
  (u16-one (array-ref xs 0)))

(define (u16-param [x : u16])
  (:cold) : OneU16
  (u16-one x))

(define (u16-id [x : u16])
  (:cold) : u16
  (+ x (cast 0 : u16)))

(define (u16-call [x : u16])
  (:cold) : OneU16
  (u16-one (u16-id x)))

(define (u16-join [xs : (& (Slice u16))] [c : bool])
  (:cold) : OneU16
  (u16-one
    (if c
      (array-ref xs 0)
      (array-ref xs 1))))

(define (u16-wrap [x : u16])
  (:cold) : OneU16
  (u16-one (- (* x (cast 3 : u16)) (+ x x))))

(define (u16-narrow [x : i64])
  (:cold) : OneU16
  (u16-one (cast x : u16)))

(define (u16-resign [xs : (& (Slice i16))])
  (:cold) : OneU16
  (u16-one (cast (array-ref xs 0) : u16)))

(define (u16-update [s : OneU16] [xs : (& (Slice u16))])
  (:cold) : OneU16
  (let
    [r : OneU16 s]
    (set! r.a (array-ref xs 0))
    r))

(define (u16-two [x : u16])
  (:cold) : TwoU16
  (TwoU16 5 (- (* x (cast 3 : u16)) (+ x x)) (cast 1 : u16) (cast 9 : i32)))

(define (u16-payload [x : u16])
  (:cold) : PayloadU16
  (FullU16 (- (* x (cast 3 : u16)) (+ x x)) (cast 1 : u16) (cast 9 : i32)))

(define (u16-bad [a : u16] [b : u16]) : i64
  (if (and (= (cast a : i64) 65534) (= (cast b : i64) 1))
    0
    1))

(define (u16-one-bad [s : OneU16])
  (:cold) : i64
  (u16-bad s.a s.b))

(define (u16-two-bad [s : TwoU16])
  (:cold) : i64
  (+ (u16-bad s.a s.b) (- s.x 5)))

(define (u16-payload-bad [p : PayloadU16])
  (:cold) : i64
  (match p
    [(FullU16 a b _) (u16-bad a b)]
    [_ 1]))

(define (u16-test)
  (:cold) : i64
  (let
    [xs (make-array u16 2)]
    [ys (make-array i16 1)]
    [v : u16 (cast 65534 : u16)]
    (set! (array-ref xs 0) v)
    (set! (array-ref xs 1) v)
    (set! (array-ref ys 0) (cast v : i16))
    (+
      (u16-one-bad (u16-load (& xs)))
      (u16-one-bad (u16-param v))
      (u16-one-bad (u16-call v))
      (u16-one-bad (u16-join (& xs) true))
      (u16-one-bad (u16-join (& xs) false))
      (u16-one-bad (u16-wrap v))
      (u16-one-bad (u16-narrow 65534))
      (u16-one-bad (u16-resign (& ys)))
      (u16-one-bad (u16-update (u16-param (cast 5 : u16)) (& xs)))
      (u16-two-bad (u16-two v))
      (u16-payload-bad (u16-payload v)))))

(defstruct OneI32
  (a i32)
  (b i32))

(defstruct TwoI32
  (x i64)
  (a i32)
  (b i32))

(defenum PayloadI32
  (EmptyI32)
  (FullI32 i32 i32))

(define (i32-one [a : i32]) : OneI32
  (OneI32 a (cast 1 : i32)))

(define (i32-load [xs : (& (Slice i32))])
  (:cold) : OneI32
  (i32-one (array-ref xs 0)))

(define (i32-param [x : i32])
  (:cold) : OneI32
  (i32-one x))

(define (i32-id [x : i32])
  (:cold) : i32
  (+ x (cast 0 : i32)))

(define (i32-call [x : i32])
  (:cold) : OneI32
  (i32-one (i32-id x)))

(define (i32-join [xs : (& (Slice i32))] [c : bool])
  (:cold) : OneI32
  (i32-one
    (if c
      (array-ref xs 0)
      (array-ref xs 1))))

(define (i32-wrap [x : i32])
  (:cold) : OneI32
  (i32-one (- (* x (cast 3 : i32)) (+ x x))))

(define (i32-narrow [x : i64])
  (:cold) : OneI32
  (i32-one (cast x : i32)))

(define (i32-resign [xs : (& (Slice u32))])
  (:cold) : OneI32
  (i32-one (cast (array-ref xs 0) : i32)))

(define (i32-update [s : OneI32] [xs : (& (Slice i32))])
  (:cold) : OneI32
  (let
    [r : OneI32 s]
    (set! r.a (array-ref xs 0))
    r))

(define (i32-two [x : i32])
  (:cold) : TwoI32
  (TwoI32 5 (- (* x (cast 3 : i32)) (+ x x)) (cast 1 : i32)))

(define (i32-payload [x : i32])
  (:cold) : PayloadI32
  (FullI32 (- (* x (cast 3 : i32)) (+ x x)) (cast 1 : i32)))

(define (i32-bad [a : i32] [b : i32]) : i64
  (if (and (= (cast a : i64) -3) (= (cast b : i64) 1))
    0
    1))

(define (i32-one-bad [s : OneI32])
  (:cold) : i64
  (i32-bad s.a s.b))

(define (i32-two-bad [s : TwoI32])
  (:cold) : i64
  (+ (i32-bad s.a s.b) (- s.x 5)))

(define (i32-payload-bad [p : PayloadI32])
  (:cold) : i64
  (match p
    [(FullI32 a b) (i32-bad a b)]
    [_ 1]))

(define (i32-test)
  (:cold) : i64
  (let
    [xs (make-array i32 2)]
    [ys (make-array u32 1)]
    [v : i32 (cast -3 : i32)]
    (set! (array-ref xs 0) v)
    (set! (array-ref xs 1) v)
    (set! (array-ref ys 0) (cast v : u32))
    (+
      (i32-one-bad (i32-load (& xs)))
      (i32-one-bad (i32-param v))
      (i32-one-bad (i32-call v))
      (i32-one-bad (i32-join (& xs) true))
      (i32-one-bad (i32-join (& xs) false))
      (i32-one-bad (i32-wrap v))
      (i32-one-bad (i32-narrow -3))
      (i32-one-bad (i32-resign (& ys)))
      (i32-one-bad (i32-update (i32-param (cast 5 : i32)) (& xs)))
      (i32-two-bad (i32-two v))
      (i32-payload-bad (i32-payload v)))))

(defstruct Flags
  (on bool)
  (off bool)
  (n i32))

(define (flags [n : i32])
  (:cold) : Flags
  (Flags (< n (cast 0 : i32)) (> n (cast 0 : i32)) n))

(define (flags-bad [f : Flags])
  (:cold) : i64
  (if (and f.on (not f.off) (= (cast f.n : i64) -7))
    0
    1))

(define (main) : i64
  (+ 42 (i8-test) (u16-test) (i32-test) (flags-bad (flags (cast -7 : i32)))))